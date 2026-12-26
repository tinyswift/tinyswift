//! WebAssembly backend: compiles tinyIR straight to a `.wasm` binary that
//! runs under any WASI runtime (wasmtime, wasmer, Node.js, browsers with a
//! WASI shim). No external tools are involved.
//!
//! * Values: integers of every width are `i64` (narrow ones kept sign- or
//!   zero-extended), `Bool` is `i32`, `Float`/`Double` are `f32`/`f64`.
//!   Swift's trapping arithmetic is spelled out with explicit checks.
//! * Control flow: tinyIR's CFG becomes structured Wasm with the algorithm
//!   from Norman Ramsey, "Beyond Relooper: Recursive Translation of
//!   Unstructured Control Flow to Structured Control Flow" (ICFP 2022),
//!   driven by the dominator tree. Block parameters become locals.
//! * Functions with several results use Wasm multi-value.
//! * A small runtime, assembled here, buffers stdout and reports traps on
//!   stderr before exiting with status 134 (as a crashed process would).

mod component;
mod encode;
mod wit;

use crate::ast::{BinOp, Item, Type, wasm_import};
use crate::diag::Diagnostic;
use crate::ir::{self, Const, Op, Terminator, UnaryOp, Value};
use encode::{Code, Func, Import, ValType, op};
use std::collections::HashMap;

// ---- memory layout ---------------------------------------------------------

/// `iovec` for `fd_write` at 0, `nwritten` at 8.
const IOVEC: i32 = 0;
const NWRITTEN: i32 = 8;
/// Scratch space for formatting numbers (digits are written backwards).
const SCRATCH_END: i32 = 64;
const OUT_BUF: i32 = 1024;
const OUT_BUF_SIZE: i32 = 4096;
// 8192..32768 is scratch memory for the Swift part of the runtime
// (`src/wasm/runtime.swift`).
const DATA_START: u32 = 32768;

// ---- function indices --------------------------------------------------------

const FD_WRITE: u32 = 0;
const PROC_EXIT: u32 = 1;
// Imported only when called.
const FD_READ: u32 = 2;
const ARGS_SIZES_GET: u32 = 3;
const ARGS_GET: u32 = 4;
const PATH_OPEN: u32 = 5;
const FD_CLOSE: u32 = 6;
const PATH_UNLINK_FILE: u32 = 7;
const CLOCK_TIME_GET: u32 = 8;
const RT_FLUSH: u32 = 9;
const RT_WRITE: u32 = 10;
const RT_WRITE_BYTE: u32 = 11;
const RT_PRINT_U64: u32 = 12;
const RT_PRINT_I64: u32 = 13;
const RT_PRINT_BOOL: u32 = 14;
const RT_TRAP: u32 = 15;
const RT_WRAP: u32 = 16;
const RT_SHL: u32 = 17;
const RT_SHR: u32 = 18;
const RT_MUL_S64: u32 = 19;
const RT_MUL_U64: u32 = 20;
const RT_START: u32 = 21;
const FIRST_USER: u32 = 22;

/// The global holding the number of buffered stdout bytes; user globals
/// follow it.
const G_OUTPOS: u32 = 0;

const OVERFLOW: &str = "Fatal error: Arithmetic overflow";

/// String constants, laid out in one data segment.
#[derive(Default)]
struct Data {
    bytes: Vec<u8>,
    offsets: HashMap<String, u32>,
}

impl Data {
    fn add(&mut self, s: &str) -> (i32, i32) {
        let off = *self.offsets.entry(s.to_string()).or_insert_with(|| {
            let o = DATA_START + self.bytes.len() as u32;
            self.bytes.extend_from_slice(s.as_bytes());
            o
        });
        (off as i32, s.len() as i32)
    }
}

fn valtype(t: Type) -> ValType {
    match t {
        Type::Bool => ValType::I32,
        Type::Float => ValType::F32,
        Type::Double => ValType::F64,
        _ => ValType::I64,
    }
}

/// The Wasm type of an exported function's parameter or result of type
/// `t`, and the instruction that widens it to tinyIR's representation:
/// integers of up to 32 bits travel as `i32`.
fn export_valtype(t: Type) -> (ValType, Option<u8>) {
    match t.int_info() {
        Some((bits, signed)) if bits <= 32 => {
            (ValType::I32, Some(if signed { op::I64_EXTEND_I32_S } else { op::I64_EXTEND_I32_U }))
        }
        _ => (valtype(t), None),
    }
}

/// Like `export_valtype`, for an imported function's parameter or result:
/// pointers too are `i32`.
fn import_valtype(t: Type, pointer: bool) -> (ValType, Option<u8>) {
    if pointer { (ValType::I32, Some(op::I64_EXTEND_I32_U)) } else { export_valtype(t) }
}

/// Whether the function called `name` in tinyIR is a WASI import whose
/// result the host allocates memory for, with `cabi_realloc`.
pub fn import_allocates(name: &str) -> bool {
    name.strip_prefix("c:").and_then(wasm_import).is_some_and(|(module, f)| wit::allocates(module, f))
}

/// Checks the program's `@_extern(wasm)` functions: only WebAssembly has
/// them, and a component's must be functions of the WASI 0.2 interfaces
/// in `wasi.wit`, declared with their canonical ABI types.
pub fn check_imports(checked: &crate::sema::Checked, wasm: bool, component: bool) -> Result<(), Diagnostic> {
    for item in &checked.program.items {
        let Item::Func(f) = item else { continue };
        let Some((module, name)) = f.extern_c.as_deref().and_then(wasm_import) else { continue };
        if !wasm {
            return Err(Diagnostic::error(
                f.name_span,
                format!("'{}' is a WebAssembly import, which only programs compiled with 'emit-wasm' have", f.name),
            )
            .with_note("put WebAssembly code in '#if arch(wasm32)' to compile the rest for other targets"));
        }
        if !component {
            continue;
        }
        let Some(want) = wit::signature(module, name) else {
            return Err(Diagnostic::error(f.name_span, format!("components cannot import '{name}' from '{module}'"))
                .with_note(
                    "they can import WASI 0.2 functions, such as 'now' from 'wasi:clocks/monotonic-clock@0.2.0'",
                ));
        };
        let sig = &checked.funcs[&f.symbol];
        let valtype = |t: &Type| import_valtype(*t, t.pointer_info().is_some()).0;
        let got = wit::Signature {
            params: sig.params.iter().map(valtype).collect(),
            results: Some(sig.ret).iter().filter(|t| **t != Type::Void).map(valtype).collect(),
        };
        if got != want {
            return Err(Diagnostic::error(
                f.name_span,
                format!("'{name}' from '{module}' has the Wasm type {want}, but is declared as {got}"),
            )
            .with_note("Int32, UInt32, smaller integers, Bool and pointers are i32; Int, Int64 and UInt64 are i64"));
        }
    }
    Ok(())
}

/// Traps with `msg` (a line of text for stderr).
fn trap(c: &mut Code, data: &mut Data, msg: &str) {
    let (p, n) = data.add(&format!("{msg}\n"));
    c.i32(p).i32(n).call(RT_TRAP);
}

/// Reduces the `i64` on the stack to the width and signedness of an
/// integer type with `bits` bits.
fn wrap(c: &mut Code, bits: u32, signed: bool) {
    if bits >= 64 {
        return;
    }
    if signed {
        c.i64(64 - bits as i64).op(op::I64_SHL).i64(64 - bits as i64).op(op::I64_SHR_S);
    } else {
        c.i64((1i64 << bits) - 1).op(op::I64_AND);
    }
}

/// The runtime functions, in index order from `RT_FLUSH`. Inside a
/// component, `_start` returns the `i32` that `wasi:cli/run`'s `run`
/// lifts to `result` (0 is `ok`).
fn runtime(data: &mut Data, main: u32, component: bool) -> Vec<Func> {
    use ValType::*;
    let f = |params: Vec<ValType>, results: Vec<ValType>, locals: Vec<ValType>, code: Code| Func {
        params,
        results,
        locals,
        code,
    };
    let mut fs = Vec::new();

    // flush()
    let mut c = Code::default();
    c.global_get(G_OUTPOS).op(op::I32_EQZ).if_().op(op::RETURN).end();
    c.i32(IOVEC).i32(OUT_BUF).mem(op::I32_STORE, 2, 0);
    c.i32(IOVEC).global_get(G_OUTPOS).mem(op::I32_STORE, 2, 4);
    c.i32(1).i32(IOVEC).i32(1).i32(NWRITTEN).call(FD_WRITE).op(op::DROP);
    c.i32(0).global_set(G_OUTPOS);
    fs.push(f(vec![], vec![], vec![], c));

    // write(ptr, len)
    let mut c = Code::default();
    let (ptr, len, i) = (0, 1, 2);
    c.block().loop_();
    c.get(i).get(len).op(op::I32_GE_U).br_if(1);
    c.global_get(G_OUTPOS).i32(OUT_BUF_SIZE).op(op::I32_GE_U).if_().call(RT_FLUSH).end();
    c.global_get(G_OUTPOS).i32(OUT_BUF).op(op::I32_ADD);
    c.get(ptr).get(i).op(op::I32_ADD).mem(op::I32_LOAD8_U, 0, 0);
    c.mem(op::I32_STORE8, 0, 0);
    c.global_get(G_OUTPOS).i32(1).op(op::I32_ADD).global_set(G_OUTPOS);
    c.get(i).i32(1).op(op::I32_ADD).set(i);
    c.br(0).end().end();
    fs.push(f(vec![I32, I32], vec![], vec![I32], c));

    // write_byte(b)
    let mut c = Code::default();
    c.global_get(G_OUTPOS).i32(OUT_BUF_SIZE).op(op::I32_GE_U).if_().call(RT_FLUSH).end();
    c.global_get(G_OUTPOS).i32(OUT_BUF).op(op::I32_ADD).get(0).mem(op::I32_STORE8, 0, 0);
    c.global_get(G_OUTPOS).i32(1).op(op::I32_ADD).global_set(G_OUTPOS);
    fs.push(f(vec![I32], vec![], vec![], c));

    // print_u64(v)
    let mut c = Code::default();
    let (v, pos) = (0, 1);
    c.i32(SCRATCH_END).set(pos);
    c.loop_();
    c.get(pos).i32(1).op(op::I32_SUB).tee(pos);
    c.get(v).i64(10).op(op::I64_REM_U).op(op::I32_WRAP_I64).i32(48).op(op::I32_ADD);
    c.mem(op::I32_STORE8, 0, 0);
    c.get(v).i64(10).op(op::I64_DIV_U).tee(v).op(op::I64_EQZ).op(op::I32_EQZ).br_if(0);
    c.end();
    c.get(pos).i32(SCRATCH_END).get(pos).op(op::I32_SUB).call(RT_WRITE);
    fs.push(f(vec![I64], vec![], vec![I32], c));

    // print_i64(v)
    let mut c = Code::default();
    c.get(0).i64(0).op(op::I64_LT_S).if_();
    c.i32(b'-' as i32).call(RT_WRITE_BYTE).i64(0).get(0).op(op::I64_SUB).set(0);
    c.end();
    c.get(0).call(RT_PRINT_U64);
    fs.push(f(vec![I64], vec![], vec![], c));

    // print_bool(b)
    let mut c = Code::default();
    let (t, tn) = data.add("true");
    let (fa, fan) = data.add("false");
    c.get(0).if_().i32(t).i32(tn).call(RT_WRITE).else_().i32(fa).i32(fan).call(RT_WRITE).end();
    fs.push(f(vec![I32], vec![], vec![], c));

    // trap(ptr, len): flush stdout, report on stderr, exit 134.
    let mut c = Code::default();
    c.call(RT_FLUSH);
    c.i32(IOVEC).get(0).mem(op::I32_STORE, 2, 0);
    c.i32(IOVEC).get(1).mem(op::I32_STORE, 2, 4);
    c.i32(2).i32(IOVEC).i32(1).i32(NWRITTEN).call(FD_WRITE).op(op::DROP);
    c.i32(134).call(PROC_EXIT).op(op::UNREACHABLE);
    fs.push(f(vec![I32, I32], vec![], vec![], c));

    // wrap(v, bits, signed) -> i64
    let mut c = Code::default();
    let (v, bits, signed) = (0, 1, 2);
    c.get(bits).i64(64).op(op::I64_GE_U).if_().get(v).op(op::RETURN).end();
    c.get(signed).if_value(I64);
    c.get(v).i64(64).get(bits).op(op::I64_SUB).op(op::I64_SHL);
    c.i64(64).get(bits).op(op::I64_SUB).op(op::I64_SHR_S);
    c.else_();
    c.get(v).i64(1).get(bits).op(op::I64_SHL).i64(1).op(op::I64_SUB).op(op::I64_AND);
    c.end();
    fs.push(f(vec![I64, I64, I32], vec![I64], vec![], c));

    // Smart shifts: a negative amount shifts the other way, and amounts
    // past the width give 0 (or -1 for a negative value shifted right).
    let (a, n, bits, signed) = (0, 1, 2, 3);
    let shr_by = |c: &mut Code, amount: &dyn Fn(&mut Code)| {
        c.get(signed).if_value(I64);
        c.get(a);
        amount(c);
        c.op(op::I64_SHR_S).else_().get(a);
        amount(c);
        c.op(op::I64_SHR_U).end();
    };
    let fill = |c: &mut Code| {
        c.get(signed).if_value(I64).get(a).i64(63).op(op::I64_SHR_S).else_().i64(0).end();
    };
    // shl(a, n, bits, signed) -> i64
    let mut c = Code::default();
    c.get(n).get(bits).op(op::I64_GE_S).if_().i64(0).op(op::RETURN).end();
    c.get(n).i64(0).op(op::I64_LT_S).if_();
    c.get(n).i64(0).get(bits).op(op::I64_SUB).op(op::I64_LE_S).if_();
    fill(&mut c);
    c.op(op::RETURN).end();
    shr_by(&mut c, &|c: &mut Code| {
        c.i64(0).get(n).op(op::I64_SUB);
    });
    c.op(op::RETURN).end();
    c.get(a).get(n).op(op::I64_SHL).get(bits).get(signed).call(RT_WRAP);
    fs.push(f(vec![I64, I64, I64, I32], vec![I64], vec![], c));
    // shr(a, n, bits, signed) -> i64
    let mut c = Code::default();
    c.get(n).get(bits).op(op::I64_GE_S).if_();
    fill(&mut c);
    c.op(op::RETURN).end();
    c.get(n).i64(0).op(op::I64_LT_S).if_();
    c.get(n).i64(0).get(bits).op(op::I64_SUB).op(op::I64_LE_S).if_().i64(0).op(op::RETURN).end();
    c.get(a).i64(0).get(n).op(op::I64_SUB).op(op::I64_SHL).get(bits).get(signed).call(RT_WRAP);
    c.op(op::RETURN).end();
    shr_by(&mut c, &|c: &mut Code| {
        c.get(n);
    });
    fs.push(f(vec![I64, I64, I64, I32], vec![I64], vec![], c));

    // mul_s64(a, b) -> i64, trapping on overflow
    let mut c = Code::default();
    let (a, b, r) = (0, 1, 2);
    c.get(a).get(b).op(op::I64_MUL).set(r);
    c.get(a).i64(-1).op(op::I64_EQ).if_();
    c.get(b).i64(i64::MIN).op(op::I64_EQ).if_();
    trap(&mut c, data, OVERFLOW);
    c.end();
    c.else_();
    c.get(a).op(op::I64_EQZ).op(op::I32_EQZ).if_();
    c.get(r).get(a).op(op::I64_DIV_S).get(b).op(op::I64_NE).if_();
    trap(&mut c, data, OVERFLOW);
    c.end().end().end();
    c.get(r);
    fs.push(f(vec![I64, I64], vec![I64], vec![I64], c));

    // mul_u64(a, b) -> i64
    let mut c = Code::default();
    c.get(a).get(b).op(op::I64_MUL).set(r);
    c.get(a).op(op::I64_EQZ).op(op::I32_EQZ).if_();
    c.get(r).get(a).op(op::I64_DIV_U).get(b).op(op::I64_NE).if_();
    trap(&mut c, data, OVERFLOW);
    c.end().end();
    c.get(r);
    fs.push(f(vec![I64, I64], vec![I64], vec![I64], c));

    // _start
    let mut c = Code::default();
    c.call(main).call(RT_FLUSH);
    if component {
        c.i32(0);
    }
    fs.push(f(vec![], if component { vec![I32] } else { vec![] }, vec![], c));
    fs
}

/// Compiles a tinyIR module, with the runtime library linked in
/// (`ir::rt::link`), to a WebAssembly binary. Fails with a description of
/// the first construct the backend cannot handle yet.
pub fn compile(m: &ir::Module) -> Result<Vec<u8>, String> {
    Ok(core_module(m, false)?.encode())
}

/// Like [`compile`], but produces a WASI 0.2 component (exporting
/// `wasi:cli/run`) that runs under component hosts such as wasmtime, jco
/// and wasmCloud.
pub fn compile_component(m: &ir::Module) -> Result<Vec<u8>, String> {
    let uses = |f: fn(&Op) -> bool| m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts).any(|i| f(&i.op));
    if uses(|op| matches!(op, Op::FileOpen(..) | Op::FileRemove(..))) {
        return Err("files in WASI 0.2 components".into());
    }
    let io = m
        .funcs
        .iter()
        .flat_map(|f| &f.blocks)
        .flat_map(|b| &b.insts)
        .any(|i| matches!(i.op, Op::ReadMem(..) | Op::ArgsSizes | Op::ArgsGet(_)));
    let clocks = uses(|op| matches!(op, Op::Now(_)));
    let mut exports = Vec::new();
    for e in &m.exports {
        let mut params = Vec::new();
        for (n, t) in e.params.iter().zip(&e.types) {
            params.push((component::kebab(n)?, component_type(*t, &e.records)?));
        }
        exports.push(component::Export {
            core: e.name.clone(),
            name: component::kebab(&e.name)?,
            params,
            result: e.result.map(|t| component_type(t, &e.records)).transpose()?,
            strings: e.strings,
        });
    }
    // Types and functions share the component's names.
    for e in &exports {
        for t in e.params.iter().map(|p| &p.1).chain(&e.result) {
            if let Some(n) = t.type_name()
                && exports.iter().any(|f| f.name == n)
            {
                return Err(format!(
                    "the Wasm export '{n}' has the name of the type '{n}' in the component; rename one of them"
                ));
            }
        }
    }
    let core = core_module(m, true)?;
    let imports: Vec<(&str, &str)> = core.more_imports.iter().map(|i| (i.module.as_str(), i.name.as_str())).collect();
    Ok(component::wrap(&core.encode(), &imports, ir::interp::INITIAL_PAGES as u32, io, clocks, &exports))
}

/// The component model's value type for `t`: a primitive, a list of one
/// (arrays) or a record (structs, whose fields are in `records`).
fn component_type(t: Type, records: &[ir::Record]) -> Result<component::CompType, String> {
    if let Some((_, name, fields)) = records.iter().find(|(r, _, _)| *r == t) {
        let mut out = Vec::new();
        let mut cases = Vec::new();
        for (n, f) in fields {
            let ty = (*f != Type::Void).then(|| component_valtype(*f));
            cases.push((component::kebab(n)?, ty));
            if let Some(ty) = ty {
                out.push((component::kebab(n)?, ty));
            }
        }
        // `Pair<Int>` is `pair-int`, `Shape.Point` `shape-point`.
        let name = name
            .replace(['<', '>', ',', ' ', '.'], "-")
            .split('-')
            .filter(|p| !p.is_empty())
            .collect::<Vec<_>>()
            .join("-");
        let name = component::kebab(&name)?;
        if matches!(t, Type::Enum(_)) {
            if cases.iter().any(|c| c.1.is_some()) {
                return Ok(component::CompType::Variant(name, cases));
            }
            return Ok(component::CompType::Enum(name, cases.into_iter().map(|c| c.0).collect()));
        }
        return Ok(component::CompType::Record(name, out));
    }
    Ok(match t.array_elem() {
        Some(e) => component::CompType::List(component_valtype(e)),
        None => component::CompType::Prim(component_valtype(t)),
    })
}

/// The component model's primitive value type for `t`.
fn component_valtype(t: Type) -> u8 {
    match t {
        Type::Bool => 0x7f,
        Type::Float => 0x76,
        Type::Double => 0x75,
        Type::String => 0x73,
        _ => match t.int_info() {
            Some((8, true)) => 0x7e,
            Some((8, false)) => 0x7d,
            Some((16, true)) => 0x7c,
            Some((16, false)) => 0x7b,
            Some((32, true)) => 0x7a,
            Some((32, false)) => 0x79,
            Some((_, false)) => 0x77,
            _ => 0x78,
        },
    }
}

fn core_module(m: &ir::Module, component: bool) -> Result<encode::Module, String> {
    let all: Vec<&ir::Function> = m.funcs.iter().collect();
    // String literals' objects come first in the data segment.
    let (blob, strings) = ir::rt::string_objects(m);
    debug_assert_eq!(DATA_START, ir::rt::STATIC_BASE);
    let mut data = Data { bytes: blob, offsets: HashMap::new() };
    let index: HashMap<&str, u32> =
        all.iter().enumerate().map(|(i, f)| (f.name.as_str(), FIRST_USER + i as u32)).collect();
    // Absent when the program prints no such values.
    let hook = |n: &str| index.get(format!("rt:{n}").as_str()).copied().unwrap_or(u32::MAX);
    let hooks = Hooks { print_double: hook("_tsPrintDouble"), print_float: hook("_tsPrintFloat") };
    let globals: HashMap<&str, u32> =
        m.globals.iter().enumerate().map(|(i, (g, _))| (g.as_str(), G_OUTPOS + 1 + i as u32)).collect();
    let main = *index.get("main").ok_or("no main function")?;
    let mut module = encode::Module {
        imports: vec![
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "fd_write".into(),
                params: vec![ValType::I32; 4],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "proc_exit".into(),
                params: vec![ValType::I32],
                results: vec![],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "fd_read".into(),
                params: vec![ValType::I32; 4],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "args_sizes_get".into(),
                params: vec![ValType::I32; 2],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "args_get".into(),
                params: vec![ValType::I32; 2],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "path_open".into(),
                params: {
                    use ValType::*;
                    vec![I32, I32, I32, I32, I32, I64, I64, I32, I32]
                },
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "fd_close".into(),
                params: vec![ValType::I32],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "path_unlink_file".into(),
                params: vec![ValType::I32; 3],
                results: vec![ValType::I32],
            },
            Import {
                module: "wasi_snapshot_preview1".into(),
                name: "clock_time_get".into(),
                params: vec![ValType::I32, ValType::I64, ValType::I32],
                results: vec![ValType::I32],
            },
        ],
        funcs: runtime(&mut data, main, component),
        globals: std::iter::once(ValType::I32).chain(m.globals.iter().map(|g| valtype(g.1))).collect(),
        pages: 1,
        import_memory: component,
        exports: vec![("_start".into(), RT_START)],
        ..Default::default()
    };
    // Function addresses are table indices: every module function, in
    // order, when any address is taken.
    let addressed =
        m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts).any(|i| matches!(i.op, Op::FuncAddr(_)));
    if addressed {
        module.table = (0..m.funcs.len() as u32).map(|i| FIRST_USER + i).collect();
    }
    let mut sigs = Vec::new();
    let mut imports = Vec::new();
    for f in &all {
        let g = FnGen::new(f, &index, &globals, &hooks, &strings, &mut data, &mut sigs, &mut imports);
        module.funcs.push(g.run()?);
    }
    module.more_imports = imports;
    let end = DATA_START as usize + data.bytes.len();
    if end > ir::rt::HEAP_START as usize {
        return Err("this much constant data".into());
    }
    // `@_expose(wasm)` functions: a wrapper per export converts between
    // the exported ABI (32-bit integers and `Bool` as `i32`) and tinyIR's
    // (every integer as `i64`), and flushes printed output.
    for (k, e) in m.exports.iter().enumerate() {
        let f = all.iter().find(|f| f.name == e.func).ok_or("an exported function that was not compiled")?;
        let target = index[e.func.as_str()];
        let mut c = Code::default();
        let mut params = Vec::new();
        for (i, t) in f.params.iter().enumerate() {
            let (vt, widen) = export_valtype(*t);
            params.push(vt);
            c.get(i as u32);
            if let Some(op) = widen {
                c.op(op);
            }
        }
        c.call(target);
        let mut results = Vec::new();
        if let Some(t) = f.ret.first() {
            let (vt, widen) = export_valtype(*t);
            results.push(vt);
            if widen.is_some() {
                c.op(op::I32_WRAP_I64);
            }
        }
        c.call(RT_FLUSH);
        module.funcs.push(encode::Func { params, results, locals: Vec::new(), code: c });
        module.exports.push((e.name.clone(), FIRST_USER + all.len() as u32 + k as u32));
    }
    // `cabi_realloc`, for hosts passing strings to exported functions.
    if let Some(&realloc) = index.get("$cabi_realloc") {
        let mut c = Code::default();
        for i in 0..4 {
            c.get(i).op(op::I64_EXTEND_I32_U);
        }
        c.call(realloc).op(op::I32_WRAP_I64);
        module.funcs.push(encode::Func {
            params: vec![ValType::I32; 4],
            results: vec![ValType::I32],
            locals: Vec::new(),
            code: c,
        });
        module.exports.push(("cabi_realloc".into(), FIRST_USER + all.len() as u32 + m.exports.len() as u32));
    }
    module.types = sigs;
    module.pages = ir::interp::INITIAL_PAGES as u32;
    module.data.push((DATA_START, data.bytes));
    module.data.extend(ir::rt::tables(m));
    Ok(module)
}

/// An enclosing Wasm construct, for computing branch depths.
#[derive(Clone, Copy, PartialEq)]
enum Frame {
    If,
    /// A `block` whose end leads to this IR block.
    BlockFollowedBy(usize),
    /// A `loop` headed by this IR block.
    LoopHeadedBy(usize),
}

/// Functions of the Swift runtime that generated code calls.
struct Hooks {
    print_double: u32,
    print_float: u32,
}

struct FnGen<'a> {
    f: &'a ir::Function,
    index: &'a HashMap<&'a str, u32>,
    hooks: &'a Hooks,
    globals: &'a HashMap<&'a str, u32>,
    strings: &'a HashMap<String, u32>,
    data: &'a mut Data,
    /// Function types for `call_indirect`.
    sigs: &'a mut Vec<(Vec<ValType>, Vec<ValType>)>,
    /// The `@_extern(wasm)` functions called so far.
    imports: &'a mut Vec<Import>,
    code: Code,
    types: Vec<Type>,
    local: Vec<u32>,
    locals: Vec<ValType>,
    /// Scratch locals.
    s64: [u32; 2],
    sf64: u32,
    rpo: Vec<usize>,
    children: Vec<Vec<usize>>,
    merge: Vec<bool>,
    loop_header: Vec<bool>,
    frames: Vec<Frame>,
}

impl<'a> FnGen<'a> {
    #[allow(clippy::too_many_arguments)]
    fn new(
        f: &'a ir::Function,
        index: &'a HashMap<&'a str, u32>,
        globals: &'a HashMap<&'a str, u32>,
        hooks: &'a Hooks,
        strings: &'a HashMap<String, u32>,
        data: &'a mut Data,
        sigs: &'a mut Vec<(Vec<ValType>, Vec<ValType>)>,
        imports: &'a mut Vec<Import>,
    ) -> Self {
        let n = f.next_value as usize;
        let mut types = vec![Type::Void; n];
        for b in &f.blocks {
            for (v, t) in &b.params {
                types[v.0 as usize] = *t;
            }
            for i in &b.insts {
                for (v, t) in &i.results {
                    types[v.0 as usize] = *t;
                }
            }
        }
        let mut local = vec![u32::MAX; n];
        for (i, (v, _)) in f.blocks[0].params.iter().enumerate() {
            local[v.0 as usize] = i as u32;
        }
        let mut locals = Vec::new();
        let base = f.params.len() as u32;
        // Group locals by type so the encoding stays compact.
        for vt in [ValType::I32, ValType::I64, ValType::F32, ValType::F64] {
            for v in 0..n {
                if local[v] == u32::MAX && types[v] != Type::Void && valtype(types[v]) == vt {
                    local[v] = base + locals.len() as u32;
                    locals.push(vt);
                }
            }
        }
        let s64 = [base + locals.len() as u32, base + locals.len() as u32 + 1];
        locals.extend([ValType::I64, ValType::I64]);
        let sf64 = base + locals.len() as u32;
        locals.push(ValType::F64);
        FnGen {
            f,
            index,
            hooks,
            globals,
            strings,
            data,
            sigs,
            imports,
            code: Code::default(),
            types,
            local,
            locals,
            s64,
            sf64,
            rpo: Vec::new(),
            children: Vec::new(),
            merge: Vec::new(),
            loop_header: Vec::new(),
            frames: Vec::new(),
        }
    }

    fn run(mut self) -> Result<Func, String> {
        self.analyze();
        self.tree(0)?;
        self.code.op(op::UNREACHABLE);
        Ok(Func {
            params: self.f.params.iter().map(|t| valtype(*t)).collect(),
            results: self.f.ret.iter().map(|t| valtype(*t)).collect(),
            locals: self.locals,
            code: self.code,
        })
    }

    fn succs(&self, b: usize) -> Vec<usize> {
        self.f.blocks[b].term.targets().iter().map(|t| t.block.0 as usize).collect()
    }

    /// Reverse postorder numbers, dominator tree, loop headers and merge
    /// nodes (blocks with two or more forward edges into them).
    fn analyze(&mut self) {
        let nb = self.f.blocks.len();
        let mut post = Vec::new();
        let mut seen = vec![false; nb];
        let mut stack = vec![(0usize, 0usize)];
        seen[0] = true;
        while let Some((b, i)) = stack.pop() {
            let s = self.succs(b);
            if i < s.len() {
                stack.push((b, i + 1));
                if !seen[s[i]] {
                    seen[s[i]] = true;
                    stack.push((s[i], 0));
                }
            } else {
                post.push(b);
            }
        }
        let order: Vec<usize> = post.into_iter().rev().collect();
        let mut rpo = vec![usize::MAX; nb];
        for (i, b) in order.iter().enumerate() {
            rpo[*b] = i;
        }
        let mut preds = vec![Vec::new(); nb];
        for &b in &order {
            for s in self.succs(b) {
                preds[s].push(b);
            }
        }
        // Cooper, Harvey and Kennedy's iterative dominator algorithm.
        let mut idom = vec![usize::MAX; nb];
        idom[0] = 0;
        let mut changed = true;
        while changed {
            changed = false;
            for &b in order.iter().skip(1) {
                let mut new = usize::MAX;
                for &p in &preds[b] {
                    if idom[p] == usize::MAX {
                        continue;
                    }
                    new = if new == usize::MAX {
                        p
                    } else {
                        let (mut x, mut y) = (p, new);
                        while x != y {
                            while rpo[x] > rpo[y] {
                                x = idom[x];
                            }
                            while rpo[y] > rpo[x] {
                                y = idom[y];
                            }
                        }
                        x
                    };
                }
                if idom[b] != new {
                    idom[b] = new;
                    changed = true;
                }
            }
        }
        let mut children = vec![Vec::new(); nb];
        for &b in order.iter().skip(1) {
            children[idom[b]].push(b);
        }
        let mut forward_in = vec![0; nb];
        let mut loop_header = vec![false; nb];
        for &b in &order {
            for s in self.succs(b) {
                if rpo[s] > rpo[b] {
                    forward_in[s] += 1;
                } else {
                    loop_header[s] = true;
                }
            }
        }
        self.rpo = rpo;
        self.children = children;
        self.merge = forward_in.iter().map(|n| *n >= 2).collect();
        self.loop_header = loop_header;
    }

    fn tree(&mut self, b: usize) -> Result<(), String> {
        let mut merges: Vec<usize> = self.children[b].iter().copied().filter(|c| self.merge[*c]).collect();
        merges.sort_by_key(|c| std::cmp::Reverse(self.rpo[*c]));
        if self.loop_header[b] {
            self.code.loop_();
            self.frames.push(Frame::LoopHeadedBy(b));
            self.within(b, &merges)?;
            self.frames.pop();
            self.code.end();
        } else {
            self.within(b, &merges)?;
        }
        Ok(())
    }

    fn within(&mut self, b: usize, merges: &[usize]) -> Result<(), String> {
        match merges.split_first() {
            None => {
                let n = self.f.blocks[b].insts.len();
                let tail = self.is_tail_call(b);
                for i in 0..n - usize::from(tail) {
                    self.inst(&self.f.blocks[b].insts[i])?;
                }
                if tail { self.tail_call(&self.f.blocks[b].insts[n - 1]) } else { self.terminator(b) }
            }
            Some((&y, rest)) => {
                self.code.block();
                self.frames.push(Frame::BlockFollowedBy(y));
                self.within(b, rest)?;
                self.frames.pop();
                self.code.end();
                self.tree(y)
            }
        }
    }

    /// Whether block `b` ends in a call whose results it returns as they
    /// are: a tail call, which reuses the frame (so tail recursion runs in
    /// constant stack space).
    fn is_tail_call(&self, b: usize) -> bool {
        let block = &self.f.blocks[b];
        let (Some(last), Terminator::Return(vals)) = (block.insts.last(), &block.term) else {
            return false;
        };
        let direct = matches!(&last.op, Op::Call(name, _) if !name.starts_with("c:"));
        (direct || matches!(last.op, Op::CallIndirect(..)))
            && last.results.len() == vals.len()
            && last.results.iter().zip(vals).all(|(r, v)| r.0 == *v)
    }

    fn tail_call(&mut self, inst: &ir::Inst) -> Result<(), String> {
        match &inst.op {
            Op::Call(name, args) => {
                for a in args {
                    self.get(*a);
                }
                let idx = *self.index.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                self.code.return_call(idx);
            }
            Op::CallIndirect(callee, args) => {
                for a in args {
                    self.get(*a);
                }
                self.get(*callee).op(op::I32_WRAP_I64);
                let ty = self.sig_index(args, &inst.results);
                self.code.return_call_indirect(ty);
            }
            _ => unreachable!(),
        }
        Ok(())
    }

    fn depth(&self, f: Frame) -> u32 {
        let pos = self.frames.iter().rposition(|x| *x == f).expect("branch target in scope");
        (self.frames.len() - 1 - pos) as u32
    }

    fn branch_to(&mut self, from: usize, t: &ir::Target) -> Result<(), String> {
        let to = t.block.0 as usize;
        // Parallel copy into the target's parameters.
        for a in &t.args {
            self.code.get(self.local[a.0 as usize]);
        }
        for (p, _) in self.f.blocks[to].params.iter().rev() {
            self.code.set(self.local[p.0 as usize]);
        }
        if self.rpo[to] <= self.rpo[from] {
            let d = self.depth(Frame::LoopHeadedBy(to));
            self.code.br(d);
        } else if self.merge[to] {
            let d = self.depth(Frame::BlockFollowedBy(to));
            self.code.br(d);
        } else {
            self.tree(to)?;
        }
        Ok(())
    }

    fn terminator(&mut self, b: usize) -> Result<(), String> {
        match &self.f.blocks[b].term {
            Terminator::Jump(t) => self.branch_to(b, t)?,
            Terminator::Branch(c, yes, no) => {
                self.code.get(self.local[c.0 as usize]).if_();
                self.frames.push(Frame::If);
                self.branch_to(b, yes)?;
                self.code.else_();
                self.branch_to(b, no)?;
                self.frames.pop();
                self.code.end();
            }
            Terminator::Return(vals) => {
                for v in vals {
                    self.code.get(self.local[v.0 as usize]);
                }
                self.code.op(op::RETURN);
            }
            Terminator::Trap(msg) => {
                trap(&mut self.code, self.data, msg);
                self.code.op(op::UNREACHABLE);
            }
            Terminator::Unreachable => {
                self.code.op(op::UNREACHABLE);
            }
        }
        Ok(())
    }

    /// The index of the function type of an indirect call.
    fn sig_index(&mut self, args: &[Value], results: &[(Value, Type)]) -> u32 {
        let params: Vec<ValType> = args.iter().map(|a| valtype(self.ty(*a))).collect();
        let results: Vec<ValType> = results.iter().map(|r| valtype(r.1)).collect();
        let key = (params, results);
        (match self.sigs.iter().position(|t| *t == key) {
            Some(i) => i,
            None => {
                self.sigs.push(key);
                self.sigs.len() - 1
            }
        }) as u32
    }

    fn get(&mut self, v: Value) -> &mut Code {
        let l = self.local[v.0 as usize];
        self.code.get(l)
    }

    fn ty(&self, v: Value) -> Type {
        self.types[v.0 as usize]
    }

    fn trap(&mut self, msg: &str) {
        trap(&mut self.code, self.data, msg);
    }

    fn inst(&mut self, inst: &ir::Inst) -> Result<(), String> {
        let ty = inst.results.first().map_or(Type::Void, |r| r.1);
        match &inst.op {
            Op::Const(c) => match (c, valtype(ty)) {
                (Const::Int(i), _) => {
                    self.code.i64(*i as i64);
                }
                (Const::Bool(b), _) => {
                    self.code.i32(*b as i32);
                }
                (Const::Float(x), ValType::F32) => {
                    self.code.f32(*x as f32);
                }
                (Const::Float(x), _) => {
                    self.code.f64(*x);
                }
            },
            Op::Binary(bop, a, b) => self.binary(*bop, *a, *b)?,
            Op::Unary(u, a) => self.unary(*u, *a, ty),
            Op::Convert(a) => self.convert(*a, ty),
            Op::Truncate(a) => {
                let (bits, signed) = ty.int_info().unwrap();
                self.get(*a);
                wrap(&mut self.code, bits, signed);
            }
            Op::Call(name, args) if name.starts_with("c:") => {
                if let Some((module, f)) = wasm_import(&name[2..]) {
                    // Printed output comes before what the host function
                    // does, which may be to wait for a long time.
                    self.code.call(RT_FLUSH);
                    let mut import =
                        Import { module: module.into(), name: f.into(), params: Vec::new(), results: Vec::new() };
                    let mask = name.splitn(3, '#').nth(2).unwrap_or_default().as_bytes();
                    let pointer = |i: usize| mask.get(i) == Some(&b'p');
                    for (i, a) in args.iter().enumerate() {
                        let (vt, widen) = import_valtype(self.ty(*a), pointer(i));
                        self.get(*a);
                        if widen.is_some() {
                            self.code.op(op::I32_WRAP_I64);
                        }
                        import.params.push(vt);
                    }
                    let widen = inst.results.first().and_then(|(_, t)| {
                        let (vt, widen) = import_valtype(*t, pointer(args.len()));
                        import.results.push(vt);
                        widen
                    });
                    let i = self.imports.iter().position(|x| *x == import).unwrap_or_else(|| {
                        self.imports.push(import);
                        self.imports.len() - 1
                    });
                    self.code.call(encode::MORE_IMPORTS + i as u32);
                    if let Some((r, t)) = inst.results.first() {
                        if let Some(o) = widen {
                            self.code.op(o);
                        }
                        // Hosts may leave the upper bits of a narrow
                        // integer set.
                        if let Some((bits, signed)) = t.int_info().filter(|(bits, _)| *bits < 32) {
                            wrap(&mut self.code, bits, signed);
                        }
                        self.code.set(self.local[r.0 as usize]);
                    }
                    return Ok(());
                }
                // The C math functions Wasm has instructions for.
                let c = name[2..].split('#').next().unwrap_or_default();
                // No coroutines in Wasm: a task runs to completion when it
                // starts, and there is never another task to yield to.
                if matches!(
                    c,
                    "ts_co_lock" | "ts_co_unlock" | "ts_co_wake" | "ts_par_mutex_lock" | "ts_par_mutex_unlock"
                ) {
                    return Ok(());
                }
                if matches!(c, "ts_co_yield" | "ts_co_run" | "ts_co_park" | "ts_co_sleep") {
                    self.code.i64(0);
                    self.code.set(self.local[inst.results[0].0.0 as usize]);
                    return Ok(());
                }
                if let ("ts_co_spawn", [f, co, _]) = (c, args.as_slice()) {
                    self.get(*co);
                    self.get(*f).op(op::I32_WRAP_I64);
                    let key = (vec![valtype(self.ty(*co))], vec![]);
                    let ty = match self.sigs.iter().position(|t| *t == key) {
                        Some(i) => i,
                        None => {
                            self.sigs.push(key);
                            self.sigs.len() - 1
                        }
                    } as u32;
                    self.code.call_indirect(ty);
                    return Ok(());
                }
                let x = self.local[args[0].0 as usize];
                match c {
                    "ts_ptr_from_raw" | "ts_ptr_to_raw" => {
                        self.code.get(x);
                    }
                    "sqrt" | "floor" | "ceil" | "trunc" | "fabs" | "rint" if args.len() == 1 => {
                        let o = match c {
                            "sqrt" => op::F64_SQRT,
                            "floor" => op::F64_FLOOR,
                            "ceil" => op::F64_CEIL,
                            "trunc" => op::F64_TRUNC,
                            "rint" => op::F64_NEAREST,
                            _ => op::F64_ABS,
                        };
                        self.code.get(x).op(o);
                    }
                    "round" if args.len() == 1 => {
                        // Halfway cases away from zero:
                        // trunc(x) + copysign(|x - trunc(x)| >= 0.5 ? 1 : 0, x)
                        self.code.get(x).op(op::F64_TRUNC);
                        self.code.get(x).get(x).op(op::F64_TRUNC).op(op::F64_SUB).op(op::F64_ABS);
                        self.code.f64(0.5);
                        self.code.op(op::F64_GE).op(op::F64_CONVERT_I32_U);
                        self.code.get(x).op(op::F64_COPYSIGN).op(op::F64_ADD);
                    }
                    "abs" | "labs" | "llabs" if args.len() == 1 => {
                        // (x ^ (x >> 63)) - (x >> 63)
                        self.code.get(x).get(x).i64(63).op(op::I64_SHR_S).op(op::I64_XOR);
                        self.code.get(x).i64(63).op(op::I64_SHR_S).op(op::I64_SUB);
                        let (bits, signed) = inst.results[0].1.int_info().unwrap_or((64, true));
                        wrap(&mut self.code, bits, signed);
                    }
                    _ => return Err(format!("calling the C function '{c}'")),
                }
                self.code.set(self.local[inst.results[0].0.0 as usize]);
                return Ok(());
            }
            Op::Call(name, args) => {
                for a in args {
                    self.get(*a);
                }
                let idx = *self.index.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                self.code.call(idx);
                for (r, _) in inst.results.iter().rev() {
                    self.code.set(self.local[r.0 as usize]);
                }
                return Ok(());
            }
            Op::FuncAddr(name) => {
                let idx = *self.index.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                self.code.i64((idx - FIRST_USER) as i64);
            }
            Op::CallIndirect(callee, args) => {
                for a in args {
                    self.get(*a);
                }
                self.get(*callee).op(op::I32_WRAP_I64);
                let ty = self.sig_index(args, &inst.results);
                self.code.call_indirect(ty);
                for (r, _) in inst.results.iter().rev() {
                    self.code.set(self.local[r.0 as usize]);
                }
                return Ok(());
            }
            Op::LoadGlobal(g) => {
                let gi = self.globals[g.as_str()];
                self.code.global_get(gi);
            }
            Op::StoreGlobal(g, v) => {
                let gi = self.globals[g.as_str()];
                self.get(*v).global_set(gi);
            }
            Op::Print(v) => {
                let t = self.ty(*v);
                let f = match t {
                    Type::Bool => RT_PRINT_BOOL,
                    Type::Float => self.hooks.print_float,
                    Type::Double => self.hooks.print_double,
                    _ if t.int_info().unwrap().1 => RT_PRINT_I64,
                    _ => RT_PRINT_U64,
                };
                self.get(*v).call(f);
            }
            Op::PrintStr(s) => {
                if !s.is_empty() {
                    let (p, n) = self.data.add(s);
                    self.code.i32(p).i32(n).call(RT_WRITE);
                }
            }
            Op::Check(c, msg) => {
                self.get(*c).op(op::I32_EQZ).if_();
                self.trap(msg);
                self.code.end();
            }
            Op::Load(a, off) => {
                let (o, align) = match ty {
                    Type::Bool => (op::I32_LOAD8_U, 0),
                    Type::Float => (op::F32_LOAD, 2),
                    Type::Double => (op::F64_LOAD, 3),
                    _ => match ty.int_info() {
                        Some((8, s)) => (if s { op::I64_LOAD8_S } else { op::I64_LOAD8_U }, 0),
                        Some((16, s)) => (if s { op::I64_LOAD16_S } else { op::I64_LOAD16_U }, 1),
                        Some((32, s)) => (if s { op::I64_LOAD32_S } else { op::I64_LOAD32_U }, 2),
                        _ => (op::I64_LOAD, 3),
                    },
                };
                self.get(*a).op(op::I32_WRAP_I64).mem(o, align, *off);
            }
            Op::Store(a, v, off) => {
                let vt = self.ty(*v);
                let (o, align) = match vt {
                    Type::Bool => (op::I32_STORE8, 0),
                    Type::Float => (op::F32_STORE, 2),
                    Type::Double => (op::F64_STORE, 3),
                    _ => match vt.int_info() {
                        Some((8, _)) => (op::I64_STORE8, 0),
                        Some((16, _)) => (op::I64_STORE16, 1),
                        Some((32, _)) => (op::I64_STORE32, 2),
                        _ => (op::I64_STORE, 3),
                    },
                };
                self.get(*a).op(op::I32_WRAP_I64);
                self.get(*v).mem(o, align, *off);
            }
            Op::StrConst(t) => {
                self.code.i64(self.strings[t] as i64);
            }
            Op::MemorySize => {
                self.code.op(op::MEMORY_SIZE).op(0).op(op::I64_EXTEND_I32_U);
            }
            Op::MemoryGrow(n) => {
                self.get(*n).op(op::I32_WRAP_I64).op(op::MEMORY_GROW).op(0).op(op::I64_EXTEND_I32_S);
            }
            Op::Bitcast(v) => {
                if inst.results[0].1 == Type::Double {
                    self.get(*v).op(op::F64_REINTERPRET_I64);
                } else if inst.results[0].1 == Type::Float {
                    self.get(*v).op(op::I32_WRAP_I64).op(op::F32_REINTERPRET_I32);
                } else if self.ty(*v) == Type::Float {
                    self.get(*v).op(op::I32_REINTERPRET_F32).op(op::I64_EXTEND_I32_U);
                } else {
                    self.get(*v).op(op::I64_REINTERPRET_F64);
                }
            }
            Op::WriteMem(a, n) => {
                self.get(*a).op(op::I32_WRAP_I64);
                self.get(*n).op(op::I32_WRAP_I64).call(RT_WRITE);
            }
            Op::ReadMem(a, n) => {
                // Output so far comes first (such as a prompt).
                self.code.call(RT_FLUSH);
                self.code.i32(IOVEC);
                self.get(*a).op(op::I32_WRAP_I64).mem(op::I32_STORE, 2, 0);
                self.code.i32(IOVEC);
                self.get(*n).op(op::I32_WRAP_I64).mem(op::I32_STORE, 2, 4);
                self.code.i32(NWRITTEN).i32(0).mem(op::I32_STORE, 2, 0);
                self.code.i32(0).i32(IOVEC).i32(1).i32(NWRITTEN).call(FD_READ).op(op::DROP);
                self.code.i32(NWRITTEN).mem(op::I32_LOAD, 2, 0).op(op::I64_EXTEND_I32_U);
            }
            Op::AtomicLoad(_) | Op::AtomicAdd(..) | Op::ThreadBase => return Err("threads".into()),
            Op::Now(clock) => {
                self.code.i32(*clock as i32).i64(1).i32(IOVEC).call(CLOCK_TIME_GET).op(op::DROP);
                self.code.i32(IOVEC).mem(op::I64_LOAD, 3, 0);
            }
            Op::ArgsSizes => {
                self.code.i32(IOVEC).i32(0).mem(op::I32_STORE, 2, 0);
                self.code.i32(NWRITTEN).i32(0).mem(op::I32_STORE, 2, 0);
                self.code.i32(IOVEC).i32(NWRITTEN).call(ARGS_SIZES_GET).op(op::DROP);
                self.code.i32(IOVEC).mem(op::I32_LOAD, 2, 0).op(op::I64_EXTEND_I32_U).i64(32).op(op::I64_SHL);
                self.code.i32(NWRITTEN).mem(op::I32_LOAD, 2, 0).op(op::I64_EXTEND_I32_U).op(op::I64_OR);
            }
            Op::FileOpen(p, n, mode) => {
                // Paths are relative to the first preopened directory (fd 3).
                self.code.i32(3).i32(1);
                self.get(*p).op(op::I32_WRAP_I64);
                self.get(*n).op(op::I32_WRAP_I64);
                // oflags: creat | trunc for writing.
                self.code.i32(9).i32(0);
                self.get(*mode).op(op::I32_WRAP_I64).op(op::SELECT);
                // Rights: fd_read, fd_write, seeking, syncing, file stats.
                self.code.i64(0xE0_01FF).i64(0).i32(0).i32(NWRITTEN).call(PATH_OPEN);
                self.result_or_minus_one();
            }
            Op::FileRead(h, a, n) | Op::FileWrite(h, a, n) => {
                self.code.i32(IOVEC);
                self.get(*a).op(op::I32_WRAP_I64).mem(op::I32_STORE, 2, 0);
                self.code.i32(IOVEC);
                self.get(*n).op(op::I32_WRAP_I64).mem(op::I32_STORE, 2, 4);
                self.get(*h).op(op::I32_WRAP_I64);
                let f = if matches!(inst.op, Op::FileRead(..)) { FD_READ } else { FD_WRITE };
                self.code.i32(IOVEC).i32(1).i32(NWRITTEN).call(f);
                self.result_or_minus_one();
            }
            Op::FileClose(h) => {
                self.code.i64(-1).i64(0);
                self.get(*h).op(op::I32_WRAP_I64).call(FD_CLOSE).op(op::SELECT);
            }
            Op::FileRemove(p, n) => {
                self.code.i64(-1).i64(0).i32(3);
                self.get(*p).op(op::I32_WRAP_I64);
                self.get(*n).op(op::I32_WRAP_I64).call(PATH_UNLINK_FILE).op(op::SELECT);
            }
            Op::ArgsGet(a) => {
                // The argument pointers go after the strings.
                self.code.i32(IOVEC).i32(NWRITTEN).call(ARGS_SIZES_GET).op(op::DROP);
                self.get(*a).op(op::I32_WRAP_I64).i32(NWRITTEN).mem(op::I32_LOAD, 2, 0).op(op::I32_ADD);
                self.get(*a).op(op::I32_WRAP_I64).call(ARGS_GET).op(op::DROP);
            }
        }
        if let Some(r) = inst.result() {
            self.code.set(self.local[r.0 as usize]);
        }
        Ok(())
    }

    /// After a WASI call: its errno on the stack becomes the `i32` stored
    /// at `NWRITTEN` (as an `i64`) when it is 0, and -1 otherwise.
    fn result_or_minus_one(&mut self) {
        self.code.op(op::I32_EQZ).if_value(ValType::I64);
        self.code.i32(NWRITTEN).mem(op::I32_LOAD, 2, 0).op(op::I64_EXTEND_I32_U);
        self.code.else_().i64(-1).end();
    }

    /// Traps with `msg` when the `i32` on the stack is true.
    fn trap_if(&mut self, msg: &str) {
        self.code.if_();
        self.trap(msg);
        self.code.end();
    }

    /// Checks that scratch local `r` fits an integer type of `bits` bits.
    fn check_range(&mut self, r: u32, bits: u32, signed: bool) {
        if bits >= 64 {
            return;
        }
        if signed {
            let (lo, hi) = (-(1i64 << (bits - 1)), (1i64 << (bits - 1)) - 1);
            self.code.get(r).i64(lo).op(op::I64_LT_S).get(r).i64(hi).op(op::I64_GT_S).op(op::I32_OR);
        } else {
            self.code.get(r).i64((1i64 << bits) - 1).op(op::I64_GT_U);
        }
        self.trap_if(OVERFLOW);
    }

    /// Trapping `+`, `-` or `*` of locals `a` and `b`, leaving the result
    /// on the stack.
    fn arith(&mut self, bop: BinOp, a: u32, b: u32, bits: u32, signed: bool) {
        let r = self.s64[0];
        let c = &mut self.code;
        if bop == BinOp::Mul && bits >= 64 {
            c.get(a).get(b).call(if signed { RT_MUL_S64 } else { RT_MUL_U64 });
            return;
        }
        let o = match bop {
            BinOp::Add => op::I64_ADD,
            BinOp::Sub => op::I64_SUB,
            _ => op::I64_MUL,
        };
        c.get(a).get(b).op(o).set(r);
        if bits < 64 {
            self.check_range(r, bits, signed);
        } else {
            match (bop, signed) {
                // Overflow when both operands' signs differ from the result's.
                (BinOp::Add, true) => {
                    c.get(a).get(r).op(op::I64_XOR).get(b).get(r).op(op::I64_XOR).op(op::I64_AND);
                    c.i64(0).op(op::I64_LT_S);
                }
                (BinOp::Sub, true) => {
                    c.get(a).get(b).op(op::I64_XOR).get(a).get(r).op(op::I64_XOR).op(op::I64_AND);
                    c.i64(0).op(op::I64_LT_S);
                }
                (BinOp::Add, false) => {
                    c.get(r).get(a).op(op::I64_LT_U);
                }
                _ => {
                    c.get(a).get(b).op(op::I64_LT_U);
                }
            }
            self.trap_if(OVERFLOW);
        }
        self.code.get(r);
    }

    fn binary(&mut self, bop: BinOp, a: Value, b: Value) -> Result<(), String> {
        // Class references compare as addresses.
        let t = match self.ty(a) {
            Type::Class(_) | Type::Array(_) | Type::Dict(_) | Type::String | Type::Character | Type::Object => {
                Type::UInt64
            }
            t => t,
        };
        let (la, lb) = (self.local[a.0 as usize], self.local[b.0 as usize]);
        if t == Type::Bool {
            let o = match bop {
                BinOp::Eq => op::I32_EQ,
                BinOp::Ne => op::I32_NE,
                BinOp::And => op::I32_AND,
                BinOp::Or => op::I32_OR,
                _ => return Err(format!("Bool operation {bop:?}")),
            };
            self.code.get(la).get(lb).op(o);
            return Ok(());
        }
        if t.is_float() {
            let (arith, cmp) = if t == Type::Float { (op::F32_ADD, op::F32_EQ) } else { (op::F64_ADD, op::F64_EQ) };
            let o = match bop {
                BinOp::Add => arith,
                BinOp::Sub => arith + op::FSUB,
                BinOp::Mul => arith + op::FMUL,
                BinOp::Div => arith + op::FDIV,
                BinOp::Eq => cmp,
                BinOp::Ne => cmp + op::FNE,
                BinOp::Lt => cmp + op::FLT,
                BinOp::Gt => cmp + op::FGT,
                BinOp::Le => cmp + op::FLE,
                BinOp::Ge => cmp + op::FGE,
                _ => return Err(format!("floating-point operation {bop:?}")),
            };
            self.code.get(la).get(lb).op(o);
            return Ok(());
        }
        let (bits, signed) = t.int_info().ok_or_else(|| format!("operands of type {t}"))?;
        let min = if signed { -(1i128 << (bits - 1)) as i64 } else { 0 };
        let c = &mut self.code;
        match bop {
            BinOp::Add | BinOp::Sub | BinOp::Mul => self.arith(bop, la, lb, bits, signed),
            BinOp::Div | BinOp::Rem => {
                let rem = bop == BinOp::Rem;
                c.get(lb).op(op::I64_EQZ);
                self.trap_if(if rem {
                    "Fatal error: Division by zero in remainder operation"
                } else {
                    "Fatal error: Division by zero"
                });
                if signed {
                    self.code.get(la).i64(min).op(op::I64_EQ).get(lb).i64(-1).op(op::I64_EQ).op(op::I32_AND);
                    self.trap_if(if rem {
                        "Fatal error: Division results in an overflow in remainder operation"
                    } else {
                        "Fatal error: Division results in an overflow"
                    });
                }
                let o = match (rem, signed) {
                    (false, true) => op::I64_DIV_S,
                    (false, false) => op::I64_DIV_U,
                    (true, true) => op::I64_REM_S,
                    (true, false) => op::I64_REM_U,
                };
                self.code.get(la).get(lb).op(o);
            }
            BinOp::WAdd | BinOp::WSub | BinOp::WMul => {
                let o = match bop {
                    BinOp::WAdd => op::I64_ADD,
                    BinOp::WSub => op::I64_SUB,
                    _ => op::I64_MUL,
                };
                c.get(la).get(lb).op(o);
                wrap(c, bits, signed);
            }
            BinOp::BitAnd => {
                c.get(la).get(lb).op(op::I64_AND);
            }
            BinOp::BitOr => {
                c.get(la).get(lb).op(op::I64_OR);
            }
            BinOp::BitXor => {
                c.get(la).get(lb).op(op::I64_XOR);
            }
            BinOp::Shl | BinOp::Shr => {
                let f = if bop == BinOp::Shl { RT_SHL } else { RT_SHR };
                c.get(la).get(lb).i64(bits as i64).i32(signed as i32).call(f);
            }
            BinOp::MShl => {
                c.get(la).get(lb).i64(bits as i64 - 1).op(op::I64_AND).op(op::I64_SHL);
                wrap(c, bits, signed);
            }
            BinOp::MShr => {
                let o = if signed { op::I64_SHR_S } else { op::I64_SHR_U };
                c.get(la).get(lb).i64(bits as i64 - 1).op(op::I64_AND).op(o);
            }
            BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                let o = match (bop, signed) {
                    (BinOp::Eq, _) => op::I64_EQ,
                    (BinOp::Ne, _) => op::I64_NE,
                    (BinOp::Lt, true) => op::I64_LT_S,
                    (BinOp::Lt, false) => op::I64_LT_U,
                    (BinOp::Le, true) => op::I64_LE_S,
                    (BinOp::Le, false) => op::I64_LE_U,
                    (BinOp::Gt, true) => op::I64_GT_S,
                    (BinOp::Gt, false) => op::I64_GT_U,
                    (BinOp::Ge, true) => op::I64_GE_S,
                    _ => op::I64_GE_U,
                };
                c.get(la).get(lb).op(o);
            }
            _ => return Err(format!("integer operation {bop:?}")),
        }
        Ok(())
    }

    fn unary(&mut self, u: UnaryOp, a: Value, ty: Type) {
        let la = self.local[a.0 as usize];
        match u {
            UnaryOp::Not => {
                self.code.get(la).op(op::I32_EQZ);
            }
            UnaryOp::Neg if ty == Type::Float => {
                self.code.get(la).op(op::F32_NEG);
            }
            UnaryOp::Neg if ty == Type::Double => {
                self.code.get(la).op(op::F64_NEG);
            }
            UnaryOp::Neg => {
                let (bits, signed) = ty.int_info().unwrap();
                let zero = self.s64[1];
                self.code.i64(0).set(zero);
                self.arith(BinOp::Sub, zero, la, bits, signed);
            }
            UnaryOp::BitNot => {
                let (bits, signed) = ty.int_info().unwrap();
                self.code.get(la).i64(-1).op(op::I64_XOR);
                wrap(&mut self.code, bits, signed);
            }
        }
    }

    fn convert(&mut self, a: Value, to: Type) {
        let from = self.ty(a);
        let la = self.local[a.0 as usize];
        if to.is_float() {
            let c = &mut self.code;
            c.get(la);
            match (from, to) {
                (Type::Float, Type::Double) => {
                    c.op(op::F64_PROMOTE_F32);
                }
                (Type::Double, Type::Float) => {
                    c.op(op::F32_DEMOTE_F64);
                }
                (f, t) if f == t => {}
                (f, t) => {
                    let signed = f.int_info().unwrap().1;
                    c.op(match (t, signed) {
                        (Type::Float, true) => op::F32_CONVERT_I64_S,
                        (Type::Float, false) => op::F32_CONVERT_I64_U,
                        (_, true) => op::F64_CONVERT_I64_S,
                        (_, false) => op::F64_CONVERT_I64_U,
                    });
                }
            }
            return;
        }
        let (bits, signed) = to.int_info().unwrap();
        if from.is_float() {
            let x = self.sf64;
            let why = |w: &str| format!("Fatal error: {from} value cannot be converted to {to} because {w}");
            self.code.get(la);
            if from == Type::Float {
                self.code.op(op::F64_PROMOTE_F32);
            }
            self.code.set(x);
            self.code.get(x).get(x).op(op::F64_NE).get(x).op(op::F64_ABS).f64(f64::INFINITY).op(op::F64_EQ);
            self.code.op(op::I32_OR);
            self.trap_if(&why("it is either infinite or NaN"));
            self.code.get(x).op(op::F64_TRUNC).set(x);
            let low = if signed { -(2f64.powi(bits as i32 - 1)) } else { 0.0 };
            self.code.get(x).f64(low).op(op::F64_LT);
            self.trap_if(&why("the result would be less than the minimum"));
            let high = 2f64.powi(if signed { bits as i32 - 1 } else { bits as i32 });
            self.code.get(x).f64(high).op(op::F64_GE);
            self.trap_if(&why("the result would be greater than the maximum"));
            self.code.get(x).op(if signed { op::I64_TRUNC_F64_S } else { op::I64_TRUNC_F64_U });
            return;
        }
        let (fbits, fsigned) = from.int_info().unwrap();
        let max = if bits >= 64 {
            if signed { i64::MAX } else { -1 }
        } else if signed {
            (1i64 << (bits - 1)) - 1
        } else {
            (1i64 << bits) - 1
        };
        let bits_msg = "Fatal error: Not enough bits to represent the passed value";
        match (fsigned, signed) {
            (true, false) => {
                self.code.get(la).i64(0).op(op::I64_LT_S);
                self.trap_if("Fatal error: Negative value is not representable");
                if bits < fbits {
                    self.code.get(la).i64(max).op(op::I64_GT_U);
                    self.trap_if(bits_msg);
                }
            }
            (true, true) if bits < fbits => {
                let min = -(1i64 << (bits - 1));
                self.code.get(la).i64(min).op(op::I64_LT_S).get(la).i64(max).op(op::I64_GT_S).op(op::I32_OR);
                self.trap_if(bits_msg);
            }
            (false, true) if bits <= fbits => {
                self.code.get(la).i64(max).op(op::I64_GT_U);
                self.trap_if(bits_msg);
            }
            (false, false) if bits < fbits => {
                self.code.get(la).i64(max).op(op::I64_GT_U);
                self.trap_if(bits_msg);
            }
            _ => {}
        }
        self.code.get(la);
    }
}
