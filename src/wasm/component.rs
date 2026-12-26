//! WASI 0.2 component output: wraps the core module that the backend
//! emits for WASI preview 1 in a component, together with a tiny adapter
//! (a few dozen bytes of code, written here) that implements the two
//! preview 1 functions the module imports, `fd_write` and `proc_exit`, on
//! top of `wasi:io/streams`, `wasi:cli/stdout`/`stderr` and
//! `wasi:cli/exit`. A program that reads standard input or its arguments
//! also gets `fd_read`, `args_sizes_get` and `args_get`, on top of
//! `wasi:cli/stdin` and `wasi:cli/environment`. The component exports
//! `wasi:cli/run`, so it runs under `wasmtime run`, jco and any other WASI
//! 0.2 host.
//!
//! The pieces, in the order the component instantiates them:
//!
//! 1. a core module that defines the linear memory (and the `realloc` the
//!    host calls to return lists);
//! 2. the WASI imports, lowered with that memory for their `list<u8>`
//!    arguments;
//! 3. the adapter, importing the memory and the lowered functions;
//! 4. the program, importing the memory and the adapter;
//! 5. its `_start`, lifted as `wasi:cli/run#run`.
//!
//! WASI functions the program imports itself (`@_extern(wasm)`) are
//! lowered in step 2 too, and passed to it in step 4.

use super::encode::{self, Code, Func, Import, ValType, op, uleb};
use super::wit;

const VERSION: &str = "@0.2.0";
/// Where the adapter has `blocking-write-and-flush` store its
/// `result<_, stream-error>` (12 bytes). Free scratch memory of the
/// program runtime (see `wasm.rs`).
const RETPTR: i32 = 16;
/// `blocking-write-and-flush` accepts at most this many bytes per call.
const MAX_WRITE: i32 = 4096;
/// `realloc` hands out memory from the address at `BUMP` up to the one at
/// `LIMIT` (and traps past it): the adapter points it at the buffer a read
/// fills, or at `ARGS` for the arguments. Free scratch memory of the
/// program runtime (see `runtime.swift`).
const BUMP: i32 = 13376;
const LIMIT: i32 = 13380;
const ARGS: i32 = 13392;
const ARGS_END: i32 = 16384;

/// A function the component exports: the core function `core`, lifted
/// with the given parameter names and primitive value types.
pub struct Export {
    pub core: String,
    pub name: String,
    pub params: Vec<(String, CompType)>,
    pub result: Option<CompType>,
    /// Strings cross the boundary: lifting needs the memory and `realloc`.
    pub strings: bool,
}

/// A parameter's or result's type: a primitive value type, a list of one
/// or a record of named ones (which the function type refers to by their
/// type index).
#[derive(Clone, PartialEq, Eq)]
pub enum CompType {
    Prim(u8),
    List(u8),
    /// The record's name and its fields.
    Record(String, Vec<(String, u8)>),
    /// The enum's name and its cases.
    Enum(String, Vec<String>),
    /// The variant's name and its cases, with their payload's type.
    Variant(String, Vec<(String, Option<u8>)>),
}

impl CompType {
    /// A record's or enum's name: those types are nominal.
    pub fn type_name(&self) -> Option<&str> {
        match self {
            CompType::Record(n, _) | CompType::Enum(n, _) | CompType::Variant(n, _) => Some(n),
            _ => None,
        }
    }
}

/// `name` in the component model's kebab case: `countWords` and
/// `count_words` become `count-words`.
pub fn kebab(name: &str) -> Result<String, String> {
    let mut out = String::new();
    let mut prev_lower = false;
    for ch in name.chars() {
        if ch == '_' || ch == '-' {
            if !out.is_empty() && !out.ends_with('-') {
                out.push('-');
            }
            prev_lower = false;
        } else if ch.is_ascii_uppercase() {
            if prev_lower {
                out.push('-');
            }
            out.push(ch.to_ascii_lowercase());
            prev_lower = false;
        } else if ch.is_ascii_lowercase() || ch.is_ascii_digit() {
            if ch.is_ascii_digit() && (out.is_empty() || out.ends_with('-')) {
                return Err(format!("the export name '{name}' in a component (a word may not start with a digit)"));
            }
            out.push(ch);
            prev_lower = true;
        } else {
            return Err(format!("the export name '{name}' in a component"));
        }
    }
    let out = out.trim_end_matches('-').to_string();
    if out.is_empty() {
        return Err(format!("the export name '{name}' in a component"));
    }
    Ok(out)
}

/// The WASI functions the adapter calls: the name it imports each by, the
/// interface (without its version) and the function.
const WRITE_IMPORTS: [(&str, &str, &str); 4] = [
    ("write", "wasi:io/streams", "[method]output-stream.blocking-write-and-flush"),
    ("get-stdout", "wasi:cli/stdout", "get-stdout"),
    ("get-stderr", "wasi:cli/stderr", "get-stderr"),
    ("exit", "wasi:cli/exit", "exit"),
];
const READ_IMPORTS: [(&str, &str, &str); 3] = [
    ("read", "wasi:io/streams", "[method]input-stream.blocking-read"),
    ("get-stdin", "wasi:cli/stdin", "get-stdin"),
    ("get-arguments", "wasi:cli/environment", "get-arguments"),
];
const CLOCK_IMPORTS: [(&str, &str, &str); 2] =
    [("monotonic-now", "wasi:clocks/monotonic-clock", "now"), ("wall-now", "wasi:clocks/wall-clock", "now")];

/// Builds the component around `core`, a module from
/// `core_module(_, true)` that imports its memory of `pages` pages; `io`
/// when it reads standard input or its arguments, `clocks` when it reads
/// the time (which implies `io`).
pub fn wrap(
    core: &[u8],
    program_imports: &[(&str, &str)],
    pages: u32,
    io: bool,
    clocks: bool,
    exports: &[Export],
) -> Vec<u8> {
    let io = io || clocks;
    let mut c = Component::default();
    c.out.extend_from_slice(b"\0asm\x0d\x00\x01\x00");

    // ---- the WASI imports.
    let mut wasi = WRITE_IMPORTS.to_vec();
    if io {
        wasi.extend(READ_IMPORTS);
    }
    if clocks {
        wasi.extend(CLOCK_IMPORTS);
    }
    // The memory module's `realloc` functions are the first core functions
    // (see below): the adapter's, if any, then the program's.
    let mut requests: Vec<wit::Request> = wasi
        .iter()
        .map(|(_, i, f)| wit::Request { interface: format!("{i}{VERSION}"), func: f.to_string(), realloc: 0 })
        .collect();
    requests.extend(program_imports.iter().map(|(i, f)| wit::Request {
        interface: i.to_string(),
        func: f.to_string(),
        realloc: io as u32,
    }));
    // The host writes lists it returns to the program to memory from the
    // program's own `cabi_realloc`.
    let allocates = program_imports.iter().any(|(i, f)| wit::allocates(i, f));
    let imports = wit::Imports::new(&mut c, &requests);

    // ---- core module 0 and instance 0: the memory (and realloc).
    c.core_module(&memory_module(pages, io, allocates));
    c.section(0x02, 1, vec![0x00, 0x00, 0x00]);
    c.alias_core_memory(0, "memory"); // core memory 0
    if io {
        c.alias_core_func(0, "realloc"); // core func 0
    }
    if allocates {
        c.alias_core_func(0, "program_realloc");
    }

    // ---- lowered WASI functions.
    let lowered = imports.lower(&mut c, &requests);

    // ---- core module 1: the adapter; core instances 1 (env), 2 (wasi), 3 (adapter).
    c.core_module(&adapter(io, clocks));
    // Core module 2: the program.
    c.core_module(core);
    let mut s = Vec::new();
    s.push(0x01); // 1: (instance (export "memory" (memory 0)))
    uleb(&mut s, 1);
    name(&mut s, "memory");
    s.extend([0x02, 0x00]);
    s.push(0x01); // 2: the adapter's lowered functions
    uleb(&mut s, wasi.len() as u64);
    for ((n, _, _), f) in wasi.iter().zip(&lowered) {
        name(&mut s, n);
        s.push(0x00);
        uleb(&mut s, *f as u64);
    }
    instantiate(&mut s, 1, &[("env", 1), ("wasi", 2)]); // 3: adapter
    // One instance per module the program imports from: 4, 5, ...
    let mut args = vec![("env", 1), ("wasi_snapshot_preview1", 3)];
    let own = &lowered[wasi.len()..];
    for (module, _) in program_imports {
        if args.iter().any(|(m, _)| m == module) {
            continue;
        }
        let funcs: Vec<(&str, u32)> =
            program_imports.iter().zip(own).filter(|((m, _), _)| m == module).map(|((_, f), i)| (*f, *i)).collect();
        s.push(0x01);
        uleb(&mut s, funcs.len() as u64);
        for (n, f) in funcs {
            name(&mut s, n);
            s.push(0x00);
            uleb(&mut s, f as u64);
        }
        args.push((module, args.len() as u32 + 2));
    }
    let program = args.len() as u32 + 2;
    instantiate(&mut s, 2, &args);
    c.section(0x02, program, s);
    if allocates {
        // Core module 3 puts `cabi_realloc` in the memory module's table.
        let table = c.alias_core_table(0, "table");
        let realloc = c.alias_core_func(program, "cabi_realloc");
        c.core_module(&FILL_TABLE);
        let mut s = vec![0x01, 0x02];
        name(&mut s, "table");
        s.push(0x01);
        uleb(&mut s, table as u64);
        name(&mut s, "realloc");
        s.push(0x00);
        uleb(&mut s, realloc as u64);
        instantiate(&mut s, 3, &[("", program + 1)]);
        c.section(0x02, 2, s);
    }

    // ---- export wasi:cli/run.
    let start = c.alias_core_func(program, "_start");
    // types: result, and func() -> result
    let result = c.types(1, vec![0x6a, 0x00, 0x00]);
    let mut t = vec![0x40, 0x00, 0x00];
    uleb(&mut t, result as u64);
    let run_type = c.types(1, t);
    let mut s = vec![0x00, 0x00]; // lift core func `start`
    uleb(&mut s, start as u64);
    s.push(0x00);
    uleb(&mut s, run_type as u64);
    let run = c.canon_lift(1, s);
    let mut s = vec![0x01, 0x01, 0x00]; // (instance (export "run" (func run)))
    name(&mut s, "run");
    s.push(0x01);
    uleb(&mut s, run as u64);
    let instance = c.instance(s);
    let mut s = vec![0x00];
    name(&mut s, &format!("wasi:cli/run{VERSION}"));
    s.push(0x05);
    uleb(&mut s, instance as u64);
    s.push(0x00);
    c.section(0x0b, 1, s);

    // ---- the `@_expose(wasm)` functions, lifted and exported.
    if !exports.is_empty() {
        let mut ts = Vec::new();
        let mut lifts = Vec::new();
        let cores: Vec<u32> = exports.iter().map(|e| c.alias_core_func(program, &e.core)).collect();
        let realloc = if exports.iter().any(|e| e.strings) { c.alias_core_func(program, "cabi_realloc") } else { 0 };
        // Records and enums are nominal: each is defined, then exported
        // under its name, and functions refer to the exported type. Then come the
        // list types and a function type per export.
        let base = c.next_type as u64;
        let mut records: Vec<&CompType> = Vec::new();
        let mut lists: Vec<&CompType> = Vec::new();
        for t in exports.iter().flat_map(|e| e.params.iter().map(|p| &p.1).chain(&e.result)) {
            match t {
                CompType::Record(..) | CompType::Enum(..) | CompType::Variant(..) if !records.contains(&t) => {
                    records.push(t)
                }
                CompType::List(_) if !lists.contains(&t) => lists.push(t),
                _ => {}
            }
        }
        if !records.is_empty() {
            let mut rs = Vec::new();
            for r in &records {
                match r {
                    CompType::Record(_, fields) => {
                        rs.push(0x72);
                        uleb(&mut rs, fields.len() as u64);
                        for (n, f) in fields {
                            name(&mut rs, n);
                            rs.push(*f);
                        }
                    }
                    CompType::Enum(_, cases) => {
                        rs.push(0x6d);
                        uleb(&mut rs, cases.len() as u64);
                        for n in cases {
                            name(&mut rs, n);
                        }
                    }
                    CompType::Variant(_, cases) => {
                        rs.push(0x71);
                        uleb(&mut rs, cases.len() as u64);
                        for (n, t) in cases {
                            name(&mut rs, n);
                            match t {
                                Some(t) => rs.extend([0x01, *t]),
                                None => rs.push(0x00),
                            }
                            rs.push(0x00); // no `refines`
                        }
                    }
                    _ => unreachable!(),
                }
            }
            c.types(records.len() as u32, rs);
            let mut s = Vec::new();
            for (i, r) in records.iter().enumerate() {
                let n = r.type_name().unwrap();
                s.push(0x00);
                name(&mut s, n);
                s.push(0x03); // a type
                uleb(&mut s, base + i as u64);
                s.push(0x00);
            }
            c.section(0x0b, records.len() as u32, s);
            c.next_type += records.len() as u32; // exporting a type defines another
        }
        let exported = base + records.len() as u64;
        let first_list = exported + records.len() as u64;
        for l in &lists {
            let CompType::List(el) = l else { unreachable!() };
            ts.extend([0x70, *el]);
        }
        let funcs = first_list + lists.len() as u64;
        let valtype = |ts: &mut Vec<u8>, t: &CompType| match t {
            CompType::Prim(p) => ts.push(*p),
            CompType::List(_) => uleb(ts, first_list + lists.iter().position(|x| *x == t).unwrap() as u64),
            CompType::Record(..) | CompType::Enum(..) | CompType::Variant(..) => {
                uleb(ts, exported + records.iter().position(|x| *x == t).unwrap() as u64)
            }
        };
        for (k, e) in exports.iter().enumerate() {
            ts.push(0x40);
            uleb(&mut ts, e.params.len() as u64);
            for (n, t) in &e.params {
                name(&mut ts, n);
                valtype(&mut ts, t);
            }
            match &e.result {
                Some(t) => {
                    ts.push(0x00);
                    valtype(&mut ts, t);
                }
                None => ts.extend([0x01, 0x00]),
            }
            lifts.extend([0x00, 0x00]);
            uleb(&mut lifts, cores[k] as u64);
            if e.strings {
                // (memory 0) (realloc cabi_realloc)
                lifts.extend([0x02, 0x03, 0x00, 0x04]);
                uleb(&mut lifts, realloc as u64);
            } else {
                lifts.push(0x00);
            }
            uleb(&mut lifts, funcs + k as u64);
        }
        c.types((lists.len() + exports.len()) as u32, ts);
        let first = c.canon_lift(exports.len() as u32, lifts);
        let mut s = Vec::new();
        for (k, e) in exports.iter().enumerate() {
            s.push(0x00);
            name(&mut s, &e.name);
            s.push(0x01);
            uleb(&mut s, first as u64 + k as u64);
            s.push(0x00);
        }
        c.section(0x0b, exports.len() as u32, s);
    }
    c.out
}

/// A component being encoded, with the next index of each kind of item.
#[derive(Default)]
pub struct Component {
    out: Vec<u8>,
    next_type: u32,
    next_func: u32,
    next_instance: u32,
    next_core_func: u32,
}

impl Component {
    /// A section of `count` entries.
    fn section(&mut self, id: u8, count: u32, body: Vec<u8>) {
        let mut b = Vec::new();
        uleb(&mut b, count as u64);
        b.extend(body);
        self.out.push(id);
        uleb(&mut self.out, b.len() as u64);
        self.out.extend(b);
    }

    /// Adds `count` types; returns the first one's index.
    pub fn types(&mut self, count: u32, body: Vec<u8>) -> u32 {
        self.section(0x07, count, body);
        self.next_type += count;
        self.next_type - count
    }

    /// Imports an instance of type `ty`; returns the instance's index.
    pub fn import(&mut self, n: &str, ty: u32) -> u32 {
        let mut s = vec![0x00];
        name(&mut s, n);
        s.push(0x05);
        uleb(&mut s, ty as u64);
        self.section(0x0a, 1, s);
        self.next_instance += 1;
        self.next_instance - 1
    }

    /// Defines an instance; returns its index.
    fn instance(&mut self, body: Vec<u8>) -> u32 {
        self.section(0x05, 1, body);
        self.next_instance += 1;
        self.next_instance - 1
    }

    /// `count` canonical definitions that make core functions (`canon
    /// lower`, `resource.drop`); returns the first one's index.
    pub fn canon_core(&mut self, count: u32, body: Vec<u8>) -> u32 {
        self.section(0x08, count, body);
        self.next_core_func += count;
        self.next_core_func - count
    }

    /// `count` lifted core functions; returns the first one's index.
    fn canon_lift(&mut self, count: u32, body: Vec<u8>) -> u32 {
        self.section(0x08, count, body);
        self.next_func += count;
        self.next_func - count
    }

    /// Aliases export `n` of component instance `inst` (sort 0x01 func,
    /// 0x03 type).
    fn alias_export(&mut self, sort: u8, inst: u32, n: &str) {
        let mut s = vec![sort, 0x00];
        uleb(&mut s, inst as u64);
        name(&mut s, n);
        self.section(0x06, 1, s);
    }

    /// The type that instance `inst` exports as `n`.
    pub fn alias_type(&mut self, inst: u32, n: &str) -> u32 {
        self.alias_export(0x03, inst, n);
        self.next_type += 1;
        self.next_type - 1
    }

    /// The function that instance `inst` exports as `n`.
    pub fn alias_func(&mut self, inst: u32, n: &str) -> u32 {
        self.alias_export(0x01, inst, n);
        self.next_func += 1;
        self.next_func - 1
    }

    /// Aliases export `n` of core instance `inst` (core sort 0x00 func,
    /// 0x01 table, 0x02 memory).
    fn alias_core_export(&mut self, sort: u8, inst: u32, n: &str) {
        let mut s = vec![0x00, sort, 0x01];
        uleb(&mut s, inst as u64);
        name(&mut s, n);
        self.section(0x06, 1, s);
    }

    fn alias_core_memory(&mut self, inst: u32, n: &str) {
        self.alias_core_export(0x02, inst, n);
    }

    /// The only core table there is.
    fn alias_core_table(&mut self, inst: u32, n: &str) -> u32 {
        self.alias_core_export(0x01, inst, n);
        0
    }

    fn alias_core_func(&mut self, inst: u32, n: &str) -> u32 {
        self.alias_core_export(0x00, inst, n);
        self.next_core_func += 1;
        self.next_core_func - 1
    }

    fn core_module(&mut self, m: &[u8]) {
        self.out.push(0x01);
        uleb(&mut self.out, m.len() as u64);
        self.out.extend_from_slice(m);
    }
}

pub fn name(out: &mut Vec<u8>, s: &str) {
    uleb(out, s.len() as u64);
    out.extend_from_slice(s.as_bytes());
}

/// A core instance that instantiates `module` with instance arguments.
fn instantiate(out: &mut Vec<u8>, module: u32, args: &[(&str, u32)]) {
    out.push(0x00);
    uleb(out, module as u64);
    uleb(out, args.len() as u64);
    for (n, i) in args {
        name(out, n);
        out.push(0x12);
        uleb(out, *i as u64);
    }
}

/// Puts the program's `cabi_realloc` where `program_realloc` finds it:
///
/// ```wat
/// (module
///   (import "" "table" (table 1 funcref))
///   (import "" "realloc" (func (param i32 i32 i32 i32) (result i32)))
///   (elem (i32.const 0) func 0))
/// ```
const FILL_TABLE: [u8; 53] = *b"\0asm\x01\0\0\0\
    \x01\x09\x01\x60\x04\x7f\x7f\x7f\x7f\x01\x7f\
    \x02\x17\x02\x00\x05table\x01\x70\x00\x01\x00\x07realloc\x00\x00\
    \x09\x07\x01\x00\x41\x00\x0b\x01\x00";

/// `(module (memory (export "memory") pages))`, with `realloc` when `io`.
/// With `program`, also `program_realloc`, for the memory of results the
/// program gets: it calls the program's `cabi_realloc`, which is only
/// instantiated later, through a table.
fn memory_module(pages: u32, io: bool, program: bool) -> Vec<u8> {
    use ValType::*;
    let mut m = encode::Module { pages, ..Default::default() };
    if io {
        // realloc(old, old_size, align, size): the next `size` bytes at
        // `BUMP`, aligned; a trap past `LIMIT`.
        let (align, size, p) = (2, 3, 4);
        let mut c = Code::default();
        c.i32(BUMP).mem(op::I32_LOAD, 2, 0).get(align).op(op::I32_ADD).i32(1).op(op::I32_SUB);
        c.i32(0).get(align).op(op::I32_SUB).op(op::I32_AND).set(p);
        c.get(p).get(size).op(op::I32_ADD).i32(LIMIT).mem(op::I32_LOAD, 2, 0).op(op::I32_GT_U);
        c.if_().op(op::UNREACHABLE).end();
        c.i32(BUMP).get(p).get(size).op(op::I32_ADD).mem(op::I32_STORE, 2, 0);
        c.get(p);
        m.funcs.push(Func { params: vec![I32; 4], results: vec![I32], locals: vec![I32], code: c });
        m.exports.push(("realloc".into(), 0));
    }
    if program {
        let mut c = Code::default();
        c.get(0).get(1).get(2).get(3).i32(0).call_indirect(0);
        m.exports.push(("program_realloc".into(), m.funcs.len() as u32));
        m.funcs.push(Func { params: vec![I32; 4], results: vec![I32], locals: vec![], code: c });
        m.types.push((vec![I32; 4], vec![I32]));
        m.export_table = true;
    }
    m.encode()
}

/// The preview 1 adapter: `fd_write` (stdout and stderr only, which is all
/// the program runtime writes to) and `proc_exit`; with `io`, `fd_read`
/// (stdin only, into the first buffer), `args_sizes_get` and `args_get`;
/// with `clocks` (which needs `io`), `clock_time_get`.
fn adapter(io: bool, clocks: bool) -> Vec<u8> {
    use ValType::*;
    const WRITE: u32 = 0;
    const GET_STDOUT: u32 = 1;
    const GET_STDERR: u32 = 2;
    const EXIT: u32 = 3;
    // Globals 0 and 1 cache the stdout and stderr handles (0 is never a
    // valid handle).
    let imp = |n: &str, params: Vec<ValType>, results: Vec<ValType>| Import {
        module: "wasi".into(),
        name: n.into(),
        params,
        results,
    };

    // fd_write(fd, iovs, iovs_len, nwritten) -> errno
    let (fd, iovs, iovs_len, nwritten, total, ptr, len, handle, n, err) = (0, 1, 2, 3, 4, 5, 6, 7, 8, 9);
    let mut c = Code::default();
    for (g, getter, which) in [(0, GET_STDOUT, 1), (1, GET_STDERR, 2)] {
        c.get(fd).i32(which).op(op::I32_EQ).if_();
        c.global_get(g).op(op::I32_EQZ).if_().call(getter).global_set(g).end();
        c.global_get(g).set(handle);
        c.end();
    }
    c.get(handle).op(op::I32_EQZ).if_().i32(8).op(op::RETURN).end(); // EBADF
    c.block().loop_();
    c.get(iovs_len).op(op::I32_EQZ).br_if(1);
    c.get(iovs).mem(op::I32_LOAD, 2, 0).set(ptr);
    c.get(iovs).mem(op::I32_LOAD, 2, 4).set(len);
    c.get(total).get(len).op(op::I32_ADD).set(total);
    c.block().loop_();
    c.get(len).op(op::I32_EQZ).br_if(1);
    c.get(len).i32(MAX_WRITE).get(len).i32(MAX_WRITE).op(op::I32_LT_U).op(op::SELECT).set(n);
    c.get(handle).get(ptr).get(n).i32(RETPTR).call(WRITE);
    c.i32(RETPTR).mem(op::I32_LOAD8_U, 0, 0).if_().i32(1).set(err).end();
    c.get(ptr).get(n).op(op::I32_ADD).set(ptr);
    c.get(len).get(n).op(op::I32_SUB).set(len);
    c.br(0).end().end();
    c.get(iovs).i32(8).op(op::I32_ADD).set(iovs);
    c.get(iovs_len).i32(1).op(op::I32_SUB).set(iovs_len);
    c.br(0).end().end();
    c.get(nwritten).get(total).mem(op::I32_STORE, 2, 0);
    c.i32(29).i32(0).get(err).op(op::SELECT); // EIO on a failed write
    let fd_write = Func { params: vec![I32; 4], results: vec![I32], locals: vec![I32; 6], code: c };

    // proc_exit(code): wasi:cli/exit 0.2.0 only knows success and failure.
    let mut c = Code::default();
    c.get(0).i32(0).op(op::I32_NE).call(EXIT).op(op::UNREACHABLE);
    let proc_exit = Func { params: vec![I32], results: vec![], locals: vec![], code: c };

    let mut m = encode::Module {
        imports: vec![
            imp("write", vec![I32; 4], vec![]),
            imp("get-stdout", vec![], vec![I32]),
            imp("get-stderr", vec![], vec![I32]),
            imp("exit", vec![I32], vec![]),
        ],
        funcs: vec![fd_write, proc_exit],
        globals: vec![I32, I32, I32],
        pages: 0,
        import_memory: true,
        exports: vec![("fd_write".into(), 4), ("proc_exit".into(), 5)],
        ..Default::default()
    };
    if io {
        const READ: u32 = 4;
        const GET_STDIN: u32 = 5;
        const GET_ARGUMENTS: u32 = 6;
        m.imports.push(imp("read", vec![I32, I64, I32], vec![]));
        m.imports.push(imp("get-stdin", vec![], vec![I32]));
        m.imports.push(imp("get-arguments", vec![I32], vec![]));
        // Function indices now count 7 imports.
        m.exports = vec![("fd_write".into(), 7), ("proc_exit".into(), 8)];

        // fd_read(fd, iovs, iovs_len, nread) -> errno: the host's list is
        // allocated right in the first buffer (global 2 caches stdin).
        let (fd, iovs, _, nread, ptr, len) = (0, 1, 2, 3, 4, 5);
        let mut c = Code::default();
        c.get(fd).if_().i32(8).op(op::RETURN).end(); // EBADF
        c.global_get(2).op(op::I32_EQZ).if_().call(GET_STDIN).global_set(2).end();
        c.get(iovs).mem(op::I32_LOAD, 2, 0).set(ptr);
        c.get(iovs).mem(op::I32_LOAD, 2, 4).set(len);
        c.i32(BUMP).get(ptr).mem(op::I32_STORE, 2, 0);
        c.i32(LIMIT).get(ptr).get(len).op(op::I32_ADD).mem(op::I32_STORE, 2, 0);
        c.global_get(2).get(len).op(op::I64_EXTEND_I32_U).i32(RETPTR).call(READ);
        // ok: the list's length; closed or failed: the end of the input.
        c.get(nread).i32(0).i32(RETPTR).mem(op::I32_LOAD, 2, 8);
        c.i32(RETPTR).mem(op::I32_LOAD8_U, 0, 0).op(op::SELECT).mem(op::I32_STORE, 2, 0);
        c.i32(0);
        m.funcs.push(Func { params: vec![I32; 4], results: vec![I32], locals: vec![I32; 2], code: c });

        // The arguments, as a list of (ptr, len) at RETPTR's address.
        let get_args = |c: &mut Code| {
            c.i32(BUMP).i32(ARGS).mem(op::I32_STORE, 2, 0);
            c.i32(LIMIT).i32(ARGS_END).mem(op::I32_STORE, 2, 0);
            c.i32(RETPTR).call(GET_ARGUMENTS);
        };

        // args_sizes_get(argc, size) -> errno
        let (argc, size, list, i, total) = (0, 1, 2, 3, 4);
        let mut c = Code::default();
        get_args(&mut c);
        c.i32(RETPTR).mem(op::I32_LOAD, 2, 0).set(list);
        c.get(argc).i32(RETPTR).mem(op::I32_LOAD, 2, 4).mem(op::I32_STORE, 2, 0);
        c.block().loop_();
        c.get(i).get(argc).mem(op::I32_LOAD, 2, 0).op(op::I32_GE_U).br_if(1);
        c.get(total).get(list).get(i).i32(3).op(op::I32_SHL).op(op::I32_ADD).mem(op::I32_LOAD, 2, 4);
        c.op(op::I32_ADD).i32(1).op(op::I32_ADD).set(total);
        c.get(i).i32(1).op(op::I32_ADD).set(i);
        c.br(0).end().end();
        c.get(size).get(total).mem(op::I32_STORE, 2, 0);
        c.i32(0);
        m.funcs.push(Func { params: vec![I32; 2], results: vec![I32], locals: vec![I32; 3], code: c });

        // args_get(argv, buf) -> errno
        let (argv, buf, list, n, i, j, src, len) = (0, 1, 2, 3, 4, 5, 6, 7);
        let mut c = Code::default();
        get_args(&mut c);
        c.i32(RETPTR).mem(op::I32_LOAD, 2, 0).set(list);
        c.i32(RETPTR).mem(op::I32_LOAD, 2, 4).set(n);
        c.block().loop_();
        c.get(i).get(n).op(op::I32_GE_U).br_if(1);
        c.get(list).get(i).i32(3).op(op::I32_SHL).op(op::I32_ADD).mem(op::I32_LOAD, 2, 0).set(src);
        c.get(list).get(i).i32(3).op(op::I32_SHL).op(op::I32_ADD).mem(op::I32_LOAD, 2, 4).set(len);
        c.get(argv).get(i).i32(2).op(op::I32_SHL).op(op::I32_ADD).get(buf).mem(op::I32_STORE, 2, 0);
        c.i32(0).set(j);
        c.block().loop_();
        c.get(j).get(len).op(op::I32_GE_U).br_if(1);
        c.get(buf).get(j).op(op::I32_ADD).get(src).get(j).op(op::I32_ADD).mem(op::I32_LOAD8_U, 0, 0);
        c.mem(op::I32_STORE8, 0, 0);
        c.get(j).i32(1).op(op::I32_ADD).set(j);
        c.br(0).end().end();
        c.get(buf).get(len).op(op::I32_ADD).i32(0).mem(op::I32_STORE8, 0, 0);
        c.get(buf).get(len).op(op::I32_ADD).i32(1).op(op::I32_ADD).set(buf);
        c.get(i).i32(1).op(op::I32_ADD).set(i);
        c.br(0).end().end();
        c.i32(0);
        m.funcs.push(Func { params: vec![I32; 2], results: vec![I32], locals: vec![I32; 6], code: c });
        m.exports.extend([("fd_read".into(), 9), ("args_sizes_get".into(), 10), ("args_get".into(), 11)]);
    }
    if clocks {
        const MONOTONIC_NOW: u32 = 7;
        const WALL_NOW: u32 = 8;
        m.imports.push(imp("monotonic-now", vec![], vec![I64]));
        m.imports.push(imp("wall-now", vec![I32], vec![]));
        // Function indices now count 9 imports.
        for e in &mut m.exports {
            e.1 += 2;
        }
        // clock_time_get(id, precision, time) -> errno: id 0 is the wall
        // clock (a datetime record at RETPTR), anything else monotonic.
        let (id, time) = (0, 2);
        let mut c = Code::default();
        c.get(time).get(id).op(op::I32_EQZ).if_value(I64);
        c.i32(RETPTR).call(WALL_NOW);
        c.i32(RETPTR).mem(op::I64_LOAD, 3, 0).i64(1_000_000_000).op(op::I64_MUL);
        c.i32(RETPTR).mem(op::I64_LOAD32_U, 2, 8).op(op::I64_ADD);
        c.else_().call(MONOTONIC_NOW).end();
        c.mem(op::I64_STORE, 3, 0);
        c.i32(0);
        m.funcs.push(Func { params: vec![I32, I64, I32], results: vec![I32], locals: vec![], code: c });
        m.exports.push(("clock_time_get".into(), 14));
    }
    m.encode()
}
