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

use super::encode::{self, Code, Func, Import, ValType, op, uleb};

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

/// Builds the component around `core`, a module from
/// `core_module(_, true)` that imports its memory of `pages` pages; `io`
/// when it reads standard input or its arguments, `clocks` when it reads
/// the time (which implies `io`).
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

pub fn wrap(core: &[u8], pages: u32, io: bool, clocks: bool, exports: &[Export]) -> Vec<u8> {
    let io = io || clocks;
    let mut c = Component::default();
    c.out.extend_from_slice(b"\0asm\x0d\x00\x01\x00");

    // ---- imports: wasi:io/error, wasi:io/streams, wasi:cli/{stdout,stderr,exit}
    // type 0: (instance (export "error" (type (sub resource))))
    let mut t = Vec::new();
    instance_type(&mut t, 1);
    export_decl(&mut t, "error", &[0x03, 0x01]);
    c.types(1, t);
    c.import(&format!("wasi:io/error{VERSION}"), 0); // instance 0
    c.alias_export(0x03, 0, "error"); // type 1 = error

    // type 2: the slice of wasi:io/streams we use.
    let mut t = Vec::new();
    instance_type(&mut t, if io { 16 } else { 11 });
    t.extend([0x02, 0x03, 0x02, 0x01, 0x01]); // 0: alias outer 1 type 1 (error)
    export_decl(&mut t, "error", &[0x03, 0x00, 0x00]); // 1: eq 0
    export_decl(&mut t, "output-stream", &[0x03, 0x01]); // 2: sub resource
    t.extend([0x01, 0x69, 0x01]); // 3: own<error>
    t.extend([0x01, 0x71, 0x02]); // 4: variant stream-error
    name(&mut t, "last-operation-failed");
    t.extend([0x01, 0x03, 0x00]);
    name(&mut t, "closed");
    t.extend([0x00, 0x00]);
    export_decl(&mut t, "stream-error", &[0x03, 0x00, 0x04]); // 5: eq 4
    t.extend([0x01, 0x68, 0x02]); // 6: borrow<output-stream>
    t.extend([0x01, 0x70, 0x7d]); // 7: list<u8>
    t.extend([0x01, 0x6a, 0x00, 0x01, 0x05]); // 8: result<_, stream-error>
    t.extend([0x01, 0x40, 0x02]); // 9: func(self, contents) -> 8
    name(&mut t, "self");
    t.push(0x06);
    name(&mut t, "contents");
    t.extend([0x07, 0x00, 0x08]);
    export_decl(&mut t, "[method]output-stream.blocking-write-and-flush", &[0x01, 0x09]);
    if io {
        export_decl(&mut t, "input-stream", &[0x03, 0x01]); // 10: sub resource
        t.extend([0x01, 0x68, 0x0a]); // 11: borrow<input-stream>
        t.extend([0x01, 0x6a, 0x01, 0x07, 0x01, 0x05]); // 12: result<list<u8>, stream-error>
        t.extend([0x01, 0x40, 0x02]); // 13: func(self, len: u64) -> 12
        name(&mut t, "self");
        t.push(0x0b);
        name(&mut t, "len");
        t.extend([0x77, 0x00, 0x0c]);
        export_decl(&mut t, "[method]input-stream.blocking-read", &[0x01, 0x0d]);
    }
    c.types(1, t);
    c.import(&format!("wasi:io/streams{VERSION}"), 2); // instance 1
    c.alias_export(0x03, 1, "output-stream"); // type 3

    // types 4 and 5: wasi:cli/stdout and wasi:cli/stderr.
    for (i, which) in ["stdout", "stderr"].into_iter().enumerate() {
        let mut t = Vec::new();
        instance_type(&mut t, 5);
        t.extend([0x02, 0x03, 0x02, 0x01, 0x03]); // 0: alias outer 1 type 3
        export_decl(&mut t, "output-stream", &[0x03, 0x00, 0x00]); // 1: eq 0
        t.extend([0x01, 0x69, 0x01]); // 2: own<output-stream>
        t.extend([0x01, 0x40, 0x00, 0x00, 0x02]); // 3: func() -> 2
        export_decl(&mut t, &format!("get-{which}"), &[0x01, 0x03]);
        c.types(1, t);
        c.import(&format!("wasi:cli/{which}{VERSION}"), 4 + i as u32); // instances 2, 3
    }

    // type 6: wasi:cli/exit.
    let mut t = Vec::new();
    instance_type(&mut t, 3);
    t.extend([0x01, 0x6a, 0x00, 0x00]); // 0: result
    t.extend([0x01, 0x40, 0x01]); // 1: func(status: result)
    name(&mut t, "status");
    t.extend([0x00, 0x01, 0x00]);
    export_decl(&mut t, "exit", &[0x01, 0x01]);
    c.types(1, t);
    c.import(&format!("wasi:cli/exit{VERSION}"), 6); // instance 4

    let mut types = 7;
    if io {
        c.alias_export(0x03, 1, "input-stream"); // type 7
        // type 8: wasi:cli/stdin.
        let mut t = Vec::new();
        instance_type(&mut t, 5);
        t.extend([0x02, 0x03, 0x02, 0x01, 0x07]); // 0: alias outer 1 type 7
        export_decl(&mut t, "input-stream", &[0x03, 0x00, 0x00]); // 1: eq 0
        t.extend([0x01, 0x69, 0x01]); // 2: own<input-stream>
        t.extend([0x01, 0x40, 0x00, 0x00, 0x02]); // 3: func() -> 2
        export_decl(&mut t, "get-stdin", &[0x01, 0x03]);
        c.types(1, t);
        c.import(&format!("wasi:cli/stdin{VERSION}"), 8); // instance 5
        // type 9: wasi:cli/environment's get-arguments.
        let mut t = Vec::new();
        instance_type(&mut t, 3);
        t.extend([0x01, 0x70, 0x73]); // 0: list<string>
        t.extend([0x01, 0x40, 0x00, 0x00, 0x00]); // 1: func() -> 0
        export_decl(&mut t, "get-arguments", &[0x01, 0x01]);
        c.types(1, t);
        c.import(&format!("wasi:cli/environment{VERSION}"), 9); // instance 6
        types = 10;
    }
    if clocks {
        // type 10: wasi:clocks/monotonic-clock's now (an `instant` is a u64).
        let mut t = Vec::new();
        instance_type(&mut t, 2);
        t.extend([0x01, 0x40, 0x00, 0x00, 0x77]); // 0: func() -> u64
        export_decl(&mut t, "now", &[0x01, 0x00]);
        c.types(1, t);
        c.import(&format!("wasi:clocks/monotonic-clock{VERSION}"), 10); // instance 7
        // type 11: wasi:clocks/wall-clock's now.
        let mut t = Vec::new();
        instance_type(&mut t, 4);
        t.extend([0x01, 0x72, 0x02]); // 0: record datetime
        name(&mut t, "seconds");
        t.push(0x77);
        name(&mut t, "nanoseconds");
        t.push(0x79);
        export_decl(&mut t, "datetime", &[0x03, 0x00, 0x00]); // 1: eq 0
        t.extend([0x01, 0x40, 0x00, 0x00, 0x01]); // 2: func() -> 1
        export_decl(&mut t, "now", &[0x01, 0x02]);
        c.types(1, t);
        c.import(&format!("wasi:clocks/wall-clock{VERSION}"), 11); // instance 8
        types = 12;
    }

    // ---- core module 0 and instance 0: the memory (and realloc).
    c.core_module(&memory_module(pages, io));
    c.section(0x02, 1, vec![0x00, 0x00, 0x00]);
    c.alias_core_export(0x02, 0, "memory"); // core memory 0
    if io {
        c.alias_core_export(0x00, 0, "realloc"); // core func 0
    }
    let first = io as u8; // the first lowered core func

    // ---- lowered WASI functions.
    c.alias_export(0x01, 1, "[method]output-stream.blocking-write-and-flush"); // func 0
    c.alias_export(0x01, 2, "get-stdout"); // func 1
    c.alias_export(0x01, 3, "get-stderr"); // func 2
    c.alias_export(0x01, 4, "exit"); // func 3
    let mut s = Vec::new();
    s.extend([0x01, 0x00, 0x00, 0x01, 0x03, 0x00]); // lower func 0 (memory 0)
    for f in 1..4 {
        s.extend([0x01, 0x00, f, 0x00]);
    }
    let mut lowered = vec!["write", "get-stdout", "get-stderr", "exit"];
    if io {
        c.alias_export(0x01, 1, "[method]input-stream.blocking-read"); // func 4
        c.alias_export(0x01, 5, "get-stdin"); // func 5
        c.alias_export(0x01, 6, "get-arguments"); // func 6
        // memory 0 and realloc (core func 0)
        s.extend([0x01, 0x00, 0x04, 0x02, 0x03, 0x00, 0x04, 0x00]);
        s.extend([0x01, 0x00, 0x05, 0x00]);
        s.extend([0x01, 0x00, 0x06, 0x02, 0x03, 0x00, 0x04, 0x00]);
        lowered.extend(["read", "get-stdin", "get-arguments"]);
    }
    if clocks {
        c.alias_export(0x01, 7, "now"); // func 7
        c.alias_export(0x01, 8, "now"); // func 8
        s.extend([0x01, 0x00, 0x07, 0x00]);
        s.extend([0x01, 0x00, 0x08, 0x01, 0x03, 0x00]); // memory 0 for the record
        lowered.extend(["monotonic-now", "wall-now"]);
    }
    c.section(0x08, lowered.len() as u32, s);

    // ---- core module 1: the adapter; core instances 1 (env), 2 (wasi), 3 (adapter).
    c.core_module(&adapter(io, clocks));
    // Core module 2: the program.
    c.core_module(core);
    let mut s = Vec::new();
    s.push(0x01); // 1: (instance (export "memory" (memory 0)))
    uleb(&mut s, 1);
    name(&mut s, "memory");
    s.extend([0x02, 0x00]);
    s.push(0x01); // 2: the lowered functions
    uleb(&mut s, lowered.len() as u64);
    for (i, n) in lowered.iter().enumerate() {
        name(&mut s, n);
        s.extend([0x00, first + i as u8]);
    }
    instantiate(&mut s, 1, &[("env", 1), ("wasi", 2)]); // 3: adapter
    instantiate(&mut s, 2, &[("env", 1), ("wasi_snapshot_preview1", 3)]); // 4: program
    c.section(0x02, 4, s);

    // ---- export wasi:cli/run.
    let start = first + lowered.len() as u8;
    c.alias_core_export(0x00, 4, "_start"); // core func `start`
    // types: result, and func() -> result
    c.types(2, vec![0x6a, 0x00, 0x00, 0x40, 0x00, 0x00, types]);
    let run = lowered.len() as u8; // component func: lift core func `start`
    c.section(0x08, 1, vec![0x00, 0x00, start, 0x00, types + 1]);
    let instance = if clocks {
        9
    } else if io {
        7
    } else {
        5
    };
    let mut s = vec![0x01, 0x01, 0x00]; // (instance (export "run" (func run)))
    name(&mut s, "run");
    s.extend([0x01, run]);
    c.section(0x05, 1, s);
    let mut s = vec![0x00];
    name(&mut s, &format!("wasi:cli/run{VERSION}"));
    s.extend([0x05, instance, 0x00]);
    c.section(0x0b, 1, s);

    // ---- the `@_expose(wasm)` functions, lifted and exported.
    if !exports.is_empty() {
        let mut ts = Vec::new();
        let mut lifts = Vec::new();
        for e in exports {
            c.alias_core_export(0x00, 4, &e.core); // core func start + 1 + k
        }
        // core func start + 1 + exports.len()
        let realloc = start as u64 + 1 + exports.len() as u64;
        if exports.iter().any(|e| e.strings) {
            c.alias_core_export(0x00, 4, "cabi_realloc");
        }
        // Records and enums are nominal: each is defined, then exported
        // under its name, and functions refer to the exported type. Then come the
        // list types and a function type per export.
        let base = types as u64 + 2;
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
            uleb(&mut lifts, start as u64 + 1 + k as u64);
            if e.strings {
                // (memory 0) (realloc cabi_realloc)
                lifts.extend([0x02, 0x03, 0x00, 0x04]);
                uleb(&mut lifts, realloc);
            } else {
                lifts.push(0x00);
            }
            uleb(&mut lifts, funcs + k as u64);
        }
        c.types((lists.len() + exports.len()) as u32, ts);
        c.section(0x08, exports.len() as u32, lifts);
        let mut s = Vec::new();
        for (k, e) in exports.iter().enumerate() {
            s.push(0x00);
            name(&mut s, &e.name);
            s.push(0x01);
            uleb(&mut s, run as u64 + 1 + k as u64);
            s.push(0x00);
        }
        c.section(0x0b, exports.len() as u32, s);
    }
    c.out
}

#[derive(Default)]
struct Component {
    out: Vec<u8>,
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

    fn types(&mut self, count: u32, body: Vec<u8>) {
        self.section(0x07, count, body);
    }

    /// Imports an instance of type `ty`.
    fn import(&mut self, n: &str, ty: u32) {
        let mut s = vec![0x00];
        name(&mut s, n);
        s.push(0x05);
        uleb(&mut s, ty as u64);
        self.section(0x0a, 1, s);
    }

    /// Aliases export `n` of component instance `inst` (sort 0x01 func,
    /// 0x03 type).
    fn alias_export(&mut self, sort: u8, inst: u32, n: &str) {
        let mut s = vec![sort, 0x00];
        uleb(&mut s, inst as u64);
        name(&mut s, n);
        self.section(0x06, 1, s);
    }

    /// Aliases export `n` of core instance `inst` (core sort 0x00 func,
    /// 0x02 memory).
    fn alias_core_export(&mut self, sort: u8, inst: u32, n: &str) {
        let mut s = vec![0x00, sort, 0x01];
        uleb(&mut s, inst as u64);
        name(&mut s, n);
        self.section(0x06, 1, s);
    }

    fn core_module(&mut self, m: &[u8]) {
        self.out.push(0x01);
        uleb(&mut self.out, m.len() as u64);
        self.out.extend_from_slice(m);
    }
}

fn name(out: &mut Vec<u8>, s: &str) {
    uleb(out, s.len() as u64);
    out.extend_from_slice(s.as_bytes());
}

fn instance_type(out: &mut Vec<u8>, decls: u32) {
    out.push(0x42);
    uleb(out, decls as u64);
}

fn export_decl(out: &mut Vec<u8>, n: &str, desc: &[u8]) {
    out.extend([0x04, 0x00]);
    name(out, n);
    out.extend_from_slice(desc);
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

/// `(module (memory (export "memory") pages))`, with `realloc` when `io`.
fn memory_module(pages: u32, io: bool) -> Vec<u8> {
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
