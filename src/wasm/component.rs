//! WASI 0.2 component output: wraps the core module that the backend
//! emits for WASI preview 1 in a component, together with a tiny adapter
//! (a few dozen bytes of code, written here) that implements the two
//! preview 1 functions the module imports, `fd_write` and `proc_exit`, on
//! top of `wasi:io/streams`, `wasi:cli/stdout`/`stderr` and
//! `wasi:cli/exit`. The component exports `wasi:cli/run`, so it runs under
//! `wasmtime run`, jco and any other WASI 0.2 host.
//!
//! The pieces, in the order the component instantiates them:
//!
//! 1. a core module that only defines the linear memory;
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

/// Builds the component around `core`, a module from
/// `core_module(_, true)` that imports its memory of `pages` pages.
pub fn wrap(core: &[u8], pages: u32) -> Vec<u8> {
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
    instance_type(&mut t, 11);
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

    // ---- core module 0 and instance 0: the memory.
    c.core_module(&memory_module(pages));
    c.section(0x02, 1, vec![0x00, 0x00, 0x00]);
    c.alias_core_export(0x02, 0, "memory"); // core memory 0

    // ---- lowered WASI functions: core funcs 0..4.
    c.alias_export(0x01, 1, "[method]output-stream.blocking-write-and-flush"); // func 0
    c.alias_export(0x01, 2, "get-stdout"); // func 1
    c.alias_export(0x01, 3, "get-stderr"); // func 2
    c.alias_export(0x01, 4, "exit"); // func 3
    let mut s = Vec::new();
    s.extend([0x01, 0x00, 0x00, 0x01, 0x03, 0x00]); // lower func 0 (memory 0)
    for f in 1..4 {
        s.extend([0x01, 0x00, f, 0x00]);
    }
    c.section(0x08, 4, s);

    // ---- core module 1: the adapter; core instances 1 (env), 2 (wasi), 3 (adapter).
    c.core_module(&adapter());
    // Core module 2: the program.
    c.core_module(core);
    let mut s = Vec::new();
    s.push(0x01); // 1: (instance (export "memory" (memory 0)))
    uleb(&mut s, 1);
    name(&mut s, "memory");
    s.extend([0x02, 0x00]);
    s.push(0x01); // 2: the lowered functions
    uleb(&mut s, 4);
    for (i, n) in ["write", "get-stdout", "get-stderr", "exit"].into_iter().enumerate() {
        name(&mut s, n);
        s.extend([0x00, i as u8]);
    }
    instantiate(&mut s, 1, &[("env", 1), ("wasi", 2)]); // 3: adapter
    instantiate(&mut s, 2, &[("env", 1), ("wasi_snapshot_preview1", 3)]); // 4: program
    c.section(0x02, 4, s);

    // ---- export wasi:cli/run.
    c.alias_core_export(0x00, 4, "_start"); // core func 4
    c.types(2, vec![0x6a, 0x00, 0x00, 0x40, 0x00, 0x00, 0x07]); // type 7: result; 8: func() -> 7
    c.section(0x08, 1, vec![0x00, 0x00, 0x04, 0x00, 0x08]); // func 4 = lift core func 4
    let mut s = vec![0x01, 0x01, 0x00]; // instance 5: (export "run" (func 4))
    name(&mut s, "run");
    s.extend([0x01, 0x04]);
    c.section(0x05, 1, s);
    let mut s = vec![0x00];
    name(&mut s, &format!("wasi:cli/run{VERSION}"));
    s.extend([0x05, 0x05, 0x00]);
    c.section(0x0b, 1, s);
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

/// `(module (memory (export "memory") pages))`
fn memory_module(pages: u32) -> Vec<u8> {
    let mut m = b"\0asm\x01\0\0\0".to_vec();
    let mut s = vec![0x01, 0x00];
    uleb(&mut s, pages as u64);
    m.push(0x05);
    uleb(&mut m, s.len() as u64);
    m.extend(s);
    let mut s = vec![0x01];
    name(&mut s, "memory");
    s.extend([0x02, 0x00]);
    m.push(0x07);
    uleb(&mut m, s.len() as u64);
    m.extend(s);
    m
}

/// The preview 1 adapter: `fd_write` (stdout and stderr only, which is all
/// the program runtime writes to) and `proc_exit`.
fn adapter() -> Vec<u8> {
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

    encode::Module {
        imports: vec![
            imp("write", vec![I32; 4], vec![]),
            imp("get-stdout", vec![], vec![I32]),
            imp("get-stderr", vec![], vec![I32]),
            imp("exit", vec![I32], vec![]),
        ],
        funcs: vec![fd_write, proc_exit],
        globals: vec![I32, I32],
        pages: 0,
        import_memory: true,
        exports: vec![("fd_write".into(), 4), ("proc_exit".into(), 5)],
        ..Default::default()
    }
    .encode()
}
