//! LLVM backend: compiles tinyIR (with the runtime library linked in,
//! `ir::rt::link`) to textual LLVM IR, which clang optimizes and compiles
//! together with a small C runtime ([`RUNTIME_C`]). It is the backend for
//! release builds: Cranelift compiles fast, LLVM makes fast code.
//!
//! The generated code keeps the memory model of the other tinyIR
//! backends: addresses are offsets into one linear memory (a 4 GiB region
//! reserved with `mmap` at startup). Integers of every width are `i64`
//! (narrow ones kept sign- or zero-extended), `Bool` is `i1`,
//! `Float`/`Double` are `float`/`double`. Block parameters become phi
//! nodes, functions with several results return a struct, and Swift's
//! trapping arithmetic uses LLVM's overflow intrinsics. The textual IR
//! uses only long-stable syntax (opaque pointers, LLVM 15 and later), so
//! any recent clang, Apple's included, accepts it.

use crate::ast::{BinOp, Type};
use crate::ir::{self, Const, Op, Terminator, UnaryOp, Value};
use std::collections::{HashMap, HashSet};
use std::fmt::Write;

/// Linear memory's reserved size and page size, as in Wasm.
const MAX_PAGES: i64 = (1i64 << 32) / (1 << 16);
const OVERFLOW: &str = "Fatal error: Arithmetic overflow";
const DIV_ZERO: &str = "Fatal error: Division by zero";
const REM_ZERO: &str = "Fatal error: Division by zero in remainder operation";
const DIV_OVERFLOW: &str = "Fatal error: Division results in an overflow";
const REM_OVERFLOW: &str = "Fatal error: Division results in an overflow in remainder operation";
const NEGATIVE: &str = "Fatal error: Negative value is not representable";
const BITS: &str = "Fatal error: Not enough bits to represent the passed value";
const CONVERT_WHY: [&str; 3] = [
    "it is either infinite or NaN",
    "the result would be less than the minimum",
    "the result would be greater than the maximum",
];

fn convert_msg(from: Type, to: Type, why: &str) -> String {
    format!("Fatal error: {from} value cannot be converted to {to} because {why}")
}

/// The C runtime the generated code calls: buffered output, integer
/// printing, traps, startup (`mmap`), and the process, clock and file
/// operations. Compiled together with the module.
pub const RUNTIME_C: &str = r#"#define _GNU_SOURCE 1
#define _DARWIN_C_SOURCE 1
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#if defined(__unix__) || defined(__APPLE__)
#include <unistd.h>
#include <sys/mman.h>
#elif !defined(TS_MEMORY)
#define TS_MEMORY (1 << 20)
#endif
#ifndef MAP_NORESERVE
#define MAP_NORESERVE 0
#endif
#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

/* Linear memory is 4 GiB of address space, or with TS_MEMORY (for hardware
   without virtual memory) an array of that many bytes. */
#ifdef TS_NO_ALLOC /* no linear memory at all */
static char ts_buf[64];
#elif defined(TS_MEMORY)
#define TS_MAX_PAGES ((int64_t)(TS_MEMORY) >> 16)
static _Alignas(16) char ts_memory[TS_MEMORY];
static char ts_buf[256];
#else
#define TS_MAX_PAGES 65536
static char ts_buf[1 << 16];
#endif
static int64_t ts_pos;
#ifndef TS_NO_ALLOC
static int ts_argc;
static char **ts_argv;
#endif

static void ts_write(int fd, const char *p, int64_t n) {
#ifdef TS_LIBRARY /* after what the C program has printed */
    if (fd == 1 && n > 0) fflush(stdout);
#endif
#if defined(__unix__) || defined(__APPLE__)
    while (n > 0) {
        ssize_t w = write(fd, p, (size_t)n);
        if (w <= 0) return;
        p += w;
        n -= w;
    }
#else
    fwrite(p, 1, (size_t)n, fd == 1 ? stdout : stderr);
    fflush(fd == 1 ? stdout : stderr);
#endif
}

#ifdef TS_PARALLEL
/* Threads share the output (`crate::parallel`). */
void ts_par_out(const char *p, int64_t n);
void ts_par_flush(void);
void ts_rt_flush(void) { ts_par_flush(); }
void ts_rt_out(const char *p, int64_t n) { ts_par_out(p, n); }
#else
void ts_rt_flush(void) {
    if (ts_pos) {
        ts_write(1, ts_buf, ts_pos);
        ts_pos = 0;
    }
}

void ts_rt_out(const char *p, int64_t n) {
    if (ts_pos + n > (int64_t)sizeof ts_buf) {
        ts_rt_flush();
        if (n >= (int64_t)sizeof ts_buf) {
            ts_write(1, p, n);
            return;
        }
    }
    memcpy(ts_buf + ts_pos, p, (size_t)n);
    ts_pos += n;
#if !defined(__unix__) && !defined(__APPLE__)
    /* Firmware may never end, or write to the same port by itself. */
    if (n > 0 && p[n - 1] == '\n') ts_rt_flush();
#endif
}
#endif

void ts_rt_print_u64(uint64_t v) {
    char b[24], *e = b + sizeof b, *p = e;
    do {
        *--p = (char)('0' + v % 10);
        v /= 10;
    } while (v);
    ts_rt_out(p, e - p);
}

void ts_rt_print_i64(int64_t v) {
    if (v < 0) {
        ts_rt_out("-", 1);
        ts_rt_print_u64(-(uint64_t)v);
    } else {
        ts_rt_print_u64((uint64_t)v);
    }
}

void ts_rt_print_bool(_Bool b) {
    if (b) ts_rt_out("true", 4);
    else ts_rt_out("false", 5);
}

_Noreturn void ts_rt_trap(const char *msg, int64_t n) {
    ts_rt_flush();
    ts_write(2, msg, n);
    abort();
}

#ifndef TS_NO_ALLOC
void *ts_rt_start(int argc, char **argv) {
    ts_argc = argc;
    ts_argv = argv;
#ifdef TS_MEMORY
    return ts_memory;
#else
    void *p = mmap(0, (size_t)1 << 32, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
    if (p == MAP_FAILED) {
        static const char msg[] = "Fatal error: cannot reserve memory\n";
        ts_rt_trap(msg, sizeof msg - 1);
    }
    return p;
#endif
}
#endif

int64_t ts_rt_read(char *p, int64_t n) {
    ts_rt_flush();
#if defined(__unix__) || defined(__APPLE__)
    ssize_t r = read(0, p, (size_t)n);
    return r < 0 ? 0 : (int64_t)r;
#else
    return (int64_t)fread(p, 1, (size_t)n, stdin);
#endif
}

int64_t ts_rt_now(int32_t clock) {
#if defined(__unix__) || defined(__APPLE__)
    struct timespec ts;
    clock_gettime(clock ? CLOCK_MONOTONIC : CLOCK_REALTIME, &ts);
    return (int64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
#else
    (void)clock;
    return 0;
#endif
}

#ifndef TS_NO_ALLOC
int64_t ts_rt_args_sizes(void) {
    int64_t total = 0;
    for (int i = 0; i < ts_argc; i++) total += (int64_t)strlen(ts_argv[i]) + 1;
    return ((int64_t)ts_argc << 32) | total;
}

void ts_rt_args_get(char *dst) {
    for (int i = 0; i < ts_argc; i++) {
        size_t n = strlen(ts_argv[i]) + 1;
        memcpy(dst, ts_argv[i], n);
        dst += n;
    }
}
#endif

int64_t ts_rt_fopen(const char *path, int64_t mode) {
    FILE *f = fopen(path, mode ? "wb" : "rb");
    return f ? (int64_t)(intptr_t)f : -1;
}

int64_t ts_rt_fread(int64_t h, void *p, int64_t n) {
    return (int64_t)fread(p, 1, (size_t)n, (FILE *)(intptr_t)h);
}

/* (`h` is a file, or 1 or 2 for standard output or error.) */
int64_t ts_rt_fwrite(int64_t h, const void *p, int64_t n) {
    if (h == 1 || h == 2) {
        ts_rt_flush();
        ts_write((int)h, p, n);
        return n;
    }
    return (int64_t)fwrite(p, 1, (size_t)n, (FILE *)(intptr_t)h);
}

int64_t ts_rt_fclose(int64_t h) {
    return fclose((FILE *)(intptr_t)h);
}

int64_t ts_rt_remove(const char *path) {
    return remove(path);
}
"#;

/// Declarations of the runtime functions and the intrinsics the generated
/// code uses.
const DECLARATIONS: &str = "\
declare void @ts_rt_flush() nounwind
declare void @ts_rt_out(ptr, i64) nounwind
declare void @ts_rt_print_u64(i64) nounwind
declare void @ts_rt_print_i64(i64) nounwind
declare void @ts_rt_print_bool(i1 zeroext) nounwind
declare void @ts_rt_trap(ptr, i64) noreturn cold nounwind
declare ptr @ts_rt_start(i32, ptr) nounwind
declare i64 @ts_rt_read(ptr, i64) nounwind
declare i64 @ts_rt_now(i32) nounwind
declare i64 @ts_rt_args_sizes() nounwind
declare void @ts_rt_args_get(ptr) nounwind
declare i64 @ts_rt_fopen(ptr, i64) nounwind
declare i64 @ts_rt_fread(i64, ptr, i64) nounwind
declare i64 @ts_rt_fwrite(i64, ptr, i64) nounwind
declare i64 @ts_rt_fclose(i64) nounwind
declare i64 @ts_rt_remove(ptr) nounwind
declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.trap() noreturn nounwind
declare { i64, i1 } @llvm.sadd.with.overflow.i64(i64, i64)
declare { i64, i1 } @llvm.uadd.with.overflow.i64(i64, i64)
declare { i64, i1 } @llvm.ssub.with.overflow.i64(i64, i64)
declare { i64, i1 } @llvm.usub.with.overflow.i64(i64, i64)
declare { i64, i1 } @llvm.smul.with.overflow.i64(i64, i64)
declare { i64, i1 } @llvm.umul.with.overflow.i64(i64, i64)
declare double @llvm.trunc.f64(double)
declare double @llvm.fabs.f64(double)
";

/// Names the runtime and intrinsic declarations use (a C function of the
/// program with one of these names is declared only once).
const DECLARED: [&str; 2] = ["fflush", "memcpy"];

/// The LLVM type of a value of type `t`.
fn lt(t: Type) -> &'static str {
    match t {
        Type::Bool => "i1",
        Type::Float => "float",
        Type::Double => "double",
        _ => "i64",
    }
}

/// The LLVM return type of a function with results `ret`.
fn ret_type(ret: &[Type]) -> String {
    match ret {
        [] => "void".into(),
        [t] => lt(*t).into(),
        ts => format!("{{ {} }}", ts.iter().map(|t| lt(*t)).collect::<Vec<_>>().join(", ")),
    }
}

/// A floating-point constant in LLVM's exact hexadecimal form (a `float`
/// is written as the `double` of the same value).
fn float_lit(x: f64, t: Type) -> String {
    let x = if t == Type::Float { x as f32 as f64 } else { x };
    format!("0x{:016X}", x.to_bits())
}

/// A byte string as an LLVM `c"..."` constant.
fn bytes_lit(bytes: &[u8]) -> String {
    let mut s = String::from("c\"");
    for &b in bytes {
        if (0x20..0x7f).contains(&b) && b != b'"' && b != b'\\' {
            s.push(b as char);
        } else {
            let _ = write!(s, "\\{b:02X}");
        }
    }
    s.push('"');
    s
}

/// Module-wide state: the texts (messages and printed strings) and the C
/// functions the program declares.
struct Gen<'m> {
    m: &'m ir::Module,
    /// User functions: name → index (`@ts_f<index>`).
    index: HashMap<&'m str, usize>,
    globals: HashMap<&'m str, (usize, Type)>,
    strings: HashMap<String, u32>,
    texts: HashMap<String, usize>,
    text_defs: String,
    c_decls: String,
    c_declared: HashSet<String>,
}

impl Gen<'_> {
    /// The global holding `s`, and its length.
    fn text(&mut self, s: &str) -> (String, usize) {
        let n = self.texts.len();
        let i = *self.texts.entry(s.to_string()).or_insert_with(|| {
            let _ = writeln!(
                self.text_defs,
                "@ts_t{n} = private unnamed_addr constant [{} x i8] {}",
                s.len(),
                bytes_lit(s.as_bytes())
            );
            n
        });
        (format!("@ts_t{i}"), s.len())
    }
}

/// Compiles `m` to an LLVM IR module that defines `main`, or, for a
/// library, `ts_lib_start` and the functions it exports.
pub fn compile(m: &ir::Module) -> Result<String, String> {
    let (data, strings) = ir::rt::StaticData::new(m);
    let (segments, pages) = data.segments();
    let mut g = Gen {
        m,
        index: m.funcs.iter().enumerate().map(|(i, f)| (f.name.as_str(), i)).collect(),
        globals: m.globals.iter().enumerate().map(|(i, (n, t))| (n.as_str(), (i, *t))).collect(),
        strings,
        texts: HashMap::new(),
        text_defs: String::new(),
        c_decls: String::new(),
        c_declared: DECLARED.iter().map(|s| s.to_string()).collect(),
    };
    let mut funcs = String::new();
    for (i, f) in m.funcs.iter().enumerate() {
        let mut fg = FnGen::new(&mut g, f);
        fg.run()?;
        let body = fg.finish(i);
        funcs.push_str(&body);
    }

    let mut out = String::from("; generated by tinyswift\n\n");
    out.push_str("@ts_base = internal global ptr null\n");
    if m.parallel {
        out.push_str("@ts_thread_base = external thread_local(initialexec) global i64\n");
    }
    let _ = writeln!(out, "@ts_pages = internal global i64 {pages}");
    for (i, (_, t)) in m.globals.iter().enumerate() {
        let _ = writeln!(out, "@ts_g{i} = internal global {} zeroinitializer", lt(*t));
    }
    for (i, (_, bytes)) in segments.iter().enumerate() {
        let _ = writeln!(out, "@ts_seg{i} = private constant [{} x i8] {}", bytes.len(), bytes_lit(bytes));
    }
    out.push_str(&g.text_defs);
    out.push('\n');
    out.push_str(DECLARATIONS);
    out.push_str("declare i32 @fflush(ptr) nounwind\n");
    out.push_str(&g.c_decls);
    out.push('\n');
    out.push_str(&funcs);

    // main: reserve linear memory, copy the static data in, run the
    // program, flush its output.
    let main = *g.index.get("main").ok_or("no main function")?;
    let library = !m.library.is_empty();
    if library {
        let start = crate::library::START;
        let _ = writeln!(out, "define void @{start}() {{\nentry:\n  %old = load ptr, ptr @ts_base");
        out.push_str("  %new = icmp eq ptr %old, null\n  br i1 %new, label %start, label %done\n");
        out.push_str("done:\n  ret void\nstart:\n  %base = call ptr @ts_rt_start(i32 0, ptr null)\n");
    } else {
        out.push_str("define i32 @main(i32 %argc, ptr %argv) {\nentry:\n");
        out.push_str("  %base = call ptr @ts_rt_start(i32 %argc, ptr %argv)\n");
    }
    out.push_str("  store ptr %base, ptr @ts_base\n");
    for (i, (addr, bytes)) in segments.iter().enumerate() {
        let _ = writeln!(out, "  %d{i} = getelementptr i8, ptr %base, i64 {addr}");
        let _ = writeln!(
            out,
            "  call void @llvm.memcpy.p0.p0.i64(ptr %d{i}, ptr @ts_seg{i}, i64 {}, i1 false)",
            bytes.len()
        );
    }
    // Not inlined: the program's loads of the (invariant) base address
    // must stay after the store above.
    let _ = writeln!(out, "  call {} @ts_f{main}() noinline", ret_type(&m.funcs[main].ret));
    out.push_str(if library { "  ret void\n}\n\n" } else { "  call void @ts_rt_flush()\n  ret i32 0\n}\n\n" });
    if library {
        for e in &m.exports {
            let i = *g.index.get(e.func.as_str()).ok_or_else(|| format!("exporting unknown function {}", e.func))?;
            let f = &m.funcs[i];
            let types: Vec<&str> = f.params.iter().map(|t| lt(*t)).collect();
            let args: Vec<String> = types.iter().enumerate().map(|(i, t)| format!("{t} %a{i}")).collect();
            let (ret, args) = (ret_type(&f.ret), args.join(", "));
            let _ = writeln!(out, "define {ret} @{}({args}) {{\nentry:", e.name);
            if f.ret.is_empty() {
                let _ = writeln!(out, "  call void @ts_f{i}({args})\n  ret void\n}}\n");
            } else {
                let _ = writeln!(out, "  %r = call {ret} @ts_f{i}({args})\n  ret {ret} %r\n}}\n");
            }
        }
    }
    // The weights of the branches to trap blocks: rarely taken.
    out.push_str("!0 = !{!\"branch_weights\", i32 1, i32 2000}\n");
    // Type-based alias analysis: linear memory (!3) never aliases the
    // module's globals (!5); the base address never changes once set (!6).
    // Within memory, see `memory_tag`.
    out.push_str(concat!(
        "!1 = !{!\"tinyswift\"}\n",
        "!2 = !{!\"memory\", !1, i64 0}\n",
        "!3 = !{!2, !2, i64 0}\n",
        "!4 = !{!\"global\", !1, i64 0}\n",
        "!5 = !{!4, !4, i64 0}\n",
        "!6 = !{}\n",
        "!7 = !{!\"array header\", !2, i64 0}\n",
        "!8 = !{!7, !7, i64 0}\n",
        "!9 = !{!\"contents\", !2, i64 0}\n",
        "!10 = !{!9, !9, i64 0}\n",
    ));
    Ok(crate::library::rename_llvm(&out, &m.library))
}

/// One function's code generation.
struct FnGen<'g, 'm> {
    g: &'g mut Gen<'m>,
    f: &'m ir::Function,
    tys: Vec<Type>,
    /// Each value's operand text: `%vN`, or a constant.
    vals: Vec<String>,
    /// The code of each tinyIR block (several LLVM blocks after checks).
    bodies: Vec<Option<String>>,
    /// The incoming values of each block's phis: the predecessor's label
    /// and the arguments.
    incoming: Vec<Vec<(String, Vec<String>)>>,
    /// Edge blocks and trap blocks, emitted after the others.
    tail: String,
    /// The trap block of each message.
    traps: HashMap<String, String>,
    cur: String,
    label: String,
    next: u32,
}

impl<'g, 'm> FnGen<'g, 'm> {
    fn new(g: &'g mut Gen<'m>, f: &'m ir::Function) -> Self {
        let mut tys = vec![Type::Void; f.next_value as usize];
        for b in &f.blocks {
            for (v, t) in &b.params {
                tys[v.0 as usize] = *t;
            }
            for inst in &b.insts {
                for (v, t) in &inst.results {
                    tys[v.0 as usize] = *t;
                }
            }
        }
        FnGen {
            g,
            f,
            tys,
            vals: (0..f.next_value).map(|i| format!("%v{i}")).collect(),
            bodies: vec![None; f.blocks.len()],
            incoming: vec![Vec::new(); f.blocks.len()],
            tail: String::new(),
            traps: HashMap::new(),
            cur: String::new(),
            label: String::new(),
            next: 0,
        }
    }

    fn tmp(&mut self) -> String {
        self.next += 1;
        format!("%t{}", self.next)
    }

    fn emit(&mut self, line: impl AsRef<str>) {
        self.cur.push_str("  ");
        self.cur.push_str(line.as_ref());
        self.cur.push('\n');
    }

    /// Emits `rhs` as a new temporary and returns it.
    fn val(&mut self, rhs: impl AsRef<str>) -> String {
        let t = self.tmp();
        self.emit(format!("{t} = {}", rhs.as_ref()));
        t
    }

    fn v(&self, v: Value) -> String {
        self.vals[v.0 as usize].clone()
    }

    fn ty(&self, v: Value) -> Type {
        self.tys[v.0 as usize]
    }

    fn run(&mut self) -> Result<(), String> {
        let f = self.f;
        let args: Vec<String> = f.params.iter().enumerate().map(|(i, _)| format!("%a{i}")).collect();
        self.incoming[0].push(("entry".into(), args));
        for b in rpo(f) {
            self.label = format!("b{b}");
            for inst in &f.blocks[b].insts {
                self.inst(inst)?;
            }
            self.terminator(b);
            self.bodies[b] = Some(std::mem::take(&mut self.cur));
        }
        Ok(())
    }

    /// The function's text, as `@ts_f<index>`.
    fn finish(&mut self, index: usize) -> String {
        let f = self.f;
        let params: Vec<String> = f.params.iter().enumerate().map(|(i, t)| format!("{} %a{i}", lt(*t))).collect();
        // What the self-hosted compiler's loops call all the time
        // (`isFast` in selfhost/driver/cbackend.swift).
        let fast = matches!(&*f.name, "$count" | "$references" | "$at" | "$unique" | "$reserve")
            || f.name.starts_with("$own:");
        // An array's memory is freed and used again for something else, with
        // another tag: calls that stay calls keep the accesses apart.
        let hint = match &*f.name {
            "rt:_tsAllocArray" | "rt:_tsFreeArray" => " noinline",
            // Else it goes into `$arr_reserve`, which is then too large to
            // go into loops.
            n if n.starts_with("$arr_grow") => " noinline cold",
            // Which lets LLVM keep the variables that only it uses in registers.
            "main" => " norecurse",
            _ if fast || f.name.starts_with("$arr_reserve") || f.name.starts_with("$arr_unique") => " inlinehint",
            _ => "",
        };
        let mut out = format!(
            "define internal {} @ts_f{index}({}) nounwind{hint} {{\nentry:\n",
            ret_type(&f.ret),
            params.join(", ")
        );
        out.push_str("  %base = load ptr, ptr @ts_base, !tbaa !5, !invariant.load !6\n  %basei = ptrtoint ptr %base to i64\n  br label %b0\n");
        for (b, body) in self.bodies.iter().enumerate() {
            let Some(body) = body else { continue };
            let _ = writeln!(out, "b{b}:");
            for (k, (v, t)) in f.blocks[b].params.iter().enumerate() {
                let inc: Vec<String> =
                    self.incoming[b].iter().map(|(label, args)| format!("[ {}, %{label} ]", args[k])).collect();
                let _ = writeln!(out, "  %v{} = phi {} {}", v.0, lt(*t), inc.join(", "));
            }
            out.push_str(body);
        }
        out.push_str(&self.tail);
        out.push_str("}\n\n");
        out
    }

    /// The trap block for `msg` (plus a newline).
    fn trap_block(&mut self, msg: &str) -> String {
        if let Some(l) = self.traps.get(msg) {
            return l.clone();
        }
        let (text, n) = self.g.text(&format!("{msg}\n"));
        let l = format!("trap{}", self.traps.len());
        let _ = write!(self.tail, "{l}:\n  call void @ts_rt_trap(ptr {text}, i64 {n})\n  unreachable\n");
        self.traps.insert(msg.to_string(), l.clone());
        l
    }

    /// Traps with `msg` when `cond` (an `i1`) is true; continues in a new
    /// block.
    fn trap_if(&mut self, cond: &str, msg: &str) {
        let bad = self.trap_block(msg);
        self.next += 1;
        let ok = format!("k{}", self.next);
        self.emit(format!("br i1 {cond}, label %{bad}, label %{ok}, !prof !0"));
        let _ = writeln!(self.cur, "{ok}:");
        self.label = ok;
    }

    fn trap(&mut self, msg: &str) {
        let bad = self.trap_block(msg);
        self.emit(format!("br label %{bad}"));
    }

    /// The target label of a branch to `t` (through an edge block when the
    /// target has parameters, so that every phi entry has its own
    /// predecessor).
    fn edge(&mut self, t: &ir::Target, through: bool) -> String {
        let args: Vec<String> = t.args.iter().map(|a| self.v(*a)).collect();
        let b = t.block.0 as usize;
        if args.is_empty() {
            return format!("b{b}");
        }
        if !through {
            self.incoming[b].push((self.label.clone(), args));
            return format!("b{b}");
        }
        self.next += 1;
        let l = format!("e{}", self.next);
        let _ = write!(self.tail, "{l}:\n  br label %b{b}\n");
        self.incoming[b].push((l.clone(), args));
        l
    }

    fn terminator(&mut self, b: usize) {
        match &self.f.blocks[b].term {
            Terminator::Jump(t) => {
                let l = self.edge(t, false);
                self.emit(format!("br label %{l}"));
            }
            Terminator::Branch(c, yes, no) => {
                let c = self.v(*c);
                let y = self.edge(yes, true);
                let n = self.edge(no, true);
                self.emit(format!("br i1 {c}, label %{y}, label %{n}"));
            }
            Terminator::Return(vals) => match vals.as_slice() {
                [] => self.emit("ret void"),
                [v] => {
                    let t = lt(self.ty(*v));
                    let v = self.v(*v);
                    self.emit(format!("ret {t} {v}"));
                }
                vs => {
                    let st = ret_type(&self.f.ret);
                    let mut agg = "undef".to_string();
                    for (i, v) in vs.iter().enumerate() {
                        let (t, x) = (lt(self.ty(*v)), self.v(*v));
                        agg = self.val(format!("insertvalue {st} {agg}, {t} {x}, {i}"));
                    }
                    self.emit(format!("ret {st} {agg}"));
                }
            },
            Terminator::Trap(msg) => self.trap(msg),
            Terminator::Unreachable => {
                self.emit("call void @llvm.trap()");
                self.emit("unreachable");
            }
        }
    }

    /// Reduces an `i64` to the width and signedness of an integer type.
    fn wrap(&mut self, v: &str, bits: u32, signed: bool) -> String {
        if bits >= 64 {
            return v.to_string();
        }
        if signed {
            let s = self.val(format!("shl i64 {v}, {}", 64 - bits));
            self.val(format!("ashr i64 {s}, {}", 64 - bits))
        } else {
            self.val(format!("and i64 {v}, {}", (1u64 << bits) - 1))
        }
    }

    /// Traps unless `r` fits an integer type of `bits` (< 64) bits.
    fn check_range(&mut self, r: &str, bits: u32, signed: bool) {
        if bits >= 64 {
            return;
        }
        let bad = if signed {
            let (lo, hi) = (-(1i64 << (bits - 1)), (1i64 << (bits - 1)) - 1);
            let a = self.val(format!("icmp slt i64 {r}, {lo}"));
            let b = self.val(format!("icmp sgt i64 {r}, {hi}"));
            self.val(format!("or i1 {a}, {b}"))
        } else {
            self.val(format!("icmp ugt i64 {r}, {}", (1i64 << bits) - 1))
        };
        self.trap_if(&bad, OVERFLOW);
    }

    /// Trapping `+`, `-` or `*`.
    fn arith(&mut self, bop: BinOp, a: &str, b: &str, bits: u32, signed: bool) -> String {
        let name = match bop {
            BinOp::Add => "add",
            BinOp::Sub => "sub",
            _ => "mul",
        };
        if bits < 64 {
            let r = self.val(format!("{name} i64 {a}, {b}"));
            self.check_range(&r, bits, signed);
            return r;
        }
        let s = if signed { 's' } else { 'u' };
        let pair = self.val(format!("call {{ i64, i1 }} @llvm.{s}{name}.with.overflow.i64(i64 {a}, i64 {b})"));
        let r = self.val(format!("extractvalue {{ i64, i1 }} {pair}, 0"));
        let of = self.val(format!("extractvalue {{ i64, i1 }} {pair}, 1"));
        self.trap_if(&of, OVERFLOW);
        r
    }

    /// Swift's smart shifts, computed as the Cranelift backend computes
    /// them (shift amounts taken modulo 64, so nothing is poison).
    fn smart_shift(&mut self, a: &str, n: &str, bits: u32, signed: bool, left: bool) -> String {
        let l = if left { n.to_string() } else { self.val(format!("sub i64 0, {n}")) };
        let lm = self.val(format!("and i64 {l}, 63"));
        let shifted = self.val(format!("shl i64 {a}, {lm}"));
        let shl = self.wrap(&shifted, bits, signed);
        let too_far = self.val(format!("icmp sge i64 {l}, {bits}"));
        let shl = self.val(format!("select i1 {too_far}, i64 0, i64 {shl}"));
        let r = self.val(format!("sub i64 0, {l}"));
        let rm = self.val(format!("and i64 {r}, 63"));
        let shr = self.val(format!("{} i64 {a}, {rm}", if signed { "ashr" } else { "lshr" }));
        let fill = if signed { self.val(format!("ashr i64 {a}, 63")) } else { "0".to_string() };
        let too_far = self.val(format!("icmp sge i64 {r}, {bits}"));
        let shr = self.val(format!("select i1 {too_far}, i64 {fill}, i64 {shr}"));
        let is_left = self.val(format!("icmp sge i64 {l}, 0"));
        self.val(format!("select i1 {is_left}, i64 {shl}, i64 {shr}"))
    }

    fn binary(&mut self, bop: BinOp, a: Value, b: Value) -> Result<String, String> {
        let t = match self.ty(a) {
            Type::Class(_) | Type::Array(_) | Type::Dict(_) | Type::String | Type::Character | Type::Object => {
                Type::UInt64
            }
            t => t,
        };
        let (x, y) = (self.v(a), self.v(b));
        if t == Type::Bool {
            let op = match bop {
                BinOp::Eq => "icmp eq",
                BinOp::Ne => "icmp ne",
                BinOp::And => "and",
                BinOp::Or => "or",
                _ => return Err(format!("Bool operation {bop:?}")),
            };
            return Ok(self.val(format!("{op} i1 {x}, {y}")));
        }
        if t.is_float() {
            let ft = lt(t);
            let op = match bop {
                BinOp::Eq => "fcmp oeq",
                BinOp::Ne => "fcmp une",
                BinOp::Lt => "fcmp olt",
                BinOp::Gt => "fcmp ogt",
                BinOp::Le => "fcmp ole",
                BinOp::Ge => "fcmp oge",
                BinOp::Add => "fadd",
                BinOp::Sub => "fsub",
                BinOp::Mul => "fmul",
                BinOp::Div => "fdiv",
                _ => return Err(format!("floating-point operation {bop:?}")),
            };
            return Ok(self.val(format!("{op} {ft} {x}, {y}")));
        }
        let (bits, signed) = t.int_info().ok_or_else(|| format!("operands of type {t}"))?;
        Ok(match bop {
            BinOp::Add | BinOp::Sub | BinOp::Mul => self.arith(bop, &x, &y, bits, signed),
            BinOp::Div | BinOp::Rem => {
                let rem = bop == BinOp::Rem;
                let zero = self.val(format!("icmp eq i64 {y}, 0"));
                self.trap_if(&zero, if rem { REM_ZERO } else { DIV_ZERO });
                if signed {
                    let min = -(1i128 << (bits - 1)) as i64;
                    let a_min = self.val(format!("icmp eq i64 {x}, {min}"));
                    let b_neg = self.val(format!("icmp eq i64 {y}, -1"));
                    let both = self.val(format!("and i1 {a_min}, {b_neg}"));
                    self.trap_if(&both, if rem { REM_OVERFLOW } else { DIV_OVERFLOW });
                }
                let op = match (rem, signed) {
                    (false, true) => "sdiv",
                    (false, false) => "udiv",
                    (true, true) => "srem",
                    (true, false) => "urem",
                };
                self.val(format!("{op} i64 {x}, {y}"))
            }
            BinOp::WAdd | BinOp::WSub | BinOp::WMul => {
                let op = match bop {
                    BinOp::WAdd => "add",
                    BinOp::WSub => "sub",
                    _ => "mul",
                };
                let r = self.val(format!("{op} i64 {x}, {y}"));
                self.wrap(&r, bits, signed)
            }
            BinOp::BitAnd => self.val(format!("and i64 {x}, {y}")),
            BinOp::BitOr => self.val(format!("or i64 {x}, {y}")),
            BinOp::BitXor => self.val(format!("xor i64 {x}, {y}")),
            BinOp::Shl => self.smart_shift(&x, &y, bits, signed, true),
            BinOp::Shr => self.smart_shift(&x, &y, bits, signed, false),
            BinOp::MShl => {
                let n = self.val(format!("and i64 {y}, {}", bits - 1));
                let r = self.val(format!("shl i64 {x}, {n}"));
                self.wrap(&r, bits, signed)
            }
            BinOp::MShr => {
                let n = self.val(format!("and i64 {y}, {}", bits - 1));
                self.val(format!("{} i64 {x}, {n}", if signed { "ashr" } else { "lshr" }))
            }
            BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                let cc = match (bop, signed) {
                    (BinOp::Eq, _) => "eq",
                    (BinOp::Ne, _) => "ne",
                    (BinOp::Lt, true) => "slt",
                    (BinOp::Lt, false) => "ult",
                    (BinOp::Le, true) => "sle",
                    (BinOp::Le, false) => "ule",
                    (BinOp::Gt, true) => "sgt",
                    (BinOp::Gt, false) => "ugt",
                    (BinOp::Ge, true) => "sge",
                    _ => "uge",
                };
                self.val(format!("icmp {cc} i64 {x}, {y}"))
            }
            _ => return Err(format!("integer operation {bop:?}")),
        })
    }

    fn unary(&mut self, u: UnaryOp, a: Value, ty: Type) -> String {
        let x = self.v(a);
        match u {
            UnaryOp::Not => self.val(format!("xor i1 {x}, true")),
            UnaryOp::Neg if ty.is_float() => self.val(format!("fneg {} {x}", lt(ty))),
            UnaryOp::Neg => {
                let (bits, signed) = ty.int_info().unwrap();
                self.arith(BinOp::Sub, "0", &x, bits, signed)
            }
            UnaryOp::BitNot => {
                let (bits, signed) = ty.int_info().unwrap();
                let r = self.val(format!("xor i64 {x}, -1"));
                self.wrap(&r, bits, signed)
            }
        }
    }

    fn convert(&mut self, a: Value, to: Type) -> String {
        let from = self.ty(a);
        let x = self.v(a);
        if to.is_float() {
            return match (from, to) {
                (Type::Float, Type::Double) => self.val(format!("fpext float {x} to double")),
                (Type::Double, Type::Float) => self.val(format!("fptrunc double {x} to float")),
                (f, t2) if f == t2 => x,
                (f, _) => {
                    let op = if f.int_info().unwrap().1 { "sitofp" } else { "uitofp" };
                    self.val(format!("{op} i64 {x} to {}", lt(to)))
                }
            };
        }
        let (bits, signed) = to.int_info().unwrap();
        if from.is_float() {
            let x = if from == Type::Float { self.val(format!("fpext float {x} to double")) } else { x };
            let nan = self.val(format!("fcmp uno double {x}, {x}"));
            let abs = self.val(format!("call double @llvm.fabs.f64(double {x})"));
            let inf = self.val(format!("fcmp oeq double {abs}, {}", float_lit(f64::INFINITY, Type::Double)));
            let bad = self.val(format!("or i1 {nan}, {inf}"));
            self.trap_if(&bad, &convert_msg(from, to, CONVERT_WHY[0]));
            let x = self.val(format!("call double @llvm.trunc.f64(double {x})"));
            let low = if signed { -(2f64.powi(bits as i32 - 1)) } else { 0.0 };
            let below = self.val(format!("fcmp olt double {x}, {}", float_lit(low, Type::Double)));
            self.trap_if(&below, &convert_msg(from, to, CONVERT_WHY[1]));
            let high = 2f64.powi(if signed { bits as i32 - 1 } else { bits as i32 });
            let above = self.val(format!("fcmp oge double {x}, {}", float_lit(high, Type::Double)));
            self.trap_if(&above, &convert_msg(from, to, CONVERT_WHY[2]));
            return self.val(format!("{} double {x} to i64", if signed { "fptosi" } else { "fptoui" }));
        }
        let (fbits, fsigned) = from.int_info().unwrap();
        let max = if bits >= 64 {
            if signed { i64::MAX } else { -1 }
        } else if signed {
            (1i64 << (bits - 1)) - 1
        } else {
            (1i64 << bits) - 1
        };
        match (fsigned, signed) {
            (true, false) => {
                let neg = self.val(format!("icmp slt i64 {x}, 0"));
                self.trap_if(&neg, NEGATIVE);
                if bits < fbits {
                    let big = self.val(format!("icmp ugt i64 {x}, {max}"));
                    self.trap_if(&big, BITS);
                }
            }
            (true, true) if bits < fbits => {
                let min = -(1i64 << (bits - 1));
                let a = self.val(format!("icmp slt i64 {x}, {min}"));
                let b = self.val(format!("icmp sgt i64 {x}, {max}"));
                let bad = self.val(format!("or i1 {a}, {b}"));
                self.trap_if(&bad, BITS);
            }
            (false, true) if bits <= fbits => {
                let big = self.val(format!("icmp ugt i64 {x}, {max}"));
                self.trap_if(&big, BITS);
            }
            (false, false) if bits < fbits => {
                let big = self.val(format!("icmp ugt i64 {x}, {max}"));
                self.trap_if(&big, BITS);
            }
            _ => {}
        }
        x
    }

    /// The real address of linear-memory address `a` plus `off`.
    /// The real address of the linear-memory address `a`; null stays null.
    fn native_addr(&mut self, a: Value) -> String {
        let v = self.v(a);
        let p = self.addr(a, 0);
        let null = self.val(format!("icmp eq i64 {v}, 0"));
        self.val(format!("select i1 {null}, ptr null, ptr {p}"))
    }

    /// The linear-memory address of the real address `p`; null stays null.
    fn linear_addr(&mut self, p: &str) -> String {
        let i = self.val(format!("ptrtoint ptr {p} to i64"));
        let d = self.val(format!("sub i64 {i}, %basei"));
        let null = self.val(format!("icmp eq i64 {i}, 0"));
        self.val(format!("select i1 {null}, i64 0, i64 {d}"))
    }

    fn addr(&mut self, a: Value, off: u32) -> String {
        let a = self.v(a);
        let p = self.val(format!("getelementptr i8, ptr %base, i64 {a}"));
        if off == 0 { p } else { self.val(format!("getelementptr i8, ptr {p}, i64 {off}")) }
    }

    /// What an access to `off` bytes past `a` may alias. The program (the
    /// runtime library is another matter) reaches an array's count and
    /// capacity only through the array, and everything that lies `ITEMS`
    /// or more bytes past what it is reached through is no such header: so
    /// writing an element doesn't change any array's count.
    fn memory_tag(&self, a: Value, off: u32) -> &'static str {
        if self.f.name.starts_with("rt:") {
            "!3"
        } else if off >= ir::lower::ARRAY_ITEMS {
            "!10"
        } else if matches!(self.ty(a), Type::Array(_)) {
            "!8"
        } else {
            "!3"
        }
    }

    /// Binds the results of a call that returned `r`.
    fn bind_results(&mut self, r: &str, results: &[(Value, Type)]) {
        match results {
            [] => {}
            [(v, _)] => self.vals[v.0 as usize] = r.to_string(),
            rs => {
                let st = ret_type(&rs.iter().map(|r| r.1).collect::<Vec<_>>());
                for (i, (v, _)) in rs.iter().enumerate() {
                    let x = self.val(format!("extractvalue {st} {r}, {i}"));
                    self.vals[v.0 as usize] = x;
                }
            }
        }
    }

    fn call_args(&self, args: &[Value]) -> String {
        args.iter().map(|a| format!("{} {}", lt(self.ty(*a)), self.v(*a))).collect::<Vec<_>>().join(", ")
    }

    /// Emits a call; returns its result (if any).
    fn call(&mut self, rt: &str, callee: &str, args: &str) -> String {
        if rt == "void" {
            self.emit(format!("call void {callee}({args})"));
            String::new()
        } else {
            self.val(format!("call {rt} {callee}({args})"))
        }
    }

    /// Calls the C function `name` with the C calling convention: integers
    /// narrower than 64 bits are passed and returned at their own width.
    /// Output is flushed around calls that may write to stdout (anything
    /// but the math functions). `mask` marks pointer parameters, then the
    /// result, with `p`.
    fn c_call(&mut self, name: &str, mask: &[u8], args: &[Value], results: &[(Value, Type)]) {
        if let ("ts_ptr_from_raw" | "ts_ptr_to_raw", [a], [(v, _)]) = (name, args, results) {
            let x = if name == "ts_ptr_to_raw" {
                let p = self.native_addr(*a);
                self.val(format!("ptrtoint ptr {p} to i64"))
            } else {
                let x = self.v(*a);
                let p = self.val(format!("inttoptr i64 {x} to ptr"));
                self.linear_addr(&p)
            };
            self.vals[v.0 as usize] = x;
            return;
        }
        let ctype = |t: Type| match t.int_info() {
            Some((bits, signed)) if bits < 64 => format!("i{bits} {}", if signed { "signext" } else { "zeroext" }),
            _ if t == Type::Bool => "i1 zeroext".into(),
            _ => lt(t).into(),
        };
        let params: Vec<String> = args
            .iter()
            .enumerate()
            .map(|(k, a)| if mask.get(k) == Some(&b'p') { "ptr".into() } else { ctype(self.ty(*a)) })
            .collect();
        let ret_ptr = mask.last() == Some(&b'p') && !results.is_empty();
        let ret = match results.first() {
            None => "void".to_string(),
            Some(_) if ret_ptr => "ptr".into(),
            Some((_, t)) => ctype(*t),
        };
        let bare = |s: &str| s.split(' ').next().unwrap_or(s).to_string();
        if self.g.c_declared.insert(name.to_string()) {
            let ps: Vec<String> = params.clone();
            // A return attribute comes before the type.
            let rd = match ret.split_once(' ') {
                Some((t, attr)) => format!("{attr} {t}"),
                None => ret.clone(),
            };
            let _ = writeln!(self.g.c_decls, "declare {rd} @{name}({})", ps.join(", "));
        }
        let pure = ir::is_c_math(name) || crate::coro::is_quiet(name);
        if !pure {
            self.emit("call void @ts_rt_flush()");
        }
        let mut vals = Vec::new();
        for (k, a) in args.iter().enumerate() {
            if mask.get(k) == Some(&b'p') {
                let p = self.native_addr(*a);
                vals.push(format!("ptr {p}"));
                continue;
            }
            let v = self.v(*a);
            let ty = &params[k];
            let v = match self.ty(*a).int_info() {
                Some((bits, _)) if bits < 64 => self.val(format!("trunc i64 {v} to i{bits}")),
                _ => v,
            };
            vals.push(format!("{ty} {v}"));
        }
        let r = self.call(&bare(&ret), &format!("@{name}"), &vals.join(", "));
        if !pure && !crate::coro::is_runtime(name) {
            self.emit("call i32 @fflush(ptr null)");
        }
        let Some((v, t)) = results.first() else { return };
        let x = if ret_ptr {
            self.linear_addr(&r)
        } else {
            match t.int_info() {
                Some((bits, true)) if bits < 64 => self.val(format!("sext i{bits} {r} to i64")),
                Some((bits, false)) if bits < 64 => self.val(format!("zext i{bits} {r} to i64")),
                _ => r,
            }
        };
        self.vals[v.0 as usize] = x;
    }

    fn inst(&mut self, inst: &'m ir::Inst) -> Result<(), String> {
        let ty = inst.results.first().map_or(Type::Void, |r| r.1);
        let result = match &inst.op {
            Op::Const(c) => Some(match c {
                Const::Int(i) => (*i as i64).to_string(),
                Const::Bool(b) => b.to_string(),
                Const::Float(x) => float_lit(*x, ty),
            }),
            Op::Binary(bop, a, b) => Some(self.binary(*bop, *a, *b)?),
            Op::Unary(u, a) => Some(self.unary(*u, *a, ty)),
            Op::Convert(a) => Some(self.convert(*a, ty)),
            Op::Truncate(a) => {
                let (bits, signed) = ty.int_info().unwrap();
                let x = self.v(*a);
                Some(self.wrap(&x, bits, signed))
            }
            Op::Call(name, args) => {
                if let Some(c) = name.strip_prefix("c:") {
                    let (c, mask) = c.split_once('#').unwrap_or((c, ""));
                    self.c_call(c, mask.as_bytes(), args, &inst.results);
                    return Ok(());
                }
                let i = *self.g.index.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                let rt = ret_type(&self.g.m.funcs[i].ret);
                let a = self.call_args(args);
                let r = self.call(&rt, &format!("@ts_f{i}"), &a);
                self.bind_results(&r, &inst.results);
                None
            }
            Op::FuncAddr(name) => {
                let i = *self.g.index.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                Some(self.val(format!("ptrtoint ptr @ts_f{i} to i64")))
            }
            Op::CallIndirect(callee, args) => {
                let rt = ret_type(&inst.results.iter().map(|r| r.1).collect::<Vec<_>>());
                let f = self.v(*callee);
                let p = self.val(format!("inttoptr i64 {f} to ptr"));
                let a = self.call_args(args);
                let r = self.call(&rt, &p, &a);
                self.bind_results(&r, &inst.results);
                None
            }
            Op::LoadGlobal(name) => {
                let (i, t) = self.g.globals[name.as_str()];
                Some(self.val(format!("load {}, ptr @ts_g{i}, !tbaa !5", lt(t))))
            }
            Op::StoreGlobal(name, v) => {
                let (i, t) = self.g.globals[name.as_str()];
                let x = self.v(*v);
                self.emit(format!("store {} {x}, ptr @ts_g{i}, !tbaa !5", lt(t)));
                None
            }
            Op::Print(v) => {
                let t = self.ty(*v);
                let x = self.v(*v);
                let callee = match t {
                    Type::Bool => {
                        self.emit(format!("call void @ts_rt_print_bool(i1 zeroext {x})"));
                        return Ok(());
                    }
                    Type::Float | Type::Double => {
                        let hook = if t == Type::Float { "rt:_tsPrintFloat" } else { "rt:_tsPrintDouble" };
                        let i =
                            *self.g.index.get(hook).ok_or("printing a floating-point number without the runtime")?;
                        format!("@ts_f{i}")
                    }
                    _ if t.int_info().is_some_and(|i| i.1) => "@ts_rt_print_i64".into(),
                    _ => "@ts_rt_print_u64".into(),
                };
                self.emit(format!("call void {callee}({} {x})", lt(t)));
                None
            }
            Op::PrintStr(s) => {
                if !s.is_empty() {
                    let (p, n) = self.g.text(s);
                    self.emit(format!("call void @ts_rt_out(ptr {p}, i64 {n})"));
                }
                None
            }
            Op::Check(c, msg) => {
                let c = self.v(*c);
                let bad = self.val(format!("xor i1 {c}, true"));
                self.trap_if(&bad, msg);
                None
            }
            Op::Load(a, off) => {
                let (p, tag) = (self.addr(*a, *off), self.memory_tag(*a, *off));
                Some(match ty {
                    Type::Bool => {
                        let b = self.val(format!("load i8, ptr {p}, align 1, !tbaa {tag}"));
                        self.val(format!("trunc i8 {b} to i1"))
                    }
                    Type::Float | Type::Double => self.val(format!("load {}, ptr {p}, align 1, !tbaa {tag}", lt(ty))),
                    _ => match ty.int_info() {
                        Some((bits, signed)) if bits < 64 => {
                            let x = self.val(format!("load i{bits}, ptr {p}, align 1, !tbaa {tag}"));
                            self.val(format!("{} i{bits} {x} to i64", if signed { "sext" } else { "zext" }))
                        }
                        _ => self.val(format!("load i64, ptr {p}, align 1, !tbaa {tag}")),
                    },
                })
            }
            Op::Store(a, v, off) => {
                let (p, tag) = (self.addr(*a, *off), self.memory_tag(*a, *off));
                let x = self.v(*v);
                let t = self.ty(*v);
                match t.int_info() {
                    Some((bits, _)) if bits < 64 => {
                        let n = self.val(format!("trunc i64 {x} to i{bits}"));
                        self.emit(format!("store i{bits} {n}, ptr {p}, align 1, !tbaa {tag}"));
                    }
                    _ if t == Type::Bool => {
                        let n = self.val(format!("zext i1 {x} to i8"));
                        self.emit(format!("store i8 {n}, ptr {p}, align 1, !tbaa {tag}"));
                    }
                    _ => self.emit(format!("store {} {x}, ptr {p}, align 1, !tbaa {tag}", lt(t))),
                }
                None
            }
            Op::AtomicLoad(a) => {
                let p = self.addr(*a, 0);
                Some(self.val(format!("load atomic i64, ptr {p} acquire, align 8")))
            }
            Op::AtomicAdd(a, n) => {
                let p = self.addr(*a, 0);
                let n = self.v(*n);
                Some(self.val(format!("atomicrmw add ptr {p}, i64 {n} acq_rel, align 8")))
            }
            Op::ThreadBase => Some(self.val("load i64, ptr @ts_thread_base, !tbaa !5")),
            Op::StrConst(t) => Some(self.g.strings[t].to_string()),
            Op::MemorySize => Some(self.val("load i64, ptr @ts_pages, !tbaa !5")),
            Op::MemoryGrow(n) => {
                let n = self.v(*n);
                let old = self.val("load i64, ptr @ts_pages, !tbaa !5");
                let new = self.val(format!("add i64 {old}, {n}"));
                let neg = self.val(format!("icmp slt i64 {n}, 0"));
                let big = self.val(format!("icmp sgt i64 {new}, {MAX_PAGES}"));
                let bad = self.val(format!("or i1 {neg}, {big}"));
                let kept = self.val(format!("select i1 {bad}, i64 {old}, i64 {new}"));
                self.emit(format!("store i64 {kept}, ptr @ts_pages, !tbaa !5"));
                Some(self.val(format!("select i1 {bad}, i64 -1, i64 {old}")))
            }
            Op::Take(_) => unreachable!("removed when the runtime library is linked"),
            Op::Bitcast(v) => {
                let x = self.v(*v);
                Some(if ty == Type::Double {
                    self.val(format!("bitcast i64 {x} to double"))
                } else if ty == Type::Float {
                    let b = self.val(format!("trunc i64 {x} to i32"));
                    self.val(format!("bitcast i32 {b} to float"))
                } else if self.ty(*v) == Type::Float {
                    let b = self.val(format!("bitcast float {x} to i32"));
                    self.val(format!("zext i32 {b} to i64"))
                } else {
                    self.val(format!("bitcast double {x} to i64"))
                })
            }
            Op::WriteMem(a, n) => {
                let p = self.addr(*a, 0);
                let n = self.v(*n);
                self.emit(format!("call void @ts_rt_out(ptr {p}, i64 {n})"));
                None
            }
            Op::TrapMem(a, n) => {
                let p = self.addr(*a, 0);
                let n = self.v(*n);
                self.emit(format!("call void @ts_rt_trap(ptr {p}, i64 {n})"));
                None
            }
            Op::ReadMem(a, n) => {
                let p = self.addr(*a, 0);
                let n = self.v(*n);
                Some(self.val(format!("call i64 @ts_rt_read(ptr {p}, i64 {n})")))
            }
            Op::Now(clock) => Some(self.val(format!("call i64 @ts_rt_now(i32 {clock})"))),
            Op::ArgsSizes => Some(self.val("call i64 @ts_rt_args_sizes()")),
            Op::ArgsGet(a) => {
                let p = self.addr(*a, 0);
                self.emit(format!("call void @ts_rt_args_get(ptr {p})"));
                None
            }
            Op::FileOpen(p, _, mode) => {
                let p = self.addr(*p, 0);
                let mode = self.v(*mode);
                Some(self.val(format!("call i64 @ts_rt_fopen(ptr {p}, i64 {mode})")))
            }
            Op::FileRead(h, a, n) | Op::FileWrite(h, a, n) => {
                let f = if matches!(inst.op, Op::FileRead(..)) { "fread" } else { "fwrite" };
                let (h, p, n) = (self.v(*h), self.addr(*a, 0), self.v(*n));
                Some(self.val(format!("call i64 @ts_rt_{f}(i64 {h}, ptr {p}, i64 {n})")))
            }
            Op::FileClose(h) => {
                let h = self.v(*h);
                Some(self.val(format!("call i64 @ts_rt_fclose(i64 {h})")))
            }
            Op::FileRemove(p, _) => {
                let p = self.addr(*p, 0);
                Some(self.val(format!("call i64 @ts_rt_remove(ptr {p})")))
            }
        };
        if let (Some(r), Some(v)) = (inst.result(), result) {
            self.vals[r.0 as usize] = v;
        }
        Ok(())
    }
}

/// The blocks reachable from the entry, in reverse postorder (so every
/// value's definition is generated before its uses).
fn rpo(f: &ir::Function) -> Vec<usize> {
    let n = f.blocks.len();
    let mut seen = vec![false; n];
    let mut post = Vec::new();
    let mut stack = vec![(0usize, 0usize)];
    seen[0] = true;
    while let Some((b, i)) = stack.pop() {
        let succ: Vec<usize> = f.blocks[b].term.targets().iter().map(|t| t.block.0 as usize).collect();
        if i < succ.len() {
            stack.push((b, i + 1));
            let s = succ[i];
            if !seen[s] {
                seen[s] = true;
                stack.push((s, 0));
            }
        } else {
            post.push(b);
        }
    }
    post.reverse();
    post
}
