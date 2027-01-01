//! Native backend: compiles tinyIR (with the runtime library linked in,
//! `ir::rt::link`) to an object file with Cranelift, the code generator
//! wasmtime and `rustc_codegen_cranelift` use. It compiles much faster
//! than going through C, which makes it the backend for debug builds; the
//! system C compiler is only used as the linker.
//!
//! The program keeps the memory model the Wasm backend has: tinyIR
//! addresses are offsets into one linear memory, here a 4 GiB region
//! reserved (not committed) with `mmap` at startup. Every function loads
//! the region's base once and adds it to the addresses it reads or writes.
//! Integers of every width are `i64` (narrow ones kept sign- or
//! zero-extended), `Bool` is `i8`, `Float`/`Double` are `f32`/`f64`, and
//! Swift's trapping arithmetic is spelled out with explicit checks. Output
//! is buffered and flushed at exit and on traps; a trap reports its message
//! on stderr and aborts, like the C backend.

use crate::ast::{BinOp, Type};
use crate::ir::{self, Const, Op, Terminator, UnaryOp, Value};
use crate::library;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{self as cl, AbiParam, AtomicRmwOp, BlockArg, InstBuilder, MemFlagsData, TrapCode, types};
use cranelift_codegen::settings::{self, Configurable};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_module::{DataDescription, DataId, FuncId, Linkage, Module as _, ModuleReloc, default_libcall_names};
use cranelift_object::{ObjectBuilder, ObjectModule};
use std::collections::HashMap;

/// Output buffer size (bytes).
const OUT_BUF_SIZE: i64 = 1 << 16;
/// Linear memory: reserved size and page size, as in Wasm.
const MEMORY_BYTES: i64 = 1 << 32;
const PAGE: i64 = 1 << 16;
const MAX_PAGES: i64 = MEMORY_BYTES / PAGE;
const OVERFLOW: &str = "Fatal error: Arithmetic overflow";

/// How hard Cranelift should optimize.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum OptLevel {
    None,
    Speed,
}

/// The operating systems the generated startup code knows (they differ in
/// `mmap` flags).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Os {
    Linux,
    MacOs,
}

impl Os {
    fn of(triple: &str) -> Result<Os, String> {
        if triple.contains("linux") {
            Ok(Os::Linux)
        } else if triple.contains("apple") || triple.contains("darwin") || triple.contains("macos") {
            Ok(Os::MacOs)
        } else {
            Err(format!("the target '{triple}' (supported: Linux and macOS on x86-64, AArch64 and RISC-V 64)"))
        }
    }

    /// The `clockid_t` of an [`Op::Now`] clock.
    fn clock_id(self, clock: u8) -> i64 {
        match (self, clock) {
            (_, ir::CLOCK_WALL) => 0, // CLOCK_REALTIME
            (Os::Linux, _) => 1,      // CLOCK_MONOTONIC
            (Os::MacOs, _) => 6,      // CLOCK_MONOTONIC
        }
    }

    /// `MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE`.
    fn map_flags(self) -> i64 {
        match self {
            Os::Linux => 0x02 | 0x20 | 0x4000,
            Os::MacOs => 0x02 | 0x1000 | 0x40,
        }
    }
}

/// Compiles `m` to an object file that defines `main`, for `target` (a
/// target triple such as `aarch64-unknown-linux-gnu`) or the host.
pub fn compile(m: &ir::Module, opt: OptLevel, target: Option<&str>) -> Result<Vec<u8>, String> {
    compile_cached(m, opt, target, None)
}

/// `compile`, with a cache of machine code per function in the file
/// `cache`: a function whose Cranelift IR is unchanged since the build
/// that wrote it is not compiled again. The file keeps the functions of
/// the latest build.
pub fn compile_cached(
    m: &ir::Module,
    opt: OptLevel,
    target: Option<&str>,
    cache: Option<&std::path::Path>,
) -> Result<Vec<u8>, String> {
    let mut flags = settings::builder();
    let set = |f: &mut settings::Builder, k: &str, v: &str| f.set(k, v).map_err(|e| e.to_string());
    set(&mut flags, "opt_level", if opt == OptLevel::Speed { "speed" } else { "none" })?;
    set(&mut flags, "is_pic", "true")?;
    let builder = match target {
        Some(t) => cranelift_codegen::isa::lookup_by_name(t).map_err(|e| format!("the target '{t}' ({e})"))?,
        None => cranelift_native::builder().map_err(|e| format!("this host ({e})"))?,
    };
    // How the running thread's variables are found (`Op::ThreadBase`).
    let macho = Os::of(&builder.triple().to_string()) == Ok(Os::MacOs);
    set(&mut flags, "tls_model", if macho { "macho" } else { "elf_gd" })?;
    let isa = builder.finish(settings::Flags::new(flags)).map_err(|e| e.to_string())?;
    let triple = isa.triple().to_string();
    let os = Os::of(&triple)?;
    let builder = ObjectBuilder::new(isa, "tinyswift", default_libcall_names()).map_err(|e| e.to_string())?;
    let mut g = Gen::new(ObjectModule::new(builder), m)?;
    g.os = os;
    g.code_cache = cache.map(|p| (p.to_path_buf(), CodeCache::load(p)));
    g.funcs.clock_ids = [os.clock_id(ir::CLOCK_WALL), os.clock_id(ir::CLOCK_MONOTONIC)];
    g.overflow_ops = !triple.starts_with("riscv");
    g.runtime()?;
    for (i, f) in m.funcs.iter().enumerate() {
        g.function(i, f)?;
    }
    g.entry()?;
    g.compile_all()?;
    g.module.finish().emit().map_err(|e| e.to_string())
}

fn valty(t: Type) -> cl::Type {
    match t {
        Type::Bool => types::I8,
        Type::Float => types::F32,
        Type::Double => types::F64,
        _ => types::I64,
    }
}

fn err(e: impl std::fmt::Display) -> String {
    e.to_string()
}

/// Machine code of functions from an earlier build, by Cranelift's cache
/// key (a hash of the function's IR and the target).
#[derive(Default)]
struct CodeCache(HashMap<Vec<u8>, Vec<u8>>);

impl CodeCache {
    /// Reads a cache file: entries of a 4-byte little-endian key length, the
    /// key, a 4-byte value length and the value. A damaged file reads as
    /// the entries before the damage.
    fn load(path: &std::path::Path) -> Self {
        let mut map = HashMap::new();
        let Ok(data) = std::fs::read(path) else { return Self(map) };
        let mut rest = &data[..];
        let take = |rest: &mut &[u8]| -> Option<Vec<u8>> {
            let n = u32::from_le_bytes(rest.get(..4)?.try_into().ok()?) as usize;
            let v = rest.get(4..4 + n)?.to_vec();
            *rest = &rest[4 + n..];
            Some(v)
        };
        while let (Some(k), Some(v)) = (take(&mut rest), take(&mut rest)) {
            map.insert(k, v);
        }
        Self(map)
    }

    /// Writes the entries this build used or made, replacing the file
    /// atomically (a concurrent build reads the old file or the new one).
    fn save(&self, path: &std::path::Path, views: Vec<CacheView>) {
        let mut out = Vec::new();
        let mut put = |k: &[u8], v: &[u8]| {
            for part in [k, v] {
                out.extend_from_slice(&(part.len() as u32).to_le_bytes());
                out.extend_from_slice(part);
            }
        };
        let mut any_new = false;
        let mut used = 0;
        for view in views {
            for k in view.used.into_inner() {
                if let Some(v) = self.0.get(&k) {
                    put(&k, v);
                    used += 1;
                }
            }
            for (k, v) in view.new {
                put(&k, &v);
                any_new = true;
            }
        }
        if !any_new && used == self.0.len() {
            return; // unchanged
        }
        let tmp = path.with_extension(format!("tmp{}", std::process::id()));
        if std::fs::write(&tmp, &out).is_ok() {
            let _ = std::fs::rename(&tmp, path);
        }
        let _ = std::fs::remove_file(&tmp);
    }
}

/// One code generation thread's view of the cache: lookups in the shared
/// entries, and the entries it used and made.
struct CacheView<'a> {
    shared: Option<&'a CodeCache>,
    used: std::cell::RefCell<Vec<Vec<u8>>>,
    new: Vec<(Vec<u8>, Vec<u8>)>,
}

impl cranelift_codegen::incremental_cache::CacheKvStore for CacheView<'_> {
    fn get(&self, key: &[u8]) -> Option<std::borrow::Cow<'_, [u8]>> {
        let v = self.shared?.0.get(key)?;
        self.used.borrow_mut().push(key.to_vec());
        Some(std::borrow::Cow::Borrowed(v))
    }

    fn insert(&mut self, key: &[u8], val: Vec<u8>) {
        self.new.push((key.to_vec(), val));
    }
}

/// Imported C library functions and the runtime helpers defined here.
struct Funcs {
    write: FuncId,
    read: FuncId,
    strlen: FuncId,
    args_sizes: FuncId,
    args_get: FuncId,
    fopen: FuncId,
    fread: FuncId,
    fwrite: FuncId,
    fclose: FuncId,
    remove: FuncId,
    open_file: FuncId,
    write_file: FuncId,
    clock_gettime: FuncId,
    /// The target's `clockid_t` numbers, by [`Op::Now`] clock.
    clock_ids: [i64; 2],
    mmap: FuncId,
    memcpy: FuncId,
    abort: FuncId,
    fflush: FuncId,
    flush: FuncId,
    out: FuncId,
    print_u64: FuncId,
    print_i64: FuncId,
    print_bool: FuncId,
    trap: FuncId,
}

struct Gen<'m> {
    module: ObjectModule,
    ctx: cranelift_codegen::Context,
    fctx: FunctionBuilderContext,
    funcs: Funcs,
    /// The program's functions, by name.
    user: HashMap<&'m str, FuncId>,
    /// Data objects: linear memory's base address, its size in pages, the
    /// output buffer and its fill.
    base: DataId,
    pages: DataId,
    buf: DataId,
    outpos: DataId,
    /// With several threads: the thread-local address of the running
    /// thread's runtime state (`Op::ThreadBase`).
    thread_base: Option<DataId>,
    /// `argc` and `argv`, as `main` received them.
    args: DataId,
    /// Each global variable is a data object of its own: its offset in a
    /// common one would be part of the code that uses it, which would then
    /// not be reused from the code cache once another global is added.
    globals: HashMap<&'m str, (DataId, Type)>,
    /// Read-only byte strings (messages and printed text).
    texts: HashMap<String, DataId>,
    /// For each string literal, a word that holds its object's address in
    /// linear memory. Code loads it from there because the addresses move
    /// when any literal in the program changes (see `globals`).
    strings: HashMap<String, DataId>,
    static_data: Option<ir::rt::StaticData>,
    /// Functions built but not yet compiled to machine code.
    pending: Vec<(FuncId, cl::Function, String)>,
    /// `ir::Module::library`.
    library: &'m str,
    /// The machine code cache file and its entries (`compile_cached`).
    code_cache: Option<(std::path::PathBuf, CodeCache)>,
    os: Os,
    overflow_ops: bool,
}

/// Functions with more results than this return them through memory: the
/// caller passes the address of a stack area (8 bytes per result) as an
/// extra first parameter. (Cranelift's native calling conventions only
/// return what fits in registers.)
const MAX_RESULTS: usize = 2;

/// The signature of a program function (see [`MAX_RESULTS`]).
fn user_sig(module: &ObjectModule, params: &[cl::Type], results: &[cl::Type]) -> cl::Signature {
    if results.len() > MAX_RESULTS {
        let mut p = vec![types::I64];
        p.extend_from_slice(params);
        sig(module, &p, &[])
    } else {
        sig(module, params, results)
    }
}

fn sig(module: &ObjectModule, params: &[cl::Type], results: &[cl::Type]) -> cl::Signature {
    let mut s = module.make_signature();
    s.params.extend(params.iter().map(|t| AbiParam::new(*t)));
    s.returns.extend(results.iter().map(|t| AbiParam::new(*t)));
    s
}

impl<'m> Gen<'m> {
    fn new(mut module: ObjectModule, m: &'m ir::Module) -> Result<Self, String> {
        use types::{I8, I32, I64};
        let mut decl = |name: &str, linkage, p: &[cl::Type], r: &[cl::Type]| {
            let mut s = sig(&module, p, r);
            // C's `int` is sign-extended, as `c_call` declares it: a program
            // may declare the same function (`write`) with `@_extern(c)`.
            if linkage == Linkage::Import {
                for a in s.params.iter_mut().chain(s.returns.iter_mut()) {
                    if a.value_type == I32 {
                        *a = a.sext();
                    }
                }
            }
            module.declare_function(&library::symbol(name, &m.library), linkage, &s).map_err(err)
        };
        // Threads share the output (`crate::parallel`).
        let (flush, out, linkage) = if m.parallel {
            ("ts_par_flush", "ts_par_out", Linkage::Import)
        } else {
            ("ts_rt_flush", "ts_rt_out", if m.library.is_empty() { Linkage::Local } else { Linkage::Export })
        };
        let funcs = Funcs {
            write: decl("write", Linkage::Import, &[I32, I64, I64], &[I64])?,
            read: decl("read", Linkage::Import, &[I32, I64, I64], &[I64])?,
            strlen: decl("strlen", Linkage::Import, &[I64], &[I64])?,
            args_sizes: decl("ts_rt_args_sizes", Linkage::Local, &[], &[I64])?,
            args_get: decl("ts_rt_args_get", Linkage::Local, &[I64], &[])?,
            fopen: decl("fopen", Linkage::Import, &[I64, I64], &[I64])?,
            fread: decl("fread", Linkage::Import, &[I64, I64, I64, I64], &[I64])?,
            fwrite: decl("fwrite", Linkage::Import, &[I64, I64, I64, I64], &[I64])?,
            fclose: decl("fclose", Linkage::Import, &[I64], &[I32])?,
            remove: decl("remove", Linkage::Import, &[I64], &[I32])?,
            open_file: decl("ts_rt_open_file", Linkage::Local, &[I64, I64], &[I64])?,
            write_file: decl("ts_rt_write_file", Linkage::Local, &[I64, I64, I64], &[I64])?,
            clock_gettime: decl("clock_gettime", Linkage::Import, &[I32, I64], &[I32])?,
            clock_ids: [0, 1],
            mmap: decl("mmap", Linkage::Import, &[I64, I64, I32, I32, I32, I64], &[I64])?,
            memcpy: decl("memcpy", Linkage::Import, &[I64, I64, I64], &[I64])?,
            abort: decl("abort", Linkage::Import, &[], &[])?,
            fflush: decl("fflush", Linkage::Import, &[I64], &[I32])?,
            flush: decl(flush, linkage, &[], &[])?,
            out: decl(out, linkage, &[I64, I64], &[])?,
            print_u64: decl("ts_rt_print_u64", Linkage::Local, &[I64], &[])?,
            print_i64: decl("ts_rt_print_i64", Linkage::Local, &[I64], &[])?,
            print_bool: decl("ts_rt_print_bool", Linkage::Local, &[I8], &[])?,
            trap: decl("ts_rt_trap", Linkage::Local, &[I64, I64], &[])?,
        };
        let mut user = HashMap::new();
        for (i, f) in m.funcs.iter().enumerate() {
            let params: Vec<cl::Type> = f.params.iter().map(|t| valty(*t)).collect();
            let results: Vec<cl::Type> = f.ret.iter().map(|t| valty(*t)).collect();
            let s = user_sig(&module, &params, &results);
            let export = m.exports.iter().find(|e| e.func == f.name && !m.library.is_empty());
            let (name, linkage) = match export {
                Some(e) => (e.name.clone(), Linkage::Export),
                None => (format!("ts_f{i}"), Linkage::Local),
            };
            user.insert(f.name.as_str(), module.declare_function(&name, linkage, &s).map_err(err)?);
        }
        let mut zeroed = |name: &str, size: usize| -> Result<DataId, String> {
            let id = module.declare_data(name, Linkage::Local, true, false).map_err(err)?;
            let mut d = DataDescription::new();
            d.define_zeroinit(size.max(8));
            d.set_align(16);
            module.define_data(id, &d).map_err(err)?;
            Ok(id)
        };
        let base = zeroed("ts_base", 8)?;
        let pages = zeroed("ts_pages", 8)?;
        let buf = zeroed("ts_out_buf", OUT_BUF_SIZE as usize)?;
        let outpos = zeroed("ts_out_pos", 8)?;
        let args = zeroed("ts_args", 16)?;
        let mut globals = HashMap::new();
        for (i, (g, t)) in m.globals.iter().enumerate() {
            globals.insert(g.as_str(), (zeroed(&format!("ts_global{i}"), 8)?, *t));
        }
        let thread_base = if m.parallel {
            let name = library::symbol("ts_thread_base", &m.library);
            Some(module.declare_data(&name, Linkage::Import, true, true).map_err(err)?)
        } else {
            None
        };
        let (static_data, addresses) = ir::rt::StaticData::new(m);
        let mut addresses: Vec<(String, u32)> = addresses.into_iter().collect();
        addresses.sort_by_key(|(_, at)| *at);
        let mut strings = HashMap::new();
        for (i, (s, at)) in addresses.into_iter().enumerate() {
            let id = module.declare_data(&format!("ts_str{i}"), Linkage::Local, false, false).map_err(err)?;
            let mut d = DataDescription::new();
            d.define((at as u64).to_le_bytes().into());
            d.set_align(8);
            module.define_data(id, &d).map_err(err)?;
            strings.insert(s, id);
        }
        Ok(Gen {
            module,
            ctx: cranelift_codegen::Context::new(),
            fctx: FunctionBuilderContext::new(),
            funcs,
            user,
            base,
            pages,
            buf,
            outpos,
            thread_base,
            args,
            globals,
            texts: HashMap::new(),
            strings,
            static_data: Some(static_data),
            pending: Vec::new(),
            code_cache: None,
            os: Os::Linux,
            overflow_ops: true,
            library: &m.library,
        })
    }

    /// A read-only data object holding `bytes`.
    fn bytes(&mut self, name: &str, bytes: &[u8]) -> Result<DataId, String> {
        let id = self.module.declare_data(name, Linkage::Local, false, false).map_err(err)?;
        let mut d = DataDescription::new();
        d.define(bytes.to_vec().into_boxed_slice());
        self.module.define_data(id, &d).map_err(err)?;
        Ok(id)
    }

    fn text(&mut self, s: &str) -> Result<DataId, String> {
        if let Some(id) = self.texts.get(s) {
            return Ok(*id);
        }
        let id = self.bytes(&format!("ts_text{}", self.texts.len()), s.as_bytes())?;
        self.texts.insert(s.to_string(), id);
        Ok(id)
    }

    /// Queues the function under construction in `self.ctx` as `id`, for
    /// `compile_all`.
    fn define(&mut self, id: FuncId, what: &str) -> Result<(), String> {
        let func = std::mem::replace(&mut self.ctx.func, cl::Function::new());
        self.pending.push((id, func, what.to_string()));
        self.module.clear_context(&mut self.ctx);
        Ok(())
    }

    /// Compiles the queued functions to machine code, on all cores, and
    /// adds them to the object file.
    fn compile_all(&mut self) -> Result<(), String> {
        type Compiled = (FuncId, u64, Vec<u8>, Vec<ModuleReloc>);
        let jobs = std::mem::take(&mut self.pending);
        let threads = std::thread::available_parallelism().map_or(1, |n| n.get()).clamp(1, jobs.len().max(1));
        let mut chunks: Vec<Vec<(FuncId, cl::Function, String)>> = (0..threads).map(|_| Vec::new()).collect();
        for (i, job) in jobs.into_iter().enumerate() {
            chunks[i % threads].push(job);
        }
        let isa = self.module.isa();
        let cache = self.code_cache.as_ref().map(|(_, c)| c);
        let compile =
            |store: &mut CacheView, (id, func, what): (FuncId, cl::Function, String)| -> Result<Compiled, String> {
                let mut ctx = cranelift_codegen::Context::for_function(func);
                let code = if store.shared.is_some() {
                    ctx.compile_with_cache(isa, store, &mut Default::default()).map(|(code, _)| code)
                } else {
                    ctx.compile(isa, &mut Default::default())
                }
                .map_err(|e| format!("{what}: {:?}", e.inner))?;
                let align = code.buffer.min_alignment as u64;
                let bytes = code.buffer.data().to_vec();
                let relocs = code.buffer.relocs().to_vec();
                let relocs = relocs.iter().map(|r| ModuleReloc::from_mach_reloc(r, &ctx.func, id)).collect();
                Ok((id, align, bytes, relocs))
            };
        let (results, views): (Vec<Vec<Result<Compiled, String>>>, Vec<CacheView>) = std::thread::scope(|s| {
            let handles: Vec<_> = chunks
                .into_iter()
                .map(|chunk| {
                    s.spawn(move || {
                        let mut store = CacheView { shared: cache, used: Default::default(), new: Vec::new() };
                        let out = chunk.into_iter().map(|job| compile(&mut store, job)).collect::<Vec<_>>();
                        (out, store)
                    })
                })
                .collect();
            handles.into_iter().map(|h| h.join().expect("code generation thread")).unzip()
        });
        if let Some((path, cache)) = &self.code_cache {
            if std::env::var_os("TINYSWIFT_TIME_PASSES").is_some() {
                let reused: usize = views.iter().map(|v| v.used.borrow().len()).sum();
                eprintln!(
                    "reused machine code of {reused} of {} functions",
                    results.iter().map(Vec::len).sum::<usize>()
                );
            }
            cache.save(path, views);
        }
        for r in results.into_iter().flatten() {
            let (id, align, bytes, relocs) = r?;
            self.module.define_function_bytes(id, align, &bytes, &relocs).map_err(err)?;
        }
        Ok(())
    }

    /// `flush` and `out`: buffered output for programs with one thread.
    fn output(&mut self, cfg: cranelift_codegen::isa::TargetFrontendConfig) -> Result<(), String> {
        use types::{I32, I64};
        let library = !self.library.is_empty();
        // flush(): write the buffered bytes to stdout.
        self.ctx.func.signature = sig(&self.module, &[], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            h.entry();
            let n = h.load_data(h.outpos, I64);
            let has = h.fb.ins().icmp_imm_s(IntCC::NotEqual, n, 0);
            let (yes, done) = (h.fb.create_block(), h.fb.create_block());
            h.fb.ins().brif(has, yes, &[], done, &[]);
            h.fb.switch_to_block(yes);
            // After what a library's C program has printed.
            if library {
                let null = h.fb.ins().iconst(I64, 0);
                h.call(h.funcs.fflush, &[null]);
            }
            let buf = h.data_addr(h.buf);
            let fd = h.fb.ins().iconst(I32, 1);
            h.call(h.funcs.write, &[fd, buf, n]);
            let zero = h.fb.ins().iconst(I64, 0);
            h.store_data(h.outpos, zero);
            h.fb.ins().jump(done, &[]);
            h.fb.switch_to_block(done);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.flush, "flush")?;

        // out(ptr, len): append host bytes to the buffer.
        self.ctx.func.signature = sig(&self.module, &[I64, I64], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            let (ptr, len) = (params[0], params[1]);
            let pos = h.load_data(h.outpos, I64);
            let end = h.fb.ins().iadd(pos, len);
            let full = h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThan, end, OUT_BUF_SIZE);
            let (flush, copy) = (h.fb.create_block(), h.fb.create_block());
            h.fb.ins().brif(full, flush, &[], copy, &[]);
            h.fb.switch_to_block(flush);
            h.call(h.funcs.flush, &[]);
            let big = h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThanOrEqual, len, OUT_BUF_SIZE);
            let direct = h.fb.create_block();
            h.fb.ins().brif(big, direct, &[], copy, &[]);
            h.fb.switch_to_block(direct);
            if library {
                let null = h.fb.ins().iconst(I64, 0);
                h.call(h.funcs.fflush, &[null]);
            }
            let fd = h.fb.ins().iconst(I32, 1);
            h.call(h.funcs.write, &[fd, ptr, len]);
            h.fb.ins().return_(&[]);
            h.fb.switch_to_block(copy);
            let pos = h.load_data(h.outpos, I64);
            let buf = h.data_addr(h.buf);
            let dst = h.fb.ins().iadd(buf, pos);
            h.call(h.funcs.memcpy, &[dst, ptr, len]);
            let end = h.fb.ins().iadd(pos, len);
            h.store_data(h.outpos, end);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.out, "out")
    }

    /// The output helpers and the trap reporter.
    fn runtime(&mut self) -> Result<(), String> {
        use types::{I8, I32, I64};
        let cfg = self.module.isa().frontend_config();
        let msg_true = self.text("true")?;
        let msg_false = self.text("false")?;

        if self.thread_base.is_none() {
            self.output(cfg)?;
        }

        // print_u64(v): decimal digits, written backwards into a stack slot.
        self.ctx.func.signature = sig(&self.module, &[I64], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let slot = fb.create_sized_stack_slot(cl::StackSlotData::new(cl::StackSlotKind::ExplicitSlot, 24, 0));
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let v = h.entry()[0];
            let start = h.fb.ins().stack_addr(I64, slot, 0);
            let end = h.fb.ins().iadd_imm_s(start, 24);
            let lp = h.fb.create_block();
            h.fb.append_block_param(lp, I64);
            h.fb.append_block_param(lp, I64);
            h.fb.ins().jump(lp, &[BlockArg::Value(v), BlockArg::Value(end)]);
            h.fb.switch_to_block(lp);
            let (v, p) = (h.fb.block_params(lp)[0], h.fb.block_params(lp)[1]);
            let p = h.fb.ins().iadd_imm_s(p, -1);
            let digit = h.fb.ins().urem_imm_u(v, 10);
            let digit = h.fb.ins().iadd_imm_s(digit, b'0' as i64);
            h.fb.ins().istore8(MemFlagsData::trusted(), digit, p, 0);
            let rest = h.fb.ins().udiv_imm_u(v, 10);
            let more = h.fb.ins().icmp_imm_s(IntCC::NotEqual, rest, 0);
            let done = h.fb.create_block();
            h.fb.ins().brif(more, lp, &[BlockArg::Value(rest), BlockArg::Value(p)], done, &[]);
            h.fb.switch_to_block(done);
            let len = h.fb.ins().isub(end, p);
            h.call(h.funcs.out, &[p, len]);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.print_u64, "print_u64")?;

        // print_i64(v)
        let minus = self.text("-")?;
        self.ctx.func.signature = sig(&self.module, &[I64], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let v = h.entry()[0];
            let neg = h.fb.ins().icmp_imm_s(IntCC::SignedLessThan, v, 0);
            let (yes, done) = (h.fb.create_block(), h.fb.create_block());
            h.fb.ins().brif(neg, yes, &[], done, &[]);
            h.fb.switch_to_block(yes);
            let p = h.data_addr(minus);
            let one = h.fb.ins().iconst(I64, 1);
            h.call(h.funcs.out, &[p, one]);
            h.fb.ins().jump(done, &[]);
            h.fb.switch_to_block(done);
            let abs = h.fb.ins().iabs(v);
            h.call(h.funcs.print_u64, &[abs]);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.print_i64, "print_i64")?;

        // print_bool(b)
        self.ctx.func.signature = sig(&self.module, &[I8], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let b = h.entry()[0];
            let t = h.data_addr(msg_true);
            let f = h.data_addr(msg_false);
            let p = h.fb.ins().select(b, t, f);
            let four = h.fb.ins().iconst(I64, 4);
            let five = h.fb.ins().iconst(I64, 5);
            let n = h.fb.ins().select(b, four, five);
            h.call(h.funcs.out, &[p, n]);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.print_bool, "print_bool")?;

        // trap(msg, len): flush stdout, report on stderr, abort.
        self.ctx.func.signature = sig(&self.module, &[I64, I64], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            h.call(h.funcs.flush, &[]);
            let fd = h.fb.ins().iconst(I32, 2);
            h.call(h.funcs.write, &[fd, params[0], params[1]]);
            h.call(h.funcs.abort, &[]);
            h.fb.ins().trap(TrapCode::unwrap_user(1));
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.trap, "trap")?;

        // args_sizes(): the argument count << 32 | the bytes they take
        // with their terminating zeros.
        self.ctx.func.signature = sig(&self.module, &[], &[I64]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            h.entry();
            let at = h.data_addr(self.args);
            let argc = h.fb.ins().load(I64, MemFlagsData::trusted(), at, 0);
            let argv = h.fb.ins().load(I64, MemFlagsData::trusted(), at, 8);
            let (lp, body, done) = (h.fb.create_block(), h.fb.create_block(), h.fb.create_block());
            h.fb.append_block_param(lp, I64);
            h.fb.append_block_param(lp, I64);
            let zero = h.fb.ins().iconst(I64, 0);
            h.fb.ins().jump(lp, &[BlockArg::Value(zero), BlockArg::Value(zero)]);
            h.fb.switch_to_block(lp);
            let (i, total) = (h.fb.block_params(lp)[0], h.fb.block_params(lp)[1]);
            let more = h.fb.ins().icmp(IntCC::SignedLessThan, i, argc);
            h.fb.ins().brif(more, body, &[], done, &[]);
            h.fb.switch_to_block(body);
            let slot = h.fb.ins().ishl_imm_u(i, 3);
            let slot = h.fb.ins().iadd(argv, slot);
            let arg = h.fb.ins().load(I64, MemFlagsData::trusted(), slot, 0);
            let n = h.call(h.funcs.strlen, &[arg])[0];
            let more_bytes = h.fb.ins().iadd(total, n);
            let more_bytes = h.fb.ins().iadd_imm_s(more_bytes, 1);
            let next = h.fb.ins().iadd_imm_s(i, 1);
            h.fb.ins().jump(lp, &[BlockArg::Value(next), BlockArg::Value(more_bytes)]);
            h.fb.switch_to_block(done);
            let hi = h.fb.ins().ishl_imm_u(argc, 32);
            let r = h.fb.ins().bor(hi, total);
            h.fb.ins().return_(&[r]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.args_sizes, "args_sizes")?;

        // args_get(dst): the arguments copied to `dst`, each with its zero.
        self.ctx.func.signature = sig(&self.module, &[I64], &[]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            let at = h.data_addr(self.args);
            let argc = h.fb.ins().load(I64, MemFlagsData::trusted(), at, 0);
            let argv = h.fb.ins().load(I64, MemFlagsData::trusted(), at, 8);
            let (lp, body, done) = (h.fb.create_block(), h.fb.create_block(), h.fb.create_block());
            h.fb.append_block_param(lp, I64);
            h.fb.append_block_param(lp, I64);
            let zero = h.fb.ins().iconst(I64, 0);
            h.fb.ins().jump(lp, &[BlockArg::Value(zero), BlockArg::Value(params[0])]);
            h.fb.switch_to_block(lp);
            let (i, dst) = (h.fb.block_params(lp)[0], h.fb.block_params(lp)[1]);
            let more = h.fb.ins().icmp(IntCC::SignedLessThan, i, argc);
            h.fb.ins().brif(more, body, &[], done, &[]);
            h.fb.switch_to_block(body);
            let slot = h.fb.ins().ishl_imm_u(i, 3);
            let slot = h.fb.ins().iadd(argv, slot);
            let arg = h.fb.ins().load(I64, MemFlagsData::trusted(), slot, 0);
            let n = h.call(h.funcs.strlen, &[arg])[0];
            let n = h.fb.ins().iadd_imm_s(n, 1);
            h.call(h.funcs.memcpy, &[dst, arg, n]);
            let dst = h.fb.ins().iadd(dst, n);
            let next = h.fb.ins().iadd_imm_s(i, 1);
            h.fb.ins().jump(lp, &[BlockArg::Value(next), BlockArg::Value(dst)]);
            h.fb.switch_to_block(done);
            h.fb.ins().return_(&[]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.args_get, "args_get")?;

        // open_file(path, mode): fopen with "rb" (mode 0) or "wb"; -1 when
        // it fails.
        let (rb, wb) = (self.text("rb\0")?, self.text("wb\0")?);
        self.ctx.func.signature = sig(&self.module, &[I64, I64], &[I64]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            let (r, w) = (h.data_addr(rb), h.data_addr(wb));
            let mode = h.fb.ins().select(params[1], w, r);
            let f = h.call(h.funcs.fopen, &[params[0], mode])[0];
            let null = h.fb.ins().icmp_imm_s(IntCC::Equal, f, 0);
            let minus = h.fb.ins().iconst(I64, -1);
            let r = h.fb.ins().select(null, minus, f);
            h.fb.ins().return_(&[r]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.open_file, "open_file")?;

        // write_file(file, p, n): how many bytes it wrote. A file of 1 or 2
        // is standard output or error, which all output so far comes before.
        self.ctx.func.signature = sig(&self.module, &[I64, I64, I64], &[I64]);
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            let (standard, file) = (h.fb.create_block(), h.fb.create_block());
            let is_standard = h.fb.ins().icmp_imm_u(IntCC::UnsignedLessThan, params[0], 3);
            h.fb.ins().brif(is_standard, standard, &[], file, &[]);
            h.fb.switch_to_block(standard);
            h.call(h.funcs.flush, &[]);
            let fd = h.fb.ins().ireduce(I32, params[0]);
            let r = h.call(h.funcs.write, &[fd, params[1], params[2]])[0];
            h.fb.ins().return_(&[r]);
            h.fb.switch_to_block(file);
            let one = h.fb.ins().iconst(I64, 1);
            let r = h.call(h.funcs.fwrite, &[params[1], one, params[2], params[0]])[0];
            h.fb.ins().return_(&[r]);
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(self.funcs.write_file, "write_file")
    }

    /// `main`: reserve linear memory, copy the static data in, run the
    /// program, flush its output. A library's `ts_lib_start` does the first
    /// two (and what little `main` has to do there), once.
    fn entry(&mut self) -> Result<(), String> {
        use types::{I32, I64};
        let cfg = self.module.isa().frontend_config();
        let (data, pages) = self.static_data.take().ok_or("a second entry point")?.segments();
        let mut segments = Vec::new();
        for (i, (addr, bytes)) in data.into_iter().enumerate() {
            segments.push((addr, self.bytes(&format!("ts_static{i}"), &bytes)?, bytes.len()));
        }
        let main = *self.user.get("main").ok_or("no main function")?;
        let library = !self.library.is_empty();
        let name = if library { library::symbol(library::START, self.library) } else { "main".into() };
        let signature = if library { sig(&self.module, &[], &[]) } else { sig(&self.module, &[I32, I64], &[I32]) };
        let id = self.module.declare_function(&name, Linkage::Export, &signature).map_err(err)?;
        self.ctx.func.signature = signature;
        {
            let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
            let mut h = Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos);
            let params = h.entry();
            if library {
                let old = h.load_data(self.base, I64);
                let (done, start) = (h.fb.create_block(), h.fb.create_block());
                h.fb.ins().brif(old, done, &[], start, &[]);
                h.fb.switch_to_block(done);
                h.fb.ins().return_(&[]);
                h.fb.switch_to_block(start);
            }
            // PROT_READ | PROT_WRITE; MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE.
            let flags = self.os.map_flags();
            let args = [
                h.fb.ins().iconst(I64, 0),
                h.fb.ins().iconst(I64, MEMORY_BYTES),
                h.fb.ins().iconst(I32, 3),
                h.fb.ins().iconst(I32, flags),
                h.fb.ins().iconst(I32, -1),
                h.fb.ins().iconst(I64, 0),
            ];
            let base = h.call(h.funcs.mmap, &args)[0];
            if !library {
                let argc = h.fb.ins().sextend(I64, params[0]);
                let at = h.data_addr(self.args);
                h.fb.ins().store(MemFlagsData::trusted(), argc, at, 0);
                h.fb.ins().store(MemFlagsData::trusted(), params[1], at, 8);
            }
            h.store_data(self.base, base);
            let pages = h.fb.ins().iconst(I64, pages as i64);
            h.store_data(self.pages, pages);
            for (addr, data, len) in segments {
                let dst = h.fb.ins().iadd_imm_s(base, addr as i64);
                let src = h.data_addr(data);
                let n = h.fb.ins().iconst(I64, len as i64);
                h.call(h.funcs.memcpy, &[dst, src, n]);
            }
            h.call(main, &[]);
            if library {
                h.fb.ins().return_(&[]);
            } else {
                h.call(h.funcs.flush, &[]);
                let zero = h.fb.ins().iconst(I32, 0);
                h.fb.ins().return_(&[zero]);
            }
            h.fb.seal_all_blocks();
            drop(h);
            fb.finalize(cfg);
        }
        self.define(id, &name)
    }

    fn function(&mut self, index: usize, f: &'m ir::Function) -> Result<(), String> {
        let cfg = self.module.isa().frontend_config();
        let params: Vec<cl::Type> = f.params.iter().map(|t| valty(*t)).collect();
        let results: Vec<cl::Type> = f.ret.iter().map(|t| valty(*t)).collect();
        self.ctx.func.signature = user_sig(&self.module, &params, &results);
        // Value types, and the texts this function needs (declared first:
        // they borrow the module mutably).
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
        let mut texts = HashMap::new();
        for s in messages(f, &tys) {
            let id = self.text(&s)?;
            texts.insert(s, id);
        }
        let hook = |n: &str| self.user.get(n).copied();
        let hooks = (hook("rt:_tsPrintFloat"), hook("rt:_tsPrintDouble"));
        let mut fb = FunctionBuilder::new(&mut self.ctx.func, &mut self.fctx);
        let mut g = FnGen {
            h: Helpers::new(&mut self.module, &mut fb, &self.funcs, self.buf, self.outpos),
            f,
            tys,
            vals: vec![None; f.next_value as usize],
            blocks: Vec::new(),
            base: None,
            sret: None,
            overflow_ops: self.overflow_ops,
            user: &self.user,
            hooks,
            texts: &texts,
            globals: &self.globals,
            pages: self.pages,
            thread_base: self.thread_base,
            base_data: self.base,
            strings: &self.strings,
            sigs: HashMap::new(),
            library: self.library,
        };
        g.run()?;
        drop(g);
        fb.finalize(cfg);
        let name = f.name.clone();
        self.define(self.user[f.name.as_str()], &format!("function {index} ({name})"))
    }
}

/// Every text a function prints or traps with.
fn messages(f: &ir::Function, tys: &[Type]) -> Vec<String> {
    let mut out = vec![OVERFLOW.to_string()];
    let push = |out: &mut Vec<String>, s: String| out.push(s);
    for b in &f.blocks {
        for inst in &b.insts {
            match &inst.op {
                Op::PrintStr(s) => push(&mut out, s.clone()),
                Op::Check(_, msg) => push(&mut out, format!("{msg}\n")),
                Op::Binary(BinOp::Div | BinOp::Rem, ..) => {
                    for m in [DIV_ZERO, REM_ZERO, DIV_OVERFLOW, REM_OVERFLOW] {
                        push(&mut out, format!("{m}\n"));
                    }
                }
                Op::Convert(a) => {
                    let (from, to) = (tys[a.0 as usize], inst.results[0].1);
                    if from.is_float() && !to.is_float() {
                        for w in CONVERT_WHY {
                            push(&mut out, format!("{}\n", convert_msg(from, to, w)));
                        }
                    } else {
                        push(&mut out, format!("{NEGATIVE}\n"));
                        push(&mut out, format!("{BITS}\n"));
                    }
                }
                _ => {}
            }
        }
        if let Terminator::Trap(msg) = &b.term {
            push(&mut out, format!("{msg}\n"));
        }
    }
    out.push(format!("{OVERFLOW}\n"));
    out
}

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

/// Shared code-building helpers.
struct Helpers<'a, 'b> {
    module: &'a mut ObjectModule,
    fb: &'a mut FunctionBuilder<'b>,
    funcs: &'a Funcs,
    buf: DataId,
    outpos: DataId,
    refs: HashMap<FuncId, cl::FuncRef>,
    data_refs: HashMap<DataId, cl::GlobalValue>,
}

impl<'a, 'b> Helpers<'a, 'b> {
    fn new(
        module: &'a mut ObjectModule,
        fb: &'a mut FunctionBuilder<'b>,
        funcs: &'a Funcs,
        buf: DataId,
        outpos: DataId,
    ) -> Self {
        Helpers { module, fb, funcs, buf, outpos, refs: HashMap::new(), data_refs: HashMap::new() }
    }

    /// Creates and enters the entry block; returns the parameters.
    fn entry(&mut self) -> Vec<cl::Value> {
        let b = self.fb.create_block();
        self.fb.append_block_params_for_function_params(b);
        self.fb.switch_to_block(b);
        self.fb.block_params(b).to_vec()
    }

    fn call(&mut self, f: FuncId, args: &[cl::Value]) -> Vec<cl::Value> {
        let r = *self.refs.entry(f).or_insert_with(|| self.module.declare_func_in_func(f, self.fb.func));
        let inst = self.fb.ins().call(r, args);
        self.fb.inst_results(inst).to_vec()
    }

    fn data_addr(&mut self, d: DataId) -> cl::Value {
        let gv = *self.data_refs.entry(d).or_insert_with(|| self.module.declare_data_in_func(d, self.fb.func));
        self.fb.ins().symbol_value(types::I64, gv)
    }

    fn load_data(&mut self, d: DataId, t: cl::Type) -> cl::Value {
        let p = self.data_addr(d);
        self.fb.ins().load(t, MemFlagsData::trusted(), p, 0)
    }

    /// The running thread's value of a thread-local word.
    fn load_thread_data(&mut self, d: DataId) -> cl::Value {
        let gv = *self.data_refs.entry(d).or_insert_with(|| self.module.declare_data_in_func(d, self.fb.func));
        let p = self.fb.ins().tls_value(types::I64, gv);
        self.fb.ins().load(types::I64, MemFlagsData::trusted(), p, 0)
    }

    fn store_data(&mut self, d: DataId, v: cl::Value) {
        let p = self.data_addr(d);
        self.fb.ins().store(MemFlagsData::trusted(), v, p, 0);
    }
}

struct FnGen<'a, 'b, 'm> {
    h: Helpers<'a, 'b>,
    /// `ir::Module::library`.
    library: &'m str,
    f: &'m ir::Function,
    tys: Vec<Type>,
    vals: Vec<Option<cl::Value>>,
    blocks: Vec<cl::Block>,
    /// Linear memory's base address, loaded in the entry block.
    base: Option<cl::Value>,
    /// Where to store the results, for a function that returns them
    /// through memory.
    sret: Option<cl::Value>,
    /// Whether the target has Cranelift's `*_overflow` instructions.
    overflow_ops: bool,
    user: &'a HashMap<&'m str, FuncId>,
    hooks: (Option<FuncId>, Option<FuncId>),
    texts: &'a HashMap<String, DataId>,
    globals: &'a HashMap<&'m str, (DataId, Type)>,
    pages: DataId,
    thread_base: Option<DataId>,
    base_data: DataId,
    strings: &'a HashMap<String, DataId>,
    sigs: HashMap<(Vec<cl::Type>, Vec<cl::Type>), cl::SigRef>,
}

impl FnGen<'_, '_, '_> {
    fn run(&mut self) -> Result<(), String> {
        let f = self.f;
        self.blocks = f.blocks.iter().map(|_| self.h.fb.create_block()).collect();
        for (i, b) in f.blocks.iter().enumerate() {
            if i == 0 {
                self.h.fb.append_block_params_for_function_params(self.blocks[0]);
            } else {
                for (_, t) in &b.params {
                    self.h.fb.append_block_param(self.blocks[i], valty(*t));
                }
            }
        }
        for b in rpo(f) {
            let blk = self.blocks[b];
            self.h.fb.switch_to_block(blk);
            let params = self.h.fb.block_params(blk).to_vec();
            let skip = if b == 0 && self.f.ret.len() > MAX_RESULTS {
                self.sret = Some(params[0]);
                1
            } else {
                0
            };
            for ((v, _), p) in f.blocks[b].params.iter().zip(params.into_iter().skip(skip)) {
                self.vals[v.0 as usize] = Some(p);
            }
            if b == 0 {
                self.base = Some(self.h.load_data(self.base_data, types::I64));
            }
            for inst in &f.blocks[b].insts {
                self.inst(inst)?;
            }
            self.terminator(b)?;
        }
        // Blocks no path reaches were never filled.
        for (b, blk) in self.blocks.clone().into_iter().enumerate() {
            if b != 0 && self.h.fb.func.layout.first_inst(blk).is_none() {
                self.h.fb.switch_to_block(blk);
                self.h.fb.ins().trap(TrapCode::unwrap_user(2));
            }
        }
        self.h.fb.seal_all_blocks();
        Ok(())
    }

    fn v(&self, v: Value) -> cl::Value {
        self.vals[v.0 as usize].expect("value defined before use")
    }

    fn ty(&self, v: Value) -> Type {
        self.tys[v.0 as usize]
    }

    fn args(&self, vs: &[Value]) -> Vec<BlockArg> {
        vs.iter().map(|v| BlockArg::Value(self.v(*v))).collect()
    }

    fn text(&mut self, s: &str) -> (cl::Value, cl::Value) {
        let id = self.texts[s];
        let p = self.h.data_addr(id);
        let n = self.h.fb.ins().iconst(types::I64, s.len() as i64);
        (p, n)
    }

    /// Calls the trap reporter with `msg` (plus a newline) and stops.
    fn trap(&mut self, msg: &str) {
        let (p, n) = self.text(&format!("{msg}\n"));
        let f = self.h.funcs.trap;
        self.h.call(f, &[p, n]);
        self.h.fb.ins().trap(TrapCode::unwrap_user(1));
    }

    /// Traps with `msg` when `cond` (an `i8`) is true; continues in a new
    /// block.
    fn trap_if(&mut self, cond: cl::Value, msg: &str) {
        let (bad, ok) = (self.h.fb.create_block(), self.h.fb.create_block());
        self.h.fb.set_cold_block(bad);
        self.h.fb.ins().brif(cond, bad, &[], ok, &[]);
        self.h.fb.switch_to_block(bad);
        self.trap(msg);
        self.h.fb.switch_to_block(ok);
    }

    /// The real address of the linear-memory address `a`; null stays null.
    fn native_addr(&mut self, a: Value) -> cl::Value {
        let v = self.v(a);
        let p = self.addr(a);
        let zero = self.h.fb.ins().iconst(types::I64, 0);
        self.h.fb.ins().select(v, p, zero)
    }

    /// The linear-memory address of the real address `p`; null stays null.
    fn linear_addr(&mut self, p: cl::Value) -> cl::Value {
        let base = self.base.expect("base loaded");
        let v = self.h.fb.ins().isub(p, base);
        let zero = self.h.fb.ins().iconst(types::I64, 0);
        self.h.fb.ins().select(p, v, zero)
    }

    fn addr(&mut self, a: Value) -> cl::Value {
        let a = self.v(a);
        let base = self.base.expect("base loaded");
        self.h.fb.ins().iadd(base, a)
    }

    fn global_addr(&mut self, g: &str) -> (cl::Value, Type) {
        let (id, t) = self.globals[g];
        (self.h.data_addr(id), t)
    }

    fn terminator(&mut self, b: usize) -> Result<(), String> {
        match &self.f.blocks[b].term {
            Terminator::Jump(t) => {
                let args = self.args(&t.args);
                self.h.fb.ins().jump(self.blocks[t.block.0 as usize], &args);
            }
            Terminator::Branch(c, yes, no) => {
                let (ya, na) = (self.args(&yes.args), self.args(&no.args));
                let c = self.v(*c);
                self.h.fb.ins().brif(c, self.blocks[yes.block.0 as usize], &ya, self.blocks[no.block.0 as usize], &na);
            }
            Terminator::Return(vals) => {
                let vs: Vec<cl::Value> = vals.iter().map(|v| self.v(*v)).collect();
                if let Some(p) = self.sret {
                    for (i, v) in vs.iter().enumerate() {
                        self.h.fb.ins().store(MemFlagsData::trusted(), *v, p, 8 * i as i32);
                    }
                    self.h.fb.ins().return_(&[]);
                } else {
                    self.h.fb.ins().return_(&vs);
                }
            }
            Terminator::Trap(msg) => self.trap(msg),
            Terminator::Unreachable => {
                self.h.fb.ins().trap(TrapCode::unwrap_user(2));
            }
        }
        Ok(())
    }

    /// Reduces an `i64` to the width and signedness of an integer type.
    fn wrap(&mut self, v: cl::Value, bits: u32, signed: bool) -> cl::Value {
        if bits >= 64 {
            return v;
        }
        let ins = self.h.fb.ins();
        if signed {
            let s = ins.ishl_imm_s(v, 64 - bits as i64);
            self.h.fb.ins().sshr_imm_s(s, 64 - bits as i64)
        } else {
            ins.band_imm_s(v, ((1u64 << bits) - 1) as i64)
        }
    }

    /// Traps unless `r` fits an integer type of `bits` (< 64) bits.
    fn check_range(&mut self, r: cl::Value, bits: u32, signed: bool) {
        if bits >= 64 {
            return;
        }
        let bad = if signed {
            let (lo, hi) = (-(1i64 << (bits - 1)), (1i64 << (bits - 1)) - 1);
            let a = self.h.fb.ins().icmp_imm_s(IntCC::SignedLessThan, r, lo);
            let b = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThan, r, hi);
            self.h.fb.ins().bor(a, b)
        } else {
            self.h.fb.ins().icmp_imm_s(IntCC::UnsignedGreaterThan, r, (1i64 << bits) - 1)
        };
        self.trap_if(bad, OVERFLOW);
    }

    /// Trapping `+`, `-` or `*`.
    fn arith(&mut self, bop: BinOp, a: cl::Value, b: cl::Value, bits: u32, signed: bool) -> cl::Value {
        let ins = self.h.fb.ins();
        if bits < 64 {
            let r = match bop {
                BinOp::Add => ins.iadd(a, b),
                BinOp::Sub => ins.isub(a, b),
                _ => ins.imul(a, b),
            };
            self.check_range(r, bits, signed);
            return r;
        }
        let (r, of) = if self.overflow_ops {
            match (bop, signed) {
                (BinOp::Add, true) => ins.sadd_overflow(a, b),
                (BinOp::Add, false) => ins.uadd_overflow(a, b),
                (BinOp::Sub, true) => ins.ssub_overflow(a, b),
                (BinOp::Sub, false) => ins.usub_overflow(a, b),
                (_, true) => ins.smul_overflow(a, b),
                (_, false) => ins.umul_overflow(a, b),
            }
        } else {
            self.overflow_by_hand(bop, a, b, signed)
        };
        self.trap_if(of, OVERFLOW);
        r
    }

    /// The result of a 64-bit `+`, `-` or `*` and whether it overflowed,
    /// for targets without Cranelift's `*_overflow` instructions.
    fn overflow_by_hand(&mut self, bop: BinOp, a: cl::Value, b: cl::Value, signed: bool) -> (cl::Value, cl::Value) {
        let fb = &mut self.h.fb;
        match (bop, signed) {
            (BinOp::Add, true) => {
                // Overflow when both operands' signs differ from the result's.
                let r = fb.ins().iadd(a, b);
                let x = fb.ins().bxor(a, r);
                let y = fb.ins().bxor(b, r);
                let both = fb.ins().band(x, y);
                (r, fb.ins().icmp_imm_s(IntCC::SignedLessThan, both, 0))
            }
            (BinOp::Sub, true) => {
                let r = fb.ins().isub(a, b);
                let x = fb.ins().bxor(a, b);
                let y = fb.ins().bxor(a, r);
                let both = fb.ins().band(x, y);
                (r, fb.ins().icmp_imm_s(IntCC::SignedLessThan, both, 0))
            }
            (BinOp::Add, false) => {
                let r = fb.ins().iadd(a, b);
                (r, fb.ins().icmp(IntCC::UnsignedLessThan, r, a))
            }
            (BinOp::Sub, false) => {
                let r = fb.ins().isub(a, b);
                (r, fb.ins().icmp(IntCC::UnsignedLessThan, a, b))
            }
            (_, true) => {
                let r = fb.ins().imul(a, b);
                let hi = fb.ins().smulhi(a, b);
                let sign = fb.ins().sshr_imm_s(r, 63);
                (r, fb.ins().icmp(IntCC::NotEqual, hi, sign))
            }
            (_, false) => {
                let r = fb.ins().imul(a, b);
                let hi = fb.ins().umulhi(a, b);
                (r, fb.ins().icmp_imm_s(IntCC::NotEqual, hi, 0))
            }
        }
    }

    /// Swift's smart shifts: a negative amount shifts the other way, and
    /// amounts past the width give 0 (or -1 for a negative value shifted
    /// right).
    fn smart_shift(&mut self, a: cl::Value, n: cl::Value, bits: u32, signed: bool, left: bool) -> cl::Value {
        let l = if left { n } else { self.h.fb.ins().ineg(n) };
        let ins = self.h.fb.ins();
        let zero = ins.iconst(types::I64, 0);
        let shifted = self.h.fb.ins().ishl(a, l);
        let shl = self.wrap(shifted, bits, signed);
        let too_far = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThanOrEqual, l, bits as i64);
        let shl = self.h.fb.ins().select(too_far, zero, shl);
        let r = self.h.fb.ins().ineg(l);
        let shr = if signed { self.h.fb.ins().sshr(a, r) } else { self.h.fb.ins().ushr(a, r) };
        let fill = if signed { self.h.fb.ins().sshr_imm_s(a, 63) } else { zero };
        let too_far = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThanOrEqual, r, bits as i64);
        let shr = self.h.fb.ins().select(too_far, fill, shr);
        let is_left = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThanOrEqual, l, 0);
        self.h.fb.ins().select(is_left, shl, shr)
    }

    fn binary(&mut self, bop: BinOp, a: Value, b: Value) -> Result<cl::Value, String> {
        let t = match self.ty(a) {
            Type::Class(_) | Type::Array(_) | Type::Dict(_) | Type::String | Type::Character | Type::Object => {
                Type::UInt64
            }
            t => t,
        };
        let (x, y) = (self.v(a), self.v(b));
        let ins = self.h.fb.ins();
        if t == Type::Bool {
            return Ok(match bop {
                BinOp::Eq => ins.icmp(IntCC::Equal, x, y),
                BinOp::Ne => ins.icmp(IntCC::NotEqual, x, y),
                BinOp::And => ins.band(x, y),
                BinOp::Or => ins.bor(x, y),
                _ => return Err(format!("Bool operation {bop:?}")),
            });
        }
        if t.is_float() {
            let cc = match bop {
                BinOp::Eq => Some(FloatCC::Equal),
                BinOp::Ne => Some(FloatCC::NotEqual),
                BinOp::Lt => Some(FloatCC::LessThan),
                BinOp::Gt => Some(FloatCC::GreaterThan),
                BinOp::Le => Some(FloatCC::LessThanOrEqual),
                BinOp::Ge => Some(FloatCC::GreaterThanOrEqual),
                _ => None,
            };
            if let Some(cc) = cc {
                return Ok(ins.fcmp(cc, x, y));
            }
            return match bop {
                BinOp::Add => Ok(ins.fadd(x, y)),
                BinOp::Sub => Ok(ins.fsub(x, y)),
                BinOp::Mul => Ok(ins.fmul(x, y)),
                BinOp::Div => Ok(ins.fdiv(x, y)),
                _ => Err(format!("floating-point operation {bop:?}")),
            };
        }
        let (bits, signed) = t.int_info().ok_or_else(|| format!("operands of type {t}"))?;
        Ok(match bop {
            BinOp::Add | BinOp::Sub | BinOp::Mul => self.arith(bop, x, y, bits, signed),
            BinOp::Div | BinOp::Rem => {
                let rem = bop == BinOp::Rem;
                let zero = self.h.fb.ins().icmp_imm_s(IntCC::Equal, y, 0);
                self.trap_if(zero, if rem { REM_ZERO } else { DIV_ZERO });
                if signed {
                    let min = -(1i128 << (bits - 1)) as i64;
                    let a_min = self.h.fb.ins().icmp_imm_s(IntCC::Equal, x, min);
                    let b_neg = self.h.fb.ins().icmp_imm_s(IntCC::Equal, y, -1);
                    let both = self.h.fb.ins().band(a_min, b_neg);
                    self.trap_if(both, if rem { REM_OVERFLOW } else { DIV_OVERFLOW });
                }
                let ins = self.h.fb.ins();
                match (rem, signed) {
                    (false, true) => ins.sdiv(x, y),
                    (false, false) => ins.udiv(x, y),
                    (true, true) => ins.srem(x, y),
                    (true, false) => ins.urem(x, y),
                }
            }
            BinOp::WAdd | BinOp::WSub | BinOp::WMul => {
                let r = match bop {
                    BinOp::WAdd => ins.iadd(x, y),
                    BinOp::WSub => ins.isub(x, y),
                    _ => ins.imul(x, y),
                };
                self.wrap(r, bits, signed)
            }
            BinOp::BitAnd => ins.band(x, y),
            BinOp::BitOr => ins.bor(x, y),
            BinOp::BitXor => ins.bxor(x, y),
            BinOp::Shl => self.smart_shift(x, y, bits, signed, true),
            BinOp::Shr => self.smart_shift(x, y, bits, signed, false),
            BinOp::MShl => {
                let n = ins.band_imm_s(y, bits as i64 - 1);
                let r = self.h.fb.ins().ishl(x, n);
                self.wrap(r, bits, signed)
            }
            BinOp::MShr => {
                let n = ins.band_imm_s(y, bits as i64 - 1);
                if signed { self.h.fb.ins().sshr(x, n) } else { self.h.fb.ins().ushr(x, n) }
            }
            BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                let cc = match (bop, signed) {
                    (BinOp::Eq, _) => IntCC::Equal,
                    (BinOp::Ne, _) => IntCC::NotEqual,
                    (BinOp::Lt, true) => IntCC::SignedLessThan,
                    (BinOp::Lt, false) => IntCC::UnsignedLessThan,
                    (BinOp::Le, true) => IntCC::SignedLessThanOrEqual,
                    (BinOp::Le, false) => IntCC::UnsignedLessThanOrEqual,
                    (BinOp::Gt, true) => IntCC::SignedGreaterThan,
                    (BinOp::Gt, false) => IntCC::UnsignedGreaterThan,
                    (BinOp::Ge, true) => IntCC::SignedGreaterThanOrEqual,
                    _ => IntCC::UnsignedGreaterThanOrEqual,
                };
                ins.icmp(cc, x, y)
            }
            _ => return Err(format!("integer operation {bop:?}")),
        })
    }

    fn unary(&mut self, u: UnaryOp, a: Value, ty: Type) -> cl::Value {
        let x = self.v(a);
        match u {
            UnaryOp::Not => self.h.fb.ins().bxor_imm_s(x, 1),
            UnaryOp::Neg if ty.is_float() => self.h.fb.ins().fneg(x),
            UnaryOp::Neg => {
                let (bits, signed) = ty.int_info().unwrap();
                let zero = self.h.fb.ins().iconst(types::I64, 0);
                self.arith(BinOp::Sub, zero, x, bits, signed)
            }
            UnaryOp::BitNot => {
                let (bits, signed) = ty.int_info().unwrap();
                let r = self.h.fb.ins().bnot(x);
                self.wrap(r, bits, signed)
            }
        }
    }

    fn convert(&mut self, a: Value, to: Type) -> cl::Value {
        let from = self.ty(a);
        let x = self.v(a);
        if to.is_float() {
            let t = valty(to);
            return match (from, to) {
                (Type::Float, Type::Double) => self.h.fb.ins().fpromote(t, x),
                (Type::Double, Type::Float) => self.h.fb.ins().fdemote(t, x),
                (f, t2) if f == t2 => x,
                (f, _) => {
                    if f.int_info().unwrap().1 {
                        self.h.fb.ins().fcvt_from_sint(t, x)
                    } else {
                        self.h.fb.ins().fcvt_from_uint(t, x)
                    }
                }
            };
        }
        let (bits, signed) = to.int_info().unwrap();
        if from.is_float() {
            let x = if from == Type::Float { self.h.fb.ins().fpromote(types::F64, x) } else { x };
            let nan = self.h.fb.ins().fcmp(FloatCC::Unordered, x, x);
            let abs = self.h.fb.ins().fabs(x);
            let inf = self.h.fb.ins().f64const(f64::INFINITY);
            let is_inf = self.h.fb.ins().fcmp(FloatCC::Equal, abs, inf);
            let bad = self.h.fb.ins().bor(nan, is_inf);
            self.trap_if(bad, &convert_msg(from, to, CONVERT_WHY[0]));
            let x = self.h.fb.ins().trunc(x);
            let low = self.h.fb.ins().f64const(if signed { -(2f64.powi(bits as i32 - 1)) } else { 0.0 });
            let below = self.h.fb.ins().fcmp(FloatCC::LessThan, x, low);
            self.trap_if(below, &convert_msg(from, to, CONVERT_WHY[1]));
            let high = self.h.fb.ins().f64const(2f64.powi(if signed { bits as i32 - 1 } else { bits as i32 }));
            let above = self.h.fb.ins().fcmp(FloatCC::GreaterThanOrEqual, x, high);
            self.trap_if(above, &convert_msg(from, to, CONVERT_WHY[2]));
            return if signed {
                self.h.fb.ins().fcvt_to_sint(types::I64, x)
            } else {
                self.h.fb.ins().fcvt_to_uint(types::I64, x)
            };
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
                let neg = self.h.fb.ins().icmp_imm_s(IntCC::SignedLessThan, x, 0);
                self.trap_if(neg, NEGATIVE);
                if bits < fbits {
                    let big = self.h.fb.ins().icmp_imm_s(IntCC::UnsignedGreaterThan, x, max);
                    self.trap_if(big, BITS);
                }
            }
            (true, true) if bits < fbits => {
                let min = -(1i64 << (bits - 1));
                let a = self.h.fb.ins().icmp_imm_s(IntCC::SignedLessThan, x, min);
                let b = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThan, x, max);
                let bad = self.h.fb.ins().bor(a, b);
                self.trap_if(bad, BITS);
            }
            (false, true) if bits <= fbits => {
                let big = self.h.fb.ins().icmp_imm_s(IntCC::UnsignedGreaterThan, x, max);
                self.trap_if(big, BITS);
            }
            (false, false) if bits < fbits => {
                let big = self.h.fb.ins().icmp_imm_s(IntCC::UnsignedGreaterThan, x, max);
                self.trap_if(big, BITS);
            }
            _ => {}
        }
        x
    }

    /// A stack area for the results of a call that returns them through
    /// memory, and its address.
    fn result_area(&mut self, n: usize) -> cl::Value {
        let slot =
            self.h.fb.create_sized_stack_slot(cl::StackSlotData::new(cl::StackSlotKind::ExplicitSlot, 8 * n as u32, 3));
        self.h.fb.ins().stack_addr(types::I64, slot, 0)
    }

    fn read_results(&mut self, area: cl::Value, results: &[(Value, Type)]) -> Vec<cl::Value> {
        let mut out = Vec::new();
        for (i, (_, t)) in results.iter().enumerate() {
            out.push(self.h.fb.ins().load(valty(*t), MemFlagsData::trusted(), area, 8 * i as i32));
        }
        out
    }

    fn call(&mut self, name: &str, args: &[Value], results: &[(Value, Type)]) -> Result<Vec<cl::Value>, String> {
        if let Some(c) = name.strip_prefix("c:") {
            let (c, mask) = c.split_once('#').unwrap_or((c, ""));
            return self.c_call(c, mask.as_bytes(), args, results);
        }
        let id = *self.user.get(name).ok_or_else(|| format!("unknown function {name}"))?;
        let mut vals: Vec<cl::Value> = args.iter().map(|a| self.v(*a)).collect();
        if results.len() > MAX_RESULTS {
            let area = self.result_area(results.len());
            vals.insert(0, area);
            self.h.call(id, &vals);
            return Ok(self.read_results(area, results));
        }
        Ok(self.h.call(id, &vals))
    }

    /// Calls the C function `name` with the C calling convention: integers
    /// narrower than 64 bits are passed and returned at their own width.
    /// Output is flushed around calls that may write to stdout (anything
    /// but the math functions), so that it stays in order.
    /// `mask` marks pointer parameters, then the result, with `p`: linear
    /// memory addresses become real addresses and back.
    fn c_call(
        &mut self,
        name: &str,
        mask: &[u8],
        args: &[Value],
        results: &[(Value, Type)],
    ) -> Result<Vec<cl::Value>, String> {
        match name {
            "ts_ptr_from_raw" => {
                let v = self.v(args[0]);
                return Ok(vec![self.linear_addr(v)]);
            }
            "ts_ptr_to_raw" => return Ok(vec![self.native_addr(args[0])]),
            _ => {}
        }
        let ctype = |t: Type| match t.int_info() {
            Some((bits, signed)) if bits < 64 => {
                let p = AbiParam::new(cl::Type::int(bits as u16).unwrap());
                if signed { p.sext() } else { p.uext() }
            }
            _ => AbiParam::new(valty(t)),
        };
        let mut sig = self.h.module.make_signature();
        sig.params.extend(args.iter().map(|a| ctype(self.ty(*a))));
        sig.returns.extend(results.iter().map(|r| ctype(r.1)));
        let id =
            self.h.module.declare_function(&library::symbol(name, self.library), Linkage::Import, &sig).map_err(err)?;
        let pure = crate::ir::is_c_math(name) || crate::coro::is_quiet(name);
        if !pure {
            self.h.call(self.h.funcs.flush, &[]);
        }
        let mut vals = Vec::new();
        for (k, (a, p)) in args.iter().zip(&sig.params).enumerate() {
            if mask.get(k) == Some(&b'p') {
                vals.push(self.native_addr(*a));
                continue;
            }
            let v = self.v(*a);
            vals.push(if self.ty(*a).int_info().is_some_and(|(b, _)| b < 64) {
                self.h.fb.ins().ireduce(p.value_type, v)
            } else {
                v
            });
        }
        let rs = self.h.call(id, &vals);
        if !pure && !crate::coro::is_runtime(name) {
            let null = self.h.fb.ins().iconst(types::I64, 0);
            self.h.call(self.h.funcs.fflush, &[null]);
        }
        if mask.last() == Some(&b'p') && !results.is_empty() {
            return Ok(vec![self.linear_addr(rs[0])]);
        }
        Ok(rs
            .into_iter()
            .zip(results)
            .map(|(v, (_, t))| match t.int_info() {
                Some((bits, true)) if bits < 64 => self.h.fb.ins().sextend(types::I64, v),
                Some((bits, false)) if bits < 64 => self.h.fb.ins().uextend(types::I64, v),
                _ => v,
            })
            .collect())
    }

    fn inst(&mut self, inst: &ir::Inst) -> Result<(), String> {
        use types::{F32, F64, I8, I32, I64};
        let ty = inst.results.first().map_or(Type::Void, |r| r.1);
        let result = match &inst.op {
            Op::Const(c) => Some(match c {
                Const::Int(i) => self.h.fb.ins().iconst(I64, *i as i64),
                Const::Bool(b) => self.h.fb.ins().iconst(I8, *b as i64),
                Const::Float(x) if ty == Type::Float => self.h.fb.ins().f32const(*x as f32),
                Const::Float(x) => self.h.fb.ins().f64const(*x),
            }),
            Op::Binary(bop, a, b) => Some(self.binary(*bop, *a, *b)?),
            Op::Unary(u, a) => Some(self.unary(*u, *a, ty)),
            Op::Convert(a) => Some(self.convert(*a, ty)),
            Op::Truncate(a) => {
                let (bits, signed) = ty.int_info().unwrap();
                let x = self.v(*a);
                Some(self.wrap(x, bits, signed))
            }
            Op::Call(name, args) => {
                let rs = self.call(name, args, &inst.results)?;
                for ((r, _), v) in inst.results.iter().zip(rs) {
                    self.vals[r.0 as usize] = Some(v);
                }
                None
            }
            Op::FuncAddr(name) => {
                let id = *self.user.get(name.as_str()).ok_or_else(|| format!("unknown function {name}"))?;
                let r =
                    *self.h.refs.entry(id).or_insert_with(|| self.h.module.declare_func_in_func(id, self.h.fb.func));
                Some(self.h.fb.ins().func_addr(I64, r))
            }
            Op::CallIndirect(callee, args) => {
                let params: Vec<cl::Type> = args.iter().map(|a| valty(self.ty(*a))).collect();
                let results: Vec<cl::Type> = inst.results.iter().map(|r| valty(r.1)).collect();
                let key = (params, results);
                let s = match self.sigs.get(&key) {
                    Some(s) => *s,
                    None => {
                        let s = self.h.fb.import_signature(user_sig(self.h.module, &key.0, &key.1));
                        self.sigs.insert(key, s);
                        s
                    }
                };
                let f = self.v(*callee);
                let mut args: Vec<cl::Value> = args.iter().map(|a| self.v(*a)).collect();
                let area = (inst.results.len() > MAX_RESULTS).then(|| self.result_area(inst.results.len()));
                if let Some(a) = area {
                    args.insert(0, a);
                }
                let call = self.h.fb.ins().call_indirect(s, f, &args);
                let rs = match area {
                    Some(a) => self.read_results(a, &inst.results),
                    None => self.h.fb.inst_results(call).to_vec(),
                };
                for ((r, _), v) in inst.results.iter().zip(rs) {
                    self.vals[r.0 as usize] = Some(v);
                }
                None
            }
            Op::LoadGlobal(g) => {
                let (p, t) = self.global_addr(g);
                Some(self.h.fb.ins().load(valty(t), MemFlagsData::trusted(), p, 0))
            }
            Op::StoreGlobal(g, v) => {
                let (p, _) = self.global_addr(g);
                let v = self.v(*v);
                self.h.fb.ins().store(MemFlagsData::trusted(), v, p, 0);
                None
            }
            Op::Print(v) => {
                let t = self.ty(*v);
                let f = match t {
                    Type::Bool => self.h.funcs.print_bool,
                    Type::Float => self.hooks.0.ok_or("printing a Float without the runtime")?,
                    Type::Double => self.hooks.1.ok_or("printing a Double without the runtime")?,
                    _ if t.int_info().unwrap().1 => self.h.funcs.print_i64,
                    _ => self.h.funcs.print_u64,
                };
                let x = self.v(*v);
                self.h.call(f, &[x]);
                None
            }
            Op::PrintStr(s) => {
                if !s.is_empty() {
                    let (p, n) = self.text(s);
                    let f = self.h.funcs.out;
                    self.h.call(f, &[p, n]);
                }
                None
            }
            Op::Check(c, msg) => {
                let c = self.v(*c);
                let bad = self.h.fb.ins().icmp_imm_s(IntCC::Equal, c, 0);
                self.trap_if(bad, msg);
                None
            }
            Op::Load(a, off) => {
                let p = self.addr(*a);
                let fl = MemFlagsData::new();
                let off = *off as i32;
                let ins = self.h.fb.ins();
                Some(match ty {
                    Type::Bool => ins.load(I8, fl, p, off),
                    Type::Float => ins.load(F32, fl, p, off),
                    Type::Double => ins.load(F64, fl, p, off),
                    _ => match ty.int_info() {
                        Some((8, true)) => ins.sload8(I64, fl, p, off),
                        Some((8, false)) => ins.uload8(I64, fl, p, off),
                        Some((16, true)) => ins.sload16(I64, fl, p, off),
                        Some((16, false)) => ins.uload16(I64, fl, p, off),
                        Some((32, true)) => ins.sload32(fl, p, off),
                        Some((32, false)) => ins.uload32(fl, p, off),
                        _ => ins.load(I64, fl, p, off),
                    },
                })
            }
            Op::Store(a, v, off) => {
                let p = self.addr(*a);
                let x = self.v(*v);
                let fl = MemFlagsData::new();
                let off = *off as i32;
                let info = self.ty(*v).int_info();
                let ins = self.h.fb.ins();
                match info {
                    Some((8, _)) => ins.istore8(fl, x, p, off),
                    Some((16, _)) => ins.istore16(fl, x, p, off),
                    Some((32, _)) => ins.istore32(fl, x, p, off),
                    _ => ins.store(fl, x, p, off),
                };
                None
            }
            Op::AtomicLoad(a) => {
                let p = self.addr(*a);
                Some(self.h.fb.ins().atomic_load(I64, MemFlagsData::trusted(), p))
            }
            Op::AtomicAdd(a, n) => {
                let p = self.addr(*a);
                let n = self.v(*n);
                Some(self.h.fb.ins().atomic_rmw(I64, MemFlagsData::trusted(), AtomicRmwOp::Add, p, n))
            }
            Op::ThreadBase => {
                let id = self.thread_base.expect("a multi-threaded module");
                Some(self.h.load_thread_data(id))
            }
            Op::StrConst(t) => {
                let at = self.h.data_addr(self.strings[t]);
                let flags = MemFlagsData::trusted().with_readonly(true);
                Some(self.h.fb.ins().load(I64, flags, at, 0))
            }
            Op::MemorySize => Some(self.h.load_data(self.pages, I64)),
            Op::MemoryGrow(n) => {
                let n = self.v(*n);
                let old = self.h.load_data(self.pages, I64);
                let new = self.h.fb.ins().iadd(old, n);
                let neg = self.h.fb.ins().icmp_imm_s(IntCC::SignedLessThan, n, 0);
                let big = self.h.fb.ins().icmp_imm_s(IntCC::SignedGreaterThan, new, MAX_PAGES);
                let bad = self.h.fb.ins().bor(neg, big);
                let kept = self.h.fb.ins().select(bad, old, new);
                self.h.store_data(self.pages, kept);
                let minus = self.h.fb.ins().iconst(I64, -1);
                Some(self.h.fb.ins().select(bad, minus, old))
            }
            Op::Take(_) => unreachable!("removed when the runtime library is linked"),
            Op::Bitcast(v) => {
                let x = self.v(*v);
                let fl = MemFlagsData::new();
                Some(if inst.results[0].1 == Type::Double {
                    self.h.fb.ins().bitcast(F64, fl, x)
                } else if inst.results[0].1 == Type::Float {
                    let b = self.h.fb.ins().ireduce(I32, x);
                    self.h.fb.ins().bitcast(F32, fl, b)
                } else if self.ty(*v) == Type::Float {
                    let b = self.h.fb.ins().bitcast(I32, fl, x);
                    self.h.fb.ins().uextend(I64, b)
                } else {
                    self.h.fb.ins().bitcast(I64, fl, x)
                })
            }
            Op::WriteMem(a, n) => {
                let p = self.addr(*a);
                let n = self.v(*n);
                let f = self.h.funcs.out;
                self.h.call(f, &[p, n]);
                None
            }
            Op::TrapMem(a, n) => {
                let p = self.addr(*a);
                let n = self.v(*n);
                let f = self.h.funcs.trap;
                self.h.call(f, &[p, n]);
                None
            }
            Op::ReadMem(a, n) => {
                // Output so far comes first (such as a prompt).
                let f = self.h.funcs.flush;
                self.h.call(f, &[]);
                let p = self.addr(*a);
                let n = self.v(*n);
                let fd = self.h.fb.ins().iconst(I32, 0);
                let f = self.h.funcs.read;
                let got = self.h.call(f, &[fd, p, n])[0];
                // An error reads as the end of the input.
                let zero = self.h.fb.ins().iconst(I64, 0);
                Some(self.h.fb.ins().smax(got, zero))
            }
            Op::Now(clock) => {
                let slot =
                    self.h.fb.create_sized_stack_slot(cl::StackSlotData::new(cl::StackSlotKind::ExplicitSlot, 16, 3));
                let ts = self.h.fb.ins().stack_addr(types::I64, slot, 0);
                let id = self.h.fb.ins().iconst(types::I32, self.h.funcs.clock_ids[*clock as usize]);
                let f = self.h.funcs.clock_gettime;
                self.h.call(f, &[id, ts]);
                let fl = MemFlagsData::trusted();
                let secs = self.h.fb.ins().load(types::I64, fl, ts, 0);
                let nanos = self.h.fb.ins().load(types::I64, fl, ts, 8);
                let scaled = self.h.fb.ins().imul_imm_s(secs, 1_000_000_000);
                Some(self.h.fb.ins().iadd(scaled, nanos))
            }
            Op::ArgsSizes => {
                let f = self.h.funcs.args_sizes;
                Some(self.h.call(f, &[])[0])
            }
            Op::ArgsGet(a) => {
                let p = self.addr(*a);
                let f = self.h.funcs.args_get;
                self.h.call(f, &[p]);
                None
            }
            Op::FileOpen(p, _, mode) => {
                let p = self.addr(*p);
                let mode = self.v(*mode);
                let f = self.h.funcs.open_file;
                Some(self.h.call(f, &[p, mode])[0])
            }
            Op::FileRead(h, a, n) => {
                let (file, p, n) = (self.v(*h), self.addr(*a), self.v(*n));
                let one = self.h.fb.ins().iconst(I64, 1);
                Some(self.h.call(self.h.funcs.fread, &[p, one, n, file])[0])
            }
            Op::FileWrite(h, a, n) => {
                let (file, p, n) = (self.v(*h), self.addr(*a), self.v(*n));
                Some(self.h.call(self.h.funcs.write_file, &[file, p, n])[0])
            }
            Op::FileClose(h) => {
                let file = self.v(*h);
                let f = self.h.funcs.fclose;
                let r = self.h.call(f, &[file])[0];
                Some(self.h.fb.ins().sextend(I64, r))
            }
            Op::FileRemove(p, _) => {
                let p = self.addr(*p);
                let f = self.h.funcs.remove;
                let r = self.h.call(f, &[p])[0];
                Some(self.h.fb.ins().sextend(I64, r))
            }
        };
        if let (Some(r), Some(v)) = (inst.result(), result) {
            self.vals[r.0 as usize] = Some(v);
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
