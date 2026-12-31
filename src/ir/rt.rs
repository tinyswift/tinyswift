//! The runtime library written in Swift (`runtime.swift`): float printing,
//! the heap allocator and strings. It is compiled with tinyswift itself, with the
//! memory intrinsics enabled, and linked into every module that runs
//! (through the interpreter or as WebAssembly).

use super::*;
use std::sync::OnceLock;

const SOURCE: &str = include_str!("runtime.swift");

/// The function that gives the host memory for what it returns; programs
/// that need one get the same from `lower`.
const CABI_REALLOC: &str = "$cabi_realloc";

/// Where the heap starts: the first page holds the runtime's data and
/// scratch memory.
pub const HEAP_START: u32 = 1 << 16;

/// Where the allocator counts the blocks in use (`_heapLive()` in the
/// Swift source).
pub const LIVE_BLOCKS: u32 = 12296;

/// The runtime's functions. Its `_ts...` entry points are named
/// `rt:_tsName`; the other functions `rt:<symbol>`, so that none can clash
/// with a program's. `parallel` as in `Checked::parallel`.
fn functions(parallel: bool) -> &'static [Function] {
    static FUNCS: [OnceLock<Vec<Function>>; 2] = [OnceLock::new(), OnceLock::new()];
    FUNCS[parallel as usize].get_or_init(|| {
        let mut checked = crate::check_runtime(SOURCE).unwrap_or_else(|d| panic!("runtime: {}", d.message));
        checked.parallel = parallel;
        let mut m = lower::lower(&checked, "tinyswift").unwrap_or_else(|d| panic!("runtime: {}", d.message));
        opt::optimize(&mut m);
        assert!(m.globals.is_empty(), "the Swift runtime cannot have global variables");
        let names: std::collections::HashMap<&str, String> = checked
            .funcs
            .values()
            .map(|s| {
                let n = if s.name.starts_with("_ts") { s.name.as_str() } else { s.symbol.as_str() };
                (s.symbol.as_str(), format!("rt:{n}"))
            })
            .collect();
        let mut funcs = Vec::new();
        for mut f in m.funcs {
            // The runtime has no objects, so it never retains or releases.
            if f.name == "main" || f.name.starts_with('$') {
                continue;
            }
            // For lists that WASI functions return.
            if f.name != CABI_REALLOC {
                f.name = names[f.name.as_str()].clone();
            }
            for b in &mut f.blocks {
                for i in &mut b.insts {
                    if let Op::Call(callee, _) = &mut i.op
                        && !callee.starts_with("c:")
                        && !callee.starts_with("rt:")
                    {
                        *callee = names[callee.as_str()].clone();
                    }
                }
            }
            funcs.push(f);
        }
        funcs
    })
}

/// Starts compiling the runtime library on another thread, so that it is
/// ready (or on its way) when `link` needs it. (Programs that run tasks on
/// several threads need another version, compiled then.)
pub fn prepare() {
    if !cfg!(target_family = "wasm") {
        std::thread::spawn(|| functions(false));
    }
}

/// Where static data starts: string literals' objects first.
pub const STATIC_BASE: u32 = 32768;

/// The kind of string objects (`_strKind()` in the Swift source).
pub const STRING_KIND: u32 = 0x7FFF_FFFF;

/// Where the Grapheme_Cluster_Break table is (`_gcbTable()` in the Swift
/// source).
pub const GRAPHEME_TABLE: u32 = 16384;

/// The Grapheme_Cluster_Break table as the runtime reads it: the number of
/// ranges, then a word per range.
pub fn grapheme_table() -> Vec<u8> {
    range_table(crate::unicode_tables::GRAPHEME_BREAK)
}

fn range_table(t: &[(u32, u32, u8)]) -> Vec<u8> {
    let mut out = (t.len() as u64).to_le_bytes().to_vec();
    for &(lo, hi, v) in t {
        let w = lo as u64 | (hi as u64) << 21 | (v as u64) << 42;
        out.extend_from_slice(&w.to_le_bytes());
    }
    out
}

/// Where the character property table goes, in programs that use it:
/// at the start of the heap, which then begins after it.
pub const PROPS_TABLE: u32 = HEAP_START;

/// Where a thrown error waits for its handler: the `any Error` box (zero
/// when no error is in flight), then its type id.
pub const ERROR_SLOT: u32 = 5120;

/// Where the list of the accesses in progress starts (`_accesses()`).
pub const ACCESSES: u32 = 5136;

/// Whether the running task is being suspended or resumed (`_coMode()`), and
/// the end of the state it has saved (`_coEnd()`); see [`super::suspend`].
pub const TASK_MODE: u32 = 5152;
pub const TASK_STATE_END: u32 = 5160;

/// Where the allocator keeps the top of the heap (`_heapTop()`).
pub const HEAP_TOP: u32 = 12288;

/// The character property table (`isLetter` and so on), laid out like
/// the grapheme table.
pub fn props_table() -> Vec<u8> {
    range_table(crate::unicode_tables::CHAR_PROPS)
}

/// Where the tables for equal strings go, in programs that compare strings:
/// `_normalTable()` and `_decompositions()` in the Swift source.
pub const NORMAL_TABLE: u32 = 98304;
const DECOMPOSITIONS: u32 = NORMAL_TABLE + 8192;

/// What NFC may change, laid out like the grapheme table.
pub fn normal_table() -> Vec<u8> {
    range_table(crate::unicode_tables::NORMALIZATION)
}

/// The scalars that stand for others: how many, then a word for each.
pub fn decompositions() -> Vec<u8> {
    let t = crate::unicode_tables::DECOMPOSITIONS;
    let count = [t.len() as u64];
    count.iter().chain(t).flat_map(|w| w.to_le_bytes()).collect()
}

/// The Unicode tables that `m` reads: (address, bytes) pairs.
pub(super) fn tables(m: &Module) -> Vec<(u32, Vec<u8>)> {
    let mut out = Vec::new();
    if uses(
        m,
        &[
            "rt:_tsGraphemeEnd",
            "rt:_tsCharCount",
            "rt:_tsLastGrapheme",
            "rt:_tsNextPiece",
            "rt:_tsFindCharacter",
            "rt:_tsGraphemeStart",
            "rt:_tsCharacterAt",
            "rt:_tsStrContains",
            "rt:_tsStrHasPrefix",
            "rt:_tsStrHasSuffix",
        ],
    ) {
        out.push((GRAPHEME_TABLE, grapheme_table()));
    }
    if uses(m, &["rt:_tsCharProps"]) {
        out.push((PROPS_TABLE, props_table()));
    }
    if uses(
        m,
        &[
            "rt:_tsStrEq",
            "rt:_tsStrLess",
            "rt:_tsStrHash",
            "rt:_tsStrContains",
            "rt:_tsStrHasPrefix",
            "rt:_tsStrHasSuffix",
            "rt:_tsNextPiece",
            "rt:_tsFindCharacter",
        ],
    ) {
        out.push((NORMAL_TABLE, normal_table()));
        out.push((DECOMPOSITIONS, decompositions()));
    }
    out
}

/// Whether `m` (not counting the runtime library) calls any of `names`.
fn uses(m: &Module, names: &[&str]) -> bool {
    m.funcs.iter().filter(|f| !f.name.starts_with("rt:")).any(|f| {
        f.blocks.iter().flat_map(|b| &b.insts).any(|i| matches!(&i.op, Op::Call(c, _) if names.contains(&c.as_str())))
    })
}

/// The constant data of a program: the Unicode tables it reads and its
/// strings. Strings go between `STATIC_BASE` and the heap; those that don't
/// fit there go after the tables, and the heap starts after them.
pub struct StaticData {
    tables: Vec<(u32, Vec<u8>)>,
    low: Vec<u8>,
    high: Vec<u8>,
    /// Where `high` goes: after the character property table, if any.
    high_base: u32,
}

impl StaticData {
    /// The data of `m`, with an object for every string literal: a
    /// reference count that never reaches zero, the kind, the byte count
    /// and capacity, then the bytes. Also the objects' addresses.
    pub fn new(m: &Module) -> (StaticData, std::collections::HashMap<String, u32>) {
        let tables = tables(m);
        let end = tables.iter().map(|(at, bytes)| at + bytes.len() as u32).max().unwrap_or(0);
        let high_base = end.max(HEAP_START).next_multiple_of(16);
        let mut data = StaticData { tables, low: Vec::new(), high: Vec::new(), high_base };
        let mut at = std::collections::HashMap::new();
        for i in m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts) {
            if let Op::StrConst(s) = &i.op
                && !at.contains_key(s)
            {
                let n = s.len() as u64;
                let mut object = Vec::with_capacity(s.len() + 40);
                for word in [1u64 << 40, STRING_KIND as u64, n, n] {
                    object.extend_from_slice(&word.to_le_bytes());
                }
                object.extend_from_slice(s.as_bytes());
                object.resize(object.len().next_multiple_of(8), 0);
                at.insert(s.clone(), data.add(&object));
            }
        }
        (data, at)
    }

    /// Adds `bytes` and returns their address, a multiple of 8 as long as
    /// the length of everything added before is one.
    pub fn add(&mut self, bytes: &[u8]) -> u32 {
        let (part, base) = if STATIC_BASE as usize + self.low.len() + bytes.len() <= HEAP_START as usize {
            (&mut self.low, STATIC_BASE)
        } else {
            (&mut self.high, self.high_base)
        };
        let at = base + part.len() as u32;
        part.extend_from_slice(bytes);
        at
    }

    /// The (address, bytes) pairs that memory starts with, and its initial
    /// size in pages. They include the heap's first address when that isn't
    /// `HEAP_START`.
    pub fn segments(self) -> (Vec<(u32, Vec<u8>)>, usize) {
        let top = (self.high_base as usize + self.high.len()).next_multiple_of(16);
        let mut out = vec![(STATIC_BASE, self.low)];
        out.extend(self.tables);
        if !self.high.is_empty() {
            out.push((self.high_base, self.high));
        }
        if top > HEAP_START as usize {
            out.push((HEAP_TOP, (top as u64).to_le_bytes().to_vec()));
        }
        (out, top.div_ceil(interp::PAGE).max(interp::INITIAL_PAGES))
    }
}

/// [`link`] for targets where a program cannot switch stacks (the
/// interpreter and WebAssembly): tasks suspend by way of [`suspend`].
pub fn link_portable(m: &mut Module, host: suspend::Host) {
    let wait = suspend::use_scheduler(m, host);
    link_with(m, Some(wait));
    suspend::instrument(m);
}

/// Adds the runtime library's functions to `m`.
pub fn link(m: &mut Module) {
    link_with(m, None);
}

/// [`link`], with the runtime's function that `ts_host_wait` stands for in
/// the scheduler, if the program uses that.
pub(super) fn link_with(m: &mut Module, wait: Option<&str>) {
    // Unoptimized programs still have these.
    m.funcs.iter_mut().for_each(opt::finish);
    let program = m.funcs.len();
    let has_realloc = m.funcs.iter().any(|f| f.name == CABI_REALLOC);
    m.funcs.extend(functions(m.parallel).iter().filter(|f| !has_realloc || f.name != CABI_REALLOC).cloned());
    if let Some(wait) = wait {
        for i in m.funcs[program..].iter_mut().flat_map(|f| &mut f.blocks).flat_map(|b| &mut b.insts) {
            if let Op::Call(name, _) = &mut i.op
                && name == "c:ts_host_wait"
            {
                *name = wait.to_string();
            }
        }
    }
    specialize::specialize(m);
    if m.parallel {
        m.c_source =
            format!("#define TS_PARALLEL 1\n{}{}{}", m.c_source, crate::parallel::PARALLEL_C, crate::parallel::ONCE_C);
    }
    // Only what the program uses.
    opt::remove_unused_functions(m);
    if !m.parallel && m.library.is_empty() {
        drop_unused_task_runtime(m);
    }
}

/// Leaves out the C code for tasks if the program has none: library functions
/// that were removed asked for it, and compiling it takes longer than all
/// the rest of a small program.
fn drop_unused_task_runtime(m: &mut Module) {
    let insts = m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts);
    let used = |n: &str| n.strip_prefix("c:").is_some_and(crate::coro::is_runtime);
    if insts.into_iter().any(|i| matches!(&i.op, Op::Call(n, _) | Op::FuncAddr(n) if used(n))) {
        return;
    }
    m.c_source = m.c_source.replace(crate::coro::CORO_C, "");
    if m.c_source.lines().all(|l| l.is_empty() || l.starts_with("#include ")) {
        m.c_source.clear();
    }
}
