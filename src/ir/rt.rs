//! The runtime library written in Swift (`runtime.swift`): float printing,
//! the heap allocator and strings. It is compiled with tinyswift itself, with the
//! memory intrinsics enabled, and linked into every module that runs
//! (through the interpreter or as WebAssembly).

use super::*;
use std::sync::OnceLock;

const SOURCE: &str = include_str!("runtime.swift");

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
            if f.name == "main" || f.name == "$retain" || f.name == "$release" {
                continue;
            }
            f.name = names[f.name.as_str()].clone();
            for b in &mut f.blocks {
                for i in &mut b.insts {
                    if let Op::Call(callee, _) = &mut i.op
                        && !callee.starts_with("c:")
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

/// Where the allocator keeps the top of the heap (`_heapTop()`).
pub const HEAP_TOP: u32 = 12288;

/// The character property table (`isLetter` and so on), laid out like
/// the grapheme table.
pub fn props_table() -> Vec<u8> {
    range_table(crate::unicode_tables::CHAR_PROPS)
}

/// The data that `m` needs besides its string literals: (address, bytes)
/// pairs for the Unicode tables it reads and the initial heap top.
pub fn tables(m: &Module) -> Vec<(u32, Vec<u8>)> {
    let mut out = Vec::new();
    if uses(m, &["rt:_tsGraphemeEnd", "rt:_tsCharCount", "rt:_tsLastGrapheme", "rt:_tsNextPiece"]) {
        out.push((GRAPHEME_TABLE, grapheme_table()));
    }
    if uses(m, &["rt:_tsCharProps"]) {
        let t = props_table();
        let top = (PROPS_TABLE as u64 + t.len() as u64).next_multiple_of(16);
        out.push((PROPS_TABLE, t));
        out.push((HEAP_TOP, top.to_le_bytes().to_vec()));
    }
    out
}

/// Whether `m` (not counting the runtime library) calls any of `names`.
fn uses(m: &Module, names: &[&str]) -> bool {
    m.funcs.iter().filter(|f| !f.name.starts_with("rt:")).any(|f| {
        f.blocks.iter().flat_map(|b| &b.insts).any(|i| matches!(&i.op, Op::Call(c, _) if names.contains(&c.as_str())))
    })
}

/// Lays out an object for every string literal in `m` from `STATIC_BASE`:
/// the bytes, and each literal's address.
pub fn string_objects(m: &Module) -> (Vec<u8>, std::collections::HashMap<String, u32>) {
    let mut bytes = Vec::new();
    let mut at = std::collections::HashMap::new();
    for f in &m.funcs {
        for b in &f.blocks {
            for i in &b.insts {
                if let Op::StrConst(s) = &i.op
                    && !at.contains_key(s)
                {
                    at.insert(s.clone(), STATIC_BASE + bytes.len() as u32);
                    let n = s.len() as u64;
                    for word in [1u64 << 40, STRING_KIND as u64, n, n] {
                        bytes.extend_from_slice(&word.to_le_bytes());
                    }
                    bytes.extend_from_slice(s.as_bytes());
                    while bytes.len() % 8 != 0 {
                        bytes.push(0);
                    }
                }
            }
        }
    }
    (bytes, at)
}

/// Adds the runtime library's functions to `m`.
pub fn link(m: &mut Module) {
    m.funcs.extend(functions(m.parallel).iter().cloned());
    if m.parallel {
        m.c_source =
            format!("#define TS_PARALLEL 1\n{}{}{}", m.c_source, crate::parallel::PARALLEL_C, crate::parallel::ONCE_C);
    }
    // Only what the program uses.
    opt::remove_unused_functions(m);
}
