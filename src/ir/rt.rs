//! The runtime library written in Swift (`runtime.swift`): float printing
//! and the heap allocator. It is compiled with tinyswift itself, with the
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
/// with a program's.
fn functions() -> &'static [Function] {
    static FUNCS: OnceLock<Vec<Function>> = OnceLock::new();
    FUNCS.get_or_init(|| {
        let checked = crate::check_runtime(SOURCE).unwrap_or_else(|d| panic!("runtime: {}", d.message));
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
            if f.name == "main" {
                continue;
            }
            f.name = names[f.name.as_str()].clone();
            for b in &mut f.blocks {
                for i in &mut b.insts {
                    if let Op::Call(callee, _) = &mut i.op {
                        *callee = names[callee.as_str()].clone();
                    }
                }
            }
            funcs.push(f);
        }
        funcs
    })
}

/// Adds the runtime library's functions to `m`.
pub fn link(m: &mut Module) {
    m.funcs.extend(functions().iter().cloned());
}
