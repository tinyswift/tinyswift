//! Static C libraries (`build --emit-library`): what differs from programs.
//!
//! A program may link with several tinyswift libraries, and each has a copy
//! of the runtime with its own memory. So the runtime's C functions and
//! variables get names of their own in each library: `ts_co_spawn` is
//! `ts_co_spawn__geometry` in `libgeometry.a`.
//!
//! In a library from tinyIR, the C source that comes with the program
//! defines the `@_cdecl` functions. They call the functions the module
//! exports (`ir::Module::exports`), named `ts_lib_...`, after `ts_lib_start`,
//! which the back end defines in place of `main`: it sets the library's
//! memory up when it is called first. (`selfhost/exports.swift` writes that.)

use std::collections::BTreeSet;
use std::sync::OnceLock;

/// The function that takes the place of `main` in a library.
pub const START: &str = "ts_lib_start";

/// What the runtime's names end with in the library `name`, which may be
/// any file name.
pub fn suffix(name: &str) -> String {
    let mut out = String::from("__");
    for c in name.chars() {
        if c.is_ascii_alphanumeric() || c == '_' {
            out.push(c);
        } else {
            out.push_str(&format!("_{:x}", c as u32));
        }
    }
    out
}

fn is_word(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

/// The names in the runtime's C source.
fn runtime_names() -> &'static BTreeSet<&'static str> {
    static NAMES: OnceLock<BTreeSet<&'static str>> = OnceLock::new();
    NAMES.get_or_init(|| {
        let sources =
            [crate::llvm::RUNTIME_C, crate::coro::CORO_C, crate::parallel::PARALLEL_C, crate::parallel::ONCE_C];
        sources.into_iter().flat_map(|s| s.split(|c| !is_word(c))).filter(|w| w.starts_with("ts_")).collect()
    })
}

/// The name of the C symbol `name` in a library whose names end with
/// `suffix`, or in a program if that is empty.
pub fn symbol(name: &str, suffix: &str) -> String {
    let own = !suffix.is_empty() && (name == START || runtime_names().contains(name));
    if own { format!("{name}{suffix}") } else { name.to_string() }
}

/// Lines for the start of C source, which give the runtime's names their
/// ends. (Exported functions keep their names, which no two libraries of a
/// program can share anyway.)
pub fn defines(suffix: &str) -> String {
    let names = runtime_names().iter().copied().chain([START]);
    names.map(|n| format!("#define {n} {n}{suffix}\n")).collect()
}

/// The LLVM IR module `source` with the runtime's names ending with `suffix`.
pub fn rename_llvm(source: &str, suffix: &str) -> String {
    if suffix.is_empty() {
        return source.to_string();
    }
    let mut out = String::with_capacity(source.len() + source.len() / 16);
    for line in source.split_inclusive('\n') {
        // Not in the program's strings.
        if line.contains(" constant [") {
            out.push_str(line);
            continue;
        }
        let mut rest = line;
        while let Some(at) = rest.find("@ts_") {
            let end = rest[at + 1..].find(|c| !is_word(c)).map_or(rest.len(), |n| at + 1 + n);
            out.push_str(&rest[..at + 1]);
            out.push_str(&symbol(&rest[at + 1..end], suffix));
            rest = &rest[end..];
        }
        out.push_str(rest);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runtime_names_get_ends() {
        assert_eq!(suffix("my-lib"), "__my_2dlib");
        assert_eq!(symbol("ts_co_spawn", "__a"), "ts_co_spawn__a");
        assert_eq!(symbol("ts_co_spawn", ""), "ts_co_spawn");
        assert_eq!(symbol("ts_mine", "__a"), "ts_mine");
        assert!(defines("__a").contains("#define ts_co_switch ts_co_switch__a\n"));
        let s = "  call void @ts_rt_flush()\n  call void @ts_f1(ptr @ts_seg0)\n";
        assert_eq!(rename_llvm(s, "__a"), "  call void @ts_rt_flush__a()\n  call void @ts_f1(ptr @ts_seg0)\n");
        let text = "@ts_t0 = private constant [10 x i8] c\"@ts_rt_out\"\n";
        assert_eq!(rename_llvm(text, "__a"), text);
    }
}
