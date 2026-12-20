//! The part of the standard library written in Swift: command-line
//! arguments and standard input. It reaches the process through builtins
//! (`__tsArgCount`, `__tsArg`, `__tsReadLine`) that every backend
//! implements. A program's own declaration of one of these names wins.

use crate::ast::{Item, Program};

const PRELUDE: &str = "\
enum CommandLine {
    static var arguments: [String] {
        var args: [String] = []
        for i in 0..<__tsArgCount() {
            args.append(__tsArg(i))
        }
        return args
    }
}
func readLine(strippingNewline: Bool = true) -> String? {
    return __tsReadLine(strippingNewline)
}
";

fn item_name(item: &Item) -> Option<&str> {
    match item {
        Item::Struct(s) => Some(&s.name),
        Item::Enum(e) => Some(&e.name),
        Item::Func(f) => Some(&f.name),
        _ => None,
    }
}

/// Where the library's source positions start, past any program's, so
/// that its declarations can be told apart (see [`is_library`]).
const LIBRARY_BASE: usize = usize::MAX / 2;

/// Whether a declaration at `span` is part of the library.
pub fn is_library(span: crate::diag::Span) -> bool {
    span.start >= LIBRARY_BASE
}

/// Appends the standard library's declarations the program does not
/// declare itself.
pub(super) fn add_prelude(program: &mut Program) {
    let mut tokens = crate::lexer::lex(PRELUDE).expect("the standard library lexes");
    for t in &mut tokens {
        t.span.start += LIBRARY_BASE;
        t.span.end += LIBRARY_BASE;
    }
    let lib = crate::parser::parse(tokens).expect("the standard library parses");
    let own: std::collections::HashSet<String> =
        program.items.iter().filter_map(item_name).map(str::to_string).collect();
    program.items.extend(lib.items.into_iter().filter(|i| item_name(i).is_none_or(|n| !own.contains(n))));
}
