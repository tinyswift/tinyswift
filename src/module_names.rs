//! `Foundation.sqrt(x)` and `Swift.max(a, b)`: names with the module that
//! they come from.
//!
//! The module's name goes, unless the program declares something of the same
//! name itself. Then functions get the names of `module_functions.swift`,
//! which no program declares.

use crate::lexer::{StrPart, Tok, Token};
use crate::parser::word_of;
use std::collections::HashSet;

/// What `module_functions.swift` and `foundation_functions.swift` have.
pub(crate) const SWIFT: [&str; 6] =
    ["__tsSwift_max", "__tsSwift_min", "__tsSwift_abs", "__tsSwift_print", "__tsSwift_zip", "__tsSwift_swap"];
pub(crate) const FOUNDATION: [&str; 16] = [
    "__tsFoundation_sqrt",
    "__tsFoundation_pow",
    "__tsFoundation_floor",
    "__tsFoundation_ceil",
    "__tsFoundation_round",
    "__tsFoundation_trunc",
    "__tsFoundation_exp",
    "__tsFoundation_log",
    "__tsFoundation_log2",
    "__tsFoundation_log10",
    "__tsFoundation_sin",
    "__tsFoundation_cos",
    "__tsFoundation_tan",
    "__tsFoundation_atan2",
    "__tsFoundation_fabs",
    "__tsFoundation_exit",
];

/// Drops the names of modules. `c_module` is the one for C's library.
pub fn expand(tokens: &mut Vec<Token>, c_module: &str, modules: &[String]) {
    let foundation = imports_foundation(tokens);
    let names: Vec<&str> = ["Swift", "Foundation", c_module]
        .into_iter()
        .filter(|n| !n.is_empty() && (*n == "Swift" || foundation) && !modules.iter().any(|m| m == n))
        .collect();
    if !uses(tokens, &names) {
        return;
    }
    let declared: HashSet<String> =
        tokens.windows(2).filter(|w| declares(&w[0].tok)).map(|w| word_of(&w[1]).to_string()).collect();
    replace(tokens, &names, &declared);
}

fn imports_foundation(tokens: &[Token]) -> bool {
    tokens.windows(2).any(|w| word_of(&w[0]) == "import" && word_of(&w[1]) == "Foundation")
}

/// Whether a name follows that the program declares. (Not
/// `associatedtype Error: Swift.Error`.)
fn declares(t: &Tok) -> bool {
    match t {
        Tok::Struct | Tok::Enum | Tok::Func | Tok::Let | Tok::Var => true,
        Tok::Ident(n) => ["class", "actor", "protocol", "typealias"].contains(&n.as_str()),
        _ => false,
    }
}

/// Whether `tokens[i]` is the name of a module before a `.`.
fn is_module(tokens: &[Token], i: usize, names: &[&str]) -> bool {
    names.contains(&word_of(&tokens[i]))
        && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Dot)
        && tokens.get(i + 2).is_some_and(|t| !word_of(t).is_empty())
        && (i == 0 || tokens[i - 1].tok != Tok::Dot && word_of(&tokens[i - 1]) != "import")
}

/// The library's name for the type `tokens[i]` of a string:
/// `String.Encoding`.
fn string_type(tokens: &[Token], i: usize, names: &[&str]) -> Option<&'static str> {
    let of_string = matches!(word_of(&tokens[i]), "String" | "NSString")
        && names.contains(&"Foundation")
        && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Dot)
        && (i == 0 || tokens[i - 1].tok != Tok::Dot);
    match word_of(tokens.get(i + 2).filter(|_| of_string)?) {
        "Encoding" => Some("__StringEncoding"),
        "CompareOptions" => Some("__CompareOptions"),
        "EnumerationOptions" => Some("__EnumerationOptions"),
        _ => None,
    }
}

fn uses(tokens: &[Token], names: &[&str]) -> bool {
    (0..tokens.len()).any(|i| match &tokens[i].tok {
        Tok::Str(parts) => parts.iter().any(|p| matches!(p, StrPart::Interp(inner) if uses(inner, names))),
        _ => is_module(tokens, i, names) || string_type(tokens, i, names).is_some(),
    })
}

fn replace(tokens: &mut Vec<Token>, names: &[&str], declared: &HashSet<String>) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut i = 0;
    while i < tokens.len() {
        let mut t = tokens[i].clone();
        if let Tok::Str(parts) = &mut t.tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    replace(inner, names, declared);
                }
            }
        }
        if is_module(tokens, i, names) {
            let name = word_of(&tokens[i + 2]);
            let own = format!("__ts{}_{name}", if word_of(&t) == "Swift" { "Swift" } else { "Foundation" });
            let known = SWIFT.contains(&own.as_str()) || FOUNDATION.contains(&own.as_str());
            if !declared.contains(name) || known {
                t.tok = if declared.contains(name) { Tok::Ident(own) } else { tokens[i + 2].tok.clone() };
                t.span = tokens[i + 2].span;
                i += 2;
            }
        } else if let Some(name) = string_type(tokens, i, names)
            && !declared.contains(word_of(&tokens[i + 2]))
        {
            t.tok = Tok::Ident(name.into());
            t.span = tokens[i + 2].span;
            i += 2;
        }
        out.push(t);
        i += 1;
    }
    *tokens = out;
}
