//! `TimeInterval(5)`, `IntegerLiteralType.max`: the library's other names
//! for built-in types. The parser knows only a program's own aliases in
//! expressions, so before parsing these become the type's name.

use crate::lexer::{Tok, Token};

const ALIASES: [(&str, &str); 5] = [
    ("TimeInterval", "Double"),
    ("IntegerLiteralType", "Int"),
    ("FloatLiteralType", "Double"),
    ("BooleanLiteralType", "Bool"),
    ("StringLiteralType", "String"),
];

fn is_word(t: &Token, word: &str) -> bool {
    matches!(&t.tok, Tok::Ident(n) if n == word)
}

/// Replaces them in `tokens`, unless the program declares such a name.
pub fn expand(tokens: &mut [Token]) {
    for (alias, name) in ALIASES {
        let declares = |w: &[Token]| {
            is_word(&w[1], alias)
                && (matches!(w[0].tok, Tok::Struct | Tok::Enum | Tok::Func)
                    || ["class", "actor", "protocol", "typealias", "associatedtype"].iter().any(|k| is_word(&w[0], k)))
        };
        if !tokens.iter().any(|t| is_word(t, alias))
            || tokens.windows(2).any(declares)
            || alias == "TimeInterval" && !tokens.iter().any(|t| is_word(t, "Foundation"))
        {
            continue;
        }
        for i in 0..tokens.len().saturating_sub(1) {
            // (`TimeInterval` is an alias in the library's source, too.)
            let used = alias != "TimeInterval"
                || matches!(tokens[i + 1].tok, Tok::LParen | Tok::Dot) && !tokens[i + 1].newline_before;
            if used && is_word(&tokens[i], alias) && (i == 0 || tokens[i - 1].tok != Tok::Dot) {
                tokens[i].tok = Tok::Ident(name.into());
            }
        }
    }
}
