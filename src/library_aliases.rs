//! `TimeInterval(5)`, `IntegerLiteralType.max`: the library's other names
//! for built-in types. The parser knows only a program's own aliases in
//! expressions, so before parsing these become the type's name.

use crate::ast::BinOp;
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

/// `IndexingIterator<[Int]>` is written as `[Int].Iterator`.
fn iterators(tokens: &mut Vec<Token>) {
    const NAME: &str = "IndexingIterator";
    let mut i = 0;
    while i + 1 < tokens.len() {
        if !is_word(&tokens[i], NAME) || tokens[i + 1].tok != Tok::Lt || i > 0 && tokens[i - 1].tok == Tok::Dot {
            i += 1;
            continue;
        }
        let mut open = 0;
        let end = (i + 1..tokens.len()).find(|k| {
            open += match tokens[*k].tok {
                Tok::Lt => 1,
                Tok::Gt => -1,
                Tok::Op(BinOp::Shr) => -2,
                _ => 0,
            };
            open <= 0
        });
        let Some(end) = end else { return };
        let mut dot = Token { tok: Tok::Dot, newline_before: false, space_before: false, ..tokens[end].clone() };
        let name = Token { tok: Tok::Ident("Iterator".into()), ..dot.clone() };
        if tokens[end].tok == Tok::Gt {
            tokens[end] = dot;
            tokens.insert(end + 1, name);
        } else {
            tokens[end].tok = Tok::Gt;
            dot.span = tokens[end].span;
            tokens.splice(end + 1..end + 1, [dot, name]);
        }
        let (newline, space) = (tokens[i].newline_before, tokens[i].space_before);
        tokens.drain(i..i + 2);
        (tokens[i].newline_before, tokens[i].space_before) = (newline, space);
    }
}

/// `String.UnicodeScalarView` is an array here: `[Unicode.Scalar]`.
fn scalar_views(tokens: &mut Vec<Token>) {
    let mut i = 2;
    while i < tokens.len() {
        if is_word(&tokens[i], "UnicodeScalarView")
            && tokens[i - 1].tok == Tok::Dot
            && is_word(&tokens[i - 2], "String")
            && (i == 2 || tokens[i - 3].tok != Tok::Dot)
        {
            let first = tokens[i - 2].clone();
            let plain = |tok| Token { tok, newline_before: false, space_before: false, ..first.clone() };
            let scalar =
                [Tok::Ident("Unicode".into()), Tok::Dot, Tok::Ident("Scalar".into()), Tok::RBracket].map(plain);
            tokens[i - 2].tok = Tok::LBracket;
            tokens.splice(i - 1..=i, scalar);
        }
        i += 1;
    }
}

/// Replaces them in `tokens`, unless the program declares such a name.
pub fn expand(tokens: &mut Vec<Token>) {
    scalar_views(tokens);
    if !tokens.windows(2).any(|w| {
        is_word(&w[1], "IndexingIterator")
            && (matches!(w[0].tok, Tok::Struct | Tok::Enum)
                || ["class", "actor", "protocol", "typealias"].iter().any(|k| is_word(&w[0], k)))
    }) {
        iterators(tokens);
    }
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
