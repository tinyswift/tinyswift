//! `let (width, height) = (3, 4)` in a type: before parsing it becomes a
//! property for each name, if its value is written as a tuple.

use crate::lexer::{Tok, Token};
use crate::nested_protocols::{Scopes, is_level};
use crate::unavailable::{closed, is, word};
use crate::wrappers::split;

/// Whether `let (` or `var (` is at token `i`.
fn starts(tokens: &[Token], i: usize) -> bool {
    matches!(tokens[i].tok, Tok::Let | Tok::Var) && is(tokens, i + 1, &Tok::LParen)
}

pub fn expand(tokens: &mut Vec<Token>) {
    if !(0..tokens.len()).any(|i| starts(tokens, i)) {
        return;
    }
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut scopes = Scopes::default();
    let mut i = 0;
    while i < tokens.len() {
        scopes.see(tokens, i);
        if starts(tokens, i)
            && !scopes.around().is_empty()
            && let Some((parts, end)) = properties(tokens, i)
        {
            let modifier = |t: &Token| is_level(t) || matches!(word(Some(t)), "static" | "final" | "nonisolated");
            let mut from = out.len();
            while from > 0 {
                if modifier(&out[from - 1]) {
                    from -= 1;
                } else if from > 3 && out[from - 1].tok == Tok::RParen && word(out.get(from - 2)) == "set" {
                    // `private(set)`
                    from -= 3;
                } else {
                    break;
                }
            }
            let before = out.split_off(from);
            for part in parts {
                let first = out.len();
                out.extend(before.iter().cloned().chain([tokens[i].clone()]).chain(part));
                out[first].newline_before = true;
            }
            i = end;
            continue;
        }
        out.push(tokens[i].clone());
        i += 1;
    }
    *tokens = out;
}

/// What follows the `let` at token `i` for each of the properties, and the
/// token after them all.
fn properties(tokens: &[Token], i: usize) -> Option<(Vec<Vec<Token>>, usize)> {
    let list = |open: usize| {
        let end = closed(tokens, open);
        (is(tokens, open, &Tok::LParen) && end > open + 1).then(|| (split(&tokens[open + 1..end - 1]), end))
    };
    let (names, mut at) = list(i + 1)?;
    if names.len() < 2 || names.iter().any(|n| n.len() != 1 || !matches!(n[0].tok, Tok::Ident(_))) {
        return None;
    }
    let mut out: Vec<Vec<Token>> = names.iter().map(|n| n.to_vec()).collect();
    let mut given = false;
    for sign in [Tok::Colon, Tok::Assign] {
        if !is(tokens, at, &sign) {
            continue;
        }
        let (parts, end) = list(at + 1)?;
        if parts.len() != out.len() {
            return None;
        }
        for (all, part) in out.iter_mut().zip(parts) {
            // (`(x: 1, y: 2)`)
            let label = is(part, 1, &Tok::Colon) && matches!(part[0].tok, Tok::Ident(_));
            all.push(tokens[at].clone());
            all.extend_from_slice(&part[if label { 2 } else { 0 }..]);
        }
        at = end;
        given = true;
    }
    let ends = |t: &Token| t.newline_before || matches!(t.tok, Tok::Semi | Tok::RBrace | Tok::Eof);
    (given && tokens.get(at).is_none_or(ends)).then_some((out, at))
}
