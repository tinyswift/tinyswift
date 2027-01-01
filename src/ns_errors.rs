//! `catch let e as NSError where e.code == 4 { ... }` catches every error
//! that the test holds for: another one than an `NSError` becomes one. Before
//! parsing it is made
//!
//! ```swift
//! catch let $ns where __tsNSError($ns).code == 4 { let e = __tsNSError($ns); ... }
//! ```
//!
//! As selfhost/nserrors.swift. (For `x as NSError` see sema/casts.rs.)

use crate::lexer::{StrPart, Tok, Token};
use crate::wrappers::quote;

const NAME: &str = "NSError";

fn is(t: &Token, name: &str) -> bool {
    matches!(&t.tok, Tok::Ident(n) if n == name)
}

/// Rewrites such clauses in `tokens`, if `NSError` is Foundation's.
pub fn expand(tokens: &mut Vec<Token>) {
    let declares =
        |w: &[Token]| is(&w[1], NAME) && (is(&w[0], "class") || is(&w[0], "typealias") || w[0].tok == Tok::Struct);
    if !tokens.iter().any(|t| is(t, NAME)) || tokens.windows(2).any(declares) {
        return;
    }
    let mut i = 0;
    while i + 5 < tokens.len() {
        let w = &tokens[i..i + 6];
        let caught = is(&w[0], "catch") && w[1].tok == Tok::Let && is(&w[3], "as") && is(&w[4], NAME);
        let (true, Tok::Ident(name)) = (caught, w[2].tok.clone()) else {
            i += 1;
            continue;
        };
        // (A `{` in the condition is a closure's, in parentheses.)
        let mut depth = 0;
        let open = (i + 5..tokens.len()).find(|&k| {
            match tokens[k].tok {
                Tok::LParen | Tok::LBracket => depth += 1,
                Tok::RParen | Tok::RBracket => depth -= 1,
                _ => {}
            }
            depth == 0 && tokens[k].tok == Tok::LBrace
        });
        let Some(open) = open else { return };
        let at = tokens[i + 2].span;
        let mut new = quote("ts__ns", at);
        new.extend(named(&tokens[i + 5..open], &name));
        new.push(tokens[open].clone());
        new.push(Token { newline_before: true, ..tokens[i + 1].clone() });
        new.push(tokens[i + 2].clone());
        new.extend(quote("= __tsNSError(ts__ns)", at));
        if let Some(next) = tokens.get_mut(open + 1) {
            next.newline_before = true;
        }
        let count = new.len();
        tokens.splice(i + 2..=open, new);
        i += 2 + count;
    }
}

/// `tokens` with the `NSError` of what is caught for `name`.
fn named(tokens: &[Token], name: &str) -> Vec<Token> {
    let mut out = Vec::new();
    for (k, t) in tokens.iter().enumerate() {
        if let Tok::Str(parts) = &t.tok {
            let inner = |p: &StrPart| match p {
                StrPart::Interp(inner) => StrPart::Interp(named(inner, name)),
                lit => lit.clone(),
            };
            out.push(Token { tok: Tok::Str(parts.iter().map(inner).collect()), ..t.clone() });
        } else if is(t, name) && (k == 0 || tokens[k - 1].tok != Tok::Dot) {
            out.extend(quote("__tsNSError(ts__ns)", t.span));
        } else {
            out.push(t.clone());
        }
    }
    out
}
