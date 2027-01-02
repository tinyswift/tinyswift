//! `@available(*, unavailable)`: the declaration after it is dropped before
//! anything looks at it, so that nothing can use it. What it declares is
//! remembered, for the error where something does ([`explain`]).

use crate::diag::Diagnostic;
use crate::lexer::{StrPart, Tok, Token};
use std::collections::HashMap;

/// The names of the dropped declarations, with the messages given for them.
pub type Names = HashMap<String, Option<String>>;

pub(crate) fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

pub(crate) fn is(tokens: &[Token], i: usize, tok: &Tok) -> bool {
    tokens.get(i).is_some_and(|t| t.tok == *tok)
}

/// The end of `@available(*, unavailable, message: "...")` at token `i`, and
/// its message.
fn attribute(tokens: &[Token], i: usize) -> Option<(usize, Option<String>)> {
    let starts = word(tokens.get(i)) == "@available"
        && is(tokens, i + 1, &Tok::LParen)
        && is(tokens, i + 2, &Tok::Star)
        && is(tokens, i + 3, &Tok::Comma)
        && word(tokens.get(i + 4)) == "unavailable";
    if !starts {
        return None;
    }
    let mut at = i + 5;
    let mut message = None;
    while is(tokens, at, &Tok::Comma) && is(tokens, at + 2, &Tok::Colon) {
        let Tok::Str(parts) = &tokens.get(at + 3)?.tok else { return None };
        if word(tokens.get(at + 1)) == "message"
            && let [StrPart::Lit(s)] = &parts[..]
        {
            message = Some(s.clone());
        }
        at += 4;
    }
    is(tokens, at, &Tok::RParen).then_some((at + 1, message))
}

/// The end of the attributes and modifiers at token `i`, unless one of them
/// says that something else asks for the declaration.
fn modifiers(tokens: &[Token], mut i: usize) -> Option<usize> {
    loop {
        match word(tokens.get(i)) {
            "required" | "override" => return None,
            "class" if matches!(tokens.get(i + 1)?.tok, Tok::Func | Tok::Var) => i += 1,
            "class" | "actor" | "protocol" | "typealias" | "extension" | "subscript" | "" => return Some(i),
            _ => i += 1,
        }
        if is(tokens, i, &Tok::LParen) {
            i = closed(tokens, i);
        }
        while is(tokens, i, &Tok::Mutating) {
            i += 1;
        }
    }
}

/// The token after the bracket that closes the one at `i`.
pub(crate) fn closed(tokens: &[Token], mut i: usize) -> usize {
    let mut depth = 0;
    while let Some(t) = tokens.get(i) {
        match t.tok {
            Tok::LParen | Tok::LBrace | Tok::LBracket => depth += 1,
            Tok::RParen | Tok::RBrace | Tok::RBracket => depth -= 1,
            Tok::Eof => return i,
            _ => {}
        }
        i += 1;
        if depth == 0 {
            break;
        }
    }
    i
}

/// The end of the declaration at token `i`: where its body ends, or else a
/// line that does not carry on.
pub(crate) fn declaration(tokens: &[Token], mut i: usize) -> usize {
    let from = i;
    while let Some(t) = tokens.get(i) {
        let carries_on =
            matches!(t.tok, Tok::Arrow | Tok::Colon | Tok::Assign | Tok::Comma | Tok::Dot | Tok::LBrace | Tok::Where)
                || ["throws", "rethrows", "async"].contains(&word(Some(t)))
                || i > from
                    && matches!(
                        tokens[i - 1].tok,
                        Tok::Arrow | Tok::Colon | Tok::Assign | Tok::Comma | Tok::Dot | Tok::Amp
                    );
        match t.tok {
            Tok::Eof | Tok::Semi | Tok::RBrace | Tok::RParen | Tok::RBracket => break,
            _ if i > from && t.newline_before && !carries_on => break,
            Tok::LBrace => {
                i = closed(tokens, i);
                // `var x: Int = { ... }()`
                if !is(tokens, i, &Tok::LParen) || tokens[i].newline_before {
                    break;
                }
            }
            Tok::LParen | Tok::LBracket => i = closed(tokens, i),
            _ => i += 1,
        }
    }
    i
}

/// Adds token `i` to `out` if it now starts a line, and gives the next one.
fn after(tokens: &[Token], i: usize, newline: bool, out: &mut Vec<Token>) -> usize {
    match tokens.get(i) {
        Some(next) if newline && !next.newline_before => {
            let mut next = next.clone();
            next.newline_before = true;
            out.push(next);
            i + 1
        }
        _ => i,
    }
}

/// The name of the enum that `tokens` end in.
fn enum_around(tokens: &[Token]) -> &str {
    let mut depth = 0;
    for (i, t) in tokens.iter().enumerate().rev() {
        match t.tok {
            Tok::RBrace => depth += 1,
            Tok::LBrace => depth -= 1,
            Tok::Enum if depth < 0 => return word(tokens.get(i + 1)),
            _ => {}
        }
    }
    ""
}

/// Drops the unavailable declarations from `tokens`.
pub fn drop(tokens: Vec<Token>) -> (Vec<Token>, Names) {
    let mut names = Names::new();
    if !(0..tokens.len()).any(|i| attribute(&tokens, i).is_some()) {
        return (tokens, names);
    }
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut i = 0;
    while i < tokens.len() {
        let Some((end, message)) = attribute(&tokens, i) else {
            out.push(tokens[i].clone());
            i += 1;
            continue;
        };
        // Attributes before it on the same declaration go, too.
        let newline = tokens[i].newline_before;
        let Some(at) = modifiers(&tokens, end) else {
            i = after(&tokens, end, newline, &mut out);
            continue;
        };
        while out.last().is_some_and(|t| matches!(&t.tok, Tok::Ident(n) if n.starts_with('@'))) {
            out.pop();
        }
        let name = match &tokens[at].tok {
            Tok::Init => "init",
            Tok::Ident(n) if n == "subscript" => "subscript",
            Tok::Ident(n) if n == "extension" => "",
            _ => word(tokens.get(at + 1)),
        };
        if !name.is_empty() {
            names.insert(name.to_string(), message);
        }
        if tokens[at].tok == Tok::Case {
            names.insert(format!("case {}", enum_around(&out)), None);
        }
        i = declaration(&tokens, at);
        if is(&tokens, i, &Tok::Semi) {
            i += 1;
        }
        i = after(&tokens, i, newline, &mut out);
    }
    (out, names)
}

/// The error `d` where it is about the name of a dropped declaration.
pub fn explain(mut d: Diagnostic, names: &Names) -> Diagnostic {
    let missing = d.message.starts_with("cannot find ") && d.message.ends_with(" in scope")
        || d.message.contains(" has no member '");
    let named = d.message.trim_end_matches(" in scope").rsplit('\'').nth(1).unwrap_or_default();
    if let (true, Some(message)) = (missing, names.get(named)) {
        d.message = match message {
            Some(m) => format!("'{named}' is unavailable: {m}"),
            None => format!("'{named}' is unavailable"),
        };
        d.notes.clear();
    }
    d
}
