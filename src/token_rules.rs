//! What Swift rejects that shows in a program's tokens alone: words that
//! cannot be names, stray semicolons, and modifiers and attributes that do
//! not go with what follows them. The parser is lenient about these.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};

/// Words that name something only in backquotes. (The others are tokens of
/// their own.)
const RESERVED: [&str; 14] = [
    "Any",
    "Self",
    "associatedtype",
    "class",
    "deinit",
    "extension",
    "fileprivate",
    "internal",
    "operator",
    "precedencegroup",
    "private",
    "protocol",
    "public",
    "typealias",
];

/// The attributes of types that Swift knows and that say nothing here, or
/// that the parser reads.
const TYPE_ATTRIBUTES: [&str; 8] =
    ["@escaping", "@autoclosure", "@Sendable", "@MainActor", "@convention", "@concurrent", "@preconcurrency", "@safe"];

/// The modifiers that can follow another one.
const MODIFIERS: [&str; 16] = [
    "final",
    "override",
    "static",
    "lazy",
    "weak",
    "unowned",
    "nonisolated",
    "required",
    "convenience",
    "public",
    "private",
    "fileprivate",
    "internal",
    "package",
    "nonmutating",
    "open",
];

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(t: Option<&Token>, tok: &Tok) -> bool {
    t.is_some_and(|t| t.tok == *tok)
}

fn error<T>(at: Span, message: impl Into<String>) -> Result<T> {
    Err(Diagnostic::error(at, message))
}

/// The declared name `t`: an identifier that is not a reserved word, nor an
/// operator in backquotes.
fn name(t: Option<&Token>) -> Result<()> {
    let Some(t) = t else { return Ok(()) };
    let Tok::Ident(n) = &t.tok else { return Ok(()) };
    let quoted = t.span.end - t.span.start > n.len();
    if !quoted && RESERVED.contains(&n.as_str()) {
        return error(t.span, format!("keyword '{n}' cannot be used as an identifier here"));
    }
    if quoted && n.chars().all(|c| "/=-+!*%<>&|^~?.".contains(c)) {
        return error(t.span, "expected pattern");
    }
    Ok(())
}

pub fn check(tokens: &[Token]) -> Result<()> {
    // For each open brace: whether an enum's body, in which `case` declares.
    let mut enums = vec![false];
    let mut enum_next = false;
    for (i, t) in tokens.iter().enumerate() {
        let next = tokens.get(i + 1);
        let before = i.checked_sub(1).map(|j| &tokens[j]);
        match &t.tok {
            Tok::LBrace => enums.push(std::mem::take(&mut enum_next)),
            Tok::RBrace if enums.len() > 1 => {
                enums.pop();
            }
            Tok::Semi => {
                let alone = before.is_none_or(|b| matches!(b.tok, Tok::LBrace | Tok::Semi | Tok::Eof));
                if alone {
                    return error(t.span, "';' statements are not allowed");
                }
            }
            Tok::Enum => {
                enum_next = true;
                name(next)?;
            }
            Tok::Struct | Tok::Func | Tok::Let | Tok::Var => name(next)?,
            Tok::Case if enums.last() == Some(&true) => name(next)?,
            Tok::Ident(w) => match w.as_str() {
                "#error" if is(next, &Tok::LParen) => {
                    let message = match tokens.get(i + 2).map(|t| &t.tok) {
                        Some(Tok::Str(parts)) => match parts.as_slice() {
                            [StrPart::Lit(s)] => s.as_str(),
                            _ => "expected a string without interpolation",
                        },
                        _ => "expected a string",
                    };
                    return error(t.span, message);
                }
                "protocol" | "typealias" | "associatedtype" if !is(before, &Tok::Dot) => name(next)?,
                "open" => open(tokens, i)?,
                "final" => final_(tokens, i)?,
                "inout" if is(tokens.get(i + 2), &Tok::Colon) && matches!(word(next), n if !n.is_empty()) => {
                    let first = matches!(before.map(|b| &b.tok), Some(Tok::LParen | Tok::Comma));
                    let quoted = t.span.end - t.span.start > w.len();
                    if first && !quoted {
                        return error(
                            t.span,
                            "'inout' before a parameter name is not allowed, place it before the parameter type instead",
                        );
                    }
                }
                "indirect" if is(next, &Tok::Case) => indirect(tokens, i)?,
                _ => {}
            },
            _ => {}
        }
    }
    Ok(())
}

/// `open`, the modifier: for classes, and what subclasses can override.
fn open(tokens: &[Token], i: usize) -> Result<()> {
    let mut is_static = false;
    for t in tokens[i + 1..].iter().take_while(|t| !t.newline_before) {
        match &t.tok {
            Tok::Ident(w) if w == "static" => is_static = true,
            Tok::Ident(w) if MODIFIERS.contains(&w.as_str()) => {}
            Tok::Func | Tok::Var | Tok::Let if is_static => {
                return error(
                    tokens[i].span,
                    "static declarations are implicitly 'final'; use 'public' instead of 'open'",
                );
            }
            t if matches!(t, Tok::Struct | Tok::Enum | Tok::Init)
                || matches!(t, Tok::Ident(w) if matches!(w.as_str(), "actor" | "protocol")) =>
            {
                return error(
                    tokens[i].span,
                    "only classes and overridable class members can be declared 'open'; use 'public'",
                );
            }
            _ => break,
        }
    }
    Ok(())
}

/// `final`, the modifier: not for initializers.
fn final_(tokens: &[Token], i: usize) -> Result<()> {
    let is_modifier = |t: &&Token| matches!(&t.tok, Tok::Ident(w) if MODIFIERS.contains(&w.as_str()));
    match tokens[i + 1..].iter().find(|t| !is_modifier(t)) {
        Some(t) if t.tok == Tok::Init => {
            error(tokens[i].span, "'final' modifier cannot be applied to this declaration")
        }
        _ => Ok(()),
    }
}

/// `indirect case A(T), B(T)`: every case has something to put elsewhere.
fn indirect(tokens: &[Token], i: usize) -> Result<()> {
    let mut j = i + 2;
    while !word(tokens.get(j)).is_empty() {
        if !is(tokens.get(j + 1), &Tok::LParen) {
            let n = word(tokens.get(j));
            return error(tokens[i].span, format!("enum case '{n}' without associated value cannot be 'indirect'"));
        }
        let mut depth = 0;
        j += 1;
        while let Some(t) = tokens.get(j) {
            j += 1;
            match t.tok {
                Tok::LParen => depth += 1,
                Tok::RParen if depth == 1 => break,
                Tok::RParen => depth -= 1,
                _ => {}
            }
        }
        if !is(tokens.get(j), &Tok::Comma) {
            break;
        }
        j += 1;
    }
    Ok(())
}

/// `tokens` without the `try` and `await` in front of an `if` or `switch`:
/// they mean nothing there.
pub fn unmark_branches(mut tokens: Vec<Token>) -> Vec<Token> {
    let (mut kept, mut i): (Vec<Token>, usize) = (Vec::with_capacity(tokens.len()), 0);
    while i < tokens.len() {
        let mut j = i;
        while !is(tokens.get(j.wrapping_sub(1)), &Tok::Dot) && ["try", "await"].contains(&word(tokens.get(j))) {
            j += 1;
        }
        if j > i && (is(tokens.get(j), &Tok::If) || is(tokens.get(j), &Tok::Switch)) {
            tokens[j].newline_before |= tokens[i].newline_before;
            tokens[j].space_before |= tokens[i].space_before;
            i = j;
        }
        kept.push(tokens[i].clone());
        i += 1;
    }
    kept
}

/// The attributes in front of a type: only known ones.
pub fn type_attribute(attribute: &str, at: Span) -> Result<()> {
    match TYPE_ATTRIBUTES.contains(&attribute) {
        true => Ok(()),
        false => error(at, format!("unknown attribute '{}'", &attribute[1..])),
    }
}

/// The names of the properties and enum cases whose types mention
/// `@Sendable` functions, themselves or through a type alias: the checker
/// lets types that are `Sendable` have those.
pub fn sendable_names(tokens: &[Token]) -> Vec<String> {
    let word = |i: usize| match &tokens[i].tok {
        Tok::Ident(n) => n.as_str(),
        _ => "",
    };
    // Where the declaration that token `i` is in starts.
    let start = |i: usize| {
        let ends = |t: &Tok| matches!(t, Tok::LBrace | Tok::RBrace | Tok::Semi | Tok::Func);
        let near = (i.saturating_sub(60)..i).rev().take_while(|&k| !ends(&tokens[k].tok));
        near.into_iter().find(|&k| matches!(tokens[k].tok, Tok::Let | Tok::Var | Tok::Case) || word(k) == "typealias")
    };
    let mut names = Vec::new();
    let mut aliases: Vec<String> = Vec::new();
    let mut note = |i: usize, aliases: &mut Vec<String>| {
        let Some(k) = start(i) else { return };
        if word(k) == "typealias" {
            aliases.push(word(k + 1).to_string());
            return;
        }
        for n in k + 1..i {
            if !word(n).is_empty() && matches!(tokens[n + 1].tok, Tok::Colon | Tok::LParen) {
                names.push(word(n).to_string());
            }
        }
    };
    for i in (0..tokens.len()).filter(|&i| word(i) == "@Sendable") {
        note(i, &mut aliases);
    }
    let known = aliases.clone();
    for i in (0..tokens.len()).filter(|&i| known.iter().any(|a| a == word(i))) {
        note(i, &mut aliases);
    }
    names
}

/// `filter { ... }` in `extension Sequence { ... }` gives an array, whatever
/// `filter` the type has that the extension is used with: it becomes
/// `__tsFiltered(self) { ... }`.
pub fn plain_filters(tokens: &mut Vec<Token>) {
    const PROTOCOLS: [&str; 5] =
        ["Sequence", "Collection", "BidirectionalCollection", "RandomAccessCollection", "MutableCollection"];
    let own = |w: &[Token]| w[0].tok == Tok::Func && word(w.get(1)) == "filter";
    let in_any = |t: &Token| word(Some(t)) == "filter";
    if !tokens.iter().any(in_any) || tokens.windows(2).any(own) {
        return;
    }
    let mut i = 0;
    while i + 2 < tokens.len() {
        if word(tokens.get(i)) != "extension" || !PROTOCOLS.contains(&word(tokens.get(i + 1))) {
            i += 1;
            continue;
        }
        let Some(open) = (i + 2..tokens.len()).find(|k| tokens[*k].tok == Tok::LBrace) else { return };
        let end = crate::wrappers::close(tokens, open).min(tokens.len() - 1);
        let mut out: Vec<Token> = Vec::new();
        let mut k = open;
        while k < end {
            let t = &tokens[k];
            k += 1;
            let next = tokens.get(k).filter(|n| !n.newline_before);
            let given = is(next, &Tok::LParen) || is(next, &Tok::LBrace);
            let member = is(out.last(), &Tok::Dot);
            let of_self = member
                && out.len() > 1
                && out[out.len() - 2].tok == Tok::SelfKw
                && !(out.len() > 2 && out[out.len() - 3].tok == Tok::Dot);
            if !in_any(t) || !given || member && !of_self {
                out.push(t.clone());
                continue;
            }
            let mut first = t.clone();
            if of_self {
                out.pop();
                first = out.pop().unwrap();
            }
            // (Its own `(` is the one of the call.)
            let closes = is(next, &Tok::LBrace);
            k += usize::from(!closes);
            let text = if closes { "__tsFiltered(self)" } else { "__tsFiltered(self," };
            let mut new = crate::wrappers::quote(text, t.span);
            new[0].newline_before = first.newline_before;
            new[0].space_before = first.space_before;
            out.extend(new);
        }
        i = open + out.len();
        tokens.splice(open..end, out);
    }
}
