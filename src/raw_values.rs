//! Enums with raw values that are neither `Int` nor `String`. Before parsing,
//! `enum Kind: UInt8 { case a = 1, b }` becomes
//!
//! ```swift
//! enum Kind: RawRepresentable {
//!     case a, b
//!     typealias RawValue = UInt8
//!     var rawValue: UInt8 { switch self { case .a: return 1; case .b: return 2 } }
//!     init?(rawValue: UInt8) { if rawValue == 1 { self = .a; return }; ...; return nil }
//! }
//! ```
//!
//! As selfhost/rawvalues.swift.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{Tok, Token};
use crate::wrappers::{BEFORE, close, quote};

/// Raw types that cases without a value can have. (Others are raw types if a
/// case has a value; without any, they may be protocols.)
const NUMBERS: [&str; 14] = [
    "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Double", "Float", "Int128",
    "UInt128", "CInt",
];
const TEXTS: [&str; 5] = ["Substring", "StaticString", "Character", "Unicode.Scalar", "Bool"];

struct Case {
    name: Token,
    value: Vec<Token>,
    /// The value that is written, or the case's name.
    at: Span,
}

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

/// Rewrites the enums with such raw values in `tokens`.
pub fn expand(tokens: &mut Vec<Token>) -> Result<()> {
    let mut k = 0;
    while k + 4 < tokens.len() {
        if tokens[k].tok == Tok::Enum && tokens[k + 2].tok == Tok::Colon {
            expand_enum(tokens, k)?;
        }
        k += 1;
    }
    Ok(())
}

fn expand_enum(tokens: &mut Vec<Token>, start: usize) -> Result<()> {
    let mut end = start + 4;
    while matches!(tokens[end].tok, Tok::Dot) && end + 2 < tokens.len() {
        end += 2;
    }
    let raw: String =
        tokens[start + 3..end].iter().map(|t| if t.tok == Tok::Dot { "." } else { word(Some(t)) }).collect();
    if matches!(raw.as_str(), "" | "Int" | "String" | "Swift.Int" | "Swift.String")
        || !matches!(tokens[end].tok, Tok::Comma | Tok::LBrace)
    {
        return Ok(());
    }
    let Some(open) = (end..tokens.len()).find(|&i| tokens[i].tok == Tok::LBrace) else { return Ok(()) };
    let shut = close(tokens, open);
    let mut cases: Vec<Case> = Vec::new();
    let mut values = Vec::new();
    let mut payload = None;
    let (mut has_value, mut has_init, mut has_alias, mut is_key) = (false, false, false, false);
    let mut i = open + 1;
    while i < shut {
        match tokens[i].tok {
            Tok::LBrace | Tok::LParen | Tok::LBracket => i = close(tokens, i),
            Tok::Var if word(tokens.get(i + 1)) == "rawValue" => has_value = true,
            Tok::Var if word(tokens.get(i + 1)) == "stringValue" => is_key = true,
            Tok::Ident(ref n) if n == "typealias" => has_alias |= word(tokens.get(i + 1)) == "RawValue",
            Tok::Init => has_init |= (i + 1..i + 4).any(|j| word(tokens.get(j)) == "rawValue"),
            Tok::Case => {
                if i + 1 >= shut {
                    break;
                }
                while i + 1 < shut {
                    let name = tokens[i + 1].clone();
                    let mut case = Case { at: name.span, name, value: Vec::new() };
                    i += 2;
                    if tokens[i].tok == Tok::LParen {
                        payload.get_or_insert(case.at);
                        i = (close(tokens, i) + 1).min(shut);
                    }
                    // (Else the parser says what is missing.)
                    if tokens[i].tok == Tok::Assign && i + 1 < shut {
                        let to = (i + if tokens[i + 1].tok == Tok::Minus { 3 } else { 2 }).min(shut);
                        case.value = tokens[i + 1..to].to_vec();
                        case.at = case.value[0].span.to(case.value.last().unwrap().span);
                        values.push(i..to);
                        i = to;
                    }
                    cases.push(case);
                    if i >= shut || tokens[i].tok != Tok::Comma {
                        break;
                    }
                }
                continue;
            }
            _ => {}
        }
        i += 1;
    }
    let known = NUMBERS.contains(&raw.as_str()) || TEXTS.contains(&raw.as_str());
    if !known && values.is_empty() || cases.is_empty() {
        return Ok(());
    }
    // (An extension can make it take such literals.)
    let extended = |w: &[Token]| word(Some(&w[0])) == "extension" && word(Some(&w[1])) == "Bool";
    if raw == "Bool" && !tokens.windows(2).any(extended) {
        let message = "raw type 'Bool' is not expressible by a string, integer, or floating-point literal";
        return Err(Diagnostic::error(tokens[start + 3].span, message));
    }
    if let Some(at) = payload {
        return Err(Diagnostic::error(at, "enum with raw type cannot have cases with arguments"));
    }
    fill(&raw, &mut cases)?;
    for k in 1..cases.len() {
        if cases[..k].iter().any(|c| c.value.iter().map(|t| &t.tok).eq(cases[k].value.iter().map(|t| &t.tok))) {
            return Err(Diagnostic::error(cases[k].at, "raw value for enum case is not unique"));
        }
    }

    let at = tokens[start + 1].span;
    // (Swift writes the members of a `CodingKey` for no other raw types.)
    if !is_key && tokens[end..open].iter().any(|t| word(Some(t)) == "CodingKey") {
        let message = format!("type '{}' does not conform to protocol 'CodingKey'", word(tokens.get(start + 1)));
        return Err(Diagnostic::error(at, message));
    }
    let ty = tokens[start + 3..end].to_vec();
    let mut access = start;
    while access > 0 && BEFORE.contains(&word(tokens.get(access - 1))) {
        access -= 1;
    }
    let access = tokens[access..start].iter().map(|t| word(Some(t)));
    let access = access.filter(|w| matches!(*w, "public" | "package")).collect::<String>();
    let mut out: Vec<Token> = Vec::new();
    let mut add = |text: &str| out.extend(quote(text, at));
    if !has_alias {
        add(&format!("; {access} typealias RawValue = "));
        out.extend(ty.clone());
    }
    if !has_value {
        out.extend(quote(&format!("; {access} var rawValue: "), at));
        out.extend(ty.clone());
        out.extend(quote("{ switch self {", at));
        for c in &cases {
            out.extend(quote("case .", at));
            out.push(joined(&c.name));
            out.extend(quote(": return", at));
            out.extend(c.value.iter().cloned());
            out.extend(quote(";", at));
        }
        out.extend(quote("} }", at));
    }
    if !has_init {
        out.extend(quote(&format!("; {access} init?(rawValue: "), at));
        out.extend(ty);
        out.extend(quote(") {", at));
        for c in &cases {
            out.extend(quote("if rawValue == ", at));
            out.extend(c.value.iter().cloned());
            out.extend(quote("{ self = .", at));
            out.push(joined(&c.name));
            out.extend(quote("; return };", at));
        }
        out.extend(quote("return nil }", at));
    }
    tokens.splice(shut..shut, out);
    for range in values.into_iter().rev() {
        tokens.drain(range);
    }
    let name = quote("RawRepresentable", tokens[start + 3].span.to(tokens[end - 1].span));
    tokens.splice(start + 3..end, name);
    Ok(())
}

/// `t` right after what stands before it.
fn joined(t: &Token) -> Token {
    Token { newline_before: false, space_before: false, ..t.clone() }
}

/// Gives the cases without a value theirs: one more than the one before, or
/// the case's name if the raw type is a text.
fn fill(raw: &str, cases: &mut [Case]) -> Result<()> {
    let texts = matches!(raw, "Substring" | "StaticString")
        || !NUMBERS.contains(&raw)
            && cases.iter().any(|c| matches!(c.value.first(), Some(t) if matches!(t.tok, Tok::Str(_))));
    let mut next = Some(0i128);
    for c in cases {
        let at = c.name.span;
        next = match c.value.as_slice() {
            [] if matches!(raw, "Character" | "Unicode.Scalar") => {
                let message = "enum cases require explicit raw values when the raw type is not expressible by integer or string literal";
                return Err(Diagnostic::error(at, message));
            }
            [] if texts => {
                c.value = quote(&format!("\"{}\"", word(Some(&c.name))), at);
                None
            }
            [] => {
                let Some(n) = next else {
                    let message = "enum case must declare a raw value when the preceding raw value is not an integer";
                    return Err(Diagnostic::error(at, message));
                };
                if n > u64::MAX as i128 {
                    return Err(Diagnostic::error(at, "integer literal is too large"));
                }
                c.value = quote(&n.to_string(), at);
                Some(n + 1)
            }
            [Token { tok: Tok::Int(n), .. }] => Some(n.saturating_add(1)),
            [Token { tok: Tok::Minus, .. }, Token { tok: Tok::Int(n), .. }] => Some(1 - n),
            _ => None,
        };
        // (Spaced as after `return` and around `{`.)
        c.value[0].space_before = true;
        c.value[0].newline_before = false;
    }
    Ok(())
}
