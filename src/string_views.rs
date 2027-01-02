//! `s.utf8`, `s.utf16` and `s.unicodeScalars` are arrays, which is fast and
//! makes no difference to most programs. Where a program may use the view's
//! indices or its type, as in `s.utf8[i]` and `let bytes = s.utf8`, they
//! become the views of `sema/string_views.swift` before parsing.

use crate::lexer::{StrPart, Tok, Token};

const VIEWS: [(&str, &str); 3] = [("utf8", "__utf8View"), ("utf16", "__utf16View"), ("unicodeScalars", "__scalarView")];

const TYPES: [(&str, &str, &str); 6] = [
    ("String", "UTF8View", "__UTF8View"),
    ("String", "UTF16View", "__UTF16View"),
    ("String", "UnicodeScalarView", "__ScalarView"),
    ("Substring", "UTF8View", "__UTF8Part"),
    ("Substring", "UTF16View", "__UTF16View"),
    ("Substring", "UnicodeScalarView", "__ScalarPart"),
];

/// Members that give the same for an array and for a view.
const SAME: [&str; 25] = [
    "span",
    "count",
    "isEmpty",
    "map",
    "flatMap",
    "compactMap",
    "reduce",
    "forEach",
    "contains",
    "allSatisfy",
    "elementsEqual",
    "enumerated",
    "reversed",
    "sorted",
    "min",
    "max",
    "first",
    "last",
    "starts",
    "lexicographicallyPrecedes",
    "randomElement",
    "shuffled",
    "filter",
    "withContiguousStorageIfAvailable",
    "underestimatedCount",
];

/// Functions and labels whose argument can be either.
const TAKERS: [&str; 6] = ["Array", "Data", "Set", "ContiguousArray", "ArraySlice", "zip"];
const LABELS: [&str; 4] = ["decoding", "contentsOf", "elementsEqual", "with"];

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(t: Option<&Token>, tok: &Tok) -> bool {
    t.is_some_and(|t| t.tok == *tok)
}

/// Whether the argument that ends before `end` and that `.utf8` at `dot` ends
/// goes to something that takes arrays and views alike.
fn goes_to_either(tokens: &[Token], dot: usize) -> bool {
    let mut depth = 0;
    let mut start = None;
    let open = (0..dot).rev().find(|k| {
        match tokens[*k].tok {
            Tok::RParen | Tok::RBracket | Tok::RBrace => depth += 1,
            Tok::LParen | Tok::LBracket | Tok::LBrace if depth == 0 => return true,
            Tok::LParen | Tok::LBracket | Tok::LBrace => depth -= 1,
            Tok::Comma if depth == 0 && start.is_none() => start = Some(k + 1),
            _ => {}
        }
        false
    });
    let Some(open) = open.filter(|k| tokens[*k].tok == Tok::LParen && *k > 0) else { return false };
    let start = start.unwrap_or(open + 1);
    if is(tokens.get(start + 1), &Tok::Colon) {
        return LABELS.contains(&word(tokens.get(start)));
    }
    let called = &tokens[open - 1];
    if tokens[open].newline_before {
        return false;
    }
    // `[UInt8](s.utf8)`
    called.tok == Tok::RBracket && open >= 4 && tokens[open - 3].tok == Tok::LBracket
        || TAKERS.contains(&word(Some(called))) && !is(open.checked_sub(2).map(|k| &tokens[k]), &Tok::Dot)
}

/// Whether the view that `tokens[dot..dot + 2]` ask for can be an array.
fn can_be_array(tokens: &[Token], dot: usize, scalars: bool) -> bool {
    let Some(next) = tokens.get(dot + 2) else { return false };
    match next.tok {
        Tok::Dot => {
            let member = word(tokens.get(dot + 3));
            SAME.contains(&member) && !(scalars && member == "filter")
        }
        Tok::LBrace => !next.newline_before,
        Tok::Where => true,
        Tok::RParen | Tok::Comma => goes_to_either(tokens, dot),
        _ => false,
    }
}

/// Whether `.name` after `t` asks a value for a member.
fn is_value(t: &Token) -> bool {
    match &t.tok {
        Tok::Ident(n) => {
            n != "await" && n != "try" && !n.trim_start_matches('_').starts_with(|c: char| c.is_uppercase())
        }
        Tok::SelfKw
        | Tok::RParen
        | Tok::RBracket
        | Tok::RBrace
        | Tok::Str(_)
        | Tok::Bang
        | Tok::Question
        | Tok::Backslash => true,
        _ => false,
    }
}

/// The names of `VIEWS` that are members or cases of the program's types.
fn own(tokens: &[Token]) -> Vec<&'static str> {
    let mut found = Vec::new();
    // Whether the braces around a token are those of a type.
    let mut types = vec![false];
    let mut is_type = false;
    for (i, t) in tokens.iter().enumerate() {
        let inside = types.last() == Some(&true);
        match &t.tok {
            Tok::Struct | Tok::Enum => is_type = true,
            Tok::Ident(n) if ["class", "extension", "protocol", "actor"].contains(&n.as_str()) => is_type = true,
            Tok::LBrace => types.push(std::mem::take(&mut is_type)),
            Tok::RBrace if types.len() > 1 => {
                types.pop();
            }
            Tok::Let | Tok::Var | Tok::Case | Tok::Comma if inside => {
                let name = word(tokens.get(i + 1));
                found.extend(VIEWS.iter().map(|v| v.0).filter(|n| *n == name));
            }
            _ => {}
        }
    }
    found
}

/// The names that `tokens` declare as strings: `name: String`, `name = "..."`.
fn strings(tokens: &[Token]) -> Vec<String> {
    let text = |t: &Token| matches!(word(Some(t)), "String" | "Substring" | "StringProtocol");
    let declares = |w: &[Token]| match w[1].tok {
        Tok::Colon => text(&w[2]) || word(Some(&w[2])) == "inout" && text(&w[3]),
        Tok::Assign => matches!(w[2].tok, Tok::Str(_)),
        _ => false,
    };
    tokens.windows(4).filter(|w| declares(w)).map(|w| word(Some(&w[0])).to_string()).filter(|n| !n.is_empty()).collect()
}

struct Names {
    /// Those of `VIEWS` that are members of the program's types, too. They
    /// ask for a view only where the name before them is one of `strings`.
    own: Vec<&'static str>,
    strings: Vec<String>,
    /// Whether the program names the type of `s.unicodeScalars`.
    typed: bool,
}

/// Replaces them in `tokens`.
pub fn expand(tokens: &mut Vec<Token>) {
    let own = own(tokens);
    let names = Names {
        strings: if own.is_empty() { Vec::new() } else { strings(tokens) },
        own,
        typed: tokens.iter().any(|t| word(Some(t)) == "UnicodeScalarView"),
    };
    views(tokens, &names);
}

fn views(tokens: &mut Vec<Token>, names: &Names) {
    let mut i = 0;
    while i < tokens.len() {
        if let Tok::Str(parts) = &mut tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    views(inner, names);
                }
            }
        }
        if i > 0 && tokens[i].tok == Tok::Dot {
            let name = word(tokens.get(i + 1)).to_string();
            let before = &tokens[i - 1];
            if let Some((_, view)) = VIEWS.iter().find(|(n, _)| *n == name)
                && is_value(before)
                && (!names.own.contains(&name.as_str())
                    || matches!(before.tok, Tok::Str(_))
                    || names.strings.iter().any(|s| s == word(Some(before))))
                && !can_be_array(tokens, i, names.typed && name == "unicodeScalars")
            {
                tokens[i + 1].tok = Tok::Ident((*view).into());
            }
            if let Some((_, _, view)) = TYPES.iter().find(|(t, n, _)| *n == name && *t == word(Some(&tokens[i - 1])))
                && (i == 1 || tokens[i - 2].tok != Tok::Dot)
            {
                let end = tokens[i + 1].span.end;
                tokens[i - 1].tok = Tok::Ident((*view).into());
                tokens[i - 1].span.end = end;
                tokens.drain(i..i + 2);
                continue;
            }
        }
        i += 1;
    }
}
