//! Generic functions in other functions that use the variables around them.
//! `local_types` moves such a function to the top level; here it gets what
//! it uses as parameters, before its own, and its calls pass them:
//!
//! ```swift
//! func open<S: Shape>(_ s: S) { out.append(s.name + end) }
//! open(x)
//! // open<__Of_end, __Of_out, S: Shape>(_ end: __Of_end, _ out: inout __Of_out, _ s: S)
//! // open(end, &out, x)
//! ```

use std::collections::{BTreeSet, HashSet};

use crate::ast::LocalType;
use crate::diag::Span;
use crate::lexer::{StrPart, Tok, Token};

/// Such a function.
#[derive(Default)]
pub struct Moved {
    /// Its place in the list of local types.
    pub local: usize,
    /// Its name from now on.
    pub real: String,
    /// The variables around it that can change.
    pub vars: HashSet<String>,
    /// What its own code declares, and whether that is complete.
    pub own: HashSet<String>,
    pub closed: bool,
    /// The type whose method it is in, and that one's members.
    pub owner: Option<String>,
    pub members: HashSet<String>,
}

/// The name of `self` in such a function.
const OWNER: &str = "__owner";
/// What the names of the types of these parameters start with.
pub const TYPE: &str = "__Of_";

/// Gives the functions what they use, as far as that is possible; what is
/// left in `names` of `locals` is reported where it is used.
pub fn pass(tokens: &mut Vec<Token>, locals: &mut [LocalType], moved: &[Moved]) {
    let mut uses: Vec<BTreeSet<String>> = Vec::new();
    for m in moved {
        let twice = moved.iter().filter(|o| o.real == m.real).count() > 1;
        let mut found = BTreeSet::new();
        if !twice && !is_value(tokens, &m.real) {
            let names = &locals[m.local].names;
            let code = body(tokens, &locals[m.local]);
            let own = parameters(code);
            let usable = |n: &str| {
                names.iter().any(|x| x.0 == n && !x.1) && !names.iter().any(|x| x.0 == n && x.1) && !own.contains(&n)
            };
            used(code, &usable, &mut found);
            // (`items` is `self.items`.)
            let mut implied = BTreeSet::new();
            let member = |n: &str| m.members.contains(n) && !own.contains(&n) && !names.iter().any(|x| x.0 == n);
            used(code, &member, &mut implied);
            if !implied.is_empty() && names.iter().any(|x| x.0 == "self") {
                found.insert("self".to_string());
            }
        }
        uses.push(found);
    }
    // What the ones that they call need, they need too.
    loop {
        let mut more = false;
        for i in 0..moved.len() {
            for j in 0..moved.len() {
                let calls = i != j && !uses[j].is_subset(&uses[i]) && {
                    let mut found = BTreeSet::new();
                    used(body(tokens, &locals[moved[i].local]), &|n| n == moved[j].real, &mut found);
                    !found.is_empty()
                };
                if calls {
                    let theirs = uses[j].clone();
                    uses[i].extend(theirs);
                    more = true;
                }
            }
        }
        if !more {
            break;
        }
    }
    // `self.items` for `items`.
    for (m, _) in moved.iter().zip(&uses).filter(|(m, u)| u.contains("self") && !m.members.is_empty()) {
        let l = &locals[m.local];
        let names: HashSet<&str> = l.names.iter().map(|n| n.0.as_str()).collect();
        let implied = |t: &Token, n: &str| {
            l.body.start <= t.span.start && t.span.start < l.body.end && m.members.contains(n) && !names.contains(n)
        };
        *tokens = with_self(std::mem::take(tokens), &implied);
    }
    // Where `self` has another name.
    let owners: Vec<Span> =
        moved.iter().zip(&uses).filter(|(_, u)| u.contains("self")).map(|(m, _)| locals[m.local].body).collect();
    let owned = |at: Span| owners.iter().any(|o| o.start <= at.start && at.start < o.end);
    if !owners.is_empty() {
        rename_self(tokens, &owned);
    }
    for (m, uses) in moved.iter().zip(&uses).filter(|(_, u)| !u.is_empty()) {
        locals[m.local].names.retain(|n| !uses.contains(&n.0));
        *tokens = rewritten(std::mem::take(tokens), m, uses, &owned);
    }
}

fn body<'a>(tokens: &'a [Token], l: &LocalType) -> &'a [Token] {
    let from = tokens.partition_point(|t| t.span.start < l.body.start);
    let to = tokens.partition_point(|t| t.span.start < l.body.end);
    &tokens[from..to]
}

/// The names of the parameters of the function that `code` declares.
fn parameters(code: &[Token]) -> Vec<&str> {
    let Some(open) = code.iter().position(|t| t.tok == Tok::LParen) else { return Vec::new() };
    let close = crate::wrappers::close(code, open).max(open + 1);
    let lists = crate::wrappers::split(&code[open + 1..close]);
    let name = |list: &&[Token]| list.iter().position(|t| t.tok == Tok::Colon).filter(|k| *k > 0).map(|k| k - 1);
    let named = lists.into_iter().filter_map(|list| match &list[name(&list)?].tok {
        Tok::Ident(n) => Some(n.as_str()),
        _ => None,
    });
    named.collect()
}

fn is_name(tokens: &[Token], i: usize) -> Option<&str> {
    let n = match &tokens[i].tok {
        Tok::Ident(n) => n,
        Tok::SelfKw => "self",
        _ => return None,
    };
    let member = i > 0 && tokens[i - 1].tok == Tok::Dot;
    let label = i > 0
        && matches!(tokens[i - 1].tok, Tok::LParen | Tok::Comma)
        && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Colon);
    (!member && !label).then_some(n)
}

/// The names in `tokens` that are `wanted`.
fn used(tokens: &[Token], wanted: &dyn Fn(&str) -> bool, found: &mut BTreeSet<String>) {
    for i in 0..tokens.len() {
        if let Some(n) = is_name(tokens, i).filter(|n| wanted(n)) {
            found.insert(n.to_string());
        }
        if let Tok::Str(parts) = &tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    used(inner, wanted, found);
                }
            }
        }
    }
}

/// Whether the function `real` is used other than by calling it.
fn is_value(tokens: &[Token], real: &str) -> bool {
    (0..tokens.len()).any(|i| match &tokens[i].tok {
        Tok::Ident(n) if n == real => !tokens.get(i + 1).is_some_and(|t| {
            t.tok == Tok::LParen || t.tok == Tok::LBrace || t.tok == Tok::Lt && i > 0 && tokens[i - 1].tok == Tok::Func
        }),
        Tok::Str(parts) => parts.iter().any(|p| matches!(p, StrPart::Interp(inner) if is_value(inner, real))),
        _ => false,
    })
}

/// `tokens` with `self.` before the names that are `implied`.
fn with_self(tokens: Vec<Token>, implied: &dyn Fn(&Token, &str) -> bool) -> Vec<Token> {
    let wanted: Vec<bool> =
        (0..tokens.len()).map(|i| is_name(&tokens, i).is_some_and(|n| implied(&tokens[i], n))).collect();
    let mut out = Vec::with_capacity(tokens.len());
    for (mut t, wanted) in tokens.into_iter().zip(wanted) {
        if let Tok::Str(parts) = &mut t.tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    *inner = with_self(std::mem::take(inner), implied);
                }
            }
        }
        if wanted {
            out.push(Token { tok: Tok::SelfKw, ..t.clone() });
            out.push(Token { tok: Tok::Dot, newline_before: false, space_before: false, ..t.clone() });
            (t.newline_before, t.space_before) = (false, false);
        }
        out.push(t);
    }
    out
}

fn rename_self(tokens: &mut [Token], owned: &dyn Fn(Span) -> bool) {
    for i in 0..tokens.len() {
        if is_name(tokens, i) == Some("self") && owned(tokens[i].span) {
            tokens[i].tok = Tok::Ident(OWNER.to_string());
        }
        if let Tok::Str(parts) = &mut tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    rename_self(inner, owned);
                }
            }
        }
    }
}

/// `tokens` with the parameters of the function `m` and the arguments of
/// its calls.
fn rewritten(tokens: Vec<Token>, m: &Moved, uses: &BTreeSet<String>, owned: &dyn Fn(Span) -> bool) -> Vec<Token> {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut all = tokens.into_iter().peekable();
    while let Some(mut t) = all.next() {
        if let Tok::Str(parts) = &mut t.tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    *inner = rewritten(std::mem::take(inner), m, uses, owned);
                }
            }
        }
        let called = matches!(&t.tok, Tok::Ident(n) if *n == m.real);
        let declared = called && out.last().is_some_and(|t| t.tok == Tok::Func);
        let at = t.span;
        out.push(t);
        if !called {
            continue;
        }
        let new = |tok: Tok| Token { tok, span: at, newline_before: false, space_before: false };
        let ident = |n: &str| match n {
            "self" => new(if owned(at) { Tok::Ident(OWNER.to_string()) } else { Tok::SelfKw }),
            _ => new(Tok::Ident(n.to_string())),
        };
        if !declared {
            let mut args = Vec::new();
            for n in uses {
                if !args.is_empty() {
                    args.push(new(Tok::Comma));
                }
                if m.vars.contains(n) {
                    args.push(Token { space_before: true, ..new(Tok::Amp) });
                }
                args.push(ident(n));
            }
            if all.peek().is_some_and(|t| t.tok == Tok::LParen) {
                out.extend(all.next());
                out.extend(args);
                if all.peek().is_some_and(|t| t.tok != Tok::RParen) {
                    out.push(new(Tok::Comma));
                }
            } else {
                out.push(new(Tok::LParen));
                out.extend(args);
                out.push(new(Tok::RParen));
            }
            continue;
        }
        // `<S: Shape`, `>`
        let types = uses.iter().map(|n| format!("{TYPE}{n}"));
        if all.peek().is_some_and(|t| t.tok == Tok::Lt) {
            out.extend(all.next());
            for t in types {
                out.extend([ident(&t), new(Tok::Comma)]);
            }
            let mut depth = 1;
            while depth > 0
                && let Some(t) = all.next()
            {
                depth += (t.tok == Tok::Lt) as i32 - (t.tok == Tok::Gt) as i32;
                out.push(t);
            }
        } else {
            out.push(new(Tok::Lt));
            for (i, t) in types.enumerate() {
                if i > 0 {
                    out.push(new(Tok::Comma));
                }
                out.push(ident(&t));
            }
            out.push(new(Tok::Gt));
        }
        out.extend(all.next());
        for (i, n) in uses.iter().enumerate() {
            if i > 0 {
                out.push(new(Tok::Comma));
            }
            out.extend([new(Tok::Underscore), ident(n), new(Tok::Colon)]);
            if m.vars.contains(n) {
                out.push(ident("inout"));
            }
            out.push(ident(&format!("{TYPE}{n}")));
        }
        if all.peek().is_some_and(|t| t.tok != Tok::RParen) {
            out.push(new(Tok::Comma));
        }
    }
    out
}
