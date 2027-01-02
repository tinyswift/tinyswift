//! Protocols declared in types (`struct Table { protocol Delegate {} }`).
//! Before parsing they move out of the type, under a name as a local type
//! has (see `local_types`), which takes the place of the names that mean
//! them. So do the types declared in extensions of `Array`, `Dictionary`,
//! `Optional` and `Set`, with the parameters of those if they use them.

use std::collections::{HashMap, HashSet};

use crate::diag::{Diagnostic, Result};
use crate::lexer::{Tok, Token};
use crate::local_types::LOCAL;
use crate::modules::MARK;

/// The protocols, and their names from now on.
type Found = HashMap<String, String>;

/// What the library's generic types call their parameters, and how they
/// declare them.
fn parameters(of: &str) -> Option<(&'static [&'static str], &'static [&'static str])> {
    match of {
        "Array" => Some((&["Element"], &["Element"])),
        "Set" => Some((&["Element"], &["Element", ":", "Hashable"])),
        "Dictionary" => Some((&["Key", "Value"], &["Key", ":", "Hashable", ",", "Value"])),
        "Optional" => Some((&["Wrapped"], &["Wrapped"])),
        _ => None,
    }
}

/// A type declared in an extension of one of those.
struct Inner {
    name: String,
    of: String,
    /// The requirements of the extension.
    requires: Vec<Token>,
    from: usize,
    to: usize,
    generic: bool,
}

/// Whether a type is declared at `i`.
fn is_type(tokens: &[Token], i: usize) -> bool {
    let keyword = match &tokens[i].tok {
        Tok::Struct | Tok::Enum => true,
        Tok::Ident(w) => w == "class",
        _ => false,
    };
    keyword && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_)))
}

/// The types declared in extensions of the library's generic types.
fn inner_types(tokens: &[Token]) -> Vec<Inner> {
    let mut all = Vec::new();
    for i in 0..tokens.len() {
        if !matches!(&tokens[i].tok, Tok::Ident(w) if w == "extension") {
            continue;
        }
        let Some(Tok::Ident(of)) = tokens.get(i + 1).map(|t| &t.tok) else { continue };
        if parameters(of).is_none() || tokens.get(i + 2).is_some_and(|t| t.tok == Tok::Dot) {
            continue;
        }
        let Some(open) = (i..tokens.len()).find(|k| tokens[*k].tok == Tok::LBrace) else { continue };
        let wanted = (i..open).find(|k| tokens[*k].tok == Tok::Where).map_or(&[][..], |k| &tokens[k..open]);
        let same = wanted.iter().any(|t| t.tok == Tok::EqEq);
        let requires = if same { Vec::new() } else { wanted.to_vec() };
        let end = crate::wrappers::close(tokens, open);
        let mut k = open + 1;
        while k < end {
            let starts = (k..end).find(|n| tokens[*n].tok == Tok::LBrace);
            if is_type(tokens, k)
                && let Some(starts) = starts
                && let Tok::Ident(name) = &tokens[k + 1].tok
            {
                let to = crate::wrappers::close(tokens, starts);
                let (name, of, requires) = (name.clone(), of.clone(), requires.clone());
                all.push(Inner { name, of, requires, from: k, to, generic: false });
                k = to;
            } else if tokens[k].tok == Tok::LBrace {
                k = crate::wrappers::close(tokens, k);
            }
            k += 1;
        }
    }
    // Those that name a parameter, or another one that does.
    loop {
        let names = |x: &Inner, n: &str| {
            parameters(&x.of).is_some_and(|(p, _)| p.contains(&n))
                || all.iter().any(|y: &Inner| y.generic && y.of == x.of && y.name == n)
        };
        let uses = |x: &Inner| tokens[x.from..=x.to].iter().any(|t| matches!(&t.tok, Tok::Ident(n) if names(x, n)));
        let Some(k) = all.iter().position(|x| !x.generic && uses(x)) else { return all };
        all[k].generic = true;
    }
}

/// The type that each open brace is of, or nothing.
#[derive(Default)]
pub(crate) struct Scopes {
    open: Vec<String>,
    next: String,
    /// Whether one of the types around has parameters.
    generic: HashSet<String>,
}

impl Scopes {
    pub(crate) fn around(&self) -> &str {
        self.open.last().map_or("", |s| s)
    }

    pub(crate) fn is_generic(&self, name: &str) -> bool {
        self.generic.contains(name)
    }

    pub(crate) fn see(&mut self, tokens: &[Token], i: usize) {
        let extends = match &tokens[i].tok {
            Tok::LBrace => return self.open.push(std::mem::take(&mut self.next)),
            Tok::RBrace => return drop(self.open.pop()),
            Tok::Struct | Tok::Enum => false,
            Tok::Ident(w) if matches!(w.as_str(), "class" | "actor" | "protocol") => false,
            Tok::Ident(w) if w == "extension" => true,
            _ => return,
        };
        let Some(Tok::Ident(name)) = tokens.get(i + 1).map(|t| &t.tok) else { return };
        if extends {
            self.next = chain(tokens, i + 1).join(".");
            return;
        }
        let around = self.around();
        let full = if around.is_empty() { name.clone() } else { format!("{around}.{name}") };
        let starts = tokens.get(i + 2).is_some_and(|t| t.tok == Tok::Lt);
        if starts || self.generic.contains(around) {
            self.generic.insert(full.clone());
        }
        self.next = full;
    }
}

/// The names of `a.b.c` at `from`.
pub(crate) fn chain(tokens: &[Token], from: usize) -> Vec<String> {
    let mut names = Vec::new();
    let mut i = from;
    while let Some(Tok::Ident(n)) = tokens.get(i).map(|t| &t.tok) {
        names.push(n.clone());
        if tokens.get(i + 1).is_none_or(|t| t.tok != Tok::Dot) {
            break;
        }
        i += 2;
    }
    names
}

fn is_protocol(tokens: &[Token], i: usize) -> bool {
    matches!(&tokens[i].tok, Tok::Ident(w) if w == "protocol")
        && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_)))
        && (i == 0 || tokens[i - 1].tok != Tok::Dot)
}

pub fn expand(tokens: &mut Vec<Token>) -> Result<()> {
    let inner = inner_types(tokens);
    if inner.is_empty() && !(0..tokens.len()).any(|i| is_protocol(tokens, i)) {
        return Ok(());
    }
    let mut found = Found::new();
    let mut generic = HashMap::new();
    for x in inner {
        let real = format!("{}{MARK}{LOCAL}{}", x.name, tokens[x.from + 1].span.start);
        found.insert(format!("{}.{}", x.of, x.name), real.clone());
        if x.generic {
            generic.insert(real, x);
        }
    }
    let mut scopes = Scopes::default();
    for i in 0..tokens.len() {
        let around = scopes.around();
        if is_protocol(tokens, i) && !around.is_empty() {
            let Tok::Ident(name) = &tokens[i + 1].tok else { continue };
            if scopes.generic.contains(around) {
                let message = format!("protocol '{name}' cannot be nested in a generic context");
                return Err(Diagnostic::error(tokens[i + 1].span, message));
            }
            let real = format!("{name}{MARK}{LOCAL}{}", tokens[i + 1].span.start);
            found.insert(format!("{around}.{name}"), real);
        }
        scopes.see(tokens, i);
    }
    if found.is_empty() {
        return Ok(());
    }
    name(tokens, &found, &generic);
    hoist(tokens, &found);
    Ok(())
}

/// Gives the protocols in `found` their new names.
fn name(tokens: &mut Vec<Token>, found: &Found, generic: &HashMap<String, Inner>) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut scopes = Scopes::default();
    // Requirements for the next type.
    let mut requires: Vec<Token> = Vec::new();
    let mut i = 0;
    while i < tokens.len() {
        scopes.see(tokens, i);
        if tokens[i].tok == Tok::LBrace && !requires.is_empty() {
            if out.iter().rev().take_while(|t| !is_keyword(t)).any(|t| t.tok == Tok::Where) {
                requires[0].tok = Tok::Comma;
            }
            out.append(&mut requires);
        }
        let before = out.last().map(|t| &t.tok);
        let declares = matches!(before, Some(Tok::Dot | Tok::Func | Tok::Let | Tok::Var | Tok::Case));
        let names = if declares { Vec::new() } else { chain(tokens, i) };
        let label =
            matches!(before, Some(Tok::LParen | Tok::Comma)) && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Colon);
        let whole = if label { None } else { meant(&names, &scopes, found) };
        let Some((whole, parts)) = whole else {
            out.push(tokens[i].clone());
            i += 1;
            continue;
        };
        let last = i + 2 * parts - 2;
        let mut one = tokens[i].clone();
        one.span = one.span.to(tokens[last].span);
        let (declares, extends) = (out.last().is_some_and(is_keyword), before_is(&out, "extension"));
        let taken = generic.get(&whole).filter(|x| {
            let inside = scopes.open.iter().any(|s| *s == x.of || s.starts_with(&format!("{}.", x.of)));
            !extends && (declares || inside)
        });
        one.tok = Tok::Ident(whole);
        out.push(one.clone());
        i = last + 1;
        let Some(x) = taken else { continue };
        // `Chunk` is `Chunk<Element>`, and `Chunk<Int>` has both.
        let (names, declared) = parameters(&x.of).expect("a generic type");
        let token = |tok: Tok| Token { tok, newline_before: false, space_before: false, ..one.clone() };
        let word = |w: &str| match w {
            ":" => token(Tok::Colon),
            "," => token(Tok::Comma),
            _ => token(Tok::Ident(w.into())),
        };
        out.push(token(Tok::Lt));
        if declares {
            out.extend(declared.iter().map(|w| word(w)));
            requires.clone_from(&x.requires);
        } else {
            let all = names.join(" , ");
            out.extend(all.split(' ').map(word));
        }
        if tokens.get(i).is_some_and(|t| t.tok == Tok::Lt) {
            out.push(token(Tok::Comma));
            i += 1;
        } else {
            out.push(token(Tok::Gt));
        }
    }
    *tokens = out;
}

fn is_keyword(t: &Token) -> bool {
    matches!(t.tok, Tok::Struct | Tok::Enum) || matches!(&t.tok, Tok::Ident(w) if w == "class")
}

fn before_is(out: &[Token], word: &str) -> bool {
    matches!(out.last().map(|t| &t.tok), Some(Tok::Ident(w)) if w == word)
}

/// The protocol that the start of `names` means, and how many of them that
/// takes.
fn meant(names: &[String], scopes: &Scopes, found: &Found) -> Option<(String, usize)> {
    for count in (1..=names.len()).rev() {
        let asked = names[..count].join(".");
        if let Some(real) = found.get(&asked) {
            return Some((real.clone(), count));
        }
        for around in scopes.open.iter().rev().chain([&scopes.next]).filter(|s| !s.is_empty()) {
            // (`Outer.Inner` sees what is in `Outer`, too.)
            let mut from = around.as_str();
            loop {
                if let Some(real) = found.get(&format!("{from}.{asked}")) {
                    return Some((real.clone(), count));
                }
                let Some(dot) = from.rfind('.') else { break };
                from = &from[..dot];
            }
        }
    }
    None
}

pub(crate) fn is_level(t: &Token) -> bool {
    matches!(&t.tok, Tok::Ident(n) if matches!(n.as_str(), "private" | "fileprivate" | "internal" | "package" | "public"))
}

/// `indirect` and `final`.
fn is_kind(t: &Token) -> bool {
    matches!(&t.tok, Tok::Ident(n) if matches!(n.as_str(), "indirect" | "final"))
}

/// Moves them behind the type that they are in.
fn hoist(tokens: &mut Vec<Token>, found: &Found) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut moved: Vec<Token> = Vec::new();
    let new: HashSet<&String> = found.values().collect();
    let mut depth = 0;
    let mut i = 0;
    while i < tokens.len() {
        let nested = (is_protocol(tokens, i) || is_type(tokens, i))
            && matches!(&tokens[i + 1].tok, Tok::Ident(n) if new.contains(n));
        let open = (i..tokens.len()).find(|k| nested && tokens[*k].tok == Tok::LBrace);
        if let Some(open) = open {
            let end = crate::wrappers::close(tokens, open);
            let mut from = out.len();
            while from > 0 && (is_level(&out[from - 1]) || is_kind(&out[from - 1])) {
                from -= 1;
            }
            let first = moved.len();
            moved.extend(out.drain(from..).map(|mut t| {
                // (Its members are used in it, which is outside from now on.)
                if matches!(&t.tok, Tok::Ident(n) if n == "private") {
                    t.tok = Tok::Ident("fileprivate".into());
                }
                t
            }));
            moved.extend(tokens[i..=end].iter().cloned());
            moved[first].newline_before = true;
            i = end + 1;
            continue;
        }
        match tokens[i].tok {
            Tok::LBrace => depth += 1,
            Tok::RBrace => depth -= 1,
            _ => {}
        }
        out.push(tokens[i].clone());
        if depth == 0 && tokens[i].tok == Tok::RBrace {
            out.append(&mut moved);
        }
        i += 1;
    }
    *tokens = out;
}
