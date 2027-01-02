//! Protocols declared in types (`struct Table { protocol Delegate {} }`).
//! Before parsing they move out of the type, under a name as a local type
//! has (see `local_types`), which takes the place of the names that mean
//! them.

use std::collections::{HashMap, HashSet};

use crate::diag::{Diagnostic, Result};
use crate::lexer::{Tok, Token};
use crate::local_types::LOCAL;
use crate::modules::MARK;

/// The protocols, and their names from now on.
type Found = HashMap<String, String>;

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
    if !(0..tokens.len()).any(|i| is_protocol(tokens, i)) {
        return Ok(());
    }
    let mut found = Found::new();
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
    name(tokens, &found);
    hoist(tokens, &found);
    Ok(())
}

/// Gives the protocols in `found` their new names.
fn name(tokens: &mut Vec<Token>, found: &Found) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut scopes = Scopes::default();
    let mut i = 0;
    while i < tokens.len() {
        scopes.see(tokens, i);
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
        one.tok = Tok::Ident(whole);
        out.push(one);
        i = last + 1;
    }
    *tokens = out;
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

/// Moves them behind the type that they are in.
fn hoist(tokens: &mut Vec<Token>, found: &Found) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut moved: Vec<Token> = Vec::new();
    let new: HashSet<&String> = found.values().collect();
    let mut depth = 0;
    let mut i = 0;
    while i < tokens.len() {
        let nested = is_protocol(tokens, i) && matches!(&tokens[i + 1].tok, Tok::Ident(n) if new.contains(n));
        let open = (i..tokens.len()).find(|k| nested && tokens[*k].tok == Tok::LBrace);
        if let Some(open) = open {
            let end = crate::wrappers::close(tokens, open);
            let mut from = out.len();
            while from > 0 && is_level(&out[from - 1]) {
                from -= 1;
            }
            let first = moved.len();
            moved.extend(out.drain(from..));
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
