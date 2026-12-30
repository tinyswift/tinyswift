//! Parameter packs: `func f<each T>(_ x: repeat each T)`.
//!
//! Before parsing, such a function is replaced by one with ordinary type
//! parameters for each number of arguments that some call gives: `f(1, "a")`
//! asks for `func f<T0, T1>(_ x0: T0, _ x1: T1)`. In it, `repeat g(each x)` is
//! `g(x0), g(x1)` in a list, and statements after each other elsewhere. A type
//! is replaced likewise, with its extensions: `G<Int, Bool>` asks for
//! `struct G2<T0, T1>`. What this makes can ask for more. The copies keep the
//! places of the tokens; the numbers in their names are not shown in messages.

use crate::ast::BinOp;
use crate::diag::{Diagnostic, Result};
use crate::lexer::{StrPart, Tok, Token};
use crate::modules::MARK;
use crate::unavailable::{closed, declaration};
use std::collections::{HashMap, HashSet};

/// More copies than this are taken for a function that never stops.
const MOST: usize = 1000;
/// The number of elements to check what nothing uses with.
const UNCALLED: usize = 2;

/// Before the number of elements in the name of a pack of the type around.
const OUTER: &str = "0p";

const MODIFIERS: [&str; 15] = [
    "static",
    "class",
    "public",
    "internal",
    "private",
    "fileprivate",
    "package",
    "open",
    "final",
    "nonisolated",
    "override",
    "required",
    "convenience",
    "isolated",
    "nonmutating",
];

struct Param {
    label: Option<String>,
    /// The packs in its type, if that is `repeat ...`.
    packs: Vec<usize>,
    /// The pack in its type, if that is `(repeat ...)`.
    tuple: Option<usize>,
}

#[derive(Clone, Copy, PartialEq)]
enum Kind {
    /// A function, an initializer or a subscript.
    Function,
    /// A type or an alias.
    Type,
    /// An extension of such a type.
    Extension,
}

/// What has packs.
struct Decl {
    kind: Kind,
    /// Its tokens, from the modifiers to the end of the body.
    from: usize,
    to: usize,
    /// `init` for an initializer, which is called by the name of `owner`.
    name: String,
    name_at: usize,
    owner: String,
    /// The brackets around its type parameters and parameters.
    generics: (usize, usize),
    params: (usize, usize),
    packs: Vec<String>,
    /// The type parameters that are no packs.
    others: usize,
    takes: Vec<Param>,
    /// What the initializers of a type take.
    inits: Vec<Vec<Param>>,
}

/// Where it was declared, in which type, and the numbers of elements.
type Made = HashSet<(usize, String, Vec<usize>)>;

/// What the names after `each` stand for in a function.
#[derive(Clone, Default)]
struct Names {
    /// The number of elements of each pack.
    counts: Vec<usize>,
    packs: Vec<String>,
    /// For each, the first pack that must have as many elements.
    shapes: Vec<usize>,
    /// Parameters, by a pack whose elements they have.
    values: HashMap<String, usize>,
    /// Tuples of a pack's elements, likewise.
    tuples: HashMap<String, usize>,
    /// Those of functions inside, which are for later.
    foreign: HashSet<String>,
}

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(tokens: &[Token], i: usize, tok: &Tok) -> bool {
    tokens.get(i).is_some_and(|t| t.tok == *tok)
}

/// The tokens between `from` and `to`, as far as there are any.
fn slice(tokens: &[Token], from: usize, to: usize) -> &[Token] {
    let to = to.min(tokens.len());
    &tokens[from.min(to)..to]
}

/// The pack of a type around that `name` means, and its number of elements.
fn outer(name: &str) -> Option<(&str, usize)> {
    let (name, count) = name.split_once(MARK)?;
    Some((name, count.strip_prefix(OUTER)?.parse().ok()?))
}

/// Whether `tokens` have a tuple of the elements of one of `packs`.
fn each_types(tokens: &[Token], packs: &[String]) -> bool {
    tokens.windows(2).any(|w| word(w.first()) == "each" && packs.iter().any(|p| p == word(w.get(1))))
}

/// Whether a pack expansion, and not a loop, starts at token `i`.
fn expands(tokens: &[Token], i: usize) -> bool {
    is(tokens, i, &Tok::Repeat) && !is(tokens, i + 1, &Tok::LBrace)
}

/// Whether the `<` at token `i` starts type arguments or parameters.
fn opens_types(tokens: &[Token], i: usize) -> bool {
    tokens[i].tok == Tok::Lt && !tokens[i].space_before && i > 0 && !tokens.get(i + 1).is_some_and(|t| t.space_before)
}

/// The token after the element of a list that starts at `i`.
fn element(tokens: &[Token], mut i: usize) -> usize {
    let mut angles = 0;
    while let Some(t) = tokens.get(i) {
        match t.tok {
            Tok::LParen | Tok::LBracket | Tok::LBrace => {
                i = closed(tokens, i);
                continue;
            }
            Tok::Lt if opens_types(tokens, i) => angles += 1,
            Tok::Gt if angles > 0 => angles -= 1,
            Tok::Gt if !t.space_before => break,
            Tok::Comma if angles == 0 => break,
            Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::Eof => break,
            _ => {}
        }
        i += 1;
    }
    i
}

/// The elements of the list between the brackets at `(from, to)`.
fn elements(tokens: &[Token], (from, to): (usize, usize)) -> Vec<(usize, usize)> {
    let mut out = Vec::new();
    let mut i = from + 1;
    while i < to {
        let end = element(tokens, i).clamp(i, to);
        out.push((i, end));
        i = end + 1;
    }
    out
}

/// The `>` for the `<` at token `i`.
fn closing_angle(tokens: &[Token], mut i: usize) -> Option<usize> {
    let mut depth = 0;
    while let Some(t) = tokens.get(i) {
        match t.tok {
            Tok::Lt => depth += 1,
            Tok::Gt => depth -= 1,
            Tok::LBrace | Tok::RBrace | Tok::Eof => return None,
            _ => {}
        }
        if depth == 0 {
            return Some(i);
        }
        i += 1;
    }
    None
}

/// Makes two of the `>>` at the end of type arguments.
fn split_ends(tokens: &mut Vec<Token>) {
    let mut open = 0;
    let mut i = 0;
    while i < tokens.len() {
        if let Tok::Str(parts) = &mut tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    split_ends(inner);
                }
            }
        }
        match tokens[i].tok {
            Tok::Lt if opens_types(tokens, i) => open += 1,
            Tok::Gt if open > 0 => open -= 1,
            Tok::LBrace | Tok::RBrace | Tok::Semi | Tok::Assign => open = 0,
            Tok::Op(BinOp::Shr) if open > 1 && !tokens[i].space_before => {
                open -= 2;
                let second = Token { newline_before: false, space_before: false, ..like(&tokens[i], Tok::Gt) };
                tokens[i].tok = Tok::Gt;
                tokens.insert(i + 1, second);
                i += 1;
            }
            _ => {}
        }
        i += 1;
    }
}

/// The names after `each` in `tokens`, but for those in an expansion inside.
fn each_names(tokens: &[Token]) -> Vec<String> {
    let mut out = Vec::new();
    let mut i = 0;
    while i < tokens.len() {
        if expands(tokens, i) {
            i = element(tokens, i);
            continue;
        }
        if word(tokens.get(i)) == "each" {
            out.push(word(tokens.get(i + 1)).to_string());
        }
        if let Tok::Str(parts) = &tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    out.append(&mut each_names(inner));
                }
            }
        }
        i += 1;
    }
    out
}

/// The bracket before the parameters of the function that token `i` declares.
fn parameters_of(tokens: &[Token], i: usize) -> Option<usize> {
    let mut at = match &tokens[i].tok {
        Tok::Func => i + 2,
        Tok::Init if i == 0 || tokens[i - 1].tok != Tok::Dot => i + 1 + usize::from(is(tokens, i + 1, &Tok::Question)),
        Tok::Ident(n) if n == "subscript" => i + 1,
        _ => return None,
    };
    if is(tokens, at, &Tok::Lt) {
        at = closing_angle(tokens, at)? + 1;
    }
    is(tokens, at, &Tok::LParen).then_some(at)
}

/// The parameters in the list between the brackets at `params`.
fn takes(tokens: &[Token], params: (usize, usize), packs: &[String]) -> Vec<Param> {
    let list = elements(tokens, params);
    list.iter().map(|&(from, to)| take(tokens, from, to, packs)).collect()
}

fn take(tokens: &[Token], from: usize, to: usize, packs: &[String]) -> Param {
    let label = match word(tokens.get(from)) {
        "" => None,
        n => Some(n.to_string()),
    };
    let colon = (from..to).find(|&k| tokens[k].tok == Tok::Colon).unwrap_or(from);
    let named = |from: usize, to: usize| -> Vec<usize> {
        if !expands(tokens, from) {
            return Vec::new();
        }
        let named = each_names(slice(tokens, from + 1, to));
        named.iter().filter_map(|n| packs.iter().position(|p| p == n)).collect()
    };
    let is_tuple =
        is(tokens, colon + 1, &Tok::LParen) && closed(tokens, colon + 1) == to && element(tokens, colon + 2) + 1 == to;
    let tuple = if is_tuple { named(colon + 2, to - 1).first().copied() } else { None };
    Param { label, packs: named(colon + 1, to), tuple }
}

/// What the initializers of the type with the body at `(open, end)` take.
fn inits(tokens: &[Token], open: usize, end: usize, packs: &[String]) -> Vec<Vec<Param>> {
    let mut out = Vec::new();
    let mut fields = Vec::new();
    let mut i = open + 1;
    while i < end {
        match tokens[i].tok {
            Tok::Init => {
                let at = i + 1 + usize::from(is(tokens, i + 1, &Tok::Question));
                if is(tokens, at, &Tok::LParen) {
                    out.push(takes(tokens, (at, closed(tokens, at) - 1), packs));
                }
            }
            Tok::Let | Tok::Var if is(tokens, i + 2, &Tok::Colon) => {
                let to =
                    (i + 3..end).find(|&k| tokens[k].newline_before || tokens[k].tok == Tok::Semi).unwrap_or(end - 1);
                if !slice(tokens, i, to).iter().any(|t| matches!(t.tok, Tok::LBrace | Tok::Assign)) {
                    fields.push(take(tokens, i + 1, to, packs));
                }
            }
            Tok::LParen | Tok::LBracket | Tok::LBrace => {
                i = closed(tokens, i);
                continue;
            }
            _ => {}
        }
        i += 1;
    }
    if out.is_empty() {
        out.push(fields);
    }
    out
}

/// What has packs in `tokens`, but for what is inside of such.
fn declarations(tokens: &[Token]) -> Result<Vec<Decl>> {
    let mut out: Vec<Decl> = Vec::new();
    // The types around, with where they end.
    let mut types: Vec<(String, usize)> = Vec::new();
    for i in 0..tokens.len() {
        if out.last().is_some_and(|d| d.to > i) {
            continue;
        }
        while types.last().is_some_and(|t| t.1 <= i) {
            types.pop();
        }
        let before = word(tokens.get(i));
        let mut at = i + 1;
        let (kind, name) = match &tokens[i].tok {
            Tok::Init => {
                at += usize::from(is(tokens, at, &Tok::Question));
                (Kind::Function, "init")
            }
            Tok::Ident(n) if n == "subscript" => (Kind::Function, "subscript"),
            Tok::Func => (Kind::Function, word(tokens.get(at))),
            Tok::Struct | Tok::Enum => (Kind::Type, word(tokens.get(at))),
            Tok::Ident(n) if n == "class" || n == "actor" || n == "typealias" => (Kind::Type, word(tokens.get(at))),
            Tok::Ident(n) if n == "extension" => (Kind::Extension, word(tokens.get(at))),
            _ => continue,
        };
        if name.is_empty() {
            continue;
        }
        let name = name.to_string();
        let name_at = if at == i + 1 && kind == Kind::Function && tokens[i].tok != Tok::Func { i } else { i + 1 };
        if name_at > i {
            at += 1;
        }
        let owner = types.last().map(|t| t.0.clone()).unwrap_or_default();
        let from = modifiers_start(tokens, i);
        let new = Decl {
            kind,
            from,
            to: i,
            name,
            name_at,
            owner,
            generics: (0, 0),
            params: (0, 0),
            packs: Vec::new(),
            others: 0,
            takes: Vec::new(),
            inits: Vec::new(),
        };
        if kind == Kind::Extension {
            // Those of other types are left out later.
            let to = declaration(tokens, i);
            if slice(tokens, i + 1, to).iter().any(|t| matches!(&t.tok, Tok::Ident(n) if n == "each"))
                || !is(tokens, at, &Tok::Lt)
            {
                types.push((new.name.clone(), to));
                out.push(Decl { to: i, ..new });
            }
            continue;
        }
        let end = if is(tokens, at, &Tok::Lt) { closing_angle(tokens, at) } else { None };
        let packs: Vec<String> = end.map_or(Vec::new(), |end| {
            let list = elements(tokens, (at, end));
            let packs = list.iter().filter(|(from, _)| word(tokens.get(*from)) == "each");
            packs.map(|(from, _)| word(tokens.get(from + 1)).to_string()).collect()
        });
        let end = end.unwrap_or(at);
        if packs.is_empty() || kind == Kind::Function && !is(tokens, end + 1, &Tok::LParen) {
            if kind == Kind::Type && before != "typealias" {
                types.push((new.name, declaration(tokens, i)));
            }
            continue;
        }
        if kind == Kind::Type && packs.len() > 1 {
            let message = "generic type cannot declare more than one type pack";
            return Err(Diagnostic::error(tokens[name_at].span, message));
        }
        if tokens[i].tok == Tok::Enum {
            return Err(Diagnostic::error(tokens[name_at].span, "enums cannot declare a type pack"));
        }
        let generics = (at, end);
        let others = elements(tokens, generics).len() - packs.len();
        if kind == Kind::Function {
            let params = (end + 1, closed(tokens, end + 1) - 1);
            if !is(tokens, params.1, &Tok::RParen) {
                // An error for the parser.
                continue;
            }
            let takes = takes(tokens, params, &packs);
            out.push(Decl { to: declaration(tokens, i), generics, params, packs, others, takes, ..new });
            continue;
        }
        let mut to = declaration(tokens, i);
        let mut found = Vec::new();
        if before == "typealias" {
            to = element(tokens, end + 1);
            to = (end + 2..to).find(|&k| tokens[k].newline_before && !is(tokens, k - 1, &Tok::Assign)).unwrap_or(to);
        } else if let Some(open) = (end..to).find(|&k| tokens[k].tok == Tok::LBrace) {
            found = inits(tokens, open, to, &packs);
        }
        out.push(Decl { to, generics, params: (end, end), packs, others, inits: found, ..new });
    }
    let types: HashMap<String, Vec<String>> =
        out.iter().filter(|d| d.kind == Kind::Type).map(|d| (d.name.clone(), d.packs.clone())).collect();
    out.retain(|d| d.kind != Kind::Extension || types.contains_key(&d.name));
    let mut kept: Vec<Decl> = Vec::new();
    for mut d in out {
        if kept.last().is_some_and(|k| k.to > d.from) {
            continue;
        }
        if d.kind == Kind::Extension {
            d.to = declaration(tokens, d.name_at - 1);
            d.packs = types[&d.name].clone();
            d.params = (d.name_at, d.name_at);
        }
        kept.push(d);
    }
    Ok(kept)
}

/// Where the modifiers and attributes before token `i` start.
fn modifiers_start(tokens: &[Token], mut i: usize) -> usize {
    while i > 0 {
        let before = &tokens[i - 1];
        match &before.tok {
            Tok::Mutating => {}
            Tok::Ident(n) if n.starts_with('@') || MODIFIERS.contains(&n.as_str()) => {}
            _ => break,
        }
        i -= 1;
    }
    i
}

fn like(t: &Token, tok: Tok) -> Token {
    Token { tok, ..t.clone() }
}

/// A statement that does nothing: `do {}`.
fn nothing(t: &Token) -> Vec<Token> {
    let part = |tok: Tok, newline_before: bool| Token { newline_before, space_before: true, ..like(t, tok) };
    vec![part(Tok::Ident("do".into()), true), part(Tok::LBrace, false), part(Tok::RBrace, false)]
}

fn numbered(t: &Token, name: &str, k: usize) -> Token {
    like(t, Tok::Ident(format!("{name}{MARK}{k}")))
}

impl Names {
    /// Whether `pattern` is for a function with packs inside.
    fn is_foreign(&self, pattern: &[Token]) -> bool {
        !self.foreign.is_empty() && each_names(pattern).iter().any(|n| self.foreign.contains(n))
    }

    /// `pattern`, for a function inside, with what is known here about the
    /// packs in it.
    fn name_known(&self, pattern: &[Token]) -> Vec<Token> {
        let mut out = pattern.to_vec();
        for i in 1..out.len() {
            if word(out.get(i - 1)) != "each" {
                continue;
            }
            let name = word(out.get(i)).to_string();
            let pack = self.packs.iter().position(|p| *p == name).or_else(|| self.values.get(&name).copied());
            if let Some(p) = pack.filter(|_| !self.foreign.contains(&name)) {
                out[i].tok = Tok::Ident(format!("{name}{MARK}{OUTER}{}", self.counts[p]));
            }
        }
        out
    }

    /// The packs that `named`, names after `each`, are for.
    fn packs_of(&self, named: &[String]) -> Vec<usize> {
        let known = named.iter().filter_map(|n| {
            let pack = self.packs.iter().position(|p| p == n);
            pack.or_else(|| self.values.get(n).copied()).or_else(|| self.tuples.get(n).copied())
        });
        known.collect()
    }

    /// Finds out which packs have as many elements, from the expansions in a
    /// signature.
    fn compare(&mut self, signature: &[Token]) {
        self.shapes = (0..self.packs.len()).collect();
        for i in (0..signature.len()).filter(|&i| expands(signature, i)) {
            let packs = self.packs_of(&each_names(slice(signature, i + 1, element(signature, i + 1))));
            for w in packs.windows(2) {
                let (a, b) = (self.shapes[w[0]], self.shapes[w[1]]);
                self.shapes.iter_mut().filter(|s| **s == b).for_each(|s| *s = a);
            }
        }
    }

    /// The number of elements of `repeat` with `pattern`.
    fn count(&self, pattern: &[Token], at: &Token) -> Result<usize> {
        let named = each_names(pattern);
        if named.is_empty() {
            let message = "pack expansion requires that a pack reference appears in its pattern";
            return Err(Diagnostic::error(at.span, message));
        }
        let packs = self.packs_of(&named);
        if let Some(other) = packs.iter().find(|&&p| self.shapes[p] != self.shapes[packs[0]]) {
            let (a, b) = (&self.packs[packs[0]], &self.packs[*other]);
            let message = format!("pack expansion requires that 'each {a}' and 'each {b}' have the same shape");
            return Err(Diagnostic::error(at.span, message));
        }
        match packs.first().copied() {
            Some(p) => Ok(self.counts[p]),
            None if named.iter().any(|n| outer(n).is_some()) => Ok(named.iter().find_map(|n| outer(n)).unwrap().1),
            None if self.packs.len() == 1 => Ok(self.counts[0]),
            None => Err(Diagnostic::error(
                at.span,
                "the number of elements of this pack expansion is not known: it is not supported yet",
            )),
        }
    }

    /// The pack of the parameter between `from` and `to`, if its type is an
    /// expansion of one that is known.
    fn pack_of(&self, tokens: &[Token], from: usize, to: usize) -> Option<usize> {
        let colon = (from..to).find(|&k| tokens[k].tok == Tok::Colon)?;
        let pattern = slice(tokens, (colon + 2).min(to), to);
        if !expands(tokens, colon + 1) || self.is_foreign(pattern) {
            return None;
        }
        each_names(pattern).iter().find_map(|n| self.packs.iter().position(|p| p == n))
    }

    /// Remembers the parameters between the brackets at `params`.
    fn declare(&mut self, tokens: &[Token], params: (usize, usize)) {
        for (from, to) in elements(tokens, params) {
            let colon = (from..to).find(|&k| tokens[k].tok == Tok::Colon).unwrap_or(from);
            let name = word(tokens.get(colon.saturating_sub(1))).to_string();
            self.values.remove(&name);
            self.tuples.remove(&name);
            match self.pack_of(tokens, from, to) {
                Some(pack) => _ = self.values.insert(name, pack),
                None => self.find_tuple(&name, slice(tokens, colon, to)),
            }
        }
    }

    /// Writes the parameters between the brackets at `params`, but not the
    /// bracket after them.
    fn write_params(&self, tokens: &[Token], params: (usize, usize), out: &mut Vec<Token>) -> Result<()> {
        out.push(tokens[params.0].clone());
        let mut first = true;
        for (from, to) in elements(tokens, params) {
            let pack = self.pack_of(tokens, from, to);
            for k in 0..pack.map_or(1, |p| self.counts[p]) {
                if !first {
                    out.push(like(&tokens[from], Tok::Comma));
                }
                first = false;
                if pack.is_none() {
                    out.append(&mut self.write(slice(tokens, from, to))?);
                    continue;
                }
                let colon = (from..to).find(|&k| tokens[k].tok == Tok::Colon).unwrap_or(from);
                let name = &tokens[colon - 1];
                let label = if k > 0 { Tok::Underscore } else { tokens[from].tok.clone() };
                out.push(like(&tokens[from], label));
                if !word(Some(name)).is_empty() {
                    out.push(Token { space_before: true, ..numbered(name, word(Some(name)), k) });
                }
                out.push(tokens[colon].clone());
                out.append(&mut self.write(&self.pick(slice(tokens, colon + 2, to), k))?);
            }
        }
        Ok(())
    }

    /// Element `k` of `pattern`.
    fn pick(&self, pattern: &[Token], k: usize) -> Vec<Token> {
        let mut out: Vec<Token> = Vec::with_capacity(pattern.len());
        let mut i = 0;
        while i < pattern.len() {
            let t = &pattern[i];
            if expands(pattern, i) {
                let end = element(pattern, i);
                out.extend_from_slice(slice(pattern, i, end));
                i = end;
                continue;
            }
            if let Tok::Str(parts) = &t.tok {
                let part = |p: &StrPart| match p {
                    StrPart::Interp(inner) => StrPart::Interp(self.pick(inner, k)),
                    p => p.clone(),
                };
                out.push(like(t, Tok::Str(parts.iter().map(part).collect())));
                i += 1;
                continue;
            }
            let named = matches!(pattern.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_) | Tok::SelfKw));
            if word(Some(t)) != "each" || !named {
                out.push(t.clone());
                i += 1;
                continue;
            }
            let name = word(pattern.get(i + 1));
            let from = out.len();
            let mut end = i + 2;
            if let Some((name, count)) = outer(name) {
                out.push(numbered(t, name, k.min(count)));
            } else if let Some(p) = self.packs.iter().position(|p| p == name).or_else(|| self.values.get(name).copied())
            {
                out.push(numbered(t, name, k.min(self.counts[p])));
            } else {
                // A tuple: `each self.pair`.
                out.push(Token { tok: pattern[i + 1].tok.clone(), ..t.clone() });
                while is(pattern, end, &Tok::Dot) && !word(pattern.get(end + 1)).is_empty() {
                    out.extend_from_slice(slice(pattern, end, end + 2));
                    end += 2;
                }
                let count = self.tuples.get(name).map_or(self.counts[0], |&p| self.counts[p]);
                if count != 1 {
                    let mut dot = like(t, Tok::Dot);
                    let mut index = like(t, Tok::Int(k as i128));
                    (dot.space_before, dot.newline_before) = (false, false);
                    (index.space_before, index.newline_before) = (false, false);
                    out.extend([dot, index]);
                }
            }
            // `(each T).Element`
            if from > 0 && out[from - 1].tok == Tok::LParen && is(pattern, end, &Tok::RParen) {
                let called = from > 1
                    && !out[from - 1].space_before
                    && matches!(out[from - 2].tok, Tok::Ident(_) | Tok::RParen | Tok::RBracket | Tok::Gt | Tok::Init);
                // Not the parameters of a function's type.
                let typed = matches!(pattern.get(end + 1).map(|t| &t.tok), Some(Tok::Arrow))
                    || ["async", "throws"].contains(&word(pattern.get(end + 1)));
                if !called && !typed {
                    let open = out.remove(from - 1);
                    out[from - 1].space_before = open.space_before;
                    out[from - 1].newline_before = open.newline_before;
                    end += 1;
                }
            }
            i = end;
        }
        out
    }

    /// `tokens` with every expansion in them written out.
    fn write(&self, tokens: &[Token]) -> Result<Vec<Token>> {
        let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
        // The brackets around.
        let mut around: Vec<Tok> = Vec::new();
        // Whether they hold the arguments of a call.
        let mut calls: Vec<bool> = Vec::new();
        let mut requires = false;
        let mut i = 0;
        while i < tokens.len() {
            let t = &tokens[i];
            if t.tok == Tok::Repeat && self.is_foreign(slice(tokens, i + 1, element(tokens, i + 1))) {
                let end = element(tokens, i + 1);
                out.push(t.clone());
                out.append(&mut self.name_known(slice(tokens, i + 1, end)));
                i = end;
                continue;
            }
            if let Some(open) = parameters_of(tokens, i) {
                let (close, end) = (closed(tokens, open) - 1, declaration(tokens, i).max(closed(tokens, open)));
                let mut inside = self.clone();
                inside.declare(tokens, (open, close));
                inside.find_tuples(slice(tokens, close, end));
                out.extend_from_slice(slice(tokens, i, open));
                inside.write_params(tokens, (open, close), &mut out)?;
                out.append(&mut inside.write(slice(tokens, close, end))?);
                i = end;
                continue;
            }
            match &t.tok {
                Tok::LParen if requires && expands(tokens, i + 1) && is(tokens, closed(tokens, i), &Tok::Colon) => {
                    // `(repeat (each T, each U)): Any`: as many of each.
                    i = closed(tokens, i) + 2;
                    if is(tokens, i, &Tok::Comma) {
                        i += 1;
                    } else if out.last().is_some_and(|t| matches!(t.tok, Tok::Comma | Tok::Where)) {
                        out.pop();
                    }
                    continue;
                }
                Tok::LParen | Tok::LBracket | Tok::LBrace => {
                    around.push(t.tok.clone());
                    let before = i.checked_sub(1).map(|k| &tokens[k].tok);
                    calls.push(
                        !t.space_before
                            && matches!(
                                before,
                                Some(Tok::Ident(_) | Tok::RParen | Tok::RBracket | Tok::Gt | Tok::Init | Tok::SelfKw)
                            ),
                    );
                    requires = false;
                }
                Tok::Lt if opens_types(tokens, i) && closing_angle(tokens, i).is_some() => {
                    around.push(Tok::Lt);
                    calls.push(false);
                }
                Tok::Gt if around.last() == Some(&Tok::Lt) => {
                    around.pop();
                    calls.pop();
                }
                Tok::RParen | Tok::RBracket | Tok::RBrace => {
                    while around.last() == Some(&Tok::Lt) {
                        around.pop();
                        calls.pop();
                    }
                    around.pop();
                    calls.pop();
                }
                Tok::Where => requires = true,
                Tok::Str(parts) => {
                    let part = |p: &StrPart| match p {
                        StrPart::Interp(inner) => Ok(StrPart::Interp(self.write(inner)?)),
                        p => Ok(p.clone()),
                    };
                    let parts: Result<Vec<StrPart>> = parts.iter().map(part).collect();
                    out.push(like(t, Tok::Str(parts?)));
                    i += 1;
                    continue;
                }
                Tok::For => {
                    let from = out.len();
                    if let Some(end) = self.unroll(tokens, i, &mut out)? {
                        if from == out.len() {
                            out.append(&mut nothing(t));
                        }
                        i = end;
                        continue;
                    }
                }
                Tok::Repeat if expands(tokens, i) => {
                    let after = i.checked_sub(1).map(|k| &tokens[k].tok);
                    let alone = !matches!(around.last(), Some(Tok::LParen | Tok::Lt | Tok::LBracket)) && !requires;
                    if alone && matches!(after, Some(Tok::Colon | Tok::Arrow)) {
                        let message = "pack expansion can only appear in a function parameter list, tuple element, or \
                                       generic argument of a variadic type";
                        return Err(Diagnostic::error(t.span, message));
                    }
                    let array = around.last() == Some(&Tok::LBracket) && !calls.last().unwrap_or(&false);
                    if array || alone && matches!(after, Some(Tok::Assign)) {
                        let message = "value pack expansion can only appear inside a function argument list, tuple \
                                       element, or as the expression of a for-in loop";
                        return Err(Diagnostic::error(t.span, message));
                    }
                    let labeled = out.last().is_some_and(|t| t.tok == Tok::Colon);
                    if labeled && around.last() == Some(&Tok::LParen) && !calls.last().unwrap_or(&false) {
                        let message = "cannot use label with pack expansion tuple element";
                        return Err(Diagnostic::error(t.span, message));
                    }
                    let list = requires || matches!(around.last(), Some(Tok::LParen | Tok::LBracket | Tok::Lt));
                    let mut end = i + 1;
                    if list {
                        end = element(tokens, end);
                        if requires {
                            end = (i + 1..end).find(|&k| tokens[k].tok == Tok::LBrace).unwrap_or(end);
                        }
                    } else {
                        while end < tokens.len()
                            && (end == i + 1 || !tokens[end].newline_before || is(tokens, end, &Tok::Dot))
                            && !matches!(tokens[end].tok, Tok::Semi | Tok::RBrace | Tok::Eof)
                        {
                            end = match tokens[end].tok {
                                Tok::LParen | Tok::LBracket | Tok::LBrace => closed(tokens, end),
                                _ => end + 1,
                            };
                        }
                    }
                    let pattern = slice(tokens, i + 1, end);
                    let count = self.count(pattern, t)?;
                    for k in 0..count {
                        if k > 0 {
                            out.push(like(t, if list { Tok::Comma } else { Tok::Semi }));
                        }
                        let from = out.len();
                        out.append(&mut self.write(&self.pick(pattern, k))?);
                        if k == 0 && from < out.len() {
                            out[from].space_before = t.space_before;
                            out[from].newline_before = t.newline_before;
                        }
                    }
                    if count == 0 && !list {
                        out.append(&mut nothing(t));
                    }
                    if count == 0 && list {
                        // Its label goes, too, and one comma.
                        if out.last().is_some_and(|t| t.tok == Tok::Colon) && !requires {
                            out.truncate(out.len() - 2);
                        }
                        if is(tokens, end, &Tok::Comma) {
                            end += 1;
                        } else if out.last().is_some_and(|t| matches!(t.tok, Tok::Comma | Tok::Where)) {
                            out.pop();
                        }
                    }
                    i = end;
                    continue;
                }
                _ => {}
            }
            out.push(t.clone());
            i += 1;
        }
        Ok(out)
    }

    /// `for x in repeat each xs { ... }` at token `i`: the body, once for
    /// each element.
    fn unroll(&self, tokens: &[Token], i: usize, out: &mut Vec<Token>) -> Result<Option<usize>> {
        let Some(within) = (i + 1..tokens.len()).find(|&k| matches!(tokens[k].tok, Tok::In | Tok::LBrace)) else {
            return Ok(None);
        };
        if tokens[within].tok != Tok::In || !expands(tokens, within + 1) {
            return Ok(None);
        }
        let mut open = within + 2;
        while !matches!(tokens.get(open).map(|t| &t.tok), None | Some(Tok::LBrace | Tok::Eof)) {
            open = match tokens[open].tok {
                Tok::LParen | Tok::LBracket => closed(tokens, open),
                _ => open + 1,
            };
        }
        let end = closed(tokens, open);
        let pattern = slice(tokens, within + 2, open);
        if self.is_foreign(pattern) {
            return Ok(None);
        }
        let t = &tokens[i];
        let body = slice(tokens, (open + 1).min(end - 1), end - 1);
        let jumps = body.iter().any(|t| matches!(t.tok, Tok::Break | Tok::Continue));
        let count = self.count(pattern, t)?;
        let line = |tok: Tok| Token { newline_before: true, space_before: true, ..like(t, tok) };
        let same = |tok: Tok| Token { newline_before: false, space_before: true, ..like(t, tok) };
        let all = format!("all{MARK}{}", t.span.start);
        if jumps {
            out.extend([
                line(Tok::Ident(all.clone())),
                same(Tok::Colon),
                same(Tok::Ident("do".into())),
                same(Tok::LBrace),
            ]);
        }
        for k in 0..count {
            let one = format!("one{MARK}{}", t.span.start);
            if jumps {
                out.extend([line(Tok::Ident(one.clone())), same(Tok::Colon), same(Tok::Ident("do".into()))]);
            } else {
                out.push(line(Tok::Ident("do".into())));
            }
            out.extend([same(Tok::LBrace), line(Tok::Let)]);
            out.extend_from_slice(slice(tokens, i + 1, within));
            out.push(same(Tok::Assign));
            out.append(&mut self.write(&self.pick(pattern, k))?);
            out.push(same(Tok::Semi));
            let body = self.write(body)?;
            out.append(&mut if jumps { jumps_out(&body, &all, &one) } else { body });
            out.push(line(Tok::RBrace));
        }
        if jumps {
            out.push(line(Tok::RBrace));
        }
        Ok(Some(end))
    }

    /// Remembers the variables of `body` that hold tuples of a pack's elements.
    fn find_tuples(&mut self, body: &[Token]) {
        for i in 0..body.len() {
            if !matches!(body[i].tok, Tok::Let | Tok::Var) || word(body.get(i + 1)).is_empty() {
                continue;
            }
            let mut end = i + 2;
            while end < body.len() && !body[end].newline_before && !matches!(body[end].tok, Tok::Semi | Tok::RBrace) {
                end += 1;
            }
            self.find_tuple(word(body.get(i + 1)), slice(body, i + 2, end));
        }
    }

    fn find_tuple(&mut self, name: &str, tokens: &[Token]) {
        let mut each = tokens.windows(2).filter(|w| word(w.first()) == "each").map(|w| word(w.get(1)));
        let pack = each.find_map(|n| {
            let pack = self.packs.iter().position(|p| p == n);
            pack.or_else(|| self.values.get(n).copied()).or_else(|| self.tuples.get(n).copied())
        });
        if let Some(p) = pack {
            self.tuples.insert(name.to_string(), p);
        }
    }
}

/// `body` with the `break` and `continue` that leave the loop around it
/// leaving what is labeled `all` and `one`.
fn jumps_out(body: &[Token], all: &str, one: &str) -> Vec<Token> {
    let mut out: Vec<Token> = Vec::with_capacity(body.len());
    let mut i = 0;
    while i < body.len() {
        let t = &body[i];
        if matches!(t.tok, Tok::For | Tok::While | Tok::Repeat | Tok::Switch) {
            // They have their own.
            let open = (i..body.len()).find(|&k| body[k].tok == Tok::LBrace).unwrap_or(i);
            let end = if open == i { i + 1 } else { closed(body, open) };
            out.extend_from_slice(slice(body, i, end));
            i = end;
            continue;
        }
        let labeled = body.get(i + 1).is_some_and(|t| matches!(t.tok, Tok::Ident(_)) && !t.newline_before);
        if matches!(t.tok, Tok::Break | Tok::Continue) && !labeled {
            let label = if t.tok == Tok::Break { all } else { one };
            out.push(like(t, Tok::Break));
            out.push(Token { newline_before: false, space_before: true, ..like(t, Tok::Ident(label.into())) });
        } else {
            out.push(t.clone());
        }
        i += 1;
    }
    out
}

impl Decl {
    /// Its type parameters, `<First, each T: P>`.
    fn parameters(&self, tokens: &[Token], counts: &[usize]) -> Vec<Token> {
        let mut generics: Vec<Token> = Vec::new();
        for (from, to) in elements(tokens, self.generics) {
            let pack =
                self.packs.iter().position(|p| word(tokens.get(from)) == "each" && word(tokens.get(from + 1)) == p);
            for k in 0..pack.map_or(1, |p| counts[p]) {
                if !generics.is_empty() {
                    generics.push(like(&tokens[from], Tok::Comma));
                }
                match pack {
                    Some(_) => {
                        generics.push(numbered(&tokens[from + 1], word(tokens.get(from + 1)), k));
                        generics.extend_from_slice(slice(tokens, from + 2, to));
                    }
                    None => generics.extend_from_slice(slice(tokens, from, to)),
                }
            }
        }
        if !generics.is_empty() {
            generics.insert(0, tokens[self.generics.0].clone());
            generics.push(tokens[self.generics.1].clone());
        }
        generics
    }

    /// The name of the copy of a type.
    fn copied(&self, counts: &[usize]) -> String {
        format!("{}{MARK}{}", self.name, counts[0])
    }

    fn copy_type(&self, tokens: &[Token], counts: &[usize], names: &Names) -> Result<Vec<Token>> {
        let name = self.copied(counts);
        let mut out = slice(tokens, self.from, self.name_at).to_vec();
        out[0].newline_before = true;
        out.push(like(&tokens[self.name_at], Tok::Ident(name.clone())));
        if self.kind == Kind::Type {
            out.append(&mut self.parameters(tokens, counts));
        }
        let from = out.len();
        out.append(&mut names.write(slice(tokens, self.params.1 + 1, self.to))?);
        rename(&mut out[from..], &self.name, &name);
        Ok(out)
    }

    /// Its copy for packs with `counts` elements.
    fn copy(&self, tokens: &[Token], counts: &[usize]) -> Result<Vec<Token>> {
        let mut names = Names { counts: counts.to_vec(), packs: self.packs.clone(), ..Default::default() };
        names.declare(tokens, self.params);
        let body = (self.params.1..self.to).find(|&k| tokens[k].tok == Tok::LBrace).unwrap_or(self.to);
        names.compare(slice(tokens, self.generics.0, body));
        names.find_tuples(slice(tokens, self.params.1, self.to));
        let inside = slice(tokens, self.params.1 + 1, self.to);
        for d in declarations(inside)?.iter().filter(|d| d.kind != Kind::Extension) {
            names.foreign.extend(d.packs.iter().cloned());
            for (from, to) in elements(inside, d.params) {
                let colon = (from..to).find(|&k| inside[k].tok == Tok::Colon).unwrap_or(from);
                if each_names(slice(inside, colon, to)).iter().any(|n| d.packs.contains(n))
                    || each_types(slice(inside, colon, to), &d.packs)
                {
                    names.foreign.insert(word(inside.get(colon.saturating_sub(1))).to_string());
                }
            }
        }
        if self.kind != Kind::Function {
            return self.copy_type(tokens, counts, &names);
        }
        let mut out = slice(tokens, self.from, self.generics.0).to_vec();
        out[0].newline_before = true;
        out.append(&mut self.parameters(tokens, counts));
        names.write_params(tokens, self.params, &mut out)?;
        out.append(&mut names.write(slice(tokens, self.params.1, self.to))?);
        Ok(out)
    }

    /// The numbers of elements that the call whose `(` is at `open` gives.
    fn counts(&self, tokens: &[Token], open: usize) -> Option<Vec<usize>> {
        if self.kind == Kind::Type {
            return self.inits.iter().find_map(|takes| given(takes, 1, tokens, open));
        }
        given(&self.takes, self.packs.len(), tokens, open)
    }

    /// Whether a call of `name`, after a `.` or not, can mean it.
    fn answers(&self, name: &str) -> bool {
        name == self.name || self.name == "init" && name == self.owner
    }

    fn key(&self, tokens: &[Token], counts: Vec<usize>) -> (usize, String, Vec<usize>) {
        (tokens[self.name_at].span.start, self.owner.clone(), counts)
    }
}

/// The numbers of elements of `packs` packs that a call with the `(` at `open`
/// gives what takes `takes`.
fn given(takes: &[Param], packs: usize, tokens: &[Token], open: usize) -> Option<Vec<usize>> {
    let args = elements(tokens, (open, closed(tokens, open) - 1));
    if args.iter().any(|&(from, _)| expands(tokens, from)) {
        return None;
    }
    let labeled = |from: usize, to: usize| from + 1 < to && tokens[from + 1].tok == Tok::Colon;
    let labels: Vec<Option<&str>> =
        args.iter().map(|&(from, to)| labeled(from, to).then(|| word(tokens.get(from)))).collect();
    let mut counts: Vec<Option<usize>> = vec![None; packs];
    let mut at = 0;
    for p in takes {
        let given = labels.get(at).is_some_and(|a| *a == p.label.as_deref());
        if let (Some(k), true) = (p.tuple, given) {
            let from = args[at].0 + if p.label.is_some() { 2 } else { 0 };
            if is(tokens, from, &Tok::LParen) && closed(tokens, from) == args[at].1 {
                counts[k] = Some(elements(tokens, (from, args[at].1 - 1)).len());
            } else if !is(tokens, from, &Tok::LParen) && matches!(tokens[from].tok, Tok::Int(_) | Tok::Str(_)) {
                counts[k] = Some(1);
            }
        }
        at += usize::from(given);
        if p.packs.is_empty() {
            continue;
        }
        let from = at;
        while given && labels.get(at).is_some_and(|a| a.is_none()) {
            at += 1;
        }
        let count = usize::from(given) + at - from;
        for &k in &p.packs {
            if counts[k].is_some_and(|n| n != count) {
                return None;
            }
            counts[k] = Some(count);
        }
    }
    if at != args.len() {
        return None;
    }
    counts.into_iter().collect()
}

/// Makes `old` without type arguments `new` in `tokens`.
fn rename(tokens: &mut [Token], old: &str, new: &str) {
    for i in 0..tokens.len() {
        let bare = !tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Lt && !t.space_before)
            && (i == 0 || tokens[i - 1].tok != Tok::Dot);
        match &mut tokens[i].tok {
            Tok::Ident(n) if bare && n == old => *n = new.to_string(),
            Tok::Str(parts) => {
                for p in parts {
                    if let StrPart::Interp(inner) = p {
                        rename(inner, old, new);
                    }
                }
            }
            _ => {}
        }
    }
}

/// Names the copies that `tokens` use, and adds them to `wanted`.
fn find_uses(tokens: &mut Vec<Token>, decls: &[Decl], wanted: &mut Vec<(usize, Vec<usize>)>) -> Result<()> {
    let mut i = 0;
    while i < tokens.len() {
        if let Tok::Str(parts) = &mut tokens[i].tok {
            for p in parts {
                if let StrPart::Interp(inner) = p {
                    find_uses(inner, decls, wanted)?;
                }
            }
        }
        let name = match &tokens[i].tok {
            Tok::Ident(n) => n.clone(),
            Tok::Init if i > 0 && tokens[i - 1].tok == Tok::Dot => "init".to_string(),
            Tok::LBracket if i > 0 && !tokens[i].space_before => {
                for (k, d) in
                    decls.iter().enumerate().filter(|(_, d)| d.kind == Kind::Function && d.name == "subscript")
                {
                    wanted.extend(d.counts(tokens, i).map(|c| (k, c)));
                }
                i += 1;
                continue;
            }
            _ => {
                i += 1;
                continue;
            }
        };
        let call = is(tokens, i + 1, &Tok::LParen) && !(i > 0 && tokens[i - 1].tok == Tok::Func);
        let member = i > 0 && tokens[i - 1].tok == Tok::Dot;
        for (k, d) in decls.iter().enumerate().filter(|(_, d)| d.answers(&name)) {
            match d.kind {
                Kind::Function if call => wanted.extend(d.counts(tokens, i + 1).map(|c| (k, c))),
                Kind::Type if !member || !d.owner.is_empty() => {
                    let types = is(tokens, i + 1, &Tok::Lt) && !tokens[i + 1].space_before;
                    let end = if types { closing_angle(tokens, i + 1) } else { None };
                    let counts = match end {
                        Some(end) => {
                            let list = elements(tokens, (i + 1, end));
                            if list.iter().any(|&(from, _)| expands(tokens, from)) {
                                continue;
                            }
                            if list.len() < d.others {
                                continue;
                            }
                            if list.is_empty() {
                                tokens.drain(i + 1..=end);
                            }
                            Some(vec![list.len() - d.others])
                        }
                        None if call => d.counts(tokens, i + 1),
                        None if is(tokens, i + 1, &Tok::Dot)
                            && is(tokens, i + 2, &Tok::Init)
                            && is(tokens, i + 3, &Tok::LParen) =>
                        {
                            d.counts(tokens, i + 3)
                        }
                        None => None,
                    };
                    let Some(counts) = counts else {
                        let label = is(tokens, i + 1, &Tok::Colon) && !tokens[i + 1].space_before;
                        if label {
                            continue;
                        }
                        let message = format!("'{name}' without its type arguments is not supported yet here");
                        return Err(Diagnostic::error(tokens[i].span, message));
                    };
                    tokens[i].tok = Tok::Ident(d.copied(&counts));
                    wanted.push((k, counts));
                }
                _ => {}
            }
        }
        i += 1;
    }
    Ok(())
}

/// Replaces what has packs in `tokens`.
pub fn expand(mut tokens: Vec<Token>) -> Result<Vec<Token>> {
    if !tokens.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if n == "each")) {
        return Ok(tokens);
    }
    split_ends(&mut tokens);
    let mut made = Made::new();
    // What there is one copy of at least.
    let mut used: HashSet<(usize, String)> = HashSet::new();
    loop {
        let decls = declarations(&tokens)?;
        if decls.is_empty() {
            return Ok(tokens);
        }
        let mut wanted = Vec::new();
        // What is between them.
        let mut between: Vec<Vec<Token>> = Vec::new();
        let mut at = 0;
        for d in decls.iter().map(Some).chain([None]) {
            let mut part = slice(&tokens, at, d.map_or(tokens.len(), |d| d.from)).to_vec();
            find_uses(&mut part, &decls, &mut wanted)?;
            between.push(part);
            at = d.map_or(at, |d| d.to);
        }
        for (k, counts) in wanted.clone() {
            let name = &decls[k].name;
            if decls[k].kind == Kind::Type {
                let extensions = decls.iter().enumerate().filter(|(_, e)| e.kind == Kind::Extension && e.name == *name);
                wanted.extend(extensions.map(|(e, _)| (e, counts.clone())));
            }
        }
        wanted.retain(|(k, counts)| made.insert(decls[*k].key(&tokens, counts.clone())));
        let place = |d: &Decl| (tokens[d.name_at].span.start, d.owner.clone());
        if wanted.is_empty() {
            // What nothing uses is checked, too.
            let unused = |(_, d): &(usize, &Decl)| d.kind != Kind::Extension && !used.contains(&place(d));
            if let Some((k, d)) = decls.iter().enumerate().find(unused) {
                let counts = vec![UNCALLED; d.packs.len()];
                made.insert(d.key(&tokens, counts.clone()));
                wanted.push((k, counts.clone()));
                if d.kind == Kind::Type {
                    let extensions =
                        decls.iter().enumerate().filter(|(_, e)| e.kind == Kind::Extension && e.name == d.name);
                    wanted.extend(extensions.map(|(e, _)| (e, counts.clone())));
                }
            }
        }
        let done = wanted.is_empty();
        if made.len() > MOST {
            let d = &decls[wanted[0].0];
            let message = format!("'{}' uses itself with ever more arguments, which is not supported", d.name);
            return Err(Diagnostic::error(tokens[d.name_at].span, message));
        }
        let mut copies: Vec<Vec<Token>> = vec![Vec::new(); decls.len()];
        for (k, counts) in wanted {
            used.insert(place(&decls[k]));
            copies[k].append(&mut decls[k].copy(&tokens, &counts)?);
        }
        let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
        for (k, mut part) in between.into_iter().enumerate() {
            if k > 0 {
                let d = &decls[k - 1];
                if !done {
                    out.extend_from_slice(slice(&tokens, d.from, d.to));
                }
                out.append(&mut copies[k - 1]);
                if let Some(t) = part.first_mut() {
                    t.newline_before = true;
                }
            }
            out.append(&mut part);
        }
        tokens = out;
        if done {
            return Ok(tokens);
        }
    }
}
