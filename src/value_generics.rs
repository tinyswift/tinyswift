//! Numbers as type parameters: `struct Grid<let rows: Int>`, `Grid<3>`.
//!
//! Before parsing they become types: `rows` a parameter that conforms to the
//! library's `__tsCount`, and `3` an enum of that name which does. Where the
//! parameter is an expression it is `rows.__tsValue`. `[3 of Int]` is
//! `InlineArray<3, Int>`.

use std::collections::{BTreeSet, HashMap};

use crate::diag::{Diagnostic, Result};
use crate::lexer::{StrPart, Tok, Token};
use crate::modules::MARK;
use crate::unavailable::{closed, declaration, is, word};

pub(crate) const COUNT: &str = "__tsCount";
const VALUE: &str = "__tsValue";
const INLINE: &str = "InlineArray";
/// Its parameter that is a number.
const LIBRARY: &str = "__N";

/// The type parameters of something: the name of each one that is a number.
type Values = Vec<Option<String>>;

/// Where a parameter that is a number can be named.
struct Scope {
    name: String,
    /// What it is called from now on.
    real: String,
    from: usize,
    to: usize,
    /// Another variable of that name is meant there.
    hides: bool,
}

struct Pass {
    tokens: Vec<Token>,
    /// What takes numbers, by name.
    takers: HashMap<String, Values>,
    scopes: Vec<Scope>,
    /// The tokens that are type arguments or requirements.
    types: Vec<bool>,
    counts: BTreeSet<String>,
    /// The `let` of each parameter.
    dropped: Vec<usize>,
}

pub fn expand(mut tokens: Vec<Token>) -> Result<Vec<Token>> {
    let sugar = |i: usize| tokens[i].tok == Tok::LBracket && counted(&tokens, i).is_some();
    let first = |i: usize| matches!(tokens[i].tok, Tok::Lt | Tok::Comma) && is(&tokens, i + 1, &Tok::Let);
    let starts = |i: usize| word(tokens.get(i)) == INLINE || sugar(i) || first(i);
    if !(0..tokens.len()).any(starts) {
        return Ok(tokens);
    }
    unsugar(&mut tokens);
    let mut pass = Pass {
        types: vec![false; tokens.len()],
        tokens,
        takers: HashMap::from([(INLINE.to_string(), vec![Some("count".to_string()), None])]),
        scopes: Vec::new(),
        counts: BTreeSet::new(),
        dropped: Vec::new(),
    };
    let declared = pass.declared()?;
    if declared.is_empty() && !pass.tokens.iter().any(|t| word(Some(t)) == INLINE) {
        return Ok(pass.tokens);
    }
    pass.extensions();
    pass.arguments();
    pass.hidden();
    Ok(pass.rewritten(&declared))
}

/// The number of elements of the type `InlineArray<3, Int>`, as written.
pub(crate) fn inline_count(name: &str) -> Option<&str> {
    let count = name.strip_prefix(INLINE)?.strip_prefix('<')?.split(',').next()?;
    count.parse::<usize>().is_ok().then_some(count)
}

/// The bracket that closes `[3 of Int]` at token `i`.
fn counted(tokens: &[Token], i: usize) -> Option<usize> {
    let number = matches!(tokens.get(i + 1)?.tok, Tok::Int(_) | Tok::Ident(_) | Tok::Underscore);
    let of = tokens.get(i + 2).is_some_and(|t| word(Some(t)) == "of" && !t.newline_before);
    (number && of && !is(tokens, i + 3, &Tok::RBracket)).then(|| closed(tokens, i) - 1)
}

fn unsugar(tokens: &mut Vec<Token>) {
    let mut i = 0;
    while i < tokens.len() {
        if tokens[i].tok == Tok::LBracket
            && let Some(end) = counted(tokens, i)
            && is(tokens, end, &Tok::RBracket)
        {
            tokens[end].tok = Tok::Gt;
            tokens[end].space_before = false;
            tokens[i + 2].tok = Tok::Comma;
            tokens[i].tok = Tok::Ident(INLINE.into());
            let angle = Token { tok: Tok::Lt, newline_before: false, space_before: false, ..tokens[i].clone() };
            tokens.insert(i + 1, angle);
        }
        i += 1;
    }
}

/// The items of the list in angle brackets at token `open`, and the token
/// after it.
fn list(tokens: &[Token], open: usize) -> Option<(Vec<(usize, usize)>, usize)> {
    let mut items = Vec::new();
    let (mut from, mut depth, mut i) = (open + 1, 1, open + 1);
    while let Some(t) = tokens.get(i) {
        match t.tok {
            Tok::Lt => depth += 1,
            Tok::Gt => depth -= 1,
            Tok::Op(crate::ast::BinOp::Shr) => depth -= 2,
            Tok::LParen | Tok::LBracket => {
                i = closed(tokens, i);
                continue;
            }
            Tok::Comma if depth == 1 => {
                items.push((from, i));
                from = i + 1;
            }
            Tok::LBrace | Tok::RBrace | Tok::RParen | Tok::RBracket | Tok::Eof | Tok::Semi => return None,
            _ => {}
        }
        if depth <= 0 {
            items.push((from, i));
            return Some((items, i + 1));
        }
        i += 1;
    }
    None
}

impl Pass {
    fn is_type(&self, i: usize) -> bool {
        matches!(self.tokens[i].tok, Tok::Struct | Tok::Enum)
            || matches!(word(self.tokens.get(i)), "class" | "actor") && !is(&self.tokens, i + 1, &Tok::Func)
    }

    /// Finds the parameters that are numbers, and gives the types that have
    /// some: where the body of each starts, and their names.
    fn declared(&mut self) -> Result<Vec<(usize, Vec<String>)>> {
        let mut types = Vec::new();
        for i in 0..self.tokens.len() {
            let at = match &self.tokens[i].tok {
                Tok::Init => i,
                Tok::Ident(n) if n == "subscript" => i,
                Tok::Func => i + 1,
                _ if self.is_type(i) || word(self.tokens.get(i)) == "typealias" => i + 1,
                _ => continue,
            };
            // (`init?<let n: Int>`)
            let open = at + 1 + usize::from(is(&self.tokens, at + 1, &Tok::Question));
            if !is(&self.tokens, open, &Tok::Lt) {
                continue;
            }
            let Some((items, end)) = list(&self.tokens, open) else { continue };
            let mut values = Vec::new();
            for (from, to) in items {
                values.push(self.number(from, to)?);
            }
            let names: Vec<String> = values.iter().flatten().cloned().collect();
            if names.is_empty() {
                continue;
            }
            let to = declaration(&self.tokens, i);
            for name in &names {
                self.scopes.push(Scope { name: name.clone(), real: real(name), from: end, to, hides: false });
            }
            self.header(end, to);
            if at == i + 1 && self.tokens[i].tok != Tok::Func {
                self.takers.insert(word(self.tokens.get(at)).to_string(), values);
            }
            if self.is_type(i)
                && let Some(body) = (end..to).find(|k| self.tokens[*k].tok == Tok::LBrace)
            {
                types.push((body, names));
            }
        }
        Ok(types)
    }

    /// The name of the parameter in these tokens, if it is a number. It gets
    /// its constraint.
    fn number(&mut self, from: usize, to: usize) -> Result<Option<String>> {
        if self.tokens[from].tok != Tok::Let {
            return Ok(None);
        }
        let Some(Tok::Ident(name)) = self.tokens.get(from + 1).map(|t| t.tok.clone()) else { return Ok(None) };
        if to < from + 4 || !is(&self.tokens, from + 2, &Tok::Colon) {
            let message = format!("value generic '{name}' must have an explicit value type declared");
            return Err(Diagnostic::error(self.tokens[from + 1].span, message));
        }
        let of = word(self.tokens.get(from + 3)).to_string();
        if to > from + 4 || of != "Int" {
            let message = format!("'{of}' is not a supported value type for '{name}'");
            return Err(Diagnostic::error(self.tokens[from + 3].span, message));
        }
        self.dropped.push(from);
        self.tokens[from + 1].tok = Tok::Ident(real(&name));
        self.tokens[from + 3].tok = Tok::Ident(COUNT.into());
        Ok(Some(name))
    }

    /// The requirements of a declaration, from the end of its parameters.
    fn header(&mut self, from: usize, to: usize) {
        let Some(start) = (from..to).find(|k| matches!(self.tokens[*k].tok, Tok::Where | Tok::LBrace)) else { return };
        for k in start..to {
            match self.tokens[k].tok {
                Tok::LBrace => break,
                _ => self.types[k] = true,
            }
        }
    }

    /// The parameters of a type can be named in its extensions, too.
    fn extensions(&mut self) {
        for i in 0..self.tokens.len() {
            if word(self.tokens.get(i)) != "extension" || i > 0 && self.tokens[i - 1].tok == Tok::Dot {
                continue;
            }
            let mut at = i + 1;
            while is(&self.tokens, at + 1, &Tok::Dot) {
                at += 2;
            }
            let Some(values) = self.takers.get(word(self.tokens.get(at))) else { continue };
            let names: Vec<String> = values.iter().flatten().cloned().collect();
            let to = declaration(&self.tokens, i);
            // (The library's own array.)
            let library = word(self.tokens.get(at)) == INLINE;
            for name in names {
                let real = if library { LIBRARY.to_string() } else { real(&name) };
                self.scopes.push(Scope { name, real, from: at + 1, to, hides: false });
            }
            self.header(at + 1, to);
        }
    }

    /// Numbers that are type arguments.
    fn arguments(&mut self) {
        for i in 0..self.tokens.len() {
            if !is(&self.tokens, i + 1, &Tok::Lt) {
                continue;
            }
            let Some(values) = self.takers.get(word(self.tokens.get(i))).cloned() else { continue };
            let Some((items, _)) = list(&self.tokens, i + 1) else { continue };
            for ((from, to), value) in items.into_iter().zip(&values) {
                if value.is_some() {
                    self.types[from..to].iter_mut().for_each(|t| *t = true);
                }
            }
        }
    }

    /// Where a parameter or a variable of a function hides the number.
    fn hidden(&mut self) {
        let names: Vec<String> = self.scopes.iter().map(|s| s.name.clone()).collect();
        // For each open brace: where it closes, and whether it is a type's.
        let mut open: Vec<(usize, bool)> = Vec::new();
        let mut of_type = false;
        for i in 0..self.tokens.len() {
            while open.pop_if(|(to, _)| *to <= i).is_some() {}
            match &self.tokens[i].tok {
                Tok::LBrace => open.push((closed(&self.tokens, i), std::mem::take(&mut of_type))),
                _ if self.is_type(i) || matches!(word(self.tokens.get(i)), "extension" | "protocol") => of_type = true,
                Tok::Func | Tok::Init => {
                    let Some(list) = (i..self.tokens.len()).find(|k| self.tokens[*k].tok == Tok::LParen) else {
                        continue;
                    };
                    let (from, to) = (closed(&self.tokens, list), declaration(&self.tokens, i));
                    for k in list..from {
                        let name = word(self.tokens.get(k));
                        if is(&self.tokens, k + 1, &Tok::Colon) && names.iter().any(|n| n == name) {
                            self.scopes.push(Scope {
                                name: name.to_string(),
                                real: String::new(),
                                from,
                                to,
                                hides: true,
                            });
                        }
                    }
                }
                Tok::Ident(n) if names.contains(n) => {
                    let Some((to, false)) = open.last().copied() else { continue };
                    let before = i.checked_sub(1).map(|k| &self.tokens[k].tok);
                    let declares = matches!(before, Some(Tok::Let | Tok::Var));
                    if declares || is(&self.tokens, i + 1, &Tok::In) {
                        // (`let n = n + 1`)
                        let from = if declares { declaration(&self.tokens, i - 1) } else { i };
                        self.scopes.push(Scope { name: n.clone(), real: String::new(), from, to, hides: true });
                    }
                }
                _ => {}
            }
        }
    }

    /// What the number `name` at token `i` is called from now on, if it is
    /// one.
    fn number_at(&self, name: &str, i: usize) -> Option<&str> {
        let around = self.scopes.iter().filter(|s| s.name == name && s.from <= i && i < s.to);
        around.max_by_key(|s| s.from).filter(|s| !s.hides).map(|s| s.real.as_str())
    }

    fn rewritten(mut self, types: &[(usize, Vec<String>)]) -> Vec<Token> {
        let mut tokens = std::mem::take(&mut self.tokens);
        let end = tokens.pop();
        let mut out: Vec<Token> = Vec::with_capacity(tokens.len() + 32);
        for i in 0..tokens.len() {
            if self.dropped.contains(&i) {
                continue;
            }
            let before = i.checked_sub(1).map(|k| &tokens[k].tok);
            let mut t = tokens[i].clone();
            match &t.tok {
                Tok::Int(v) if self.types[i] => {
                    let minus = matches!(before, Some(Tok::Minus));
                    if minus {
                        out.pop();
                    }
                    let name = format!("{}{v}", if minus { "-" } else { "" });
                    self.counts.insert(name.clone());
                    t.tok = Tok::Ident(name);
                }
                Tok::Ident(n)
                    if before != Some(&Tok::Dot)
                        && let Some(real) = self.number_at(n, i) =>
                {
                    let label = matches!(before, Some(Tok::LParen | Tok::Comma | Tok::Ident(_) | Tok::Underscore))
                        && is(&tokens, i + 1, &Tok::Colon)
                        && !self.types[i];
                    let declares = matches!(before, Some(Tok::Let | Tok::Var | Tok::Func))
                        || before == Some(&Tok::Case) && !is(&tokens, i + 1, &Tok::Colon);
                    if !label && !declares {
                        out.extend(named(&t, real, self.types[i]));
                        continue;
                    }
                }
                Tok::Str(parts) => t.tok = Tok::Str(self.in_text(parts, i)),
                _ => {}
            }
            out.push(t);
            if let Some((_, names)) = types.iter().find(|(body, _)| *body == i) {
                for name in names {
                    out.extend(self.member(&tokens, i, name));
                }
            }
        }
        for name in &self.counts {
            let at = end.as_ref().or(out.last()).unwrap().clone();
            let value: i128 = name.parse().unwrap_or_default();
            let head = [Tok::Enum, Tok::Ident(name.clone()), Tok::Colon, Tok::Ident(COUNT.into()), Tok::LBrace];
            let tail = property(VALUE, [Tok::Int(value)]).into_iter().chain([Tok::RBrace]);
            out.extend(made(&at, head.into_iter().chain(tail)));
        }
        out.extend(end);
        out
    }

    fn in_text(&self, parts: &[StrPart], i: usize) -> Vec<StrPart> {
        let changed = |tokens: &Vec<Token>| {
            let mut out: Vec<Token> = Vec::new();
            for t in tokens {
                match &t.tok {
                    Tok::Ident(n)
                        if out.last().is_none_or(|l| l.tok != Tok::Dot)
                            && let Some(real) = self.number_at(n, i) =>
                    {
                        out.extend(named(t, real, false))
                    }
                    Tok::Str(parts) => out.push(Token { tok: Tok::Str(self.in_text(parts, i)), ..t.clone() }),
                    _ => out.push(t.clone()),
                }
            }
            out
        };
        let parts = parts.iter().map(|p| match p {
            StrPart::Interp(inner) => StrPart::Interp(changed(inner)),
            StrPart::Lit(s) => StrPart::Lit(s.clone()),
        });
        parts.collect()
    }

    /// `Grid<3>.rows`, unless the type's body at token `body` has one.
    fn member(&self, tokens: &[Token], body: usize, name: &str) -> Vec<Token> {
        let mut i = body + 1;
        while i + 2 < tokens.len() && tokens[i].tok != Tok::RBrace {
            let own = word(tokens.get(i)) == "static" && matches!(tokens[i + 1].tok, Tok::Let | Tok::Var);
            if own && word(tokens.get(i + 2)) == name {
                return Vec::new();
            }
            i = if tokens[i].tok == Tok::LBrace { closed(tokens, i) } else { i + 1 };
        }
        let value = [Tok::Ident(real(name)), Tok::Dot, Tok::Ident(VALUE.into())];
        made(&tokens[body], property(name, value).into_iter().chain([Tok::Semi])).collect()
    }
}

/// The number `real` as a type, or its value.
fn named(t: &Token, real: &str, as_type: bool) -> Vec<Token> {
    let name = Token { tok: Tok::Ident(real.into()), ..t.clone() };
    if as_type {
        return vec![name];
    }
    let dot = Token { tok: Tok::Dot, newline_before: false, space_before: false, ..t.clone() };
    let value = Token { tok: Tok::Ident(VALUE.into()), ..dot.clone() };
    vec![name, dot, value]
}

/// The name of a parameter that is a number.
fn real(name: &str) -> String {
    format!("{name}{MARK}0v")
}

fn property(name: &str, value: impl IntoIterator<Item = Tok>) -> Vec<Tok> {
    let head = [Tok::Ident("static".into()), Tok::Var, Tok::Ident(name.into()), Tok::Colon, Tok::Ident("Int".into())];
    head.into_iter().chain([Tok::LBrace]).chain(value).chain([Tok::RBrace]).collect()
}

/// Tokens at the place of `at`, which start a line.
fn made(at: &Token, toks: impl IntoIterator<Item = Tok>) -> impl Iterator<Item = Token> {
    let span = at.span;
    toks.into_iter().enumerate().map(move |(k, tok)| Token { tok, span, newline_before: k == 0, space_before: true })
}
