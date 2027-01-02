//! Result builders. The statements of a function that has one,
//!
//! ```swift
//! @Lines func page() -> String { "a"; if x { "b" } }
//! ```
//!
//! give the builder their values and so what the function returns:
//!
//! ```swift
//! let $v1 = "a"
//! var $v2
//! if x { let $v3 = "b"; $v2 = Lines.buildOptional(Lines.buildBlock($v3)) }
//! else { $v2 = Lines.buildOptional(nil) }
//! return Lines.buildBlock($v1, $v2)
//! ```
//!
//! This finds the builders of the program and which bodies they are for, also
//! those of closures that are arguments of `@Lines` parameters; the parser
//! makes the statements (`Parser::built_body`). As selfhost/builders.swift.

use super::Parser;
use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{Tok, Token};
use crate::wrappers::{close, close_angle, quote, split};
use std::collections::{HashMap, HashSet};

const CALL_AS_FUNCTION: &str = "callAsFunction";

/// A type marked `@resultBuilder`.
#[derive(Clone, Debug, Default)]
pub struct Builder {
    /// `Page.Lines`: with the types that it is in.
    pub path: Vec<String>,
    /// Its static methods, each as `name(label:_:)`.
    methods: HashSet<String>,
    /// Those that are `public`.
    shown: HashSet<String>,
}

impl Builder {
    /// Whether it has the method that is written `name(label:_:)`.
    pub fn has(&self, method: &str) -> bool {
        self.methods.contains(method)
    }

    fn has_any(&self, name: &str) -> bool {
        self.methods.iter().any(|m| m.split('(').next() == Some(name))
    }

    /// Whether it puts one value after the other.
    pub fn partial(&self) -> bool {
        self.has("buildPartialBlock(first:)") && self.has("buildPartialBlock(accumulated:next:)")
    }
}

/// `@Lines` or `@Lines<Int>`: a builder with its type arguments, if any.
pub type Use = (String, Vec<Token>);

#[derive(Debug, Default)]
pub struct Builders {
    pub all: HashMap<String, Builder>,
    /// The bodies that a builder makes the values of, by where their `{` is.
    pub bodies: HashMap<usize, Use>,
}

#[derive(Clone)]
struct Param {
    label: String,
    /// Whether it takes a function.
    function: bool,
    builder: Option<Use>,
}

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(t: Option<&Token>, tok: &Tok) -> bool {
    t.is_some_and(|t| t.tok == *tok)
}

/// A type or an extension with its braces.
struct Body {
    name: String,
    extension: bool,
    protocol: bool,
    /// What stands after its `:`.
    inherits: Vec<String>,
    generics: Vec<String>,
    open: usize,
    end: usize,
}

/// The types and extensions of the program, outer ones first.
fn types(tokens: &[Token]) -> Vec<Body> {
    let mut all = Vec::new();
    for (i, t) in tokens.iter().enumerate() {
        let kind = match &t.tok {
            Tok::Struct | Tok::Enum => "struct",
            Tok::Ident(n) if ["class", "actor", "protocol", "extension"].contains(&n.as_str()) => n,
            _ => continue,
        };
        let mut name = word(tokens.get(i + 1)).to_string();
        if name.is_empty() || is(tokens.get(i.wrapping_sub(1)), &Tok::Dot) {
            continue;
        }
        let generics = parameters(tokens, i + 1);
        let mut open = i + 2;
        while kind == "extension" && is(tokens.get(open), &Tok::Dot) {
            name = word(tokens.get(open + 1)).to_string();
            open += 2;
        }
        let mut inherits = Vec::new();
        while open < tokens.len() - 1 && !matches!(tokens[open].tok, Tok::LBrace | Tok::Semi | Tok::RBrace) {
            if let Tok::Ident(n) = &tokens[open].tok {
                inherits.push(n.clone());
            }
            open += 1;
        }
        if is(tokens.get(open), &Tok::LBrace) {
            let end = close(tokens, open);
            let (extension, protocol) = (kind == "extension", kind == "protocol");
            all.push(Body { name, extension, protocol, inherits, generics, open, end });
        }
    }
    all
}

/// The generic parameters after the name at `at`.
fn parameters(tokens: &[Token], at: usize) -> Vec<String> {
    let open = at + 1;
    if !is(tokens.get(open), &Tok::Lt) || tokens[open].space_before {
        return Vec::new();
    }
    let end = close_angle(tokens, open).min(tokens.len());
    split(tokens.get(open + 1..end).unwrap_or_default()).iter().map(|p| word(p.first()).to_string()).collect()
}

/// The labels of the parameters between two parentheses.
fn labels(list: &[Token]) -> Vec<String> {
    split(list)
        .iter()
        .map(|p| {
            let skip = usize::from(word(p.first()).starts_with('@'));
            match p.get(skip).map(|t| &t.tok) {
                Some(Tok::Ident(n)) => n.clone(),
                Some(Tok::In) => "in".into(),
                Some(Tok::For) => "for".into(),
                _ => String::new(),
            }
        })
        .collect()
}

/// Where the parentheses of the parameters or arguments open after the name
/// at `at`, if it has any.
fn after_name(tokens: &[Token], at: usize) -> Option<usize> {
    let mut open = at + 1;
    if is(tokens.get(open), &Tok::Lt) && !tokens[open].space_before {
        open = close_angle(tokens, open) + 1;
    }
    is(tokens.get(open), &Tok::LParen).then_some(open)
}

/// The methods named `build...` in the braces that open at `open`.
fn methods(tokens: &[Token], body: &Body, out: &mut Builder) {
    let mut i = body.open + 1;
    let (mut is_static, mut shown) = (false, false);
    while i < body.end {
        match &tokens[i].tok {
            Tok::LBrace => {
                i = close(tokens, i);
                (is_static, shown) = (false, false);
            }
            Tok::Ident(n) if n == "static" => is_static = true,
            Tok::Ident(n) if n == "public" => shown = true,
            Tok::Var | Tok::Let => (is_static, shown) = (false, false),
            Tok::Func if is_static => {
                let name = word(tokens.get(i + 1));
                if name.starts_with("build")
                    && let Some(open) = after_name(tokens, i + 1)
                {
                    let end = close(tokens, open);
                    let labels = labels(&tokens[open + 1..end]);
                    let labels: String =
                        labels.iter().map(|l| format!("{}:", if l.is_empty() { "_" } else { l })).collect();
                    if shown {
                        out.shown.insert(format!("{name}({labels})"));
                    }
                    out.methods.insert(format!("{name}({labels})"));
                    i = end;
                }
                (is_static, shown) = (false, false);
            }
            _ => {}
        }
        i += 1;
    }
}

/// Takes the marks of result builders out of `tokens`. Gives the builders
/// and what they are for.
pub fn find(tokens: &mut Vec<Token>) -> Result<Builders> {
    let mut found = Builders::default();
    // Those of the library, for as long as this takes.
    let own = tokens.len() - 1;
    if crate::regex::imports_builder(tokens) {
        let end = tokens[own].span;
        tokens.splice(own..own, quote(crate::regex::BUILDERS, end));
    }
    let library = own..tokens.len() - 1;
    let marked = |t: &Token| word(Some(t)) == "@resultBuilder" || word(Some(t)) == "@_functionBuilder";
    let mut marks: Vec<usize> = (0..tokens.len()).filter(|i| marked(&tokens[*i])).collect();
    if marks.is_empty() {
        return Ok(found);
    }
    let all = types(tokens);
    for &mark in &marks {
        let at = all.iter().find(|b| {
            b.open > mark
                && !b.extension
                && !tokens[mark + 1..b.open].iter().any(|t| matches!(t.tok, Tok::Func | Tok::Var))
        });
        // (In broken code the mark can stand after the name.)
        let named = |b: &&Body| tokens[mark + 1..b.open].iter().any(|t| word(Some(t)) == b.name);
        let Some(body) = at.filter(|b| !b.protocol).filter(named) else {
            let message = "'@resultBuilder' attribute cannot be applied to this declaration";
            return Err(Diagnostic::error(tokens[mark].span, message));
        };
        let mut builder = Builder::default();
        for outer in all.iter().filter(|b| b.open < mark && b.end > mark) {
            builder.path.push(outer.name.clone());
        }
        builder.path.push(body.name.clone());
        // Its own methods, and those of its extensions and protocols.
        let mut from = vec![body.name.clone()];
        let mut k = 0;
        while k < from.len() {
            let name = from[k].clone();
            for b in all.iter().filter(|b| b.name == name) {
                methods(tokens, b, &mut builder);
                for n in &b.inherits {
                    if !from.contains(n) {
                        from.push(n.clone());
                    }
                }
            }
            k += 1;
        }
        let before = &tokens[mark + 1..body.open];
        let at = before.iter().find(|t| word(Some(t)) == body.name).unwrap().span;
        let public = before.iter().any(|t| word(Some(t)) == "public");
        // The one that others would need and do not see.
        let hidden = if builder.has_any("buildBlock") {
            (!builder.shown.iter().any(|m| m.starts_with("buildBlock("))).then_some("buildBlock")
        } else {
            let both = ["buildPartialBlock(first:)", "buildPartialBlock(accumulated:next:)"];
            both.into_iter().find(|m| !builder.shown.contains(*m))
        };
        if !builder.has_any("buildBlock") && !builder.partial() {
            let message = "result builder must provide at least one static 'buildBlock' method, or both \
                           'buildPartialBlock(first:)' and 'buildPartialBlock(accumulated:next:)'";
            return Err(Diagnostic::error(at, message));
        }
        if let Some(hidden) = hidden.filter(|_| public) {
            let message = format!(
                "result builder must provide at least one static '{hidden}' as accessible as result builder type '{}' \
                 (which is public)",
                crate::modules::plain(&body.name)
            );
            return Err(Diagnostic::error(at, message));
        }
        found.all.insert(crate::modules::plain(&body.name).into_owned(), builder);
    }
    let mut takers = attributes(tokens, &all, &mut found, &mut marks)?;
    callable_values(tokens, &mut takers);
    calls(tokens, &takers, &mut found);
    marks.extend(library);
    // The marks are done with.
    marks.sort_unstable();
    marks.dedup();
    let mut newline = false;
    let mut k = 0;
    tokens.retain_mut(|t| {
        k += 1;
        if marks.binary_search(&(k - 1)).is_ok() {
            newline |= t.newline_before;
            return false;
        }
        t.newline_before |= std::mem::take(&mut newline);
        true
    });
    Ok(found)
}

/// The builder of the attribute at token `i`, and where it ends.
fn attribute(tokens: &[Token], i: usize, found: &Builders) -> Result<Option<(Use, usize)>> {
    let Some(name) = word(tokens.get(i)).strip_prefix('@') else { return Ok(None) };
    // `@Page.Lines`
    let (mut name, mut end) = (name.to_string(), i + 1);
    while is(tokens.get(end), &Tok::Dot) && !tokens[end].space_before {
        name = word(tokens.get(end + 1)).to_string();
        end += 2;
    }
    let name = crate::modules::plain(&name).into_owned();
    if !found.all.contains_key(&name) {
        return Ok(None);
    }
    let mut args = Vec::new();
    if is(tokens.get(end), &Tok::Lt) && !tokens[end].space_before {
        let last = close_angle(tokens, end);
        args = tokens[end..=last].to_vec();
        end = last + 1;
    }
    if is(tokens.get(end), &Tok::LParen) && !tokens[end].space_before {
        return Err(Diagnostic::error(tokens[i].span, "result builder attributes cannot have arguments"));
    }
    Ok(Some(((name, args), end)))
}

/// Finds what the builders are written at: bodies, and the functions that
/// take closures for them, by name.
fn attributes(
    tokens: &[Token],
    all: &[Body],
    found: &mut Builders,
    marks: &mut Vec<usize>,
) -> Result<HashMap<String, Vec<Vec<Param>>>> {
    let mut takers: HashMap<String, Vec<Vec<Param>>> = HashMap::new();
    let mut own: HashMap<usize, Use> = HashMap::new();
    let mut required: Vec<(String, String, Use)> = Vec::new();
    // By where the name of the property is.
    let mut stored: HashMap<usize, Use> = HashMap::new();
    let mut i = 0;
    while i < tokens.len() {
        let Some((builder, end)) = attribute(tokens, i, found)? else {
            i += 1;
            continue;
        };
        // (The file may end inside its type arguments.)
        let end = end.min(tokens.len() - 1);
        marks.extend(i..end);
        let mut k = end;
        while !matches!(tokens[k].tok, Tok::Func | Tok::Var | Tok::Let | Tok::Colon | Tok::Eof)
            && word(tokens.get(k)) != "subscript"
        {
            k += 1;
        }
        match tokens[k].tok {
            // A parameter: see below.
            Tok::Colon => _ = own.insert(i, builder),
            Tok::Eof => {
                let message = format!("expected a declaration after '@{}'", builder.0);
                return Err(Diagnostic::error(tokens[i].span, message));
            }
            _ => {
                let name = if word(tokens.get(k)) == "subscript" { k } else { k + 1 };
                let within = all.iter().rev().find(|b| b.open < i && b.end > i);
                match body_of(tokens, name) {
                    Some(open) if !within.is_some_and(|b| b.protocol) => {
                        found.bodies.insert(tokens[open].span.start, builder);
                    }
                    _ => {
                        let what = word(tokens.get(name)).to_string();
                        match within {
                            Some(b) if b.protocol => required.push((b.name.clone(), what, builder)),
                            // A property that the initializer of its struct takes.
                            Some(_) if tokens[k].tok != Tok::Func => _ = stored.insert(name, builder),
                            _ => {
                                let kind = if tokens[k].tok == Tok::Let { "constant" } else { "variable" };
                                let message = format!(
                                    "result builder attribute '{}' can only be applied to a {kind} if it defines a getter",
                                    builder.0
                                );
                                return Err(Diagnostic::error(tokens[i].span, message));
                            }
                        }
                    }
                }
            }
        }
        i = end;
    }
    // What a protocol has a builder for, in the types that say that they
    // conform to it.
    for (protocol, what, builder) in &required {
        for b in all.iter().filter(|b| !b.protocol && b.inherits.contains(protocol)) {
            let mut i = b.open + 1;
            while i < b.end {
                if matches!(tokens[i].tok, Tok::Func | Tok::Var)
                    && word(tokens.get(i + 1)) == what
                    && let Some(open) = body_of(tokens, i + 1)
                {
                    found.bodies.entry(tokens[open].span.start).or_insert(builder.clone());
                }
                i = if tokens[i].tok == Tok::LBrace { close(tokens, i) + 1 } else { i + 1 };
            }
        }
    }
    for (i, t) in tokens.iter().enumerate() {
        let name = match &t.tok {
            Tok::Func => word(tokens.get(i + 1)).to_string(),
            Tok::Init if !is(tokens.get(i.wrapping_sub(1)), &Tok::Dot) => {
                match all.iter().rev().find(|b| b.open < i && b.end > i) {
                    Some(b) => b.name.clone(),
                    None => continue,
                }
            }
            _ => continue,
        };
        let at = if t.tok == Tok::Func { i + 1 } else { i };
        let at = if is(tokens.get(at + 1), &Tok::Question) { at + 1 } else { at };
        let Some(open) = after_name(tokens, at) else { continue };
        let end = close(tokens, open);
        if !(open..end).any(|k| own.contains_key(&k)) {
            continue;
        }
        let mut generics = parameters(tokens, at);
        for b in all.iter().filter(|b| b.open < i && b.end > i) {
            generics.extend(all.iter().filter(|x| x.name == b.name).flat_map(|x| x.generics.clone()));
        }
        // `@Rows<T>`: where such a function is called, `T` is what the
        // statements say.
        let seen = |b: &Use| {
            let own = b.1.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if generics.contains(n)));
            (b.0.clone(), if own { Vec::new() } else { b.1.clone() })
        };
        let mut from = open + 1;
        let mut params = Vec::new();
        for p in split(&tokens[open + 1..end]) {
            let builder = (from..from + p.len()).find_map(|k| own.get(&k));
            let name = p.iter().position(|t| t.tok == Tok::Colon).unwrap_or(0);
            let mut start = 0;
            while start < name && (from..from + p.len()).contains(&(from + start)) && marks.contains(&(from + start)) {
                start += 1;
            }
            let label = word(p.get(start)).to_string();
            let function = p.iter().any(|t| t.tok == Tok::Arrow);
            if let Some(b) = builder
                && !function
                && !p[name..].iter().any(|t| matches!(&t.tok, Tok::Ident(n) if n.starts_with(char::is_uppercase)))
            {
                let message =
                    format!("result builder attribute '{}' can only be applied to a parameter of function type", b.0);
                return Err(Diagnostic::error(p[0].span, message));
            }
            params.push(Param { label, function: function || builder.is_some(), builder: builder.map(seen) });
            from += p.len() + 1;
        }
        // (Under the name of the type, which no function has.)
        if name == CALL_AS_FUNCTION
            && let Some(b) = all.iter().rev().find(|b| b.open < i && b.end > i)
        {
            takers.entry(format!("{name} {}", b.name)).or_default().push(params.clone());
        }
        takers.entry(name).or_default().push(params);
    }
    // Memberwise initializers.
    for b in all.iter().filter(|b| stored.keys().any(|k| b.open < *k && b.end > *k)) {
        let mut params = Vec::new();
        let mut i = b.open + 1;
        while i < b.end {
            let property = matches!(tokens[i].tok, Tok::Var | Tok::Let) && word(tokens.get(i - 1)) != "static";
            if property && body_of(tokens, i + 1).is_none() {
                let mut end = i + 1;
                while end < b.end && !tokens[end].newline_before && tokens[end].tok != Tok::Semi {
                    end += 1;
                }
                let builder = stored.get(&(i + 1)).cloned();
                let function = builder.is_some() || tokens[i..end].iter().any(|t| t.tok == Tok::Arrow);
                params.push(Param { label: word(tokens.get(i + 1)).to_string(), function, builder });
            }
            i = if tokens[i].tok == Tok::LBrace { close(tokens, i) + 1 } else { i + 1 };
        }
        if params.iter().any(|p| p.builder.is_some()) {
            takers.entry(b.name.clone()).or_default().push(params);
        }
    }
    Ok(takers)
}

/// Where the statements start that give the value of the function or variable
/// whose name is at `name`.
fn body_of(tokens: &[Token], name: usize) -> Option<usize> {
    let mut k = name + 1;
    if let Some(open) = after_name(tokens, name) {
        k = close(tokens, open) + 1;
    }
    loop {
        match &tokens.get(k)?.tok {
            Tok::LBrace => break,
            Tok::LParen | Tok::LBracket => k = close(tokens, k),
            Tok::Assign | Tok::Semi | Tok::RBrace | Tok::Eof | Tok::Var | Tok::Let | Tok::Func | Tok::Init => {
                return None;
            }
            Tok::Ident(n) if ["static", "subscript"].contains(&n.as_str()) => return None,
            _ => {}
        }
        k += 1;
    }
    // `{ get { ... } }`
    let end = close(tokens, k);
    let mut i = k + 1;
    while i < end {
        let accessor = matches!(word(tokens.get(i)), "get" | "set" | "willSet" | "didSet");
        if !accessor && i == k + 1 {
            return Some(k);
        }
        if word(tokens.get(i)) == "get" {
            let open = (i..end).find(|k| tokens[*k].tok == Tok::LBrace)?;
            return Some(open);
        }
        if is(tokens.get(i), &Tok::LBrace) {
            i = close(tokens, i);
        }
        i += 1;
    }
    (end == k + 1).then_some(k)
}

/// The type that the variable or parameter named at `i` has, as far as it is
/// written there: `let div = Tag("div")`, `div: Tag`.
fn written_type(tokens: &[Token], i: usize) -> &str {
    let next = &tokens[i + 1].tok;
    let declared = matches!(tokens.get(i.wrapping_sub(1)).map(|t| &t.tok), Some(Tok::Let | Tok::Var | Tok::Comma));
    match next {
        Tok::Colon => word(tokens.get(i + 2)),
        Tok::Assign
            if declared && matches!(tokens.get(i + 3).map(|t| &t.tok), Some(Tok::LParen | Tok::Dot | Tok::Lt)) =>
        {
            word(tokens.get(i + 2))
        }
        _ => "",
    }
}

/// The values that are called as functions with builders: the variables of
/// such types, added to `takers`, and the types.
fn callable_values(tokens: &[Token], takers: &mut HashMap<String, Vec<Vec<Param>>>) {
    if !takers.contains_key(CALL_AS_FUNCTION) {
        return;
    }
    for i in 0..tokens.len().saturating_sub(3) {
        let Tok::Ident(n) = &tokens[i].tok else { continue };
        let t = written_type(tokens, i);
        if !t.is_empty()
            && !takers.contains_key(n)
            && let Some(params) = takers.get(&format!("{CALL_AS_FUNCTION} {t}")).cloned()
        {
            takers.insert(n.clone(), params);
        }
    }
}

/// What the value in the parentheses that end at `end` takes when it is
/// called: `(div.id("a")) { ... }`.
fn called_value<'a>(
    tokens: &[Token],
    end: usize,
    takers: &'a HashMap<String, Vec<Vec<Param>>>,
) -> Option<&'a Vec<Vec<Param>>> {
    if !takers.contains_key(CALL_AS_FUNCTION) || !is(tokens.get(end + 1), &Tok::LBrace) {
        return None;
    }
    let mut depth = 0;
    let mut open = end;
    loop {
        match tokens[open].tok {
            Tok::RParen => depth += 1,
            Tok::LParen => depth -= 1,
            _ => {}
        }
        if depth == 0 {
            break;
        }
        open = open.checked_sub(1)?;
    }
    // (Not a call `f(x) { ... }`, and not the condition of `if (x) { ... }`.)
    let after_value = matches!(tokens.get(open.checked_sub(1)?)?.tok, Tok::Ident(_) | Tok::RParen | Tok::RBracket);
    if after_value && !tokens[open].newline_before {
        return None;
    }
    let mut depth = 0;
    for k in (0..=open).rev() {
        match tokens[k].tok {
            Tok::If | Tok::While | Tok::Guard | Tok::Switch | Tok::For if depth == 0 => return None,
            Tok::LParen | Tok::LBracket if k < open && depth == 0 => break,
            Tok::LBrace | Tok::RBrace | Tok::Semi if depth == 0 => break,
            Tok::LParen | Tok::LBracket if k < open => depth -= 1,
            Tok::RParen | Tok::RBracket => depth += 1,
            _ => {}
        }
        if depth == 0 && tokens[k].newline_before {
            break;
        }
    }
    let first = word(tokens.get(open + 1));
    takers.get(&format!("{CALL_AS_FUNCTION} {first}")).or_else(|| takers.get(first))
}

/// Whether the name at `i` is that of a type, which a body can follow:
/// `-> Page {`, `var all: Page {`, `extension Page {`.
fn names_type(tokens: &[Token], i: usize) -> bool {
    let declares = |k: usize| {
        let t = tokens.get(i.wrapping_sub(k));
        is(t, &Tok::Var) || is(t, &Tok::Struct) || is(t, &Tok::Enum) || word(t) == "class"
    };
    let before = tokens.get(i.wrapping_sub(1));
    is(before, &Tok::Arrow) || word(before) == "extension" || is(before, &Tok::Colon) && declares(3)
}

/// Finds the closures that the calls of `takers` give them.
fn calls(tokens: &[Token], takers: &HashMap<String, Vec<Vec<Param>>>, found: &mut Builders) {
    if takers.is_empty() {
        return;
    }
    for i in 0..tokens.len() {
        let before = tokens.get(i.wrapping_sub(1));
        let all = match &tokens[i].tok {
            Tok::Ident(n) if !is(before, &Tok::Func) && !names_type(tokens, i) => takers.get(n.trim_start_matches('.')),
            // `.init(...)`, `self.init(...)`
            Tok::Init if is(before, &Tok::Dot) => None,
            Tok::RParen => called_value(tokens, i, takers),
            _ => None,
        };
        let Some(all) = all else { continue };
        // The closures in parentheses with the labels of all arguments, and
        // those after them.
        let mut inside: Vec<(String, Option<usize>)> = Vec::new();
        let mut end = i;
        if let Some(open) = after_name(tokens, i) {
            end = close(tokens, open);
            let mut from = open + 1;
            for a in split(&tokens[open + 1..end]) {
                let labeled = is(a.get(1), &Tok::Colon);
                let at = if labeled { 2 } else { 0 };
                let label = if labeled { word(a.first()).to_string() } else { String::new() };
                inside.push((label, is(a.get(at), &Tok::LBrace).then_some(from + at)));
                from += a.len() + 1;
            }
        } else if is(tokens.get(i + 1), &Tok::Lt) && !tokens[i + 1].space_before {
            end = close_angle(tokens, i + 1);
        }
        let mut after: Vec<(String, usize)> = Vec::new();
        if is(tokens.get(end + 1), &Tok::LBrace) && !tokens[end + 1].newline_before {
            after.push((String::new(), end + 1));
            end = close(tokens, end + 1);
            while is(tokens.get(end + 2), &Tok::Colon) && is(tokens.get(end + 3), &Tok::LBrace) {
                after.push((word(tokens.get(end + 1)).to_string(), end + 3));
                end = close(tokens, end + 3);
            }
        }
        'overloads: for params in all {
            let label = |p: &Param| if p.label == "_" { String::new() } else { p.label.clone() };
            let mut given = vec![false; params.len()];
            let mut bodies = Vec::new();
            let mut next = 0;
            for (l, closure) in &inside {
                let Some(k) = (next..params.len()).find(|k| label(&params[*k]) == *l) else { continue 'overloads };
                given[k] = true;
                next = k + 1;
                bodies.extend(closure.map(|c| (k, c)));
            }
            for (j, (l, at)) in after.iter().enumerate() {
                let fits =
                    |k: &usize| !given[*k] && if j == 0 { params[*k].function } else { label(&params[*k]) == *l };
                let Some(k) = (0..params.len()).find(fits) else { continue 'overloads };
                given[k] = true;
                bodies.push((k, *at));
            }
            for (k, at) in bodies {
                if let Some(b) = &params[k].builder {
                    found.bodies.insert(tokens[at].span.start, b.clone());
                }
            }
            break;
        }
    }
}

/// What gives the builder the value of branch `index` of `count`: the
/// labels of the calls of `buildEither`, the innermost first.
pub fn either_path(index: usize, count: usize) -> Vec<&'static str> {
    let (mut path, mut max) = (index, count - 1);
    let mut out = Vec::new();
    while max != 0 {
        // (Nothing on the way to the last one where it needs none.)
        if path != max || max & 1 == 1 {
            out.push(if path & 1 == 1 { "second" } else { "first" });
        }
        path >>= 1;
        max >>= 1;
    }
    out
}

fn name(n: &str, at: Span) -> Expr {
    Expr::new(ExprKind::Name(n.to_string()), at)
}

fn stmt(kind: StmtKind, span: Span) -> Stmt {
    Stmt { kind, span }
}

fn variable(mutable: bool, name: String, init: Option<Expr>, at: Span) -> Stmt {
    stmt(StmtKind::VarDecl { mutable, name, name_span: at, ty: None, init, resolved: Type::Unknown }, at)
}

/// Whether one of the statements says what the function returns.
fn returns(stmts: &[Stmt]) -> bool {
    stmts.iter().any(|s| match &s.kind {
        StmtKind::Return(_) => true,
        StmtKind::If { then, els, .. } => returns(&then.stmts) || els.as_ref().is_some_and(|b| returns(&b.stmts)),
        StmtKind::Guard { els, .. } => returns(&els.stmts),
        StmtKind::Switch { cases, .. } => cases.iter().any(|c| returns(&c.body.stmts)),
        StmtKind::RepeatWhile { body, .. }
        | StmtKind::While { body, .. }
        | StmtKind::ForRange { body, .. }
        | StmtKind::ForEach { body, .. }
        | StmtKind::Block(body) => returns(&body.stmts),
        StmtKind::DoCatch { body, catches, .. } => {
            returns(&body.stmts) || catches.iter().any(|c| returns(&c.body.stmts))
        }
        StmtKind::Labeled { body, .. } => returns(std::slice::from_ref(body)),
        _ => false,
    })
}

/// A builder in use: how it is written, and what it can do.
struct Making {
    base: Expr,
    builder: Builder,
    name: String,
}

impl Making {
    /// `Lines.buildEither(first: value)`
    fn call(&self, method: &str, args: Vec<(&str, Expr)>, at: Span) -> Expr {
        let mut base = self.base.clone();
        base.span = at;
        let args = args
            .into_iter()
            .map(|(label, value)| Arg { label: (!label.is_empty()).then(|| label.to_string()), value })
            .collect();
        let callee = Callee::Method(Box::new(base), method.to_string(), at);
        Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, at)
    }

    fn unsupported(&self, s: &Stmt) -> Diagnostic {
        let what = match s.kind {
            StmtKind::LocalFunc(_) => "a declaration",
            _ => "control flow statement",
        };
        let message = format!("closure containing {what} cannot be used with result builder '{}'", self.name);
        Diagnostic::error(s.span, message)
    }

    fn missing(&self, s: &Stmt, methods: &str, what: &str) -> Diagnostic {
        self.unsupported(s)
            .with_note(format!("add {methods} to the result builder '{}' to add support for {what}", self.name))
    }
}

/// Whether `b` is `else if ...`, not `else { if ... }`.
fn is_else_if(tokens: &[Token], b: &Block) -> bool {
    let [Stmt { kind: StmtKind::If { .. }, span }] = b.stmts.as_slice() else { return false };
    let i = tokens.partition_point(|t| t.span.start < span.start);
    i > 0 && tokens[i - 1].tok == Tok::Else
}

/// The branches of an `if` with those of the ones after its `else`, or of a
/// `switch`.
fn branches<'a>(s: &'a mut Stmt, chain: &dyn Fn(&Block) -> bool, out: &mut Vec<&'a mut Block>) -> bool {
    match &mut s.kind {
        StmtKind::If { then, els, .. } => {
            out.push(then);
            let Some(b) = els else { return false };
            if chain(b) {
                return branches(&mut b.stmts[0], chain, out);
            }
            out.push(b);
            true
        }
        StmtKind::Switch { cases, .. } => {
            out.extend(cases.iter_mut().map(|c| &mut c.body));
            true
        }
        _ => unreachable!("only 'if' and 'switch' have branches"),
    }
}

/// `{ fatalError() }`, whose `Never` is what every builder takes.
fn is_fatal(body: &[Stmt]) -> bool {
    matches!(body, [Stmt { kind: StmtKind::Expr(e), .. }]
        if matches!(&e.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "fatalError"))
}

impl Parser {
    /// The body of a function or closure whose `{` is at `open`, with what
    /// its builder makes of it if it has one.
    pub(super) fn built_body(&mut self, open: Span, body: Block) -> Result<Block> {
        let Some((name, args)) = self.builders.bodies.get(&open.start) else { return Ok(body) };
        if returns(&body.stmts) || is_fatal(&body.stmts) {
            return Ok(body);
        }
        let (name, args) = (name.clone(), args.clone());
        let builder = self.builders.all[&name].clone();
        let mut base = Expr::new(ExprKind::Name(builder.path[0].clone()), open);
        for part in &builder.path[1..] {
            base = Expr::new(ExprKind::Member(Box::new(base), part.clone(), open), open);
        }
        if !args.is_empty() {
            let mut tokens = crate::wrappers::quote(builder.path.last().unwrap(), open);
            tokens.extend(args);
            tokens.push(self.toks.last().unwrap().clone());
            let saved = (std::mem::replace(&mut self.toks, tokens), std::mem::take(&mut self.pos));
            let ty = self.type_ref();
            (self.toks, self.pos) = saved;
            base = Expr::new(ExprKind::TypeExpr(ty?), open);
        }
        let making = Making { base, builder, name };
        let mut out = Vec::new();
        let mut value = self.built(&making, body.stmts, open, &mut out)?;
        if making.builder.has("buildFinalResult(_:)") {
            value = making.call("buildFinalResult", vec![("", value)], open);
        }
        out.push(stmt(StmtKind::Return(Some(value)), open));
        Ok(Block { stmts: out })
    }

    fn built_name(&mut self) -> String {
        self.built += 1;
        format!("$built{}", self.built)
    }

    /// Keeps `value` in a constant.
    fn held(&mut self, value: Expr, out: &mut Vec<Stmt>) -> Expr {
        let n = self.built_name();
        let at = value.span;
        out.push(variable(false, n.clone(), Some(value), at));
        name(&n, at)
    }

    /// What the builder makes of the values of `stmts`, which go to `out`.
    fn built(&mut self, m: &Making, stmts: Vec<Stmt>, at: Span, out: &mut Vec<Stmt>) -> Result<Expr> {
        let mut values = Vec::new();
        let mut of_variable = false;
        for s in stmts {
            // (`let x = if ...` is two statements.)
            let assigns = std::mem::take(&mut of_variable);
            let span = s.span;
            match s.kind {
                StmtKind::VarDecl { name_span, .. } if self.branch_vars.contains(&name_span.start) => {
                    of_variable = true;
                    out.push(s);
                }
                StmtKind::VarDecl { .. } | StmtKind::TupleDecl { .. } | StmtKind::Throw(_) => out.push(s),
                // Something that is there for a declaration, such as `struct`.
                StmtKind::Block(b) if b.stmts.is_empty() && !self.is_do(span) => {}
                StmtKind::If { .. } | StmtKind::Switch { .. } if assigns => out.push(s),
                StmtKind::Expr(e) => {
                    let e = match m.builder.has("buildExpression(_:)") {
                        true => {
                            let at = e.span;
                            m.call("buildExpression", vec![("", e)], at)
                        }
                        false => e,
                    };
                    values.push(self.held(e, out));
                }
                StmtKind::Assign { .. } if m.builder.has("buildExpression(_:)") => {
                    out.push(s);
                    let unit = Expr::new(ExprKind::Tuple(Vec::new()), span);
                    let e = m.call("buildExpression", vec![("", unit)], span);
                    values.push(self.held(e, out));
                }
                StmtKind::Block(b) => {
                    let n = self.built_var(span, out);
                    let mut inner = Vec::new();
                    let value = self.built(m, b.stmts, span, &mut inner)?;
                    inner.push(assign(&n, AssignOp::Assign, value));
                    out.push(stmt(StmtKind::Block(Block { stmts: inner }), span));
                    values.push(name(&n, span));
                }
                StmtKind::If { .. } | StmtKind::Switch { .. } => {
                    let v = self.built_branches(m, s, out)?;
                    values.push(v);
                }
                StmtKind::ForRange { .. } | StmtKind::ForEach { .. } => {
                    let v = self.built_loop(m, s, out)?;
                    values.push(v);
                }
                StmtKind::LocalFunc(ref f) if self.token_at(span).is_some_and(|t| t.tok != Tok::Func) => {
                    let message = "cannot declare local computed variable in result builder";
                    return Err(Diagnostic::error(f.name_span, message));
                }
                _ => return Err(m.unsupported(&s)),
            }
        }
        if m.builder.partial() && !values.is_empty() {
            let mut values = values.into_iter();
            let first = m.call("buildPartialBlock", vec![("first", values.next().unwrap())], at);
            let mut all = self.held(first, out);
            for v in values {
                let next = m.call("buildPartialBlock", vec![("accumulated", all), ("next", v)], at);
                all = self.held(next, out);
            }
            return Ok(all);
        }
        if !m.builder.has_any("buildBlock") {
            let message = format!("result builder '{}' does not implement any 'buildBlock' for this", m.name);
            return Err(Diagnostic::error(at, message));
        }
        Ok(m.call("buildBlock", values.into_iter().map(|v| ("", v)).collect(), at))
    }

    /// A variable that the statement after it gives its type and value.
    fn built_var(&mut self, at: Span, out: &mut Vec<Stmt>) -> String {
        let n = self.built_name();
        self.branch_vars.push(at.start);
        out.push(variable(false, n.clone(), None, at));
        n
    }

    /// Whether a `do` stands at `at`.
    fn is_do(&self, at: Span) -> bool {
        self.token_at(at).is_some_and(|t| word(Some(t)) == "do")
    }

    fn token_at(&self, at: Span) -> Option<&Token> {
        let i = self.toks.partition_point(|t| t.span.start < at.start);
        self.toks.get(i).filter(|t| t.span.start == at.start)
    }

    fn built_branches(&mut self, m: &Making, mut s: Stmt, out: &mut Vec<Stmt>) -> Result<Expr> {
        let at = s.span;
        let toks = std::mem::take(&mut self.toks);
        let chain = |b: &Block| is_else_if(&toks, b);
        // Where `#available` stands and which branch it is about.
        let mut limited = Vec::new();
        let mut next = Some(&s);
        while let Some(Stmt { kind: StmtKind::If { conds, els, .. }, .. }) = next {
            let which = conds.iter().find_map(|c| match c {
                Cond::Expr(Expr { kind: ExprKind::Bool(_), span, .. }) => {
                    let i = toks.partition_point(|t| t.span.start < span.start);
                    match word(toks.get(i)) {
                        "#available" => Some(true),
                        "#unavailable" => Some(false),
                        _ => None,
                    }
                }
                _ => None,
            });
            limited.push(which == Some(true));
            next = els.as_ref().filter(|b| chain(b)).map(|b| &b.stmts[0]);
            if next.is_none() && els.is_some() {
                limited.push(which == Some(false));
            }
        }
        let is_switch = matches!(s.kind, StmtKind::Switch { .. });
        let mut all = Vec::new();
        let whole = branches(&mut s, &chain, &mut all);
        let count = all.len();
        let bodies: Vec<Block> = all.into_iter().map(|b| std::mem::replace(b, Block { stmts: Vec::new() })).collect();
        self.toks = toks;
        let optional = match (m.builder.has("buildOptional(_:)"), m.builder.has("buildIf(_:)")) {
            (true, _) => "buildOptional",
            (_, true) => "buildIf",
            _ if !whole => {
                let what = "'if' statements without an 'else'";
                return Err(m.missing(&s, "'buildOptional(_:)'", what));
            }
            _ => "",
        };
        let either = m.builder.has("buildEither(first:)") && m.builder.has("buildEither(second:)");
        if count == 0 || count > 1 && !either {
            let what = "'if'-'else' and 'switch'";
            return Err(m.missing(&s, "'buildEither(first:)' and 'buildEither(second:)'", what));
        }
        let n = self.built_var(at, out);
        let mut made = Vec::new();
        for (i, b) in bodies.into_iter().enumerate() {
            let from = b.stmts.first().map_or(at, |s| s.span);
            let mut inner = Vec::new();
            let mut value = self.built(m, b.stmts, from, &mut inner)?;
            value = self.held(value, &mut inner);
            if !is_switch && limited[i] && m.builder.has("buildLimitedAvailability(_:)") {
                value = m.call("buildLimitedAvailability", vec![("", value)], from);
            }
            for label in either_path(i, count) {
                value = m.call("buildEither", vec![(label, value)], from);
            }
            if !whole {
                value = m.call(optional, vec![("", value)], from);
            }
            inner.push(assign(&n, AssignOp::Assign, value));
            made.push(Block { stmts: inner });
        }
        let toks = std::mem::take(&mut self.toks);
        let chain = |b: &Block| is_else_if(&toks, b);
        let mut all = Vec::new();
        branches(&mut s, &chain, &mut all);
        for (b, made) in all.into_iter().zip(made) {
            *b = made;
        }
        self.toks = toks;
        if !whole {
            let nil = Expr::new(ExprKind::Nil, at);
            let none = assign(&n, AssignOp::Assign, m.call(optional, vec![("", nil)], at));
            let mut last = &mut s;
            loop {
                let StmtKind::If { els, .. } = &mut last.kind else { unreachable!() };
                if els.is_none() {
                    *els = Some(Block { stmts: vec![none] });
                    break;
                }
                last = &mut els.as_mut().unwrap().stmts[0];
            }
        }
        out.push(s);
        Ok(name(&n, at))
    }

    /// `for x in xs { x }` puts what its body gives in an array.
    fn built_loop(&mut self, m: &Making, mut s: Stmt, out: &mut Vec<Stmt>) -> Result<Expr> {
        if !m.builder.has("buildArray(_:)") {
            return Err(m.missing(&s, "'buildArray(_:)'", "'for'..'in' loops"));
        }
        let at = s.span;
        let all = self.built_name();
        self.branch_vars.push(at.start);
        out.push(variable(true, all.clone(), Some(Expr::new(ExprKind::ArrayLit(Vec::new()), at)), at));
        let (StmtKind::ForRange { body, .. } | StmtKind::ForEach { body, .. }) = &mut s.kind else { unreachable!() };
        let mut stmts = std::mem::take(&mut body.stmts);
        // What takes the element apart and `where` come first.
        let of_loop = stmts
            .iter()
            .take_while(|s| match &s.kind {
                StmtKind::If { then: b, .. } | StmtKind::Guard { els: b, .. } => {
                    matches!(b.stmts.as_slice(), [Stmt { kind: StmtKind::Continue(None), span }] if *span == s.span)
                }
                StmtKind::VarDecl { init: Some(e), .. } => {
                    let e = if let ExprKind::Cast { value, .. } = &e.kind { value } else { e };
                    matches!(&e.kind, ExprKind::Name(n) if n.starts_with("$element"))
                }
                _ => false,
            })
            .count();
        let rest = stmts.split_off(of_loop);
        let value = self.built(m, rest, at, &mut stmts)?;
        let list = Expr::new(ExprKind::ArrayLit(vec![value]), at);
        stmts.push(assign(&all, AssignOp::Compound(BinOp::Add), list));
        body.stmts = stmts;
        out.push(s);
        let value = m.call("buildArray", vec![("", name(&all, at))], at);
        Ok(self.held(value, out))
    }
}

fn assign(to: &str, op: AssignOp, value: Expr) -> Stmt {
    let at = value.span;
    stmt(StmtKind::Assign { target: name(to, at), op, value }, at)
}
