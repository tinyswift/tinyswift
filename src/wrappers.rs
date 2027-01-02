//! Property wrappers. `@Clamped(0...9) var x: Int = 3` is read as
//!
//! ```swift
//! var _x: Clamped<Int> = Clamped<Int>(wrappedValue: 3, 0...9)
//! var x: Int { get { _x.wrappedValue } set { _x.wrappedValue = newValue } }
//! ```
//!
//! and a property `$x` for `_x.projectedValue` if there is one. This finds
//! the declarations of the wrappers and makes those tokens; the parser (see
//! `Parser::wrapped`) puts them in the place of the variable, gives the
//! struct its memberwise initializer, and turns `x = v` in an initializer
//! into `_x = Clamped<Int>(wrappedValue: v, 0...9)`. As
//! selfhost/wrappers.swift.

use crate::ast::BinOp;
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{Tok, Token};
use std::collections::HashMap;

/// `wrappedValue` or `projectedValue` of a wrapper.
#[derive(Clone, Debug, Default)]
pub struct Value {
    found: bool,
    /// Its type as written; empty if it is not.
    ty: Vec<Token>,
    settable: bool,
    /// Setting it does not change the wrapper.
    nonmutating: bool,
    /// Reading it may change the wrapper.
    mutating: bool,
    /// Where its getter says that it throws or waits.
    effect: Option<Span>,
}

/// A type marked `@propertyWrapper`.
#[derive(Clone, Debug, Default)]
pub struct Wrapper {
    name: String,
    generics: Vec<String>,
    value: Value,
    projected: Option<Value>,
    /// The labels of its initializers, each with whether there is a default.
    inits: Vec<Vec<(String, bool)>>,
}

/// A variable that has a wrapper, as written.
#[derive(Clone, Debug, Default)]
pub struct Wrapped {
    pub name: String,
    /// Where the attribute and the name are.
    pub at: Span,
    pub name_span: Span,
    /// `static` and the like.
    pub modifiers: Vec<Token>,
    /// `<Int>` and `(0...9)` after the attribute's name, without brackets.
    pub type_args: Option<Vec<Token>>,
    pub args: Option<Vec<Token>>,
    /// The type and the initial value.
    pub ty: Vec<Token>,
    pub init: Option<Vec<Token>>,
    /// The getter and setter that its observers make, where the value is
    /// called as `observers::marker` says.
    pub observers: Vec<Token>,
    /// The wrappers after the first: `@B(1)` in `@A @B(1) var x: Int`, which
    /// is in an `A<B<Int>>`.
    pub inner: Vec<Inner>,
}

/// One more wrapper of a variable, as written.
#[derive(Clone, Debug)]
pub struct Inner {
    pub wrapper: Wrapper,
    pub type_args: Option<Vec<Token>>,
    pub args: Option<Vec<Token>>,
}

/// How the variable of a wrapper starts.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Start {
    /// With the value given to the variable.
    Value,
    /// As the attribute says, or as the wrapper starts without any.
    Own,
    /// With the first value that an initializer gives it.
    Later,
}

/// What stands for a wrapped variable.
pub struct Made {
    pub tokens: Vec<Token>,
    pub start: Start,
    /// `Clamped<Int>(wrappedValue: $value, 0...9)`
    pub from_value: Vec<Token>,
}

/// What may stand before the declaration of a type.
pub const BEFORE: [&str; 9] =
    ["public", "package", "internal", "fileprivate", "private", "open", "final", "indirect", "nonisolated"];

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(t: Option<&Token>, tok: &Tok) -> bool {
    t.is_some_and(|t| t.tok == *tok)
}

/// `text` as tokens that stand at `at`.
pub fn quote(text: &str, at: Span) -> Vec<Token> {
    let mut all = crate::lexer::lex(text).expect("plain tokens");
    all.pop();
    // (The start of a text counts as after a new line.)
    (all[0].space_before, all[0].newline_before) = (false, false);
    for t in &mut all {
        t.span = at;
        // (Names with `$` are for the compiler and the properties here.)
        if let Tok::Ident(n) = &mut t.tok
            && let Some(rest) = n.strip_prefix("ts__")
        {
            *n = format!("${rest}");
        }
    }
    all
}

/// Where the bracket that is open at `from` closes.
pub fn close(tokens: &[Token], from: usize) -> usize {
    let mut depth = 0;
    for (k, t) in tokens.iter().enumerate().skip(from) {
        match t.tok {
            Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
            Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
            _ => {}
        }
        if depth == 0 {
            return k;
        }
    }
    tokens.len() - 1
}

/// Where the `<` at `from` closes.
pub fn close_angle(tokens: &[Token], from: usize) -> usize {
    let mut depth = 0;
    for (k, t) in tokens.iter().enumerate().skip(from) {
        match t.tok {
            Tok::Lt => depth += 1,
            Tok::Gt => depth -= 1,
            Tok::Op(BinOp::Shr) => depth -= 2,
            _ => {}
        }
        if depth <= 0 {
            return k;
        }
    }
    tokens.len() - 1
}

const TASK_LOCAL: &str = "@propertyWrapper final class TaskLocal<Value> { init(wrappedValue: Value) {} \
    var wrappedValue: Value { x } var projectedValue: TaskLocal<Value> { self } }";

const WEAK: &str = "@propertyWrapper struct __Weakly<T> { init(wrappedValue: T?) {} \
    var wrappedValue: T? { get { x } set { } } }";
const UNOWNED: &str = "@propertyWrapper struct __Unownedly<T> { init(wrappedValue: T) {} \
    var wrappedValue: T { get { x } set { } } }";

/// What braces are around.
#[derive(Clone, Copy, Default, PartialEq)]
enum Inside {
    Struct,
    OtherType,
    #[default]
    Code,
}

/// The type of the object `name`, where it is plain to see in what comes
/// before `end`: `let name: C`, `(name: C)` or `let name = C(...)`.
fn plain_type_of(tokens: &[Token], name: &str, end: usize) -> Vec<Token> {
    for k in (1..end.saturating_sub(2)).rev() {
        if word(tokens.get(k)) != name {
            continue;
        }
        let variable = matches!(tokens[k - 1].tok, Tok::Let | Tok::Var);
        let parameter = matches!(tokens[k - 1].tok, Tok::LParen | Tok::Comma | Tok::Underscore | Tok::Ident(_));
        let value = variable && is(tokens.get(k + 1), &Tok::Assign);
        let upper = word(tokens.get(k + 2)).starts_with(char::is_uppercase);
        if !upper || !(value || (variable || parameter) && is(tokens.get(k + 1), &Tok::Colon)) {
            continue;
        }
        let mut last = k + 3;
        if is(tokens.get(last), &Tok::Lt) {
            while last < end && !is(tokens.get(last), &Tok::Gt) {
                last += 1;
            }
            last += 1;
        }
        if last < end && (!value || is(tokens.get(last), &Tok::LParen)) {
            return tokens[k + 2..last].to_vec();
        }
    }
    Vec::new()
}

/// Makes `weak var x: C?` that is no property of a class
/// `@__Weakly var x: C? = nil`, a wrapper of the library (in
/// `sema/more.swift`), and `unowned let y: C` `@__Unownedly var y: C`.
/// Whether there are some of each.
fn weak_variables(tokens: &mut Vec<Token>) -> (bool, bool) {
    let mut open: Vec<Inside> = Vec::new();
    let mut next = Inside::Code;
    let mut found = Vec::new();
    let mut some = (false, false);
    for (k, t) in tokens.iter().enumerate() {
        match &t.tok {
            Tok::Struct => next = Inside::Struct,
            Tok::Enum => next = Inside::OtherType,
            Tok::Func | Tok::Var | Tok::Let => next = Inside::Code,
            Tok::LBrace => open.push(std::mem::take(&mut next)),
            Tok::RBrace => _ = open.pop(),
            Tok::Ident(n)
                if (n == "weak" || n == "unowned")
                    && open.last() != Some(&Inside::OtherType)
                    && !(k > 0 && word(tokens.get(k - 1)) == "static") =>
            {
                // (`weak private(set) var`, too.)
                let mut i = k + 1;
                while BEFORE.contains(&word(tokens.get(i))) {
                    i += if is(tokens.get(i + 1), &Tok::LParen) { 4 } else { 1 };
                }
                let weak = n == "weak";
                if is(tokens.get(i), &Tok::Var) || !weak && is(tokens.get(i), &Tok::Let) {
                    found.push((k, i));
                    some = (some.0 || weak, some.1 || !weak);
                }
            }
            Tok::Ident(n) if ["class", "actor", "protocol", "extension"].contains(&n.as_str()) => {
                next = Inside::OtherType;
            }
            Tok::Init => next = Inside::Code,
            Tok::Ident(n) if n == "subscript" || n == "deinit" => next = Inside::Code,
            _ => {}
        }
    }
    for &(k, var) in found.iter().rev() {
        let weak = word(tokens.get(k)) == "weak";
        tokens[var].tok = Tok::Var;
        // `= nil`, unless it has a value.
        let mut end = var + 1;
        let mut depth = 0;
        while end < tokens.len() - 1 {
            let t = &tokens[end];
            match t.tok {
                Tok::LParen | Tok::LBracket | Tok::Lt => depth += 1,
                Tok::RParen | Tok::RBracket | Tok::Gt => depth -= 1,
                _ => {}
            }
            if depth == 0 && (t.newline_before || matches!(t.tok, Tok::Assign | Tok::Semi | Tok::RBrace | Tok::LBrace))
            {
                break;
            }
            end += 1;
        }
        if weak && !is(tokens.get(end), &Tok::Assign) {
            let at = tokens[end - 1].span;
            tokens.splice(end..end, quote("= nil", at));
        }
        // `weak var x = y`
        if end == var + 2 && is(tokens.get(end), &Tok::Assign) {
            let ends = tokens.get(end + 2).is_none_or(|t| t.newline_before || matches!(t.tok, Tok::Semi | Tok::RBrace));
            let mut of = match &tokens[end + 1].tok {
                Tok::Ident(n) if ends => plain_type_of(tokens, n, k),
                _ => Vec::new(),
            };
            if !of.is_empty() {
                let at = tokens[end - 1].span;
                for t in &mut of {
                    t.span = at;
                }
                of.extend(if weak { quote("?", at) } else { Vec::new() });
                of.splice(0..0, quote(":", at));
                tokens.splice(end..end, of);
            }
        }
        let mut mark =
            Token { tok: Tok::Ident(if weak { "@__Weakly" } else { "@__Unownedly" }.into()), ..tokens[k].clone() };
        if tokens.remove(k).newline_before {
            tokens[k].newline_before = true;
        }
        // Before `private` and the like.
        let mut first = k;
        while first > 0 && !tokens[first].newline_before {
            let before = word(tokens.get(first - 1));
            if BEFORE.contains(&before) {
                first -= 1;
            } else if is(tokens.get(first - 1), &Tok::RParen) && first > 3 && word(tokens.get(first - 2)) == "set" {
                first -= 4;
            } else {
                break;
            }
        }
        mark.newline_before = std::mem::take(&mut tokens[first].newline_before);
        tokens.insert(first, mark);
    }
    some
}

/// Whether `tokens` have variables marked with the library's `@TaskLocal`.
pub fn uses_task_locals(tokens: &[Token]) -> bool {
    tokens.iter().any(|t| word(Some(t)) == "@TaskLocal")
        && !tokens.windows(2).any(|w| {
            word(w.get(1)) == "TaskLocal" && (matches!(w[0].tok, Tok::Struct | Tok::Enum) || word(w.first()) == "class")
        })
}

/// The type of the value `init` where it is plain to see: a literal, or a
/// call of the type's initializer.
fn plain_type(init: &[Token]) -> Option<Vec<Token>> {
    let name = match &init.first()?.tok {
        Tok::Int(_) => "Int",
        Tok::Float(_) => "Double",
        Tok::Str(_) => "String",
        Tok::True | Tok::False => "Bool",
        Tok::Ident(n)
            if n.starts_with(|c: char| c.is_uppercase())
                && is(init.get(1), &Tok::LParen)
                && close(init, 1) == init.len() - 1 =>
        {
            return Some(init[..1].to_vec());
        }
        _ => return None,
    };
    (init.len() == 1).then(|| quote(name, init[0].span))
}

/// Takes the marks `@propertyWrapper` out of `tokens` and says what the
/// types that have them are like, by name.
pub fn find(tokens: &mut Vec<Token>) -> Result<HashMap<String, Wrapper>> {
    let mut found: HashMap<String, Wrapper> = HashMap::new();
    for (k, t) in tokens.iter().enumerate().skip(1) {
        if let Tok::Ident(n) = &t.tok
            && n.starts_with('$')
            && !n[1..].starts_with(|c: char| c.is_ascii_digit())
            && (matches!(tokens[k - 1].tok, Tok::Var | Tok::Let | Tok::Func | Tok::Struct | Tok::Enum)
                || word(tokens.get(k - 1)) == "class")
        {
            return Err(Diagnostic::error(t.span, format!("cannot declare entity named '{n}'")));
        }
    }
    if uses_task_locals(tokens) {
        // (The library's, in `sema/task_locals.swift`.)
        found = find(&mut crate::lexer::lex(TASK_LOCAL)?)?;
    }
    let (weak, unowned) = weak_variables(tokens);
    for text in [WEAK].iter().filter(|_| weak).chain([UNOWNED].iter().filter(|_| unowned)) {
        found.extend(find(&mut crate::lexer::lex(text)?)?);
    }
    let marks: Vec<Span> = tokens.iter().filter(|t| word(Some(t)) == "@propertyWrapper").map(|t| t.span).collect();
    if marks.is_empty() {
        return Ok(found);
    }
    let mut newline = false;
    tokens.retain_mut(|t| {
        if marks.contains(&t.span) {
            newline |= t.newline_before;
            return false;
        }
        t.newline_before |= std::mem::take(&mut newline);
        true
    });
    for mark in marks {
        let mut i = tokens.partition_point(|t| t.span.start < mark.start);
        // Other attributes, `public` and `final`.
        loop {
            let attribute = word(tokens.get(i)).starts_with('@');
            if attribute && is(tokens.get(i + 1), &Tok::LParen) && !tokens[i + 1].space_before {
                i = close(tokens, i + 1);
            } else if !attribute && !BEFORE.contains(&word(tokens.get(i))) {
                break;
            }
            i += 1;
        }
        let nominal = matches!(tokens[i].tok, Tok::Struct | Tok::Enum) || word(tokens.get(i)) == "class";
        let name = word(tokens.get(i + 1)).to_string();
        if !nominal || name.is_empty() {
            let message = "'@propertyWrapper' attribute cannot be applied to this declaration";
            return Err(Diagnostic::error(mark, message));
        }
        let in_class = word(tokens.get(i)) == "class";
        let mut wrapper = Wrapper { name: name.clone(), ..Wrapper::default() };
        let at = tokens[i + 1].span;
        i += 2;
        if is(tokens.get(i), &Tok::Lt) {
            let end = close_angle(tokens, i);
            let mut k = i + 1;
            while k < end {
                wrapper.generics.push(word(tokens.get(k)).to_string());
                while k < end && tokens[k].tok != Tok::Comma {
                    k += 1;
                }
                k += 1;
            }
            i = end;
        }
        while i < tokens.len() - 1 && tokens[i].tok != Tok::LBrace {
            i += 1;
        }
        let mut stored = Vec::new();
        members(tokens, i, in_class, &mut wrapper, &mut stored);
        if wrapper.inits.is_empty() {
            wrapper.inits.push(stored);
        }
        for k in 0..tokens.len() {
            if word(tokens.get(k)) == "extension" && word(tokens.get(k + 1)) == name {
                let mut open = k;
                while open < tokens.len() - 1 && tokens[open].tok != Tok::LBrace {
                    open += 1;
                }
                members(tokens, open, in_class, &mut wrapper, &mut Vec::new());
            }
        }
        if wrapper.value.found && wrapper.value.ty.is_empty() {
            let message = "'wrappedValue' of a property wrapper needs a type annotation here";
            return Err(Diagnostic::error(at, message));
        }
        if !wrapper.value.found {
            let message = format!(
                "property wrapper type '{}' does not contain a non-static property named 'wrappedValue'",
                crate::modules::plain(&name)
            );
            return Err(Diagnostic::error(at, message));
        }
        if let Some(at) = wrapper.value.effect {
            let message = "property wrapper's 'wrappedValue' property cannot define an 'async' or 'throws' getter";
            return Err(Diagnostic::error(at, message));
        }
        if found.insert(crate::modules::plain(&name).into_owned(), wrapper).is_some() {
            return Err(Diagnostic::error(at, "two property wrappers of the same name are not supported yet"));
        }
    }
    Ok(found)
}

/// Wrappers of parameters: `func f(@Clamped(9) n: Int) { ... }` is read as
/// `func f(n __w_n: Int) { @Clamped(9) var n: Int = __w_n; ... }`.
pub fn parameters(tokens: &mut Vec<Token>, wrappers: &HashMap<String, Wrapper>) {
    if wrappers.is_empty() {
        return;
    }
    let mut i = 0;
    while i < tokens.len() {
        if tokens[i].tok == Tok::LParen {
            let end = close(tokens, i);
            let mut starts = Vec::new();
            let mut k = i + 1;
            for list in split(&tokens[i + 1..end]) {
                if word(list.first()).strip_prefix('@').is_some_and(|n| wrappers.contains_key(n)) {
                    starts.push((k, k + list.len()));
                }
                k += list.len() + 1;
            }
            let open = (end..tokens.len()).find(|k| tokens[*k].tok == Tok::LBrace);
            if let Some(open) = open.filter(|_| !starts.is_empty()) {
                let mut inner = Vec::new();
                let mut edits = Vec::new();
                for (from, to) in starts {
                    let mut after = from + 1;
                    if is(tokens.get(after), &Tok::Lt) {
                        after = close_angle(tokens, after) + 1;
                    }
                    if is(tokens.get(after), &Tok::LParen) && !tokens[after].space_before {
                        after = close(tokens, after) + 1;
                    }
                    let Some(colon) = (after + 1..to).find(|k| tokens[*k].tok == Tok::Colon) else { continue };
                    let (label, name) = (tokens[after].clone(), tokens[colon - 1].clone());
                    let hidden = format!("__w_{}", word(Some(&name)));
                    let ty = split_at_assign(&tokens[colon + 1..to]);
                    inner.extend_from_slice(&tokens[from..after]);
                    inner.extend(quote("var", name.span));
                    inner.push(name.clone());
                    inner.extend(quote(":", name.span));
                    inner.extend_from_slice(ty);
                    inner.extend(quote(&format!("= {hidden} ;"), name.span));
                    let hidden = quote(&hidden, name.span).remove(0);
                    edits.push((from, colon, vec![label, Token { space_before: true, ..hidden }]));
                }
                tokens.splice(open + 1..open + 1, inner);
                for (from, to, new) in edits.into_iter().rev() {
                    tokens.splice(from..to, new);
                }
            }
        }
        i += 1;
    }
}

/// What comes before a default value.
fn split_at_assign(list: &[Token]) -> &[Token] {
    let mut depth = 0;
    for (k, t) in list.iter().enumerate() {
        match t.tok {
            Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
            Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
            Tok::Assign if depth == 0 => return &list[..k],
            _ => {}
        }
    }
    list
}

/// Reads the members of `wrapper` in the braces that open at `open`; the
/// stored ones go to `stored` as parameters.
/// The type of a value that is only the token `t`.
fn literal_type(t: &Tok) -> Option<&'static str> {
    match t {
        Tok::True | Tok::False => Some("Bool"),
        Tok::Int(_) => Some("Int"),
        Tok::Float(_) => Some("Double"),
        Tok::Str(_) => Some("String"),
        _ => None,
    }
}

fn members(tokens: &[Token], open: usize, in_class: bool, wrapper: &mut Wrapper, stored: &mut Vec<(String, bool)>) {
    let end = close(tokens, open);
    let mut i = open + 1;
    let mut is_static = false;
    while i < end {
        let t = &tokens[i];
        match &t.tok {
            Tok::LBrace | Tok::LParen | Tok::LBracket => i = close(tokens, i),
            Tok::Ident(n) if n == "static" => {
                is_static = true;
                i += 1;
                continue;
            }
            Tok::Var | Tok::Let if !is_static => {
                let name = word(tokens.get(i + 1)).to_string();
                let mut k = i + 2;
                let mut value = Value { found: true, nonmutating: in_class, ..Value::default() };
                if is(tokens.get(k), &Tok::Colon) {
                    k += 1;
                    let from = k;
                    while k < end && !matches!(tokens[k].tok, Tok::Assign | Tok::LBrace | Tok::Semi) {
                        if k > from && tokens[k].newline_before && !matches!(tokens[k - 1].tok, Tok::Arrow | Tok::Comma)
                        {
                            break;
                        }
                        k = match tokens[k].tok {
                            Tok::LParen | Tok::LBracket => close(tokens, k) + 1,
                            _ => k + 1,
                        };
                    }
                    value.ty = tokens[from..k].to_vec();
                }
                let given = is(tokens.get(k), &Tok::Assign);
                // `var projectedValue = false`
                if given
                    && value.ty.is_empty()
                    && let Some(kind) = tokens.get(k + 1).and_then(|t| literal_type(&t.tok))
                    && (k + 2 >= end || tokens[k + 2].newline_before || matches!(tokens[k + 2].tok, Tok::Semi))
                {
                    value.ty = quote(kind, tokens[k + 1].span);
                }
                let own_setter = i >= 4
                    && is(tokens.get(i - 1), &Tok::RParen)
                    && word(tokens.get(i - 2)) == "set"
                    && matches!(word(tokens.get(i - 4)), "private" | "fileprivate");
                value.settable = t.tok == Tok::Var && !own_setter;
                let mut computed = false;
                if is(tokens.get(k), &Tok::LBrace) {
                    let last = close(tokens, k);
                    let first = word(tokens.get(k + 1));
                    let observed = first == "willSet" || first == "didSet";
                    computed = !observed;
                    if computed {
                        let mut set = None;
                        value.effect = (first == "get")
                            .then(|| tokens.get(k + 2))
                            .flatten()
                            .filter(|t| matches!(word(Some(t)), "async" | "throws"))
                            .map(|t| t.span);
                        let mut j = k + 1;
                        while j < last {
                            if word(tokens.get(j)) == "set"
                                && matches!(tokens.get(j + 1).map(|t| &t.tok), Some(Tok::LBrace | Tok::LParen))
                            {
                                set = Some(word(tokens.get(j - 1)) == "nonmutating");
                            }
                            value.mutating |= is(tokens.get(j), &Tok::Mutating) && word(tokens.get(j + 1)) == "get";
                            j = match tokens[j].tok {
                                Tok::LBrace => close(tokens, j) + 1,
                                _ => j + 1,
                            };
                        }
                        value.settable = set.is_some();
                        value.nonmutating |= set == Some(true);
                    }
                    k = last;
                }
                if !computed && !(t.tok == Tok::Let && given) {
                    stored.push((name.clone(), given));
                }
                match name.as_str() {
                    "wrappedValue" => wrapper.value = value,
                    "projectedValue" => wrapper.projected = Some(value),
                    _ => {}
                }
                i = k;
                if !is(tokens.get(k), &Tok::RBrace) {
                    continue;
                }
            }
            Tok::Init if !is(tokens.get(i.wrapping_sub(1)), &Tok::Dot) => {
                let mut k = i + 1;
                while k < end && tokens[k].tok != Tok::LParen {
                    k += 1;
                }
                let last = close(tokens, k);
                // (Nothing, if no parameters follow.)
                wrapper.inits.push(params(tokens.get(k + 1..last).unwrap_or_default()));
                i = last;
            }
            _ => {}
        }
        if !matches!(tokens[i].tok, Tok::Ident(_)) {
            is_static = false;
        }
        i += 1;
    }
}

/// The labels of `list`, the parameters or arguments between two
/// parentheses, each with whether it has a default.
fn params(list: &[Token]) -> Vec<(String, bool)> {
    split(list)
        .into_iter()
        .map(|p| {
            let named = p.iter().take(3).any(|t| t.tok == Tok::Colon);
            let label = if named { word(p.first()).to_string() } else { String::new() };
            let mut depth = 0;
            let given = p.iter().any(|t| {
                match t.tok {
                    Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
                    Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
                    _ => {}
                }
                depth == 0 && t.tok == Tok::Assign
            });
            (label, given)
        })
        .collect()
}

/// `list` at its commas.
pub fn split(list: &[Token]) -> Vec<&[Token]> {
    let mut out = Vec::new();
    let (mut from, mut depth) = (0, 0);
    for (k, t) in list.iter().enumerate() {
        match t.tok {
            Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
            Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
            Tok::Comma if depth == 0 => {
                out.push(&list[from..k]);
                from = k + 1;
            }
            _ => {}
        }
    }
    if from < list.len() {
        out.push(&list[from..]);
    }
    out
}

/// What the generic names in `pattern` stand for in `ty`, which is written
/// in the same way.
fn bind(pattern: &[Token], ty: &[Token], generics: &[String], bound: &mut HashMap<String, Vec<Token>>) {
    let mut at = 0;
    for (k, p) in pattern.iter().enumerate() {
        let name = word(Some(p));
        if !generics.iter().any(|g| g == name) {
            at += 1;
            continue;
        }
        let rest = &pattern[k + 1..];
        let end = if rest.iter().any(|t| generics.iter().any(|g| g == word(Some(t)))) {
            // Up to what comes next.
            let mut j = at;
            while j < ty.len() && !(j > at && ty[j].tok == rest[0].tok) {
                j = match ty[j].tok {
                    Tok::LParen | Tok::LBracket => close(ty, j) + 1,
                    Tok::Lt => close_angle(ty, j) + 1,
                    _ => j + 1,
                };
            }
            j
        } else {
            ty.len().saturating_sub(rest.len())
        };
        if end <= at {
            return;
        }
        bound.entry(name.to_string()).or_insert_with(|| ty[at..end].to_vec());
        at = end;
    }
}

impl Wrapper {
    /// Whether an initializer takes arguments with these labels.
    fn accepts(&self, labels: &[String]) -> bool {
        self.inits.iter().any(|params| {
            let mut given = labels.iter().peekable();
            for (label, default) in params {
                if given.peek().is_some_and(|g| *g == label) {
                    given.next();
                } else if !default {
                    return false;
                }
            }
            given.next().is_none()
        })
    }

    /// `ty` with the type arguments `bound`; `None` if one is not known.
    fn filled(&self, ty: &[Token], bound: &HashMap<String, Vec<Token>>, own: &[Token]) -> Option<Vec<Token>> {
        let mut out = Vec::new();
        for (k, t) in ty.iter().enumerate() {
            let name = word(Some(t));
            let member = k > 0 && ty[k - 1].tok == Tok::Dot;
            if member {
                out.push(t.clone());
            } else if self.generics.iter().any(|g| g == name) {
                out.extend(bound.get(name)?.iter().cloned());
            } else if name == "Self" || (name == self.name && !is(ty.get(k + 1), &Tok::Lt)) {
                out.extend(own.iter().cloned());
            } else {
                out.push(t.clone());
            }
        }
        Some(out)
    }

    /// What the generic names stand for if the value is of the type `ty`, and
    /// this type with them, as far as they are known.
    fn of(
        &self,
        ty: &[Token],
        type_args: Option<&Vec<Token>>,
        at: Span,
    ) -> (HashMap<String, Vec<Token>>, Vec<Token>, bool) {
        let mut bound = HashMap::new();
        if let Some(args) = type_args {
            for (g, a) in self.generics.iter().zip(split(args)) {
                bound.insert(g.clone(), a.to_vec());
            }
        } else {
            bind(&self.value.ty, ty, &self.generics, &mut bound);
        }
        let mut own = quote(&self.name, at);
        if self.name.contains(crate::modules::MARK) {
            own = vec![Token { tok: Tok::Ident(self.name.clone()), ..quote("x", at)[0].clone() }];
        }
        let known = self.generics.iter().all(|g| bound.contains_key(g));
        if known && !self.generics.is_empty() {
            for (k, g) in self.generics.iter().enumerate() {
                out_extend(&mut own, if k == 0 { "<" } else { "," }, at);
                own.extend(bound[g].iter().cloned());
            }
            out_extend(&mut own, ">", at);
        }
        (bound, own, known)
    }

    /// What stands for the variable `v`, which is a member of a type if
    /// `member`, a struct's or an enum's if `in_value`.
    pub fn make(&self, v: &Wrapped, member: bool, in_value: bool) -> Result<Made> {
        let at = v.at;
        let plain = v.init.as_deref().filter(|_| v.ty.is_empty()).and_then(plain_type);
        // The type of the value, from the wrapper next to it outwards.
        let mut value = plain.unwrap_or_else(|| v.ty.clone());
        let mut ty = v.ty.clone();
        let mut from_value = quote("ts__value", at);
        let around = |own: &[Token], value: &[Token], args: Option<&Vec<Token>>| {
            let mut out = own.to_vec();
            out_extend(&mut out, "(wrappedValue:", at);
            out.extend(value.iter().cloned());
            if let Some(args) = args.filter(|a| !a.is_empty()) {
                out_extend(&mut out, ",", at);
                out.extend(args.iter().cloned());
            }
            out_extend(&mut out, ")", at);
            out
        };
        for w in v.inner.iter().rev() {
            let (bound, own, known) = w.wrapper.of(&value, w.type_args.as_ref(), at);
            if ty.is_empty() {
                ty = w.wrapper.filled(&w.wrapper.value.ty, &bound, &own).unwrap_or_default();
            }
            from_value = around(&own, &from_value, w.args.as_ref());
            value = if known { own } else { Vec::new() };
        }
        let (bound, own, known) = self.of(&value, v.type_args.as_ref(), at);
        // (Other types may be the same by another name.)
        if let [ty @ .., last] = &self.value.ty[..]
            && last.tok == Tok::Question
            && self.generics.is_empty()
            && v.inner.is_empty()
            && ty.iter().all(|t| matches!(t.tok, Tok::Ident(_) | Tok::Question))
            && ty.iter().map(|t| &t.tok).eq(v.ty.iter().map(|t| &t.tok))
        {
            let shown = v.ty.iter().map(|t| if t.tok == Tok::Question { "?" } else { word(Some(t)) });
            let shown = crate::modules::plain(&shown.collect::<String>()).into_owned();
            let message = format!("property type '{shown}' does not match 'wrappedValue' type '{shown}?'");
            return Err(Diagnostic::error(v.name_span, message));
        }
        let ty = match ty.is_empty() {
            false => ty,
            true => self.filled(&self.value.ty, &bound, &own).ok_or_else(|| {
                Diagnostic::error(v.name_span, "a variable with a property wrapper needs a type annotation here")
            })?,
        };
        from_value = around(&own, &from_value, v.args.as_ref());
        // (Only the outermost one may start without the value.)
        let labels: Vec<String> = v.args.as_deref().map(params).unwrap_or_default().into_iter().map(|p| p.0).collect();
        // An optional starts as `nil`.
        let optional = v.ty.last().is_some_and(|t| t.tok == Tok::Question) && !self.accepts(&labels);
        let init = v.init.clone().or_else(|| optional.then(|| quote("nil", at)));
        let start = if init.is_some() {
            Start::Value
        } else if self.accepts(&labels) {
            Start::Own
        } else if let Some(first) = v.args.as_ref().and_then(|a| a.first()) {
            let message = "missing argument for parameter 'wrappedValue' in call";
            return Err(Diagnostic::error(first.span, message));
        } else {
            Start::Later
        };
        let mut out = Vec::new();
        let declare = |out: &mut Vec<Token>, name: String, span: Span| {
            let from = out.len();
            out.extend(v.modifiers.iter().cloned());
            out_extend(out, "var x", at);
            let last = out.last_mut().unwrap();
            (last.tok, last.span) = (Tok::Ident(name), span);
            out[from].newline_before = true;
        };
        declare(&mut out, format!("_{}", v.name), at);
        if known {
            out_extend(&mut out, ":", at);
            out.extend(own.iter().cloned());
        }
        match (start, &init) {
            (Start::Value, Some(init)) => {
                out_extend(&mut out, "=", at);
                out.extend(substituted(&from_value, init));
            }
            (Start::Own, _) => {
                out_extend(&mut out, "=", at);
                out.extend(own.iter().cloned());
                out_extend(&mut out, "(", at);
                out.extend(v.args.iter().flatten().cloned());
                out_extend(&mut out, ")", at);
            }
            _ if !member => {
                let message = "a variable with a property wrapper needs an initial value here";
                return Err(Diagnostic::error(v.name_span, message));
            }
            _ if !known => {
                let message = "the type arguments of this property wrapper could not be inferred";
                return Err(Diagnostic::error(at, message));
            }
            _ => {}
        }
        let accessors = |out: &mut Vec<Token>, what: &str, value: &Value| {
            let set = match (value.settable, value.nonmutating && in_value) {
                (false, _) => String::new(),
                (true, false) => format!("set {{ x.{what} = newValue }}"),
                (true, true) => format!("nonmutating set {{ x.{what} = newValue }}"),
            };
            let get = if value.mutating && in_value { "mutating get" } else { "get" };
            let mut new = quote(&format!("{{ {get} {{ return x.{what} }} {set} }}"), at);
            // (Each in a chain has its own place: that says which one a
            // change is for.)
            let mut links = 0;
            for t in &mut new {
                match word(Some(t)) {
                    "x" => {
                        t.tok = Tok::Ident(format!("_{}", v.name));
                        links = 0;
                    }
                    "wrappedValue" => {
                        t.span = Span::new(at.start, at.end + links);
                        links += 1;
                    }
                    _ => {}
                }
            }
            out.append(&mut new);
        };
        declare(&mut out, v.name.clone(), v.name_span);
        out_extend(&mut out, ":", at);
        out.extend(ty);
        // Setting the value of an inner one sets that of the outer ones, up to
        // one that stays the same.
        let mut all = self.value.clone();
        for w in &v.inner {
            let inner = &w.wrapper.value;
            all.settable = inner.settable && (inner.nonmutating || all.settable);
            all.nonmutating |= inner.nonmutating;
            all.mutating |= inner.mutating;
        }
        let path = vec!["wrappedValue"; 1 + v.inner.len()].join(".");
        if v.observers.is_empty() {
            accessors(&mut out, &path, &all);
        } else if all.settable {
            let set = v.observers.iter().position(|t| word(Some(t)) == "set").filter(|_| all.nonmutating && in_value);
            for (i, t) in v.observers.iter().enumerate() {
                if Some(i) == set {
                    out_extend(&mut out, "nonmutating", at);
                }
                stored_value(t, &v.name, 1 + v.inner.len(), &mut out);
            }
        } else {
            return Err(Diagnostic::error(at, "a variable whose property wrapper is read-only cannot have observers"));
        }
        if let Some(p) = &self.projected {
            let Some(ty) = self.filled(&p.ty, &bound, &own).filter(|t| !t.is_empty()) else {
                return Err(Diagnostic::error(
                    at,
                    "'projectedValue' of a property wrapper needs a type annotation here",
                ));
            };
            // (Its place is its own, for its access level.)
            declare(&mut out, format!("${}", v.name), Span::new(at.start + 1, at.end));
            out_extend(&mut out, ":", at);
            out.extend(ty);
            accessors(&mut out, "projectedValue", p);
        }
        Ok(Made { tokens: out, start, from_value })
    }
}

/// Adds `t`, where `observers::marker` stands for the value in `name`'s
/// wrapper, `layers` deep.
fn stored_value(t: &Token, name: &str, layers: usize, out: &mut Vec<Token>) {
    let mut t = t.clone();
    match &mut t.tok {
        Tok::Ident(n) if *n == crate::observers::marker(name) => {
            *n = format!("_{name}");
            let span = t.span;
            out.push(t);
            for k in 0..layers {
                let from = out.len();
                out_extend(out, ".wrappedValue", Span::new(span.start, span.end + k));
                out[from].space_before = false;
            }
            return;
        }
        Tok::Str(parts) => {
            for p in parts {
                if let crate::lexer::StrPart::Interp(inner) = p {
                    let mut new = Vec::new();
                    inner.iter().for_each(|t| stored_value(t, name, layers, &mut new));
                    *inner = new;
                }
            }
        }
        _ => {}
    }
    out.push(t);
}

fn out_extend(out: &mut Vec<Token>, text: &str, at: Span) {
    out.extend(quote(text, at));
}

/// `from_value` for the value `init`.
fn substituted(from_value: &[Token], init: &[Token]) -> Vec<Token> {
    let mut out = Vec::new();
    for t in from_value {
        match word(Some(t)) {
            "$value" => out.extend(init.iter().cloned()),
            _ => out.push(t.clone()),
        }
    }
    out
}
