//! Types declared inside functions. Before parsing, each gets a name of its
//! own, `Name<MARK>0t<place>`, where its block names it; the parser then
//! moves its declaration to the top level. (As with other marks, messages
//! and output leave it out.) What such a type may not use is noted here:
//! the variables around it, and the parameters of a generic function.
//! A generic function in another one that is not generic is moved the same
//! way.

use std::collections::{HashMap, HashSet};

use crate::ast::LocalType;
use crate::captured::{self, Moved};
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};
use crate::modules::MARK;

/// What follows the mark, before the place, in the name of a local type.
pub const LOCAL: &str = "0t";

/// Whether a declaration was renamed here (and not by its module).
pub fn is_local(name: &str) -> bool {
    name.split(MARK).any(|part| part.starts_with(LOCAL))
}

/// Generic types and protocols of the library that can be extended.
const LIBRARY: [&str; 7] = ["Array", "Dictionary", "Optional", "Set", "Sequence", "Comparable", "Equatable"];

/// What is known of an open `{`.
struct Brace {
    open: usize,
    /// Whether the members of a type follow, not statements.
    members: bool,
    /// Of a function, how messages name it. Others are parts of the code
    /// or closures.
    func: Option<String>,
    /// Whether it depends on generic parameters.
    generic: bool,
    /// The variables and functions it declares, and which are functions.
    names: Vec<(String, bool)>,
    /// The ones that can change.
    vars: Vec<String>,
    /// Whether they are the members of a struct or an enum.
    value: bool,
    /// The type whose members they are.
    owner: Option<String>,
    /// The local type that it is the body of.
    local: Option<usize>,
}

/// A block's types.
struct Found {
    name: String,
    real: String,
    /// The block's tokens.
    from: usize,
    to: usize,
}

fn word(t: Option<&Token>) -> Option<&str> {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) if !n.starts_with(['@', '$']) => Some(n),
        _ => None,
    }
}

/// The keyword of the type (or extension) whose declaration starts at `i`.
fn type_keyword(tokens: &[Token], i: usize) -> Option<&'static str> {
    let dot = i > 0 && tokens[i - 1].tok == Tok::Dot;
    word(tokens.get(i + 1)).filter(|_| !dot)?;
    let first = i == 0
        || tokens[i].newline_before
        || match &tokens[i - 1].tok {
            Tok::LBrace | Tok::RBrace | Tok::Semi | Tok::RParen | Tok::Colon => true,
            Tok::Ident(n) => {
                n.starts_with('@')
                    || matches!(n.as_str(), "final" | "private" | "fileprivate" | "internal" | "public" | "nonisolated")
            }
            _ => false,
        };
    match &tokens[i].tok {
        Tok::Struct => Some("struct"),
        Tok::Enum => Some("enum"),
        Tok::Ident(n) if first => {
            ["class", "actor", "protocol", "extension", "typealias"].into_iter().find(|k| *k == n.as_str())
        }
        _ => None,
    }
}

/// The names of the types that depend on generic parameters, or on `Self`.
fn generic_types(tokens: &[Token]) -> HashSet<&str> {
    let mut out = HashSet::from(LIBRARY);
    for i in 0..tokens.len() {
        if let Some(k) = type_keyword(tokens, i)
            && (k == "protocol" || tokens.get(i + 2).is_some_and(|t| t.tok == Tok::Lt))
        {
            out.extend(word(tokens.get(i + 1)));
        }
    }
    out
}

/// `f(_:to:)`, for the function whose parameters start at `i`, and whether
/// one of them is a `some P`.
fn signature(tokens: &[Token], name: &str, mut i: usize) -> (String, bool, Vec<(String, bool)>) {
    let mut angles = 0;
    while i < tokens.len() && (tokens[i].tok != Tok::LParen || angles > 0) {
        angles += (tokens[i].tok == Tok::Lt) as i32 - (tokens[i].tok == Tok::Gt) as i32;
        i += 1;
    }
    let (mut text, mut some, mut names) = (format!("{name}("), false, Vec::new());
    let mut depth = 0;
    for j in i..tokens.len() {
        match &tokens[j].tok {
            Tok::LParen | Tok::LBracket => depth += 1,
            Tok::RParen | Tok::RBracket => depth -= 1,
            Tok::Ident(n) if n == "some" => some = true,
            _ => {}
        }
        if depth == 0 {
            break;
        }
        if depth == 1 && matches!(tokens[j].tok, Tok::LParen | Tok::Comma) {
            // `name:`, `label name:` or `_ name:`
            let two = tokens.get(j + 2).is_some_and(|t| t.tok != Tok::Colon);
            if tokens.get(j + 1).is_some_and(|t| t.tok == Tok::RParen) {
                continue;
            }
            text += word(tokens.get(j + 1)).unwrap_or("_");
            text.push(':');
            let name = tokens.get(j + if two { 2 } else { 1 });
            names.extend(word(name).map(|n| (n.to_string(), false)));
        }
    }
    (text + ")", some, names)
}

/// Gives the types declared inside functions names of their own.
pub fn rename(tokens: &mut Vec<Token>) -> Result<Vec<LocalType>> {
    let mut braces: Vec<Brace> = Vec::new();
    let mut found: Vec<Found> = Vec::new();
    let mut locals: Vec<LocalType> = Vec::new();
    let mut moved: Vec<Moved> = Vec::new();
    let mut generic: Option<HashSet<String>> = None;
    // What the next `{` starts.
    let mut members: Option<(bool, Option<usize>)> = None;
    let mut owner: Option<String> = None;
    let mut value = false;
    let mut declared: HashMap<String, HashSet<String>> = HashMap::new();
    let mut func: Option<(String, bool, Option<usize>)> = None;
    let mut names: Vec<(String, bool)> = Vec::new();
    let mut vars: Vec<String> = Vec::new();
    // In the header of a statement, as in `if let x = y {`.
    let mut header = false;
    for i in 0..tokens.len() {
        if let Some(kind) = type_keyword(tokens, i) {
            let name = word(tokens.get(i + 1)).unwrap().to_string();
            let at = tokens[i + 1].span;
            let inside = braces.last().is_some_and(|b| !b.members);
            let own = kind != "protocol" && tokens.get(i + 2).is_some_and(|t| t.tok == Tok::Lt);
            let of_generic = match kind {
                "extension" => generic
                    .get_or_insert_with(|| generic_types(tokens).into_iter().map(str::to_string).collect())
                    .contains(&name),
                _ => own || kind == "protocol",
            };
            let mut local = None;
            if inside && kind != "extension" {
                if braces.iter().any(|b| b.generic) {
                    let what = match kind {
                        "typealias" => "type aliases in generic functions are not supported yet".to_string(),
                        "protocol" => format!("protocol '{name}' cannot be nested in a generic context"),
                        _ => match &braces.last().unwrap().func {
                            Some(f) => format!("type '{name}' cannot be nested in generic function '{f}'"),
                            None => format!("type '{name}' cannot be nested in closure in generic context"),
                        },
                    };
                    return Err(Diagnostic::error(at, what));
                }
                let block = braces.last().unwrap().open;
                let real = match found.iter().find(|f| f.from == block && f.name == name) {
                    // (The type checker reports the second one.)
                    Some(f) => f.real.clone(),
                    None => format!("{name}{MARK}{LOCAL}{}", at.start),
                };
                found.push(Found { name: name.clone(), real, from: block, to: tokens.len() });
                if kind != "typealias" {
                    local = Some(locals.len());
                    locals.push(LocalType { kind, body: at, names: Vec::new() });
                }
            }
            if kind != "typealias" {
                members = Some((of_generic, local));
                owner = Some(name);
                value = matches!(kind, "struct" | "enum");
            }
            continue;
        }
        match &tokens[i].tok {
            Tok::LBrace => {
                let (type_generic, mut local) = members.unwrap_or_default();
                let f = func.take();
                local = local.or(f.as_ref().and_then(|f| f.2));
                let generic = type_generic || f.as_ref().is_some_and(|f| f.1);
                let mut names = std::mem::take(&mut names);
                if members.is_none() && f.is_none() && !header {
                    names.extend(closure_params(tokens, i));
                }
                braces.push(Brace {
                    open: i,
                    members: members.take().is_some(),
                    func: f.map(|f| f.0),
                    generic,
                    names,
                    vars: std::mem::take(&mut vars),
                    owner: owner.take(),
                    value: std::mem::take(&mut value),
                    local,
                });
                header = false;
            }
            Tok::RBrace => {
                (func, header) = (None, false);
                names.clear();
                vars.clear();
                let Some(b) = braces.pop() else { continue };
                for f in found.iter_mut().filter(|f| f.from == b.open) {
                    f.to = i;
                }
                // The types in it, and in the blocks in it, cannot use what
                // it declares.
                if !b.members {
                    let (from, to) = (tokens[b.open].span.start, tokens[i].span.start);
                    for l in locals.iter_mut().filter(|l| l.body.start > from && l.body.start < to) {
                        l.names.extend(b.names.iter().cloned());
                    }
                }
                let from = tokens[b.open].span.start;
                for m in moved.iter_mut() {
                    let at = locals[m.local].body.start;
                    if at < from {
                        // (A block in its body, or that.)
                        if !m.closed && !b.members {
                            m.own.extend(b.names.iter().map(|n| n.0.clone()));
                        }
                        m.closed |= b.local == Some(m.local);
                    } else if !b.members {
                        m.vars.extend(b.vars.iter().cloned());
                    } else if m.owner.is_none() {
                        m.owner = b.owner.clone();
                    }
                }
                if let Some(owner) = b.owner.filter(|_| b.members) {
                    declared.entry(owner).or_default().extend(b.names.iter().map(|n| n.0.clone()));
                }
                if let Some(l) = b.local {
                    locals[l].body = locals[l].body.to(tokens[i].span);
                }
            }
            Tok::Func | Tok::Init => {
                let declares = *tokens.get(i + 1).map_or(&Tok::Eof, |t| &t.tok) != Tok::Eof
                    && (tokens[i].tok == Tok::Func || braces.last().is_some_and(|b| b.members));
                if !declares {
                    continue;
                }
                let (name, after) = match tokens[i].tok {
                    Tok::Init => ("init".to_string(), i + 1),
                    _ => (word(tokens.get(i + 1)).unwrap_or("operator").to_string(), i + 2),
                };
                let own = tokens.get(after).is_some_and(|t| t.tok == Tok::Lt);
                let (text, some, params) = signature(tokens, &name, after);
                let mut local = None;
                let around = braces.iter().any(|b| b.generic);
                let method = braces.iter().any(|b| b.members);
                if let Some(b) = braces.last_mut().filter(|b| !b.members) {
                    if (own || some) && !around {
                        let at = tokens[i + 1].span;
                        // (Two of one name are overloads.)
                        let real = match found.iter().find(|f| f.from == b.open && f.name == name) {
                            Some(f) => f.real.clone(),
                            None => format!("{name}{MARK}{LOCAL}{}", at.start),
                        };
                        moved.push(Moved { local: locals.len(), real: real.clone(), ..Default::default() });
                        found.push(Found { name: name.clone(), real, from: b.open, to: tokens.len() });
                        local = Some(locals.len());
                        let names = if method { vec![("self".to_string(), false)] } else { Vec::new() };
                        locals.push(LocalType { kind: "func", body: at, names });
                    } else {
                        b.names.push((name.clone(), true));
                    }
                }
                if let Some(b) = braces.last_mut().filter(|b| b.members) {
                    b.names.push((name, true));
                }
                func = Some((text, own || some, local));
                vars = inout_params(tokens, after);
                if braces.last().is_some_and(|b| b.members) && changes_self(tokens, i, &braces) {
                    vars.push("self".to_string());
                }
                names = params;
            }
            // (A requirement of a protocol has no body.)
            Tok::Semi => (func, header) = (None, false),
            Tok::If | Tok::While | Tok::For => header = true,
            Tok::Guard => header = false,
            Tok::Let | Tok::Var => {
                let (list, changing): (&mut Vec<_>, _) = match braces.last_mut() {
                    _ if header => (&mut names, &mut vars),
                    Some(b) => (&mut b.names, &mut b.vars),
                    _ => continue,
                };
                let count = list.len();
                if tokens.get(i + 1).is_some_and(|t| t.tok == Tok::LParen) {
                    let tuple = tokens[i + 2..].iter().take_while(|t| t.tok != Tok::RParen);
                    list.extend(tuple.filter_map(|t| word(Some(t))).map(|n| (n.to_string(), false)));
                }
                list.extend(word(tokens.get(i + 1)).map(|n| (n.to_string(), false)));
                if tokens[i].tok == Tok::Var {
                    changing.extend(list[count..].iter().map(|n| n.0.clone()));
                }
            }
            _ => {}
        }
        if tokens[i].tok == Tok::For {
            names.extend(word(tokens.get(i + 1)).map(|n| (n.to_string(), false)));
        }
    }
    // The innermost blocks first.
    found.sort_by_key(|f| std::cmp::Reverse(f.from));
    for f in &found {
        replace(&mut tokens[f.from..f.to], &f.name, &f.real);
    }
    for m in &mut moved {
        if let Some(all) = m.owner.as_ref().and_then(|o| declared.get(o)) {
            m.members = all.iter().filter(|n| !m.own.contains(*n)).cloned().collect();
        }
    }
    captured::pass(tokens, &mut locals, &moved);
    Ok(locals)
}

/// Whether the method or initializer at `i` can change `self`.
fn changes_self(tokens: &[Token], i: usize, braces: &[Brace]) -> bool {
    let modifier = |t: &&Token| matches!(&t.tok, Tok::Ident(n) if !n.starts_with('@')) || t.tok == Tok::Mutating;
    tokens[i].tok == Tok::Init && braces.last().is_some_and(|b| b.value)
        || tokens[..i].iter().rev().take(4).take_while(modifier).any(|t| t.tok == Tok::Mutating)
}

/// The `inout` parameters of the function whose parameters start at `i`.
fn inout_params(tokens: &[Token], i: usize) -> Vec<String> {
    let to = tokens[i.min(tokens.len())..].iter().position(|t| t.tok == Tok::LBrace).map_or(tokens.len(), |n| i + n);
    let is_inout = |t: &Token| matches!(&t.tok, Tok::Ident(n) if n == "inout");
    (i + 2..to)
        .filter(|&k| is_inout(&tokens[k]) && tokens[k - 1].tok == Tok::Colon)
        .filter_map(|k| word(tokens.get(k - 2)).map(str::to_string))
        .collect()
}

/// The parameters of the closure that starts at `i`: `{ a, b in`,
/// `{ (a: Int) in`.
fn closure_params(tokens: &[Token], i: usize) -> Vec<(String, bool)> {
    let mut out = Vec::new();
    for t in &tokens[i + 1..] {
        match &t.tok {
            Tok::In => return out,
            Tok::Ident(n) if t.newline_before && !out.is_empty() || n == "case" => return Vec::new(),
            Tok::Ident(n) => out.push((n.clone(), false)),
            Tok::LBrace | Tok::RBrace | Tok::Semi | Tok::Let | Tok::Var | Tok::For | Tok::Assign | Tok::Eof => break,
            _ => {}
        }
    }
    Vec::new()
}

/// Makes `name` be `real` in `tokens`, but for members and labels.
fn replace(tokens: &mut [Token], name: &str, real: &str) {
    let mut open = Vec::new();
    for i in 0..tokens.len() {
        let member = i > 0 && tokens[i - 1].tok == Tok::Dot;
        let label = open.last() == Some(&true)
            && matches!(tokens[i - 1].tok, Tok::LParen | Tok::Comma)
            && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Colon);
        match &mut tokens[i].tok {
            Tok::LParen => open.push(true),
            Tok::LBracket => open.push(false),
            Tok::RParen | Tok::RBracket => drop(open.pop()),
            Tok::Ident(n) if n == name && !member && !label => *n = real.to_string(),
            Tok::Str(parts) => {
                for p in parts {
                    if let StrPart::Interp(inner) = p {
                        replace(inner, name, real);
                    }
                }
            }
            _ => {}
        }
    }
}

/// Reports a use, at `span`, of a variable or function that is declared
/// around a local type.
pub fn check_use(types: &[LocalType], name: &str, span: Span) -> Result<()> {
    for t in types.iter().filter(|t| t.body.start <= span.start && span.start < t.body.end) {
        if let Some((_, func)) = t.names.iter().find(|(n, _)| n == name) {
            return Err(Diagnostic::error(
                span,
                match func {
                    _ if t.kind == "func" => {
                        format!("using '{name}' in a generic function declared next to it is not supported yet")
                    }
                    true => {
                        format!("using the local function '{name}' in a type declared next to it is not supported yet")
                    }
                    false => {
                        format!("{} declaration cannot close over value '{name}' defined in outer scope", t.kind)
                    }
                },
            ));
        }
    }
    Ok(())
}
