//! `willSet` and `didSet` of variables, static properties and inherited
//! ones: the parser reads a getter and a setter instead of them. The value
//! is in the variable `$name` or, for an inherited property, in
//! `super.name`. As selfhost/observers.swift.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};

/// What has the observers.
#[derive(Clone, Copy, PartialEq)]
pub enum Owner {
    /// A variable.
    Scope,
    /// A static property.
    Type,
    /// An inherited property.
    Super,
    /// A variable with a property wrapper: the stored value is called as
    /// `marker` says, until `wrappers` puts the wrapper's there.
    Wrapped,
}

impl Owner {
    fn stored(self, name: &str) -> String {
        match self {
            Owner::Wrapped => marker(name),
            _ => format!("${name}"),
        }
    }
}

pub fn marker(name: &str) -> String {
    format!("$wrapped_{name}")
}

/// Whether `tokens` use the name `name`.
pub fn mentions(tokens: &[Token], name: &str) -> bool {
    tokens.iter().enumerate().any(|(i, t)| match &t.tok {
        Tok::Ident(n) => n == name && (i == 0 || tokens[i - 1].tok != Tok::Dot),
        Tok::Str(parts) => parts.iter().any(|p| matches!(p, StrPart::Interp(inner) if mentions(inner, name))),
        _ => false,
    })
}

/// The error for an observer beside a getter or a setter.
pub fn beside(observer: &str, at: Span, getter: bool) -> Diagnostic {
    let other = if getter { "getter" } else { "setter" };
    Diagnostic::error(at, format!("'{observer}' cannot be provided together with a {other}"))
}

/// The tokens of `{ get { ... } set(...) { ... } }` for the observers
/// `block`, with its braces, of `name`, which stands at `at`.
pub fn accessors(block: &[Token], name: &str, at: Span, of: Owner) -> Result<Vec<Token>> {
    // (Names with `$` are for the compiler only.)
    let quote = |text: &str| {
        let mut all = crate::lexer::lex(text).unwrap();
        all.pop();
        for t in &mut all {
            t.span = at;
            if let Tok::Ident(n) = &mut t.tok {
                *n = match n.as_str() {
                    "ts_new" => "$new".into(),
                    "ts_old" => "$old".into(),
                    "ts_stored" => of.stored(name),
                    "ts_name" => name.to_string(),
                    _ => continue,
                };
            }
        }
        all
    };
    let stored = if of == Owner::Super { "super.ts_name" } else { "ts_stored" };
    let mut set = Vec::new();
    let mut did = Vec::new();
    let mut found: [bool; 2] = [false, false];
    let mut keeps_old = false;
    let first = &block[1];
    let mut k = 1;
    while block[k].tok != Tok::RBrace {
        let span = block[k].span;
        let word = match &block[k].tok {
            Tok::Ident(n) => n.as_str(),
            other => {
                let text = format!("expected 'willSet' or 'didSet', found {}", other.describe());
                return Err(Diagnostic::error(span, text));
            }
        };
        let which = match word {
            "willSet" => 0,
            "didSet" => 1,
            "get" | "set" => {
                let Tok::Ident(observer) = &first.tok else { unreachable!() };
                return Err(beside(observer, first.span, word == "get"));
            }
            _ => return Err(Diagnostic::error(span, "expected 'willSet' or 'didSet'")),
        };
        if std::mem::replace(&mut found[which], true) {
            return Err(Diagnostic::error(span, format!("variable already has '{word}'")));
        }
        k += 1;
        let mut param = ["newValue", "oldValue"][which].to_string();
        let mut named = None;
        if block[k].tok == Tok::LParen {
            let Tok::Ident(n) = &block[k + 1].tok else {
                let text = format!("expected parameter name, found {}", block[k + 1].tok.describe());
                return Err(Diagnostic::error(block[k + 1].span, text));
            };
            if block[k + 2].tok != Tok::RParen {
                let found = block[k + 2].tok.describe();
                let text = format!("expected ')' after the parameter name, found {found}");
                return Err(Diagnostic::error(block[k + 2].span, text));
            }
            param = n.clone();
            named = Some(block[k + 1].span);
            k += 3;
        }
        if block[k].tok != Tok::LBrace {
            let text = format!("expected '{{' to start block, found {}", block[k].tok.describe());
            return Err(Diagnostic::error(block[k].span, text));
        }
        let end = closing(block, k);
        if block[end].tok != Tok::RBrace {
            return Err(Diagnostic::error(block[end].span, "expected '}' at end of block"));
        }
        let body = &block[k + 1..end];
        let out = if which == 0 { &mut set } else { &mut did };
        out.extend(quote("\ndo {"));
        if named.is_some() || mentions(body, &param) {
            keeps_old |= which == 1;
            let mut decl = quote(if which == 0 { "\nlet ts_param = ts_new" } else { "\nlet ts_param = ts_old" });
            decl[1] = Token { tok: Tok::Ident(param), span: named.unwrap_or(at), ..decl[1].clone() };
            out.extend(decl);
        }
        // A `return` is only for the observer.
        let returns = body.iter().any(|t| t.tok == Tok::Return);
        if returns {
            out.extend(quote("\n({ () -> Void in"));
        }
        let from = out.len();
        stored_names(body, name, of, out);
        if let Some(t) = out.get_mut(from) {
            t.newline_before = true;
        }
        if returns {
            out.extend(quote("\n})()"));
        }
        out.extend(quote("\n}"));
        k = end + 1;
        if block[k].tok == Tok::Semi {
            k += 1;
        }
    }
    let mut out = quote(&format!("{{ get {{ return {stored} }} set(ts_new) {{"));
    out.append(&mut set);
    if keeps_old {
        out.extend(quote(&format!("\nlet ts_old = {stored}")));
    }
    out.extend(quote(&format!("\n{stored} = ts_new")));
    out.append(&mut did);
    out.extend(quote("\n} }"));
    out.last_mut().unwrap().span = block.last().unwrap().span;
    Ok(out)
}

/// Where the block that starts at `from` ends.
pub fn closing(tokens: &[Token], from: usize) -> usize {
    let mut depth = 0;
    for (k, t) in tokens.iter().enumerate().skip(from) {
        match t.tok {
            Tok::LBrace => depth += 1,
            Tok::RBrace => depth -= 1,
            _ => {}
        }
        if depth == 0 {
            return k;
        }
    }
    tokens.len() - 1
}

/// Adds `body`, where `name` means the stored value. In a closure or a local
/// function it stands for the property, with its observers, as in Swift.
fn stored_names(body: &[Token], name: &str, of: Owner, out: &mut Vec<Token>) {
    // For each open bracket, whether it starts a function; and how many were
    // open at the keyword of a statement whose block comes next.
    let mut open: Vec<bool> = Vec::new();
    let mut header = None;
    for (i, t) in body.iter().enumerate() {
        let before = i.checked_sub(1).map(|k| &body[k].tok);
        let mut t = t.clone();
        match &mut t.tok {
            Tok::LBrace => {
                open.push(header != Some(open.len()));
                header = None;
            }
            Tok::LParen | Tok::LBracket => open.push(false),
            Tok::RBrace | Tok::RParen | Tok::RBracket => {
                open.pop();
            }
            Tok::If | Tok::Else | Tok::Guard | Tok::While | Tok::For | Tok::Switch | Tok::Repeat => {
                header = Some(open.len());
            }
            Tok::Ident(n) if ["do", "catch", "defer"].contains(&n.as_str()) => header = Some(open.len()),
            _ if of == Owner::Super || open.contains(&true) => {}
            Tok::Str(parts) => {
                for p in parts {
                    if let StrPart::Interp(inner) = p {
                        let mut new = Vec::new();
                        stored_names(inner, name, of, &mut new);
                        *inner = new;
                    }
                }
            }
            Tok::Ident(n) if n == name => {
                let label = matches!(before, Some(Tok::LParen | Tok::Comma))
                    && matches!(body.get(i + 1), Some(Token { tok: Tok::Colon, .. }));
                let member = matches!(before, Some(Tok::Dot))
                    && !(matches!(of, Owner::Type | Owner::Wrapped) && i > 1 && body[i - 2].tok == Tok::SelfKw);
                if !label && !member {
                    *n = of.stored(name);
                }
            }
            _ => {}
        }
        out.push(t);
    }
}
