//! Protocols that only subclasses of a class can conform to
//! (`protocol Screen: View {}`) and values of such types (`any View & P`).
//!
//! Before parsing, the class gets a hidden protocol that it alone conforms
//! to, whose one requirement gives the object as the class. That protocol
//! takes the place of the class among protocols.

use std::collections::{BTreeSet, HashMap};

use crate::ast::BinOp;
use crate::lexer::{Tok, Token};
use crate::local_types::LOCAL;
use crate::modules::MARK;
use crate::nested_protocols::{Scopes, chain};
use crate::unavailable::{is, word};

/// How the requirement's name starts.
pub const SUPER: &str = "__tsSuper";

struct Class {
    /// Where it is named.
    at: usize,
    hidden: String,
}

/// The class that `names` mean in the type `around`.
fn meant(classes: &HashMap<String, Class>, names: &[String], around: &str) -> Option<String> {
    let name = names.join(".");
    let mut around = around;
    loop {
        let full = if around.is_empty() { name.clone() } else { format!("{around}.{name}") };
        if classes.contains_key(&full) {
            return Some(full);
        }
        if around.is_empty() {
            return None;
        }
        around = around.rsplit_once('.').map_or("", |(a, _)| a);
    }
}

fn is_class(tokens: &[Token], i: usize) -> bool {
    word(tokens.get(i)) == "class"
        && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_)))
        && (i == 0 || tokens[i - 1].tok != Tok::Dot)
}

/// What `typealias Both = Base & P` stands for, by name.
fn compositions(tokens: &[Token]) -> HashMap<String, Vec<Token>> {
    let mut out = HashMap::new();
    for i in 0..tokens.len() {
        if word(tokens.get(i)) != "typealias" || !is(tokens, i + 2, &Tok::Assign) {
            continue;
        }
        let mut end = i + 3 + (2 * chain(tokens, i + 3).len()).saturating_sub(1);
        let mut several = false;
        while is_and(tokens, end) {
            several = true;
            end += 2 * chain(tokens, end + 1).len().max(1);
        }
        if several {
            out.insert(word(tokens.get(i + 1)).to_string(), tokens[i + 3..end.min(tokens.len())].to_vec());
        }
    }
    out
}

/// `class C: Both` becomes `class C: Base, P`, with the class first.
fn spread(tokens: &mut Vec<Token>) {
    let compositions = compositions(tokens);
    let names: Vec<String> =
        (0..tokens.len()).filter(|i| is_class(tokens, *i)).map(|i| word(tokens.get(i + 1)).to_string()).collect();
    let mut i = tokens.len();
    while i > 0 {
        i -= 1;
        if !is_class(tokens, i) {
            continue;
        }
        let mut depth = 0;
        let (mut colon, mut end) = (None, None);
        for (k, t) in tokens.iter().enumerate().skip(i + 2) {
            match t.tok {
                Tok::Lt => depth += 1,
                Tok::Gt => depth -= 1,
                Tok::Colon if depth == 0 && colon.is_none() => colon = Some(k),
                Tok::Where | Tok::LBrace | Tok::RBrace | Tok::Eof => {
                    end = Some(k);
                    break;
                }
                _ => {}
            }
        }
        let (Some(colon), Some(end)) = (colon, end) else { continue };
        let changes = |k: usize| is_and(tokens, k) || compositions.contains_key(word(tokens.get(k)));
        if !(colon + 1..end).any(changes) {
            continue;
        }
        let mut parts: Vec<Vec<Token>> = vec![Vec::new()];
        let (mut depth, mut first) = (0, None);
        for k in colon + 1..end {
            depth += matches!(tokens[k].tok, Tok::Lt) as i32 - matches!(tokens[k].tok, Tok::Gt) as i32;
            if depth == 0 && tokens[k].tok == Tok::Comma {
                // (A class that is not in the first of them is out of place.)
                first.get_or_insert(parts.len());
            }
            if depth == 0 && (is_and(tokens, k) || tokens[k].tok == Tok::Comma) {
                parts.push(Vec::new());
                continue;
            }
            let of = compositions.get(word(tokens.get(k))).filter(|_| depth == 0 && tokens[k - 1].tok != Tok::Dot);
            let Some(of) = of else {
                parts.last_mut().unwrap().push(tokens[k].clone());
                continue;
            };
            for t in of {
                if is_and(std::slice::from_ref(t), 0) {
                    parts.push(Vec::new());
                } else {
                    parts.last_mut().unwrap().push(Token {
                        tok: t.tok.clone(),
                        newline_before: false,
                        ..tokens[k].clone()
                    });
                }
            }
        }
        let is_base = |p: &Vec<Token>| names.iter().any(|n| n == word(p.iter().rfind(|t| !word(Some(t)).is_empty())));
        let first = first.unwrap_or(parts.len());
        parts[..first].sort_by_key(|p| !is_base(p));
        let comma = Token { tok: Tok::Comma, newline_before: false, ..tokens[colon].clone() };
        let list = parts.join(&comma);
        tokens.splice(colon + 1..end, list);
    }
}

pub fn expand(tokens: &mut Vec<Token>) {
    spread(tokens);
    let protocol = |i: usize| word(tokens.get(i)) == "protocol";
    if !(0..tokens.len()).any(|i| is_class(tokens, i)) || !(0..tokens.len()).any(protocol) {
        return;
    }
    let mut classes = HashMap::new();
    let mut scopes = Scopes::default();
    for i in 0..tokens.len() {
        let around = scopes.around().to_string();
        scopes.see(tokens, i);
        if is_class(tokens, i) && !is(tokens, i + 2, &Tok::Lt) && !scopes.is_generic(&around) {
            let name = word(tokens.get(i + 1));
            let full = if around.is_empty() { name.to_string() } else { format!("{around}.{name}") };
            let hidden = format!("{name}{MARK}{LOCAL}b{}", tokens[i + 1].span.start);
            classes.insert(full, Class { at: i + 1, hidden });
        }
    }
    // The names that change: the first and last token, and the class.
    let mut found: Vec<(usize, usize, String)> = Vec::new();
    let constraints = constraints(tokens);
    let mut scopes = Scopes::default();
    for i in 0..tokens.len() {
        let around = scopes.around().to_string();
        scopes.see(tokens, i);
        let starts = matches!(tokens[i].tok, Tok::Ident(_)) && !(i > 0 && matches!(tokens[i - 1].tok, Tok::Dot));
        let mut note = |at: usize| -> usize {
            let names = chain(tokens, at);
            let last = at + (2 * names.len()).saturating_sub(2);
            if let Some(class) = meant(&classes, &names, &around) {
                found.push((at, last, class));
            }
            last + 1
        };
        if protocol_at(tokens, i) {
            // What it inherits from, and what `Self` does.
            let Some(body) = (i..tokens.len()).find(|k| tokens[*k].tok == Tok::LBrace) else { continue };
            let mut depth = 0;
            for k in i + 2..body {
                match tokens[k].tok {
                    Tok::Lt => depth += 1,
                    Tok::Gt => depth -= 1,
                    Tok::Colon | Tok::Comma | Tok::Amp | Tok::Op(BinOp::BitAnd) if depth == 0 => {
                        let of = word(tokens.get(k - 1));
                        let after = (i..k).any(|j| tokens[j].tok == Tok::Where);
                        if !after || tokens[k].tok != Tok::Comma && of == "Self" {
                            note(k + 1);
                        }
                    }
                    _ => {}
                }
            }
        } else if starts && !constraints[i] && !(i > 0 && is_and(tokens, i - 1)) {
            let first = chain(tokens, i);
            let mut end = i + 2 * first.len() - 1;
            if !is_and(tokens, end) {
                continue;
            }
            note(i);
            while is_and(tokens, end) && matches!(tokens.get(end + 1).map(|t| &t.tok), Some(Tok::Ident(_))) {
                end = note(end + 1);
            }
        }
    }
    if found.is_empty() {
        return;
    }
    let used: BTreeSet<&String> = found.iter().map(|(_, _, c)| c).collect();
    let mut more = Vec::new();
    for name in used {
        let class = &classes[name];
        more.extend(declarations(name, class, &tokens[class.at]));
    }
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len() + more.len());
    let mut i = 0;
    found.sort();
    found.dedup();
    let mut next = found.into_iter().peekable();
    while i < tokens.len() {
        if let Some((_, last, class)) = next.next_if(|f| f.0 == i) {
            let span = tokens[i].span.to(tokens[last].span);
            out.push(Token { tok: Tok::Ident(classes[&class].hidden.clone()), span, ..tokens[i].clone() });
            i = last + 1;
            continue;
        }
        if tokens[i].tok == Tok::Eof {
            out.append(&mut more);
        }
        out.push(tokens[i].clone());
        i += 1;
    }
    out.append(&mut more);
    *tokens = out;
}

/// Whether the `&` of `P & Q` is at token `i`.
fn is_and(tokens: &[Token], i: usize) -> bool {
    tokens.get(i).is_some_and(|t| matches!(t.tok, Tok::Amp | Tok::Op(BinOp::BitAnd)))
}

fn protocol_at(tokens: &[Token], i: usize) -> bool {
    word(tokens.get(i)) == "protocol"
        && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_)))
        && (i == 0 || tokens[i - 1].tok != Tok::Dot)
}

/// Which tokens are in constraints or say what a type inherits from, where a
/// class is fine.
fn constraints(tokens: &[Token]) -> Vec<bool> {
    let mut out = vec![false; tokens.len()];
    let mut i = 0;
    while i < tokens.len() {
        let w = word(tokens.get(i));
        let named = matches!(tokens[i].tok, Tok::Func | Tok::Struct | Tok::Enum) || matches!(w, "class" | "actor");
        let own = tokens[i].tok == Tok::Init || w == "subscript";
        let to = if named && is(tokens, i + 2, &Tok::Lt) || own && is(tokens, i + 1, &Tok::Lt) {
            let mut depth = 0;
            (i..tokens.len()).find(|k| {
                depth += match tokens[*k].tok {
                    Tok::Lt => 1,
                    Tok::Gt => -1,
                    _ => 0,
                };
                depth == 0 && tokens[*k].tok == Tok::Gt || tokens[*k].tok == Tok::LBrace
            })
        } else if tokens[i].tok == Tok::Where {
            (i..tokens.len()).find(|k| tokens[*k].tok == Tok::LBrace || *k > i && tokens[*k].newline_before)
        } else {
            None
        };
        let inherits = !matches!(tokens[i].tok, Tok::Func)
            && (named || w == "extension" || w == "associatedtype")
            && matches!(tokens.get(i + 1).map(|t| &t.tok), Some(Tok::Ident(_)));
        let end = (i..tokens.len()).find(|k| {
            let t = &tokens[*k];
            matches!(t.tok, Tok::LBrace | Tok::RBrace) || w == "associatedtype" && *k > i && t.newline_before
        });
        let to = if inherits { end.max(to) } else { to };
        let to = to.or((w == "some" || w == "extension").then_some((i + 2).min(tokens.len() - 1)));
        if let Some(to) = to {
            out[i..=to].fill(true);
        }
        i += 1;
    }
    out
}

/// `protocol Hidden: AnyObject { var __tsSuper: Base { get } }` and
/// `extension Base: Hidden { var __tsSuper: Base { return self } }`, each
/// with a name of its own for the property.
fn declarations(name: &str, class: &Class, at: &Token) -> Vec<Token> {
    let property = format!("{SUPER}{}", at.span.start);
    let ident = |s: &str| Tok::Ident(s.to_string());
    let path = || {
        let mut out = Vec::new();
        for (k, part) in name.split('.').enumerate() {
            if k > 0 {
                out.push(Tok::Dot);
            }
            out.push(ident(part));
        }
        out
    };
    let var = || [Tok::Var, ident(&property), Tok::Colon].into_iter().chain(path()).chain([Tok::LBrace]);
    let first = [ident("protocol"), ident(&class.hidden), Tok::Colon, ident("AnyObject"), Tok::LBrace];
    let protocol = first.into_iter().chain(var()).chain([ident("get"), Tok::RBrace, Tok::RBrace]);
    let extension = [ident("extension")].into_iter().chain(path()).chain([Tok::Colon, ident(&class.hidden)]);
    let extension = extension.chain([Tok::LBrace, ident("nonisolated")]).chain(var());
    let extension = extension.chain([Tok::Return, Tok::SelfKw, Tok::RBrace, Tok::RBrace]);
    let made = |toks: Vec<Tok>| {
        toks.into_iter().enumerate().map(|(k, tok)| Token {
            tok,
            newline_before: k == 0,
            space_before: true,
            ..at.clone()
        })
    };
    made(protocol.collect()).chain(made(extension.collect())).collect()
}
