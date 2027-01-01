//! Patterns that ask for an `any P`. Before parsing,
//!
//! ```swift
//! case let s as any Shape where s.area > 2: show(s)
//! ```
//!
//! becomes the following, and so do the clauses of a `catch`:
//!
//! ```swift
//! case let $c where $c is any Shape && { (s: any Shape) -> Bool in s.area > 2 }($c as! any Shape):
//!     let s = $c as! any Shape; show(s)
//! ```
//!
//! As selfhost/anypatterns.swift.

use crate::ast::{Block, ExprKind, Stmt, StmtKind};
use crate::diag::Span;
use crate::lexer::{Tok, Token};
use crate::wrappers::quote;

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn deeper(t: &Token) -> i32 {
    match t.tok {
        Tok::LParen | Tok::LBracket | Tok::LBrace => 1,
        Tok::RParen | Tok::RBracket | Tok::RBrace => -1,
        _ => 0,
    }
}

/// Where the pattern or condition that starts at `from` ends: at the first
/// token outside brackets that `stop` names.
fn end(tokens: &[Token], from: usize, stop: impl Fn(&Token) -> bool) -> Option<usize> {
    let mut depth = 0;
    let mut choices = 0;
    for (k, t) in tokens.iter().enumerate().skip(from) {
        if depth == 0 && stop(t) && (choices == 0 || t.tok != Tok::Colon) {
            return Some(k);
        }
        match t.tok {
            Tok::Question if depth == 0 && t.space_before => choices += 1,
            Tok::Colon if depth == 0 => choices -= 1,
            _ => {}
        }
        depth += deeper(t);
        if depth < 0 {
            return None;
        }
    }
    None
}

/// How many statements at the start of `b` only name what such a pattern has
/// found.
pub fn bindings(b: &Block) -> usize {
    let finds = |s: &&Stmt| {
        let StmtKind::VarDecl { init: Some(e), .. } = &s.kind else { return false };
        matches!(&e.kind, ExprKind::Cast { value, .. } if matches!(&value.kind, ExprKind::Name(n) if n == "$c"))
    };
    b.stmts.iter().take_while(finds).count()
}

/// Rewrites the patterns of this kind in `tokens`.
pub fn expand(tokens: &mut Vec<Token>) {
    // An `Any` that holds an optional (`x as Any`) matches what that holds,
    // and a number in JSON is of every type of numbers.
    let of_optionals = tokens.windows(2).any(|t| word(t.first()) == "as" && word(t.get(1)) == "Any")
        || tokens.iter().any(|t| word(Some(t)) == "JSONSerialization");
    let mut k = 0;
    while k + 3 < tokens.len() {
        let is_catch = word(tokens.get(k)) == "catch";
        if is_catch || tokens[k].tok == Tok::Case {
            expand_one(tokens, k + 1, if is_catch { Tok::LBrace } else { Tok::Colon }, of_optionals);
        }
        k += 1;
    }
}

fn expand_one(tokens: &mut Vec<Token>, start: usize, body: Tok, of_optionals: bool) -> Option<()> {
    // `let s as any P` or `is any P`, and the same with `[T]`
    let binds = matches!(tokens[start].tok, Tok::Let | Tok::Var);
    let ty = if binds && word(tokens.get(start + 2)) == "as" {
        start + 3
    } else if word(tokens.get(start)) == "is" {
        start + 1
    } else {
        return None;
    };
    // (An `Any` that holds a `[Int]` matches `[Any]`, too.)
    let is_collection = tokens.get(ty).is_some_and(|t| t.tok == Tok::LBracket);
    if word(tokens.get(ty)) != "any" && !is_collection && !(of_optionals && body == Tok::Colon) {
        return None;
    }
    let ty_end = end(tokens, ty, |t| t.tok == body || matches!(t.tok, Tok::Where | Tok::Comma | Tok::Assign))?;
    let is_name = |t: &Token| matches!(t.tok, Tok::Ident(_) | Tok::Dot);
    if word(tokens.get(ty)) != "any" && !is_collection && !tokens[ty..ty_end].iter().all(is_name) {
        return None;
    }
    let guarded = tokens[ty_end].tok == Tok::Where;
    let done = if guarded { end(tokens, ty_end + 1, |t| t.tok == body)? } else { ty_end };
    if tokens[done].tok != body {
        return None;
    }
    let at: Span = tokens[start].span;
    let ty = tokens[ty..ty_end].to_vec();
    let mut out = quote("let ts__c where ts__c is", at);
    out.extend(ty.clone());
    if guarded {
        let guard = &tokens[ty_end + 1..done];
        out.extend(quote("&& ", at));
        if binds {
            out.extend(quote("({ (", at));
            out.push(tokens[start + 1].clone());
            out.extend(quote(":", at));
            out.extend(ty.clone());
            out.extend(quote(") -> Bool in", at));
            out.extend_from_slice(guard);
            out.extend(quote("})(ts__c as!", at));
            out.extend(ty.clone());
        } else {
            out.extend(quote("(", at));
            out.extend_from_slice(guard);
        }
        out.extend(quote(")", at));
    }
    out.push(tokens[done].clone());
    if binds {
        out.push(tokens[start].clone());
        out.push(tokens[start + 1].clone());
        out.extend(quote("= ts__c as!", at));
        out.extend(ty);
        out.extend(quote(";", at));
    }
    out[0].space_before = true;
    tokens.splice(start..=done, out);
    Some(())
}
