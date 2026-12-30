//! `_read` and `_modify`: accessors that `yield` a place instead of giving
//! back a copy. A `_read` is a getter whose `yield x` returns `x`, and a
//! `_modify` a setter whose `yield &x` is `x = $yielded`: what a change of
//! the property writes back.

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};

/// The setter's parameter.
pub(crate) const YIELDED: &str = "$yielded";

/// The value that a `_read` accessor gave, in what follows its `yield`.
const READ: &str = "$read";

/// Whether `s` is one of the `yield`s at `at`, or has one inside.
fn holds(s: &Stmt, at: &[Span]) -> bool {
    at.iter().any(|y| s.span.start <= y.start && y.end <= s.span.end)
}

/// `body` of a `_read` with `yield`s at `at`, which are `return`s now: what
/// follows one runs before the function returns.
pub(crate) fn settle(body: &mut Block, at: &[Span]) -> Result<()> {
    let Some(i) = body.stmts.iter().position(|s| holds(s, at)) else { return Ok(()) };
    if i + 1 == body.stmts.len() {
        return Ok(());
    }
    if at.contains(&body.stmts[i].span)
        && let Some(again) = body.stmts[i + 1..].iter().find(|s| holds(s, at))
    {
        return Err(Diagnostic::error(again.span, "accessor must not yield more than once"));
    }
    let span = body.stmts[i].span;
    let StmtKind::Return(Some(value)) = &body.stmts[i].kind else {
        return Err(Diagnostic::error(span, "code after a statement with a 'yield' in it is not supported yet"));
    };
    let read = StmtKind::VarDecl {
        mutable: false,
        name: READ.into(),
        name_span: span,
        ty: None,
        init: Some(value.clone()),
        resolved: crate::ast::Type::Unknown,
    };
    body.stmts[i].kind = read;
    let kind = StmtKind::Return(Some(Expr::new(ExprKind::Name(READ.into()), span)));
    body.stmts.push(Stmt { kind, span });
    Ok(())
}
