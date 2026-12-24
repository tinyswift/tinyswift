//! Closures that capture `inout` parameters. A closure passed directly
//! as a non-escaping argument may use an `inout` parameter; the function
//! then works on a local copy, written back when it returns (Swift's
//! copy-in, copy-out model of `inout`), so backends see an ordinary
//! captured variable.

use super::*;

/// Whether a closure in `b` refers to a variable called `name`.
pub(super) fn captured_in_closure(b: &Block, name: &str) -> bool {
    block_any(b, &mut |e| mentions(e, name, false))
}

fn mentions(e: &Expr, name: &str, inside: bool) -> bool {
    match &e.kind {
        ExprKind::Closure(c) => block_any(&c.body, &mut |x| mentions(x, name, true)),
        ExprKind::Name(n) if inside && n == name => true,
        _ => definite::children(e).into_iter().any(|c| mentions(c, name, inside)),
    }
}

fn block_any(b: &Block, f: &mut dyn FnMut(&Expr) -> bool) -> bool {
    b.stmts.iter().any(|s| stmt_any(s, f))
}

fn conds_any(conds: &[Cond], f: &mut dyn FnMut(&Expr) -> bool) -> bool {
    conds.iter().any(|c| match c {
        Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => f(e),
    })
}

fn stmt_any(s: &Stmt, f: &mut dyn FnMut(&Expr) -> bool) -> bool {
    match &s.kind {
        StmtKind::VarDecl { init, .. } => init.as_ref().is_some_and(&mut *f),
        StmtKind::Assign { target, value, .. } => f(target) || f(value),
        StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } => {
            f(e)
        }
        StmtKind::If { conds, then, els } => {
            conds_any(conds, f) || block_any(then, f) || els.as_ref().is_some_and(|b| block_any(b, f))
        }
        StmtKind::Guard { conds, els } => conds_any(conds, f) || block_any(els, f),
        StmtKind::While { conds, body } => conds_any(conds, f) || block_any(body, f),
        StmtKind::Switch { subject, cases } => {
            f(subject) || cases.iter().any(|c| c.guard.as_ref().is_some_and(&mut *f) || block_any(&c.body, f))
        }
        StmtKind::RepeatWhile { body, cond } => block_any(body, f) || f(cond),
        StmtKind::ForRange { lo, hi, body, .. } => f(lo) || f(hi) || block_any(body, f),
        StmtKind::ForEach { seq, body, .. } => f(seq) || block_any(body, f),
        StmtKind::Block(b) | StmtKind::Defer(b) => block_any(b, f),
        StmtKind::DoCatch { body, catches, .. } => {
            block_any(body, f) || catches.iter().any(|c| c.guard.as_ref().is_some_and(&mut *f) || block_any(&c.body, f))
        }
        StmtKind::Labeled { body, .. } => stmt_any(body, f),
        _ => false,
    }
}

/// The hidden name under which an `inout` parameter stays reachable once
/// its local copy shadows it.
pub(super) fn param_alias(name: &str) -> String {
    format!("$inout {name}")
}

/// `var x = <param>` and `defer { <param> = x }`, for the start of the body.
pub(super) fn copy_stmts(name: &str, span: Span) -> Vec<Stmt> {
    let param = || Expr::new(ExprKind::Name(param_alias(name)), span);
    let local = Expr::new(ExprKind::Name(name.to_string()), span);
    let back = Stmt { kind: StmtKind::Assign { target: param(), op: AssignOp::Assign, value: local }, span };
    vec![
        Stmt {
            kind: StmtKind::VarDecl {
                mutable: true,
                name: name.to_string(),
                name_span: span,
                ty: None,
                init: Some(param()),
                resolved: Type::Unknown,
            },
            span,
        },
        Stmt { kind: StmtKind::Defer(Block { stmts: vec![back] }), span },
    ]
}
