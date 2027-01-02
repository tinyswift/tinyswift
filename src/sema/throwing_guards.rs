//! `case p where try f(x):` and `repeat { } while try f()`: conditions that
//! can throw, in places where nothing can be done before them.
//!
//! ```text
//! switch x { case .a(let n) where try f(n): A; default: B }
//! ```
//!
//! becomes
//!
//! ```text
//! var $from = 0
//! $again: while true {
//!     switch x {
//!     case .a(let n) where $from < 1:
//!         if !(try f(n)) { $from = 1; continue $again }
//!         A
//!         break $again
//!     default: B; break $again
//!     }
//! }
//! ```

use crate::ast::*;
use crate::diag::Span;

use super::definite::children;
use super::write_back::variable;

/// Whether `e` has a `try`, `try?` or `try!` of its own.
fn tries(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Try(..) => true,
        ExprKind::Closure(_) => false,
        _ => children(e).into_iter().any(tries),
    }
}

fn name(n: &str, span: Span) -> Expr {
    Expr::new(ExprKind::Name(n.to_string()), span)
}

fn int(n: usize, span: Span) -> Expr {
    Expr::new(ExprKind::Int(n as i128), span)
}

/// `if !(c) { then }`
fn unless(c: Expr, then: Vec<Stmt>) -> Stmt {
    let span = c.span;
    let inner = Expr::new(ExprKind::Paren(Box::new(c)), span);
    let not = Expr::new(ExprKind::Unary(UnOp::Not, Box::new(inner)), span);
    let kind = StmtKind::If { conds: vec![Cond::Expr(not)], then: Block { stmts: then }, els: None };
    Stmt { kind, span }
}

fn forever(body: Vec<Stmt>, span: Span) -> StmtKind {
    let always = Cond::Expr(Expr::new(ExprKind::Bool(true), span));
    StmtKind::While { conds: vec![always], body: Block { stmts: body } }
}

/// Makes each `break` in `b` that leaves the statement around it leave the
/// one named `label`. Returns false if a `continue` there goes on with a loop.
fn leave(b: &mut Block, label: &str, breaks: bool) -> bool {
    let mut ok = true;
    for s in &mut b.stmts {
        ok &= match &mut s.kind {
            StmtKind::Break(to @ None) => {
                if breaks {
                    *to = Some(label.to_string());
                }
                true
            }
            StmtKind::Continue(None) => false,
            StmtKind::If { then, els, .. } => {
                leave(then, label, breaks) & els.as_mut().is_none_or(|e| leave(e, label, breaks))
            }
            StmtKind::Guard { els: b, .. } | StmtKind::Block(b) | StmtKind::Defer(b) => leave(b, label, breaks),
            StmtKind::DoCatch { body, catches, .. } => {
                let all = leave(body, label, breaks);
                catches.iter_mut().fold(all, |all, c| leave(&mut c.body, label, breaks) && all)
            }
            StmtKind::Switch { cases, .. } => {
                let left: Vec<bool> = cases.iter_mut().map(|c| leave(&mut c.body, label, false)).collect();
                !left.contains(&false)
            }
            StmtKind::Labeled { body, .. } => {
                let mut one = Block {
                    stmts: vec![std::mem::replace(&mut **body, Stmt { kind: StmtKind::Break(None), span: s.span })],
                };
                let ok = leave(&mut one, label, breaks);
                **body = one.stmts.pop().unwrap();
                ok
            }
            _ => true,
        };
    }
    ok
}

/// Rewrites `s` if it has such a condition.
pub(super) fn expand(s: &mut Stmt) {
    let span = s.span;
    let label = format!("$again{}", span.start);
    if let StmtKind::RepeatWhile { body, cond } = &mut s.kind {
        let mut inner = body.clone();
        if tries(cond) && leave(&mut inner, &label, true) {
            let end = Stmt { kind: StmtKind::Break(Some(label.clone())), span };
            let body = Stmt { kind: StmtKind::Block(inner), span };
            let again = Stmt { kind: forever(vec![body, unless(cond.clone(), vec![end])], span), span };
            s.kind = StmtKind::Labeled { label, body: Box::new(again) };
        }
        return;
    }
    let StmtKind::Switch { subject, cases } = &s.kind else { return };
    let throws = |c: &SwitchCase| c.guard.as_ref().is_some_and(tries);
    if !cases.iter().any(throws) {
        return;
    }
    let from = format!("$from{}", span.start);
    let mut cases = cases.clone();
    for (k, c) in cases.iter_mut().enumerate() {
        if !leave(&mut c.body, &label, true) {
            return;
        }
        let Some(g) = c.guard.take() else {
            c.body.stmts.push(Stmt { kind: StmtKind::Break(Some(label.clone())), span: c.span });
            continue;
        };
        let at = g.span;
        let left = ExprKind::Binary(BinOp::Lt, Box::new(name(&from, at)), Box::new(int(k + 1, at)));
        let left = Expr::new(left, at);
        if tries(&g) {
            let next = StmtKind::Assign { target: name(&from, at), op: AssignOp::Assign, value: int(k + 1, at) };
            let next = Stmt { kind: next, span: at };
            let again = Stmt { kind: StmtKind::Continue(Some(label.clone())), span: at };
            c.body.stmts.insert(0, unless(g, vec![next, again]));
            c.guard = Some(left);
        } else {
            c.guard = Some(Expr::new(ExprKind::Binary(BinOp::And, Box::new(left), Box::new(g)), at));
        }
        c.body.stmts.push(Stmt { kind: StmtKind::Break(Some(label.clone())), span: c.span });
    }
    for c in &mut cases {
        // (What ends already needs no `break`.)
        let n = c.body.stmts.len();
        if super::block_exits(&Block { stmts: c.body.stmts[..n - 1].to_vec() }) {
            c.body.stmts.pop();
        }
    }
    let value = format!("$value{}", span.start);
    let stmt = |kind: StmtKind| Stmt { kind, span };
    let plain = matches!(subject.kind, ExprKind::Name(_) | ExprKind::SelfRef);
    let mut out = Vec::new();
    let subject = if plain {
        subject.clone()
    } else {
        out.push(variable(false, value.clone(), Some(subject.clone()), span));
        name(&value, subject.span)
    };
    out.push(variable(true, from.clone(), Some(int(0, span)), span));
    let switch = stmt(StmtKind::Switch { subject, cases });
    out.push(stmt(StmtKind::Labeled { label, body: Box::new(stmt(forever(vec![switch], span))) }));
    s.kind = StmtKind::Block(Block { stmts: out });
}
