//! Closures that capture `inout` parameters, or `self` in a mutating
//! method. A closure passed directly as a non-escaping argument may use
//! them, and so may a local function; the function then works on a local copy, written back when it
//! returns (Swift's copy-in, copy-out model of `inout`), so backends see
//! an ordinary captured variable.

use super::pointer_arguments::PointerFunctions;
use super::*;

/// Whether a closure or local function in `b` refers to a variable called
/// `name`.
pub(super) fn captured_in_closure(b: &Block, name: &str, pointers: &PointerFunctions) -> bool {
    let uses = |x: &Expr| matches!(&x.kind, ExprKind::Name(n) if n == name);
    in_block(b, &uses, false) || in_block(b, &|x| pointers.moves(x, &uses), true)
}

/// Whether a closure or local function in `b` uses `self`, explicitly or
/// through one of `members` (the names of its properties and methods).
pub(super) fn self_in_closure(b: &Block, members: &HashSet<String>, pointers: &PointerFunctions) -> bool {
    let uses = |x: &Expr| match &x.kind {
        ExprKind::SelfRef => true,
        ExprKind::Name(n) | ExprKind::Call { callee: Callee::Name(n, _), .. } => members.contains(n),
        _ => false,
    };
    in_block(b, &uses, false) || in_block(b, &|x| pointers.moves(x, &uses), true)
}

/// Whether local function `f` refers to itself.
pub(super) fn is_recursive(f: &FuncDecl) -> bool {
    let uses = |x: &Expr| matches!(&x.kind, ExprKind::Name(n) | ExprKind::Call { callee: Callee::Name(n, _), .. } if *n == f.name);
    in_block(&f.body, &uses, true)
}

/// Whether `pred` holds for an expression of `e`, in a closure or local
/// function unless `inside` already.
fn in_expr(e: &Expr, pred: &dyn Fn(&Expr) -> bool, inside: bool) -> bool {
    match &e.kind {
        ExprKind::Closure(c) => in_block(&c.body, pred, true),
        _ if inside && pred(e) => true,
        _ => definite::children(e).into_iter().any(|c| in_expr(c, pred, inside)),
    }
}

fn in_block(b: &Block, pred: &dyn Fn(&Expr) -> bool, inside: bool) -> bool {
    b.stmts.iter().any(|s| in_stmt(s, pred, inside))
}

fn in_stmt(s: &Stmt, pred: &dyn Fn(&Expr) -> bool, inside: bool) -> bool {
    let expr = |e: &Expr| in_expr(e, pred, inside);
    let block = |b: &Block| in_block(b, pred, inside);
    let conds_any = |conds: &[Cond]| {
        conds.iter().any(|c| match c {
            Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => expr(e),
        })
    };
    match &s.kind {
        StmtKind::VarDecl { init, .. } => init.as_ref().is_some_and(expr),
        StmtKind::Assign { target, value, .. } => expr(target) || expr(value),
        StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } => {
            expr(e)
        }
        StmtKind::If { conds, then, els } => conds_any(conds) || block(then) || els.as_ref().is_some_and(block),
        StmtKind::Guard { conds, els } => conds_any(conds) || block(els),
        StmtKind::While { conds, body } => conds_any(conds) || block(body),
        StmtKind::Switch { subject, cases } => {
            expr(subject) || cases.iter().any(|c| c.guard.as_ref().is_some_and(expr) || block(&c.body))
        }
        StmtKind::RepeatWhile { body, cond } => block(body) || expr(cond),
        StmtKind::ForRange { lo, hi, body, .. } => expr(lo) || expr(hi) || block(body),
        StmtKind::ForEach { seq, body, .. } => expr(seq) || block(body),
        StmtKind::Block(b) | StmtKind::Defer(b) => block(b),
        StmtKind::DoCatch { body, catches, .. } => {
            block(body) || catches.iter().any(|c| c.guard.as_ref().is_some_and(expr) || block(&c.body))
        }
        StmtKind::Labeled { body, .. } => in_stmt(body, pred, inside),
        StmtKind::LocalFunc(f) => in_block(&f.body, pred, true),
        StmtKind::Return(None) | StmtKind::Break(_) | StmtKind::Continue(_) => false,
    }
}

/// The hidden name under which an `inout` parameter stays reachable once
/// its local copy shadows it.
pub(super) fn param_alias(name: &str) -> String {
    format!("$inout {name}")
}

/// The name that means the method's own `self` once a local copy named
/// `self` shadows it.
pub(super) const REAL_SELF: &str = "$real self";

/// `var x = <param>` and `defer { <param> = x }`, for the start of the body.
/// For `self` in a mutating method, the parameter is `REAL_SELF`.
pub(super) fn copy_stmts(name: &str, span: Span) -> Vec<Stmt> {
    let alias = if name == "self" { REAL_SELF.to_string() } else { param_alias(name) };
    let param = || Expr::new(ExprKind::Name(alias.clone()), span);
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

impl Checker {
    /// A statement of an initializer, which has no whole `self` to copy at
    /// its start: one whose closures change `self` works on a copy of its own.
    pub(super) fn stmt_of_init(&mut self, s: &mut Stmt) -> Result<()> {
        let mut again = s.clone();
        let depth = (self.scopes.len(), self.closures.len(), self.boxed.clone());
        let Err(d) = self.plain_stmt(s) else { return Ok(()) };
        if d.message != CAPTURES_SELF || self.closures.len() != depth.1 {
            return Err(d);
        }
        self.scopes.truncate(depth.0);
        self.boxed = depth.2;
        let span = s.span;
        let mut stmts = copy_stmts("self", span);
        stmts.push(std::mem::replace(&mut again, Stmt { kind: StmtKind::Break(None), span }));
        *s = Stmt { kind: StmtKind::Block(Block { stmts }), span };
        self.plain_stmt(s)
    }
}

/// The error for a closure that keeps `self` in a mutating method.
pub(super) const CAPTURES_SELF: &str = "escaping closure captures mutating 'self' parameter";

/// Whether `s` has a closure, or gets one.
pub(super) fn has_closure(s: &Stmt, pointers: &PointerFunctions) -> bool {
    in_stmt(s, &|_| true, false) || in_stmt(s, &|x| pointers.moves(x, &|_| true), true)
}
