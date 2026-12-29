//! Accesses that last for several statements, for `exclusivity`: a
//! `MutableSpan` of shared storage uses the array from its declaration to
//! its last use, and a `switch` over a noncopyable value in shared storage
//! uses the value while its cases run.
//!
//! `insert` puts statements around such code that end the access, however
//! the code is left, and wraps what starts it in an `ExprKind::Access` that
//! names the variable for the access (`Access::hold`):
//!
//! ```text
//! var $hold = 0
//! defer { $hold = __tsAccessDrop($hold) }
//! var s = Access(__tsMutableSpan(&c.items), $hold)
//! s[0] = 1
//! $hold = __tsAccessDrop($hold)
//! ```
//!
//! `exclusivity` then decides which of them the program needs, and `sweep`
//! removes the others.

use super::exclusivity::Shared;
use super::moves::for_each_child;
use super::parallel::{Part, functions, stmt_parts};
use super::*;

const PREFIX: &str = "$hold";
/// The builtin that ends the access of a hold's variable, if it has begun.
pub const DROP: &str = "__tsAccessDrop";

/// Whether `name` is the variable of a hold.
pub(super) fn is_hold(name: &str) -> bool {
    name.starts_with(PREFIX)
}

struct Inserter<'a, 'b> {
    cx: &'a Checker,
    shared: &'a Shared<'b>,
    count: usize,
}

/// Puts in all holds that may be needed. Returns whether there are any,
/// and the variables of those in top-level code.
pub(super) fn insert(program: &mut Program, cx: &Checker, shared: &Shared) -> (bool, Vec<String>) {
    let mut ins = Inserter { cx, shared, count: 0 };
    for item in &mut program.items {
        for f in functions(item).iter_mut().filter(|f| !stdlib::is_library(f.name_span)) {
            ins.block(&mut f.body.stmts, &mut |_| false);
        }
    }
    let inside = ins.count;
    let mut top: Vec<Stmt> = Vec::new();
    for item in &program.items {
        if let Item::Stmt(s) = item {
            top.push(s.clone());
        }
    }
    // Functions may use the variables of top-level code at any time.
    let items = &mut program.items;
    ins.block(&mut top, &mut |names| {
        items.iter_mut().any(|i| functions(i).iter_mut().any(|f| block_mentions(&mut f.body, names).0))
    });
    let mut globals = Vec::new();
    if ins.count > inside {
        for s in &top {
            if let StmtKind::VarDecl { name, .. } = &s.kind
                && is_hold(name)
            {
                globals.push(name.clone());
            }
        }
        program.items.retain(|i| !matches!(i, Item::Stmt(_)));
        program.items.extend(top.into_iter().map(Item::Stmt));
    }
    (ins.count > 0, globals)
}

/// Whether `e` uses one of the variables `names`, and whether a closure
/// does, which may run later.
fn mentions(e: &mut Expr, names: &[String]) -> (bool, bool) {
    match &mut e.kind {
        ExprKind::Name(n) => (names.contains(n), false),
        ExprKind::Closure(c) => {
            let used = block_mentions(&mut c.body, names).0;
            (used, used)
        }
        _ => {
            let mut found = (false, false);
            for_each_child(e, &mut |c| found = either(found, mentions(c, names)));
            found
        }
    }
}

fn either(a: (bool, bool), b: (bool, bool)) -> (bool, bool) {
    (a.0 | b.0, a.1 | b.1)
}

fn stmt_mentions(s: &mut Stmt, names: &[String]) -> (bool, bool) {
    let mut found = (false, false);
    stmt_parts(s, &mut |part| match part {
        Part::Value(e) | Part::Target(e) => found = either(found, mentions(e, names)),
        Part::Func(f) => {
            let used = block_mentions(&mut f.body, names).0;
            found = either(found, (used, used));
        }
    });
    // What is deferred runs at the end of the scope.
    (found.0, found.1 || (found.0 && matches!(s.kind, StmtKind::Defer(_))))
}

fn block_mentions(b: &mut Block, names: &[String]) -> (bool, bool) {
    b.stmts.iter_mut().fold((false, false), |found, s| either(found, stmt_mentions(s, names)))
}

/// Calls `f` on the blocks right inside `s`.
pub(crate) fn inner_blocks(s: &mut Stmt, f: &mut dyn FnMut(&mut Block)) {
    match &mut s.kind {
        StmtKind::If { then, els, .. } => {
            f(then);
            els.iter_mut().for_each(f);
        }
        StmtKind::Guard { els: b, .. }
        | StmtKind::While { body: b, .. }
        | StmtKind::RepeatWhile { body: b, .. }
        | StmtKind::ForRange { body: b, .. }
        | StmtKind::ForEach { body: b, .. }
        | StmtKind::Block(b)
        | StmtKind::Defer(b) => f(b),
        StmtKind::Switch { cases, .. } => cases.iter_mut().for_each(|c| f(&mut c.body)),
        StmtKind::DoCatch { body, catches, .. } => {
            f(body);
            catches.iter_mut().for_each(|c| f(&mut c.body));
        }
        StmtKind::Labeled { body, .. } => inner_blocks(body, f),
        StmtKind::LocalFunc(d) => f(&mut d.body),
        StmtKind::VarDecl { .. }
        | StmtKind::Assign { .. }
        | StmtKind::Expr(_)
        | StmtKind::Throw(_)
        | StmtKind::Return(_)
        | StmtKind::Break(_)
        | StmtKind::Continue(_)
        | StmtKind::TupleDecl { .. } => {}
    }
}

/// Calls `f` on the bodies of the closures in `e`.
fn closure_bodies(e: &mut Expr, f: &mut dyn FnMut(&mut Block)) {
    if let ExprKind::Closure(c) = &mut e.kind {
        return f(&mut c.body);
    }
    for_each_child(e, &mut |c| closure_bodies(c, f));
}

/// Calls `f` on the expressions of `s` itself, not those of blocks in it.
pub(super) fn own_exprs(s: &mut Stmt, f: &mut dyn FnMut(&mut Expr)) {
    let mut blocks = Vec::new();
    inner_blocks(s, &mut |b| blocks.push(std::mem::take(b)));
    stmt_parts(s, &mut |part| {
        if let Part::Value(e) | Part::Target(e) = part {
            f(e);
        }
    });
    let mut blocks = blocks.into_iter();
    inner_blocks(s, &mut |b| *b = blocks.next().expect("as many blocks as before"));
}

impl Inserter<'_, '_> {
    /// `used_outside` tells whether code elsewhere uses one of the variables
    /// given, which this block declares.
    fn block(&mut self, stmts: &mut Vec<Stmt>, used_outside: &mut dyn FnMut(&[String]) -> bool) {
        for s in stmts.iter_mut() {
            inner_blocks(s, &mut |b| self.block(&mut b.stmts, &mut |_| false));
            own_exprs(s, &mut |e| closure_bodies(e, &mut |b| self.block(&mut b.stmts, &mut |_| false)));
        }
        let mut i = 0;
        while i < stmts.len() {
            let span = stmts[i].span;
            if let Some(names) = self.span_of_shared(&stmts[i]) {
                let end = last_use(&mut stmts[i..], names, used_outside, self.cx) + i;
                let name = self.next();
                stmts.insert(end + 1, drop_stmt(&name, span));
                let StmtKind::VarDecl { init: Some(init), .. } = &mut stmts[i].kind else { unreachable!() };
                wrap(init, &name, true);
                stmts.splice(i..i, start(&name, span));
                i += 2;
            } else if let Some(subject) = switch_subject(&mut stmts[i])
                && self.cx.noncopyable(subject.ty)
                && self.shared.is_shared(subject)
            {
                let name = self.next();
                wrap(subject, &name, false);
                let switch = std::mem::replace(&mut stmts[i], Stmt { kind: StmtKind::Return(None), span });
                let [var, defer] = start(&name, span);
                let block = Block { stmts: vec![var, defer, switch, drop_stmt(&name, span)] };
                stmts[i].kind = StmtKind::Block(block);
            }
            i += 1;
        }
    }

    fn next(&mut self) -> String {
        self.count += 1;
        format!("{PREFIX}{}", self.count)
    }

    /// The variable that `s` declares, if it is a `MutableSpan` of storage
    /// that other code can get at.
    fn span_of_shared(&self, s: &Stmt) -> Option<Vec<String>> {
        let StmtKind::VarDecl { name, init: Some(init), .. } = &s.kind else { return None };
        let place = spans::mutable_span_of(self.cx, init)?;
        self.shared.is_shared(place).then(|| vec![name.clone()])
    }
}

/// The index of the last statement that uses the span the first declares,
/// or a span made from it.
fn last_use(
    stmts: &mut [Stmt],
    mut names: Vec<String>,
    used_outside: &mut dyn FnMut(&[String]) -> bool,
    cx: &Checker,
) -> usize {
    let mut last = 0;
    for i in 1..stmts.len() {
        let (used, later) = stmt_mentions(&mut stmts[i], &names);
        if later {
            return stmts.len() - 1;
        }
        if used {
            last = i;
            if let StmtKind::VarDecl { name, resolved, .. } = &stmts[i].kind
                && cx.span_type(*resolved).is_some()
            {
                names.push(name.clone());
            }
        }
    }
    if used_outside(&names) { stmts.len() - 1 } else { last }
}

fn switch_subject(s: &mut Stmt) -> Option<&mut Expr> {
    match &mut s.kind {
        StmtKind::Switch { subject, .. } => Some(subject),
        StmtKind::Labeled { body, .. } => switch_subject(body),
        _ => None,
    }
}

fn wrap(e: &mut Expr, name: &str, write: bool) {
    let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
    let (span, ty) = (inner.span, inner.ty);
    let access = Access { name: String::new(), field: None, number: 0, write, long: true, hold: Some(name.into()) };
    *e = Expr { kind: ExprKind::Access(Box::new(inner), access), span, ty };
}

fn variable(name: &str, span: Span) -> Expr {
    Expr { kind: ExprKind::Name(name.into()), span, ty: Type::Int }
}

fn start(name: &str, span: Span) -> [Stmt; 2] {
    let zero = Expr { kind: ExprKind::Int(0), span, ty: Type::Int };
    let var = StmtKind::VarDecl {
        mutable: true,
        name: name.into(),
        name_span: span,
        ty: None,
        init: Some(zero),
        resolved: Type::Int,
    };
    let defer = StmtKind::Defer(Block { stmts: vec![drop_stmt(name, span)] });
    [Stmt { kind: var, span }, Stmt { kind: defer, span }]
}

/// `$hold = __tsAccessDrop($hold)`, which gives 0.
fn drop_stmt(name: &str, span: Span) -> Stmt {
    let call = ExprKind::Call {
        callee: Callee::Name(DROP.into(), span),
        args: vec![Arg { label: None, value: variable(name, span) }],
        target: CallTarget::Builtin(DROP.into()),
    };
    let value = Expr { kind: call, span, ty: Type::Int };
    Stmt { kind: StmtKind::Assign { target: variable(name, span), op: AssignOp::Assign, value }, span }
}

/// Removes the holds that are not in `kept`.
pub(super) fn sweep(program: &mut Program, kept: &HashSet<String>) {
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            sweep_inside(s, kept);
        }
        for f in functions(item) {
            sweep_block(&mut f.body, kept);
        }
    }
    program.items.retain(|i| !matches!(i, Item::Stmt(s) if is_unused(s, kept)));
}

fn sweep_block(b: &mut Block, kept: &HashSet<String>) {
    b.stmts.retain(|s| !is_unused(s, kept));
    b.stmts.iter_mut().for_each(|s| sweep_inside(s, kept));
}

fn sweep_inside(s: &mut Stmt, kept: &HashSet<String>) {
    inner_blocks(s, &mut |b| sweep_block(b, kept));
    own_exprs(s, &mut |e| {
        closure_bodies(e, &mut |b| sweep_block(b, kept));
    });
}

/// Whether `s` is part of a hold that the program does without.
fn is_unused(s: &Stmt, kept: &HashSet<String>) -> bool {
    let unused = |n: &String| is_hold(n) && !kept.contains(n);
    match &s.kind {
        StmtKind::VarDecl { name, .. } => unused(name),
        StmtKind::Assign { target: Expr { kind: ExprKind::Name(n), .. }, .. } => unused(n),
        StmtKind::Defer(b) => b.stmts.len() == 1 && is_unused(&b.stmts[0], kept),
        _ => false,
    }
}
