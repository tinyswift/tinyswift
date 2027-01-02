//! Changing a computed property (or a property with observers, or an element
//! that a program's own subscript gives) in place: `s.items.append(1)`. The
//! statement changes a copy, which is written back:
//! `var t = s.items; defer { s.items = t }; t.append(1)`.

use super::holds::own_exprs;
use super::*;
use std::cell::Cell;

/// What the statement being checked changes through a getter and a setter.
#[derive(Default)]
pub(super) struct WriteBack {
    /// Where the outermost such value is, once an error came from it.
    found: Cell<Option<Span>>,
    /// Go after the statement being checked, in its scope.
    pub(super) after: Vec<Stmt>,
}

impl WriteBack {
    /// Makes `s` the statement `first`, which `s` follows.
    fn before_rest(&mut self, s: &mut Stmt, first: Stmt, span: Span) {
        let rest = std::mem::replace(s, first);
        self.after.insert(0, Stmt { span, ..rest });
    }
}

impl Checker {
    /// Notes that the value `e`, given by a getter, is changed in place, if
    /// there is a setter to give the new value to.
    pub(super) fn changed_in_place(&self, e: &Expr) {
        if self.write_back.found.get().is_some() {
            return;
        }
        // The outermost one, whose parts the others are.
        let mut at = Some(e);
        while let Some(e) = at {
            if self.is_settable(e) {
                self.write_back.found.set(Some(e.span));
            }
            at = match &e.kind {
                ExprKind::Call { callee: Callee::Method(base, ..), .. }
                | ExprKind::Member(base, ..)
                | ExprKind::TupleField(base, _)
                | ExprKind::Paren(base)
                | ExprKind::ForceUnwrap(base)
                | ExprKind::Subscript(base, _)
                    if !matches!(base.ty, Type::Class(_)) =>
                {
                    Some(base)
                }
                _ => None,
            };
        }
    }

    pub(super) fn is_settable(&self, e: &Expr) -> bool {
        if let ExprKind::Call { callee: Callee::Method(recv, name, _), target: CallTarget::Witness(_), .. } = &e.kind {
            return self.sets_opened(recv.ty, name);
        }
        if self.opened_subscript(e).is_some() {
            return true;
        }
        let ExprKind::Call { target: CallTarget::Method { symbol, .. } | CallTarget::Func(symbol), .. } = &e.kind
        else {
            return false;
        };
        let Some(sig) = self.all_sigs.get(symbol) else { return false };
        match sig.kind {
            FuncKind::Getter => sig.owner.is_some_and(|(id, _)| {
                let mut labels = sig.labels.clone();
                labels.push(None);
                self.methods.contains_key(&(id, member_key(FuncKind::Setter, &sig.name), labels))
            }),
            FuncKind::StaticGetter => {
                let owner = self.methods.iter().find(|(_, s)| s.symbol == sig.symbol).map(|(k, _)| k.0);
                let setter = format!("{STATIC_SETTER}{}", sig.name);
                owner.is_some_and(|id| {
                    self.methods.contains_key(&(id, member_key(FuncKind::Static, &setter), vec![None]))
                })
            }
            FuncKind::Normal | FuncKind::Static if is_named(&sig.name, "subscript") => self.settable_subscript(sig),
            _ => self.reads_writable_path(sig),
        }
    }

    /// Checks `s`, which may change such values.
    pub(super) fn write_back_stmt(&mut self, s: &mut Stmt) -> Result<()> {
        let simple = matches!(
            s.kind,
            StmtKind::Expr(_)
                | StmtKind::Assign { .. }
                | StmtKind::Return(Some(_))
                | StmtKind::VarDecl { init: Some(_), .. }
        );
        if !simple || !self.any_setter {
            if !self.any_setter {
                return self.checked_stmt(s);
            }
            let apart = self.condition_apart(s);
            // (The blocks in `s` have their own.)
            let after = std::mem::take(&mut self.write_back.after);
            let r = if apart { self.write_back_stmt(s) } else { self.checked_stmt(s) };
            self.write_back.after.extend(after);
            return r;
        }
        let unchecked = s.clone();
        let scopes = self.scopes.len();
        let outer = self.write_back.found.take();
        let r = self.checked_stmt(s);
        let found = self.write_back.found.replace(outer);
        let (Err(error), Some(at)) = (&r, found) else { return r };
        let error = error.clone();
        self.scopes.truncate(scopes);
        *s = unchecked;
        match self.rewritten(s, at)? {
            true => {
                let after = std::mem::take(&mut self.write_back.after);
                let r = self.stmt(s);
                self.write_back.after.extend(after);
                r
            }
            false => Err(error),
        }
    }

    /// `if s.items.remove(1) != nil { ... }`: works the condition out in a
    /// statement of its own, if it changes such a value. `s` becomes that
    /// statement, and what follows it is noted.
    fn condition_apart(&mut self, s: &mut Stmt) -> bool {
        let span = s.span;
        let changes = |cx: &mut Self, c: &Cond| {
            let (Cond::Expr(value) | Cond::Let { value, .. } | Cond::Case { value, .. }) = c;
            changes_part(value) && cx.gives_back(value)
        };
        match &mut s.kind {
            StmtKind::While { conds, body } => {
                if !conds.iter().any(|c| changes_part(c.value())) {
                    return false;
                }
                // (With the names that the ones before bind, if there are any.)
                if !changes(self, &conds[0]) && conds.len() == 1 {
                    return false;
                }
                let stop = Block { stmts: vec![Stmt { kind: StmtKind::Break(None), span }] };
                let always = Cond::Expr(Expr::new(ExprKind::Bool(true), span));
                let conds = std::mem::replace(conds, vec![always]);
                let guard = Stmt { kind: StmtKind::Guard { conds, els: stop }, span };
                let rest = Stmt { kind: StmtKind::Block(std::mem::replace(body, Block { stmts: vec![] })), span };
                body.stmts = vec![guard, rest];
                // (That is no longer such a condition.)
                false
            }
            StmtKind::If { conds, .. } | StmtKind::Guard { conds, .. } => {
                if changes(self, &conds[0]) {
                    let name = self.condition_variable(conds[0].value_mut());
                    self.write_back.before_rest(s, name, span);
                    return true;
                }
                // Later ones need what the first ones bind.
                let Some(k) = (1..conds.len()).find(|k| changes_part(conds[*k].value())) else { return false };
                match &mut s.kind {
                    StmtKind::If { conds, then, els: None } => {
                        let conds = conds.split_off(k);
                        let then_block = std::mem::replace(then, Block { stmts: vec![] });
                        then.stmts = vec![Stmt { kind: StmtKind::If { conds, then: then_block, els: None }, span }];
                    }
                    StmtKind::Guard { conds, els } => {
                        let rest = StmtKind::Guard { conds: conds.split_off(k), els: els.clone() };
                        self.write_back.after.insert(0, Stmt { kind: rest, span });
                    }
                    _ => {}
                }
                false
            }
            StmtKind::Switch { subject, .. } if changes_part(subject) && self.gives_back(subject) => {
                let name = self.condition_variable(subject);
                self.write_back.before_rest(s, name, span);
                true
            }
            _ => false,
        }
    }

    /// Whether `e` is wrong only because it changes such a value.
    fn gives_back(&mut self, e: &Expr) -> bool {
        let scopes = self.scopes.len();
        let outer = self.write_back.found.take();
        let wrong = self.expr(&mut e.clone(), None).is_err();
        self.scopes.truncate(scopes);
        wrong & self.write_back.found.replace(outer).is_some()
    }

    /// Replaces the condition `e` with a variable; gives its declaration.
    fn condition_variable(&mut self, e: &mut Expr) -> Stmt {
        self.counter += 1;
        let (name, span) = (format!("condition {}", self.counter), e.span);
        let value = std::mem::replace(e, Expr::new(ExprKind::Name(name.clone()), span));
        variable(false, name, Some(value), span)
    }

    /// Puts the calls in `e` into a variable of their own, with the `try`
    /// and `await` that are around them.
    fn hoist(&mut self, e: &mut Expr, around: (bool, bool), stmts: &mut Vec<Stmt>) {
        if calls(e) {
            self.make_variable(e, around, stmts);
        }
    }

    fn make_variable(&mut self, e: &mut Expr, (tried, awaited): (bool, bool), stmts: &mut Vec<Stmt>) {
        let span = e.span;
        let mut value = e.clone();
        if tried {
            value = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(value)), span);
        }
        if awaited {
            value = Expr::new(ExprKind::Await(Box::new(value)), span);
        }
        if self.expr(&mut value.clone(), None).is_ok_and(|t| !matches!(t, Type::Nil | Type::Void)) {
            self.counter += 1;
            let name = format!("argument {}", self.counter);
            *e = Expr::new(ExprKind::Name(name.clone()), span);
            stmts.push(variable(false, name, Some(value), span));
        }
    }

    /// The same for the arguments of the calls in `e` that change `copy`.
    fn hoist_args(&mut self, e: &mut Expr, copy: &str, around: (bool, bool), stmts: &mut Vec<Stmt>) {
        let around = marked(e, around);
        if let ExprKind::Call { callee, args, .. } = &mut e.kind {
            let changes = match callee {
                Callee::Method(recv, ..) => mentions(recv, copy),
                _ => false,
            } || args.iter().any(|a| mentions(&a.value, copy));
            if changes {
                for a in args.iter_mut() {
                    if !mentions(&a.value, copy) {
                        self.hoist(&mut a.value, around, stmts);
                    }
                }
            }
        }
        moves::for_each_child(e, &mut |c| self.hoist_args(c, copy, around, stmts));
    }

    /// Puts the call in `e` that changes `copy` into a variable of its own,
    /// after what is worked out before it, unless `e` is that call.
    fn lift(&mut self, e: &mut Expr, copy: &str, around: (bool, bool), stmts: &mut Vec<Stmt>) -> Lift {
        if !mentions(e, copy) {
            return Lift::Not;
        }
        let around = marked(e, around);
        match &mut e.kind {
            ExprKind::Try(_, x) | ExprKind::Await(x) | ExprKind::Paren(x) | ExprKind::OptionalEval(x) => {
                return self.lift(x, copy, around, stmts);
            }
            ExprKind::Call { callee, args, .. } => {
                let changed = |e: &Expr| matches!(&e.kind, ExprKind::InOut(x) if is_part(x, copy));
                if matches!(callee, Callee::Method(recv, ..) if is_part(recv, copy))
                    || args.iter().any(|a| changed(&a.value))
                {
                    return Lift::Itself;
                }
            }
            // Those that may not be worked out.
            ExprKind::Binary(BinOp::And | BinOp::Or, _, b) | ExprKind::Coalesce(_, b) if mentions(b, copy) => {
                return Lift::Impossible;
            }
            ExprKind::Ternary(_, a, b) if mentions(a, copy) || mentions(b, copy) => return Lift::Impossible,
            _ => {}
        }
        let mut result = Lift::Not;
        moves::for_each_child(e, &mut |c| {
            if !matches!(result, Lift::Not) {
                return;
            }
            result = self.lift(c, copy, around, stmts);
            match result {
                Lift::Not if !matches!(c.kind, ExprKind::InOut(_)) && !is_constant(c) => {
                    self.make_variable(c, around, stmts);
                }
                Lift::Itself => {
                    self.counter += 1;
                    let name = format!("result {}", self.counter);
                    let span = c.span;
                    let mut call = std::mem::replace(c, Expr::new(ExprKind::Name(name.clone()), span));
                    if around.0 {
                        call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
                    }
                    if around.1 {
                        call = Expr::new(ExprKind::Await(Box::new(call)), span);
                    }
                    stmts.push(variable(false, name, Some(call), span));
                    result = Lift::Done;
                }
                _ => {}
            }
        });
        result
    }

    /// Makes `x?.f()` `if var t = x { t.f(); x = t }`.
    fn unchained(&mut self, s: &mut Stmt) -> Result<bool> {
        let span = s.span;
        let StmtKind::Expr(e) = &mut s.kind else { return Ok(false) };
        let ExprKind::OptionalEval(inner) = &mut e.kind else { return Ok(false) };
        let mut call = (**inner).clone();
        self.counter += 1;
        let bound = format!("chained {}", self.counter);
        let Some(base) = take_bind(&mut call, &bound) else { return Ok(false) };
        if has_bind(&mut call) {
            call = Expr::new(ExprKind::OptionalEval(Box::new(call)), span);
        }
        let t = self.expr(&mut base.clone(), None)?;
        let is_class = matches!(t.optional_inner(), Some(Type::Class(_)));
        if !is_class && !plain_expr(&base) {
            return Ok(false);
        }
        let mut then = vec![Stmt { kind: StmtKind::Expr(call), span }];
        if !is_class {
            let value = Expr::new(ExprKind::Name(bound.clone()), span);
            then.push(Stmt { kind: StmtKind::Assign { target: base.clone(), op: AssignOp::Assign, value }, span });
        }
        let cond = Cond::Let { mutable: !is_class, name: bound, name_span: span, value: base, ty: Type::Unknown };
        s.kind = StmtKind::If { conds: vec![cond], then: Block { stmts: then }, els: None };
        Ok(true)
    }

    /// Makes `s` change a copy of the value at `at`, if it can.
    fn rewritten(&mut self, s: &mut Stmt, at: Span) -> Result<bool> {
        let span = s.span;
        self.counter += 1;
        let copy = format!("changed {}", self.counter);
        let mut place = None;
        own_exprs(s, &mut |e| take_place(e, at, &copy, &mut place));
        let Some(mut place) = place else { return Ok(false) };
        if contains_bind(&place) {
            own_exprs(s, &mut |e| put_place(e, &copy, &place));
            return self.unchained(s);
        }
        let mut stmts = Vec::new();
        let mut lifted = Lift::Not;
        if !matches!(&s.kind, StmtKind::Assign { target, .. } if mentions(target, &copy)) {
            own_exprs(s, &mut |e| {
                if matches!(lifted, Lift::Not) {
                    lifted = self.lift(e, &copy, (false, false), &mut stmts);
                }
            });
        }
        match lifted {
            Lift::Not | Lift::Itself => stmts.clear(),
            Lift::Impossible => return Ok(false),
            Lift::Done => {
                for s in &mut stmts {
                    own_exprs(s, &mut |e| put_place(e, &copy, &place));
                }
                if matches!(s.kind, StmtKind::VarDecl { .. }) {
                    let first = stmts.remove(0);
                    stmts.push(std::mem::replace(s, first));
                    self.write_back.after = stmts;
                } else {
                    let changed = std::mem::replace(&mut s.kind, StmtKind::Return(None));
                    stmts.push(Stmt { kind: changed, span });
                    s.kind = StmtKind::Block(Block { stmts });
                }
                return Ok(true);
            }
        }
        // Arguments and new values come first.
        if let StmtKind::Assign { value, .. } = &mut s.kind {
            self.hoist(value, (false, false), &mut stmts);
        }
        own_exprs(s, &mut |e| self.hoist_args(e, &copy, (false, false), &mut stmts));
        // What it is part of, and its indexes, are only worked out once.
        let mut parts = Vec::new();
        once(&mut place, &mut parts);
        for e in parts {
            if has_call(e) {
                self.counter += 1;
                let name = format!("part {}", self.counter);
                let init = std::mem::replace(e, Expr::new(ExprKind::Name(name.clone()), e.span));
                stmts.push(variable(false, name, Some(init), span));
            }
        }
        let value = Expr::new(ExprKind::Name(copy.clone()), span);
        let set = StmtKind::Assign { target: place.clone(), op: AssignOp::Assign, value };
        stmts.push(variable(true, copy, Some(place), span));
        stmts.push(Stmt { kind: StmtKind::Defer(Block { stmts: vec![Stmt { kind: set, span }] }), span });
        if let StmtKind::VarDecl { name, name_span, init, ty, .. } = &mut s.kind {
            // `let x: T; do { ...; x = value }`
            let value = init.take().expect("checked by the caller");
            let span = value.span;
            if ty.is_none() {
                self.branch_vars.insert(name_span.start);
            }
            let target = Expr::new(ExprKind::Name(name.clone()), span);
            stmts.push(Stmt { kind: StmtKind::Assign { target, op: AssignOp::Assign, value }, span });
            self.write_back.after = vec![Stmt { kind: StmtKind::Block(Block { stmts }), span }];
            return Ok(true);
        }
        let changed = std::mem::replace(&mut s.kind, StmtKind::Return(None));
        stmts.push(Stmt { kind: changed, span });
        s.kind = StmtKind::Block(Block { stmts });
        Ok(true)
    }
}

/// The other way around.
fn put_place(e: &mut Expr, copy: &str, place: &Expr) {
    match &e.kind {
        ExprKind::Name(n) if n == copy => *e = place.clone(),
        _ => moves::for_each_child(e, &mut |c| put_place(c, copy, place)),
    }
}

/// Whether the chain `e` has an `x?`.
fn has_bind(e: &mut Expr) -> bool {
    let mut found = matches!(e.kind, ExprKind::BindOptional(_));
    if !found && !matches!(e.kind, ExprKind::OptionalEval(_)) {
        moves::for_each_child(e, &mut |c| found = found || has_bind(c));
    }
    found
}

/// Replaces the `x?` that the chain `e` starts with with the variable
/// `bound`; gives `x`.
fn take_bind(e: &mut Expr, bound: &str) -> Option<Expr> {
    if let ExprKind::BindOptional(inner) = &mut e.kind
        && !has_bind(inner)
    {
        let inner = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
        e.kind = ExprKind::Name(bound.to_string());
        return Some(inner);
    }
    if matches!(e.kind, ExprKind::OptionalEval(_)) {
        return None;
    }
    let mut found = None;
    moves::for_each_child(e, &mut |c| {
        if found.is_none() {
            found = take_bind(c, bound);
        }
    });
    found
}

enum Lift {
    /// The call is not in here.
    Not,
    Itself,
    Done,
    /// It is, but would not always be made.
    Impossible,
}

/// Whether `try` and `await` are around the parts of `e`.
fn marked(e: &Expr, around: (bool, bool)) -> (bool, bool) {
    match e.kind {
        ExprKind::Try(TryKind::Plain, _) => (true, around.1),
        ExprKind::Try(..) => (false, around.1),
        ExprKind::Await(_) => (around.0, true),
        _ => around,
    }
}

/// Whether the place `e` is `variable` or part of it.
fn is_part(e: &Expr, variable: &str) -> bool {
    match &e.kind {
        ExprKind::Name(n) => n == variable,
        ExprKind::Member(x, ..)
        | ExprKind::TupleField(x, _)
        | ExprKind::Paren(x)
        | ExprKind::ForceUnwrap(x)
        | ExprKind::BindOptional(x)
        | ExprKind::Subscript(x, _) => is_part(x, variable),
        _ => false,
    }
}

/// Whether `e` is the same before and after a change elsewhere.
fn is_constant(e: &Expr) -> bool {
    match e.kind {
        ExprKind::Closure(_) | ExprKind::ImplicitMember(..) => true,
        ExprKind::Name(_) | ExprKind::SelfRef | ExprKind::Call { .. } => false,
        _ => definite::children(e).into_iter().all(is_constant),
    }
}

/// Whether `e` calls a method of a part of something, which may change it.
fn changes_part(e: &Expr) -> bool {
    let part = |e: &Expr| {
        let e = match &e.without_parens().kind {
            ExprKind::ForceUnwrap(x) | ExprKind::BindOptional(x) => x.without_parens(),
            _ => e.without_parens(),
        };
        matches!(e.kind, ExprKind::Member(..) | ExprKind::Subscript(..) | ExprKind::Name(_))
    };
    matches!(&e.kind, ExprKind::Call { callee: Callee::Method(recv, ..), .. } if part(recv))
        || matches!(e.kind, ExprKind::InOut(_))
        || definite::children(e).into_iter().any(changes_part)
}

fn mentions(e: &Expr, variable: &str) -> bool {
    matches!(&e.kind, ExprKind::Name(n) if n == variable)
        || definite::children(e).into_iter().any(|c| mentions(c, variable))
}

/// Whether evaluating `e` calls something.
fn calls(e: &Expr) -> bool {
    matches!(e.kind, ExprKind::Call { .. }) || definite::children(e).into_iter().any(calls)
}

pub(super) fn variable(mutable: bool, name: String, init: Option<Expr>, span: Span) -> Stmt {
    let kind = StmtKind::VarDecl { mutable, name, name_span: span, ty: None, init, resolved: Type::Unknown };
    Stmt { kind, span }
}

/// Replaces the place at `at` in `e` with the variable `copy`.
fn take_place(e: &mut Expr, at: Span, copy: &str, place: &mut Option<Expr>) {
    if place.is_some() {
        return;
    }
    if e.span == at && matches!(e.kind, ExprKind::Name(_) | ExprKind::Member(..) | ExprKind::Subscript(..)) {
        *place = Some(std::mem::replace(e, Expr::new(ExprKind::Name(copy.to_string()), at)));
        return;
    }
    moves::for_each_child(e, &mut |c| take_place(c, at, copy, place));
}

/// The parts of the place `e` that may not be worked out twice: indexes,
/// and the object that it is a part of.
fn once<'a>(e: &'a mut Expr, out: &mut Vec<&'a mut Expr>) {
    let part = matches!(
        e.kind,
        ExprKind::Member(..)
            | ExprKind::TupleField(..)
            | ExprKind::Paren(_)
            | ExprKind::ForceUnwrap(_)
            | ExprKind::Subscript(..)
    );
    if !part {
        return out.push(e);
    }
    match &mut e.kind {
        ExprKind::Member(base, ..)
        | ExprKind::TupleField(base, _)
        | ExprKind::Paren(base)
        | ExprKind::ForceUnwrap(base) => once(base, out),
        ExprKind::Subscript(base, index) => {
            once(base, out);
            if matches!(index.kind, ExprKind::Tuple(_)) {
                let ExprKind::Tuple(elems) = &mut index.kind else { unreachable!() };
                out.extend(elems.iter_mut().map(|e| &mut e.1));
            } else {
                out.push(index);
            }
        }
        _ => unreachable!("checked above"),
    }
}
