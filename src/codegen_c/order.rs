//! Which values an expression must hold on to while the rest of it runs.
//!
//! Reading a variable makes no copy of it: `expr` returns the variable
//! itself, or a reference that the variable owns. In `f(xs, xs.removeLast())`
//! that is too late for the first argument, which must be the array before
//! the call. The operands found here are copied (and retained) at once.

use super::Gen;
use crate::ast::*;
use crate::sema::definite::children;
use crate::sema::is_mutating_array_op;
use std::collections::HashSet;

/// What evaluating an expression may change.
#[derive(Default)]
struct Effects<'e> {
    /// Local variables (by unique name), and `self`.
    vars: HashSet<&'e str>,
    /// Globals, boxed variables and the properties of objects.
    shared: bool,
}

impl<'e> Effects<'e> {
    fn is_empty(&self) -> bool {
        self.vars.is_empty() && !self.shared
    }

    fn add(&mut self, other: Effects<'e>) {
        self.vars.extend(other.vars);
        self.shared |= other.shared;
    }
}

/// Calls `f` on the outermost expressions of `s`, not of statements in it,
/// saying which one is a place that `s` changes.
fn own_exprs<'e>(s: &'e Stmt, f: &mut dyn FnMut(&'e Expr, bool)) {
    let mut conds = |conds: &'e [Cond]| {
        for c in conds {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => f(e, false),
            }
        }
    };
    match &s.kind {
        StmtKind::If { conds: c, .. } | StmtKind::Guard { conds: c, .. } | StmtKind::While { conds: c, .. } => conds(c),
        StmtKind::VarDecl { init: Some(e), .. }
        | StmtKind::Expr(e)
        | StmtKind::Throw(e)
        | StmtKind::Return(Some(e))
        | StmtKind::TupleDecl { init: e, .. }
        | StmtKind::Switch { subject: e, .. }
        | StmtKind::RepeatWhile { cond: e, .. }
        | StmtKind::ForEach { seq: e, .. } => f(e, false),
        StmtKind::Assign { target, value, .. } => {
            f(target, true);
            f(value, false);
        }
        StmtKind::ForRange { lo, hi, .. } => {
            f(lo, false);
            f(hi, false);
        }
        _ => {}
    }
}

impl Gen<'_> {
    /// Notes the operands in `s` that `expr` must hold on to.
    pub(super) fn note_held(&mut self, s: &Stmt) {
        let mut held = Vec::new();
        own_exprs(s, &mut |e, place| {
            self.effects(e, place, &mut held);
        });
        // `x.list[0] = x`: finding the element makes the array one of its
        // own, which it is only if the value counts as another user of it.
        if let StmtKind::Assign { target, value, .. } = &s.kind
            && opens(target)
        {
            let mut storage = Effects::default();
            self.add_storage(target, &mut storage);
            if self.reads(value, &storage) {
                held.push(value);
            }
        }
        self.held.extend(held);
    }

    /// What `e` may change. Adds the operands in it that a later one may
    /// change to `held`. `place`: `e` is storage that is changed in place, as
    /// is what it is part of.
    fn effects<'e>(&self, e: &'e Expr, place: bool, held: &mut Vec<*const Expr>) -> Effects<'e> {
        let mut later = Effects::default();
        let parts = children(e);
        let several = parts.len() > 1;
        let within = place && !matches!(e.kind, ExprKind::Call { .. });
        let changed = |x: &Expr| matches!(x.kind, ExprKind::InOut(_)) || is_changed_receiver(e, x);
        // `x.list[0].list.append(x)`, `x.add(x)`: the argument is what `x` was
        // before the call.
        for x in parts.iter().filter(|x| several && changed(x)) {
            self.add_storage(x, &mut later);
        }
        // `x.map[1, default: x]`: and so is the value of a new entry.
        if within && let ExprKind::DictDefault(base, ..) = &e.kind {
            self.add_storage(base, &mut later);
        }
        for (i, x) in parts.into_iter().enumerate().rev() {
            // Storage that the call changes is found after its arguments.
            let place = changed(x) || within && i == 0;
            if several && !later.is_empty() && !place && self.reads(x, &later) {
                held.push(x);
            }
            later.add(self.effects(x, place, held));
            if place && !within {
                self.add_storage(x, &mut later);
            }
        }
        match &e.kind {
            ExprKind::Await(_) => later.shared = true,
            ExprKind::Call { target: CallTarget::Builtin(_), args, .. } => {
                later.shared |= args.iter().any(|a| a.value.ty.func_parts().is_some());
            }
            ExprKind::Call { .. } => later.shared = true,
            _ => {}
        }
        later
    }

    /// Adds the storage that `e` names.
    fn add_storage<'e>(&self, e: &'e Expr, to: &mut Effects<'e>) {
        match &e.kind {
            ExprKind::Name(n) if !self.is_shared(n) => {
                to.vars.insert(n);
            }
            ExprKind::SelfRef => {
                to.vars.insert("self");
            }
            ExprKind::Member(base, ..) | ExprKind::Subscript(base, _)
                if matches!(base.ty, Type::Class(_)) || base.ty.pointer_info().is_some() =>
            {
                to.shared = true;
            }
            ExprKind::Subscript(base, _) | ExprKind::DictDefault(base, ..) | ExprKind::Member(base, ..) => {
                self.add_storage(base, to);
            }
            ExprKind::TupleField(x, _)
            | ExprKind::Paren(x)
            | ExprKind::InOut(x)
            | ExprKind::Access(x, _)
            | ExprKind::Checked(x)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::BindOptional(x) => self.add_storage(x, to),
            _ => to.shared = true,
        }
    }

    /// Whether the value of `e` is, or has a part that is, still in storage
    /// that `later` may change.
    fn reads(&self, e: &Expr, later: &Effects) -> bool {
        match &e.kind {
            ExprKind::Name(n) if self.is_shared(n) => later.shared,
            ExprKind::Name(n) => later.vars.contains(n.as_str()),
            ExprKind::SelfRef => later.vars.contains("self"),
            ExprKind::Member(base, name, _) => match base.ty {
                Type::Class(id) => {
                    let object = &self.checked.structs[id.0 as usize];
                    later.shared && object.field(name).is_none_or(|(_, f)| f.mutable) || self.reads(base, later)
                }
                _ if base.ty.pointer_info().is_some() => later.shared,
                _ => self.reads(base, later),
            },
            ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => later.shared,
            ExprKind::Subscript(base, _) => self.reads(base, later),
            ExprKind::Call { .. } | ExprKind::Str(_) | ExprKind::Closure(_) => false,
            _ => children(e).into_iter().any(|x| self.reads(x, later)),
        }
    }

    pub(super) fn is_shared(&self, name: &str) -> bool {
        self.checked.boxed.contains(name) || self.checked.globals.iter().any(|(g, _)| g == name)
    }
}

/// Whether finding the storage `e` may copy the array or dictionary that it
/// is in.
fn opens(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => false,
        ExprKind::Subscript(..) | ExprKind::DictDefault(..) => true,
        ExprKind::Member(base, ..) if matches!(base.ty, Type::Class(_)) || base.ty.pointer_info().is_some() => false,
        ExprKind::Member(x, ..)
        | ExprKind::TupleField(x, _)
        | ExprKind::Paren(x)
        | ExprKind::Access(x, _)
        | ExprKind::Checked(x)
        | ExprKind::ForceUnwrap(x)
        | ExprKind::BindOptional(x) => opens(x),
        _ => false,
    }
}

/// Whether `x` is the receiver of the call `e`, which changes it in place.
fn is_changed_receiver(e: &Expr, x: &Expr) -> bool {
    let ExprKind::Call { callee: Callee::Method(recv, ..), target, .. } = &e.kind else { return false };
    std::ptr::eq(&**recv, x)
        && match target {
            CallTarget::Method { mutating, .. } => *mutating,
            CallTarget::Builtin(b) => is_mutating_array_op(b) || b.starts_with("Dict.") || b == "String.append",
            _ => false,
        }
}
