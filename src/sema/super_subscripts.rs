//! `super[k]` in the members of a subclass.

use super::*;

impl Checker {
    /// Whether `e` is `super[k]`.
    pub(super) fn is_super_subscript(&self, e: &Expr) -> bool {
        matches!(&e.kind, ExprKind::Subscript(base, _)
            if matches!(&base.kind, ExprKind::Name(n) if n == "super"))
            && self.lookup("super").is_none()
            && self.self_ctx.is_some()
    }

    /// The type of `super[k]`, which becomes a call of the superclass's
    /// getter.
    pub(super) fn super_subscript(&mut self, e: &mut Expr) -> Result<Type> {
        let ExprKind::Subscript(base, _) = &mut e.kind else { unreachable!() };
        let (_, pid) = self.super_ctx(base.span)?;
        self.check_self_set(Some(("property access", "subscript")), base.span)?;
        let at = base.span;
        base.kind = ExprKind::SelfRef;
        self.expr(base, None)?;
        let t = self.user_subscript(e, pid)?;
        let ExprKind::Call { target, .. } = &mut e.kind else { unreachable!() };
        let CallTarget::Method { symbol, .. } = target else { unreachable!() };
        let decl = self.all_sigs[symbol].decl;
        *target = CallTarget::Super(symbol.clone());
        self.check_super_member("subscript", decl, at)?;
        Ok(t)
    }

    /// `super[k] = value` or `super[k] += value` as a call of the setter.
    pub(super) fn set_super_subscript(&mut self, target: &Expr, op: AssignOp, value: &Expr) -> Result<Expr> {
        let mut getter = target.clone();
        let t = self.super_subscript(&mut getter)?;
        let ExprKind::Call { callee, args, target: CallTarget::Super(symbol) } = &getter.kind else { unreachable!() };
        let sig = self.all_sigs[symbol].clone();
        let ExprKind::Subscript(base, _) = &target.kind else { unreachable!() };
        let (_, pid) = self.super_ctx(base.span)?;
        let mut labels = sig.labels.clone();
        labels.push(None);
        let key = (pid, member_key(FuncKind::Setter, &sig.name), labels);
        let count = sig.params.len();
        let Some(setter) = self.members(&key).iter().find(|s| s.params[..count] == sig.params[..]).cloned() else {
            return Err(Diagnostic::error(target.span, "cannot assign through subscript: subscript is get-only"));
        };
        let mut all = args.clone();
        all.push(Arg { label: None, value: self.new_value(&getter, op, &mut value.clone(), t)? });
        let target = CallTarget::Super(setter.symbol);
        let mut call = Expr::new(ExprKind::Call { callee: callee.clone(), args: all, target }, getter.span);
        call.ty = Type::Void;
        Ok(call)
    }
}
