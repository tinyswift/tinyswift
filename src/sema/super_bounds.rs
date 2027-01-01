//! Values of `any P` where only subclasses of a class conform to `P`: they
//! have the members of the class, and are one (see `class_bounds`, which
//! gives such protocols a requirement for the object as the class).

use super::*;
use crate::class_bounds::SUPER;

/// Whether there are protocols that only subclasses of a class conform to.
pub(super) fn any(items: &[Item]) -> bool {
    let asks = |p: &ProtocolDecl| p.props.iter().any(|r| r.name.starts_with(SUPER));
    items.iter().any(|i| matches!(i, Item::Protocol(p) if asks(p)))
}

impl Checker {
    /// The classes that the object in an `any P` must inherit from, each
    /// with the property that gives it.
    fn super_bounds(&mut self, t: Type) -> Vec<(String, StructId)> {
        if !self.class_bounds || t.existential_protos().is_none() {
            return Vec::new();
        }
        let all = self.existential_reqs(t).unwrap_or_default();
        let class = |r: Req| match r.ret {
            Type::Class(id) if r.name.starts_with(SUPER) => Some((r.name, id)),
            _ => None,
        };
        all.into_iter().filter_map(class).collect()
    }

    /// Makes `x.name`, where `name` is the class's, a member of the object
    /// as the class.
    pub(super) fn rewrite_super_member(&mut self, e: &mut Expr) {
        if !self.class_bounds {
            return;
        }
        let (ExprKind::Member(base, name, at) | ExprKind::Call { callee: Callee::Method(base, name, at), .. }) =
            &mut e.kind
        else {
            return;
        };
        if matches!(base.kind, ExprKind::Checked(_)) || name.starts_with("__") || self.may_name_type(base) {
            return;
        }
        let Ok(t) = self.expr_recorded(&mut (**base).clone(), None) else { return };
        let bounds = self.super_bounds(t);
        if bounds.is_empty() || self.existential_reqs(t).is_ok_and(|all| all.iter().any(|r| r.name == *name)) {
            return;
        }
        for (property, class) in bounds {
            let mut from = Some(class);
            while let Some(id) = from {
                let mut methods = self.methods.keys().chain(self.generic_methods.keys());
                let info = self.struct_info(id);
                if info.fields.iter().any(|f| f.name == *name) || methods.any(|k| k.0 == id && k.1 == *name) {
                    let object = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, *at));
                    let span = object.span;
                    **base = Expr::new(ExprKind::Member(Box::new(object), property, *at), span);
                    return;
                }
                from = info.superclass;
            }
        }
    }

    /// The error for the type `id`, if it conforms to a protocol that wants
    /// its conforming types to inherit from a class, and does not.
    pub(super) fn check_superclass(&mut self, id: StructId, proto: &str, span: Span) -> Result<()> {
        let Some(ty) = self.protocols[proto].props.iter().find(|p| p.name.starts_with(SUPER)).map(|p| p.ty.clone())
        else {
            return Ok(());
        };
        let class = self.resolve_type(&ty)?;
        if matches!(class, Type::Class(c) if self.is_subclass(id, c)) {
            return Ok(());
        }
        let own = self.conformances.get(&id).cloned().unwrap_or_default();
        let asks = |p: &&String| *p != proto && self.protocol_closure([(*p).clone()]).iter().any(|q| q == proto);
        let asking = own.iter().filter(asks).min().map_or(proto, |p| p);
        let name = &self.struct_info(id).name;
        Err(Diagnostic::error(span, format!("'{asking}' requires that '{name}' inherit from '{class}'")))
    }

    /// How to get a `want`, a class, from a value of type `have`.
    pub(super) fn super_bound(&mut self, have: Type, want: Type) -> Option<String> {
        let Type::Class(want) = want else { return None };
        self.super_bounds(have).into_iter().find(|(_, id)| self.is_subclass(*id, want)).map(|(n, _)| n)
    }

    /// Makes `e`, the object in an `any P`, a `want` with the property
    /// `name`.
    pub(super) fn as_super(&mut self, e: &mut Expr, name: String, want: Type) -> Result<()> {
        let (span, have) = (e.span, e.ty);
        let value = opening::checked(std::mem::replace(e, Expr::new(ExprKind::Nil, span)), have);
        *e = Expr::new(ExprKind::Member(Box::new(value), name, span), span);
        self.expr(e, None)?;
        strip_checked(e);
        self.convert(e, want)
    }
}
