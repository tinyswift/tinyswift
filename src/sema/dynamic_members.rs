//! `x.name` for a value whose type is marked `@dynamicMemberLookup` and has
//! no `name`: `x[dynamicMember: \.name]`, or `x[dynamicMember: "name"]`.

use super::*;
use crate::parser::KEY_PATH;

const LABEL: &str = "dynamicMember";

/// Whether a type of `items` has such a subscript.
pub(super) fn any(items: &[Item]) -> bool {
    let is_it = |f: &FuncDecl| f.params.first().and_then(|p| p.label.as_deref()) == Some(LABEL);
    items.iter().any(|item| match item {
        Item::Struct(s) => s.methods.iter().any(is_it),
        Item::Enum(e) => e.methods.iter().any(is_it),
        Item::Extension(x) => x.methods.iter().any(is_it),
        Item::Protocol(p) => p.funcs.iter().any(is_it),
        _ => false,
    })
}

impl Checker {
    /// Makes `x.name`, also in `x.name(...)`, the subscript that it means.
    pub(super) fn rewrite_dynamic_member(&mut self, e: &mut Expr) {
        if !self.dynamic_members {
            return;
        }
        match &mut e.kind {
            ExprKind::Member(base, name, at) => {
                if let Some(made) = self.dynamic_member(base, name, *at, e.span) {
                    *e = made;
                }
            }
            ExprKind::Call { callee, .. } => {
                if let Callee::Method(base, name, at) = callee
                    && name != "init"
                    && let Some(made) = self.dynamic_member(base, name, *at, base.span.to(*at))
                {
                    *callee = Callee::Value(Box::new(made));
                }
            }
            _ => {}
        }
    }

    fn dynamic_member(&mut self, base: &Expr, name: &str, at: Span, span: Span) -> Option<Expr> {
        if matches!(base.kind, ExprKind::Checked(_)) || name.starts_with("__") || name == "subscript" {
            return None;
        }
        let mut checked = base.clone();
        let t = self.expr_recorded(&mut checked, None).ok()?;
        match t {
            Type::Struct(id) | Type::Class(id) | Type::Enum(id) => {
                let labels = [Some(LABEL.to_string())];
                let (mut from, mut found) = (Some(id), false);
                while let Some(t) = from {
                    let mut all = self.methods.keys().chain(self.generic_methods.keys()).filter(|k| k.0 == t);
                    if all.clone().any(|k| k.1 == name) {
                        // A method, which may not have a value.
                        return None;
                    }
                    found |= all.any(|k| k.2 == labels);
                    from = self.struct_info(t).superclass;
                }
                found.then_some(())?;
            }
            Type::Existential(_) => {}
            _ => return None,
        }
        // What the type has itself comes first.
        let mut value = Expr::new(ExprKind::Checked(Box::new(checked)), base.span);
        value.ty = t;
        let own = Expr::new(ExprKind::Member(Box::new(value), name.into(), at), span);
        match self.expr_recorded(&mut own.clone(), None) {
            Err(e) if e.message.contains("has no member") => {}
            _ => return None,
        }
        let root = Expr::new(ExprKind::Name("$0".into()), at);
        let mut path = Closure::of(Expr::new(ExprKind::Member(Box::new(root), name.into(), at), at));
        (path.implicit_params, path.used_params) = (true, 1);
        let args = vec![Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(path)), at) }];
        let callee = Callee::Name(KEY_PATH.into(), at);
        let path = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
        let text = ExprKind::Str(vec![InterpPart::Lit(name.into())]);
        [path, text].into_iter().find_map(|key| {
            let index = ExprKind::Tuple(vec![(Some(LABEL.into()), Expr::new(key, at))]);
            let made = Expr::new(ExprKind::Subscript(Box::new(base.clone()), Box::new(Expr::new(index, at))), span);
            match self.expr_recorded(&mut made.clone(), None) {
                // (`subscript<T>(dynamicMember: String) -> T?`: what is
                // wanted says what `T` is.)
                Err(e) if !e.message.contains("could not be inferred") => None,
                _ => Some(made),
            }
        })
    }
}
