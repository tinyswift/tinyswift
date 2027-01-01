//! Casts of values that are neither an `any P` nor, with a class, an object:
//! `x as? Int` for an `x: T`. The value becomes an `Any`, which knows how
//! to tell.

use super::opening::checked;
use super::*;

/// Whether `patterns` only ask for types, but for some that take any value.
pub(super) fn only_casts<'a>(patterns: impl IntoIterator<Item = &'a Pattern>) -> bool {
    let mut casts = false;
    let all = patterns.into_iter().all(|p| match p.kind {
        // (`Tree<Int>.leaf(let x)` is for a value of just that type.)
        PatternKind::Cast(ref sub, ..) if !matches!(sub.kind, PatternKind::EnumCase { .. }) => {
            casts = true;
            true
        }
        PatternKind::Wildcard | PatternKind::Bind { .. } => true,
        _ => false,
    });
    all && casts
}

fn as_any(value: Expr) -> Expr {
    let span = value.span;
    let ty = TypeRef { kind: TypeRefKind::Name("Any".into()), span };
    let kind = ExprKind::Cast { value: Box::new(value), kind: CastKind::As, ty, target: Type::Unknown };
    Expr::new(kind, span)
}

impl Checker {
    /// Whether a value of type `t` is told apart by becoming an `Any`.
    fn needs_any(&mut self, t: Type) -> bool {
        let any = self.existential_type(&[]);
        any.is_ok_and(|any| self.erasable(t, any))
    }

    /// The cast of `value`, of type `from`, to `to`, if it is done by other
    /// casts.
    pub(super) fn other_cast(
        &mut self,
        value: &mut Expr,
        (kind, ty, span): (CastKind, &TypeRef, Span),
        from: Type,
        to: Type,
    ) -> Option<Expr> {
        if let Some(made) = self.cast_key_path(value, (kind, span), from, to) {
            return Some(made);
        }
        let held = from.optional_inner().unwrap_or(from);
        let is_any = matches!(held, Type::Existential(_));
        if is_any && held == from {
            // In generic code, `to` may be a type that no such value has.
            let never = !self.type_params.is_empty()
                && !matches!(to, Type::Existential(_))
                && to.optional_inner().is_none()
                && !from.existential_protos().is_some_and(|ps| ps.is_empty())
                && !self.erasable(to, from);
            return never.then(|| {
                let value = checked(std::mem::replace(value, Expr::new(ExprKind::Nil, span)), from);
                let value = Box::new(as_any(value));
                Expr::new(ExprKind::Cast { value, kind, ty: ty.clone(), target: Type::Unknown }, span)
            });
        }
        if let (Type::Class(a), Type::Class(b)) = (held, to)
            && (self.is_subclass(a, b) || self.is_subclass(b, a) || self.type_params.is_empty())
        {
            return None;
        }
        if !is_any && (to.optional_inner().is_some() || !self.needs_any(held)) {
            return None;
        }
        let value = checked(std::mem::replace(value, Expr::new(ExprKind::Nil, span)), from);
        if matches!(held, Type::Struct(_) | Type::Enum(_)) && held == from && kind == CastKind::Is {
            // Only the type matters, which is known.
            let is = matches!(to, Type::Existential(_)).then(|| self.erasable(held, to));
            if let Some(is) = is.or((held == to).then_some(true)) {
                let parts = vec![(None, value), (None, Expr::new(ExprKind::Bool(is), span))];
                let pair = Expr::new(ExprKind::Tuple(parts), span);
                return Some(Expr::new(ExprKind::TupleField(Box::new(pair), 1), span));
            }
        }
        let cast = |value: Expr, kind| {
            let value = Box::new(value);
            Expr::new(ExprKind::Cast { value, kind, ty: ty.clone(), target: Type::Unknown }, span)
        };
        if held == from {
            return Some(cast(as_any(value), kind));
        }
        // What the optional holds: `(x!) as! T`, `x? as? T`.
        if kind == CastKind::AsForced {
            return Some(cast(Expr::new(ExprKind::ForceUnwrap(Box::new(value)), span), kind));
        }
        let bound = Expr::new(ExprKind::BindOptional(Box::new(value)), span);
        let some = Expr::new(ExprKind::OptionalEval(Box::new(cast(bound, CastKind::AsOptional))), span);
        if kind == CastKind::AsOptional {
            return Some(some);
        }
        let nil = Expr::new(ExprKind::Nil, span);
        Some(Expr::new(ExprKind::Binary(BinOp::Ne, Box::new(some), Box::new(nil)), span))
    }

    /// Makes `subject`, of type `t`, an `Any` (or `Any?`) if only its type matters and
    /// nothing else tells that.
    pub(super) fn boxed_subject(&mut self, subject: &mut Expr, t: &mut Type) -> Result<()> {
        let held = t.optional_inner().unwrap_or(*t);
        let known = match held {
            Type::Existential(_) => true,
            Type::Class(_) => self.type_params.is_empty(),
            _ => false,
        };
        if known || !self.needs_any(held) {
            return Ok(());
        }
        let span = subject.span;
        let value = checked(std::mem::replace(subject, Expr::new(ExprKind::Nil, span)), *t);
        *subject = if held == *t {
            as_any(value)
        } else {
            let any = as_any(Expr::new(ExprKind::BindOptional(Box::new(value)), span));
            Expr::new(ExprKind::OptionalEval(Box::new(any)), span)
        };
        *t = self.value(subject, None)?;
        Ok(())
    }
}
