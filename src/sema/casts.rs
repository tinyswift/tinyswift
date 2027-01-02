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

/// The `NSError` that stands for the error `value`.
pub(super) fn ns_error(value: Expr, span: Span) -> Expr {
    let arg = vec![Arg { label: None, value }];
    Expr::new(library_members::library_call("__tsNSError".into(), arg, span), span)
}

impl Checker {
    /// Whether `t` is the type of the numbers that `JSONSerialization` reads.
    fn is_json_number(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if self.struct_info(id).name == "__JSONNumber")
    }

    /// Whether a value may be a number that `JSONSerialization` has read,
    /// which every cast to a number gives.
    pub(super) fn has_json_numbers(&self) -> bool {
        self.type_places.contains_key("__JSONNumber")
    }

    /// `value as? to`, a number type, for a `value` of the type `from`, if
    /// that is such a number.
    pub(super) fn json_number_cast(&mut self, value: &Expr, from: Type, to: Type, span: Span) -> Option<Expr> {
        if !self.is_json_number(from) || !to.is_numeric() {
            return None;
        }
        let meta = Expr::new(ExprKind::Name(to.to_string()), span);
        let meta = Expr::new(ExprKind::Member(Box::new(meta), "self".into(), span), span);
        let value = checked(value.clone(), from);
        let args = vec![Arg { label: None, value }, Arg { label: None, value: meta }];
        Some(Expr::new(library_members::library_call("__tsJSONNumber".into(), args, span), span))
    }

    /// Whether `NSError` is Foundation's.
    pub(super) fn has_ns_errors(&self) -> bool {
        self.type_places.get("NSError").is_some_and(|&p| stdlib::is_library(p))
    }

    /// `value as NSString` for a `String`, and the other way around.
    pub(super) fn ns_string_cast(&mut self, value: &mut Expr, to: Type, span: Span) -> Result<Option<Expr>> {
        if !self.type_places.get("NSString").is_some_and(|&p| stdlib::is_library(p)) {
            return Ok(None);
        }
        let is = |cx: &Self, t: Type| matches!(t, Type::Struct(id) if cx.struct_info(id).name == "NSString");
        if to != Type::String && !is(self, to) {
            return Ok(None);
        }
        let from = self.expr(&mut value.clone(), None)?;
        let name = match (from, to) {
            (Type::String, _) if to != Type::String => "__tsNSString",
            (_, Type::String) if is(self, from) => "__tsStringOf",
            _ => return Ok(None),
        };
        let value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
        let arg = vec![Arg { label: None, value }];
        Ok(Some(Expr::new(library_members::library_call(name.into(), arg, span), span)))
    }

    /// Whether the cast from `from` to `to` makes Foundation's `NSError` of
    /// another error.
    pub(super) fn becomes_ns_error(&mut self, from: Type, to: Type) -> bool {
        let Type::Class(id) = to else { return false };
        self.struct_info(id).name == "NSError"
            && self.has_ns_errors()
            && self.is_error_type(from)
            && !matches!(from, Type::Class(a) if self.is_subclass(a, id))
    }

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
        if kind != CastKind::Is && self.becomes_ns_error(from, to) {
            let value = checked(std::mem::replace(value, Expr::new(ExprKind::Nil, span)), from);
            let made = ns_error(value, span);
            return Some(match kind {
                CastKind::AsOptional => {
                    let arg = vec![Arg { label: None, value: made }];
                    Expr::new(library_members::library_call("Optional".into(), arg, span), span)
                }
                _ => made,
            });
        }
        let held = from.optional_inner().unwrap_or(from);
        let is_any = matches!(held, Type::Existential(_));
        if is_any && held == from {
            // In generic code, `to` may be a type that no such value has, and
            // elsewhere a class of which only subclasses conform.
            let count = self.structs.len() as u32;
            let above = matches!(to, Type::Class(c) if (0..count).map(StructId).any(|s| {
                s != c && self.is_subclass(s, c) && self.erasable(self.nominal_type(s), from)
            }));
            let never = (above || !self.type_params.is_empty())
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
