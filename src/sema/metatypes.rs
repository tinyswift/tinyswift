//! Types as values: `Int.self`, `type(of: x)` and parameters of the type
//! `T.Type`.
//!
//! `T.Type` is the library's empty struct `__Metatype<T>`: generic code is
//! compiled once for each type, so the type's name says it all, and
//! `t.make()` for a `t: T.Type` is `T.make()`. What needs to know a type
//! while the program runs is an error: the type of a class instance whose
//! class has subclasses, and `P.Type` for a protocol `P`.

use super::*;

/// The library's struct for the values of the type `T.Type`.
pub(crate) const METATYPE: &str = "__Metatype";

impl Checker {
    /// `X` if `t` is `X.Type`.
    pub(super) fn metatype_of(&self, t: Type) -> Option<Type> {
        let Type::Struct(id) = t else { return None };
        match self.instance_args.get(&id) {
            Some((name, args)) if name == METATYPE => args.first().copied(),
            _ => None,
        }
    }

    /// Whether `e`, which is no variable, may be the name of a type.
    pub(super) fn may_name_type(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(n) => {
                self.lookup(n).is_none()
                    && (self.param(n).is_some() || n == "Self" || n.starts_with(|c: char| c.is_uppercase() || c == '_'))
            }
            ExprKind::Member(b, m, _) => m.starts_with(|c: char| c.is_uppercase()) && self.may_name_type(b),
            ExprKind::ArrayLit(elems) => elems.len() == 1 && self.may_name_type(&elems[0]),
            ExprKind::DictLit(pairs) => {
                pairs.len() == 1 && self.may_name_type(&pairs[0].0) && self.may_name_type(&pairs[0].1)
            }
            ExprKind::Tuple(elems) => !elems.is_empty() && elems.iter().all(|(_, x)| self.may_name_type(x)),
            ExprKind::Paren(x) | ExprKind::BindOptional(x) => self.may_name_type(x),
            ExprKind::TypeExpr(_) => true,
            _ => false,
        }
    }

    /// The type that `e` names.
    pub(super) fn named_type(&self, e: &Expr) -> Option<TypeRef> {
        let kind = match &e.kind {
            ExprKind::ArrayLit(elems) => TypeRefKind::Array(Box::new(self.named_type(elems.first()?)?)),
            ExprKind::DictLit(pairs) => {
                let (k, v) = pairs.first()?;
                TypeRefKind::Dict(Box::new(self.named_type(k)?), Box::new(self.named_type(v)?))
            }
            ExprKind::Tuple(elems) => {
                let elems: Option<Vec<_>> = elems.iter().map(|(l, x)| Some((l.clone(), self.named_type(x)?))).collect();
                TypeRefKind::Tuple(elems?)
            }
            ExprKind::Paren(x) => return self.named_type(x),
            ExprKind::BindOptional(x) => TypeRefKind::Optional(Box::new(self.named_type(x)?), false),
            _ => return type_refs::type_ref_of(e),
        };
        Some(TypeRef { kind, span: e.span })
    }

    /// An error if an object of the type `t` may be of a subclass, which
    /// `what` would have to tell.
    fn check_exact(&self, what: &str, t: Type, span: Span) -> Result<()> {
        if let Type::Class(id) = t
            && self.structs.iter().any(|s| s.superclass == Some(id))
        {
            let message = format!("'{what}' for the class '{t}', which has subclasses, is not supported yet");
            return Err(Diagnostic::error(span, message));
        }
        Ok(())
    }

    /// Makes `X.self`, `type(of: x)` and members of `T.Type` values what
    /// they stand for.
    pub(super) fn rewrite_metatype(&mut self, e: &mut Expr) -> Result<()> {
        let span = e.span;
        // `Int?.self`
        if let ExprKind::OptionalEval(x) = &e.kind
            && matches!(&x.kind, ExprKind::Member(b, m, _)
                if m == "self" && matches!(b.kind, ExprKind::BindOptional(_)) && self.may_name_type(b))
        {
            let ExprKind::OptionalEval(x) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
            *e = *x;
        }
        match &mut e.kind {
            ExprKind::Member(base, m, _) if m == "self" => {
                if self.may_name_type(base)
                    && let Some(tr) = self.named_type(base)
                {
                    let nominal = match &base.kind {
                        ExprKind::Name(n) if !self.param(n).is_some() => self.struct_ids.get(n).copied(),
                        _ => None,
                    };
                    if let Some(id) = nominal {
                        let meta = self.generic_type(METATYPE, vec![self.nominal_type(id)], span)?;
                        e.kind = library_members::library_call(meta.to_string(), vec![], span);
                        return Ok(());
                    }
                    let t = match (self.resolve_value_type(&tr), &base.kind) {
                        (Ok(t), _) => t,
                        (Err(d), ExprKind::Name(n)) if self.param(n).is_some() => return Err(d),
                        (Err(d), ExprKind::Name(n)) if d.message.starts_with("cannot find type") => {
                            return Err(Diagnostic::error(base.span, format!("cannot find '{n}' in scope")));
                        }
                        (Err(d), _) => return Err(d),
                    };
                    if matches!(&base.kind, ExprKind::Name(n) if n == "Self") {
                        self.check_exact("Self.self", t, span)?;
                    }
                    let meta = self.generic_type(METATYPE, vec![t], span)?;
                    e.kind = library_members::library_call(meta.to_string(), vec![], span);
                    return Ok(());
                }
                // A property named `self`.
                if self.structs.iter().any(|s| s.field("self").is_some()) {
                    return Ok(());
                }
                // `x.self` is `x`.
                let base = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                *e = Expr::new(ExprKind::Paren(Box::new(base)), span);
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. }
                if n == "type"
                    && matches!(&args[..], [Arg { label: Some(l), .. }] if l == "of")
                    && self.lookup(n).is_none()
                    && self.funcs_named(n).next().is_none() =>
            {
                let mut value = args.pop().unwrap().value;
                let t = self.expr(&mut value, None)?;
                if t.existential_protos().is_some() {
                    let message = format!("the type of '{t}' as a value is not supported yet");
                    return Err(Diagnostic::error(span, message));
                }
                self.check_exact("type(of:)", t, span)?;
                let meta = self.generic_type(METATYPE, vec![t], span)?;
                let mut value = Expr::new(ExprKind::Checked(Box::new(value)), span);
                value.ty = t;
                let args = vec![Arg { label: Some("of".into()), value }];
                e.kind = library_members::library_call(meta.to_string(), args, span);
            }
            ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "__tsTypeName" => {
                if let Some(t) = self.param("T") {
                    e.kind = ExprKind::Str(vec![InterpPart::Lit(self.printed_name(t))]);
                }
            }
            ExprKind::Member(base, ..)
            | ExprKind::Subscript(base, _)
            | ExprKind::Call { callee: Callee::Method(base, ..), .. } => {
                // `[Int].make()`
                if matches!(base.kind, ExprKind::ArrayLit(_) | ExprKind::DictLit(_))
                    && self.may_name_type(base)
                    && let Some(tr) = self.named_type(base)
                {
                    base.kind = ExprKind::TypeExpr(tr);
                    return Ok(());
                }
                let named = matches!(&base.kind, ExprKind::Member(_, m, _) if m == "self")
                    || matches!(&base.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "type");
                if !(self.has_metatypes || named) || !plain_expr(base) || matches!(base.kind, ExprKind::Checked(_)) {
                    return Ok(());
                }
                if matches!(&base.kind, ExprKind::Name(n) if self.lookup(n).is_none()) {
                    return Ok(());
                }
                // (`self` in a static method, which may be a subclass, is `Self`.)
                if matches!(base.kind, ExprKind::SelfRef) && self.self_ctx.is_none() {
                    return Ok(());
                }
                let Ok(bt) = self.expr(&mut (**base).clone(), None) else { return Ok(()) };
                let Some(t) = self.metatype_of(bt) else { return Ok(()) };
                self.instantiate_extended(t)?;
                let name = match self.member_owner(t) {
                    Some(id) if self.struct_info(id).builtin.is_none() => self.struct_info(id).name.clone(),
                    _ if t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character) => t.to_string(),
                    Some(id) => self.struct_info(id).name.clone(),
                    None => return Err(Diagnostic::error(span, format!("members of '{bt}' are not supported yet"))),
                };
                **base = Expr::new(ExprKind::Name(name), base.span);
            }
            _ => {}
        }
        Ok(())
    }

    /// The name of `t` as Swift prints it: `Array<Int>`, and `Inner` for
    /// `Outer.Inner`.
    fn printed_name(&self, t: Type) -> String {
        let name = |t: Type| self.printed_name(t);
        let list = |ts: &[Type]| ts.iter().map(|t| name(*t)).collect::<Vec<_>>().join(", ");
        match t {
            Type::Void => "()".into(),
            Type::Array(_) => format!("Array<{}>", name(t.array_elem().unwrap())),
            Type::Optional(_) => format!("Optional<{}>", name(t.optional_inner().unwrap())),
            Type::Dict(_) => {
                let (k, v) = t.dict_types().unwrap();
                format!("Dictionary<{}, {}>", name(k), name(v))
            }
            Type::Tuple(_) => {
                let elems = t.tuple_elems().unwrap().into_iter();
                let elems = elems.map(|(l, t)| match l {
                    Some(l) => format!("{l}: {}", name(t)),
                    None => name(t),
                });
                format!("({})", elems.collect::<Vec<_>>().join(", "))
            }
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => match self.instance_args.get(&id) {
                Some((n, args)) if n == METATYPE => format!("{}.Type", name(args[0])),
                Some((n, args)) => format!("{}<{}>", crate::codegen_c::unqualified(n), list(args)),
                None => crate::codegen_c::unqualified(&self.struct_info(id).name).into_owned(),
            },
            _ => t.to_string(),
        }
    }
}
