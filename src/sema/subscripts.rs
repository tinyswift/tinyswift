//! Static and generic subscripts, and those with default arguments.
//!
//! The parser makes such a subscript a function named `subscript` and, if it
//! can be set, another one, `$set_subscript`, that takes the new value last.
//! Here their uses become calls of those: `S[1]` is `S.subscript(1)`, and
//! `x[k] = v` is `x.$set_subscript(k, newValue: v)`.

use super::*;
use crate::parser::SUBSCRIPT_SETTER;

impl Checker {
    /// `x[k, default: d]` where `x` is no dictionary: a subscript with two
    /// arguments.
    pub(super) fn own_default_subscript(&mut self, e: &mut Expr) {
        let ExprKind::DictDefault(base, ..) = &e.kind else { return };
        if !self.member_names.contains(method_values::OWN_DEFAULT) {
            return;
        }
        let saved = self.boxed.clone();
        let known = self.expr(&mut (**base).clone(), None);
        self.boxed = saved;
        if !known.is_ok_and(|t| self.member_owner(t).is_some() && t.dict_types().is_none()) {
            return;
        }
        let ExprKind::DictDefault(base, key, value) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
            unreachable!()
        };
        let index = ExprKind::Tuple(vec![(None, *key), (Some("default".into()), *value)]);
        e.kind = ExprKind::Subscript(base, Box::new(Expr::new(index, e.span)));
    }

    /// The type of the literal `base` in `["+": 1, "-": 2][c]` with a `c` that
    /// is no `String`: its keys are what `c` is.
    pub(super) fn keys_of_index(&mut self, base: &Expr, index: &Expr) -> Option<Type> {
        let ExprKind::DictLit(pairs) = &base.kind else { return None };
        if pairs.is_empty() || !pairs.iter().all(|(k, _)| matches!(k.kind, ExprKind::Str(_))) {
            return None;
        }
        let saved = self.boxed.clone();
        let (key, all) = (self.expr(&mut index.clone(), None), self.expr(&mut base.clone(), None));
        self.boxed = saved;
        let (key, (_, value)) = (key.ok()?, all.ok()?.dict_types()?);
        (key != Type::String).then(|| Type::dict(key, value))
    }

    /// `x[i..<j]` on a type `t` of the program or the library: its subscript
    /// takes a range. A `Collection` has none for other ranges, such as
    /// `x[i...]`, but functions in `collections.swift`.
    pub(super) fn type_slice(&mut self, e: &mut Expr, t: Type) -> Result<()> {
        let ExprKind::Subscript(base, index) = &mut e.kind else { unreachable!() };
        let at = index.span;
        let ExprKind::Call { args, .. } = &mut index.kind else { unreachable!() };
        let mut args = std::mem::take(args);
        let labels: Vec<String> = args.iter_mut().map(|a| a.label.take().unwrap_or_default()).collect();
        let of_collection = self.conforms_to(t, "Collection") && self.is_library_protocol("Collection");
        let (range, slice) = match labels.iter().map(String::as_str).collect::<Vec<_>>().as_slice() {
            [_, "upTo"] => ("__tsRange", ""),
            [_, "through"] => ("__tsClosedRange", "__tsPartThrough"),
            ["from"] => ("PartialRangeFrom", "__tsPartFrom"),
            ["upTo"] => ("PartialRangeUpTo", "__tsPartUpTo"),
            ["through"] => ("PartialRangeThrough", "__tsPartUpThrough"),
            _ => ("", "__tsPart"),
        };
        let call = |f: &str, args| {
            let callee = Callee::Name(f.into(), at);
            Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, at)
        };
        if of_collection && !slice.is_empty() {
            let base = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, at));
            args.insert(0, Arg { label: None, value: base });
            e.kind = call(slice, args).kind;
        } else if range.is_empty() {
            return Err(Diagnostic::error(e.span, format!("value of type '{t}' has no subscripts")));
        } else {
            **index = call(range, args);
        }
        Ok(())
    }

    /// Whether the type `id` has a subscript that is a function.
    pub(super) fn has_function_subscript(&self, id: StructId, name: &str, is_static: bool) -> bool {
        let key = member_key(if is_static { FuncKind::Static } else { FuncKind::Normal }, name);
        let mut from = Some(id);
        while let Some(t) = from {
            if self.methods.keys().any(|(i, k, _)| *i == t && is_named(k, &key))
                || self.generic_methods.keys().any(|(i, k, _)| *i == t && is_named(k, &key))
            {
                return true;
            }
            from = self.struct_info(t).superclass;
        }
        false
    }

    /// `S[1]` as a call, if `S` names a type with static subscripts.
    pub(super) fn static_subscript(&mut self, e: &mut Expr) {
        let ExprKind::Subscript(base, index) = &e.kind else { return };
        let id = match &base.kind {
            ExprKind::TypeExpr(t) => self.resolve_value_type(&t.clone()).ok().and_then(|t| self.member_owner(t)),
            _ => self.type_name_expr(base),
        };
        let Some(id) = id else { return };
        if self.has_function_subscript(id, "subscript", true) {
            let base = Expr::new(ExprKind::Name(self.struct_info(id).name.clone()), base.span);
            e.kind = call_of(base, "subscript", arguments(index), e.span);
        }
    }

    /// The type of `x[k]`, where `x` is an already checked value of the type
    /// `id`, if a subscript that is a function suits.
    pub(super) fn function_subscript(
        &mut self,
        e: &mut Expr,
        id: StructId,
        expected: Option<Type>,
    ) -> Result<Option<Type>> {
        if !self.function_subscripts || !self.has_function_subscript(id, "subscript", false) {
            return Ok(None);
        }
        let unchecked = e.clone();
        let ExprKind::Subscript(base, index) = &e.kind else { return Ok(None) };
        let args = arguments(index);
        let place = place(e.span, index);
        let labels: Vec<_> = args.iter().map(|a| a.label.clone()).collect();
        let name = self.member_name(id, false, "subscript", Some(&labels), e.span.start);
        let key = (id, member_key(FuncKind::Getter, name.as_deref().unwrap_or("subscript")), labels);
        if self.methods.contains_key(&key) {
            // Swift prefers one that is not generic.
            if self.user_subscript(&mut e.clone(), id).is_ok() {
                return Ok(None);
            }
        }
        let mut checked = Expr::new(ExprKind::Checked(base.clone()), base.span);
        checked.ty = base.ty;
        e.kind = call_of(checked, "subscript", args, place);
        let t = match self.call(e, expected) {
            // A built-in type has subscripts of its own.
            Err(_) if self.struct_info(id).builtin.is_some() => {
                *e = unchecked;
                return Ok(None);
            }
            r => r?,
        };
        strip_checked(e);
        Ok(Some(t))
    }

    /// Whether the value that such a subscript gives can be set.
    pub(super) fn settable_subscript(&self, sig: &FuncSig) -> bool {
        sig.owner.is_some_and(|(id, _)| self.has_function_subscript(id, SUBSCRIPT_SETTER, sig.kind == FuncKind::Static))
    }

    /// What `target op value` calls if `target` is a subscript that is a
    /// function.
    pub(super) fn set_function_subscript(&mut self, target: &Expr, op: AssignOp, value: &Expr) -> Result<Option<Expr>> {
        let ExprKind::Subscript(base, _) = &target.kind else { return Ok(None) };
        if !self.extended_generics.is_empty()
            && let Ok(t) = self.expr(&mut (**base).clone(), None)
        {
            self.instantiate_extended(t)?;
        }
        if !self.function_subscripts {
            return Ok(None);
        }
        // `S.self[1] = 2`
        let mut target = target.clone();
        self.rewrite_metatype(&mut target)?;
        let ExprKind::Subscript(base, index) = &target.kind else { return Ok(None) };
        let mut read = target.clone();
        self.expr(&mut read, None)?;
        let ExprKind::Call { target: CallTarget::Func(sym) | CallTarget::Method { symbol: sym, .. }, .. } = &read.kind
        else {
            return Ok(None);
        };
        let function = self.all_sigs.get(sym).filter(|s| is_named(&s.name, "subscript"));
        let Some(kind) = function.map(|s| s.kind).filter(|k| matches!(k, FuncKind::Static | FuncKind::Normal)) else {
            return Ok(None);
        };
        let owner = match (self.type_name_expr(base), kind) {
            (Some(id), FuncKind::Static) => id,
            _ => {
                let t = self.expr(&mut (**base).clone(), None)?;
                let Some(id) = self.member_owner(t) else { return Ok(None) };
                id
            }
        };
        if !self.has_function_subscript(owner, SUBSCRIPT_SETTER, kind == FuncKind::Static) {
            return Err(Diagnostic::error(target.span, "cannot assign through subscript: subscript is get-only"));
        }
        let mut args = arguments(index);
        let value = match op {
            AssignOp::Assign => value.clone(),
            AssignOp::Compound(_) if !plain_expr(base) || !args.iter().all(|a| plain_expr(&a.value)) => {
                let message = "changing the value of this subscript in place is not supported yet";
                return Err(Diagnostic::error(target.span, message)
                    .with_note("put what is in the brackets into a constant first"));
            }
            AssignOp::Compound(op) => {
                Expr::new(ExprKind::Binary(op, Box::new(target.clone()), Box::new(value.clone())), value.span)
            }
        };
        args.push(Arg { label: Some("newValue".into()), value });
        let place = place(target.span, index);
        Ok(Some(Expr::new(call_of((**base).clone(), SUBSCRIPT_SETTER, args, place), target.span)))
    }
}

/// What names the subscript `x[index]` at `span`: the name of the property for
/// one that stands for a property (see `rewrite_getter`).
fn place(span: Span, index: &Expr) -> Span {
    match &index.kind {
        ExprKind::Tuple(elems) if elems[0].0.as_ref().is_some_and(|l| l.starts_with(GETTER)) => index.span,
        _ => span,
    }
}

/// The arguments in `x[a, b: c]`.
fn arguments(index: &Expr) -> Vec<Arg> {
    match &index.kind {
        ExprKind::Tuple(elems) => elems.iter().map(|(l, x)| Arg { label: l.clone(), value: x.clone() }).collect(),
        _ => vec![Arg { label: None, value: index.clone() }],
    }
}

pub(super) fn call_of(base: Expr, name: &str, args: Vec<Arg>, span: Span) -> ExprKind {
    ExprKind::Call { callee: Callee::Method(Box::new(base), name.into(), span), args, target: CallTarget::Unresolved }
}
