//! Getters that throw, wait or change the value (`var x: T { get throws }`),
//! and computed local variables.
//!
//! The parser makes such a getter a method `$get_x`, and a local variable's
//! getter and setter the functions `$get_x` and `$set_x`. Here uses of the
//! variables become calls of those.

use super::subscripts::call_of;
use super::*;
use crate::parser::{GETTER, LOCAL_PLACE, LOCAL_SETTER};

impl Checker {
    /// `x.v` whose getter is a method becomes `x.$get_v()`, and a computed
    /// local variable `v` becomes `$get_v()`.
    pub(super) fn rewrite_getter(&mut self, e: &mut Expr) {
        if !self.getter_methods {
            return;
        }
        let span = e.span;
        match &e.kind {
            ExprKind::Name(n) => {
                let getter = format!("{GETTER}{n}");
                if let Some(place) = self.wrapped_local(n, span) {
                    *e = place;
                    // (The wrapper's own getter may change it.)
                    self.rewrite_getter(e);
                } else if self.is_computed_local(n) {
                    let (callee, args) = (Callee::Name(getter, span), Vec::new());
                    e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                } else if self.lookup_near(n).is_none() {
                    if self.self_ctx.is_some_and(|(id, _)| self.has_getter_place(id, n)) {
                        e.kind = place_of(Expr::new(ExprKind::SelfRef, span), &getter, span);
                        return;
                    }
                    let this = self.self_ctx.filter(|(id, _)| self.has_getter_method(*id, n, false));
                    let base = match (this, self.static_ctx) {
                        (Some(_), _) => ExprKind::SelfRef,
                        (_, Some(id)) if self.has_getter_method(id, n, true) => ExprKind::Name("Self".into()),
                        _ => return,
                    };
                    e.kind = call_of(Expr::new(base, span), &getter, Vec::new(), span);
                }
            }
            ExprKind::Member(recv, n, at) => {
                let getter = format!("{GETTER}{n}");
                let found = if matches!(&recv.kind, ExprKind::Name(n) if n == "super") {
                    self.self_ctx.is_some_and(|(id, _)| self.has_getter_method(id, n, false))
                } else if let Some(id) = self.type_name_expr(recv) {
                    self.has_getter_method(id, n, true)
                } else {
                    let Ok(t) = self.expr(&mut (**recv).clone(), None) else { return };
                    match t.existential_protos() {
                        Some(all) => {
                            let all = self.protocol_closure(all);
                            let gives = |p: &String| {
                                self.protocols.get(p).is_some_and(|d| d.funcs.iter().any(|f| f.name == getter))
                            };
                            all.iter().any(gives)
                        }
                        None => self.member_owner(t).is_some_and(|id| self.has_getter_method(id, n, false)),
                    }
                };
                let owner = self.type_of(recv);
                if !found && owner.is_some_and(|id| self.has_getter_place(id, n)) {
                    e.kind = place_of((**recv).clone(), &getter, *at);
                } else if found {
                    let at = *at;
                    let recv = (**recv).clone();
                    e.kind = call_of(recv, &getter, Vec::new(), span);
                    if let ExprKind::Call { callee: Callee::Method(_, _, place), .. } = &mut e.kind {
                        *place = at;
                    }
                }
            }
            _ => {}
        }
    }

    /// The same for the target of an assignment, if it is a property with a
    /// setter.
    pub(super) fn rewrite_place(&mut self, e: &mut Expr) {
        if self.getter_methods && matches!(e.kind, ExprKind::Name(_) | ExprKind::Member(..)) {
            let mut place = e.clone();
            self.rewrite_getter(&mut place);
            if matches!(place.kind, ExprKind::Subscript(..)) {
                *e = place;
            }
        }
    }

    /// Whether the getter of the property `n` of the type `id` is a method.
    /// (A plain property can have one too, which `forward_getters` made.)
    fn has_getter_method(&self, id: StructId, n: &str, is_static: bool) -> bool {
        if !self.has_function_subscript(id, &format!("{GETTER}{n}"), is_static) || self.has_getter_place(id, n) {
            return false;
        }
        let key = member_key(if is_static { FuncKind::StaticGetter } else { FuncKind::Getter }, n);
        let mut from = Some(id);
        while let Some(t) = from {
            let info = self.struct_info(t);
            let stored =
                if is_static { self.statics.contains_key(&(t, n.to_string())) } else { info.field(n).is_some() };
            if stored || self.methods.keys().any(|(i, k, _)| *i == t && *k == key) {
                return false;
            }
            from = info.superclass;
        }
        true
    }

    /// Whether the property `n` of the type `id` has a getter that changes
    /// the value and a setter: they are a subscript's (`place_accessor` in
    /// the parser).
    fn has_getter_place(&self, id: StructId, n: &str) -> bool {
        self.methods.contains_key(&(id, member_key(FuncKind::Normal, "subscript"), vec![Some(format!("{GETTER}{n}"))]))
    }

    /// The type whose members `recv` has, if `recv` is a value.
    fn type_of(&mut self, recv: &Expr) -> Option<StructId> {
        if matches!(&recv.kind, ExprKind::Name(n) if n == "super") || self.type_name_expr(recv).is_some() {
            return None;
        }
        let t = self.expr(&mut recv.clone(), None).ok()?;
        self.member_owner(t)
    }

    /// Whether the nearest local variable `n` is a computed one.
    fn is_computed_local(&self, n: &str) -> bool {
        let getter = local_func_key(&format!("{GETTER}{n}"), &[]);
        let near = self.scopes[1..].iter().rev().find(|s| s.contains_key(n) || s.contains_key(&getter));
        near.is_some_and(|s| s.contains_key(&getter))
    }

    /// `_x.wrappedValue` for the local variable `x`, if it has a property
    /// wrapper (`LOCAL_PLACE`).
    fn wrapped_local(&self, n: &str, span: Span) -> Option<Expr> {
        let getter = local_func_key(&format!("{GETTER}{n}"), &[]);
        let near = self.scopes[1..].iter().rev().find(|s| s.contains_key(n) || s.contains_key(&getter))?;
        let layers = (1..5).find(|k| near.contains_key(&local_func_key(&format!("{LOCAL_PLACE}{k}_{n}"), &[])))?;
        let mut e = Expr::new(ExprKind::Name(format!("_{n}")), span);
        for k in 0..layers {
            let at = Span::new(span.start, span.end + k);
            e = Expr::new(ExprKind::Member(Box::new(e), "wrappedValue".into(), at), at);
        }
        Some(e)
    }

    /// `v = value` or `v += value` as a call, if `v` is a computed local
    /// variable.
    pub(super) fn set_computed_local(&self, target: &Expr, op: AssignOp, value: &Expr) -> Result<Option<Expr>> {
        let ExprKind::Name(n) = &target.kind else { return Ok(None) };
        if !self.getter_methods || !self.is_computed_local(n) {
            return Ok(None);
        }
        let setter = format!("{LOCAL_SETTER}{n}");
        if self.local_funcs(&setter).is_empty() {
            let text = format!("cannot assign to value: '{n}' is a get-only property");
            return Err(Diagnostic::error(target.span, text));
        }
        let end = value.span;
        let value = match op {
            AssignOp::Assign => value.clone(),
            AssignOp::Compound(op) => {
                Expr::new(ExprKind::Binary(op, Box::new(target.clone()), Box::new(value.clone())), value.span)
            }
        };
        let (callee, args) = (Callee::Name(setter, target.span), vec![Arg { label: None, value }]);
        let kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
        Ok(Some(Expr::new(kind, target.span.to(end))))
    }

    /// Gives a type that conforms to the protocols `all` the methods
    /// `$get_v` they ask for, when it has a plain property `v`.
    pub(super) fn forward_getters(&self, methods: &mut Vec<FuncDecl>, stored: &[String], all: &[String], span: Span) {
        for p in all {
            let Some(d) = self.protocols.get(p) else { continue };
            for r in &d.funcs {
                let Some(n) = r.name.strip_prefix(GETTER) else { continue };
                let plain = methods.iter().any(|m| {
                    matches!(m.kind, FuncKind::Getter | FuncKind::StaticGetter) && m.name == n && m.params.is_empty()
                });
                let label = Some(&r.name);
                let in_place = methods
                    .iter()
                    .any(|m| m.name == "subscript" && m.params.first().is_some_and(|p| p.label.as_ref() == label));
                if methods.iter().any(|m| m.name == r.name)
                    || !plain && !in_place && !stored.iter().any(|f| f == n)
                    || in_place && !r.mutating
                {
                    continue;
                }
                let is_static = r.kind == FuncKind::Static;
                let base = if is_static { ExprKind::Name("Self".into()) } else { ExprKind::SelfRef };
                let value = Expr::new(ExprKind::Member(Box::new(Expr::new(base, span)), n.into(), span), span);
                let body = Block { stmts: vec![Stmt { kind: StmtKind::Return(Some(value)), span }] };
                methods.push(FuncDecl {
                    throws: None,
                    is_async: false,
                    mutating: in_place,
                    name_span: span,
                    span,
                    body,
                    ..r.clone()
                });
            }
        }
    }
}

/// `v.x` where `$get_x` changes `v` and `x` is at `span`.
fn place_of(base: Expr, getter: &str, span: Span) -> ExprKind {
    let index = ExprKind::Tuple(vec![(Some(getter.to_string()), Expr::new(ExprKind::Int(0), span))]);
    ExprKind::Subscript(Box::new(base), Box::new(Expr::new(index, span)))
}
