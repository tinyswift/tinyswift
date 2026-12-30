//! `x(1)` for a value whose type has methods `callAsFunction`, or is
//! marked `@dynamicCallable`: then the arguments become an array,
//! `x.dynamicallyCall(withArguments: [1])`, or with their labels a
//! dictionary, `x.dynamicallyCall(withKeywordArguments: ["": 1])`.

use super::*;

pub(super) const CALL_AS_FUNCTION: &str = "callAsFunction";
const DYNAMIC_CALL: &str = "dynamicallyCall";
const ARGUMENTS: &str = "withArguments";
const KEYWORDS: &str = "withKeywordArguments";

/// Whether a method of this name can make its type's values callable.
pub(super) fn makes_callable(name: &str) -> bool {
    is_named(name, CALL_AS_FUNCTION) || is_named(name, DYNAMIC_CALL)
}

impl Checker {
    /// `x(...)` becomes `x.callAsFunction(...)`, unless `x` is a function.
    pub(super) fn rewrite_callable(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Call { callee, .. } = &e.kind else { return Ok(()) };
        if !self.callable_types {
            return Ok(());
        }
        let (value, at) = match callee {
            Callee::Name(n, at) if self.lookup(n).is_some() => (Expr::new(ExprKind::Name(n.clone()), *at), *at),
            Callee::Method(recv, n, at) if ![CALL_AS_FUNCTION, DYNAMIC_CALL, "init"].contains(&n.as_str()) => {
                let span = recv.span.to(*at);
                (Expr::new(ExprKind::Member(recv.clone(), n.clone(), *at), span), *at)
            }
            Callee::Value(f) => ((**f).clone(), f.span),
            _ => return Ok(()),
        };
        // (Not `expr`, which makes a function of a method that is called here.)
        let Ok(t) = self.expr_recorded(&mut value.clone(), None) else { return Ok(()) };
        let callable = match t.existential_protos() {
            Some(all) => {
                let has = |p: &String| {
                    self.protocols.get(p).is_some_and(|d| d.funcs.iter().any(|f| f.name == CALL_AS_FUNCTION))
                };
                self.protocol_closure(all).iter().any(has)
            }
            None => self.member_owner(t).is_some_and(|id| self.has_function_subscript(id, CALL_AS_FUNCTION, false)),
        };
        if callable && let ExprKind::Call { callee, .. } = &mut e.kind {
            *callee = Callee::Method(Box::new(value), CALL_AS_FUNCTION.into(), at);
            return Ok(());
        }
        self.dynamic_call(e, value, t, at)
    }

    /// `e`, a call of `value`, if that is `@dynamicCallable`.
    fn dynamic_call(&mut self, e: &mut Expr, value: Expr, t: Type, at: Span) -> Result<()> {
        if t.existential_protos().is_none()
            && !self.member_owner(t).is_some_and(|id| self.has_function_subscript(id, DYNAMIC_CALL, false))
        {
            return Ok(());
        }
        let ExprKind::Call { callee, args, .. } = &mut e.kind else { return Ok(()) };
        let labeled = args.iter().any(|a| a.label.is_some());
        let with = |label: &str| {
            let list = if label == ARGUMENTS {
                ExprKind::ArrayLit(args.iter().map(|a| a.value.clone()).collect())
            } else {
                let key = |a: &Arg| {
                    let text = InterpPart::Lit(a.label.clone().unwrap_or_default());
                    Expr::new(ExprKind::Str(vec![text]), a.value.span)
                };
                ExprKind::DictLit(args.iter().map(|a| (key(a), a.value.clone())).collect())
            };
            vec![Arg { label: Some(label.to_string()), value: Expr::new(list, at) }]
        };
        let choices: &[&str] = if labeled { &[KEYWORDS] } else { &[ARGUMENTS, KEYWORDS] };
        for label in choices {
            if self.has_dynamic_call(t, &value, label, at) {
                let made = with(label);
                *args = made;
                *callee = Callee::Method(Box::new(value), DYNAMIC_CALL.into(), at);
                return Ok(());
            }
        }
        if labeled && self.has_dynamic_call(t, &value, ARGUMENTS, at) {
            return Err(Diagnostic::error(
                at,
                format!(
                    "'@dynamicCallable' type '{t}' cannot be applied with keyword arguments; missing 'dynamicCall({KEYWORDS}:)' method"
                ),
            ));
        }
        Ok(())
    }

    /// Whether `value.dynamicallyCall(label:)` exists.
    fn has_dynamic_call(&mut self, t: Type, value: &Expr, label: &str, at: Span) -> bool {
        let labels = [Some(label.to_string())];
        if t.existential_protos().is_some() {
            // (Also one that an extension of the protocol gives.)
            let list = if label == ARGUMENTS { ExprKind::ArrayLit(vec![]) } else { ExprKind::DictLit(vec![]) };
            let args = vec![Arg { label: labels[0].clone(), value: Expr::new(list, at) }];
            let callee = Callee::Method(Box::new(value.clone()), DYNAMIC_CALL.into(), at);
            let call = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
            return self.expr_recorded(&mut Expr::new(call, at), None).is_ok();
        }
        let mut from = self.member_owner(t);
        while let Some(id) = from {
            let mut all = self.methods.keys().chain(self.generic_methods.keys());
            if all.any(|k| k.0 == id && is_named(&k.1, DYNAMIC_CALL) && k.2 == labels) {
                return true;
            }
            from = self.struct_info(id).superclass;
        }
        false
    }
}
