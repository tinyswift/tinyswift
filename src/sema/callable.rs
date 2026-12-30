//! `x(1)` for a value whose type has methods `callAsFunction`.

use super::*;

pub(super) const CALL_AS_FUNCTION: &str = "callAsFunction";

impl Checker {
    /// `x(...)` becomes `x.callAsFunction(...)`, unless `x` is a function.
    pub(super) fn rewrite_callable(&mut self, e: &mut Expr) {
        let ExprKind::Call { callee, .. } = &e.kind else { return };
        if !self.callable_types {
            return;
        }
        let (value, at) = match callee {
            Callee::Name(n, at) if self.lookup(n).is_some() => (Expr::new(ExprKind::Name(n.clone()), *at), *at),
            Callee::Method(recv, n, at) if n != CALL_AS_FUNCTION && n != "init" => {
                let span = recv.span.to(*at);
                (Expr::new(ExprKind::Member(recv.clone(), n.clone(), *at), span), *at)
            }
            Callee::Value(f) => ((**f).clone(), f.span),
            _ => return,
        };
        // (Not `expr`, which makes a function of a method that is called here.)
        let Ok(t) = self.expr_recorded(&mut value.clone(), None) else { return };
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
        }
    }
}
