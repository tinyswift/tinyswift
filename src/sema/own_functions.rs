//! A program's own `max` next to Swift's: where its functions take the
//! arguments they are meant, and otherwise the one that the checker itself
//! knows (see `modules::resolve`, which finds the uses).

use super::*;
use crate::modules::OWN;

impl Checker {
    /// Checks `e` if it calls or names one of such functions.
    pub(super) fn own_or_builtin(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let (ExprKind::Call { callee: Callee::Name(name, _), .. } | ExprKind::Name(name)) = &e.kind else {
            return Ok(None);
        };
        let Some((builtin, _)) = self.module_overloads.get(name).and_then(|all| all.last()).cloned() else {
            return Ok(None);
        };
        if !is_builtin(&builtin) {
            return Ok(None);
        }
        let own = format!("{name}{OWN}");
        let named = |e: &Expr, new: String| {
            let mut e = e.clone();
            if let ExprKind::Call { callee: Callee::Name(name, _), .. } | ExprKind::Name(name) = &mut e.kind {
                *name = new;
            }
            e
        };
        let mut made = named(e, own);
        let first = self.expr(&mut made, expected);
        // (A function of other parameters is not the one meant.)
        let params = |t: Type| t.without_optionals().func_parts().map(|(ps, _)| ps);
        let wanted = expected.and_then(params);
        let meant = |t: &Type| !matches!(e.kind, ExprKind::Name(_)) || wanted.is_none() || params(*t) == wanted;
        if !first.as_ref().is_ok_and(meant) {
            let mut other = named(e, builtin);
            if let Ok(t) = self.expr(&mut other, expected) {
                *e = other;
                return Ok(Some(t));
            }
        }
        *e = made;
        first.map(Some)
    }
}
