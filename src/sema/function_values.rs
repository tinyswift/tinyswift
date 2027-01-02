//! Function values where a function with other, but fitting, types is
//! expected: `let make: () -> Animal = makeDog`. The closure
//! `{ [$f = makeDog] in $f() }` takes its place.

use super::*;

impl Checker {
    /// Whether a function of type `have` can stand in a closure for a `want`,
    /// which has other types.
    pub(super) fn fitting_function(&mut self, have: Type, want: Type) -> bool {
        let (Some((given, result)), Some((wanted, needed))) = (have.func_parts(), want.func_parts()) else {
            return false;
        };
        let has_inout = given.iter().chain(&wanted).any(|t| t.inout_type().is_some());
        given.len() == wanted.len()
            && (&given, result) != (&wanted, needed)
            && !has_inout
            && (!have.func_throws() || want.func_throws() && want.func_error().is_none())
            && (!have.func_is_async() || want.func_is_async())
            && self.convertible(result, needed)
            && wanted.iter().zip(&given).all(|(w, g)| self.convertible(*w, *g))
    }

    /// Makes that closure of `e`, which is checked.
    pub(super) fn fit_function(&mut self, e: &mut Expr, want: Type) -> Result<()> {
        let have = e.ty;
        let span = e.span;
        let count = have.func_parts().map_or(0, |p| p.0.len());
        let name = |n: String| Expr::new(ExprKind::Name(n), span);
        let mut checked = Expr::new(ExprKind::Checked(Box::new(e.clone())), span);
        checked.ty = have;
        // (One that must not escape is no value to keep.)
        let own = match &e.kind {
            ExprKind::Name(u) => {
                let found = self.scopes.iter().flatten().find(|(_, v)| v.unique == *u && !v.mutable);
                found.map(|(n, _)| n.clone()).filter(|n| !n.starts_with("func "))
            }
            _ => None,
        };
        let args = (0..count).map(|i| Arg { label: None, value: name(format!("$given{i}")) }).collect();
        let callee = Callee::Name(own.clone().unwrap_or("$function".into()), span);
        let mut call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
        if have.func_is_async() {
            call = Expr::new(ExprKind::Await(Box::new(call)), span);
        }
        if have.func_throws() {
            call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
        }
        let mut c = Closure::of(call);
        c.implicit_params = false;
        c.params = (0..count).map(|i| (format!("$given{i}"), None, span)).collect();
        if own.is_none() {
            c.capture_list = vec![("$function".into(), checked)];
        }
        let mut made = Expr::new(ExprKind::Closure(Box::new(c)), span);
        self.expr(&mut made, Some(want))?;
        *e = made;
        Ok(())
    }

    /// Whether a tuple of type `have` can be taken apart to make a `want`,
    /// some of whose parts have other, but fitting, types.
    pub(super) fn fitting_tuple(&mut self, have: Type, want: Type) -> bool {
        let (Some(xs), Some(ys)) = (have.tuple_elems(), want.tuple_elems()) else { return false };
        xs.len() == ys.len()
            && xs.iter().zip(&ys).any(|(x, y)| x.1 != y.1)
            && xs.iter().zip(&ys).all(|(x, y)| x.0 == y.0 || x.0.is_none() || y.0.is_none())
            && xs.iter().zip(&ys).all(|(x, y)| x.1 == y.1 || self.convertible(x.1, y.1))
    }

    /// Makes that tuple of `e`, which is checked:
    /// `{ $tuple in ($tuple.0, $tuple.1) }(e)`.
    pub(super) fn fit_tuple(&mut self, e: &mut Expr, want: Type) -> Result<()> {
        let (have, span) = (e.ty, e.span);
        let new = |kind| Expr::new(kind, span);
        let mut checked = new(ExprKind::Checked(Box::new(e.clone())));
        checked.ty = have;
        let whole = || Box::new(new(ExprKind::Name("$tuple".into())));
        let parts = want.tuple_elems().unwrap_or_default().into_iter().enumerate();
        let parts = parts.map(|(i, (label, _))| (label, new(ExprKind::TupleField(whole(), i)))).collect();
        let mut c = Closure::of(new(ExprKind::Tuple(parts)));
        c.implicit_params = false;
        c.ret = Some(self.written(want, span));
        c.params = vec![("$tuple".into(), Some(self.written(have, span)), span)];
        let callee = Callee::Value(Box::new(new(ExprKind::Closure(Box::new(c)))));
        let args = vec![Arg { label: None, value: checked }];
        let mut made = new(ExprKind::Call { callee, args, target: CallTarget::Unresolved });
        self.expr(&mut made, Some(want))?;
        *e = made;
        Ok(())
    }
}
