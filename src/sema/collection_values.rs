//! Collections where one of other, but fitting, elements is expected:
//! `let all: [any Shape] = squares`. A new collection takes its place.

use super::*;

impl Checker {
    /// Whether each element of a `have` can be used as one of a `want`.
    /// (Or a `have` is a mutable pointer, and a `want` another: see `slots`.)
    pub(super) fn fitting_collection(&mut self, have: Type, want: Type) -> bool {
        if let Some(of) = self.slots_read(want) {
            return self.slots_of(have) == Some(true) && self.slots_read(have) == Some(of);
        }
        if self.fits_any_sequence(have, want) {
            return true;
        }
        let (x, y) = match (have.array_elem(), want.array_elem(), have.dict_types(), want.dict_types()) {
            (Some(x), Some(y), ..) => (x, y),
            (.., Some((k, x)), Some((l, y))) if k == l => (x, y),
            _ => return false,
        };
        let plain = ![x, y].contains(&Type::Unknown) && !relabeled(x, y) && !only_reads(x, y);
        plain && x != y && self.convertible(x, y)
    }

    /// Makes that collection of `e`, which is checked.
    pub(super) fn fit_collection(&mut self, e: &mut Expr, want: Type) -> Result<()> {
        if self.as_any_sequence(e, want)? {
            return Ok(());
        }
        let (have, span) = (e.ty, e.span);
        let mut checked = Expr::new(ExprKind::Checked(Box::new(e.clone())), span);
        checked.ty = have;
        if self.slots_of(want) == Some(false) {
            let args = vec![Arg { label: Some(slots::OF.into()), value: checked }];
            let mut made = Expr::new(library_members::library_call("__Slots".into(), args, span), span);
            self.expr(&mut made, Some(want))?;
            *e = made;
            return Ok(());
        }
        let mut element = Closure::of(Expr::new(ExprKind::Name("$element".into()), span));
        element.implicit_params = false;
        let of = want.array_elem().or(want.dict_types().map(|d| d.1));
        element.ret = of.map(|t| self.written(t, span));
        element.params = vec![("$element".into(), None, span)];
        let element = Expr::new(ExprKind::Closure(Box::new(element)), span);
        let name = if have.array_elem().is_some() { "__tsElementsAs" } else { "__tsValuesAs" };
        let mut made = Expr::new(
            ExprKind::Call {
                callee: Callee::Name(name.into(), span),
                args: [checked, element].map(|value| Arg { label: None, value }).into(),
                target: CallTarget::Unresolved,
            },
            span,
        );
        self.expr(&mut made, Some(want))?;
        *e = made;
        Ok(())
    }
}
