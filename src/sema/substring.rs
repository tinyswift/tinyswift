//! `Substring`, a struct of the library (`substring.swift`).
//!
//! It has the members that depend on its indices, or that give another
//! `Substring`. The rest are `String`'s, of a copy of the characters: the
//! library's functions take a `Substring` where they say `String`.

use super::*;

impl Checker {
    /// Whether `t` is the library's `Substring`.
    pub(super) fn is_substring(&self, t: Type) -> bool {
        let Type::Struct(id) = t else { return false };
        let info = self.struct_info(id);
        info.name == "Substring" && info.fields.iter().any(|f| f.name == "__base")
    }

    /// Makes `e`, a checked `Substring`, the `String` of its characters.
    pub(super) fn substring_text(&mut self, e: &mut Expr) -> Result<()> {
        if !self.is_substring(e.ty) {
            return Ok(());
        }
        let (span, ty) = (e.span, e.ty);
        let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let mut checked = Expr::new(ExprKind::Checked(Box::new(inner)), span);
        checked.ty = ty;
        *e = Expr::new(ExprKind::Member(Box::new(checked), "description".into(), span), span);
        self.expr(e, None)?;
        strip_checked(e);
        Ok(())
    }

    /// Whether the member `name` of a value of type `t` is `String`'s.
    pub(super) fn is_text_member(&self, t: Type, name: &str) -> bool {
        let Type::Struct(id) = t else { return false };
        if !self.is_substring(t) {
            return false;
        }
        let getter = format!("get {name}");
        let own = |of: StructId, n: &str| of == id && (is_named(n, name) || is_named(n, &getter));
        !self.methods.keys().any(|k| own(k.0, &k.1))
            && !self.generic_methods.keys().any(|k| own(k.0, &k.1))
            && !self.struct_info(id).fields.iter().any(|f| f.name == name)
            && (builtin_extensions::has_member(Type::String, name, self.foundation)
                || self.library_has_member(Type::String, name))
    }

    /// `a op b` where one operand is a `Substring` and the other a `String`:
    /// both are strings, unless `a + b` is to be a `Substring`.
    pub(super) fn text_operands(&mut self, op: BinOp, l: &mut Expr, r: &mut Expr, want: Option<Type>) -> Result<()> {
        let mixed = |a: &Expr, b: &Expr| self.is_substring(a.ty) && b.ty == Type::String;
        if !mixed(l, r) && !mixed(r, l) {
            return Ok(());
        }
        let part = if want.is_some_and(|t| self.is_substring(t)) { true } else { mixed(l, r) && want.is_none() };
        if op != BinOp::Add || !part {
            self.substring_text(l)?;
            return self.substring_text(r);
        }
        let whole = if l.ty == Type::String { l } else { r };
        let span = whole.span;
        let text = std::mem::replace(whole, Expr::new(ExprKind::Nil, span));
        let mut checked = Expr::new(ExprKind::Checked(Box::new(text)), span);
        checked.ty = Type::String;
        let args = vec![Arg { label: None, value: checked }];
        *whole = Expr::new(library_members::library_call("Substring".into(), args, span), span);
        self.expr(whole, None)?;
        strip_checked(whole);
        Ok(())
    }
    pub(super) fn is_slice(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if self.struct_info(id).name.starts_with("ArraySlice<"))
    }

    /// `let all: [Int] = xs[1...] + ys`: makes the operands that are slices
    /// arrays.
    pub(super) fn slices_as_arrays(&mut self, l: &mut Expr, r: &mut Expr) -> Result<()> {
        for x in [l, r] {
            if !self.is_slice(x.ty) {
                continue;
            }
            let (span, ty) = (x.span, x.ty);
            let value = opening::checked(std::mem::replace(x, Expr::new(ExprKind::Nil, span)), ty);
            let args = vec![Arg { label: None, value }];
            *x = Expr::new(library_members::library_call("Array".into(), args, span), span);
            self.expr(x, None)?;
            strip_checked(x);
        }
        Ok(())
    }
}
