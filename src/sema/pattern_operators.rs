//! Patterns that the operator `~=` decides:
//!
//! ```swift
//! case /\d+/: ...
//! ```
//!
//! is `case let $match where /\d+/ ~= $match: ...`. As selfhost/checker.swift
//! (`matchedByOperator`).

use super::*;

const VALUE: &str = "$match";

fn call(pattern: Expr, name: &str, span: Span) -> Expr {
    let value = Expr::new(ExprKind::Name(name.to_string()), span);
    let args = [pattern, value].into_iter().map(|value| Arg { label: None, value }).collect();
    let callee = Callee::Name("~=".into(), span);
    Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
}

pub(super) fn and(a: Expr, b: Expr) -> Expr {
    let span = a.span;
    Expr::new(ExprKind::Binary(BinOp::And, Box::new(a), Box::new(b)), span)
}

impl Checker {
    /// Whether `pattern ~= x` can be asked for an `x` of type `ty`, when the
    /// two have different types.
    pub(super) fn matches_by_operator(&mut self, pattern: &Expr, ty: Type) -> bool {
        if is_literal_expr(pattern) || is_implicit_member(pattern) {
            return false;
        }
        let range = |c: &Self, t: Type| {
            c.member_owner(t).is_some_and(|id| {
                let args = c.struct_info(id).type_args.as_ref();
                args.is_some_and(|(n, _)| n.ends_with("Range") || n.starts_with("PartialRange"))
            })
        };
        match self.expr(&mut pattern.clone(), Some(ty)) {
            Ok(t) if t != ty && ty.optional_inner() != Some(t) => {
                if !range(self, t) && !self.declares_match() {
                    return false;
                }
            }
            _ => return false,
        }
        self.scopes.push(HashMap::new());
        let is = self.declare(VALUE, pattern.span, ty, false).is_ok()
            && self
                .expr(&mut call(pattern.clone(), VALUE, pattern.span), Some(Type::Bool))
                .is_ok_and(|t| t == Type::Bool);
        self.scopes.pop();
        is
    }

    fn declares_match(&self) -> bool {
        let key = member_key(FuncKind::Static, "~=");
        self.funcs.keys().any(|k| k.0 == "~=")
            || self.generics_named("~=").next().is_some()
            || self.methods.keys().map(|k| &k.1).chain(self.generic_methods.keys().map(|k| &k.1)).any(|k| *k == key)
    }

    /// Whether a part of `p`, for a `ty`, needs the operator.
    pub(super) fn is_matched_by_operator(&mut self, p: &Pattern, ty: Type) -> bool {
        match &p.kind {
            PatternKind::Expr(e) => self.matches_by_operator(e, ty),
            PatternKind::Range { .. } => is_scalar(ty),
            PatternKind::OptionalSome(sub) => ty.optional_inner().is_some_and(|t| self.is_matched_by_operator(sub, t)),
            PatternKind::Tuple(all) => ty.tuple_elems().is_some_and(|types| {
                types.len() == all.len() && all.iter().zip(types).any(|(p, (_, t))| self.is_matched_by_operator(p, t))
            }),
            _ => false,
        }
    }

    /// Checks `p` against a `ty`. What the operators decide is for the caller
    /// to ask then.
    pub(super) fn pattern_with_tests(&mut self, p: &mut Pattern, ty: Type) -> Result<Option<Expr>> {
        let before = self.matched.replace(Vec::new());
        let r = self.pattern(p, ty);
        let found = std::mem::replace(&mut self.matched, before).unwrap_or_default();
        r?;
        Ok(found.into_iter().reduce(and))
    }

    /// The pattern for `pattern ~= x`, or for `lo...hi` of scalars.
    pub(super) fn matched_by(&mut self, tests: impl FnOnce(&str) -> Expr, ty: Type, span: Span) -> Result<PatternKind> {
        if self.matched.is_none() {
            return Err(Diagnostic::error(span, "this pattern can only be used in 'switch' and 'if case' for now"));
        }
        let name = format!("{VALUE}{}", self.counter);
        let unique = self.declare(&name, span, ty, false)?;
        let test = tests(&name);
        self.matched.as_mut().unwrap().push(test);
        Ok(PatternKind::Bind { name: unique, mutable: false, ty })
    }

    pub(super) fn matched_by_operator(&mut self, pattern: Expr, ty: Type) -> Result<PatternKind> {
        let span = pattern.span;
        self.matched_by(|name| call(pattern, name, span), ty, span)
    }

    /// `"a"..."z"` for a scalar.
    pub(super) fn matched_by_range(
        &mut self,
        lo: Expr,
        hi: Expr,
        inclusive: bool,
        ty: Type,
        span: Span,
    ) -> Result<PatternKind> {
        let compare = |op, a: Expr, b: Expr| Expr::new(ExprKind::Binary(op, Box::new(a), Box::new(b)), span);
        let last = if inclusive { BinOp::Le } else { BinOp::Lt };
        self.matched_by(
            |name| {
                let value = || Expr::new(ExprKind::Name(name.to_string()), span);
                let mut tests = Vec::new();
                if !lo.is_no_bound() {
                    tests.push(compare(BinOp::Ge, value(), lo));
                }
                if !hi.is_no_bound() {
                    tests.push(compare(last, value(), hi));
                }
                tests.into_iter().reduce(and).expect("a bound")
            },
            ty,
            span,
        )
    }
}

/// Whether `t` is `Unicode.Scalar`.
pub(super) fn is_scalar(t: Type) -> bool {
    t.to_string() == "Unicode.Scalar"
}

/// Whether `name` is one of the names made here.
pub(super) fn is_match_name(name: &str) -> bool {
    name.starts_with(VALUE)
}

impl Checker {
    /// Whether `id` is a `Regex<Output>.Match` without a member `name`, which
    /// is then one of its output.
    pub(super) fn is_regex_match(&self, id: StructId, name: &str) -> bool {
        let info = self.struct_info(id);
        info.name.starts_with("Regex<")
            && info.name.ends_with(">.Match")
            && info.field(name).is_none()
            && info.field("__groups").is_some()
    }
}
