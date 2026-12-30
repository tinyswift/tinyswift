//! `CustomDebugStringConvertible`, `debugDescription`, `String(reflecting:)`
//! and `debugPrint`. The backends show values inside others this way, so
//! `__tsReflect` of `literals.swift` shows an array with the value.

use super::*;

const REFLECT: &str = "__tsReflect";

/// The library's types with a `debugDescription`, besides those that conform
/// to the protocol.
const LIBRARY: [&str; 7] =
    ["Set", "ArraySlice", "Range", "ClosedRange", "__DoubleRange", "__DoubleClosedRange", "Unicode.Scalar"];

impl Checker {
    /// Whether the built-in type `t` is `CustomDebugStringConvertible`.
    pub(super) fn builtin_debug(&self, t: Type) -> bool {
        matches!(t, Type::String | Type::Character | Type::Float | Type::Double)
            || t.array_elem().is_some()
            || t.dict_types().is_some()
            || t.optional_inner().is_some()
    }

    /// Rewrites `debugPrint(x)`, `String(reflecting: x)` and
    /// `x.debugDescription` into calls of `__tsReflect`, and `Optional(x)`
    /// into one of `__tsOptional`.
    pub(super) fn rewrite_debug(&mut self, e: &mut Expr) {
        let span = e.span;
        let reflect = |value: Expr, at: Span| {
            let args = vec![Arg { label: None, value }];
            ExprKind::Call { callee: Callee::Name(REFLECT.into(), at), args, target: CallTarget::Unresolved }
        };
        match &mut e.kind {
            ExprKind::Call { callee: Callee::Name(n, at), args, .. }
                if n == "debugPrint"
                    && !self.funcs.keys().any(|k| k.0 == *n)
                    && !self.generic_funcs.contains_key(n) =>
            {
                *n = "print".into();
                for a in args.iter_mut().filter(|a| a.label.is_none()) {
                    let value = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, span));
                    let place = value.span;
                    a.value = Expr::new(reflect(value, *at), place);
                }
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. }
                if n == "Optional" && args.len() == 1 && args[0].label.is_none() =>
            {
                *n = "__tsOptional".into();
            }
            ExprKind::Call { callee: Callee::Name(n, at), args, .. }
                if n == "String" && args.len() == 1 && args[0].label.as_deref() == Some("reflecting") =>
            {
                e.kind = reflect(args.remove(0).value, *at);
            }
            ExprKind::Member(recv, n, at) if n == "debugDescription" => {
                if matches!(&recv.kind, ExprKind::Name(n) if n == "super") {
                    return;
                }
                let Ok(t) = self.expr(&mut recv.clone(), None) else { return };
                let reflects = match t {
                    Type::Struct(id) => {
                        let info = self.struct_info(id);
                        let base = info.name.split('<').next().unwrap_or_default();
                        self.type_places.get(base).is_none_or(|p| stdlib::is_library(*p)) && LIBRARY.contains(&base)
                    }
                    _ => self.builtin_debug(t),
                };
                let own = self.member_owner(t).is_some_and(|id| {
                    self.methods.contains_key(&(id, member_key(FuncKind::Getter, "debugDescription"), vec![]))
                });
                if reflects && !own {
                    let recv = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    e.kind = reflect(recv, *at);
                }
            }
            _ => {}
        }
    }
}
