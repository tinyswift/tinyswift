//! Literals of a program's own types: where a type that conforms to
//! `ExpressibleByIntegerLiteral` (or another of the protocols in
//! `literals.swift`) is expected, a literal is a call of its initializer.

use super::*;

/// Marks all the arguments of a variadic parameter, given as one array.
const ELEMENTS: &str = "$elements";

/// The parameter `xs: T...` given on as all the arguments of another.
pub(super) fn given(xs: Expr) -> ExprKind {
    ExprKind::Tuple(vec![(Some(ELEMENTS.into()), xs)])
}

fn elements(elems: Vec<Expr>, span: Span) -> ExprKind {
    ExprKind::Tuple(vec![(Some(ELEMENTS.into()), Expr::new(ExprKind::ArrayLit(elems), span))])
}

/// The array `elements` made, if `e` comes from there.
pub(super) fn given_elements(e: &Expr) -> Option<&Expr> {
    match &e.kind {
        ExprKind::Tuple(parts) if parts.len() == 1 && parts[0].0.as_deref() == Some(ELEMENTS) => Some(&parts[0].1),
        _ => None,
    }
}

impl Checker {
    /// `let w: Weight = 5`: turns the literal `e` into
    /// `Weight(integerLiteral: 5)` if `expected` takes such literals.
    pub(super) fn own_literal(&self, e: &mut Expr, expected: Option<Type>) -> Result<()> {
        let Some(t) = expected else { return Ok(()) };
        let nil = matches!(e.kind, ExprKind::Nil);
        let t = if nil { t } else { t.optional_inner().unwrap_or(t) };
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return Ok(()) };
        let Some(label) = self.literal_label(e, t) else { return Ok(()) };
        let span = e.span;
        // `let x: Int128 = 170141183460469231731687303715884105727`
        if let ExprKind::Int(v) = e.kind
            && i64::try_from(v).is_err()
            && let name = self.struct_info(id).name.clone()
            && (name == "Int128" || name == "UInt128" && v >= 0)
        {
            let half = |label: &str, v: u128| {
                let halves = Expr::new(ExprKind::Int((v & u64::MAX as u128) as i128), span);
                Arg { label: Some(label.to_string()), value: halves }
            };
            let args = vec![half("__high", v as u128 >> 64), half("__low", v as u128)];
            e.kind = ExprKind::Call { callee: Callee::Name(name, span), args, target: CallTarget::Unresolved };
            return Ok(());
        }
        let value = match std::mem::replace(&mut e.kind, ExprKind::Nil) {
            ExprKind::Nil => ExprKind::Tuple(vec![]),
            ExprKind::ArrayLit(elems) => {
                let count = crate::value_generics::inline_count(&self.struct_info(id).name);
                if let Some(count) = count.filter(|n| *n != elems.len().to_string()) {
                    let got = elems.len();
                    let message = format!("expected '{count}' elements in inline array literal, but got '{got}'");
                    return Err(Diagnostic::error(span, message));
                }
                elements(elems, span)
            }
            ExprKind::DictLit(entries) => {
                let pair = |(k, v): (Expr, Expr)| {
                    let span = k.span.to(v.span);
                    Expr::new(ExprKind::Tuple(vec![(None, k), (None, v)]), span)
                };
                elements(entries.into_iter().map(pair).collect(), span)
            }
            kind => kind,
        };
        let args = vec![Arg { label: Some(label.to_string()), value: Expr::new(value, span) }];
        e.kind = ExprKind::Call {
            callee: Callee::Name(self.struct_info(id).name.clone(), span),
            args,
            target: CallTarget::Unresolved,
        };
        Ok(())
    }

    /// The label of the initializer that makes a `t` from the literal `e`.
    pub(super) fn literal_label(&self, e: &Expr, t: Type) -> Option<&'static str> {
        let known: &[(&str, &str)] = match &e.kind {
            ExprKind::Nil => &[("ExpressibleByNilLiteral", "nilLiteral")],
            ExprKind::Bool(_) => &[("ExpressibleByBooleanLiteral", "booleanLiteral")],
            ExprKind::Int(_) => &[("ExpressibleByIntegerLiteral", "integerLiteral")],
            ExprKind::Float(_) => &[("ExpressibleByFloatLiteral", "floatLiteral")],
            ExprKind::ArrayLit(_) => &[("ExpressibleByArrayLiteral", "arrayLiteral")],
            ExprKind::DictLit(_) => &[("ExpressibleByDictionaryLiteral", "dictionaryLiteral")],
            ExprKind::Str(_) if !is_str_lit(e) => &[("ExpressibleByStringInterpolation", "stringLiteral")],
            ExprKind::Str(_) => &[
                ("ExpressibleByStringLiteral", "stringLiteral"),
                ("ExpressibleByExtendedGraphemeClusterLiteral", "extendedGraphemeClusterLiteral"),
                ("ExpressibleByUnicodeScalarLiteral", "unicodeScalarLiteral"),
            ],
            _ => return None,
        };
        known.iter().find(|(p, _)| self.is_library_protocol(p) && self.conforms_to(t, p)).map(|(_, label)| *label)
    }

    /// Whether `p` is the library's protocol of that name.
    pub(super) fn is_library_protocol(&self, p: &str) -> bool {
        self.protocols.get(p).is_some_and(|d| stdlib::is_library(d.name_span))
    }

    /// Whether values of the type `item`, which conforms to the protocols
    /// `all`, are compared by their raw values, as in Swift: it is
    /// `RawRepresentable` and stores something else than that.
    pub(super) fn compares_raw(&self, item: &Item, all: &[String]) -> bool {
        let differs = match item {
            Item::Struct(s) => !s.fields.iter().map(|f| f.name.as_str()).eq(["rawValue"]),
            Item::Enum(e) => e.raw_type.is_none(),
            _ => false,
        };
        let has = |p: &str| all.iter().any(|x| x == p);
        differs && has("Equatable") && has("RawRepresentable") && self.is_library_protocol("RawRepresentable")
    }

    /// Whether the built-in type `t` takes the literals of protocol `p`.
    pub(super) fn builtin_literal(&self, t: Type, p: &str) -> bool {
        if !self.is_library_protocol(p) {
            return false;
        }
        match p {
            "ExpressibleByNilLiteral" => t.optional_inner().is_some(),
            "ExpressibleByBooleanLiteral" => t == Type::Bool,
            "_ExpressibleByBuiltinLiteral" => {
                t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character)
            }
            "ExpressibleByIntegerLiteral" => t.is_numeric(),
            "ExpressibleByFloatLiteral" => t.is_numeric() && !t.is_integer(),
            "ExpressibleByStringLiteral" | "ExpressibleByStringInterpolation" => t == Type::String,
            "ExpressibleByExtendedGraphemeClusterLiteral" | "ExpressibleByUnicodeScalarLiteral" => {
                matches!(t, Type::String | Type::Character)
            }
            "ExpressibleByArrayLiteral" => t.array_elem().is_some(),
            "ExpressibleByDictionaryLiteral" => t.dict_types().is_some(),
            _ => false,
        }
    }
}
