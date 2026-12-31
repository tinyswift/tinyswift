//! Interpolation that a program says itself: types with a
//! `StringInterpolation` of their own, `appendInterpolation` in extensions of
//! `String.StringInterpolation`, and `\(value, label: other)`.
//!
//! Next to each method `appendInterpolation` or `appendLiteral` the parser
//! puts a static function that gives a changed copy (`companion`), so that
//! `"a \(x)"` is one expression:
//! `I.$interpolate(I.$interpolate(I(...), "a "), x)`.

use super::*;

/// The library's `String.StringInterpolation`.
const DEFAULT: &str = "DefaultStringInterpolation";
/// A call of this name stands for an interpolation with labels or with
/// several values, and is that of a companion of `appendInterpolation`.
pub(crate) const INTERPOLATE: &str = "$interpolate";
/// The companion of `appendLiteral`.
const LITERAL: &str = "$interpolateLiteral";
/// The type inside a type that takes the parts of its literals.
const OWN: &str = "StringInterpolation";

/// Adds the companions that the methods of `items` need.
pub(crate) fn add_companions(items: &mut [Item]) {
    for item in items {
        let methods = match item {
            Item::Struct(s) => &mut s.methods,
            Item::Enum(e) => &mut e.methods,
            Item::Extension(e) => &mut e.methods,
            _ => continue,
        };
        let new: Vec<_> = methods.iter().filter_map(companion).collect();
        methods.extend(new);
    }
}

/// `static func $interpolate(_ into: Self, _ x: T) -> Self {
/// var copy = into; copy.appendInterpolation(x); return copy }`.
fn companion(f: &FuncDecl) -> Option<FuncDecl> {
    let name = match f.name.as_str() {
        "appendInterpolation" => INTERPOLATE,
        "appendLiteral" => LITERAL,
        _ => return None,
    };
    if f.kind != FuncKind::Normal {
        return None;
    }
    let span = f.name_span;
    let expr = |kind| Expr::new(kind, span);
    let named = |n: &str| expr(ExprKind::Name(n.into()));
    let own = TypeRef { kind: TypeRefKind::Name("Self".into()), span };
    let (into, copy) = ("__into", "__copy");
    let mut params = vec![Param {
        label: None,
        name: into.into(),
        ty: own.clone(),
        span,
        default: None,
        inout: false,
        convention: ParamConvention::Default,
        escaping: false,
        variadic: false,
        autoclosure: false,
    }];
    params.extend(f.params.iter().cloned());
    let args = f.params.iter().map(|p| {
        let value = if p.inout {
            expr(ExprKind::InOut(Box::new(named(&p.name))))
        } else if p.autoclosure {
            let callee = Callee::Name(p.name.clone(), span);
            expr(ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved })
        } else if p.variadic {
            expr(literals::given(named(&p.name)))
        } else {
            named(&p.name)
        };
        Arg { label: p.label.clone(), value }
    });
    let callee = Callee::Method(Box::new(named(copy)), f.name.clone(), span);
    let mut call = expr(ExprKind::Call { callee, args: args.collect(), target: CallTarget::Unresolved });
    if f.is_async {
        call = expr(ExprKind::Await(Box::new(call)));
    }
    if f.throws.is_some() {
        call = expr(ExprKind::Try(TryKind::Plain, Box::new(call)));
    }
    let first = StmtKind::VarDecl {
        mutable: f.mutating,
        name: copy.into(),
        name_span: span,
        ty: None,
        init: Some(named(into)),
        resolved: Type::Void,
    };
    let stmts = [first, StmtKind::Expr(call), StmtKind::Return(Some(named(copy)))];
    Some(FuncDecl {
        is_override: false,
        consuming: false,
        mutating: false,
        kind: FuncKind::Static,
        name: name.into(),
        params,
        ret: Some(own),
        body: Block { stmts: stmts.into_iter().map(|kind| Stmt { kind, span }).collect() },
        body_end: None,
        ..f.clone()
    })
}

fn call(callee: Callee, args: Vec<(Option<&str>, Expr)>, span: Span) -> Expr {
    let args = args.into_iter().map(|(l, value)| Arg { label: l.map(String::from), value }).collect();
    Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
}

/// `of(literalCapacity: n, interpolationCount: count)`
fn start(of: &str, n: usize, count: usize, span: Span) -> Expr {
    let int = |n: usize| Expr::new(ExprKind::Int(n as i128), span);
    let args = vec![(Some("literalCapacity"), int(n)), (Some("interpolationCount"), int(count))];
    call(Callee::Name(of.into(), span), args, span)
}

/// `into` with the part `x` of a literal.
fn append(of: &str, into: Expr, x: Expr) -> Expr {
    let span = x.span;
    let mut args = vec![Arg { label: None, value: into }];
    match x.kind {
        ExprKind::Call { callee: Callee::Name(n, _), args: given, .. } if n == INTERPOLATE => args.extend(given),
        kind => args.push(Arg { label: None, value: Expr { kind, ..x } }),
    }
    let base = Expr::new(ExprKind::Name(of.into()), span);
    let callee = Callee::Method(Box::new(base), INTERPOLATE.into(), span);
    Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
}

/// `parts` with text, if only `""`, before and after each value: Swift
/// appends all of it.
fn alternating(parts: Vec<InterpPart>) -> Vec<InterpPart> {
    let mut all = Vec::new();
    let mut text = String::new();
    for p in parts {
        match p {
            InterpPart::Lit(s) => text += &s,
            InterpPart::Expr(_) => all.extend([InterpPart::Lit(std::mem::take(&mut text)), p]),
        }
    }
    all.push(InterpPart::Lit(text));
    all
}

fn labeled(x: &Expr) -> bool {
    matches!(&x.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n == INTERPOLATE)
}

/// Whether `x` is what `own_interpolation` made of a part.
fn is_made(x: &Expr) -> bool {
    let ExprKind::Member(of, ..) = &x.kind else { return false };
    matches!(&of.kind, ExprKind::Call { callee: Callee::Method(_, n, _), .. } if n == INTERPOLATE)
}

impl Checker {
    /// Turns a literal `"a \(x)"` into calls of what the program says about
    /// interpolation, if it does.
    pub(super) fn own_interpolation(&self, e: &mut Expr, expected: Option<Type>) {
        if !self.struct_ids.contains_key(DEFAULT) || stdlib::is_library(e.span) || is_str_lit(e) {
            return;
        }
        let span = e.span;
        let expected = expected.map(|t| t.optional_inner().unwrap_or(t));
        let ExprKind::Str(parts) = &mut e.kind else { return };
        if let Some(Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = expected {
            let name = self.struct_info(id).name.clone();
            let of = format!("{name}.{OWN}");
            if !self.struct_ids.contains_key(&of) {
                return;
            }
            let length = |p: &InterpPart| if let InterpPart::Lit(s) = p { s.len() } else { 0 };
            let count = parts.iter().filter(|p| matches!(p, InterpPart::Expr(_))).count();
            let mut all = start(&of, parts.iter().map(length).sum(), count, span);
            for p in alternating(std::mem::take(parts)) {
                all = match p {
                    InterpPart::Lit(s) => {
                        let text = Expr::new(ExprKind::Str(vec![InterpPart::Lit(s)]), span);
                        let base = Expr::new(ExprKind::Name(of.clone()), span);
                        let callee = Callee::Method(Box::new(base), LITERAL.into(), span);
                        call(callee, vec![(None, all), (None, text)], span)
                    }
                    InterpPart::Expr(x) => append(&of, all, x),
                };
            }
            *e = call(Callee::Name(name, span), vec![(Some("stringInterpolation"), all)], span);
            return;
        }
        let every = self.interpolates_values();
        for p in parts {
            if let InterpPart::Expr(x) = p
                && (labeled(x) || every && !is_made(x))
            {
                let at = x.span;
                let part = std::mem::replace(x, Expr::new(ExprKind::Nil, at));
                let text = append(DEFAULT, start(DEFAULT, 0, 1, at), part);
                *x = Expr::new(ExprKind::Member(Box::new(text), "description".into(), at), at);
            }
        }
    }

    /// Whether the program says how `\(x)` shows some values.
    fn interpolates_values(&self) -> bool {
        self.shown_by_program
    }
}

/// Whether an extension in `items` says how `\(x)` shows some values.
pub(super) fn shows_values(items: &[Item]) -> bool {
    items.iter().any(|i| {
        let Item::Extension(e) = i else { return false };
        [DEFAULT, "StringInterpolationProtocol"].contains(&e.target.as_str())
            && !stdlib::is_library(e.target_span)
            && e.methods.iter().any(|m| {
                let needed = m.params.iter().filter(|p| p.default.is_none()).count();
                m.name == "appendInterpolation" && needed <= 1 && m.params.first().is_some_and(|p| p.label.is_none())
            })
    })
}
