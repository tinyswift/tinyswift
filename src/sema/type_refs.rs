//! Types as they are written.

use super::*;

/// `t` as source text, if it is a simple type.
pub(crate) fn type_text(t: &TypeRef) -> Option<String> {
    Some(match &t.kind {
        TypeRefKind::Name(n) => n.clone(),
        TypeRefKind::Optional(i, _) => format!("{}?", type_text(i)?),
        TypeRefKind::Array(i) => format!("[{}]", type_text(i)?),
        TypeRefKind::Dict(k, v) => format!("[{}: {}]", type_text(k)?, type_text(v)?),
        TypeRefKind::Generic(n, args) => {
            let args: Option<Vec<String>> = args.iter().map(type_text).collect();
            format!("{n}<{}>", args?.join(", "))
        }
        _ => return None,
    })
}

/// The type an expression such as `Point`, `[Point]` or `Outer.Inner`
/// names.
pub(super) fn type_ref_of(e: &Expr) -> Option<TypeRef> {
    let kind = match &e.kind {
        ExprKind::Name(n) => TypeRefKind::Name(n.clone()),
        ExprKind::Member(base, m, _) => match type_ref_of(base)?.kind {
            TypeRefKind::Name(b) => TypeRefKind::Name(format!("{b}.{m}")),
            _ => TypeRefKind::Member(Box::new(type_ref_of(base)?), m.clone()),
        },
        ExprKind::ArrayLit(elems) if elems.len() == 1 => TypeRefKind::Array(Box::new(type_ref_of(&elems[0])?)),
        ExprKind::Tuple(parts) => {
            let part = |(n, x): &(Option<String>, Expr)| Some((n.clone(), type_ref_of(x)?));
            TypeRefKind::Tuple(parts.iter().map(part).collect::<Option<_>>()?)
        }
        ExprKind::TypeExpr(t) => return Some(t.clone()),
        _ => return None,
    };
    Some(TypeRef { kind, span: e.span })
}

/// `T` in `T.self`, where a type must stand.
pub(super) fn type_in_self(e: &Expr) -> Option<TypeRef> {
    match &e.kind {
        // `Int?.self` reads like a member of an optional value.
        ExprKind::OptionalEval(x) => type_in_self(x),
        ExprKind::Member(base, m, _) if m == "self" => named_type(base),
        _ => None,
    }
}

/// The type `e` names, which may have a `?` or be a dictionary's.
pub(super) fn named_type(e: &Expr) -> Option<TypeRef> {
    let kind = match &e.kind {
        ExprKind::ArrayLit(elems) => TypeRefKind::Array(Box::new(named_type(elems.first()?)?)),
        ExprKind::DictLit(pairs) => {
            let (k, v) = pairs.first()?;
            TypeRefKind::Dict(Box::new(named_type(k)?), Box::new(named_type(v)?))
        }
        ExprKind::Tuple(elems) => {
            let elems: Option<Vec<_>> = elems.iter().map(|(l, x)| Some((l.clone(), named_type(x)?))).collect();
            TypeRefKind::Tuple(elems?)
        }
        ExprKind::Paren(x) => return named_type(x),
        ExprKind::BindOptional(x) => TypeRefKind::Optional(Box::new(named_type(x)?), false),
        _ => return type_ref_of(e),
    };
    Some(TypeRef { kind, span: e.span })
}
