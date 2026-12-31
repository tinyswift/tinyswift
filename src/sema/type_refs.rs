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
