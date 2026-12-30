//! What Swift rejects in generic declarations whether or not anything uses
//! them: parameters that no call could infer, constraints that name nothing
//! or contradict each other, and static stored properties.

use super::*;

pub(super) fn check(program: &Program, cx: &Checker) -> Result<()> {
    let aliases = program.items.iter().filter_map(|i| match i {
        Item::TypeAlias { name, .. } => Some(name.as_str()),
        _ => None,
    });
    let aliases: HashSet<&str> = aliases.collect();
    let items = &program.items;
    for item in items {
        match item {
            Item::Func(f) => function(cx, items, f, &[], &aliases)?,
            Item::Struct(s) => {
                owner(cx, items, &s.name, s.name_span, &s.generics, &s.statics)?;
                s.methods.iter().try_for_each(|f| function(cx, items, f, &s.generics, &aliases))?;
            }
            Item::Enum(e) => {
                owner(cx, items, &e.name, e.name_span, &e.generics, &e.statics)?;
                e.methods.iter().try_for_each(|f| function(cx, items, f, &e.generics, &aliases))?;
            }
            _ => {}
        }
    }
    Ok(())
}

fn owner(
    cx: &Checker,
    items: &[Item],
    name: &str,
    at: Span,
    generics: &[GenericParam],
    statics: &[StaticDecl],
) -> Result<()> {
    if let Some((outer, inner)) = name.rsplit_once('.')
        && !name.contains(crate::modules::MARK)
        && cx.protocols.contains_key(outer)
    {
        return Err(Diagnostic::error(
            at,
            format!("type '{inner}' cannot be nested in protocol extension of '{outer}'"),
        ));
    }
    constraints(cx, items, generics)?;
    // `class Bottom<T: Bottom<Top>>`
    for r in generics.iter().flat_map(|g| &g.assoc_reqs) {
        if let AssocReq::Inherits(_, _, t) = r
            && matches!(&t.kind, TypeRefKind::Generic(n, _) if n == name)
        {
            return Err(Diagnostic::error(
                at,
                format!("generic class '{name}' has self-referential generic requirements"),
            ));
        }
    }
    match statics.first() {
        Some(s) if !generics.is_empty() => {
            Err(Diagnostic::error(s.name_span, "static stored properties not supported in generic types"))
        }
        _ => Ok(()),
    }
}

/// Whether Swift's standard library has the protocol `p`, which tinyswift
/// may not know.
fn in_library(p: &str) -> bool {
    let known = [
        "AnyObject",
        "AsyncSequence",
        "BidirectionalCollection",
        "Codable",
        "Collection",
        "Copyable",
        "CustomDebugStringConvertible",
        "Decodable",
        "Encodable",
        "Escapable",
        "Identifiable",
        "LosslessStringConvertible",
        "MutableCollection",
        "OptionSet",
        "RandomAccessCollection",
        "RangeReplaceableCollection",
        "RawRepresentable",
        "SendableMetatype",
        "SetAlgebra",
        "StringProtocol",
    ];
    known.contains(&p) || p.starts_with("ExpressibleBy")
}

/// Checks that what the parameters must conform to is there.
fn constraints(cx: &Checker, items: &[Item], generics: &[GenericParam]) -> Result<()> {
    for (g, (p, span)) in generics.iter().flat_map(|g| g.constraints.iter().map(move |c| (g, c))) {
        if !cx.is_constraint(p) && !in_library(p) && !stdlib::is_library(*span) {
            return Err(Diagnostic::error(*span, cx.not_constraint(&g.name, p)));
        }
    }
    // `T: Base<Int>`
    for (g, r) in generics.iter().flat_map(|g| g.assoc_reqs.iter().map(move |r| (g, r))) {
        let AssocReq::Inherits(m, at, t) = r else { continue };
        let TypeRefKind::Generic(name, _) = &t.kind else { continue };
        let declared = items.iter().find_map(|i| match i {
            Item::Struct(s) if s.name == *name && !s.generics.is_empty() => Some(s.is_class),
            Item::Enum(e) if e.name == *name && !e.generics.is_empty() => Some(false),
            _ => None,
        });
        let message = match declared {
            Some(true) => continue,
            Some(false) => {
                let subject = if m.is_empty() { g.name.clone() } else { format!("{}.{m}", g.name) };
                let t = super::constraints::text(t);
                format!("type '{subject}' constrained to non-protocol, non-class type '{t}'")
            }
            None if in_library(name) => format!("'{name}<...>' is not supported as a constraint yet"),
            None if cx.user_types.contains(name) => format!("cannot specialize non-generic type '{name}'"),
            None => cx.not_constraint(&g.name, name),
        };
        return Err(Diagnostic::error(*at, message));
    }
    Ok(())
}

fn function(cx: &Checker, items: &[Item], f: &FuncDecl, outer: &[GenericParam], aliases: &HashSet<&str>) -> Result<()> {
    if stdlib::is_library(f.name_span) {
        return Ok(());
    }
    constraints(cx, items, &f.generics)?;
    // A parameter is found from the arguments or the result, or from what
    // others' associated types are the same as.
    let types: Vec<&TypeRef> = standins::signature(f);
    let same = f.generics.iter().flat_map(|g| &g.assoc_reqs).filter_map(|r| match r {
        AssocReq::Same(_, _, t) | AssocReq::Inherits(_, _, t) => Some(t),
        AssocReq::Conforms(..) => None,
    });
    let known: Vec<&TypeRef> = types.into_iter().chain(same).collect();
    for g in &f.generics {
        let equal = g.assoc_reqs.iter().any(|r| matches!(r, AssocReq::Same(..)));
        // (`some P` is a parameter of its own.)
        if !equal && !g.name.starts_with("some ") && !known.iter().any(|t| standins::mentions(t, &g.name)) {
            return Err(Diagnostic::error(
                g.span,
                format!("generic parameter '{}' is not used in function signature", g.name),
            ));
        }
    }
    // `T == Int` in the extension and `T == Bool` on the member.
    let mut equal: Vec<(&str, &TypeRef)> = Vec::new();
    for r in &f.requires {
        let RequirementKind::Same(t) = &r.kind else { continue };
        let concrete = |t: &TypeRef| matches!(&t.kind, TypeRefKind::Name(n) if !n.contains('.') && !outer.iter().any(|g| g.name == *n) && !aliases.contains(n.as_str()));
        if r.member.is_some() || !concrete(t) || !outer.iter().any(|g| g.name == r.name) {
            continue;
        }
        let text = |t: &TypeRef| super::constraints::text(t);
        if let Some((_, first)) = equal.iter().find(|(n, u)| *n == r.name && text(u) != text(t)) {
            let name = &r.name;
            return Err(Diagnostic::error(
                r.span,
                format!(
                    "no type for '{name}' can satisfy both '{name} == {}' and '{name} == {}'",
                    text(t),
                    text(first)
                ),
            ));
        }
        equal.push((&r.name, t));
    }
    Ok(())
}
