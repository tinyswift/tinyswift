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
    for item in &program.items {
        match item {
            Item::Func(f) => function(cx, f, &[], &aliases)?,
            Item::Struct(s) => {
                owner(cx, &s.name, s.name_span, &s.generics, &s.statics)?;
                s.methods.iter().try_for_each(|f| function(cx, f, &s.generics, &aliases))?;
            }
            Item::Enum(e) => {
                owner(cx, &e.name, e.name_span, &e.generics, &e.statics)?;
                e.methods.iter().try_for_each(|f| function(cx, f, &e.generics, &aliases))?;
            }
            _ => {}
        }
    }
    Ok(())
}

fn owner(cx: &Checker, name: &str, at: Span, generics: &[GenericParam], statics: &[StaticDecl]) -> Result<()> {
    if let Some((outer, inner)) = name.rsplit_once('.')
        && !name.contains(crate::modules::MARK)
        && cx.protocols.contains_key(outer)
    {
        return Err(Diagnostic::error(
            at,
            format!("type '{inner}' cannot be nested in protocol extension of '{outer}'"),
        ));
    }
    constraints(cx, generics)?;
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
fn constraints(cx: &Checker, generics: &[GenericParam]) -> Result<()> {
    for (p, span) in generics.iter().flat_map(|g| &g.constraints) {
        if !cx.is_constraint(p) && !cx.user_types.contains(p) && !in_library(p) && !stdlib::is_library(*span) {
            return Err(Diagnostic::error(*span, format!("cannot find type '{p}' in scope")));
        }
    }
    Ok(())
}

fn function(cx: &Checker, f: &FuncDecl, outer: &[GenericParam], aliases: &HashSet<&str>) -> Result<()> {
    if stdlib::is_library(f.name_span) {
        return Ok(());
    }
    constraints(cx, &f.generics)?;
    // A parameter is found from the arguments or the result, or from what
    // others' associated types are the same as.
    let types: Vec<&TypeRef> = standins::signature(f);
    let same = f.generics.iter().flat_map(|g| &g.assoc_reqs).filter_map(|r| match r {
        AssocReq::Same(_, _, t) => Some(t),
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
