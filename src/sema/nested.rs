//! Types nested in generic types. `struct List<T> { struct Node { ... } }`
//! has a `Node` for each `T`, so an instance of `List` comes with instances
//! of the types nested in it, named `List<Int>.Node`. The declarations of
//! those are templates with the parameters of the type around them.

use super::*;

/// Gives the types nested in generic types the parameters of those.
pub(super) fn inherit_generics(program: &mut Program) -> Result<()> {
    let mut generics: HashMap<String, Vec<GenericParam>> = HashMap::new();
    for item in &program.items {
        let (name, own) = match item {
            Item::Struct(s) => (&s.name, &s.generics),
            Item::Enum(e) => (&e.name, &e.generics),
            _ => continue,
        };
        if !own.is_empty() {
            generics.insert(name.clone(), own.clone());
        }
    }
    let builtin = |n: &str| matches!(n, "Array" | "Dictionary" | "Optional" | "Set");
    loop {
        let mut changed = false;
        for item in &mut program.items {
            let (name, span, own) = match item {
                Item::Struct(s) => (&s.name, s.name_span, &mut s.generics),
                Item::Enum(e) => (&e.name, e.name_span, &mut e.generics),
                _ => continue,
            };
            // (Not a stand-in for an associated type, which has a mark.)
            let Some((outer, _)) = name.rsplit_once('.').filter(|n| !n.1.contains(crate::modules::MARK)) else {
                continue;
            };
            if builtin(outer) && !generics.contains_key(outer) {
                let message = format!("types nested in '{outer}' are not supported yet");
                return Err(Diagnostic::error(span, message));
            }
            let Some(outer) = generics.get(outer) else { continue };
            if own.is_empty() {
                *own = outer.clone();
                generics.insert(name.clone(), own.clone());
                changed = true;
            } else if own.iter().map(|g| g.span).ne(outer.iter().map(|g| g.span)) {
                let message = "generic types nested in generic types are not supported yet";
                return Err(Diagnostic::error(span, message));
            }
        }
        if !changed {
            return Ok(());
        }
    }
}

/// An instance of a generic type, or of a type nested in it.
pub(super) struct Instance {
    pub id: StructId,
    /// The name of the declaration, and that of the instance.
    pub template: String,
    pub name: String,
    pub item: Item,
}

impl Checker {
    /// The generic type around the declaration `name`, and the rest of the
    /// name.
    pub(super) fn generic_parent<'a>(&self, name: &'a str) -> Option<(&'a str, &'a str)> {
        name.rsplit_once('.').filter(|(outer, _)| self.generic_types.contains_key(*outer))
    }

    /// The declarations nested directly in the generic type `name`.
    pub(super) fn nested_templates(&self, name: &str) -> Vec<(String, Item)> {
        let mut all: Vec<(String, Item)> = self
            .generic_types
            .iter()
            .filter(|(n, _)| n.rsplit_once('.').is_some_and(|(outer, _)| outer == name))
            .map(|(n, item)| (n.clone(), item.clone()))
            .collect();
        all.sort_by(|a, b| a.0.cmp(&b.0));
        all
    }

    /// What the names of the types in `made`, an instance and those nested
    /// in it, mean inside the `index`th.
    pub(super) fn nested_names(&self, made: &[Instance], index: usize) -> HashMap<String, Type> {
        let mut names = HashMap::new();
        for m in made {
            let t = self.nominal_type(m.id);
            names.insert(m.template.clone(), t);
            // (Those further in come later.)
            let (outer, short) = m.template.rsplit_once('.').unwrap_or(("", &m.template));
            let inside = &made[index].template;
            let sees = inside == outer || inside.strip_prefix(outer).is_some_and(|rest| rest.starts_with('.'));
            if sees || m.id == made[0].id {
                names.insert(short.to_string(), t);
            }
        }
        names
    }
}

/// The name and the arguments of the generic type that `t` names, which may
/// be one nested in another: `List.Node` and `T` for `List<T>.Node`.
pub(super) fn generic_name(t: &TypeRef) -> Option<(String, &[TypeRef])> {
    match &t.kind {
        TypeRefKind::Generic(n, args) => Some((n.clone(), args)),
        TypeRefKind::Member(outer, m) => generic_name(outer).map(|(n, args)| (format!("{n}.{m}"), args)),
        _ => None,
    }
}
