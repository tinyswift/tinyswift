//! Types nested in generic types. `struct List<T> { struct Node { ... } }`
//! has a `Node` for each `T`, so an instance of `List` comes with instances
//! of the types nested in it, named `List<Int>.Node`. The declarations of
//! those are templates with the parameters of the type around them.
//!
//! A generic one has those before its own: `List<Int>.Pair<Bool>` is the
//! instance of `List.Pair` for `Int` and `Bool`, made when it is used. The
//! parser writes it so (`TypeMacro::nested`).

use super::*;

/// Gives the types nested in generic types the parameters of those: `all` of
/// them, or those with parameters of their own.
pub(super) fn inherit_generics(program: &mut Program, all: bool) -> Result<()> {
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
    let dots = |i: &usize| match &program.items[*i] {
        Item::Struct(s) => s.name.matches('.').count(),
        Item::Enum(e) => e.name.matches('.').count(),
        _ => 0,
    };
    // Those around others first.
    let mut order: Vec<usize> = (0..program.items.len()).collect();
    order.sort_by_key(dots);
    for i in order {
        let (name, span, own) = match &mut program.items[i] {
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
        if own.is_empty() && !all {
            // (Those in it need them.)
            generics.insert(name.clone(), outer.clone());
            continue;
        }
        if own.len() < outer.len() || own.iter().zip(outer).any(|(a, b)| a.span != b.span) {
            own.splice(0..0, outer.iter().cloned());
        }
        generics.insert(name.clone(), own.clone());
    }
    Ok(())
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
        name.rsplit_once('.').filter(|(outer, _)| self.generic_types.contains_key(*outer) && !self.is_root(name))
    }

    /// How many type parameters `name` has, with those of the types around
    /// it.
    pub(super) fn parameter_count(&self, name: &str) -> usize {
        match self.generic_types.get(name) {
            Some(Item::Struct(s)) => s.generics.len(),
            Some(Item::Enum(e)) => e.generics.len(),
            _ => 0,
        }
    }

    /// Whether the generic type `name` has parameters of its own.
    fn is_root(&self, name: &str) -> bool {
        name.rsplit_once('.').is_none_or(|(o, _)| self.parameter_count(name) > self.parameter_count(o))
    }

    /// The generic type around the generic type `name`, which has parameters
    /// of its own, and the number of its parameters.
    pub(super) fn generic_around<'a>(&self, name: &'a str) -> Option<(&'a str, usize)> {
        let (outer, _) = name.rsplit_once('.').filter(|(o, _)| self.generic_types.contains_key(*o))?;
        self.is_root(name).then(|| (outer, self.parameter_count(outer)))
    }

    /// The generic type `name` with parameters of its own in that of which
    /// `id` is an instance.
    pub(super) fn generic_inside(&self, id: StructId, name: &str) -> Option<String> {
        let (outer, _) = self.instance_args.get(&id)?;
        Some(format!("{outer}.{name}")).filter(|n| self.generic_around(n).is_some())
    }

    /// The declarations nested directly in the generic type `name`.
    pub(super) fn nested_templates(&self, name: &str) -> Vec<(String, Item)> {
        let mut all: Vec<(String, Item)> = self
            .generic_types
            .iter()
            .filter(|(n, _)| n.rsplit_once('.').is_some_and(|(outer, _)| outer == name) && !self.is_root(n))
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

/// `A<B.C>` for `A<B.C>.D<E.F>`.
pub(super) fn name_around(name: &str) -> Option<&str> {
    let mut depth = 0;
    for (i, c) in name.char_indices().rev() {
        match c {
            // (`->`)
            '>' if !name[..i].ends_with('-') => depth += 1,
            ')' | ']' => depth += 1,
            '<' | '(' | '[' => depth -= 1,
            '.' if depth == 0 => return Some(&name[..i]),
            _ => {}
        }
    }
    None
}

/// The name and the arguments of the generic type that `t` names, which may
/// be one nested in another: `List.Node` and `T` for `List<T>.Node`.
pub(crate) fn generic_name(t: &TypeRef) -> Option<(String, &[TypeRef])> {
    match &t.kind {
        TypeRefKind::Generic(n, args) => Some((n.clone(), args)),
        TypeRefKind::Member(outer, m) => generic_name(outer).map(|(n, args)| (format!("{n}.{m}"), args)),
        _ => None,
    }
}
