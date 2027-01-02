//! `Self` in the members of a class is the class of the object, which may be
//! a subclass. Members are compiled for one class, so a subclass gets copies
//! of the inherited members that mention `Self`, in which it is the
//! subclass. The same goes for static members when some class overrides a
//! `class` member, since those call each other through the class at hand.
//! What `super.m` calls is copied under a hidden name if it mentions `Self`.

use super::*;
use crate::modules::{MARK, Mentions, mentions, rename_func};

/// Copies of inherited members.
#[derive(Default)]
pub(super) struct Copied {
    /// The class that declares the copied member, by the class that has the
    /// copy and where the member is named.
    from: HashMap<(StructId, usize), StructId>,
    /// The members that work differently in a subclass.
    dependent: HashSet<usize>,
    /// The members with the type `Self`.
    pub(super) returns_self: HashSet<usize>,
}

impl Checker {
    /// Gives the class `id`, whose superclass has been here, copies of what
    /// it inherits.
    pub(super) fn copy_dynamic(&mut self, id: StructId, items: &mut [Item], item_of: &HashMap<StructId, usize>) {
        let Item::Struct(s) = &items[item_of[&id]] else { unreachable!() };
        if stdlib::is_library(s.name_span) || s.is_actor {
            return;
        }
        let depends = |m: &Mentions, f: &FuncDecl| m.makes || self.overrides_class_members && (m.names || is_static(f));
        let hidden = self.hide_supers(id, items, item_of);
        let Item::Struct(s) = &items[item_of[&id]] else { unreachable!() };
        let returns_self: Vec<usize> = s
            .methods
            .iter()
            .filter(|f| matches!(&f.ret, Some(t) if matches!(&t.kind, TypeRefKind::Name(n) if n == "Self")))
            .map(|f| f.name_span.start)
            .collect();
        let mut dependent = Vec::new();
        for f in s.methods.iter().filter(|f| !is_named(&f.name, FAILABLE)) {
            if depends(&mentions(f), f) {
                dependent.push(f.name_span.start);
            }
        }
        let mut copies = hidden;
        if let Some(pid) = self.struct_info(id).superclass
            && let Item::Struct(p) = &items[item_of[&pid]]
        {
            for f in &p.methods {
                if matches!(f.kind, FuncKind::Init | FuncKind::Deinit) || is_named(&f.name, FAILABLE) {
                    continue;
                }
                let m = mentions(f);
                let wanted = m.names || m.makes || self.overrides_class_members && is_static(f);
                if wanted && !s.methods.iter().any(|g| same(g, f) && !self.distinct(g, f)) {
                    let from = *self.copied.from.get(&(pid, f.name_span.start)).unwrap_or(&pid);
                    copies.push((from, f.clone()));
                }
            }
        }
        self.copied.dependent.extend(dependent);
        self.copied.returns_self.extend(returns_self);
        let Item::Struct(s) = &mut items[item_of[&id]] else { unreachable!() };
        for (from, f) in copies {
            self.copied.from.insert((id, f.name_span.start), from);
            s.methods.push(f);
        }
    }

    /// Where members of the class `id` call one of the superclass which
    /// depends on `Self`, lets them call a hidden copy in this class. Gives
    /// those copies, with their origin.
    fn hide_supers(
        &self,
        id: StructId,
        items: &mut [Item],
        item_of: &HashMap<StructId, usize>,
    ) -> Vec<(StructId, FuncDecl)> {
        let Item::Struct(s) = &items[item_of[&id]] else { unreachable!() };
        let mut chain = Vec::new();
        let mut next = self.struct_info(id).superclass;
        while let Some(p) = next {
            chain.push(p);
            next = self.struct_info(p).superclass;
        }
        let mut changed = Vec::new();
        let mut hidden: Vec<(StructId, FuncDecl)> = Vec::new();
        let mut names: HashMap<String, String> = HashMap::new();
        for (k, f) in s.methods.iter().enumerate() {
            let mut again = false;
            for name in mentions(f).of_super {
                let key = format!("super.{name}");
                if names.contains_key(&key) {
                    again = true;
                    continue;
                }
                let mut found: Vec<(StructId, FuncDecl)> = Vec::new();
                for &p in &chain {
                    let Some(&at) = item_of.get(&p) else { continue };
                    let Item::Struct(d) = &items[at] else { continue };
                    for g in d.methods.iter().filter(|g| g.name == name && g.name != "subscript") {
                        if !matches!(g.kind, FuncKind::Init | FuncKind::Deinit)
                            && !found.iter().any(|(_, h)| same(g, h) && !self.distinct(g, h))
                        {
                            let from = *self.copied.from.get(&(p, g.name_span.start)).unwrap_or(&p);
                            found.push((from, g.clone()));
                        }
                    }
                }
                if !found.iter().any(|(_, g)| self.copied.dependent.contains(&g.name_span.start)) {
                    continue;
                }
                let new = format!("{name}{MARK}s{}", chain.len());
                for (_, g) in &mut found {
                    g.name.clone_from(&new);
                    g.is_override = false;
                }
                names.insert(key, new);
                hidden.extend(found);
                again = true;
            }
            if again {
                let mut f = f.clone();
                rename_func(&mut f, &names);
                changed.push((k, f));
            }
        }
        let Item::Struct(s) = &mut items[item_of[&id]] else { unreachable!() };
        for (k, f) in changed {
            s.methods[k] = f;
        }
        hidden
    }

    /// Whether the member named at `at` of `id` is a copy.
    pub(super) fn is_copied(&self, id: StructId, at: Span) -> bool {
        self.copied.from.contains_key(&(id, at.start))
    }

    /// The class whose member is being checked, in the source.
    pub(super) fn written_in(&self, id: StructId) -> StructId {
        self.current.and_then(|at| self.copied.from.get(&(id, at))).copied().unwrap_or(id)
    }

    /// Whether `Self` in the class `id` may be a subclass.
    pub(super) fn is_open_class(&self, id: StructId) -> bool {
        let info = self.struct_info(id);
        let template = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
        info.is_class && !info.is_actor && !self.final_classes.contains(template)
    }

    /// Checks that all subclasses have the initializer `sig` of a class,
    /// which `Self(...)` calls, or `T(...)` where `T: SomeClass`.
    pub(super) fn check_dynamic_init(&self, id: StructId, sig: &FuncSig, at: Span) -> Result<()> {
        if stdlib::is_library(sig.decl) || self.required_inits.contains(&(sig.decl.start, sig.labels.clone())) {
            return Ok(());
        }
        // (What a protocol asks for, all have.)
        let of_protocol = |d: &ProtocolDecl| d.funcs.iter().any(|f| f.name_span == sig.decl);
        let mut name = "Self";
        if standins::is_stand_in(&self.struct_info(id).name) {
            if self.protocols.values().any(of_protocol) {
                return Ok(());
            }
            name = self.struct_info(id).name.split(crate::modules::MARK).next().unwrap();
        }
        let message = format!(
            "constructing an object of class type '{name}' with a metatype value must use a 'required' initializer"
        );
        Err(Diagnostic::error(at, message))
    }

    /// Refuses to call the superclass's member declared at `decl`, which
    /// would work with the wrong class.
    pub(super) fn check_super_member(&self, name: &str, decl: Span, span: Span) -> Result<()> {
        if !self.copied.dependent.contains(&decl.start) {
            return Ok(());
        }
        let message = format!("calling '{name}' of the superclass, which depends on 'Self', is not supported yet");
        Err(Diagnostic::error(span, message))
    }
}

/// Whether `a` in a subclass takes the place of `b`.
fn same(a: &FuncDecl, b: &FuncDecl) -> bool {
    member_key(a.kind, &a.name) == member_key(b.kind, &b.name) && param_labels(a) == param_labels(b)
}

/// Whether the generic methods ask the same of their type arguments.
pub(super) fn same_constraints(a: &FuncDecl, b: &FuncDecl) -> bool {
    let names = |f: &FuncDecl| -> Vec<Vec<String>> {
        let sorted = |g: &GenericParam| {
            let mut all: Vec<String> = g.constraints.iter().map(|(n, _)| n.clone()).collect();
            all.sort();
            all
        };
        f.generics.iter().map(sorted).collect()
    };
    names(a) == names(b)
}

fn is_static(f: &FuncDecl) -> bool {
    matches!(f.kind, FuncKind::Static | FuncKind::StaticGetter)
}

/// Whether a class in `items` overrides a member of the class itself.
pub(super) fn overrides_class_members(items: &[Item]) -> bool {
    items
        .iter()
        .any(|i| matches!(i, Item::Struct(s) if s.is_class && s.methods.iter().any(|m| m.is_override && is_static(m))))
}

/// Checks where the members of classes say `Self`: only the type of a
/// property that can't be set or of a result, or an optional of it.
pub(super) fn check_types(items: &[Item]) -> Result<()> {
    let classes: HashSet<&str> = items
        .iter()
        .filter_map(|i| if let Item::Struct(s) = i { s.is_class.then_some(&*s.name) } else { None })
        .collect();
    let mut first: Option<Diagnostic> = None;
    let mut report = |at: Span, message: String| {
        if first.as_ref().is_none_or(|d| d.span.start > at.start) {
            first = Some(Diagnostic::error(at, message));
        }
    };
    for item in items {
        let (name, fields, methods, statics) = match item {
            Item::Struct(s) if s.is_class && !stdlib::is_library(s.name_span) => {
                (&s.name, &s.fields, &s.methods, &s.statics)
            }
            Item::Extension(e) if classes.contains(&*e.target) => (&e.target, &e.fields, &e.methods, &e.statics),
            _ => continue,
        };
        // (Stand-ins for what conforms to a protocol.)
        if super::standins::is_stand_in(name) {
            continue;
        }
        let stored = fields.iter().map(|f| (&f.ty, f.name_span)).chain(statics.iter().map(|s| (&s.ty, s.name_span)));
        for (t, at) in stored {
            if t.as_ref().is_some_and(|t| self_in(t, false).is_some()) {
                report(at, "stored property cannot have covariant 'Self' type".into());
            }
        }
        for f in methods {
            if let Some(t) = &f.ret
                && !stdlib::is_library(f.name_span)
                && self_in(t, false).is_some()
            {
                let result = if let TypeRefKind::Optional(inner, _) = &t.kind { &**inner } else { t };
                let is_property = matches!(f.kind, FuncKind::Getter | FuncKind::StaticGetter);
                let is_subscript = f.name == "subscript";
                let (of, what) = match (is_subscript, is_property) {
                    (true, _) => ("subscript element type", "subscript"),
                    (_, true) => ("property type", "property"),
                    _ => ("method result type", ""),
                };
                let setter = |g: &FuncDecl| {
                    g.kind == FuncKind::Setter && g.name == f.name
                        || is_subscript && g.name == crate::parser::SUBSCRIPT_SETTER
                };
                if !is_self(result) {
                    let message = format!("covariant 'Self' or 'Self?' can only appear at the top level of {of}");
                    report(f.name_span, message);
                } else if !what.is_empty() && methods.iter().any(setter) {
                    report(f.name_span, format!("mutable {what} cannot have covariant 'Self' type"));
                }
            }
            if f.kind == FuncKind::Setter || f.name == crate::parser::SUBSCRIPT_SETTER {
                continue;
            }
            for p in &f.params {
                if let Some(at) = self_in(&p.ty, true) {
                    let class = name.rsplit('.').next().unwrap_or(name);
                    report(
                        at,
                        format!(
                            "covariant 'Self' or 'Self?' can only appear as the type of a property, subscript or \
                             method result; did you mean '{class}'?"
                        ),
                    );
                }
            }
        }
    }
    first.map_or(Ok(()), Err)
}

fn is_self(t: &TypeRef) -> bool {
    matches!(&t.kind, TypeRefKind::Name(n) if n == "Self")
}

/// Where `t` says `Self`; for a parameter, not as the result of a function.
fn self_in(t: &TypeRef, parameter: bool) -> Option<Span> {
    let one = |t: &TypeRef| self_in(t, parameter);
    match &t.kind {
        TypeRefKind::Name(_) => is_self(t).then_some(t.span),
        TypeRefKind::Optional(x, _) | TypeRefKind::Array(x) | TypeRefKind::Member(x, _) => one(x),
        TypeRefKind::Dict(k, v) => one(k).or_else(|| one(v)),
        TypeRefKind::Tuple(all) => all.iter().find_map(|(_, x)| one(x)),
        TypeRefKind::Generic(_, all) => all.iter().find_map(one),
        TypeRefKind::Func(ps, r, ..) => ps.iter().find_map(one).or_else(|| if parameter { None } else { one(r) }),
        TypeRefKind::Opaque(..) | TypeRefKind::Existential(..) => None,
    }
}
