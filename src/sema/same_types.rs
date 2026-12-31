//! Checks what declarations say about associated types together: that no
//! type must be the same as two different ones (`A == Int` in a protocol
//! and `A == Bool` in one that inherits from it), that a type conforms to
//! what is asked of it, that no type contains itself, and that the
//! associated types named are there.
//!
//! What is known about a type parameter or associated type is kept under
//! its path (`T.Item.Element`). Paths that are the same type have one of
//! them as their representative.

use super::*;

/// Paths longer than this are not looked at: protocols can be recursive
/// (`associatedtype Next: P` in `P`).
const DEPTH: usize = 5;

#[derive(Default)]
struct Facts {
    equal: Vec<(String, String)>,
    concrete: Vec<(String, TypeRef)>,
    conforms: Vec<(String, String)>,
    /// The paths written in the declaration that is checked.
    named: Vec<(String, Span)>,
}

/// `path`, with what its parts are the same as in their place.
fn canon(same: &HashMap<String, String>, path: &str) -> String {
    let mut out = String::new();
    for part in path.split('.') {
        if !out.is_empty() {
            out.push('.');
        }
        out.push_str(part);
        while let Some(to) = same.get(&out) {
            out.clone_from(to);
        }
    }
    out
}

/// The names in `t`.
fn names(t: &TypeRef, out: &mut Vec<String>) {
    match &t.kind {
        TypeRefKind::Name(n) => out.push(n.clone()),
        TypeRefKind::Optional(a, _) | TypeRefKind::Array(a) | TypeRefKind::Member(a, _) => names(a, out),
        TypeRefKind::Dict(k, v) => [k, v].into_iter().for_each(|t| names(t, out)),
        TypeRefKind::Tuple(ts) => ts.iter().for_each(|(_, t)| names(t, out)),
        TypeRefKind::Func(ps, r, .., e) => ps.iter().chain([&**r]).chain(e.as_deref()).for_each(|t| names(t, out)),
        TypeRefKind::Generic(_, args) => args.iter().for_each(|t| names(t, out)),
        TypeRefKind::Existential(_, same) => constraints::same_types(same).for_each(|t| names(t, out)),
        TypeRefKind::Opaque(..) => {}
    }
}

fn has_generic(t: &TypeRef) -> bool {
    constraints::text(t).contains('<')
}

fn root(path: &str) -> &str {
    path.split('.').next().unwrap()
}

impl Facts {
    /// Notes that `path` conforms to `ps`, and what follows.
    fn conform(&mut self, path: &str, ps: &[(String, Span)]) {
        self.conforms.extend(ps.iter().map(|(p, _)| (path.to_string(), p.clone())));
    }

    /// Notes that `path` is `t`, where `is_path` tells type parameters from
    /// types.
    fn same(&mut self, path: &str, t: &TypeRef, is_path: &dyn Fn(&str) -> bool) {
        match &t.kind {
            TypeRefKind::Name(n) if is_path(root(n)) => self.equal.push((path.to_string(), n.clone())),
            _ => self.concrete.push((path.to_string(), t.clone())),
        }
    }

    /// The representatives of paths that are the same.
    fn representatives(&self) -> HashMap<String, String> {
        let mut same = HashMap::new();
        loop {
            let mut changed = false;
            for (a, b) in &self.equal {
                let (a, b) = (canon(&same, a), canon(&same, b));
                // (One that is a part of the other has no end.)
                if a == b || a.starts_with(&format!("{b}.")) || b.starts_with(&format!("{a}.")) {
                    continue;
                }
                let (a, b) = if (a.len(), &a) <= (b.len(), &b) { (a, b) } else { (b, a) };
                same.insert(b, a);
                changed = true;
            }
            if !changed {
                return same;
            }
        }
    }
}

impl Checker {
    /// The names of the associated types of `p`, those it inherits and its
    /// type aliases.
    pub(super) fn associated_names(&self, p: &str) -> Vec<String> {
        let mut out = Vec::new();
        for p in self.protocol_closure([p.to_string()]) {
            out.extend(self.protocols.get(&p).into_iter().flat_map(|d| d.assoc.iter().map(|a| a.name.clone())));
            out.extend(self.protocol_aliases.get(&p).into_iter().flatten().map(|a| a.0.clone()));
            let known: &[&str] = match p.as_str() {
                "Sequence" => &["Element", "Iterator"],
                "IteratorProtocol" => &["Element"],
                _ => &[],
            };
            out.extend(known.iter().map(|n| n.to_string()));
        }
        out
    }

    /// Checks the protocols of the program and the generic functions in
    /// `items`.
    pub(super) fn check_same_types(&mut self, items: &[Item]) -> Result<()> {
        let mut own: Vec<(String, Span)> = (self.protocols.values())
            .filter(|p| !stdlib::is_library(p.name_span) && p.name_span != Span::default())
            .map(|p| (p.name.clone(), p.name_span))
            .collect();
        own.sort_by_key(|p| p.1.start);
        for (p, span) in own {
            self.check_defaults(&p)?;
            let mut facts = Facts::default();
            facts.conform("Self", &[(p.clone(), span)]);
            let map = self.members_of(&p, "Self");
            let d = &self.protocols[&p];
            for r in &d.wheres {
                if let (true, RequirementKind::Same(t)) = (r.path() == "Self", &r.kind)
                    && !matches!(&t.kind, TypeRefKind::Name(n) if map.iter().any(|(m, _)| m == root(n)))
                {
                    let message = "same-type requirement makes generic parameter 'Self' non-generic";
                    return Err(Diagnostic::error(r.span, message));
                }
                facts.named.push((r.path(), r.span));
                if let RequirementKind::Same(t) | RequirementKind::Inherits(t) = &r.kind {
                    let mut all = Vec::new();
                    names(&standins::replaced(t, &map), &mut all);
                    facts.named.extend(all.into_iter().map(|n| (n, t.span)));
                }
            }
            self.check_facts(facts, &["Self"], span)?;
        }
        self.check_same_types_in(items)
    }

    pub(super) fn check_same_types_in(&mut self, items: &[Item]) -> Result<()> {
        for item in items {
            match item {
                Item::Func(f) => self.check_function(f, &[])?,
                Item::Struct(s) => {
                    for f in &s.methods {
                        self.check_function(f, &s.generics)?;
                    }
                }
                Item::Enum(e) => {
                    for f in &e.methods {
                        self.check_function(f, &e.generics)?;
                    }
                }
                _ => {}
            }
        }
        Ok(())
    }

    fn check_function(&mut self, f: &FuncDecl, outer: &[GenericParam]) -> Result<()> {
        let all = || outer.iter().chain(&f.generics);
        let says = all().any(|g| !g.assoc_reqs.is_empty() || g.constraints.len() > 1) || f.requires.len() > 1;
        if stdlib::is_library(f.name_span) || !says {
            return Ok(());
        }
        let roots: Vec<&str> = all().map(|g| g.name.as_str()).collect();
        let mut facts = Facts::default();
        let is_path = |n: &str| roots.contains(&n);
        let named_in = |facts: &mut Facts, path: String, at: Span, t: &TypeRef| {
            facts.named.push((path, at));
            let mut all = Vec::new();
            names(t, &mut all);
            facts.named.extend(all.into_iter().map(|n| (n, t.span)));
        };
        let told = |facts: &mut Facts, path: String, at: Span, t: &TypeRef| {
            facts.same(&path, t, &is_path);
            named_in(facts, path, at, t);
        };
        let path = |g: &str, m: &str| if m.is_empty() { g.to_string() } else { format!("{g}.{m}") };
        for g in all() {
            facts.conform(&g.name, &g.constraints);
            for r in &g.assoc_reqs {
                match r {
                    AssocReq::Conforms(m, at, ps) => {
                        facts.conform(&path(&g.name, m), ps);
                        facts.named.push((path(&g.name, m), *at));
                    }
                    AssocReq::Same(m, at, t) => told(&mut facts, path(&g.name, m), *at, t),
                    AssocReq::Inherits(m, at, t) => named_in(&mut facts, path(&g.name, m), *at, t),
                }
            }
        }
        for r in f.requires.iter().filter(|r| roots.contains(&r.name.as_str())) {
            match &r.kind {
                RequirementKind::Conforms(ps) => {
                    facts.conform(&r.path(), ps);
                    facts.named.push((r.path(), r.span));
                }
                RequirementKind::Same(t) => told(&mut facts, r.path(), r.span, t),
                RequirementKind::Inherits(t) => named_in(&mut facts, r.path(), r.span, t),
            }
        }
        self.check_facts(facts, &roots, f.name_span)
    }

    /// `Self` and the members of the protocol `p`, for the type `path`.
    fn members_of(&self, p: &str, path: &str) -> Vec<(String, TypeRef)> {
        let named = |n: String| TypeRef { kind: TypeRefKind::Name(n), span: Span::default() };
        let mut out = vec![("Self".to_string(), named(path.to_string()))];
        out.extend(self.associated_names(p).into_iter().map(|n| (n.clone(), named(format!("{path}.{n}")))));
        out
    }

    /// Adds what the protocol `p` says about its associated types to what is
    /// known about `path`, which conforms to it.
    fn expand(&self, facts: &mut Facts, path: &str, p: &str) {
        facts.conforms.extend(
            self.protocol_closure([p.to_string()]).into_iter().filter(|q| q != p).map(|q| (path.to_string(), q)),
        );
        let is_path = |n: &str| n == root(path);
        let Some(d) = self.protocols.get(p) else {
            if p == "Sequence" {
                let element = TypeRef { kind: TypeRefKind::Name(format!("{path}.Element")), span: Span::default() };
                facts.conforms.push((format!("{path}.Iterator"), "IteratorProtocol".into()));
                facts.same(&format!("{path}.Iterator.Element"), &element, &is_path);
            }
            return;
        };
        let map = self.members_of(p, path);
        let inside = |r: &str| match r.strip_prefix("Self") {
            Some(rest) => format!("{path}{rest}"),
            None => format!("{path}.{r}"),
        };
        for a in &d.assoc {
            facts.conform(&inside(&a.name), &a.constraints);
        }
        for r in &d.wheres {
            match &r.kind {
                RequirementKind::Conforms(ps) => facts.conform(&inside(&r.path()), ps),
                RequirementKind::Same(t) => facts.same(&inside(&r.path()), &standins::replaced(t, &map), &is_path),
                RequirementKind::Inherits(_) => {}
            }
        }
        for (n, t) in self.protocol_aliases.get(p).into_iter().flatten() {
            facts.same(&inside(n), &standins::replaced(t, &map), &is_path);
        }
    }

    fn check_facts(&mut self, mut facts: Facts, roots: &[&str], span: Span) -> Result<()> {
        // All that follows.
        let mut seen: HashSet<(String, String)> = HashSet::new();
        let mut same;
        loop {
            same = facts.representatives();
            let new: Vec<(String, String)> = (facts.conforms.iter())
                .map(|(path, p)| (canon(&same, path), p.clone()))
                .filter(|(path, p)| path.split('.').count() <= DEPTH && seen.insert((path.clone(), p.clone())))
                .collect();
            if new.is_empty() || seen.len() > 1000 {
                break;
            }
            for (path, p) in new {
                self.expand(&mut facts, &path, &p);
            }
            // `A == Box<B>`, whose parameter `T` is the associated type `T`.
            for i in 0..facts.concrete.len() {
                let (path, t) = facts.concrete[i].clone();
                let TypeRefKind::Generic(n, args) = &t.kind else { continue };
                let generics = match self.generic_types.get(n) {
                    Some(Item::Struct(s)) => &s.generics,
                    Some(Item::Enum(e)) => &e.generics,
                    _ => continue,
                };
                for (g, a) in generics.iter().zip(args) {
                    if let TypeRefKind::Name(a) = &a.kind
                        && roots.contains(&root(a))
                    {
                        let one = (format!("{path}.{}", g.name), a.clone());
                        if !facts.equal.contains(&one) {
                            facts.equal.push(one);
                        }
                    }
                }
            }
        }
        let mut protocols: HashMap<String, Vec<String>> = HashMap::new();
        for (path, p) in &facts.conforms {
            let all = protocols.entry(canon(&same, path)).or_default();
            if !all.contains(p) {
                all.push(p.clone());
            }
        }
        let mut concrete: Vec<(String, String, TypeRef)> = Vec::new();
        for (path, t) in &facts.concrete {
            let c = canon(&same, path);
            if !concrete.iter().any(|(d, _, u)| *d == c && constraints::text(t) == constraints::text(u)) {
                concrete.push((c, path.clone(), t.clone()));
            }
        }

        for (path, at) in &facts.named {
            let mut base = String::new();
            for part in path.split('.') {
                if base.is_empty() {
                    if !roots.contains(&part) {
                        break;
                    }
                    base = part.to_string();
                    continue;
                }
                let c = canon(&same, &base);
                let is = |p: &str| self.is_constraint(p) || ["AnyObject", "Sendable"].contains(&p);
                let known = protocols.get(&c).map_or(&[][..], |ps| ps);
                if concrete.iter().any(|(d, ..)| *d == c)
                    || !known.iter().all(|p| is(p))
                    || c.split('.').count() >= DEPTH
                {
                    break;
                }
                let library = match part {
                    "Element" => known.iter().any(|p| p == "Sequence" || p == "IteratorProtocol"),
                    "Iterator" => known.iter().any(|p| p == "Sequence"),
                    "Type" | "Magnitude" | "Stride" => true,
                    _ => false,
                };
                if !library && !known.iter().any(|p| self.associated_names(p).iter().any(|n| n == part)) {
                    return Err(Diagnostic::error(*at, format!("'{part}' is not a member type of type '{base}'")));
                }
                base = format!("{base}.{part}");
            }
        }

        let both = |path: &str, a: String, b: String| {
            Diagnostic::error(span, format!("no type for '{path}' can satisfy both '{path} {a}' and '{path} {b}'"))
        };
        let is_free = |t: &TypeRef| {
            let mut all = Vec::new();
            names(t, &mut all);
            !has_generic(t) && !all.iter().any(|n| roots.contains(&root(n)))
        };
        // No class inherits from two that are not related.
        for (path, _) in &facts.conforms {
            let known = protocols.get(&canon(&same, path)).into_iter().flatten();
            let classes: Vec<(&String, Type)> = known
                .filter(|p| self.user_classes.contains(*p))
                .filter_map(|p| Some((p, self.nominal_type(*self.struct_ids.get(p)?))))
                .collect();
            for (i, (a, t)) in classes.iter().enumerate() {
                if let Some((b, _)) =
                    classes[..i].iter().find(|(b, u)| !self.conforms_to(*t, b) && !self.conforms_to(*u, a))
                {
                    return Err(both(path, format!(": {a}"), format!(": {b}")));
                }
            }
        }
        for (i, (c, path, t)) in concrete.iter().enumerate() {
            let text = constraints::text(t);
            if self.is_endless(t, vec![c.clone()], &concrete, &same, roots) {
                return Err(Diagnostic::error(span, format!("same-type constraint '{path}' == '{text}' is recursive")));
            }
            if !is_free(t) {
                continue;
            }
            let Ok(found) = self.resolve_type(t) else { continue };
            for (d, _, u) in &concrete[..i] {
                if d != c || !is_free(u) {
                    continue;
                }
                if let Ok(other) = self.resolve_type(u)
                    && other != found
                {
                    return Err(both(path, format!("== {text}"), format!("== {}", constraints::text(u))));
                }
            }
            for p in protocols.get(c).into_iter().flatten() {
                let user = self.protocols.get(p).is_some_and(|d| !stdlib::is_library(d.name_span))
                    || self.user_classes.contains(p);
                if user && !self.conforms_to(found, p) {
                    return Err(both(path, format!("== {text}"), format!(": {p}")));
                }
            }
        }
        Ok(())
    }

    /// Whether `t`, which the last of the paths `inside` is, contains one of
    /// them, or never ends.
    fn is_endless(
        &self,
        t: &TypeRef,
        inside: Vec<String>,
        concrete: &[(String, String, TypeRef)],
        same: &HashMap<String, String>,
        roots: &[&str],
    ) -> bool {
        let mut all = Vec::new();
        names(t, &mut all);
        for n in all.iter().filter(|n| roots.contains(&root(n))) {
            let c = canon(same, n);
            if inside.iter().any(|p| c == *p || c.starts_with(&format!("{p}."))) || inside.len() > 3 {
                return true;
            }
            if let Some((_, _, u)) = concrete.iter().find(|(d, ..)| *d == c) {
                let mut inside = inside.clone();
                inside.push(c);
                if self.is_endless(u, inside, concrete, same, roots) {
                    return true;
                }
            }
        }
        false
    }

    /// `associatedtype A = B`, `associatedtype B = A`.
    fn check_defaults(&self, p: &str) -> Result<()> {
        let d = &self.protocols[p];
        let defaults: Vec<(&str, Span, &TypeRef, &str)> = (d.assoc.iter())
            .filter_map(|a| Some((a.name.as_str(), a.span, a.default.as_ref()?, "associated type")))
            .chain(
                (self.protocol_aliases.get(p).into_iter().flatten())
                    .map(|(n, t)| (n.as_str(), t.span, t, "type alias")),
            )
            .collect();
        for (name, span, t, what) in &defaults {
            let mut at = *t;
            for _ in 0..=defaults.len() {
                let mut all = Vec::new();
                names(at, &mut all);
                let mut all = all.iter().map(|n| n.strip_prefix("Self.").unwrap_or(n));
                let Some(next) = all.find_map(|n| defaults.iter().find(|d| d.0 == n)) else { break };
                if next.0 == *name {
                    return Err(Diagnostic::error(*span, format!("{what} '{name}' references itself")));
                }
                at = next.2;
            }
        }
        Ok(())
    }
}
