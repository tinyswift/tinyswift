//! Members that cannot see each other may have one name: two files'
//! `private func helper()` in extensions of a type, a class's `private var
//! cache` and its subclass's own, or a program's addition to a dependency's
//! type that happens to be called like an internal member there. In Swift
//! these are different members, so before extensions are merged into their
//! types this gives all but one of them names of their own (`separate`);
//! uses are then given the name of the one they mean (`member_name`).
//! Initializers and subscripts are members called `init` and `subscript`.

use super::access::Access;
use super::*;
use crate::modules::{MARK, PRIVATE};

/// A member that shares its name with one it cannot see.
#[derive(Debug)]
pub(super) struct Named {
    /// What it is called now.
    pub(super) real: String,
    pub(super) at: usize,
    /// A method's argument labels, and which can be left out.
    params: Option<Vec<(Option<String>, bool)>>,
}

/// The members in question, by type (or protocol), whether they are static,
/// and name.
pub(super) type Names = HashMap<(String, bool, String), Vec<Named>>;

/// A member's name and, for a method, its argument labels: no type can
/// have two that see each other.
type Key = (String, bool, Option<Vec<Option<String>>>);

struct Member {
    ty: String,
    at: usize,
    is_override: bool,
    /// Whether its name says more than its uses do: it implements a
    /// protocol, or is a struct's stored property.
    fixed: bool,
    params: Option<Vec<(Option<String>, bool)>>,
    group: usize,
}

/// The kind of member that a use of `name` is (a call, if `called`).
fn member_kind(name: &str, is_static: bool, called: bool) -> FuncKind {
    match (is_static, called && name != "subscript") {
        (false, true) if name == "init" => FuncKind::Init,
        (false, true) => FuncKind::Normal,
        (true, true) => FuncKind::Static,
        (false, false) => FuncKind::Getter,
        (true, false) => FuncKind::StaticGetter,
    }
}

fn is_static(kind: FuncKind) -> bool {
    matches!(kind, FuncKind::Static | FuncKind::StaticGetter)
}

/// The key of a method or accessor that can have another name.
fn key(f: &FuncDecl) -> Option<Key> {
    if !f.name.starts_with(|c: char| c.is_alphabetic() || c == '_' || c == '$') {
        return None;
    }
    let labels = match f.kind {
        FuncKind::Normal | FuncKind::Static | FuncKind::Init => Some(param_labels(f)),
        FuncKind::Getter | FuncKind::StaticGetter | FuncKind::Setter if f.name == "subscript" => {
            let mut labels = param_labels(f);
            if f.kind == FuncKind::Setter {
                // Not the new value's.
                labels.pop();
            }
            Some(labels)
        }
        FuncKind::Getter | FuncKind::StaticGetter | FuncKind::Setter => None,
        _ => return None,
    };
    Some((f.name.clone(), is_static(f.kind), labels))
}

type Parts<'a> = (&'a str, &'a mut Vec<FuncDecl>, &'a mut [FieldDecl], &'a mut Vec<StaticDecl>);

fn parts(item: &mut Item) -> Option<Parts<'_>> {
    match item {
        Item::Struct(s) => Some((&s.name, &mut s.methods, &mut s.fields, &mut s.statics)),
        Item::Enum(e) if e.name != FILE_GLOBALS => Some((&e.name, &mut e.methods, &mut [], &mut e.statics)),
        _ => None,
    }
}

impl Checker {
    /// Renames the members of `program` and `extensions` that share a name
    /// but cannot see each other.
    pub(super) fn separate(&mut self, program: &mut Program, extensions: &mut [ExtensionDecl]) {
        if !self.access.checks() {
            return;
        }
        // What each type inherits members from: superclasses, nearest
        // first, then protocols.
        let mut supers: HashMap<String, (Option<String>, Vec<String>)> = HashMap::new();
        let mut classes: HashSet<String> = HashSet::new();
        for item in &program.items {
            let (name, superclass, conforms) = match item {
                Item::Struct(s) => (&s.name, s.superclass.as_ref().map(|(n, _)| n.clone()), &s.conforms),
                Item::Enum(e) => (&e.name, None, &e.conforms),
                _ => continue,
            };
            if matches!(item, Item::Struct(s) if s.is_class) {
                classes.insert(name.clone());
            }
            supers.insert(name.clone(), (superclass, conforms.iter().map(|(p, _)| p.clone()).collect()));
        }
        for p in self.protocols.values() {
            supers.insert(p.name.clone(), (None, vec![p.name.clone()]));
        }
        for e in extensions.iter() {
            if let Some(s) = supers.get_mut(&e.target) {
                s.1.extend(e.conforms.iter().map(|(p, _)| p.clone()));
            }
        }
        let ancestors: HashMap<&String, Vec<String>> = supers
            .keys()
            .map(|name| {
                let (mut line, mut protocols, mut next) = (Vec::new(), Vec::new(), Some(name));
                while let Some(n) = next.filter(|n| !line.contains(*n)) {
                    let Some((parent, conforms)) = supers.get(n) else { break };
                    line.push(n.clone());
                    protocols.extend(conforms.iter().cloned());
                    next = parent.as_ref();
                }
                line.extend(self.protocol_closure(protocols).into_iter().filter(|p| p != name));
                (name, line)
            })
            .collect();

        let mut found: HashMap<Key, Vec<Member>> = HashMap::new();
        let mut add = |ty: &str, key: Key, at: usize, is_override: bool, fixed: bool, f: Option<&FuncDecl>| {
            let Some(line) = ancestors.get(&ty.to_string()).filter(|_| self.access.is_user(at)) else { return };
            let all = found.entry(key.clone()).or_default();
            // A computed property's getter and setter.
            if all.iter().any(|m| m.at == at) {
                return;
            }
            let labels = key.2.as_deref().unwrap_or_default();
            let kind = member_kind(&key.0, key.1, key.2.is_some());
            let fixed = fixed || line.iter().any(|p| self.requires(p, kind, &key.0, labels));
            let params = f.map(|f| f.params.iter().map(|p| (p.label.clone(), p.default.is_some() || p.variadic)));
            let params = params.filter(|_| key.2.is_some()).map(|all| all.take(labels.len()).collect());
            all.push(Member { ty: ty.to_string(), at, is_override, fixed, params, group: all.len() });
        };
        let mut look = |(ty, methods, fields, statics): Parts| {
            for f in fields.iter() {
                add(ty, (f.name.clone(), false, None), f.span.start, false, !classes.contains(ty), None);
            }
            for s in statics.iter() {
                add(ty, (s.name.clone(), true, None), s.name_span.start, false, false, None);
            }
            for m in methods.iter() {
                if let Some(k) = key(m) {
                    add(ty, k, m.name_span.start, m.is_override, false, Some(m));
                }
            }
        };
        program.items.iter_mut().filter_map(parts).for_each(&mut look);
        for e in extensions.iter_mut() {
            look((&e.target, &mut e.methods, &mut e.fields, &mut e.statics));
        }

        // The new names, by where the members are declared.
        let mut renamed: HashMap<(usize, bool), String> = HashMap::new();
        let mut names = Names::new();
        let mut keys: Vec<_> = found.into_iter().filter(|(_, all)| all.len() > 1).collect();
        keys.sort_by_key(|(_, all)| all[0].at);
        for ((name, is_static, _), mut all) in keys {
            let a = &self.access;
            // An override goes by the name of what it overrides.
            for i in 0..all.len() {
                let m = &all[i];
                if !m.is_override {
                    continue;
                }
                let line = ancestors[&m.ty].iter().skip(1);
                let parent = line.filter_map(|t| all.iter().find(|p| p.ty == *t && a.sees(m.at, p.at, &p.ty))).next();
                if let Some(to) = parent.map(|p| p.group) {
                    let from = m.group;
                    all.iter_mut().filter(|x| x.group == from).for_each(|x| x.group = to);
                }
            }
            // Of a type's own members none may see the other; an inherited
            // one only must not be seen by the type's.
            let hidden = |x: &Member, y: &Member| ancestors[&x.ty].contains(&y.ty) && !a.sees(x.at, y.at, &y.ty);
            let clash = |x: &Member, y: &Member| match x.ty == y.ty {
                true => hidden(x, y) && hidden(y, x),
                false => hidden(x, y) || hidden(y, x),
            };
            let mut groups: Vec<Vec<&Member>> = (0..all.len())
                .map(|g| all.iter().filter(|m| m.group == g).collect())
                .filter(|g: &Vec<_>| !g.is_empty())
                .collect();
            // The most visible one keeps its name.
            groups.sort_by_key(|g| {
                let fixed = g.iter().any(|m| m.fixed);
                (!fixed, std::cmp::Reverse(g.iter().map(|m| a.level(m.at)).max()), g[0].at)
            });
            let mut kept: Vec<Vec<&Member>> = Vec::new();
            let mut any = false;
            for g in groups {
                let clashes = kept.iter().flatten().any(|x| g.iter().any(|y| clash(x, y)));
                if clashes && !g.iter().any(|m| m.fixed) {
                    any = true;
                    let real = format!("{name}{MARK}{PRIVATE}{}", g[0].at);
                    renamed.extend(g.iter().map(|m| ((m.at, is_static), real.clone())));
                } else {
                    kept.push(g);
                }
            }
            if any {
                for m in all {
                    let real = renamed.get(&(m.at, is_static)).unwrap_or(&name).clone();
                    let named = Named { real, at: m.at, params: m.params };
                    names.entry((m.ty, is_static, name.clone())).or_default().push(named);
                }
            }
        }
        if renamed.is_empty() {
            return;
        }
        let mut rename = |(_, methods, fields, statics): Parts| {
            let give = |name: &mut String, at: usize, is_static: bool| {
                // (What the compiler wrote for a property is next to it.)
                if let Some(real) = renamed.get(&(at, is_static))
                    && real.split(MARK).next() == Some(name)
                {
                    name.clone_from(real);
                }
            };
            fields.iter_mut().for_each(|f| give(&mut f.name, f.span.start, false));
            statics.iter_mut().for_each(|s| give(&mut s.name, s.name_span.start, true));
            for m in methods.iter_mut().filter(|m| key(m).is_some()) {
                give(&mut m.name, m.name_span.start, is_static(m.kind));
            }
        };
        program.items.iter_mut().filter_map(parts).for_each(&mut rename);
        for e in extensions {
            rename((&e.target, &mut e.methods, &mut e.fields, &mut e.statics));
        }
        self.access.add_renamed(&names);
        self.names = names;
    }

    /// What the member `name` of type `id` that code at `at` means is
    /// called, if not `name`. `labels` are a call's argument labels.
    pub(super) fn member_name(
        &self,
        id: StructId,
        is_static: bool,
        name: &str,
        labels: Option<&[Option<String>]>,
        at: usize,
    ) -> Option<String> {
        if self.names.is_empty() || !self.access.is_user(at) {
            return None;
        }
        self.seen_name(id, is_static, name, labels, at).or_else(|| {
            // None that it can use, nor another of that name: the nearest,
            // which `access::check` reports.
            let key = member_key(member_kind(name, is_static, labels.is_some()), name);
            if self.methods.contains_key(&(id, key, labels.unwrap_or_default().to_vec()))
                || self.struct_info(id).field(name).is_some()
                || self.statics.contains_key(&(id, name.to_string()))
            {
                return None;
            }
            let line = self.inherits_from(id, name);
            let all = line.into_iter().find_map(|t| self.names.get(&(t.clone(), is_static, name.to_string())))?;
            let same = |n: &&Named| match (&n.params, labels) {
                (Some(p), Some(labels)) => p.iter().map(|(l, _)| l).eq(labels),
                (params, _) => params.is_none(),
            };
            let hidden = all.iter().all(|n| n.real != name);
            all.iter().filter(|_| hidden).find(same).map(|n| n.real.clone())
        })
    }

    /// The types and protocols whose members named `name` type `id` has,
    /// nearest first.
    fn inherits_from(&self, id: StructId, name: &str) -> Vec<&String> {
        let mut line = Vec::new();
        let mut protocols = Vec::new();
        let mut next = Some(id);
        while let Some(id) = next {
            let info = self.struct_info(id);
            line.push(info.type_args.as_ref().map_or(&info.name, |(n, _)| n));
            protocols.extend(self.conformances.get(&id).into_iter().flatten());
            // A subclass has initializers of its own (`init_name`).
            next = info.superclass.filter(|_| name != "init");
        }
        line.extend(protocols);
        line
    }

    /// `member_name`, if code at `at` can use one of the members in
    /// question.
    fn seen_name(
        &self,
        id: StructId,
        is_static: bool,
        name: &str,
        labels: Option<&[Option<String>]>,
        at: usize,
    ) -> Option<String> {
        if self.names.is_empty() || !self.access.is_user(at) {
            return None;
        }
        let seen: Vec<&Named> = self
            .inherits_from(id, name)
            .into_iter()
            .filter_map(|t| Some((t, self.names.get(&(t.clone(), is_static, name.to_string()))?)))
            .flat_map(|(t, all)| all.iter().filter(move |n| self.access.sees(at, n.at, t)))
            .collect();
        let property = || seen.iter().find(|n| n.params.is_none());
        let found = match labels {
            None => property().or(seen.first()),
            Some(labels) => {
                let exact = |n: &&&Named| n.params.as_ref().is_some_and(|p| p.iter().map(|(l, _)| l).eq(labels.iter()));
                let kind = member_kind(name, is_static, true);
                let plain = || self.methods.contains_key(&(id, member_key(kind, name), labels.to_vec()));
                match seen.iter().find(exact) {
                    Some(n) => Some(n),
                    None if plain() => None,
                    None => seen.iter().find(|n| n.params.as_ref().is_some_and(|p| fits(p, labels))).or_else(property),
                }
            }
        }?;
        (found.real != name).then(|| found.real.clone())
    }

    /// What the initializer of `id` with these argument labels that code at
    /// `at` means is called.
    pub(super) fn init_name(&self, id: StructId, labels: &[Option<String>], at: usize) -> String {
        let seen = self.seen_name(id, false, "init", Some(labels), at);
        seen.or_else(|| {
            let of = |(t, k, l): &&MethodKey| *t == id && l == labels && is_named(k, "init");
            // Without a mark first.
            self.methods.keys().filter(of).map(|(_, k, _)| k).min().cloned()
        })
        .unwrap_or_else(|| "init".to_string())
    }

    /// The same for a name used by itself, for a member of the type around
    /// it.
    pub(super) fn implicit_member_name(
        &self,
        name: &str,
        labels: Option<&[Option<String>]>,
        at: usize,
    ) -> Option<String> {
        if self.names.is_empty()
            || self.scopes[1..].iter().any(|s| s.contains_key(name))
            || !self.local_funcs(name).is_empty()
        {
            return None;
        }
        let instance = self.self_ctx.and_then(|(id, _)| self.seen_name(id, false, name, labels, at));
        instance.or_else(|| self.seen_name(self.static_ctx?, true, name, labels, at))
    }
}

/// Whether arguments with these labels can be all that a call gives for the
/// parameters. (A trailing closure has no label.)
fn fits(params: &[(Option<String>, bool)], labels: &[Option<String>]) -> bool {
    let mut given = labels.iter().peekable();
    for (label, optional) in params {
        match given.peek() {
            Some(l) if *l == label || l.is_none() && labels.len() == 1 && !optional => {
                given.next();
            }
            _ if *optional => {}
            _ => return false,
        }
    }
    given.next().is_none()
}

impl Access {
    /// Whether code at `at` can use the member of `ty` declared at `decl`.
    /// (A dependency knows nothing of what others add to its types.)
    fn sees(&self, at: usize, decl: usize, ty: &str) -> bool {
        self.allows(decl, self.level(decl), at) && !self.is_later(at, decl, ty)
    }
}
