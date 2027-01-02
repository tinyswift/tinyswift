//! Checks generic code on its own, as Swift does, not only the instances
//! that a program makes. Generic code is specialized, so a call checks the
//! function's body with its concrete types; here each generic declaration
//! is also checked with stand-ins for its parameters: made-up types that
//! have what the parameters' constraints promise and nothing else. What a
//! body then does beyond that is an error, also when nothing calls it.
//!
//! This is a second pass over a program that passed the first. Stand-ins
//! are ordinary declarations added to the program, `struct T: P { ... }`
//! with a trap in every member. Where no stand-in can be made (numbers), a
//! type that meets the constraints takes its place. Nothing of this pass is
//! compiled, and what it finds "not supported yet" is no error.

use super::*;
use crate::modules::MARK;

/// What follows the mark in the names of stand-ins. (Like `PRIVATE`, no
/// module's name.)
pub(super) const STAND_IN: &str = "0s";

pub(super) fn is_stand_in(name: &str) -> bool {
    name.split_once(MARK).is_some_and(|(_, rest)| rest.starts_with(STAND_IN))
}

/// Whether one of `protocols` has an associated type called `n`.
fn protocols_name(protocols: &[&ProtocolDecl], n: &str) -> bool {
    protocols.iter().any(|d| d.assoc.iter().any(|a| a.name == n))
}

/// Types for generic parameters.
type Chosen = Vec<(String, TypeRef)>;

/// How to use what is generic with stand-ins.
#[derive(Clone, Default)]
pub(super) struct Uses {
    /// Generic functions, by where they are named.
    functions: Vec<(usize, Chosen, Settles)>,
    /// Instances of generic types.
    types: Vec<(TypeRef, Settles)>,
    /// Generic methods of a type, by where they are named.
    methods: Vec<(TypeRef, usize, Chosen, Settles)>,
    /// Stand-ins that have members from protocols' extensions.
    given: Vec<(TypeRef, Settles)>,
}

/// Where the functions are named whose constraints a use has just as they
/// are: what the names in these refer to does not change with the types.
type Settles = HashSet<usize>;

impl Uses {
    /// The members of stand-ins whose constraints these have just as they
    /// are.
    pub(super) fn settled(&self) -> HashSet<(String, usize)> {
        let named = self.given.iter().filter_map(|(t, all)| match &t.kind {
            TypeRefKind::Name(n) => Some((n, all)),
            _ => None,
        });
        named.flat_map(|(n, all)| all.iter().map(|at| (n.clone(), *at))).collect()
    }
}

/// A type parameter, and what is known about it.
struct Subject {
    shown: String,
    span: Span,
    protocols: Vec<String>,
    requirements: Vec<AssocReq>,
    noncopyable: bool,
}

#[derive(Default)]
struct Inherited<'a> {
    superclass: Option<&'a str>,
    conforms: Vec<&'a str>,
    members: Vec<&'a str>,
}

struct Maker<'a> {
    protocols: HashMap<&'a str, &'a ProtocolDecl>,
    /// The parameters of generic types.
    generics: HashMap<&'a str, &'a [GenericParam]>,
    /// Classes that others can inherit from, by name, with their
    /// superclass, the protocols they conform to and the names of their
    /// members.
    classes: HashMap<&'a str, Inherited<'a>>,
    items: Vec<Item>,
    /// Aliases for what associated types are said to be equal to: these may
    /// use all other stand-ins.
    equal: Vec<Item>,
    count: usize,
    /// How many are numbers, which have more than is known.
    numbers: usize,
    final_classes: Vec<(String, Span)>,
}

fn named(name: impl Into<String>, span: Span) -> TypeRef {
    TypeRef { kind: TypeRefKind::Name(name.into()), span }
}

pub(super) fn generic(name: &str, args: Vec<TypeRef>, span: Span) -> TypeRef {
    let mut args = args;
    let kind = match (name, args.len()) {
        ("Array", 1) => TypeRefKind::Array(Box::new(args.remove(0))),
        ("Optional", 1) => TypeRefKind::Optional(Box::new(args.remove(0)), false),
        ("Dictionary", 2) => {
            let value = args.pop().unwrap();
            TypeRefKind::Dict(Box::new(args.pop().unwrap()), Box::new(value))
        }
        _ => TypeRefKind::Generic(name.to_string(), args),
    };
    TypeRef { kind, span }
}

/// `t` with the parameters in `map` replaced (`T`, and `T` in `T.Item`).
pub(crate) fn replaced(t: &TypeRef, map: &[(String, TypeRef)]) -> TypeRef {
    let go = |t: &TypeRef| replaced(t, map);
    let kind = match &t.kind {
        // (Replaced already; two `some P` have the same name in there.)
        TypeRefKind::Name(n) if is_stand_in(n) => t.kind.clone(),
        TypeRefKind::Name(n) => {
            let (first, rest) = n.split_once('.').map_or((n.as_str(), None), |(a, b)| (a, Some(b)));
            // (`Self.Item` can be in there itself.)
            let whole = map.iter().find(|(p, _)| p == n);
            match whole.or_else(|| map.iter().find(|(p, _)| p == first)) {
                Some((_, to)) if whole.is_some() || rest.is_none() => to.kind.clone(),
                Some((_, TypeRef { kind: TypeRefKind::Name(to), .. })) => {
                    TypeRefKind::Name(format!("{to}.{}", rest.unwrap()))
                }
                _ => t.kind.clone(),
            }
        }
        TypeRefKind::Optional(a, forced) => TypeRefKind::Optional(Box::new(go(a)), *forced),
        TypeRefKind::Array(a) => TypeRefKind::Array(Box::new(go(a))),
        TypeRefKind::Member(a, m) => TypeRefKind::Member(Box::new(go(a)), m.clone()),
        TypeRefKind::Dict(k, v) => TypeRefKind::Dict(Box::new(go(k)), Box::new(go(v))),
        TypeRefKind::Tuple(all) => TypeRefKind::Tuple(all.iter().map(|(l, a)| (l.clone(), go(a))).collect()),
        TypeRefKind::Func(ps, r, throws, is_async, e) => {
            let e = e.as_ref().map(|e| Box::new(go(e)));
            TypeRefKind::Func(ps.iter().map(go).collect(), Box::new(go(r)), *throws, *is_async, e)
        }
        TypeRefKind::Generic(n, args) => {
            let name = match map.iter().find(|(p, _)| p == n) {
                Some((_, TypeRef { kind: TypeRefKind::Name(to), .. })) => to,
                _ => n,
            };
            TypeRefKind::Generic(name.clone(), args.iter().map(go).collect())
        }
        TypeRefKind::Existential(ps, same) => {
            let same = same.iter().map(|r| match r {
                AssocReq::Same(a, at, t) => AssocReq::Same(a.clone(), *at, go(t)),
                r => r.clone(),
            });
            TypeRefKind::Existential(ps.clone(), same.collect())
        }
        TypeRefKind::Opaque(..) => t.kind.clone(),
    };
    TypeRef { kind, span: t.span }
}

/// `{ fatalError(); fatalError() }`: one alone would be the result.
pub(super) fn trap(span: Span) -> Block {
    let callee = Callee::Name("fatalError".into(), span);
    let call = Expr::new(ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved }, span);
    let call = Stmt { kind: StmtKind::Expr(call), span };
    Block { stmts: vec![call.clone(), call] }
}

pub(super) fn member(kind: FuncKind, name: &str, params: Vec<Param>, ret: Option<TypeRef>, span: Span) -> FuncDecl {
    FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        extern_c: None,
        is_async: false,
        throws: None,
        mutating: kind == FuncKind::Setter,
        kind,
        symbol: String::new(),
        name: name.into(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params,
        ret,
        body: trap(span),
        span,
    }
}

fn parameter(name: &str, ty: TypeRef, span: Span) -> Param {
    Param {
        label: None,
        name: name.into(),
        ty,
        span,
        default: None,
        inout: false,
        convention: ParamConvention::Default,
        escaping: false,
        variadic: false,
        autoclosure: false,
    }
}

impl<'a> Maker<'a> {
    /// `protos` and all they inherit from.
    fn closure(&self, protos: &[String]) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut stack: Vec<String> = protos.iter().rev().cloned().collect();
        while let Some(p) = stack.pop() {
            if !out.contains(&p) {
                let decl = self.protocols.get(p.as_str());
                stack.extend(decl.into_iter().flat_map(|d| d.parents.iter().map(|q| q.0.clone())));
                // The class that conforming types inherit from.
                stack.extend(decl.into_iter().flat_map(|d| &d.props).filter_map(|p| match &p.ty.kind {
                    TypeRefKind::Name(n) if p.name.starts_with(crate::class_bounds::SUPER) => Some(n.clone()),
                    _ => None,
                }));
                out.push(p);
            }
        }
        out
    }

    /// Whether a type can be made that conforms to `p`.
    fn known(&self, p: &str) -> bool {
        self.protocols.contains_key(p)
            || self.classes.contains_key(p)
            || matches!(
                p,
                "Equatable"
                    | "Hashable"
                    | "Comparable"
                    | "CustomStringConvertible"
                    | "Sequence"
                    | "IteratorProtocol"
                    | "Sendable"
                    | "BitwiseCopyable"
                    | "Error"
                    | "AnyObject"
            )
    }

    /// What a subclass of `class` has: the protocols it conforms to, and the
    /// names of its members.
    fn inherited(&self, class: &str) -> (Vec<&'a str>, Vec<&'a str>) {
        let (mut conforms, mut members) = (Vec::new(), Vec::new());
        let mut next = self.classes.get(class);
        while let Some(c) = next {
            conforms.extend(&c.conforms);
            members.extend(&c.members);
            next = c.superclass.and_then(|s| self.classes.get(s));
        }
        (conforms, members)
    }

    /// `functions`, unless a number has taken a stand-in's place since there
    /// were `before` of them.
    fn settles(&self, before: usize, functions: impl IntoIterator<Item = usize>) -> Settles {
        if self.numbers > before { Settles::new() } else { functions.into_iter().collect() }
    }

    fn unique(&mut self, shown: &str) -> String {
        self.count += 1;
        format!("{}{MARK}{STAND_IN}{}", crate::modules::plain(shown), self.count)
    }

    /// A type for the parameter `s`; `None` if none can be made. `map`: the
    /// types for the other ones. `outer`: the stand-ins this is an
    /// associated type of, with their protocols.
    fn make(&mut self, s: &Subject, map: &[(String, TypeRef)], outer: &[(Vec<String>, TypeRef)]) -> Option<TypeRef> {
        let mut all = self.closure(&s.protocols);
        // `T: SomeClass`: a class that inherits from it.
        let mut class = all.iter().find(|p| self.classes.contains_key(p.as_str())).cloned();
        let mut class_args = Vec::new();
        for r in &s.requirements {
            if let AssocReq::Inherits(m, _, t) = r
                && m.is_empty()
            {
                let TypeRefKind::Generic(name, args) = &t.kind else { return None };
                if class.is_some() || !self.classes.contains_key(name.as_str()) {
                    return None;
                }
                class = Some(name.clone());
                class_args = args.clone();
            }
        }
        let (met, inherited) = class.as_ref().map(|c| self.inherited(c)).unwrap_or_default();
        let met = self.closure(&met.iter().map(|p| p.to_string()).collect::<Vec<_>>());
        all.retain(|p| !met.contains(p));
        let span = s.span;
        let has = |p: &str| all.iter().any(|q| q == p);
        let user = all.iter().any(|p| self.protocols.contains_key(p.as_str()));
        if let Some(number) = constraints::number_for(&all) {
            self.numbers += 1;
            return (!user && s.requirements.is_empty()).then(|| named(number, span));
        }
        let mut sorted = all.clone();
        sorted.sort();
        // `associatedtype Next: P` in `P`: the same type again.
        if s.requirements.is_empty()
            && let Some((_, t)) = outer.iter().find(|(p, _)| *p == sorted)
            && !sorted.is_empty()
        {
            return Some(t.clone());
        }
        if outer.len() > 4 || !all.iter().all(|p| self.known(p)) || s.noncopyable && !all.is_empty() {
            return None;
        }
        if all.iter().filter(|p| self.classes.contains_key(p.as_str())).count() > 1 {
            return None;
        }
        let is_class = has("AnyObject") || class.is_some();
        if is_class && (has("Equatable") || has("Hashable") || has("Comparable") || has("BitwiseCopyable")) {
            return None;
        }
        let name = self.unique(&s.shown);
        let me = named(name.clone(), span);
        let mut around = outer.to_vec();
        around.push((sorted, me.clone()));

        // Associated types.
        let decls: Vec<&ProtocolDecl> = all.iter().filter_map(|p| self.protocols.get(p.as_str()).copied()).collect();
        let mut assoc: Vec<(String, Vec<String>)> = Vec::new();
        let mut add = |name: &str, protos: &mut dyn Iterator<Item = &(String, Span)>| {
            let i = assoc.iter().position(|(n, _)| n == name).unwrap_or_else(|| {
                assoc.push((name.to_string(), Vec::new()));
                assoc.len() - 1
            });
            for (p, _) in protos {
                if !assoc[i].1.contains(p) {
                    assoc[i].1.push(p.clone());
                }
            }
        };
        for d in &decls {
            for a in &d.assoc {
                add(&a.name, &mut a.constraints.iter());
            }
        }
        if has("Sequence") || has("IteratorProtocol") {
            add("Element", &mut [].iter());
        }
        // What protocols say about their associated types, too.
        let mut names: Chosen = vec![("Self".into(), me.clone())];
        for a in decls.iter().flat_map(|d| &d.assoc) {
            names.push((a.name.clone(), named(format!("{name}.{}", a.name), span)));
        }
        let mut requirements = s.requirements.clone();
        if has("Sequence") && !protocols_name(&decls, "Iterator") {
            // `S.Iterator.Element` is `S.Element`.
            for r in &mut requirements {
                let (AssocReq::Conforms(m, ..) | AssocReq::Same(m, ..) | AssocReq::Inherits(m, ..)) = r;
                if m == "Iterator.Element" || m.starts_with("Iterator.Element.") {
                    *m = m["Iterator.".len()..].to_string();
                }
            }
        }
        for r in decls.iter().flat_map(|d| &d.wheres) {
            let path = r.path();
            let path = path.strip_prefix("Self.").unwrap_or(&path).to_string();
            if path == "Self" {
                return None;
            }
            requirements.push(match &r.kind {
                RequirementKind::Conforms(ps) => AssocReq::Conforms(path, r.span, ps.clone()),
                RequirementKind::Same(t) => AssocReq::Same(path, r.span, replaced(t, &names)),
                RequirementKind::Inherits(t) => AssocReq::Inherits(path, r.span, replaced(t, &names)),
            });
        }
        let own = |t: &TypeRef| match &t.kind {
            TypeRefKind::Name(n) => n.strip_prefix(&name).and_then(|n| n.strip_prefix('.')).map(str::to_string),
            _ => None,
        };
        for r in &requirements {
            match r {
                AssocReq::Conforms(m, _, protos) if !m.contains('.') => add(m, &mut protos.iter()),
                AssocReq::Conforms(m, ..) => add(m.split('.').next().unwrap(), &mut [].iter()),
                AssocReq::Same(m, ..) if m.is_empty() => return None,
                AssocReq::Inherits(m, ..) if m.is_empty() => {}
                AssocReq::Inherits(m, ..) => add(m.split('.').next().unwrap(), &mut [].iter()),
                // (What the library says of `Collection.SubSequence`.)
                AssocReq::Same(m, at, _) if stdlib::is_library(*at) && m.contains('.') => {}
                AssocReq::Same(m, _, t) => {
                    // `A == B` where `B` is the same as something, too.
                    if let Some(to) = own(t) {
                        let first = to.split('.').next().unwrap();
                        let again =
                            |r: &AssocReq| matches!(r, AssocReq::Same(n, ..) if n.split('.').next() == Some(first));
                        if m.contains('.') || requirements.iter().any(again) {
                            return None;
                        }
                    }
                }
            }
        }
        for r in &requirements {
            if let AssocReq::Same(m, _, t) = r
                && let Some(to) = own(t).filter(|to| !to.contains('.'))
                && let Some((_, protos)) = assoc.iter().find(|(n, _)| n == m).cloned()
                && let Some((_, others)) = assoc.iter_mut().find(|(n, _)| *n == to)
            {
                let new: Vec<String> = protos.into_iter().filter(|p| !others.contains(p)).collect();
                others.extend(new);
            }
        }
        let mut types = map.to_vec();
        // (First: two `some P` have the same name.)
        types.insert(0, (s.shown.clone(), me.clone()));
        let says_same = requirements.iter().any(|r| matches!(r, AssocReq::Same(..)));
        // (A class that an associated type inherits from can mention others.)
        let inner = |r: AssocReq| match r {
            AssocReq::Inherits(m, at, t) => AssocReq::Inherits(m, at, replaced(&t, &types)),
            r => r,
        };
        for (a, protos) in assoc {
            // (What is equal to it would have to be that class.)
            let inherits = |r: &AssocReq| matches!(r, AssocReq::Inherits(m, ..) if *m == a);
            if says_same
                && (requirements.iter().any(inherits) || protos.iter().any(|p| self.classes.contains_key(p.as_str())))
            {
                return None;
            }
            if !protos.iter().all(|p| self.known(p) || constraints::number_for(std::slice::from_ref(p)).is_some()) {
                return None;
            }
            let equal = requirements.iter().find_map(|r| match r {
                AssocReq::Same(m, _, t) if *m == a => Some(replaced(t, &types)),
                _ => None,
            });
            let alias = |ty| Item::TypeAlias { name: format!("{name}.{a}"), name_span: span, ty, span };
            match equal {
                Some(ty) => self.equal.push(alias(ty)),
                None => {
                    let subject = Subject {
                        shown: format!("{}.{a}", s.shown),
                        span,
                        protocols: protos,
                        requirements: requirements.iter().filter_map(|r| r.within(&a)).map(inner).collect(),
                        noncopyable: false,
                    };
                    let ty = self.make(&subject, map, &around)?;
                    self.items.push(alias(ty));
                }
            }
        }

        // The members that the protocols require.
        let mut methods: Vec<FuncDecl> = Vec::new();
        let equal: Chosen = requirements
            .iter()
            .filter_map(|r| match r {
                AssocReq::Same(m, _, t) => Some((m.clone(), t.clone())),
                _ => None,
            })
            .collect();
        let told = |t: &TypeRef| constraints::text(&replaced(t, &equal));
        for d in &decls {
            for f in &d.funcs {
                let same = |m: &FuncDecl| {
                    m.name == f.name
                        && m.kind == f.kind
                        && param_labels(m) == param_labels(f)
                        && m.params.iter().zip(&f.params).all(|(a, b)| told(&a.ty) == told(&b.ty))
                        && m.ret.as_ref().map(told) == f.ret.as_ref().map(told)
                };
                if !methods.iter().any(same) {
                    let mut f = (*f).clone();
                    f.mutating &= !is_class;
                    f.body = trap(f.span);
                    methods.push(f);
                }
            }
            for p in &d.props {
                let kind = if p.is_static { FuncKind::StaticGetter } else { FuncKind::Getter };
                if p.is_static && p.settable {
                    return None;
                }
                if !methods.iter().any(|m| m.name == p.name && m.kind == kind) {
                    methods.push(member(kind, &p.name, Vec::new(), Some(p.ty.clone()), p.name_span));
                }
                if p.settable && !methods.iter().any(|m| m.name == p.name && m.kind == FuncKind::Setter) {
                    let value = parameter("newValue", p.ty.clone(), p.name_span);
                    let mut setter = member(FuncKind::Setter, &p.name, vec![value], None, p.name_span);
                    setter.mutating &= !p.sets_elsewhere;
                    methods.push(setter);
                }
            }
        }
        let mut other = |m: FuncDecl| {
            if !methods.iter().any(|x| x.name == m.name && x.kind == m.kind) {
                methods.push(m);
            }
        };
        if has("Comparable") {
            let params = vec![parameter("a", me.clone(), span), parameter("b", me.clone(), span)];
            other(member(FuncKind::Static, "<", params, Some(named("Bool", span)), span));
        }
        if has("CustomStringConvertible") {
            other(member(FuncKind::Getter, "description", Vec::new(), Some(named("String", span)), span));
        }
        if has("IteratorProtocol") {
            let element = named(format!("{name}.Element"), span);
            let result = TypeRef { kind: TypeRefKind::Optional(Box::new(element), false), span };
            let mut next = member(FuncKind::Normal, "next", Vec::new(), Some(result), span);
            next.mutating = true;
            other(next);
        }
        if has("Sequence") {
            let iterator = Subject {
                shown: format!("{}.Iterator", s.shown),
                span,
                protocols: vec!["IteratorProtocol".into()],
                requirements: vec![AssocReq::Same("Element".into(), span, named(format!("{name}.Element"), span))],
                noncopyable: false,
            };
            let iterator = self.make(&iterator, &[], &[])?;
            other(member(FuncKind::Normal, "makeIterator", Vec::new(), Some(iterator), span));
        }
        methods.retain(|m| !inherited.contains(&m.name.as_str()));
        let mut conforms: Vec<(String, Span)> = Vec::new();
        for p in s.protocols.iter().filter(|p| *p != "AnyObject" && Some(*p) != class.as_ref() && !met.contains(p)) {
            if !conforms.iter().any(|(q, _)| q == p) {
                conforms.push((p.clone(), span));
            }
        }
        if is_class {
            self.final_classes.push((name.clone(), span));
        }
        // A property without a value: nothing can make one.
        let field = FieldDecl {
            mutable: false,
            ownership: Ownership::Strong,
            name: "$opaque".into(),
            name_span: span,
            ty: Some(named("Int", span)),
            default: None,
            span,
        };
        if (is_class || s.noncopyable) && class.is_none() {
            let value = parameter("$opaque", named("Int", span), span);
            methods.push(member(FuncKind::Init, "init", vec![value], None, span));
        }
        self.items.push(Item::Struct(StructDecl {
            is_class,
            noncopyable: s.noncopyable,
            is_actor: false,
            fields: if class.is_some() { Vec::new() } else { vec![field] },
            superclass: class.map(|c| (c, span)),
            superclass_args: class_args.iter().map(|t| replaced(t, &types)).collect(),
            conforms,
            name,
            name_span: span,
            generics: Vec::new(),
            methods,
            statics: Vec::new(),
        }));
        Some(me)
    }

    /// The protocols that `member` of `s` is known to conform to.
    fn member_protocols(&self, s: &Subject, member: &str) -> Vec<String> {
        let mut all: Vec<String> = Vec::new();
        for p in self.closure(&s.protocols) {
            let assoc = self.protocols.get(p.as_str()).into_iter().flat_map(|d| &d.assoc);
            all.extend(assoc.filter(|a| a.name == member).flat_map(|a| a.constraints.iter().map(|c| c.0.clone())));
            for r in self.protocols.get(p.as_str()).into_iter().flat_map(|d| &d.wheres) {
                let path = r.path();
                if let RequirementKind::Conforms(ps) = &r.kind
                    && path.strip_prefix("Self.").unwrap_or(&path) == member
                {
                    all.extend(ps.iter().map(|p| p.0.clone()));
                }
            }
        }
        for r in &s.requirements {
            if let AssocReq::Conforms(m, _, protos) = r
                && m == member
            {
                all.extend(protos.iter().map(|p| p.0.clone()));
            }
        }
        all
    }

    /// Requirements that follow from others: types that are the same
    /// conform to the same protocols, and what is written in a signature
    /// must make sense (`Set<T>` needs a hashable `T`). `false` if types
    /// from outside are concerned.
    fn infer(&self, subjects: &mut [(String, Subject)], types: &[&TypeRef]) -> bool {
        let mut needs: Vec<(String, String)> = Vec::new();
        types.iter().for_each(|t| self.type_needs(t, &mut needs));
        // Adds `protocol` to what is known about `path` (`T` or `T.Item`).
        let add = |subjects: &mut [(String, Subject)], path: &str, protocol: &str, checker: &Self| -> Option<bool> {
            let (first, member) = path.split_once('.').map_or((path, None), |(a, b)| (a, Some(b)));
            let (_, s) = subjects.iter_mut().find(|(n, _)| n == first)?;
            let has = match member {
                Some(m) => checker.member_protocols(s, m),
                None => checker.closure(&s.protocols),
            };
            if has.iter().any(|p| p == protocol) {
                return Some(false);
            }
            match member {
                Some(m) => s.requirements.push(AssocReq::Conforms(m.into(), s.span, vec![(protocol.into(), s.span)])),
                None => s.protocols.push(protocol.into()),
            }
            Some(true)
        };
        for (path, protocol) in &needs {
            add(subjects, path, protocol, self);
        }
        loop {
            let mut changed = false;
            for i in 0..subjects.len() {
                let (name, s) = &subjects[i];
                let same: Vec<(String, String)> = s
                    .requirements
                    .iter()
                    .filter_map(|r| match r {
                        AssocReq::Same(m, _, TypeRef { kind: TypeRefKind::Name(t), .. }) => {
                            Some((format!("{name}.{m}"), t.clone()))
                        }
                        _ => None,
                    })
                    .collect();
                for (a, b) in same {
                    for (from, to) in [(&a, &b), (&b, &a)] {
                        let (first, member) = from.split_once('.').map_or((from.as_str(), None), |(x, y)| (x, Some(y)));
                        let Some((_, s)) = subjects.iter().find(|(n, _)| n == first) else { continue };
                        let protocols = match member {
                            Some(m) => self.member_protocols(s, m),
                            None => s.protocols.clone(),
                        };
                        for p in protocols {
                            match add(subjects, to, &p, self) {
                                Some(new) => changed |= new,
                                // A type parameter from outside, or a type
                                // that is known to conform.
                                None if to.contains('.') => return false,
                                None => {}
                            }
                        }
                    }
                }
            }
            if !changed {
                return true;
            }
        }
    }

    /// What the type arguments in `t` must conform to.
    fn type_needs(&self, t: &TypeRef, needs: &mut Vec<(String, String)>) {
        let mut need = |t: &TypeRef, protocol: &str| {
            if let TypeRefKind::Name(n) = &t.kind {
                needs.push((n.clone(), protocol.to_string()));
            }
        };
        let inner: Vec<&TypeRef> = match &t.kind {
            TypeRefKind::Name(_) | TypeRefKind::Opaque(..) | TypeRefKind::Existential(..) => return,
            TypeRefKind::Optional(a, _) | TypeRefKind::Array(a) | TypeRefKind::Member(a, _) => vec![a],
            TypeRefKind::Dict(k, v) => {
                need(k, "Hashable");
                vec![k, v]
            }
            TypeRefKind::Tuple(all) => all.iter().map(|(_, t)| t).collect(),
            TypeRefKind::Func(ps, r, .., e) => ps.iter().chain([&**r]).chain(e.as_deref()).collect(),
            TypeRefKind::Generic(n, args) => {
                match self.generics.get(n.as_str()) {
                    Some(generics) => {
                        for (g, a) in generics.iter().zip(args) {
                            g.constraints.iter().for_each(|(p, _)| need(a, p));
                        }
                    }
                    None if n == "Set" || n == "Dictionary" => args.iter().take(1).for_each(|a| need(a, "Hashable")),
                    None => {}
                }
                args.iter().collect()
            }
        };
        inner.into_iter().for_each(|t| self.type_needs(t, needs));
    }

    /// Types for `generics`, when `more` holds as well. `types`: those in
    /// the signature.
    fn parameters(
        &mut self,
        generics: &[GenericParam],
        more: &[Requirement],
        outer: &[(String, TypeRef)],
        types: &[&TypeRef],
    ) -> Option<Chosen> {
        // Names first: requirements can mention any parameter. Those that
        // are the same as some type are that type.
        let mut subjects: Vec<(String, Subject)> = Vec::new();
        let mut map: Chosen = outer.to_vec();
        for g in generics {
            let mine = || more.iter().filter(|r| r.name == g.name);
            let same = mine().find_map(|r| match &r.kind {
                RequirementKind::Same(t) if r.member.is_none() => Some(t),
                _ => None,
            });
            let own = g.assoc_reqs.iter().find_map(|r| match r {
                AssocReq::Same(m, _, t) if m.is_empty() => Some(t),
                _ => None,
            });
            let same = same.or(own);
            if let Some(t) = same {
                // `T == U`, another parameter, or `T == [T]`.
                // (Swift only warns about a type that is not `Sendable`.)
                if generics.iter().any(|h| mentions(t, &h.name)) || g.constraints.iter().any(|(p, _)| p == "Sendable") {
                    return None;
                }
                map.push((g.name.clone(), replaced(t, outer)));
                continue;
            }
            let mut protocols: Vec<String> = g.constraints.iter().map(|(p, _)| p.clone()).collect();
            let mut requirements = g.assoc_reqs.clone();
            for r in mine() {
                match (&r.member, &r.kind) {
                    (None, RequirementKind::Conforms(ps)) => protocols.extend(ps.iter().map(|(p, _)| p.clone())),
                    (Some((m, s)), RequirementKind::Conforms(ps)) => {
                        requirements.push(AssocReq::Conforms(m.clone(), *s, ps.clone()))
                    }
                    (Some((m, s)), RequirementKind::Same(t)) => {
                        requirements.push(AssocReq::Same(m.clone(), *s, t.clone()))
                    }
                    (None, RequirementKind::Inherits(t)) => {
                        requirements.push(AssocReq::Inherits(String::new(), r.span, t.clone()))
                    }
                    (Some((m, s)), RequirementKind::Inherits(t)) => {
                        requirements.push(AssocReq::Inherits(m.clone(), *s, t.clone()))
                    }
                    (None, RequirementKind::Same(_)) => {}
                }
            }
            subjects.push((
                g.name.clone(),
                Subject {
                    shown: g.name.trim_end().to_string(),
                    span: g.span,
                    protocols,
                    requirements,
                    noncopyable: g.noncopyable,
                },
            ));
        }
        let of_type = |r: &AssocReq| matches!(r, AssocReq::Conforms(m, ..) | AssocReq::Same(m, ..) if m.is_empty() || m == "Type" || m.ends_with(".Type"));
        if subjects.iter().any(|(_, s)| s.requirements.iter().any(of_type)) || !self.infer(&mut subjects, types) {
            return None;
        }
        // Parameters whose associated types are said to be equal to others'
        // come after those.
        while !subjects.is_empty() {
            let waits = |s: &Subject| {
                s.requirements.iter().any(|r| match r {
                    AssocReq::Same(_, _, t) | AssocReq::Inherits(_, _, t) => {
                        subjects.iter().any(|(n, o)| !std::ptr::eq(o, s) && mentions(t, n))
                    }
                    _ => false,
                })
            };
            let i = subjects.iter().position(|(_, s)| !waits(s))?;
            let (name, s) = subjects.remove(i);
            let t = self.make(&s, &map, &[])?;
            map.push((name, t));
        }
        Some(map)
    }
}

/// Whether the name `n` (or `n.Item`) is in `t`.
pub(super) fn mentions(t: &TypeRef, n: &str) -> bool {
    constraints::text(t).split(|c: char| !(c.is_alphanumeric() || c == '_' || c == MARK)).any(|w| w == n)
}

/// The types in the signature of `f`.
pub(super) fn signature(f: &FuncDecl) -> Vec<&TypeRef> {
    f.params.iter().map(|p| &p.ty).chain(&f.ret).collect()
}

/// The different sets of requirements among `all`.
fn distinct(all: impl Iterator<Item = Vec<Requirement>>) -> Vec<Vec<Requirement>> {
    let mut seen = HashSet::new();
    all.filter(|r| seen.insert(constraints::sorted_texts(r))).collect()
}

/// Adds stand-ins to `program`, and says how to use them; `None` if it has
/// nothing generic.
pub(super) fn add(program: &mut Program) -> Option<Uses> {
    let mut uses = Uses::default();
    let library = stdlib::collection_protocols(program);
    let mut protocols: HashMap<&str, &ProtocolDecl> = HashMap::new();
    for item in program.items.iter().chain(&library) {
        if let Item::Protocol(p) = item {
            protocols.insert(&p.name, p);
        }
    }
    let mut generics: HashMap<&str, &[GenericParam]> = HashMap::new();
    for item in &program.items {
        match item {
            Item::Struct(s) => generics.insert(&s.name, &s.generics),
            Item::Enum(e) => generics.insert(&e.name, &e.generics),
            _ => None,
        };
    }
    let mut classes: HashMap<&str, Inherited> = HashMap::new();
    for item in &program.items {
        if let Item::Struct(s) = item
            && s.is_class
            && !program.final_classes.iter().any(|(n, _)| *n == s.name)
        {
            let c = classes.entry(&s.name).or_default();
            c.superclass = s.superclass.as_ref().map(|s| s.0.as_str());
            c.conforms = s.conforms.iter().map(|p| p.0.as_str()).collect();
            c.members = s.methods.iter().map(|m| m.name.as_str()).collect();
            c.members.extend(s.fields.iter().map(|f| f.name.as_str()));
        }
    }
    for item in &program.items {
        if let Item::Extension(e) = item
            && let Some(c) = classes.get_mut(e.target.as_str())
        {
            c.conforms.extend(e.conforms.iter().map(|p| p.0.as_str()));
            c.members.extend(e.methods.iter().map(|m| m.name.as_str()));
        }
    }
    let mut maker = Maker {
        protocols,
        generics,
        classes,
        items: Vec::new(),
        equal: Vec::new(),
        count: 0,
        numbers: 0,
        final_classes: Vec::new(),
    };
    let mut extensions: HashMap<&str, Vec<&ExtensionDecl>> = HashMap::new();
    for item in &program.items {
        if let Item::Extension(e) = item {
            extensions.entry(&e.target).or_default().push(e);
        }
    }
    let builtin = ["Array", "Optional", "Dictionary"].map(|name| {
        let hashable = vec![("Hashable".to_string(), Span::default())];
        let generics: Vec<GenericParam> = match name {
            "Array" => vec![("Element", Vec::new())],
            "Optional" => vec![("Wrapped", Vec::new())],
            _ => vec![("Key", hashable), ("Value", Vec::new())],
        }
        .into_iter()
        .map(|(n, constraints)| GenericParam {
            name: n.into(),
            span: extensions.get(name).map_or(Span::default(), |e| e[0].target_span),
            constraints,
            assoc_reqs: Vec::new(),
            noncopyable: false,
        })
        .collect();
        (name, generics)
    });
    for item in program.items.iter().chain(&library) {
        let (name, span, generics, methods): (&str, Span, &[GenericParam], &[FuncDecl]) = match item {
            // (What `captured` adds can be of any type.)
            Item::Func(f) if f.generics.iter().any(|g| g.name.starts_with(crate::captured::TYPE)) => continue,
            Item::Func(f) if !f.generics.is_empty() => {
                let before = maker.numbers;
                if let Some(map) = maker.parameters(&f.generics, &[], &[], &signature(f)) {
                    let at = f.name_span.start;
                    uses.functions.push((at, map, maker.settles(before, [at])));
                }
                continue;
            }
            Item::Struct(s) => (&s.name, s.name_span, &s.generics, &s.methods),
            Item::Enum(e) => (&e.name, e.name_span, &e.generics, &e.methods),
            Item::Protocol(p) => {
                let Some(extensions) = extensions.get(p.name.as_str()) else { continue };
                let told = Told::new(&mut maker, extensions.iter().flat_map(|e| &e.methods));
                let sets = extensions
                    .iter()
                    .flat_map(|e| e.methods.iter().map(|m| [e.requires.as_slice(), &told.requires(m)].concat()));
                for set in distinct(sets) {
                    let texts = constraints::sorted_texts(&set);
                    let alone = |e: &ExtensionDecl, m: &FuncDecl| {
                        constraints::sorted_texts(&[e.requires.as_slice(), &told.requires(m)].concat()) == texts
                    };
                    let of = |e: &&ExtensionDecl| -> Vec<usize> {
                        e.methods.iter().filter(|m| alone(e, m)).map(|m| m.name_span.start).collect()
                    };
                    let settles: Vec<usize> = extensions.iter().flat_map(of).collect();
                    let own = |n: &str| p.assoc.iter().any(|a| a.name == n);
                    // `Item: P` is short for `Self.Item: P`.
                    let names: Chosen = p
                        .assoc
                        .iter()
                        .map(|a| (a.name.clone(), named(format!("Self.{}", a.name), p.name_span)))
                        .collect();
                    let set: Option<Vec<Requirement>> = set
                        .into_iter()
                        .map(|mut r| {
                            if let RequirementKind::Same(t) | RequirementKind::Inherits(t) = &mut r.kind {
                                *t = replaced(t, &names);
                            }
                            if r.name != "Self" {
                                if r.member.is_some() || !own(&r.name) {
                                    return None;
                                }
                                let name = std::mem::replace(&mut r.name, "Self".into());
                                r.member = Some((name, r.span));
                            }
                            Some(r)
                        })
                        .collect();
                    let me = GenericParam {
                        name: "Self".into(),
                        span: extensions[0].target_span,
                        constraints: vec![(p.name.clone(), p.name_span)],
                        assoc_reqs: Vec::new(),
                        noncopyable: false,
                    };
                    let before = maker.numbers;
                    let Some(map) = set.and_then(|set| maker.parameters(&[me], &set, &[], &[])) else { continue };
                    let alone_there = settles.clone();
                    let settles = maker.settles(before, settles);
                    uses.given.push((map[0].1.clone(), settles.clone()));
                    // The methods' own requirements can name `Item`, too.
                    let mut around = map.clone();
                    if let TypeRefKind::Name(me) = &map[0].1.kind {
                        let all = maker.closure(std::slice::from_ref(&p.name));
                        let all = all.iter().filter_map(|q| maker.protocols.get(q.as_str())).flat_map(|d| &d.assoc);
                        around.extend(all.map(|a| (a.name.clone(), named(format!("{me}.{}", a.name), p.name_span))));
                    }
                    for m in extensions.iter().flat_map(|e| &e.methods).filter(|m| !m.generics.is_empty()) {
                        let (before, at) = (maker.numbers, m.name_span.start);
                        if let Some(own) = told.parameters(&mut maker, m, &around, &alone_there) {
                            let settles = maker.settles(before, settles.get(&at).copied());
                            uses.methods.push((map[0].1.clone(), at, own, settles));
                        }
                    }
                }
                continue;
            }
            _ => continue,
        };
        one_type(&mut maker, &mut uses, name, span, generics, methods, extensions.get(name).map_or(&[], |e| e));
    }
    for (name, generics) in &builtin {
        if let Some(e) = extensions.get(name) {
            one_type(&mut maker, &mut uses, name, e[0].target_span, generics, &[], e);
        }
    }
    let (items, equal, finals) = (maker.items, maker.equal, maker.final_classes);
    if uses.functions.is_empty() && uses.types.is_empty() && uses.methods.is_empty() && items.is_empty() {
        return None;
    }
    program.items.extend(items.into_iter().chain(equal));
    program.final_classes.extend(finals);
    Some(uses)
}

/// The stand-ins for the parameters that the requirements of members on the
/// types around them name: `U` in `func f<U>() where Element == Box<U>`.
/// By where the member is named.
struct Told(HashMap<usize, Chosen>);

impl Told {
    fn new<'a>(maker: &mut Maker, methods: impl Iterator<Item = &'a FuncDecl>) -> Told {
        let mut all = HashMap::new();
        for m in methods {
            let names = |t: &TypeRef| m.generics.iter().any(|g| mentions(t, &g.name));
            if m.requires.iter().any(|r| matches!(&r.kind, RequirementKind::Same(t) if names(t))) {
                let map = maker.parameters(&m.generics, &[], &[], &signature(m));
                let plain = || m.generics.iter().map(|g| (g.name.clone(), named("Int", g.span))).collect();
                all.insert(m.name_span.start, map.unwrap_or_else(plain));
            }
        }
        Told(all)
    }

    /// What `m` requires, of the stand-ins.
    fn requires(&self, m: &FuncDecl) -> Vec<Requirement> {
        let mut all = m.requires.clone();
        if let Some(map) = self.0.get(&m.name_span.start) {
            for r in &mut all {
                if let RequirementKind::Same(t) = &mut r.kind {
                    *t = replaced(t, map);
                }
            }
        }
        all
    }

    /// The types for the parameters of `m` in a type with those in `outer`.
    /// (`alone`: the members with just the requirements that this type meets.)
    fn parameters(
        &self,
        maker: &mut Maker,
        m: &FuncDecl,
        outer: &[(String, TypeRef)],
        alone: &[usize],
    ) -> Option<Chosen> {
        match self.0.get(&m.name_span.start) {
            Some(map) => alone.contains(&m.name_span.start).then(|| map.clone()),
            None => maker.parameters(&m.generics, &[], outer, &signature(m)),
        }
    }
}

/// The uses of one type: an instance for each set of requirements that some
/// of its members have.
fn one_type(
    maker: &mut Maker,
    uses: &mut Uses,
    name: &str,
    span: Span,
    generics: &[GenericParam],
    methods: &[FuncDecl],
    extensions: &[&ExtensionDecl],
) {
    let same = |e: &ExtensionDecl| -> Vec<Requirement> {
        let args = e.arguments.iter().flat_map(|(args, _)| args);
        let same = generics.iter().zip(args).map(|(g, t)| Requirement {
            name: g.name.clone(),
            span: t.span,
            member: None,
            kind: RequirementKind::Same(t.clone()),
        });
        same.chain(e.requires.iter().cloned()).collect()
    };
    let all_methods: Vec<&FuncDecl> = methods.iter().chain(extensions.iter().flat_map(|e| &e.methods)).collect();
    let told = Told::new(maker, all_methods.iter().copied());
    let sets = [Vec::new()].into_iter().chain(methods.iter().map(|m| told.requires(m))).chain(
        extensions.iter().filter(|e| e.copyable_where.is_none()).flat_map(|e| {
            let all = same(e);
            let of_members: Vec<_> = e.methods.iter().map(|m| [all.as_slice(), &told.requires(m)].concat()).collect();
            [all].into_iter().chain(of_members)
        }),
    );
    // The members with their constraints.
    let mut constrained: Vec<(usize, Vec<String>)> =
        methods.iter().map(|m| (m.name_span.start, constraints::sorted_texts(&told.requires(m)))).collect();
    for e in extensions {
        let all = same(e);
        let texts = |m: &FuncDecl| constraints::sorted_texts(&[all.as_slice(), &told.requires(m)].concat());
        constrained.extend(e.methods.iter().map(|m| (m.name_span.start, texts(m))));
    }
    for set in distinct(sets) {
        let texts = constraints::sorted_texts(&set);
        let settles: Vec<usize> = constrained.iter().filter(|(_, t)| *t == texts).map(|(at, _)| *at).collect();
        let before = maker.numbers;
        let me = if generics.is_empty() {
            named(name, span)
        } else {
            let Some(map) = maker.parameters(generics, &set, &[], &[]) else { continue };
            let args = generics.iter().map(|g| map.iter().find(|(n, _)| *n == g.name).unwrap().1.clone()).collect();
            let me = generic(name, args, span);
            let alone = settles.clone();
            let settles = maker.settles(before, settles);
            uses.types.push((me.clone(), settles.clone()));
            for m in all_methods.iter().filter(|m| !m.generics.is_empty()) {
                let (before, at) = (maker.numbers, m.name_span.start);
                if let Some(own) = told.parameters(maker, m, &map, &alone) {
                    let settles = maker.settles(before, settles.get(&at).copied());
                    uses.methods.push((me.clone(), at, own, settles));
                }
            }
            continue;
        };
        for m in all_methods.iter().filter(|m| !m.generics.is_empty()) {
            let (before, at) = (maker.numbers, m.name_span.start);
            if let Some(own) = maker.parameters(&m.generics, &[], &[], &signature(m)) {
                uses.methods.push((me.clone(), at, own, maker.settles(before, [at])));
            }
        }
        break;
    }
}

/// Whether `d` only says that tinyswift lacks something. (Swift does not
/// specialize generic code that makes ever larger types, unless asked to.)
fn is_gap(d: &Diagnostic) -> bool {
    let words = ["not supported", "yet", "for now", "unsupported", "nested too deeply", "too many generic"];
    words.iter().any(|w| d.message.contains(w))
}

/// Whether `map` has the types for `f`, which is named `at`. (Copies of a
/// function with parameter packs have the same place.)
fn is_for(f: &FuncDecl, at: usize, map: &Chosen) -> bool {
    f.name_span.start == at
        && f.generics.len() == map.len()
        && f.generics.iter().all(|g| map.iter().any(|(n, _)| *n == g.name))
}

/// Passes over what is no error of the program.
pub(super) fn unless_gap(d: Diagnostic) -> Result<()> {
    if is_gap(&d) { Ok(()) } else { Err(d) }
}

impl Checker {
    /// Uses everything generic with stand-ins and checks what that makes.
    pub(super) fn check_standins(&mut self, uses: Uses, items: &mut Vec<Item>) -> Result<()> {
        // Those of the instances to check that settle what names refer to.
        let mut settled: HashSet<(Option<StructId>, usize, String)> = HashSet::new();
        let mut settle = |cx: &Self, from: usize, settles: &Settles| {
            for (f, _, owner) in cx.pending.get(from..).unwrap_or_default() {
                if settles.contains(&f.name_span.start) {
                    settled.insert((owner.map(|o| o.0), f.name_span.start, f.symbol.clone()));
                }
            }
        };
        for (at, map, settles) in uses.functions {
            let from = self.pending.len();
            let decl = self.generic_funcs.values().flatten().find(|f| is_for(f, at, &map)).cloned();
            let Some(decl) = decl else { continue };
            let r = self.bind(&decl, None, &HashMap::new(), &map);
            settle(self, from, &settles);
            self.tolerate(r)?;
        }
        for (t, settles) in uses.types {
            // (Not those that something else has made.)
            let r = self.finish_instances();
            let from = self.pending.len();
            let r = r.and_then(|_| self.resolve_type(&t)).and_then(|t| self.instantiate_extended(t));
            let r = r.and_then(|_| self.finish_instances());
            settle(self, from, &settles);
            self.tolerate(r)?;
        }
        for (owner, at, map, settles) in uses.methods {
            let Ok(t) = self.resolve_type(&owner) else { continue };
            let Some(id) = self.member_owner(t) else { continue };
            let found = self.all_generic_methods().find(|(k, (m, _))| k.0 == id && is_for(m, at, &map));
            let Some((decl, outer)) = found.map(|(_, m)| m.clone()) else { continue };
            let from = self.pending.len();
            let r = self.bind(&decl, Some((id, decl.mutating)), &outer, &map);
            settle(self, from, &settles);
            self.tolerate(r)?;
        }
        loop {
            let r = self.finish_instances();
            self.tolerate(r)?;
            let Some((mut f, params, owner)) = self.pending.pop() else { return Ok(()) };
            let settles = settled.contains(&(owner.map(|o| o.0), f.name_span.start, f.symbol.clone()));
            self.type_params = params;
            let r = self.func_body(&mut f, owner);
            self.type_params.clear();
            if r.is_ok() {
                if settles {
                    static_choice::note(&mut f, &self.all_sigs);
                }
                items.push(Item::Func(f));
            }
            self.tolerate(r)?;
        }
    }

    /// Makes the instance of `decl` for the types in `map`.
    fn bind(
        &mut self,
        decl: &FuncDecl,
        owner: Option<(StructId, bool)>,
        outer: &HashMap<String, Type>,
        map: &[(String, TypeRef)],
    ) -> Result<()> {
        let mut bound = HashMap::new();
        for g in &decl.generics {
            let t = &map.iter().find(|(n, _)| *n == g.name).unwrap().1;
            bound.insert(g.name.clone(), self.resolve_type(t)?);
        }
        self.instance(decl, owner, outer, bound, decl.name_span).map(|_| ())
    }

    /// Goes on after an error that is no error of the program.
    pub(super) fn tolerate(&mut self, r: Result<()>) -> Result<()> {
        let Err(d) = r else { return Ok(()) };
        if !is_gap(&d) {
            return Err(d);
        }
        self.scopes.truncate(1);
        self.closures.clear();
        self.type_params.clear();
        self.placeholders.clear();
        (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth) = (None, None, false, None, 0);
        (self.try_depth, self.await_depth, self.in_defer, self.nonisolated_ctx) = (0, 0, false, false);
        (self.sig_owner, self.unset, self.nonescaping_arg, self.assign_target) = (None, None, false, false);
        self.throw_ctx.truncate(1);
        self.async_ctx.truncate(1);
        Ok(())
    }
}
