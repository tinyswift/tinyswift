//! `any P` existential types: requirement tables and witness tables.
//!
//! An `any P` value is a counted box holding the concrete value plus a
//! pointer to a witness table: one function per requirement of `P` (and of
//! the protocols it inherits), in the order `existential_reqs` lists them.

use super::implicit_unwrap::is_forced;
use super::*;

/// A requirement callable on an `any P` value: a method or a property getter.
#[derive(Clone, Debug)]
pub struct Req {
    pub name: String,
    /// `Normal` for a method, `Getter` for a property.
    pub kind: FuncKind,
    pub labels: Vec<Option<String>>,
    pub params: Vec<Type>,
    pub ret: Type,
    pub mutating: bool,
    /// Declared `-> T!`.
    pub implicit: bool,
    /// The error type a throwing method requirement throws.
    pub throws: Option<Type>,
}

/// How a concrete type satisfies one requirement.
#[derive(Clone, Debug)]
pub enum Witness {
    /// A method or computed property getter, by symbol.
    Method(String),
    /// A stored property.
    Field(String),
}

/// Protocols whose requirements use `Self` and so cannot be `any` types here.
const SELF_PROTOCOLS: [&str; 2] = ["Sequence", "IteratorProtocol"];

impl Checker {
    /// Resolves `any P & Q` (or a bare protocol name used as a type).
    pub(super) fn existential_type(&mut self, protos: &[(String, Span)]) -> Result<Type> {
        for (p, span) in protos {
            if !self.is_protocol_name(p) {
                let msg = if self.struct_ids.contains_key(p) || is_builtin_type(p) {
                    format!("'any' requires a protocol, but '{p}' is not one")
                } else {
                    format!("cannot find type '{p}' in scope")
                };
                return Err(Diagnostic::error(*span, msg));
            }
            if SELF_PROTOCOLS.contains(&p.as_str()) {
                return Err(Diagnostic::error(*span, format!("'any {p}' is not supported yet"))
                    .with_note(format!("use a generic parameter such as '<T: {p}>'")));
            }
        }
        let t = Type::existential(protos.iter().map(|p| p.0.clone()).collect());
        let all = self.protocol_closure(t.existential_protos().unwrap());
        for p in &all {
            // `protocol IntStore: Store where Item == Int`
            if self.constrained.contains_key(p) {
                continue;
            }
            let wheres = self.protocols.get(p).map(|d| d.wheres.clone()).unwrap_or_default();
            let mut known = Vec::new();
            for r in wheres {
                let path = r.path();
                let a = path.strip_prefix("Self.").unwrap_or(&path);
                if let RequirementKind::Same(t) = &r.kind
                    && a != "Self"
                    && !a.contains('.')
                    && !self.of_self(t, Type::existential(vec![p.clone()]))
                {
                    if known.is_empty() {
                        // (The type can be about `any P` itself.)
                        self.constrained.insert(p.clone(), (p.clone(), Vec::new()));
                    }
                    known.push((a.to_string(), self.resolve_value_type(t)?));
                }
            }
            if !known.is_empty() {
                self.constrained.insert(p.clone(), (p.clone(), known));
            }
        }
        self.any_setter |= all
            .iter()
            .filter_map(|p| self.protocols.get(p))
            .any(|d| d.props.iter().any(|p| p.settable) || d.funcs.iter().any(|f| f.kind == FuncKind::Setter));
        if let Type::Existential(tid) = t
            && self.existentials_pending.contains(&tid)
        {
            return Ok(t);
        }
        self.existential_reqs(t)?;
        Ok(t)
    }

    /// `any P<Int> & Q`: `same` says what associated types are.
    pub(super) fn constrained_type(&mut self, protos: &[(String, Span)], same: &[AssocReq]) -> Result<Type> {
        if let Some(t) = self.any_of_sequence(protos, same)? {
            return Ok(t);
        }
        if same.is_empty() {
            return self.existential_type(protos);
        }
        self.existential_type(protos)?;
        let mut all = protos.to_vec();
        let mut left: Vec<&AssocReq> = same.iter().collect();
        for (p, span) in &mut all {
            let Some(d) = self.protocols.get(p) else { continue };
            let mut primary: Vec<String> = d.primary.iter().map(|p| p.0.clone()).collect();
            if primary.is_empty() && self.is_library_protocol(p) {
                primary.push("Element".into());
            }
            let mut known = Vec::new();
            for a in primary {
                let Some(i) = left.iter().position(|r| matches!(r, AssocReq::Same(m, ..) if *m == a)) else { continue };
                let AssocReq::Same(_, _, t) = left.remove(i) else { unreachable!() };
                let t = self.resolve_value_type(t)?;
                if has_unknown(t) {
                    return Ok(Type::Unknown);
                }
                known.push((a, t));
            }
            if known.is_empty() {
                continue;
            }
            let args: Vec<String> = known.iter().map(|(_, t)| swift_type_name(*t)).collect();
            let name = format!("{p}<{}>", args.join(", "));
            if !self.protocols.contains_key(&name) {
                let decl = ProtocolDecl {
                    name: name.clone(),
                    name_span: *span,
                    parents: vec![(p.clone(), *span)],
                    funcs: Vec::new(),
                    props: Vec::new(),
                    assoc: Vec::new(),
                    primary: Vec::new(),
                    wheres: Vec::new(),
                };
                self.protocols.insert(name.clone(), decl);
                self.constrained.insert(name.clone(), (p.clone(), known));
            }
            *p = name;
        }
        self.existential_type(&all)
    }

    /// What the associated types of the `any P<Int>` type `any` are known
    /// to be.
    pub(super) fn bounds(&self, any: Type) -> HashMap<String, Type> {
        if self.constrained.is_empty() {
            return HashMap::new();
        }
        let all = self.protocol_closure(any.existential_protos().unwrap_or_default());
        let known = all.iter().filter_map(|p| self.constrained.get(p)).flat_map(|(_, known)| known);
        known.flat_map(|(a, t)| [(a.clone(), *t), (format!("Self.{a}"), *t)]).collect()
    }

    /// Binds what `t` says about the parameters in `any P<T>`.
    pub(super) fn unify_bounds(
        &mut self,
        tr: &TypeRef,
        t: Type,
        names: &[String],
        bound: &mut HashMap<String, Type>,
        span: Span,
    ) -> Result<()> {
        let (tr, t) = match &tr.kind {
            TypeRefKind::Optional(inner, _) => (&**inner, t.optional_inner().unwrap_or(t)),
            _ => (tr, t),
        };
        // The `T.Type` of what an `any P.Type` holds.
        if let Some(n) = metatypes::metatype_param(tr)
            && names.contains(n)
            && !bound.contains_key(n)
            && let Some(any) = self.held_by_metatype(t)
        {
            bound.insert(n.clone(), any);
        }
        let TypeRefKind::Existential(_, same) = &tr.kind else { return Ok(()) };
        for r in same {
            let AssocReq::Same(a, _, want) = r else { continue };
            let known = match t.existential_protos() {
                Some(_) => self.bounds(t).get(a).copied(),
                None => self.member_type(t, a, span).ok(),
            };
            if let Some(known) = known {
                unify(want, known, names, bound, span, &self.instance_args)?;
            }
        }
        Ok(())
    }

    /// Whether the values of type `have` have the associated types that `p`,
    /// a protocol of an `any` type that `have` conforms to, says.
    fn has_bounds(&mut self, have: Type, p: &str) -> bool {
        let Some((_, known)) = self.constrained.get(p).cloned() else { return true };
        let own = have.existential_protos().map(|_| self.bounds(have));
        known.iter().all(|(a, t)| match &own {
            Some(own) => own.get(a) == Some(t),
            None => self.member_type(have, a, Span::default()).is_ok_and(|m| m == *t),
        })
    }

    /// The requirements callable on values of the existential type `t`.
    pub(super) fn existential_reqs(&mut self, t: Type) -> Result<Vec<Req>> {
        let Type::Existential(tid) = t else { unreachable!() };
        if let Some(r) = self.existentials.get(&tid) {
            return Ok(r.clone());
        }
        self.existentials_pending.insert(tid);
        let bounds = self.bounds(t);
        let reqs = self.within_names(&bounds, |c| c.collect_reqs(t));
        self.existentials_pending.remove(&tid);
        let reqs = reqs?;
        self.existentials.insert(tid, reqs.clone());
        Ok(reqs)
    }

    fn collect_reqs(&mut self, t: Type) -> Result<Vec<Req>> {
        let mut reqs: Vec<Req> = Vec::new();
        for p in self.protocol_closure(t.existential_protos().unwrap()) {
            if p == "CustomStringConvertible" {
                reqs.push(Req {
                    name: "description".into(),
                    kind: FuncKind::Getter,
                    labels: vec![],
                    params: vec![],
                    ret: Type::String,
                    mutating: false,
                    implicit: false,
                    throws: None,
                });
                continue;
            }
            let Some(decl) = self.protocols.get(&p).cloned() else { continue };
            for f in decl.funcs.iter().filter(|f| f.kind == FuncKind::Normal) {
                // (`opened_member` calls the others.)
                let simple = f.generics.is_empty()
                    && !f.mutating
                    && !f.is_async
                    && !f.params.iter().any(|p| self.of_self(&p.ty, t) || p.inout || p.variadic)
                    && !f.ret.as_ref().is_some_and(|r| self.of_self(r, t));
                if !simple {
                    continue;
                }
                let sig = self.signature(f, None)?;
                reqs.push(Req {
                    name: f.name.clone(),
                    kind: FuncKind::Normal,
                    labels: sig.labels,
                    params: sig.params,
                    ret: sig.ret,
                    mutating: f.mutating,
                    implicit: is_forced(f.ret.as_ref()),
                    throws: sig.throws,
                });
            }
            for pr in decl.props.iter().filter(|p| !p.is_static) {
                if self.of_self(&pr.ty, t) {
                    continue;
                }
                let ret = self.resolve_value_type(&pr.ty)?.as_result();
                reqs.push(Req {
                    name: pr.name.clone(),
                    kind: FuncKind::Getter,
                    labels: vec![],
                    params: vec![],
                    ret,
                    mutating: false,
                    implicit: is_forced(Some(&pr.ty)),
                    throws: None,
                });
            }
        }
        // Members a protocol extension adds are called through the same
        // table: every conforming type has a copy (or its own version).
        for p in self.protocol_closure(t.existential_protos().unwrap()) {
            for f in self.proto_ext_members.get(&p).cloned().unwrap_or_default() {
                // An `any P` does not know whether it meets requirements.
                if !f.requires.is_empty() {
                    continue;
                }
                let usable = matches!(f.kind, FuncKind::Normal | FuncKind::Getter)
                    && !is_named(&f.name, "subscript")
                    && f.generics.is_empty()
                    && !f.mutating
                    && !f.is_async
                    && !f.params.iter().any(|p| self.of_self(&p.ty, t) || p.inout || p.variadic)
                    && !f.ret.as_ref().is_some_and(|r| self.of_self(r, t));
                if !usable {
                    continue;
                }
                let sig = self.signature(&f, None)?;
                reqs.push(Req {
                    name: f.name.clone(),
                    kind: f.kind,
                    labels: if f.kind == FuncKind::Getter { vec![] } else { sig.labels },
                    params: if f.kind == FuncKind::Getter { vec![] } else { sig.params },
                    ret: sig.ret,
                    mutating: false,
                    implicit: false,
                    throws: sig.throws,
                });
            }
        }
        let mut seen = HashSet::new();
        reqs.retain(|r| {
            let types = (r.kind != FuncKind::Getter).then(|| (r.params.clone(), r.ret));
            seen.insert((r.name.clone(), r.labels.clone(), types))
        });
        Ok(reqs)
    }

    /// Whether a value of type `have` can be wrapped as `want` (`any P`).
    pub(super) fn erasable(&mut self, have: Type, want: Type) -> bool {
        let Some(mut ps) = want.existential_protos() else { return false };
        // `any P<Int>.Type`
        if let (Some(t), Some(of)) = (self.metatype_of(have), self.any_of_metatype(want))
            && !self.bounds(of).is_empty()
        {
            return self.erasable(t, of);
        }
        if !self.constrained.is_empty() && have != want {
            let bound: Vec<String> = ps.iter().filter(|p| self.constrained.contains_key(*p)).cloned().collect();
            for p in ps.iter_mut() {
                if let Some((base, _)) = self.constrained.get(p) {
                    p.clone_from(base);
                }
            }
            return self.erases(have, want, ps) && bound.iter().all(|p| self.has_bounds(have, p));
        }
        self.erases(have, want, ps)
    }

    fn erases(&self, have: Type, want: Type, ps: Vec<String>) -> bool {
        match have {
            Type::Existential(_) => {
                let all = self.protocol_closure(have.existential_protos().unwrap());
                have != want && ps.iter().all(|p| all.contains(p))
            }
            _ if ps.is_empty() => match have {
                Type::Struct(id) | Type::Enum(id) | Type::Class(id) => !self.struct_info(id).noncopyable,
                Type::String | Type::Character | Type::Bool | Type::Tuple(_) | Type::Func(_) => true,
                _ => {
                    let parts = [have.optional_inner(), have.array_elem()];
                    have.is_numeric()
                        || have.dict_types().is_some()
                        || parts.into_iter().flatten().any(|t| {
                            self.member_owner(t).is_some()
                                || t.is_collection()
                                || matches!(t, Type::Tuple(_) | Type::Func(_) | Type::Existential(_))
                        })
                }
            },
            Type::Struct(_) | Type::Enum(_) | Type::Class(_) => ps.iter().all(|p| self.conforms_to(have, p)),
            // What an extension declares, and what the library's protocols say.
            _ => {
                let known = |p: &String| self.extension_conforms(have, p) || !self.protocols.contains_key(p);
                ps.iter().any(known) && ps.iter().all(|p| self.conforms_to(have, p))
            }
        }
    }

    /// Wraps `e` (of a conforming nominal type) as the existential `want`,
    /// recording the concrete type's witness table.
    pub(super) fn erase(&mut self, e: &mut Expr, want: Type) -> Result<()> {
        let Type::Existential(tid) = want else { unreachable!() };
        if let Type::Existential(from) = e.ty {
            self.widened.insert((from, tid));
            let old = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
            let span = old.span;
            *e = Expr::new(ExprKind::Erase(Box::new(old)), span);
            e.ty = want;
            return Ok(());
        }
        self.instantiate_extended(e.ty)?;
        let Some(id) = self.member_owner(e.ty) else {
            let message = format!("cannot convert value of type '{}' to specified type '{want}'", e.ty);
            return Err(Diagnostic::error(e.span, message));
        };
        if !self.witnesses.contains_key(&(id, tid)) {
            let mut table = Vec::new();
            for r in self.existential_reqs(want)?.into_iter().filter(|r| !opening::is_opened(r)) {
                let w = self.witness_or_description(id, &r)?.ok_or_else(|| {
                    // `check_conformances`, which runs later, says so as well.
                    let proto =
                        self.protocol_closure(want.existential_protos().unwrap_or_default()).into_iter().find(|p| {
                            self.protocols.get(p).is_some_and(|d| {
                                d.funcs.iter().any(|f| f.name == r.name) || d.props.iter().any(|f| f.name == r.name)
                            })
                        });
                    let proto = proto.unwrap_or_default();
                    Diagnostic::error(e.span, format!("type '{}' does not conform to protocol '{proto}'", e.ty))
                        .with_note(format!("missing '{}'", r.name))
                })?;
                table.push(w);
            }
            self.witnesses.insert((id, tid), table);
        }
        let span = e.span;
        let old = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        *e = Expr::new(ExprKind::Erase(Box::new(old)), span);
        e.ty = want;
        Ok(())
    }

    /// Every value that an `any P & Q` holds can be in the `any P` that it
    /// becomes: adds those witness tables.
    pub(super) fn widen_tables(&mut self) -> Result<()> {
        loop {
            let mut new = Vec::new();
            for (from, to) in &self.widened {
                let ids = self.witnesses.keys().filter(|(_, t)| t == from).map(|k| k.0);
                for id in ids.filter(|id| !self.witnesses.contains_key(&(*id, *to))) {
                    let reqs = self.existentials[to].iter().filter(|r| !opening::is_opened(r));
                    new.push(((id, *to), reqs.cloned().collect::<Vec<_>>()));
                }
            }
            if new.is_empty() {
                return Ok(());
            }
            for (key, reqs) in new {
                let mut table = Vec::new();
                for r in reqs {
                    table.push(self.witness_or_description(key.0, &r)?.expect("a witness"));
                }
                self.witnesses.insert(key, table);
            }
        }
    }

    /// Reports casts to a type of array where the value could be another
    /// array, whose elements Swift would cast.
    pub(super) fn check_collection_casts(&self) -> Result<()> {
        for (from, t, span) in &self.collection_casts {
            let held = self.witnesses.keys().filter(|(_, any)| any == from);
            let mut others: Vec<String> = held
                .filter_map(|(id, _)| self.struct_info(*id).builtin)
                .filter(|o| {
                    // What an optional holds is cast, too.
                    let x = o.without_optionals();
                    let collections = x.is_collection() && t.is_collection();
                    let alike = collections && x.array_elem().is_some() == t.array_elem().is_some();
                    let held = x != *o && (x == *t || matches!(x, Type::Existential(_) | Type::Class(_)));
                    *o != *t && (alike || same_shape(x, *t) || held)
                })
                .map(|o| o.to_string())
                .collect();
            others.sort();
            if let Some(o) = others.first() {
                let message = format!("casting to '{t}' is not supported yet when the value may be of type '{o}'");
                return Err(Diagnostic::error(*span, message));
            }
        }
        Ok(())
    }

    /// `witness`, also of a built-in type, whose `description` is no member.
    fn witness_or_description(&mut self, id: StructId, r: &Req) -> Result<Option<Witness>> {
        let found = self.witness(id, r);
        let Some(t) = self.struct_info(id).builtin.filter(|_| found.is_none() && r.name == "description") else {
            return Ok(found);
        };
        let decl = opening::parsed("func __text<__X>(_ x: __X) -> String { x.description }", "", Span::default());
        let bound = HashMap::from([("__X".to_string(), t)]);
        let symbol = self.instance(&decl[0], None, &HashMap::new(), bound, Span::default())?;
        Ok(Some(Witness::Method(symbol)))
    }

    /// The member of `id` (or of a superclass) that satisfies `r`.
    fn witness(&self, id: StructId, r: &Req) -> Option<Witness> {
        let mut cur = Some(id);
        while let Some(c) = cur {
            if r.kind == FuncKind::Getter {
                if self.struct_info(c).field(&r.name).is_some() {
                    return Some(Witness::Field(r.name.clone()));
                }
                if let Some(s) = self.methods.get(&(c, member_key(FuncKind::Getter, &r.name), vec![])) {
                    return Some(Witness::Method(s.symbol.clone()));
                }
            } else if let Some(s) = self.method_with_params(&(c, r.name.clone(), r.labels.clone()), &r.params, r.ret) {
                return Some(Witness::Method(s.symbol.clone()));
            }
            cur = self.struct_info(c).superclass;
        }
        None
    }

    /// `x.name(args)` or `x.name` on an `any P` value: a witness table call.
    /// `None` for what `opened_member` calls.
    pub(super) fn existential_member(&mut self, t: Type, name: &str) -> Result<Option<(usize, Req)>> {
        let reqs = self.existential_reqs(t)?;
        let found = reqs.iter().position(|r| r.kind == FuncKind::Getter && r.name == name);
        let Some(slot) = found else { return Ok(None) };
        let r = reqs[slot].clone();
        if r.implicit {
            self.implicit_requirement(t, slot);
        }
        Ok(Some((slot, r)))
    }

    /// The methods `name` of an `any P`, each with its place in the witness
    /// tables as its symbol.
    pub(super) fn existential_methods(
        &mut self,
        t: Type,
        name: &str,
        labels: &[Option<String>],
    ) -> Result<Vec<FuncSig>> {
        let reqs = self.existential_reqs(t)?.into_iter().enumerate();
        let found = reqs.filter(|(_, r)| r.kind == FuncKind::Normal && r.name == name && r.labels == labels);
        Ok(found
            .map(|(slot, r)| FuncSig {
                name: r.name,
                labels: r.labels,
                ret: r.ret,
                owner: None,
                kind: FuncKind::Normal,
                decl: Span::default(),
                symbol: slot.to_string(),
                defaults: vec![None; r.params.len()],
                inouts: vec![false; r.params.len()],
                escaping: vec![true; r.params.len()],
                captures: Vec::new(),
                passing: vec![Passing::Value; r.params.len()],
                rethrows: false,
                owned: vec![false; r.params.len()],
                consuming_self: false,
                throws: r.throws,
                extern_c: None,
                delegates: false,
                is_async: false,
                params: r.params,
            })
            .collect())
    }

    /// The error for a member that an `any P` does not have.
    pub(super) fn no_existential_member(&self, t: Type, name: &str, kind: FuncKind, span: Span) -> Diagnostic {
        let d = Diagnostic::error(span, format!("value of type '{t}' has no member '{name}'"));
        let Type::Existential(tid) = t else { unreachable!() };
        if self.existentials[&tid].iter().any(|r| r.name == name) {
            return d.with_note(if kind == FuncKind::Getter {
                format!("'{name}' is a method; call it with '{name}(...)'")
            } else {
                format!("'{name}' is a requirement with different argument labels or a property")
            });
        }
        d.with_note("only protocol requirements can be used on an 'any' value")
    }
}

/// Whether Swift may cast a tuple or function of type `from` to the type
/// `to`, which is another.
pub(super) fn same_shape(from: Type, to: Type) -> bool {
    if let (Some((ps, r)), Some((qs, q))) = (from.func_parts(), to.func_parts()) {
        return ps == qs && r == q;
    }
    let (Some(a), Some(b)) = (from.tuple_elems(), to.tuple_elems()) else { return false };
    let open = |t: Type| matches!(t, Type::Existential(_) | Type::Optional(_));
    let casts = |x: Type, y: Type| {
        let alike = x.is_collection() && y.is_collection() || matches!((x, y), (Type::Class(_), Type::Class(_)));
        x == y || alike || open(x) || open(y)
    };
    a.len() == b.len()
        && a.iter().zip(&b).all(|((l, x), (m, y))| (l == m || l.is_none() || m.is_none()) && casts(*x, *y))
}
