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
const SELF_PROTOCOLS: [&str; 6] = ["Equatable", "Hashable", "Comparable", "Sequence", "IteratorProtocol", "AnyObject"];

fn mentions_self(t: &TypeRef) -> bool {
    match &t.kind {
        TypeRefKind::Name(n) => n == "Self",
        TypeRefKind::Optional(i, _) | TypeRefKind::Array(i) | TypeRefKind::Member(i, _) => mentions_self(i),
        TypeRefKind::Dict(k, v) => mentions_self(k) || mentions_self(v),
        TypeRefKind::Tuple(es) => es.iter().any(|(_, t)| mentions_self(t)),
        TypeRefKind::Func(ps, r, ..) => ps.iter().any(mentions_self) || mentions_self(r),
        TypeRefKind::Generic(_, args) => args.iter().any(mentions_self),
        TypeRefKind::Opaque(..) | TypeRefKind::Existential(_) => false,
    }
}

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
        if let Type::Existential(tid) = t
            && self.existentials_pending.contains(&tid)
        {
            return Ok(t);
        }
        self.existential_reqs(t, protos.first().map_or(Span::default(), |p| p.1))?;
        Ok(t)
    }

    /// The requirements callable on values of the existential type `t`.
    pub(super) fn existential_reqs(&mut self, t: Type, span: Span) -> Result<Vec<Req>> {
        let Type::Existential(tid) = t else { unreachable!() };
        if let Some(r) = self.existentials.get(&tid) {
            return Ok(r.clone());
        }
        self.existentials_pending.insert(tid);
        let reqs = self.collect_reqs(t, span);
        self.existentials_pending.remove(&tid);
        let reqs = reqs?;
        self.existentials.insert(tid, reqs.clone());
        Ok(reqs)
    }

    fn collect_reqs(&mut self, t: Type, span: Span) -> Result<Vec<Req>> {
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
            if let Some(a) = decl.assoc.first() {
                return Err(Diagnostic::error(span, format!("'any {p}' is not supported yet"))
                    .with_note(format!("protocol '{p}' has associated type '{}'", a.name)));
            }
            let other = decl.funcs.iter().find(|f| !f.generics.is_empty() || f.kind == FuncKind::Getter);
            if let Some(f) = other {
                return Err(Diagnostic::error(span, format!("'any {p}' is not supported yet"))
                    .with_note(format!("protocol '{p}' requires '{}'", f.name)));
            }
            let uses_self = |what: &str| {
                Diagnostic::error(span, format!("'any {p}' is not supported yet"))
                    .with_note(format!("protocol '{p}' {what} uses 'Self'"))
            };
            for f in decl.funcs.iter().filter(|f| f.kind == FuncKind::Normal) {
                if f.params.iter().any(|p| mentions_self(&p.ty)) || f.ret.as_ref().is_some_and(mentions_self) {
                    return Err(uses_self(&format!("requirement '{}'", f.name)));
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
                if mentions_self(&pr.ty) {
                    return Err(uses_self(&format!("property '{}'", pr.name)));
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
                    && f.generics.is_empty()
                    && !f.mutating
                    && !f.is_async
                    && !f.params.iter().any(|p| mentions_self(&p.ty) || p.inout || p.variadic)
                    && !f.ret.as_ref().is_some_and(mentions_self);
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
        reqs.retain(|r| seen.insert((r.kind == FuncKind::Getter, r.name.clone(), r.labels.clone())));
        Ok(reqs)
    }

    /// Whether a value of type `have` can be wrapped as `want` (`any P`).
    pub(super) fn erasable(&self, have: Type, want: Type) -> bool {
        let Some(ps) = want.existential_protos() else { return false };
        match have {
            Type::Existential(_) => {
                let all = self.protocol_closure(have.existential_protos().unwrap());
                have != want && ps.iter().all(|p| all.contains(p))
            }
            _ if ps.is_empty() => match have {
                Type::Struct(id) | Type::Enum(id) | Type::Class(id) => !self.struct_info(id).noncopyable,
                Type::String | Type::Character | Type::Bool => true,
                _ => have.is_numeric() || have.array_elem().is_some() || have.dict_types().is_some(),
            },
            Type::Struct(_) | Type::Enum(_) | Type::Class(_) => ps.iter().all(|p| self.conforms_to(have, p)),
            // Only what an extension declares has a witness table.
            _ => ps.iter().any(|p| self.extension_conforms(have, p)) && ps.iter().all(|p| self.conforms_to(have, p)),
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
        let id = self.member_owner(e.ty).expect("a type that can be wrapped");
        if !self.witnesses.contains_key(&(id, tid)) {
            let mut table = Vec::new();
            for r in self.existential_reqs(want, e.span)? {
                let w = self.witness(id, &r).ok_or_else(|| {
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
    /// Also reports casts to a type of array where the value could be
    /// another array, whose elements Swift would cast.
    pub(super) fn widen_witnesses(&mut self) -> Result<()> {
        loop {
            let mut new = Vec::new();
            for (from, to) in &self.widened {
                let ids = self.witnesses.keys().filter(|(_, t)| t == from).map(|k| k.0);
                for id in ids.filter(|id| !self.witnesses.contains_key(&(*id, *to))) {
                    let table = self.existentials[to].iter().map(|r| self.witness(id, r).expect("a witness")).collect();
                    new.push(((id, *to), table));
                }
            }
            if new.is_empty() {
                break;
            }
            self.witnesses.extend(new);
        }
        for (from, t, span) in &self.collection_casts {
            let held = self.witnesses.keys().filter(|(_, any)| any == from);
            let mut others: Vec<String> = held
                .filter_map(|(id, _)| self.struct_info(*id).builtin)
                .filter(|o| o != t && o.is_collection() && o.array_elem().is_some() == t.array_elem().is_some())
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
            } else if let Some(s) = self.method_with_params(&(c, r.name.clone(), r.labels.clone()), &r.params) {
                return Some(Witness::Method(s.symbol.clone()));
            }
            cur = self.struct_info(c).superclass;
        }
        None
    }

    /// `x.name(args)` or `x.name` on an `any P` value: a witness table call.
    pub(super) fn existential_member(
        &mut self,
        t: Type,
        name: &str,
        kind: FuncKind,
        labels: &[Option<String>],
        span: Span,
    ) -> Result<(usize, Req)> {
        let reqs = self.existential_reqs(t, span)?;
        let found = reqs
            .iter()
            .position(|r| r.kind == kind && r.name == name && (kind == FuncKind::Getter || r.labels == labels));
        let Some(slot) = found else {
            let mut d = Diagnostic::error(span, format!("value of type '{t}' has no member '{name}'"));
            if reqs.iter().any(|r| r.name == name) {
                d = d.with_note(if kind == FuncKind::Getter {
                    format!("'{name}' is a method; call it with '{name}(...)'")
                } else {
                    format!("'{name}' is a requirement with different argument labels or a property")
                });
            } else {
                d = d.with_note("only protocol requirements can be used on an 'any' value");
            }
            return Err(d);
        };
        let r = reqs[slot].clone();
        if r.mutating {
            return Err(Diagnostic::error(span, format!("cannot use mutating member '{name}' on an 'any' value yet")));
        }
        if r.implicit {
            self.implicit_requirement(t, slot);
        }
        Ok((slot, r))
    }
}
