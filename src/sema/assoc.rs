//! Associated types: `associatedtype Item` in protocols, bound by each
//! conforming type through a nested `typealias` or inferred from the
//! members that satisfy the protocol's requirements. Generic code is
//! monomorphized, so `C.Item` always names a concrete type when checked.

use super::*;

/// The member declarations of a nominal type, kept for inferring the
/// type's associated types (with the type arguments of a generic instance).
pub(super) struct TypeDecls {
    pub methods: Vec<FuncDecl>,
    pub fields: Vec<FieldDecl>,
    pub params: HashMap<String, Type>,
}

/// Where `req` has the bare name `member`, the matching part of `have`.
fn match_refs<'a>(req: &TypeRef, have: &'a TypeRef, member: &str) -> Option<&'a TypeRef> {
    match (&req.kind, &have.kind) {
        (TypeRefKind::Name(n), _) if n == member || *n == format!("Self.{member}") => Some(have),
        (TypeRefKind::Optional(a), TypeRefKind::Optional(b)) | (TypeRefKind::Array(a), TypeRefKind::Array(b)) => {
            match_refs(a, b, member)
        }
        (TypeRefKind::Dict(k1, v1), TypeRefKind::Dict(k2, v2)) => {
            match_refs(k1, k2, member).or_else(|| match_refs(v1, v2, member))
        }
        (TypeRefKind::Tuple(a), TypeRefKind::Tuple(b)) if a.len() == b.len() => {
            a.iter().zip(b).find_map(|((_, x), (_, y))| match_refs(x, y, member))
        }
        (TypeRefKind::Func(p1, r1, ..), TypeRefKind::Func(p2, r2, ..)) if p1.len() == p2.len() => {
            p1.iter().zip(p2).find_map(|(x, y)| match_refs(x, y, member)).or_else(|| match_refs(r1, r2, member))
        }
        (TypeRefKind::Generic(n1, a1), TypeRefKind::Generic(n2, a2)) if n1 == n2 && a1.len() == a2.len() => {
            a1.iter().zip(a2).find_map(|(x, y)| match_refs(x, y, member))
        }
        _ => None,
    }
}

impl Checker {
    /// `base.Member`: an associated type or nested alias of a resolved type.
    pub(super) fn member_type(&mut self, base: Type, member: &str, span: Span) -> Result<Type> {
        if member == "Element"
            && let Some(e) = builtin_element(base)
        {
            return Ok(e);
        }
        self.instantiate_extended(base)?;
        let owner = self.member_owner(base);
        if let Some(id) = owner {
            let full = format!("{}.{member}", self.struct_info(id).name);
            if let Some(nested) = self.struct_ids.get(&full) {
                return Ok(self.nominal_type(*nested));
            }
        }
        if let Some(id) = owner
            && let Some(t) = self.assoc_binding(id, member)?
        {
            return Ok(t);
        }
        // A sequence's `Element` and `Iterator`, from its `makeIterator()`.
        if let Some(id) = owner
            && let Some(it) = self.sequence_iterator(id)
        {
            let (Type::Struct(i) | Type::Enum(i) | Type::Class(i)) = it else { unreachable!() };
            match member {
                "Element" => return Ok(self.iterator_element(i).unwrap()),
                "Iterator" => return Ok(it),
                _ => {}
            }
        }
        Err(Diagnostic::error(span, format!("'{member}' is not a member type of '{base}'")))
    }

    /// The type that `id` binds to the associated type (or alias) `member`.
    pub(super) fn assoc_binding(&mut self, id: StructId, member: &str) -> Result<Option<Type>> {
        let alias = format!("{}.{member}", self.struct_info(id).name);
        if let Some(t) = self.aliases.get(&alias) {
            return Ok(Some(*t));
        }
        let key = (id, member.to_string());
        if let Some(t) = self.assoc_bindings.get(&key) {
            return Ok(Some(*t));
        }
        if !self.assoc_inferring.insert(key.clone()) {
            return Ok(None); // inferring it already (a member mentions it)
        }
        let r = self.infer_assoc(id, member);
        self.assoc_inferring.remove(&key);
        let t = r?;
        if let Some(t) = t {
            self.assoc_bindings.insert(key, t);
        }
        Ok(t)
    }

    /// Infers `member` from the members of `id` that satisfy requirements
    /// mentioning it, in protocols `id` declares conformance to.
    fn infer_assoc(&mut self, id: StructId, member: &str) -> Result<Option<Type>> {
        let decl_name = match &self.struct_info(id).type_args {
            Some((base, _)) => base.clone(),
            None => self.struct_info(id).name.clone(),
        };
        let Some(declared) = self.declared_conforms.get(&decl_name) else { return Ok(None) };
        let protos = self.protocol_closure(declared.iter().map(|(p, _)| p.clone()));
        let Some(decls) = self.type_decls.get(&id) else { return Ok(None) };
        // A type parameter of that name is the associated type.
        if let Some(t) = decls.params.get(member)
            && *member != decl_name
        {
            return Ok(Some(*t));
        }
        let mut found: Option<TypeRef> = None;
        for p in protos {
            let Some(pd) = self.protocols.get(&p) else { continue };
            if !pd.assoc.iter().any(|a| a.name == member) {
                continue;
            }
            for f in &pd.funcs {
                let labels = param_labels(f);
                let Some(m) =
                    decls.methods.iter().find(|m| m.name == f.name && m.kind == f.kind && param_labels(m) == labels)
                else {
                    continue;
                };
                let pairs = f.params.iter().map(|p| &p.ty).zip(m.params.iter().map(|p| &p.ty));
                let rets = f.ret.iter().zip(m.ret.iter());
                if let Some(t) = pairs.chain(rets).find_map(|(r, h)| match_refs(r, h, member)) {
                    found = Some(t.clone());
                    break;
                }
            }
            if found.is_some() {
                break;
            }
            for pr in &pd.props {
                let have = decls.fields.iter().find(|f| f.name == pr.name).and_then(|f| f.ty.as_ref()).or_else(|| {
                    decls
                        .methods
                        .iter()
                        .find(|m| m.kind == FuncKind::Getter && m.name == pr.name)
                        .and_then(|m| m.ret.as_ref())
                });
                if let Some(t) = have.and_then(|h| match_refs(&pr.ty, h, member)) {
                    found = Some(t.clone());
                    break;
                }
            }
            if found.is_some() {
                break;
            }
        }
        let Some(tr) = found else { return Ok(None) };
        let params = self.type_decls[&id].params.clone();
        let saved = std::mem::replace(&mut self.type_params, params);
        let saved_owner = self.sig_owner.replace(id);
        let r = self.resolve_type(&tr);
        self.type_params = saved;
        self.sig_owner = saved_owner;
        r.map(Some)
    }

    /// Checks `where C.Item: P` and `where C.Item == T` for the bound
    /// type arguments of generic function `fname`.
    pub(super) fn check_assoc_reqs(
        &mut self,
        fname: &str,
        generics: &[GenericParam],
        outer: &HashMap<String, Type>,
        bound: &HashMap<String, Type>,
        span: Span,
    ) -> Result<()> {
        for g in generics {
            let base = bound[&g.name];
            for req in &g.assoc_reqs {
                match req {
                    AssocReq::Conforms(m, mspan, protos) => {
                        let t = self.member_type(base, m, *mspan)?;
                        for (p, _) in protos {
                            if !self.conforms_to(t, p) {
                                return Err(Diagnostic::error(
                                    span,
                                    format!("global function '{fname}' requires that '{t}' conform to '{p}'"),
                                ));
                            }
                        }
                    }
                    AssocReq::Same(m, mspan, tr) => {
                        let t = self.member_type(base, m, *mspan)?;
                        let mut scope = outer.clone();
                        scope.extend(bound.iter().map(|(n, t)| (n.clone(), *t)));
                        let saved = std::mem::replace(&mut self.type_params, scope);
                        let other = self.resolve_type(tr);
                        self.type_params = saved;
                        let other = other?;
                        if t != other {
                            return Err(Diagnostic::error(
                                span,
                                format!(
                                    "global function '{fname}' requires the types '{t}' and '{other}' be equivalent"
                                ),
                            ));
                        }
                    }
                }
            }
        }
        Ok(())
    }
}
