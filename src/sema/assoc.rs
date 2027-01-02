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
        (TypeRefKind::Optional(a, _), TypeRefKind::Optional(b, _)) | (TypeRefKind::Array(a), TypeRefKind::Array(b)) => {
            match_refs(a, b, member)
        }
        (TypeRefKind::Member(a, m), TypeRefKind::Member(b, n)) if m == n => match_refs(a, b, member),
        (TypeRefKind::Dict(k1, v1), TypeRefKind::Dict(k2, v2)) => {
            match_refs(k1, k2, member).or_else(|| match_refs(v1, v2, member))
        }
        (TypeRefKind::Tuple(a), TypeRefKind::Tuple(b)) if a.len() == b.len() => {
            a.iter().zip(b).find_map(|((_, x), (_, y))| match_refs(x, y, member))
        }
        (TypeRefKind::Func(p1, r1, .., e1), TypeRefKind::Func(p2, r2, .., e2)) if p1.len() == p2.len() => {
            let errors = || e1.as_ref().zip(e2.as_ref()).and_then(|(x, y)| match_refs(x, y, member));
            let of = p1.iter().zip(p2).find_map(|(x, y)| match_refs(x, y, member));
            of.or_else(|| match_refs(r1, r2, member)).or_else(errors)
        }
        (TypeRefKind::Generic(n1, a1), TypeRefKind::Generic(n2, a2)) if n1 == n2 && a1.len() == a2.len() => {
            a1.iter().zip(a2).find_map(|(x, y)| match_refs(x, y, member))
        }
        _ => None,
    }
}

/// Whether two members of a name can be the same. (`c[i]` is another
/// subscript than `c[i..<j]`.)
pub(super) fn alike(a: &FuncDecl, b: &FuncDecl) -> bool {
    let is_range = |p: &Param| matches!(&p.ty.kind, TypeRefKind::Generic(n, _) if n == "Range");
    !is_named(&a.name, "subscript") || a.params.iter().map(is_range).eq(b.params.iter().map(is_range))
}

/// The `Magnitude` of the number type `t`.
pub(super) fn magnitude(t: Type) -> Type {
    match t.int_info() {
        Some((_, true)) => Type::numeric_by_name(&format!("U{t}")).unwrap_or(t),
        _ => t,
    }
}

/// The `Stride` of the number type `t`.
pub(super) fn stride(t: Type) -> Type {
    if t.is_integer() { Type::Int } else { t }
}

/// Whether the library protocol `p` asks for a `Magnitude`.
pub(super) fn has_magnitude(p: &str) -> bool {
    matches!(
        p,
        "Numeric"
            | "SignedNumeric"
            | "BinaryInteger"
            | "FixedWidthInteger"
            | "SignedInteger"
            | "UnsignedInteger"
            | "FloatingPoint"
            | "BinaryFloatingPoint"
    )
}

/// Whether the library protocol `p` asks for a `Stride`.
pub(super) fn has_stride(p: &str) -> bool {
    p == "Strideable" || has_magnitude(p) && !matches!(p, "Numeric" | "SignedNumeric")
}

impl Checker {
    /// `base.Member`: an associated type or nested alias of a resolved type.
    /// (`member` can be one of another, as in `Iterator.Element`; the empty
    /// name is `base` itself.)
    pub(super) fn member_type(&mut self, base: Type, member: &str, span: Span) -> Result<Type> {
        if member.is_empty() || base == Type::Unknown {
            return Ok(base);
        }
        if let Some((first, rest)) = member.split_once('.') {
            let t = self.member_type(base, first, span)?;
            return self.member_type(t, rest, span);
        }
        if member == "Element"
            && let Some(e) = builtin_element(base)
        {
            return Ok(e);
        }
        if member == "Iterator"
            && let Some(e) = builtin_element(base)
        {
            return self.generic_type("__SliceIterator", vec![e], span);
        }
        if member == "Magnitude" && base.is_numeric() {
            return Ok(magnitude(base));
        }
        if member == "Stride" && base.is_numeric() {
            return Ok(stride(base));
        }
        let named = |n: &str| TypeRefKind::Name(n.into());
        let known = |kind| TypeRef { kind, span };
        if let Some(e) = base.array_elem() {
            match member {
                "Index" => return Ok(Type::Int),
                "SubSequence" => return self.generic_type("ArraySlice", vec![e], span),
                "Indices" => return self.generic_type("Range", vec![Type::Int], span),
                _ => {}
            }
        }
        if let Some((k, v)) = base.dict_types() {
            match member {
                "Keys" => return Ok(Type::array(k)),
                "Values" => return Ok(Type::array(v)),
                _ => {}
            }
        }
        if base == Type::String {
            match member {
                "Index" => return self.resolve_type(&known(named("__StringIndex"))),
                "SubSequence" => return self.resolve_type(&known(named("Substring"))),
                "Indices" => {
                    return self.resolve_type(&known(TypeRefKind::Array(Box::new(known(named("__StringIndex"))))));
                }
                _ => {}
            }
        }
        if let Some(t) = self.regex_type(base, member)? {
            return Ok(t);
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

    /// Whether `member` of the instance `t` of the program's generic type `n`
    /// is a parameter of that and no associated type: `Box<Int>.T`.
    pub(super) fn only_parameter(&self, n: &str, t: Type, member: &str, at: Span) -> bool {
        let generics = match self.generic_types.get(n) {
            Some(Item::Struct(d)) => &d.generics,
            Some(Item::Enum(d)) => &d.generics,
            _ => return false,
        };
        if stdlib::is_library(at) || !generics.iter().any(|g| g.name == member) {
            return false;
        }
        let mut with = self.protocols.iter().filter(|(_, d)| d.assoc.iter().any(|a| a.name == member));
        !with.any(|(p, _)| self.conforms_to(t, p)) && !(member == "Element" && self.conforms_to(t, "Sequence"))
    }

    /// The type that `id` binds to the associated type (or alias) `member`.
    pub(super) fn assoc_binding(&mut self, id: StructId, member: &str) -> Result<Option<Type>> {
        let own = self.nominal_type(id);
        match member {
            "Magnitude" if own.is_numeric() => return Ok(Some(magnitude(own))),
            "Stride" if own.is_numeric() => return Ok(Some(stride(own))),
            _ => {}
        }
        let alias = format!("{}.{member}", self.struct_info(id).name);
        if let Some(t) = self.aliases.get(&alias) {
            return Ok(Some(*t));
        }
        // `enum State { ... }` in the type is its `State`.
        if let Some(nested) = self.struct_ids.get(&alias) {
            return Ok(Some(self.nominal_type(*nested)));
        }
        if let Some(raw) = self.struct_info(id).raw_type
            && member == "RawValue"
        {
            return Ok(Some(raw));
        }
        if let Some(t) = self.copied_param(&self.struct_info(id).name, member) {
            return Ok(Some(t));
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
        if let Some(t) = t.filter(|t| *t != Type::Unknown) {
            self.assoc_bindings.insert(key, t);
        }
        Ok(t)
    }

    /// The error for a library protocol's member that needs the associated
    /// type `member`, which the type being checked does not say.
    pub(super) fn unbound_member(&self, at: Span, member: &str) -> Option<Diagnostic> {
        let id = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx)?;
        if !stdlib::is_library(at) {
            return None;
        }
        let info = self.struct_info(id);
        let base = info.type_args.as_ref().map_or(&info.name, |a| &a.0);
        let declared = self.declared_conforms.get(base)?;
        let all = self.protocol_closure(declared.iter().map(|(p, _)| p.clone()));
        let has = |p: &&String| self.protocols.get(*p).is_some_and(|d| d.assoc.iter().any(|a| a.name == member));
        let proto = all.iter().find(has)?;
        let message = format!("type '{}' does not conform to protocol '{proto}'", info.name);
        Some(
            Diagnostic::error(*self.type_places.get(base)?, message)
                .with_note(format!("protocol requires nested type '{member}'"))
                .with_note(format!("add 'typealias {member} = ...' to '{}'", info.name)),
        )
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
        // (`typealias Pair = (Item, Item)` stands for that.)
        let mut aliases: Vec<(String, TypeRef)> = Vec::new();
        for (n, t) in protos.iter().filter_map(|p| self.protocol_aliases.get(p)).flatten() {
            let t = standins::replaced(t, &aliases);
            aliases.push((n.clone(), t));
        }
        let plain = |t: &TypeRef| standins::replaced(t, &aliases);
        let mut found: Option<TypeRef> = None;
        // `let id = 5`, whose type is that of its value.
        let mut valued: Option<(String, Expr, TypeRef)> = None;
        // The member whose `some P` it is.
        let mut opaque = None;
        // What Swift's own protocols say: the types of `next()` and
        // `makeIterator()`.
        let returned = |name: &str| {
            let mut all = decls.methods.iter().filter(|m| m.name == name && m.params.is_empty());
            all.find_map(|m| m.ret.clone())
        };
        let mut made_iterator = false;
        let iterates = protos.iter().any(|p| p == "IteratorProtocol");
        if iterates && member == "Element" {
            found = returned("next").and_then(|t| match t.kind {
                TypeRefKind::Optional(t, _) => Some(*t),
                _ => None,
            });
        }
        if found.is_none() && protos.iter().any(|p| p == "Sequence") {
            let made = returned("makeIterator");
            made_iterator = made.is_some();
            if member == "Iterator" {
                if made.is_none() && iterates {
                    return Ok(Some(self.nominal_type(id)));
                }
                found = made;
                let mut all = decls.methods.iter().filter(|m| m.name == "makeIterator" && m.params.is_empty());
                opaque = all.find(|m| opaque::is_opaque(m)).cloned();
            }
        }
        for p in &protos {
            let Some(pd) = self.protocols.get(p) else { continue };
            if !pd.assoc.iter().any(|a| a.name == member) {
                continue;
            }
            for f in &pd.funcs {
                let labels = param_labels(f);
                let generic = self.all_generic_methods().filter(|(k, _)| k.0 == id).map(|(_, m)| &m.0);
                let Some(m) = decls
                    .methods
                    .iter()
                    .chain(generic)
                    .find(|m| m.name == f.name && m.kind == f.kind && param_labels(m) == labels && alike(f, m))
                else {
                    continue;
                };
                let pairs = f.params.iter().map(|p| &p.ty).zip(m.params.iter().map(|p| &p.ty));
                let rets = f.ret.iter().zip(m.ret.iter());
                if let Some(t) = pairs.chain(rets).find_map(|(r, h)| match_refs(&plain(r), h, member)) {
                    found = Some(t.clone());
                    opaque = opaque::is_opaque(m).then(|| m.clone());
                    break;
                }
                // `func load() throws(Failure)`
                if let Some(Some(r)) = &f.throws {
                    let kind = match &m.throws {
                        None => TypeRefKind::Name("Never".into()),
                        Some(None) => TypeRefKind::Existential(vec![("Error".into(), m.name_span)], Vec::new()),
                        Some(Some(t)) => t.kind.clone(),
                    };
                    let have = TypeRef { kind, span: m.name_span };
                    if let Some(t) = match_refs(&plain(r), &have, member) {
                        found = Some(t.clone());
                        break;
                    }
                }
            }
            if found.is_some() {
                break;
            }
            for pr in &pd.props {
                let getter = decls.methods.iter().find(|m| m.kind == FuncKind::Getter && m.name == pr.name);
                let have = decls
                    .fields
                    .iter()
                    .find(|f| f.name == pr.name)
                    .and_then(|f| f.ty.as_ref())
                    .or_else(|| getter.and_then(|m| m.ret.as_ref()));
                if have.is_none() && standins::mentions(&pr.ty, member) {
                    let field = decls.fields.iter().find(|f| f.name == pr.name);
                    valued = valued.or(field.and_then(|f| Some((f.name.clone(), f.default.clone()?, plain(&pr.ty)))));
                }
                if let Some(t) = have.and_then(|h| match_refs(&plain(&pr.ty), h, member)) {
                    found = Some(t.clone());
                    opaque = getter.filter(|m| opaque::is_opaque(m)).cloned();
                    break;
                }
            }
            if found.is_some() {
                break;
            }
        }
        let waits = protos.iter().any(|p| p == "AsyncSequence");
        if found.is_none()
            && member == "Element"
            && (made_iterator || waits)
            && let Some(t) = self.assoc_binding(id, if made_iterator { "Iterator" } else { "AsyncIterator" })?
            && t != self.nominal_type(id)
        {
            if t == Type::Unknown {
                return Ok(Some(t));
            }
            if self.member_owner(t).is_none() {
                return Ok(None);
            }
            return self.member_type(t, "Element", Span::default()).map(Some);
        }
        if let (None, Some((name, mut value, written))) = (&found, valued) {
            // (`var all: [Item] { get }`)
            let names = [member.to_string()];
            let part = |cx: &Self, t: Type| {
                let mut bound = HashMap::new();
                _ = unify(&written, t, &names, &mut bound, written.span, &cx.instance_args);
                bound.remove(member)
            };
            let known = self.struct_info(id).fields.iter().find(|f| f.name == name).map(|f| f.ty);
            if let Some(t) = known.filter(|t| *t != Type::Unknown).and_then(|t| part(self, t)) {
                return Ok(Some(t));
            }
            let owner = self.sig_owner.replace(id);
            let t = self.outside_async(|cx| cx.expr(&mut value, None));
            self.sig_owner = owner;
            if let Ok(t) = t
                && !has_unknown(t)
                && t != Type::Nil
                && let Some(t) = part(self, t)
            {
                return Ok(Some(t));
            }
        }
        let Some(tr) = found.or_else(|| self.stated(&protos, member)) else { return Ok(None) };
        let params = self.type_decls[&id].params.clone();
        let saved = std::mem::replace(&mut self.type_params, params);
        let saved_owner = self.sig_owner.replace(id);
        let r = match opaque.filter(|_| opaque::first_opaque(&tr).is_some()) {
            Some(m) => self.member_result(&m, id),
            None => self.resolve_type(&tr),
        };
        self.type_params = saved;
        self.sig_owner = saved_owner;
        r.map(Some)
    }

    /// What the protocols `all` say that the associated type (or alias)
    /// `member` is where a type does not: the same as another, or a default.
    fn stated(&self, all: &[String], member: &str) -> Option<TypeRef> {
        let decls = || all.iter().filter_map(|p| self.protocols.get(p));
        let alias = all.iter().filter_map(|p| self.protocol_aliases.get(p)).flatten().find(|(n, _)| n == member);
        if let Some((_, t)) = alias {
            return Some(t.clone());
        }
        let is_member = |path: &str| path.strip_prefix("Self.").unwrap_or(path) == member;
        let same = decls().flat_map(|d| &d.wheres).find_map(|r| {
            let RequirementKind::Same(t) = &r.kind else { return None };
            if is_member(&r.path()) {
                return Some(t.clone());
            }
            match &t.kind {
                // (`SubSequence.SubSequence == SubSequence` says nothing.)
                TypeRefKind::Name(n) if is_member(n) && !r.path().split('.').any(|n| n == member) => {
                    Some(TypeRef { kind: TypeRefKind::Name(r.path()), span: r.span })
                }
                _ => None,
            }
        });
        if same.is_some() {
            return same;
        }
        // The default of the protocol that inherits from the others with one.
        let defaults: Vec<(&str, &TypeRef)> = decls()
            .filter_map(|d| {
                let a = d.assoc.iter().find(|a| a.name == member)?;
                Some((d.name.as_str(), a.default.as_ref()?))
            })
            .collect();
        let chosen = defaults.iter().find(|(p, t)| {
            let all = self.protocol_closure([p.to_string()]);
            defaults.iter().all(|(q, u)| all.iter().any(|a| a == q) || constraints::text(t) == constraints::text(u))
        });
        chosen.map(|(_, t)| (*t).clone())
    }

    /// Checks `where C.Item: P` and `where C.Item == T` for the bound
    /// type arguments of `what`.
    pub(super) fn check_assoc_reqs(
        &mut self,
        what: &str,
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
                                    format!("{what} requires that '{t}' conform to '{p}'"),
                                ));
                            }
                        }
                    }
                    AssocReq::Inherits(m, mspan, class) => {
                        let t = self.member_type(base, m, *mspan)?;
                        let mut scope = outer.clone();
                        scope.extend(bound.iter().map(|(n, t)| (n.clone(), *t)));
                        let saved = std::mem::replace(&mut self.type_params, scope);
                        let subject = if m.is_empty() { g.name.clone() } else { format!("{}.{m}", g.name) };
                        let class = self.superclass_constraint(&subject, class);
                        self.type_params = saved;
                        let class = class?;
                        if !self.ancestors(t).any(|c| c == class) {
                            let message = format!("{what} requires that '{t}' inherit from '{class}'");
                            return Err(Diagnostic::error(span, message));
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
                        if t.as_value() != other.as_value() {
                            return Err(Diagnostic::error(
                                span,
                                format!("{what} requires the types '{t}' and '{other}' be equivalent"),
                            ));
                        }
                    }
                }
            }
        }
        Ok(())
    }
}
