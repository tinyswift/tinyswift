//! `-> some P`: the type behind it comes from what the function returns.
//! For a generic function or a member of a generic type that is another one
//! for each instance.

use super::*;

/// A function whose result type is still to infer from its body.
#[derive(Clone)]
pub(super) struct Work {
    f: FuncDecl,
    owner: Option<(StructId, bool)>,
    /// What the type parameters around it stand for.
    params: HashMap<String, Type>,
    /// Whether the type's other bodies are checked already, or about to be.
    pub(super) waiting: bool,
    /// Whether its body is being looked at.
    open: bool,
}

impl Work {
    pub(super) fn new(f: &FuncDecl, owner: Option<(StructId, bool)>) -> Work {
        Work { f: f.clone(), owner, params: HashMap::new(), waiting: false, open: false }
    }
}

/// True if `f` returns `some P`, or a tuple, array or the like of them.
pub(super) fn is_opaque(f: &FuncDecl) -> bool {
    f.ret.as_ref().is_some_and(|t| first_opaque(t).is_some())
}

/// The types that `t` has in it, if results may have `some P` there.
fn parts(t: &TypeRef) -> Vec<&TypeRef> {
    match &t.kind {
        TypeRefKind::Optional(x, _) | TypeRefKind::Array(x) => vec![x],
        TypeRefKind::Dict(k, v) => vec![k, v],
        TypeRefKind::Tuple(ts) => ts.iter().map(|(_, t)| t).collect(),
        _ => Vec::new(),
    }
}

/// The first `some P` in `t`.
pub(super) fn first_opaque(t: &TypeRef) -> Option<&TypeRef> {
    match &t.kind {
        TypeRefKind::Opaque(..) => Some(t),
        _ => parts(t).into_iter().find_map(first_opaque),
    }
}

/// The protocols of each `some P` in `t`.
pub(super) fn protocols(t: &TypeRef) -> Vec<&(String, Span)> {
    match &t.kind {
        TypeRefKind::Opaque(protos, _) => protos.iter().collect(),
        _ => parts(t).into_iter().flat_map(protocols).collect(),
    }
}

/// The type of a result that is written `r` if a value of type `t` is
/// returned: for `(some P)?` an optional one.
pub(super) fn shaped(r: &TypeRef, t: Type) -> Type {
    match &r.kind {
        TypeRefKind::Optional(..) if t == Type::Nil => t,
        TypeRefKind::Optional(x, _) => Type::optional(shaped(x, t.optional_inner().unwrap_or(t))),
        TypeRefKind::Tuple(rs) => match t.tuple_elems() {
            Some(ts) if ts.len() == rs.len() => {
                Type::tuple(rs.iter().zip(ts).map(|((n, r), (m, t))| (n.clone().or(m), shaped(r, t))).collect())
            }
            _ => t,
        },
        _ => t,
    }
}

impl Checker {
    /// The key of a function in `opaque`: its symbol, its type, and what the
    /// type parameters stand for.
    fn opaque_key(&self, symbol: &str, owner: Option<(StructId, bool)>) -> String {
        let mut params: Vec<_> = self.type_params.iter().map(|(n, t)| format!("|{n}={t}")).collect();
        params.sort();
        let owner = owner.map(|(id, _)| format!("{id:?}")).unwrap_or_default();
        format!("{symbol}|{owner}{}", params.concat())
    }

    /// The type behind the opaque result of `f`, `Unknown` before the body's
    /// return statements are known.
    pub(super) fn opaque_result(
        &mut self,
        f: &FuncDecl,
        owner: Option<(StructId, bool)>,
        symbol: &str,
    ) -> Result<Type> {
        let key = self.opaque_key(symbol, owner);
        if let Some(t) = self.opaque.get(&key) {
            return Ok(*t);
        }
        // (With placeholders only the shape of the signature matters.)
        if self.type_params.is_empty() || !self.placeholders.is_empty() || self.opaque_open.contains(&key) {
            return Ok(Type::Unknown);
        }
        // (A member of a new instance: see `note_opaque`.)
        if self.filling || !self.ready {
            return Ok(Type::Unknown);
        }
        self.infer_result(&Work { f: f.clone(), owner, params: self.type_params.clone(), waiting: false, open: false })?
    }

    /// Notes which of `methods`, those of the new instance `id`, have an
    /// opaque result.
    pub(super) fn note_opaque(&mut self, id: StructId, methods: &[FuncDecl]) {
        for m in methods.iter().filter(|m| is_opaque(m)) {
            let params = self.member_params(m, &self.type_params);
            let work = Work { f: m.clone(), owner: Some((id, m.mutating)), params, waiting: false, open: false };
            self.opaque_members.insert(m.symbol.clone(), work);
        }
    }

    /// The type of the checked expression `e`, which is not known if it is
    /// the first use of a member of an instance with an opaque result.
    pub(super) fn settle_opaque(&mut self, e: &mut Expr) -> Result<Type> {
        let ExprKind::Call { target: CallTarget::Func(symbol) | CallTarget::Method { symbol, .. }, .. } = &e.kind
        else {
            return Ok(Type::Unknown);
        };
        let symbol = symbol.clone();
        let Some(work) = self.opaque_members.get(&symbol).cloned() else { return Ok(Type::Unknown) };
        if work.open {
            // Its own body calls it.
            return Ok(Type::Unknown);
        }
        self.opaque_members.get_mut(&symbol).unwrap().open = true;
        let found = self.infer_result(&work);
        if let Some(work) = self.opaque_members.get_mut(&symbol) {
            work.open = false;
        }
        let t = found??;
        self.set_result(&symbol, t);
        if let Some(Work { f, owner, params, waiting: true, .. }) = self.opaque_members.remove(&symbol) {
            self.pending.push((f, params, owner));
        }
        e.ty = t;
        Ok(t)
    }

    /// The type behind the opaque result of the member `m` of `id`, for an
    /// associated type; not known yet before all types are.
    pub(super) fn member_result(&mut self, m: &FuncDecl, id: StructId) -> Result<Type> {
        let owner = Some((id, m.mutating));
        let sig = self.signature(m, owner)?;
        if !self.ready || self.filling {
            return Ok(sig.ret);
        }
        let mut t = sig.ret;
        if t == Type::Unknown {
            let work = Work { f: m.clone(), owner, params: self.type_params.clone(), waiting: false, open: false };
            let Ok(found) = self.infer_result(&work)? else { return Ok(t) };
            t = found;
        }
        self.set_result(&sig.symbol, t);
        Ok(t)
    }

    /// Whether an associated type of `id` is the opaque result of a member
    /// whose type is not known yet.
    pub(super) fn awaits_opaque(&mut self, id: StructId, protos: &[String]) -> Result<bool> {
        let mut names: Vec<String> = protos
            .iter()
            .filter_map(|p| self.protocols.get(p))
            .flat_map(|p| p.assoc.iter().map(|a| a.name.clone()))
            .collect();
        if protos.iter().any(|p| p == "Sequence") {
            names.push("Iterator".into());
        }
        for name in names {
            if self.assoc_binding(id, &name)? == Some(Type::Unknown) {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Finds the types behind the opaque results that are associated types of
    /// the new instance `id`, and what its members' types say with them.
    pub(super) fn settle_members(&mut self, id: StructId) -> Result<()> {
        let Some(protos) = self.conformances.get(&id).cloned() else { return Ok(()) };
        let vague = |sig: &FuncSig| sig.params.iter().chain([&sig.ret]).any(|t| t.mentions(Type::Unknown));
        let is_new = |s: &Self, sig: &FuncSig| vague(sig) && !s.opaque_members.contains_key(&sig.symbol);
        if self.awaits_opaque(id, &protos)? {
            return Ok(());
        }
        let Some(decls) = self.type_decls.get(&id) else { return Ok(()) };
        let (methods, params) = (decls.methods.clone(), decls.params.clone());
        for m in methods.iter().filter(|m| is_opaque(m)) {
            let known = self.methods.values().chain(self.all_sigs.values()).find(|sig| {
                sig.decl == m.name_span && sig.owner.is_some_and(|(o, _)| o == id) && sig.ret != Type::Unknown
            });
            let Some(symbol) = known.map(|sig| sig.symbol.clone()) else { continue };
            if let Some(Work { f, owner, params, waiting: true, .. }) = self.opaque_members.remove(&symbol) {
                self.pending.push((f, params, owner));
            }
        }
        for m in methods.iter().filter(|m| !is_opaque(m)) {
            let owner = Some((id, m.mutating));
            let known = self.methods.values().chain(self.all_sigs.values());
            let mut known = known.filter(|sig| sig.owner.is_some_and(|(o, _)| o == id));
            if !known.any(|sig| sig.decl == m.name_span && is_new(self, sig)) {
                continue;
            }
            let saved = std::mem::replace(&mut self.type_params, params.clone());
            let sig = self.signature(m, owner);
            self.type_params = saved;
            let FuncSig { symbol, params, ret, .. } = sig?;
            let all = self.funcs.values_mut().chain(self.methods.values_mut()).chain(self.all_sigs.values_mut());
            for sig in all.chain(self.method_overloads.values_mut().flatten()).filter(|sig| sig.symbol == symbol) {
                (sig.params, sig.ret) = (params.clone(), ret);
            }
        }
        Ok(())
    }

    /// What the type parameters around the member `m` stand for: `params`,
    /// without the names that only its type's own members know.
    pub(super) fn member_params(&self, m: &FuncDecl, params: &HashMap<String, Type>) -> HashMap<String, Type> {
        let mut params = params.clone();
        if self.default_of.contains_key(&m.name_span.start) {
            // `Pair(self, self)` in a protocol's extension makes another.
            params.retain(|n, t| match *t {
                Type::Struct(id) | Type::Class(id) | Type::Enum(id) => {
                    let args = &self.struct_info(id).type_args;
                    !args.as_ref().is_some_and(|(name, _)| name == n || name.rsplit('.').next() == Some(n))
                }
                _ => true,
            });
        }
        params
    }

    /// Gives the function `symbol` its result type.
    fn set_result(&mut self, symbol: &str, t: Type) {
        let known = self.funcs.values_mut().chain(self.methods.values_mut()).chain(self.all_sigs.values_mut());
        for sig in known.chain(self.method_overloads.values_mut().flatten()) {
            if sig.symbol == symbol {
                sig.ret = t;
            }
        }
    }

    /// Infers the underlying types of pending `some P` results by checking
    /// copies of their bodies, repeating while that makes progress (one
    /// opaque function may return another's result). With `last`, a body
    /// that still fails reports its error.
    pub(super) fn infer_opaque(&mut self, last: bool) -> Result<()> {
        loop {
            let mut progress = false;
            let mut first_err = None;
            for work in std::mem::take(&mut self.opaque_pending) {
                match self.infer_result(&work)? {
                    Ok(t) => {
                        let params = std::mem::replace(&mut self.type_params, work.params.clone());
                        let symbol = self.signature(&work.f, work.owner)?.symbol;
                        self.type_params = params;
                        self.set_result(&symbol, t);
                        progress = true;
                    }
                    Err(d) => {
                        first_err.get_or_insert(d);
                        self.opaque_pending.push(work);
                    }
                }
            }
            if !progress || self.opaque_pending.is_empty() {
                return match first_err {
                    Some(e) if last => Err(e),
                    _ => Ok(()),
                };
            }
        }
    }

    /// The type that the body of `work` returns, noted in `opaque`. The
    /// inner error may go away once more is known.
    fn infer_result(&mut self, work: &Work) -> Result<Result<Type>> {
        let Work { f, owner, params, .. } = work;
        let mut body = f.clone();
        let outer = self.scopes.split_off(1);
        let saved = (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth);
        let saved_params = std::mem::replace(&mut self.type_params, params.clone());
        let closures = std::mem::take(&mut self.closures);
        let filling = std::mem::replace(&mut self.filling, false);
        let open = self.opaque_open.len();
        let saved_ret = self.infer_ret.replace(None);
        let saved_shape = std::mem::replace(&mut self.infer_shape, f.ret.clone());
        // (`signature` finds it open.)
        self.opaque_open.push(String::new());
        let mut r = self.open_body(&mut body, *owner);
        if let Err(d) = &mut r
            && d.message == MISMATCHED_RESULTS
        {
            d.span = f.name_span;
        }
        let found = std::mem::replace(&mut self.infer_ret, saved_ret).flatten();
        self.infer_shape = saved_shape;
        let key = std::mem::take(&mut self.opaque_open[open]);
        self.opaque_open.truncate(open);
        self.scopes.truncate(1);
        self.scopes.extend(outer);
        (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth) = saved;
        self.closures = closures;
        self.filling = filling;
        let span = f.ret.as_ref().map(|r| r.span).unwrap_or(f.name_span);
        let r = match (r, found) {
            (Ok(()), Some((t, tspan))) if t != Type::Unknown && t != Type::Nil => {
                // (`some P<Output>` names the associated types of the owner.)
                let around = self.sig_owner;
                self.sig_owner = owner.map(|(id, _)| id).or(around);
                let checked = self.check_opaque(&f.name, f.ret.as_ref().unwrap(), t, tspan);
                self.sig_owner = around;
                checked.map(|()| {
                    self.opaque.insert(key, t);
                    Ok(t)
                })
            }
            (Ok(()), None) => Err(Diagnostic::error(
                span,
                "function declares an opaque return type, but has no return statements in its body from which to infer an underlying type",
            )),
            (r, _) => Ok(Err(r
                .err()
                .unwrap_or_else(|| Diagnostic::error(span, "cannot infer the underlying type of this opaque result")))),
        };
        self.type_params = saved_params;
        r
    }

    /// Checks the body, whose own result is not known while that happens.
    fn open_body(&mut self, f: &mut FuncDecl, owner: Option<(StructId, bool)>) -> Result<()> {
        let mut plain = f.clone();
        plain.ret = None;
        let symbol = self.signature(&plain, owner)?.symbol;
        let key = self.opaque_key(&symbol, owner);
        *self.opaque_open.last_mut().unwrap() = key;
        self.func_body(f, owner)
    }

    /// Checks that `t`, what `name` returns or is, is what its `some P`,
    /// `ret`, says.
    pub(super) fn check_opaque(&mut self, name: &str, ret: &TypeRef, t: Type, span: Span) -> Result<()> {
        let TypeRefKind::Opaque(protos, same) = &ret.kind else {
            let inner: Vec<Type> = match t {
                _ if first_opaque(ret).is_none() => return Ok(()),
                Type::Dict(_) => t.dict_types().map(|(k, v)| vec![k, v]).unwrap_or_default(),
                _ => match t.tuple_elems() {
                    Some(ts) => ts.into_iter().map(|(_, t)| t).collect(),
                    None => t.optional_inner().or(t.array_elem()).into_iter().collect(),
                },
            };
            let parts = parts(ret);
            if parts.len() != inner.len() {
                let message = format!("cannot convert return expression of type '{t}' to the result type of '{name}'");
                return Err(Diagnostic::error(span, message));
            }
            return parts.into_iter().zip(inner).try_for_each(|(r, t)| self.check_opaque(name, r, t, span));
        };
        for (p, _) in protos {
            if !self.conforms_to(t, p) {
                return Err(Diagnostic::error(span, format!("return type '{t}' does not conform to protocol '{p}'"))
                    .with_note("the function's result type is opaque ('some')"));
            }
        }
        for r in same {
            if let AssocReq::Inherits(_, at, class) = r {
                let class = self.superclass_constraint("some", class)?;
                if !self.ancestors(t).any(|c| c == class) {
                    let message = format!("return type of '{name}' requires that '{t}' inherit from '{class}'");
                    return Err(Diagnostic::error(*at, message));
                }
            }
            let AssocReq::Same(m, at, tr) = r else { continue };
            let (have, want) = (self.member_type(t, m, *at)?, self.resolve_type(tr)?);
            if have != want {
                let message = format!("return type of '{name}' requires the types '{have}' and '{want}' be equivalent");
                return Err(Diagnostic::error(*at, message));
            }
        }
        Ok(())
    }
}
