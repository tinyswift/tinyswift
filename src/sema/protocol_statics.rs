//! `show(.warning)` for a `func show<S: Style>(_ s: S)`: static members of
//! the extensions of a protocol that say which type `Self` is.
//!
//! `extension Style where Self == Warning { static var warning: Warning }` is
//! a member of `Warning`, so `.warning` becomes `Warning.warning`. In
//! `static func framed<T>(_ t: T) -> Self where Self == Framed<T>` only a
//! call says the type: the method becomes a function with `Self` as one more
//! generic parameter, and `.framed(1)` a call of that.

use super::*;

/// What the function for the generic method `method` of an extension of
/// `protocol` is called.
fn lifted(protocol: &str, method: &str) -> String {
    format!("$static.{protocol}.{method}")
}

/// Which `Self` the member `m` of the extension `ext` says it is for.
fn self_type(ext: &ExtensionDecl, m: &FuncDecl) -> Option<TypeRef> {
    ext.requires.iter().chain(&m.requires).find_map(|r| match &r.kind {
        RequirementKind::Same(t) if r.name == "Self" && r.member.is_none() => Some(t.clone()),
        _ => None,
    })
}

impl Checker {
    /// Finds these members, and makes functions of the generic ones.
    pub(super) fn find_protocol_statics(&mut self, program: &mut Program) {
        let mut made = Vec::new();
        let protocols: HashSet<String> = program
            .items
            .iter()
            .filter_map(|i| match i {
                Item::Protocol(p) => Some(p.name.clone()),
                _ => None,
            })
            .collect();
        for item in &mut program.items {
            let Item::Extension(ext) = item else { continue };
            if !protocols.contains(&ext.target) {
                continue;
            }
            let mut i = 0;
            while i < ext.methods.len() {
                let m = &ext.methods[i];
                i += 1;
                if !matches!(m.kind, FuncKind::Static | FuncKind::StaticGetter) {
                    continue;
                }
                let Some(t) = self_type(ext, m) else { continue };
                let open = |g: &GenericParam| standins::mentions(&t, &g.name);
                if !m.generics.iter().any(open) {
                    let all = self.protocol_statics.entry((ext.target.clone(), m.name.clone())).or_default();
                    all.push(t);
                    continue;
                }
                if !ext.requires.is_empty() || m.requires.len() != 1 {
                    continue;
                }
                i -= 1;
                let mut f = ext.methods.remove(i);
                let at = f.requires.remove(0).span;
                self.protocol_statics.entry((ext.target.clone(), f.name.clone())).or_default();
                f.name = lifted(&ext.target, &f.name);
                f.kind = FuncKind::Normal;
                f.generics.push(GenericParam {
                    name: "Self".into(),
                    span: at,
                    constraints: Vec::new(),
                    assoc_reqs: vec![AssocReq::Same(String::new(), at, t)],
                    noncopyable: false,
                });
                made.push(Item::Func(f));
            }
        }
        program.items.extend(made);
    }

    /// Gives the `.member` that `e` starts with the type that an extension
    /// of one of `protocols`, or of what these inherit from, says it is of.
    pub(super) fn protocol_static(&mut self, e: &mut Expr, protocols: impl Iterator<Item = String>) -> bool {
        let Some((head, _)) = chain_start(e) else { return false };
        let (name, at) = match &head.kind {
            ExprKind::ImplicitMember(name, at) | ExprKind::Call { callee: Callee::ImplicitMember(name, at), .. } => {
                (name.clone(), *at)
            }
            _ => return false,
        };
        for p in self.protocol_closure(protocols) {
            let f = lifted(&p, &name);
            if let ExprKind::Call { callee, .. } = &mut head.kind
                && self.generic_funcs.contains_key(&f)
            {
                *callee = Callee::Name(f, at);
                return true;
            }
            for t in self.protocol_statics.get(&(p, name.clone())).cloned().unwrap_or_default() {
                let Ok(t) = self.resolve_type(&t) else { continue };
                let Some(id) = self.member_owner(t) else { continue };
                let base = Box::new(Expr::new(ExprKind::Name(self.struct_info(id).name.clone()), at));
                match &mut head.kind {
                    ExprKind::Call { callee, .. } => *callee = Callee::Method(base, name, at),
                    kind => *kind = ExprKind::Member(base, name, at),
                }
                return true;
            }
        }
        false
    }

    /// The same for an `e` that is to be a `t`: an `any P`, or a type that
    /// has no such member itself.
    pub(super) fn conforming_static(&mut self, e: &mut Expr, t: Type) -> bool {
        if self.protocol_statics.is_empty() {
            return false;
        }
        let t = t.without_optionals();
        if let Some(ps) = t.existential_protos() {
            return self.protocol_static(e, ps.into_iter());
        }
        let Some(id) = self.member_owner(t) else { return false };
        let Some((head, _)) = chain_start(e) else { return false };
        let ExprKind::Call { callee: Callee::ImplicitMember(name, _), .. } = &head.kind else { return false };
        if self.methods.keys().any(|(i, n, _)| *i == id && n == name)
            || self.struct_info(id).cases.iter().any(|c| c.name == *name)
        {
            return false;
        }
        let known: Vec<String> = self.protocol_statics.keys().filter(|(_, n)| n == name).map(|k| k.0.clone()).collect();
        let ps: Vec<String> = known.into_iter().filter(|p| self.conforms_to(t, p)).collect();
        self.protocol_static(e, ps.into_iter())
    }
}
