//! Protocols, conformances and extensions.
//!
//! Everything is resolved statically, like the rest of tinyswift's
//! generics: extensions are merged into the types they extend, protocol
//! extension members are copied into each conforming type (so their bodies
//! are checked and compiled with the concrete `Self`), and a constraint
//! `T: P` is checked against the conformance table when a generic is
//! instantiated. There are no witness tables at run time.

use super::*;

/// Protocols the compiler knows without a declaration.
pub(super) const BUILTIN_PROTOCOLS: [&str; 3] = ["Equatable", "Hashable", "Comparable"];

impl Checker {
    /// Collects protocols, merges extensions into their types and copies
    /// protocol extension members into conforming types. Runs first, on the
    /// raw program.
    pub(super) fn resolve_extensions(&mut self, program: &mut Program) -> Result<()> {
        let mut kept = Vec::new();
        let mut extensions = Vec::new();
        for item in std::mem::take(&mut program.items) {
            match item {
                Item::Protocol(p) => {
                    if self.protocols.contains_key(&p.name)
                        || BUILTIN_PROTOCOLS.contains(&p.name.as_str())
                        || is_builtin(&p.name)
                        || is_builtin_type(&p.name)
                    {
                        return Err(Diagnostic::error(p.name_span, format!("invalid redeclaration of '{}'", p.name)));
                    }
                    self.protocols.insert(p.name.clone(), p);
                }
                Item::Extension(e) => extensions.push(e),
                other => kept.push(other),
            }
        }
        program.items = kept;
        self.user_types = program
            .items
            .iter()
            .filter_map(|i| match i {
                Item::Struct(s) => Some(s.name.clone()),
                Item::Enum(e) => Some(e.name.clone()),
                _ => None,
            })
            .collect();

        // Protocol inheritance must name protocols and must not be circular.
        let names: Vec<String> = self.protocols.keys().cloned().collect();
        for n in &names {
            for (p, span) in &self.protocols[n].parents {
                self.check_protocol_name(p, *span)?;
            }
            let mut seen = HashSet::new();
            let mut stack = vec![n.clone()];
            while let Some(x) = stack.pop() {
                for (p, span) in self.protocols.get(&x).map(|d| d.parents.clone()).unwrap_or_default() {
                    if p == *n {
                        return Err(Diagnostic::error(span, format!("protocol '{n}' refines itself")));
                    }
                    if seen.insert(p.clone()) {
                        stack.push(p);
                    }
                }
            }
        }

        // Which types declare an initializer in their own body: those keep
        // no memberwise initializer, while initializers added by
        // extensions keep it (as in Swift).
        for item in &program.items {
            if let Item::Struct(s) = item
                && s.methods.iter().any(|m| m.kind == FuncKind::Init)
            {
                self.own_init.insert(s.name.clone());
            }
        }

        // Enum raw types and class superclasses may name protocols instead.
        for item in &mut program.items {
            match item {
                Item::Enum(e) => {
                    if let Some(TypeRef { kind: TypeRefKind::Name(n), span }) = &e.raw_type
                        && self.is_protocol_name(n)
                    {
                        e.conforms.insert(0, (n.clone(), *span));
                        e.raw_type = None;
                    }
                }
                Item::Struct(s) if s.is_class => {
                    if let Some((n, span)) = &s.superclass
                        && self.is_protocol_name(n)
                    {
                        s.conforms.insert(0, (n.clone(), *span));
                        s.superclass = None;
                    }
                }
                _ => {}
            }
        }

        // Merge extensions.
        let mut proto_members: HashMap<String, Vec<FuncDecl>> = HashMap::new();
        for ext in extensions {
            if let Some(f) = ext.fields.first() {
                return Err(Diagnostic::error(f.span, "extensions must not contain stored properties"));
            }
            if self.protocols.contains_key(&ext.target) {
                if let Some((_, span)) = ext.conforms.first() {
                    return Err(Diagnostic::error(*span, "extension of protocol cannot have an inheritance clause"));
                }
                if let Some(st) = ext.statics.first() {
                    return Err(Diagnostic::error(
                        st.name_span,
                        "static stored properties not supported in protocol extensions",
                    ));
                }
                proto_members.entry(ext.target.clone()).or_default().extend(ext.methods);
                continue;
            }
            let target = program.items.iter_mut().find_map(|item| match item {
                Item::Struct(s) if s.name == ext.target => Some((&mut s.methods, &mut s.statics, &mut s.conforms)),
                Item::Enum(e) if e.name == ext.target => Some((&mut e.methods, &mut e.statics, &mut e.conforms)),
                _ => None,
            });
            let Some((methods, statics, conforms)) = target else {
                let msg = if is_builtin_type(&ext.target) || BUILTIN_PROTOCOLS.contains(&ext.target.as_str()) {
                    format!("extensions of built-in type '{}' are not supported yet", ext.target)
                } else {
                    format!("cannot find type '{}' in scope", ext.target)
                };
                return Err(Diagnostic::error(ext.target_span, msg));
            };
            methods.extend(ext.methods);
            statics.extend(ext.statics);
            conforms.extend(ext.conforms);
        }

        // Check conformance lists, then give each conforming type the
        // protocol extension members it does not implement itself.
        for item in &mut program.items {
            let (name, methods, conforms) = match item {
                Item::Struct(s) => (&s.name, &mut s.methods, &s.conforms),
                Item::Enum(e) => (&e.name, &mut e.methods, &e.conforms),
                _ => continue,
            };
            let mut seen = HashSet::new();
            for (p, span) in conforms {
                self.check_protocol_name(p, *span)?;
                if !seen.insert(p.clone()) {
                    return Err(Diagnostic::error(
                        *span,
                        format!("redundant conformance of '{name}' to protocol '{p}'"),
                    ));
                }
            }
            let all = self.protocol_closure(conforms.iter().map(|(p, _)| p.clone()));
            self.declared_conforms.insert(name.clone(), conforms.clone());
            for p in &all {
                for m in proto_members.get(p).into_iter().flatten() {
                    let has_own = methods
                        .iter()
                        .any(|x| x.kind == m.kind && x.name == m.name && param_labels(x) == param_labels(m));
                    if !has_own {
                        methods.push(m.clone());
                    }
                }
            }
        }
        Ok(())
    }

    fn is_protocol_name(&self, n: &str) -> bool {
        self.protocols.contains_key(n) || BUILTIN_PROTOCOLS.contains(&n)
    }

    fn check_protocol_name(&self, n: &str, span: Span) -> Result<()> {
        if self.is_protocol_name(n) {
            return Ok(());
        }
        let known_type = is_builtin_type(n) || self.user_types.contains(n);
        if known_type {
            return Err(Diagnostic::error(span, format!("inheritance from non-protocol type '{n}'")));
        }
        Err(Diagnostic::error(span, format!("cannot find type '{n}' in scope")))
    }

    /// The protocols in `ps` and everything they inherit from.
    pub(super) fn protocol_closure(&self, ps: impl IntoIterator<Item = String>) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut stack: Vec<String> = ps.into_iter().collect();
        stack.reverse();
        while let Some(p) = stack.pop() {
            if out.contains(&p) {
                continue;
            }
            if let Some(d) = self.protocols.get(&p) {
                stack.extend(d.parents.iter().rev().map(|(n, _)| n.clone()));
            }
            out.push(p);
        }
        out
    }

    /// Records and checks the conformances type `id` declares.
    pub(super) fn check_conformances(&mut self, id: StructId, decl_name: &str, span: Span) -> Result<()> {
        let Some(declared) = self.declared_conforms.get(decl_name).cloned() else { return Ok(()) };
        let all = self.protocol_closure(declared.iter().map(|(p, _)| p.clone()));
        for p in &all {
            if BUILTIN_PROTOCOLS.contains(&p.as_str()) {
                let t = self.nominal_type(id);
                let span = declared.iter().find(|(n, _)| n == p).map_or(span, |d| d.1);
                return Err(Diagnostic::error(span, format!("conformance of '{t}' to '{p}' is not supported yet"))
                    .with_note("milestone 3 adds synthesized 'Equatable', 'Hashable' and 'Comparable' next"));
            }
        }
        self.conformances.insert(id, all.clone());
        for p in &all {
            self.check_requirements(id, p, span)?;
        }
        Ok(())
    }

    fn check_requirements(&mut self, id: StructId, proto: &str, span: Span) -> Result<()> {
        let decl = self.protocols[proto].clone();
        let t = self.nominal_type(id);
        let tname = self.struct_info(id).name.clone();
        let fail = |what: String| {
            Diagnostic::error(span, format!("type '{tname}' does not conform to protocol '{proto}'"))
                .with_note(format!("protocol requires {what}"))
        };
        let saved = self.type_params.insert("Self".to_string(), t);
        let r = (|| -> Result<()> {
            for f in &decl.funcs {
                let mut want = self.signature(f, None)?;
                if f.kind == FuncKind::Init {
                    want.ret = t;
                }
                let key = (id, member_key(f.kind, &f.name), param_labels(f));
                let what = match f.kind {
                    FuncKind::Init => format!("initializer '{}' with type '{}'", want.display(), func_type(&want)),
                    FuncKind::Static => {
                        format!("static function '{}' with type '{}'", want.display(), func_type(&want))
                    }
                    _ => format!("function '{}' with type '{}'", want.display(), func_type(&want)),
                };
                let Some(have) = self.methods.get(&key) else { return Err(fail(what)) };
                let mutating_ok = f.mutating || !have.owner.is_some_and(|o| o.1) || f.kind == FuncKind::Init;
                if have.params != want.params || have.ret != want.ret || !mutating_ok {
                    return Err(fail(what));
                }
            }
            for p in &decl.props {
                let want = self.resolve_value_type(&p.ty)?;
                let what = format!(
                    "{}property '{}' with type '{want}'{}",
                    if p.is_static { "static " } else { "" },
                    p.name,
                    if p.settable { " { get set }" } else { "" }
                );
                let ok = if p.is_static {
                    let stored = self.statics.get(&(id, p.name.clone())).map(|v| (v.ty, v.mutable));
                    let getter = self.methods.get(&(id, member_key(FuncKind::StaticGetter, &p.name), vec![]));
                    match (stored, getter) {
                        (Some((ty, m)), _) => ty == want && (m || !p.settable),
                        (None, Some(g)) => g.ret == want && !p.settable,
                        _ => false,
                    }
                } else {
                    let field = self.struct_info(id).field(&p.name).map(|(_, f)| (f.ty, f.mutable));
                    let getter = self.methods.get(&(id, member_key(FuncKind::Getter, &p.name), vec![]));
                    let setter =
                        self.methods.keys().any(|(s, k, _)| *s == id && *k == member_key(FuncKind::Setter, &p.name));
                    match (field, getter) {
                        (Some((ty, m)), _) => ty == want && (m || !p.settable),
                        (None, Some(g)) => g.ret == want && (setter || !p.settable),
                        _ => false,
                    }
                };
                if !ok {
                    return Err(fail(what));
                }
            }
            Ok(())
        })();
        match saved {
            Some(s) => self.type_params.insert("Self".to_string(), s),
            None => self.type_params.remove("Self"),
        };
        r
    }

    /// Whether `t` conforms to protocol `p` (built-in or declared).
    pub(super) fn conforms_to(&self, t: Type, p: &str) -> bool {
        match p {
            "Equatable" => return self.is_equatable(t),
            "Hashable" => return self.is_hashable(t),
            "Comparable" => return t.is_numeric() || matches!(t, Type::String | Type::Character),
            _ => {}
        }
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return false };
        let mut c = Some(id);
        while let Some(x) = c {
            if self.conformances.get(&x).is_some_and(|ps| ps.iter().any(|q| q == p)) {
                return true;
            }
            c = self.struct_info(x).superclass;
        }
        false
    }
}

/// `(Int, String) -> Bool`, as Swift prints a function's type.
fn func_type(sig: &FuncSig) -> String {
    let ps: Vec<String> = sig.params.iter().map(|t| t.to_string()).collect();
    let ret = if sig.ret == Type::Void { "()".to_string() } else { sig.ret.to_string() };
    format!("({}) -> {ret}", ps.join(", "))
}
