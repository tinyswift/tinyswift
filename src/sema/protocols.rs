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
pub(super) const BUILTIN_PROTOCOLS: [&str; 10] = [
    "Equatable",
    "Hashable",
    "Comparable",
    "CustomStringConvertible",
    "Sequence",
    "IteratorProtocol",
    "Sendable",
    "CaseIterable",
    "BitwiseCopyable",
    "AnyObject",
];

/// Those whose extensions give members to the types that conform to them.
pub(super) const EXTENDED_PROTOCOLS: [&str; 6] =
    ["Equatable", "Hashable", "Comparable", "CustomStringConvertible", "Sequence", "IteratorProtocol"];

/// `Collection` and the library's protocols that refine it.
pub(crate) const COLLECTIONS: [&str; 6] = [
    "Collection",
    "BidirectionalCollection",
    "RandomAccessCollection",
    "MutableCollection",
    "RangeReplaceableCollection",
    "StringProtocol",
];

/// Whether built-in types conform to `p` where the library declares it.
fn in_library(p: &str) -> bool {
    COLLECTIONS.contains(&p)
        || constraints::NUMBER_PROTOCOLS.contains(&p)
        || matches!(p, "ExpressibleByIntegerLiteral" | "ExpressibleByFloatLiteral")
}

/// What enums with raw values conform to.
const RAW: &str = "RawRepresentable";

/// Library types that tasks may share.
const SHARED_HANDLES: [&str; 17] = [
    "Atomic",
    "__AsyncLet",
    "__VoidAsyncLet",
    "__ThrowingAsyncLet",
    "__ThrowingVoidAsyncLet",
    "Task",
    "__VoidTask",
    "__ThrowingTask",
    "__ThrowingVoidTask",
    "__Continuation",
    "__VoidContinuation",
    "__ThrowingContinuation",
    "__VoidThrowingContinuation",
    "AsyncStream",
    "__AsyncStreamContinuation",
    "AsyncThrowingStream",
    "__AsyncThrowingStreamContinuation",
];

impl Checker {
    /// `d[k, default: object].change()`, where a protocol's extension has the
    /// mutating method `change`: the object goes into the dictionary, although
    /// calling its method doesn't change what `d[k]` is.
    pub(super) fn touch_default(&mut self, e: &mut Expr) {
        let ExprKind::Call { callee: Callee::Method(base, name, _), .. } = &mut e.kind else { return };
        if !matches!(base.kind, ExprKind::DictDefault(..)) {
            return;
        }
        let Ok(Type::Class(id)) = self.expr(&mut base.clone(), None) else { return };
        let mut class = Some(id);
        while let Some(id) = class {
            if self.class_changers.contains(&(id, name.clone())) {
                break;
            }
            class = self.struct_info(id).superclass;
        }
        if class.is_some() {
            let span = base.span;
            let place = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
            let value = Expr::new(ExprKind::InOut(Box::new(place)), span);
            base.kind = ExprKind::Call {
                callee: Callee::Name("__tsTouched".into(), span),
                args: vec![Arg { label: None, value }],
                target: CallTarget::Unresolved,
            };
        }
    }

    /// Collects protocols, merges extensions into their types and copies
    /// protocol extension members into conforming types. Runs first, on the
    /// raw program.
    pub(super) fn resolve_extensions(&mut self, program: &mut Program) -> Result<()> {
        let mut kept = Vec::new();
        let mut extensions = Vec::new();
        let mut conditional = Vec::new();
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
                Item::Extension(e) if e.copyable_where.is_some() => conditional.push(e),
                Item::Extension(e) => extensions.push(e),
                other => kept.push(other),
            }
        }
        program.items = kept;
        for e in conditional {
            let decl = program.items.iter().find_map(|i| match i {
                Item::Struct(s) if s.name == e.target && !s.is_class => {
                    Some((s.noncopyable, s.generics.clone(), s.methods.iter().find(|m| m.kind == FuncKind::Deinit)))
                }
                Item::Enum(d) if d.name == e.target => Some((d.noncopyable, d.generics.clone(), None)),
                _ => None,
            });
            let Some((noncopyable, generics, deinit)) = decl else {
                return Err(Diagnostic::error(
                    e.target_span,
                    format!("conditional 'Copyable' conformance requires a generic struct or enum, not '{}'", e.target),
                ));
            };
            if !noncopyable {
                return Err(Diagnostic::error(
                    e.target_span,
                    format!("redundant conformance of '{}' to 'Copyable'", e.target),
                ));
            }
            if let Some(d) = deinit {
                return Err(Diagnostic::error(
                    d.name_span,
                    format!(
                        "deinitializer cannot be declared in generic struct '{}' that conforms to 'Copyable'",
                        e.target
                    ),
                ));
            }
            let params = e.copyable_where.unwrap();
            for (p, span) in &params {
                match generics.iter().find(|g| g.name == *p) {
                    Some(g) if g.noncopyable => {}
                    Some(_) => {
                        return Err(Diagnostic::error(*span, format!("generic parameter '{p}' is already 'Copyable'")));
                    }
                    None => return Err(Diagnostic::error(*span, format!("cannot find type '{p}' in scope"))),
                }
            }
            if self.conditional_copyable.insert(e.target.clone(), params.into_iter().map(|p| p.0).collect()).is_some() {
                return Err(Diagnostic::error(
                    e.target_span,
                    format!("redundant conformance of '{}' to 'Copyable'", e.target),
                ));
            }
        }
        for ext in &extensions {
            if builtin_extensions::is_extendable(&ext.target) && self.extended_builtins.insert(ext.target.clone()) {
                program.items.push(Item::Struct(builtin_extensions::stand_in(ext)));
            }
        }
        // `extension Comparable { ... }` is about these types, too.
        let of_protocols: Vec<&ExtensionDecl> =
            extensions.iter().filter(|e| self.gives_members(&e.target) && for_builtins(e)).collect();
        for name in builtin_extensions::IN_ANY {
            if let Some(ext) = of_protocols.iter().find(|e| builtin_extensions::conforms_already(name, &e.target))
                && self.extended_builtins.insert(name.to_string())
            {
                program.items.push(Item::Struct(builtin_extensions::without_members(name, ext.target_span)));
            }
        }
        // An `Any` tells types apart by their numbers, as if each had an
        // extension.
        if let Some(span) = program.any {
            for name in builtin_extensions::IN_ANY {
                if self.extended_builtins.insert(name.to_string()) {
                    program.items.push(Item::Struct(builtin_extensions::without_members(name, span)));
                }
            }
        }
        self.user_types = program
            .items
            .iter()
            .filter_map(|i| match i {
                Item::Struct(s) => Some(s.name.clone()),
                Item::Enum(e) => Some(e.name.clone()),
                _ => None,
            })
            .collect();

        self.user_classes = (program.items.iter())
            .filter_map(|i| match i {
                Item::Struct(s) if s.is_class => Some(s.name.clone()),
                _ => None,
            })
            .collect();

        for i in &program.items {
            let Item::Struct(s) = i else { continue };
            if let (true, Some((up, _))) = (s.is_class, &s.superclass)
                && self.user_classes.contains(up)
            {
                self.class_types.superclasses.insert(s.name.clone(), up.clone());
            }
        }
        for i in &program.items {
            if let Item::Struct(s) = i
                && s.is_class
            {
                let of_type =
                    |f: &&FuncDecl| matches!(f.kind, FuncKind::Static | FuncKind::StaticGetter | FuncKind::Init);
                let members = s.methods.iter().filter(of_type).cloned().collect();
                self.class_types.members.insert(s.name.clone(), members);
            }
        }

        // Protocol inheritance must name protocols and must not be circular.
        let mut names: Vec<String> = self.protocols.keys().cloned().collect();
        names.sort_by_key(|n| (self.protocols[n].name_span.start, n.clone()));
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

        // `typealias Pair = (Item, Item)` in a protocol or its extension.
        for item in std::mem::take(&mut program.items) {
            match item {
                Item::TypeAlias { name, ty, .. }
                    if name.rsplit_once('.').is_some_and(|(p, _)| self.protocols.contains_key(p)) =>
                {
                    let (p, alias) = name.rsplit_once('.').unwrap();
                    self.protocol_aliases.entry(p.to_string()).or_default().push((alias.to_string(), ty));
                }
                item => program.items.push(item),
            }
        }
        self.check_protocol_requirements(&names)?;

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

        // A protocol's extension gives its initializers to every class.
        for e in extensions.iter().filter(|e| self.protocols.contains_key(&e.target)) {
            let inits = e.methods.iter().filter(|m| m.kind == FuncKind::Init);
            self.given_inits.extend(inits.map(|m| m.name_span.start));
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
                    if let Some(raw) = &e.raw_type
                        && !e.conforms.iter().any(|(p, _)| p == RAW)
                        && self.is_library_protocol(RAW)
                    {
                        e.conforms.push((RAW.into(), raw.span));
                    }
                }
                Item::Struct(s) if s.is_class => {
                    if let Some((n, span)) = &s.superclass
                        && self.is_protocol_name(n)
                    {
                        if !s.superclass_args.is_empty() {
                            let message = "cannot inherit from protocol type with generic argument";
                            return Err(Diagnostic::error(s.name_span, format!("{message} '{n}'")));
                        }
                        s.conforms.insert(0, (n.clone(), *span));
                        s.superclass = None;
                    }
                }
                _ => {}
            }
        }

        self.separate(program, &mut extensions);

        let classes: HashSet<String> = (program.items.iter())
            .filter_map(|item| match item {
                Item::Struct(s) if s.is_class && !s.is_actor => Some(s.name.clone()),
                _ => None,
            })
            .collect();
        // Merge extensions.
        let mut proto_members: HashMap<String, Vec<FuncDecl>> = HashMap::new();
        for item in &mut program.items {
            let (name, generics, methods) = match item {
                Item::Struct(s) => (&s.name, &s.generics, &mut s.methods),
                Item::Enum(e) => (&e.name, &e.generics, &mut e.methods),
                _ => continue,
            };
            for m in methods {
                self.check_requirement_names(&mut m.requires, name, Some(generics), &m.generics)?;
            }
        }
        for mut ext in extensions {
            if let Some(f) = ext.fields.first() {
                return Err(Diagnostic::error(f.span, "extensions must not contain stored properties"));
            }
            builtin_extensions::check_members(&ext)?;
            if ext.target == "Sendable" && !self.protocols.contains_key("Sendable") {
                return Err(Diagnostic::error(ext.target_span, "cannot extend protocol 'Sendable'"));
            }
            if self.protocols.contains_key(&ext.target) || self.gives_members(&ext.target) {
                if let Some((_, span)) = ext.conforms.first() {
                    return Err(Diagnostic::error(*span, "extension of protocol cannot have an inheritance clause"));
                }
                if let Some(st) = ext.statics.first() {
                    return Err(Diagnostic::error(
                        st.name_span,
                        "static stored properties not supported in protocol extensions",
                    ));
                }
                self.constrain(&mut ext, None)?;
                self.proto_ext_members.entry(ext.target.clone()).or_default().extend(ext.methods.iter().cloned());
                self.default_of.extend(ext.methods.iter().map(|m| (m.name_span.start, ext.target.clone())));
                proto_members.entry(ext.target.clone()).or_default().extend(ext.methods);
                continue;
            }
            let target = program.items.iter_mut().find_map(|item| match item {
                Item::Struct(s) if s.name == ext.target => {
                    Some((&mut s.methods, &mut s.statics, &mut s.conforms, &s.generics))
                }
                Item::Enum(e) if e.name == ext.target => {
                    Some((&mut e.methods, &mut e.statics, &mut e.conforms, &e.generics))
                }
                _ => None,
            });
            let Some((methods, statics, conforms, generics)) = target else {
                let msg = if is_builtin_type(&ext.target) || BUILTIN_PROTOCOLS.contains(&ext.target.as_str()) {
                    format!("extensions of built-in type '{}' are not supported yet", ext.target)
                } else {
                    format!("cannot find type '{}' in scope", ext.target)
                };
                return Err(Diagnostic::error(ext.target_span, msg));
            };
            self.constrain(&mut ext, Some(generics))?;
            if classes.contains(&ext.target)
                && let Some(f) = (ext.methods.iter())
                    .find(|m| m.kind == FuncKind::Init && !self.convenience_spans.contains(&m.name_span.start))
                    .filter(|m| !stdlib::is_library(m.name_span))
            {
                let text = format!(
                    "designated initializer cannot be declared in an extension of '{}'; did you mean this to be a convenience initializer?",
                    ext.target
                );
                return Err(Diagnostic::error(f.name_span, text));
            }
            methods.extend(ext.methods);
            statics.extend(ext.statics);
            conforms.extend(ext.conforms);
        }

        // Check conformance lists, then give each conforming type the
        // protocol extension members it does not implement itself.
        for item in &mut program.items {
            // Synthesize `==` for `Equatable` structs and enums with
            // associated values that do not write their own.
            let has_eq = |ms: &[FuncDecl]| {
                ms.iter().any(|m| m.kind == FuncKind::Static && m.name == "==" && m.params.len() == 2)
            };
            let conforms = match item {
                Item::Struct(s) => s.conforms.clone(),
                Item::Enum(e) => e.conforms.clone(),
                _ => continue,
            };
            let type_name = match item {
                Item::Struct(s) => s.name.clone(),
                Item::Enum(e) => e.name.clone(),
                _ => continue,
            };
            let eq_requires = self.condition(&type_name, &conforms, "Equatable");
            let all = self.protocol_closure(conforms.into_iter().map(|(p, _)| p));
            let compares_raw = self.compares_raw(item, &all);
            let wants_eq = !compares_raw && all.iter().any(|p| p == "Equatable");
            match item {
                Item::Struct(s) if self.extended_builtins.contains(&s.name) => {}
                Item::Struct(s) if wants_eq && !s.is_class && !has_eq(&s.methods) => {
                    // (What stores a `lazy` property does not count.)
                    let fields: Vec<_> = s.fields.iter().filter(|f| !f.name.starts_with(LAZY)).cloned().collect();
                    let mut f = synthesized_eq(&s.name, &fields, None, s.name_span);
                    f.requires = eq_requires;
                    s.methods.push(f);
                    self.synthesized_eq.insert(s.name.clone());
                }
                Item::Enum(e) if wants_eq && e.cases.iter().any(|c| !c.payload.is_empty()) && !has_eq(&e.methods) => {
                    let mut f = synthesized_eq(&e.name, &[], Some(&e.cases), e.name_span);
                    f.requires = eq_requires;
                    e.methods.push(f);
                    self.synthesized_eq.insert(e.name.clone());
                }
                _ => {}
            }
            if let Item::Enum(e) = item
                && !compares_raw
                && e.cases.iter().any(|c| !c.payload.is_empty())
                && !e.methods.iter().any(hashing::is_hash)
                && self.protocol_closure(e.conforms.iter().map(|(p, _)| p.clone())).iter().any(|p| p == "Hashable")
            {
                let mut f = hashing::synthesized_hash(&e.cases, e.name_span);
                f.requires = self.condition(&type_name, &e.conforms, "Hashable");
                e.methods.push(f);
                self.synthesized_hash.insert(type_name.clone());
            }
            let place = match item {
                Item::Struct(s) => s.name_span,
                Item::Enum(e) => e.name_span,
                _ => continue,
            };
            self.type_places.insert(type_name, place);
            let stored: Vec<String> = match item {
                Item::Struct(s) => {
                    s.fields.iter().map(|f| f.name.clone()).chain(s.statics.iter().map(|f| f.name.clone())).collect()
                }
                Item::Enum(e) => e.statics.iter().map(|f| f.name.clone()).collect(),
                _ => Vec::new(),
            };
            let instance = match item {
                Item::Struct(s) => s.fields.len(),
                _ => 0,
            };
            let (name, methods, conforms, generics, fields) = match item {
                Item::Struct(s) => {
                    let memberwise = !s.is_class && !s.noncopyable && !self.own_init.contains(&s.name);
                    let fields = if memberwise { &s.fields[..] } else { &[] };
                    (&s.name, &mut s.methods, &s.conforms, &s.generics, fields)
                }
                Item::Enum(e) => (&e.name, &mut e.methods, &e.conforms, &e.generics, &[][..]),
                _ => continue,
            };
            let mut seen = HashSet::new();
            for (p, span) in conforms {
                self.check_protocol_name(p, *span)?;
                let has = self.extended_builtins.contains(name) && self.conforms_already(name, p);
                if has || !seen.insert(p.clone()) {
                    return Err(Diagnostic::error(
                        *span,
                        format!("redundant conformance of '{name}' to protocol '{p}'"),
                    ));
                }
            }
            let all = self.protocol_closure(conforms.iter().map(|(p, _)| p.clone()));
            self.declared_conforms.insert(name.clone(), conforms.clone());
            self.check_conditions(name, generics)?;
            if let Some((_, span)) = conforms.first() {
                self.forward_failable(name, methods, fields, &all, *span)?;
                self.forward_getters(methods, &stored, &all, *span);
            }
            if self.extended_builtins.contains(name)
                && let Some((_, span)) = conforms.first()
            {
                self.forward_requirements(name, methods, &all, *span);
            }
            let mut givers = all.clone();
            let mut own: Vec<String> = Vec::new();
            if self.extended_builtins.contains(name) {
                own = EXTENDED_PROTOCOLS
                    .iter()
                    .chain(&COLLECTIONS)
                    .chain(&constraints::NUMBER_PROTOCOLS)
                    .map(|p| p.to_string())
                    .collect();
                own.retain(|p| self.gives_members(p) && builtin_extensions::conforms_already(name, p));
                givers.extend(own.iter().cloned());
            }
            if compares_raw {
                givers.push("__RawEquatable".into());
                if all.iter().any(|p| p == "Hashable") {
                    givers.push("__RawHashable".into());
                }
            }
            if ["Sequence", "IteratorProtocol"].iter().all(|p| all.iter().any(|q| q == p)) {
                givers.push("__OwnIterator".into());
            }
            for p in &givers {
                let requires = match own.contains(p) {
                    true => builtin_extensions::own_condition(name, p, Span::default()),
                    false => self.condition(name, conforms, p),
                };
                // (These types have what the library's members do.)
                let given = proto_members.get(p).into_iter().flatten();
                for m in given.filter(|m| !own.contains(p) || !stdlib::is_library(m.name_span) || of_range_sets(m)) {
                    // (A constrained member may be missing in an instance,
                    // so both stay; see `applicable`.)
                    let has_own = methods.iter().any(|x| {
                        x.kind == m.kind
                            && x.name == m.name
                            && param_labels(x) == param_labels(m)
                            && assoc::alike(x, m)
                            && !self.distinct(x, m)
                            && x.requires.is_empty()
                            && (m.requires.is_empty() || self.default_of.get(&x.name_span.start) != Some(p))
                    });
                    // `let count: Int` where the extension has a `count`, too.
                    let (fields, statics) = stored.split_at(instance);
                    let is_stored = match m.kind {
                        FuncKind::Getter | FuncKind::Setter => fields.contains(&m.name),
                        FuncKind::StaticGetter => statics.contains(&m.name),
                        _ => false,
                    };
                    if !has_own && !is_stored {
                        let mut m = m.clone();
                        m.requires.splice(0..0, requires.iter().cloned());
                        methods.push(m);
                    }
                }
            }
        }
        // `CaseIterable`: a synthesized `static let allCases`.
        for item in program.items.iter_mut() {
            let Item::Enum(e) = item else { continue };
            let Some(&(_, span)) = e.conforms.iter().find(|(p, _)| p == "CaseIterable") else { continue };
            let computed = |f: &FuncDecl| f.kind == FuncKind::StaticGetter && f.name == "allCases";
            if e.statics.iter().any(|s| s.name == "allCases") || e.methods.iter().any(computed) {
                continue;
            }
            if e.cases.iter().any(|c| !c.payload.is_empty()) {
                return Err(Diagnostic::error(
                    span,
                    format!("type '{}' does not conform to protocol 'CaseIterable'", e.name),
                )
                .with_note("only enums whose cases have no payloads get 'allCases'"));
            }
            let cases =
                e.cases.iter().map(|c| Expr::new(ExprKind::ImplicitMember(c.name.clone(), span), span)).collect();
            // A generic enum computes them.
            if !e.generics.is_empty() {
                let this = TypeRef { kind: TypeRefKind::Name("Self".into()), span };
                let all = TypeRef { kind: TypeRefKind::Array(Box::new(this)), span };
                let mut f = standins::member(FuncKind::StaticGetter, "allCases", Vec::new(), Some(all), span);
                let value = Expr::new(ExprKind::ArrayLit(cases), span);
                f.body = Block { stmts: vec![Stmt { kind: StmtKind::Return(Some(value)), span }] };
                e.methods.push(f);
                continue;
            }
            let elem = TypeRef { kind: TypeRefKind::Name(e.name.clone()), span };
            e.statics.push(StaticDecl {
                mutable: false,
                name: "allCases".into(),
                name_span: span,
                ty: Some(TypeRef { kind: TypeRefKind::Array(Box::new(elem)), span }),
                init: Expr::new(ExprKind::ArrayLit(cases), span),
                unique: String::new(),
                resolved: Type::Unknown,
            });
        }
        Ok(())
    }

    /// Whether the built-in type `name` conforms to the library's `p`.
    pub(super) fn conforms_already(&self, name: &str, p: &str) -> bool {
        builtin_extensions::conforms_already(name, p) && (!in_library(p) || self.is_library_protocol(p))
    }

    /// Whether extensions of `p` give members to built-in types.
    fn gives_members(&self, p: &str) -> bool {
        EXTENDED_PROTOCOLS.contains(&p) || in_library(p) && self.is_library_protocol(p)
    }

    pub(super) fn is_protocol_name(&self, n: &str) -> bool {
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
            if p == "Hashable" || p == "Comparable" {
                stack.push("Equatable".to_string());
            }
            out.push(p);
        }
        out
    }

    /// Records the protocols type `id` conforms to (inherited ones too).
    pub(super) fn register_conformances(&mut self, id: StructId, decl_name: &str) -> Result<()> {
        let Some(declared) = self.declared_conforms.get(decl_name).cloned() else { return Ok(()) };
        let mut met = Vec::new();
        for (p, _) in declared {
            let condition = self.conditions.get(&(decl_name.to_string(), p.clone())).cloned().unwrap_or_default();
            if self.unmet_requirement(id, &condition)?.is_none() {
                met.push(p);
            }
        }
        let all = self.protocol_closure(met);
        self.conformances.insert(id, all);
        Ok(())
    }

    /// Checks that type `id` meets the requirements of its protocols.
    pub(super) fn check_conformances(&mut self, id: StructId, decl_name: &str, span: Span) -> Result<()> {
        let Some(all) = self.conformances.get(&id).cloned() else { return Ok(()) };
        if self.awaits_opaque(id, &all)? {
            self.late_conformances.push((id, decl_name.to_string(), span));
            return Ok(());
        }
        let info = self.struct_info(id);
        let builtin = info.builtin.map(|_| info.type_args.as_ref().map_or(&info.name, |(n, _)| n).clone());
        for p in &all {
            if builtin.as_ref().is_some_and(|n| in_library(p) && self.conforms_already(n, p)) {
                continue;
            }
            if BUILTIN_PROTOCOLS.contains(&p.as_str()) {
                self.check_builtin_conformance(id, p, decl_name, span)?;
            } else {
                self.check_requirements(id, p, span)?;
                if p == "Encodable" || p == "Decodable" {
                    self.check_coded(id, decl_name, p, span)?;
                }
            }
        }
        Ok(())
    }

    fn check_builtin_conformance(&self, id: StructId, proto: &str, decl_name: &str, span: Span) -> Result<()> {
        let info = self.struct_info(id);
        let t = self.nominal_type(id);
        let tname = &info.name;
        if info.builtin.is_some() {
            let base = info.type_args.as_ref().map_or(tname, |(n, _)| n);
            if builtin_extensions::conforms_already(base, proto) {
                return Ok(());
            }
            if proto != "CustomStringConvertible" {
                let message = format!("conformance of '{tname}' to '{proto}' is not supported yet");
                return Err(Diagnostic::error(span, message));
            }
        }
        let fail = |note: String| {
            Diagnostic::error(span, format!("type '{tname}' does not conform to protocol '{proto}'")).with_note(note)
        };
        let member_types: Vec<Type> = if info.is_enum {
            info.cases.iter().flat_map(|c| c.payload.iter().map(|p| p.1)).collect()
        } else {
            info.fields.iter().map(|f| f.ty).collect()
        };
        let synthesized = |what: &str, ok: &dyn Fn(Type) -> bool| -> Result<()> {
            match member_types.iter().find(|t| !ok(**t)) {
                Some(bad) => Err(fail(format!(
                    "stored property type '{bad}' does not conform to protocol '{what}', preventing synthesized conformance of '{tname}' to '{what}'"
                ))),
                None => Ok(()),
            }
        };
        match proto {
            "Equatable" if info.is_simple_enum() => Ok(()),
            "Equatable" if self.synthesized_eq.contains(decl_name) => {
                synthesized("Equatable", &|t| self.is_equatable(t))
            }
            "Equatable" if self.operator_func("==", t).is_none_or(|s| s.ret != Type::Bool) => {
                Err(fail(format!("protocol requires function '==' with type '({tname}, {tname}) -> Bool'")))
            }
            "Hashable" if info.is_simple_enum() => Ok(()),
            "Hashable" if self.own_hash(id) != (false, false) && !self.synthesized_hash.contains(decl_name) => Ok(()),
            "Hashable" if info.is_class => {
                Err(fail("protocol requires function 'hash(into:)' with type '(inout Hasher) -> ()'".to_string()))
            }
            "Hashable" => synthesized("Hashable", &|t| self.is_hashable(t)),
            "IteratorProtocol" if self.iterator_element(id).is_none() => {
                Err(fail("protocol requires function 'next()' with type '() -> Element?'".to_string()))
            }
            "Sequence" if self.sequence_iterator(id).is_none() => Err(fail(
                "protocol requires function 'makeIterator()' returning an 'IteratorProtocol' type".to_string(),
            )),
            "CustomStringConvertible" if self.description_of(id, "description").is_none() => {
                Err(fail("protocol requires property 'description' with type 'String'".to_string()))
            }
            "Sendable" => self.check_sendable(id, decl_name, span),
            "AnyObject" => {
                let all = self.conformances.get(&id).into_iter().flatten();
                let named = all.map(String::as_str).find(|p| {
                    *p != "AnyObject" && self.protocol_closure([p.to_string()]).iter().any(|q| q == "AnyObject")
                });
                let message = match named {
                    Some(_) if info.is_class => return Ok(()),
                    Some(p) => format!("non-class type '{tname}' cannot conform to class protocol '{p}'"),
                    None => "only protocols can inherit from 'AnyObject'".to_string(),
                };
                Err(Diagnostic::error(span, message))
            }
            "BitwiseCopyable" => match member_types.iter().find(|t| !self.is_bitwise_copyable(**t)) {
                Some(bad) => Err(fail(format!("it holds a '{bad}', which is not 'BitwiseCopyable'"))),
                None if info.is_class => Err(fail("a class is a reference".into())),
                None => Ok(()),
            },
            "Comparable"
                if self.operator_func("<", t).is_none_or(|s| s.ret != Type::Bool || self.lacks_order(id, &s)) =>
            {
                Err(fail(format!("protocol requires function '<' with type '({tname}, {tname}) -> Bool'")))
            }
            _ => Ok(()),
        }
    }

    /// A type declared `Sendable` must be: its stored members `Sendable`,
    /// and a class `final` with only `let` properties (unless declared
    /// `@unchecked Sendable`).
    fn check_sendable(&self, id: StructId, decl_name: &str, span: Span) -> Result<()> {
        let info = self.struct_info(id);
        let base = decl_name.split('<').next().unwrap_or(decl_name);
        if info.is_actor || self.unchecked_sendable.contains(base) {
            return Ok(());
        }
        let name = &info.name;
        let kind = if info.is_class {
            "class"
        } else if info.is_enum {
            "enum"
        } else {
            "struct"
        };
        if info.is_class && !self.final_classes.contains(base) {
            return Err(Diagnostic::error(
                span,
                format!("non-final class '{name}' cannot conform to 'Sendable'; use '@unchecked Sendable'"),
            ));
        }
        for c in &info.cases {
            for (_, t) in &c.payload {
                if !self.is_sendable_member(&c.name, *t, id) {
                    return Err(Diagnostic::error(
                        span,
                        format!(
                            "associated value '{}' of 'Sendable'-conforming enum '{name}' has non-Sendable type '{t}'",
                            c.name
                        ),
                    ));
                }
            }
        }
        for f in &info.fields {
            if info.is_class && f.mutable {
                return Err(Diagnostic::error(
                    span,
                    format!("stored property '{}' of 'Sendable'-conforming class '{name}' is mutable", f.name),
                ));
            }
            if !self.is_sendable_member(&f.name, f.ty, id) {
                return Err(Diagnostic::error(
                    span,
                    format!(
                        "stored property '{}' of 'Sendable'-conforming {kind} '{name}' has non-Sendable type '{}'",
                        f.name, f.ty
                    ),
                ));
            }
        }
        Ok(())
    }

    fn check_requirements(&mut self, id: StructId, proto: &str, span: Span) -> Result<()> {
        self.check_superclass(id, proto, span)?;
        let decl = self.protocols[proto].clone();
        let t = self.nominal_type(id);
        let tname = self.struct_info(id).name.clone();
        let fail = |what: String| {
            Diagnostic::error(span, format!("type '{tname}' does not conform to protocol '{proto}'"))
                .with_note(format!("protocol requires {what}"))
        };
        // Each associated type must be bound (by a nested alias or by
        // inference from the members) to a type meeting its constraints.
        let mut assoc_saved = Vec::new();
        for a in &decl.assoc {
            let Some(at) = self.assoc_binding(id, &a.name)? else {
                return Err(fail(format!("nested type '{}'", a.name))
                    .with_note(format!("add 'typealias {} = ...' to '{tname}'", a.name)));
            };
            if self.is_noncopyable(at) {
                return Err(Diagnostic::error(span, format!("type '{tname}' does not conform to protocol '{proto}'"))
                    .with_note(format!("associated type '{}' ('{at}') must conform to 'Copyable'", a.name)));
            }
            for (c, _) in &a.constraints {
                if !self.conforms_to(at, c) {
                    return Err(Diagnostic::error(
                        span,
                        format!("type '{tname}' does not conform to protocol '{proto}'"),
                    )
                    .with_note(format!("associated type '{}' ('{at}') must conform to '{c}'", a.name)));
                }
            }
            assoc_saved.push((a.name.clone(), self.type_params.insert(a.name.clone(), at)));
        }
        // Those it inherits, and type aliases.
        let others = self.associated_names(proto);
        for name in others {
            if assoc_saved.iter().any(|(n, _)| *n == name) {
                continue;
            }
            if let Some(t) = self.assoc_binding(id, &name)? {
                assoc_saved.push((name.clone(), self.type_params.insert(name, t)));
            } else if self.is_library_protocol(proto) {
                return Err(fail(format!("nested type '{name}'"))
                    .with_note(format!("add 'typealias {name} = ...' to '{tname}'")));
            }
        }
        let saved = self.type_params.insert("Self".to_string(), t);
        let crosses = |member: &str| {
            let message = format!(
                "conformance of '{tname}' to protocol '{proto}' crosses into actor-isolated code and can cause data races"
            );
            Diagnostic::error(span, message)
                .with_note(format!("'{member}' is isolated to the actor; mark it 'nonisolated' to use it here"))
        };
        let r = (|| -> Result<()> {
            if let Some((message, note)) = self.unmet_requirement(id, &decl.wheres)? {
                return Err(Diagnostic::error(span, format!("'{proto}' {message}")).with_note(note));
            }
            for f in &decl.funcs {
                if !f.generics.is_empty() {
                    if !self.has_generic(id, f) {
                        return Err(fail(format!("generic function '{}'", f.name)));
                    }
                    continue;
                }
                let mut want = self.signature(f, None)?;
                if f.kind == FuncKind::Init {
                    want.ret = t;
                }
                let key = (id, member_key(f.kind, &f.name), param_labels(f));
                let raw = self.struct_info(id).raw_type;
                if is_named(&f.name, FAILABLE)
                    && raw.is_some_and(|raw| want.params == [raw])
                    && want.labels == [Some("rawValue".to_string())]
                {
                    continue;
                }
                if f.kind == FuncKind::Init && !self.methods.contains_key(&key) && self.memberwise_is(id, &want) {
                    continue;
                }
                let failable = is_named(&f.name, FAILABLE);
                let what = match f.kind {
                    _ if failable => format!("initializer '{}' with type '{}'", want.display(), func_type(&want)),
                    FuncKind::Init => format!("initializer '{}' with type '{}'", want.display(), func_type(&want)),
                    FuncKind::Static => {
                        format!("static function '{}' with type '{}'", want.display(), func_type(&want))
                    }
                    FuncKind::Getter => format!("subscript with type '{}'", func_type(&want)),
                    FuncKind::Setter => "a subscript that can be set".to_string(),
                    _ => format!("function '{}' with type '{}'", want.display(), func_type(&want)),
                };
                let Some(have) = self.method_with_params(&key, &want.params, want.ret) else { return Err(fail(what)) };
                let mutating_ok = f.mutating || !have.owner.is_some_and(|o| o.1) || f.kind == FuncKind::Init;
                if have.params != want.params || have.ret != want.ret || !mutating_ok {
                    return Err(fail(what));
                }
                // A requirement that throws may be met by a method that
                // doesn't, but not the other way around.
                if have.throws.is_some() && want.throws.is_none() {
                    return Err(fail(what).with_note("candidate throws, but protocol does not allow it"));
                }
                let info = self.struct_info(id);
                if (f.kind == FuncKind::Init || failable && self.is_failable(id, &want.labels))
                    && info.is_class
                    && !info.noncopyable
                    && !info.is_actor
                    && !self.final_classes.contains(tname.split('<').next().unwrap_or(&tname))
                    && !self.given_inits.contains(&have.decl.start)
                    && !self.required_spans.contains(&have.decl.start)
                    && !self.required_inits.contains(&(have.decl.start, have.labels.clone()))
                {
                    return Err(Diagnostic::error(
                        have.decl,
                        format!(
                            "initializer requirement '{}' can only be satisfied by a 'required' initializer in non-final class '{tname}'",
                            want.display()
                        ),
                    ));
                }
                if have.is_async && !want.is_async {
                    return Err(fail(what).with_note("candidate is 'async', but protocol requirement is not"));
                }
                let isolated = self.is_isolated(id) && !matches!(f.kind, FuncKind::Static | FuncKind::Init);
                if isolated && !want.is_async && !self.is_outside(have.decl.start) {
                    return Err(crosses(&f.name));
                }
                // What returns `Self` must do so in classes that inherit it.
                let returns_self =
                    |t: &Option<TypeRef>| matches!(t, Some(TypeRef { kind: TypeRefKind::Name(n), .. }) if n == "Self");
                let open = self.struct_info(id).is_class
                    && !self.final_classes.contains(tname.split('<').next().unwrap_or(&tname))
                    && !self.given_inits.contains(&have.decl.start);
                if open && returns_self(&f.ret) {
                    let decls = self.type_decls.get(&id);
                    let own =
                        decls.and_then(|d| d.methods.iter().find(|m| m.name_span == have.decl && m.kind == f.kind));
                    if own.is_some_and(|m| !returns_self(&m.ret)) {
                        return Err(Diagnostic::error(
                            have.decl,
                            format!(
                                "method '{}' in non-final class '{tname}' must return 'Self' to conform to protocol '{proto}'",
                                want.display()
                            ),
                        ));
                    }
                }
                if have.inouts != want.inouts {
                    return Err(fail(what).with_note("candidate has different 'inout' parameters"));
                }
            }
            for p in &decl.props {
                let want = self.resolve_value_type(&p.ty)?;
                if p.name == "rawValue" && !p.is_static && !p.settable && self.struct_info(id).raw_type == Some(want) {
                    continue;
                }
                let what = format!(
                    "{}property '{}' with type '{want}'{}",
                    if p.is_static { "static " } else { "" },
                    p.name,
                    match (p.settable, p.sets_elsewhere) {
                        (true, true) => " { get nonmutating set }",
                        (true, false) => " { get set }",
                        _ => "",
                    }
                );
                let ok = if p.is_static {
                    let stored = self.statics.get(&(id, p.name.clone())).map(|v| (v.ty, v.mutable));
                    let getter = self.methods.get(&(id, member_key(FuncKind::StaticGetter, &p.name), vec![]));
                    match (stored, getter) {
                        (Some((ty, m)), _) => ty == want && (m || !p.settable),
                        (None, Some(g)) => g.ret.as_value() == want && !p.settable,
                        _ => false,
                    }
                } else {
                    let field = self.struct_info(id).field(&p.name).map(|(_, f)| (f.ty, f.mutable));
                    let getter = self.methods.get(&(id, member_key(FuncKind::Getter, &p.name), vec![]));
                    let of_value = !matches!(t, Type::Class(_));
                    let setter = self.methods.iter().any(|((s, k, _), sig)| {
                        let fits = !(p.sets_elsewhere && of_value && sig.owner.is_some_and(|(_, mutating)| mutating));
                        *s == id && *k == member_key(FuncKind::Setter, &p.name) && fits
                    });
                    match (field, getter) {
                        (Some((ty, m)), _) => ty == want && (m && !(p.sets_elsewhere && of_value) || !p.settable),
                        (None, Some(g)) => g.ret.as_value() == want && (setter || !p.settable),
                        _ => false,
                    }
                };
                if !ok {
                    return Err(fail(what));
                }
                if self.is_isolated(id) && !p.is_static {
                    let info = self.struct_info(id);
                    let safe = match info.field(&p.name) {
                        Some((_, f)) => !f.mutable,
                        None => {
                            let getter = self.methods.get(&(id, member_key(FuncKind::Getter, &p.name), vec![]));
                            getter.is_none_or(|g| self.is_outside(g.decl.start))
                        }
                    };
                    if !safe {
                        return Err(crosses(&p.name));
                    }
                }
            }
            Ok(())
        })();
        match saved {
            Some(s) => self.type_params.insert("Self".to_string(), s),
            None => self.type_params.remove("Self"),
        };
        for (name, old) in assoc_saved.into_iter().rev() {
            match old {
                Some(o) => self.type_params.insert(name, o),
                None => self.type_params.remove(&name),
            };
        }
        r
    }

    /// Whether `id` is an actor, whose members others wait for.
    fn is_isolated(&self, id: StructId) -> bool {
        self.struct_info(id).is_actor
    }

    /// Whether the member of an actor named at `at` can be used without
    /// waiting for it: a `nonisolated` one, one of the main actor, or one that
    /// a protocol's extension gives it.
    fn is_outside(&self, at: usize) -> bool {
        self.nonisolated_spans.contains(&at) || self.main_actor_spans.contains(&at) || self.default_of.contains_key(&at)
    }

    /// Whether `id` has the generic method `want` that a protocol requires:
    /// the same, whatever its parameters are called.
    fn has_generic(&mut self, id: StructId, want: &FuncDecl) -> bool {
        let key = (id, member_key(want.kind, &want.name), param_labels(want));
        let more = self.generic_overloads.get(&key).into_iter().flatten();
        let all: Vec<_> = self.generic_methods.get(&key).into_iter().chain(more).cloned().collect();
        all.into_iter().any(|(have, outer)| self.is_generic(id, have, outer, want))
    }

    /// `has_generic` for the generic method `have`.
    fn is_generic(&mut self, id: StructId, have: FuncDecl, outer: HashMap<String, Type>, want: &FuncDecl) -> bool {
        if have.generics.len() != want.generics.len() || have.mutating && !want.mutating {
            return false;
        }
        // The same types for both.
        let some = [Type::Int8, Type::UInt8, Type::Int16, Type::UInt16, Type::Int32, Type::UInt32];
        let mut types = |f: &FuncDecl, scope: HashMap<String, Type>| {
            let mut scope = scope;
            scope.extend(f.generics.iter().map(|g| g.name.clone()).zip(some));
            let saved = std::mem::replace(&mut self.type_params, scope);
            let owner = self.sig_owner.replace(id);
            let r = self.signature(f, None);
            self.type_params = saved;
            self.sig_owner = owner;
            r.map(|s| (s.params, s.ret, s.inouts))
        };
        let own = types(&have, outer);
        let scope = self.type_params.clone();
        let mut types = |f: &FuncDecl| {
            let mut scope = scope.clone();
            scope.extend(f.generics.iter().map(|g| g.name.clone()).zip(some));
            let saved = std::mem::replace(&mut self.type_params, scope);
            let r = self.signature(f, None);
            self.type_params = saved;
            r.map(|s| (s.params, s.ret, s.inouts))
        };
        match (own, types(want)) {
            (Ok(a), Ok(b)) => a == b,
            // (A member of a parameter, which these types lack.)
            _ => true,
        }
    }

    /// Whether the memberwise initializer of `id` takes what `want` does.
    fn memberwise_is(&self, id: StructId, want: &FuncSig) -> bool {
        let info = self.struct_info(id);
        let base = info.type_args.as_ref().map_or(&info.name, |a| &a.0);
        if info.is_class || info.is_enum || info.builtin.is_some() || self.own_init.contains(base) {
            return false;
        }
        // `init()` is made besides it.
        if want.labels.is_empty() && info.fields.iter().all(|f| f.has_default) {
            return true;
        }
        let set = info.fields.iter().filter(|f| f.mutable || !f.has_default);
        set.map(|f| (Some(f.name.as_str()), f.ty)).eq(want
            .labels
            .iter()
            .map(Option::as_deref)
            .zip(want.params.iter().copied()))
    }

    /// Whether `t` conforms to protocol `p` (built-in or declared).
    pub(super) fn conforms_to(&self, t: Type, p: &str) -> bool {
        if p == "Sendable" {
            return self.is_sendable(t, &mut Vec::new());
        }
        if p == "BitwiseCopyable" {
            return self.is_bitwise_copyable(t);
        }
        // `Codable` only stands for the two.
        if p == "Codable" && self.is_library_protocol(p) {
            return self.conforms_to(t, "Encodable") && self.conforms_to(t, "Decodable");
        }
        if let Some(p) = p.strip_suffix(".Type") {
            return self.metatype_of(t).is_some_and(|t| self.conforms_to(t, p));
        }
        if self.extension_conforms(t, p) || self.number_conforms(t, p) {
            return true;
        }
        if p == constraints::INTEGER {
            return self.counts(t);
        }
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else {
            return self.builtin_literal(t, p)
                || (p == "CustomDebugStringConvertible" && self.is_library_protocol(p) && self.builtin_debug(t))
                || match p {
                    "Equatable" => self.is_equatable(t),
                    "Hashable" => self.is_hashable(t),
                    "Sequence" => builtin_element(t).is_some(),
                    _ if COLLECTIONS.contains(&p) => {
                        self.is_library_protocol(p)
                            && (t.array_elem().is_some() && p != "StringProtocol"
                                || t == Type::String && builtin_extensions::conforms_already("String", p))
                    }
                    "LosslessStringConvertible" => {
                        self.is_library_protocol(p)
                            && (t.is_numeric() || matches!(t, Type::String | Type::Character | Type::Bool))
                    }
                    "Comparable" => t.is_numeric() || matches!(t, Type::String | Type::Character | Type::Pointer(_)),
                    "CustomStringConvertible" => {
                        t.is_numeric() || matches!(t, Type::String | Type::Character | Type::Bool)
                    }
                    "Error" => t == Type::any_error(),
                    _ => false,
                };
        };
        if p == "AnyObject" {
            return matches!(t, Type::Class(_)) && !self.struct_info(id).noncopyable;
        }
        if matches!(p, "Equatable" | "Hashable")
            && self.struct_info(id).is_simple_enum()
            && !self.payload_enums.contains(&id)
        {
            return true;
        }
        let mut c = Some(id);
        while let Some(x) = c {
            // `T: SomeClass`
            if self.struct_info(x).name == p && self.user_classes.contains(p) {
                return true;
            }
            if self.conformances.get(&x).is_some_and(|ps| ps.iter().any(|q| q == p)) {
                return true;
            }
            c = self.struct_info(x).superclass;
        }
        false
    }

    /// Whether a `Sendable` type `id` may hold a `t` in its property or enum
    /// case `name`: functions must be declared `@Sendable`.
    fn is_sendable_member(&self, name: &str, t: Type, id: StructId) -> bool {
        let marked = || self.sendable_names.contains(name.trim_start_matches('$'));
        self.is_sendable(t, &mut vec![id]) || (self.functions_in(t, &mut vec![id]) && marked())
    }

    /// Whether values of type `t` hold functions, other than in objects.
    pub(super) fn functions_in(&self, t: Type, seen: &mut Vec<StructId>) -> bool {
        if let Some(e) = t.array_elem().or(t.optional_inner()) {
            return self.functions_in(e, seen);
        }
        if let Some((k, v)) = t.dict_types() {
            return self.functions_in(k, seen) || self.functions_in(v, seen);
        }
        if let Some(elems) = t.tuple_elems() {
            return elems.iter().any(|(_, e)| self.functions_in(*e, seen));
        }
        let (Type::Struct(id) | Type::Enum(id)) = t else { return matches!(t, Type::Func(_)) };
        if seen.contains(&id) {
            return false;
        }
        seen.push(id);
        let info = self.struct_info(id);
        !info.name.starts_with("__")
            && (info.fields.iter().any(|f| self.functions_in(f.ty, seen))
                || info.cases.iter().any(|c| c.payload.iter().any(|p| self.functions_in(p.1, seen))))
    }

    /// Whether values of type `t` may be shared across concurrency
    /// domains: values of `Sendable` members, actors, and the classes and
    /// types declared `Sendable`. Structs and enums are implicitly
    /// `Sendable` when their members are; classes and functions are not.
    pub(super) fn is_sendable(&self, t: Type, seen: &mut Vec<StructId>) -> bool {
        if let Some(e) = t.array_elem().or(t.optional_inner()) {
            return self.is_sendable(e, seen);
        }
        if let Some((k, v)) = t.dict_types() {
            return self.is_sendable(k, seen) && self.is_sendable(v, seen);
        }
        if let Some(elems) = t.tuple_elems() {
            return elems.iter().all(|(_, e)| self.is_sendable(*e, seen));
        }
        if let Some(ps) = t.existential_protos() {
            return self.protocol_closure(ps).iter().any(|p| p == "Sendable" || p == "Error");
        }
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else {
            return t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character | Type::Void);
        };
        let info = self.struct_info(id);
        if info.is_actor || seen.contains(&id) {
            return true;
        }
        // The library's handles for tasks, which lock what they share.
        let (name, args) = info.type_args.as_ref().map_or((info.name.as_str(), &[][..]), |(n, a)| (n.as_str(), &a[..]));
        let library = name.starts_with("__")
            || matches!(self.generic_types.get(name), Some(Item::Struct(d)) if super::stdlib::is_library(d.name_span));
        if library && SHARED_HANDLES.contains(&name) {
            return args.iter().all(|a| self.is_sendable(*a, seen));
        }
        if self.is_mutex(t) {
            return args.iter().all(|a| self.is_sendable(*a, seen));
        }
        let mut c = Some(id);
        while let Some(x) = c {
            if self.conformances.get(&x).is_some_and(|ps| ps.iter().any(|q| q == "Sendable")) {
                return true;
            }
            c = self.struct_info(x).superclass;
        }
        if matches!(t, Type::Class(_)) {
            return false;
        }
        seen.push(id);
        let members: Vec<Type> = if info.is_enum {
            info.cases.iter().flat_map(|c| c.payload.iter().map(|p| p.1)).collect()
        } else {
            info.fields.iter().map(|f| f.ty).collect()
        };
        let ok = members.into_iter().all(|m| self.is_sendable(m, seen));
        seen.pop();
        ok
    }

    /// The element type of iterator type `id`: what its `next()` returns.
    pub(super) fn iterator_element(&self, id: StructId) -> Option<Type> {
        let sig = self.methods.get(&(id, "next".to_string(), vec![]))?;
        sig.ret.optional_inner()
    }

    /// The iterator type of sequence type `id`: what `makeIterator()`
    /// returns, or the type itself if it is its own iterator.
    pub(super) fn sequence_iterator(&self, id: StructId) -> Option<Type> {
        // (An asynchronous sequence may be its own iterator.)
        if self.methods.contains_key(&(id, "makeAsyncIterator".to_string(), vec![])) {
            return None;
        }
        if let Some(sig) = self.methods.get(&(id, "makeIterator".to_string(), vec![])) {
            let (Type::Struct(it) | Type::Class(it) | Type::Enum(it)) = sig.ret else { return None };
            return self.iterator_element(it).map(|_| sig.ret);
        }
        self.iterator_element(id).map(|_| self.nominal_type(id))
    }

    /// Lowers `for x in seq` over a user `Sequence` into
    /// `var it = seq.makeIterator(); while let x = it.next() { ... }`.
    pub(super) fn sequence_loop(&mut self, s: &mut Stmt, id: StructId) -> Result<()> {
        let span = s.span;
        let StmtKind::ForEach { vars, tuple, seq, body, .. } = &mut s.kind else { unreachable!() };
        let t = self.nominal_type(id);
        let Some(it_ty) = self.sequence_iterator(id) else {
            return Err(Diagnostic::error(seq.span, format!("for-in loop requires '{t}' to conform to 'Sequence'")));
        };
        self.counter += 1;
        let it = format!("iterator {}", self.counter);
        let seq = std::mem::replace(seq, Expr::new(ExprKind::Nil, span));
        let init = if it_ty == t {
            seq
        } else {
            let call = ExprKind::Call {
                callee: Callee::Method(Box::new(seq), "makeIterator".into(), span),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            };
            Expr::new(call, span)
        };
        let decl = Stmt {
            kind: StmtKind::VarDecl {
                mutable: true,
                name: it.clone(),
                name_span: span,
                ty: None,
                init: Some(init),
                resolved: Type::Unknown,
            },
            span,
        };
        let next = ExprKind::Call {
            callee: Callee::Method(Box::new(Expr::new(ExprKind::Name(it), span)), "next".into(), span),
            args: Vec::new(),
            target: CallTarget::Unresolved,
        };
        self.counter += 1;
        let (mut name, mut name_span) = (format!("_unused {}", self.counter), span);
        let mut body = std::mem::take(body);
        if *tuple {
            // `let (a, b) = element` at the start of the body.
            name = format!("element {}", self.counter);
            let init = Expr::new(ExprKind::Name(name.clone()), span);
            let kind = StmtKind::TupleDecl { mutable: false, names: std::mem::take(vars), init, types: Vec::new() };
            body.stmts.insert(0, Stmt { kind, span });
        } else if let Some(var) = vars[0].take() {
            (name, name_span) = var;
        }
        let cond = Cond::Let { mutable: false, name, name_span, value: Expr::new(next, span), ty: Type::Unknown };
        let lp = Stmt { kind: StmtKind::While { conds: vec![cond], body }, span };
        *s = Stmt { kind: StmtKind::Block(Block { stmts: vec![decl, lp] }), span };
        self.stmt(s)
    }

    /// How a value of type `id` produces its `name`, `description` or
    /// `debugDescription`, if it has one.
    pub(super) fn description_of(&self, id: StructId, name: &str) -> Option<Description> {
        if let Some(g) = self.methods.get(&(id, member_key(FuncKind::Getter, name), vec![]))
            && g.ret == Type::String
        {
            return Some(Description::Getter(g.symbol.clone()));
        }
        match self.struct_info(id).field(name) {
            Some((_, f)) if f.ty == Type::String => Some(Description::Field),
            _ => None,
        }
    }

    /// Types `sorted()`, `min()` and `<` work on.
    pub(super) fn is_comparable(&self, t: Type) -> bool {
        self.conforms_to(t, "Comparable")
    }
}

/// `(Int, String) -> Bool`, as Swift prints a function's type.
fn func_type(sig: &FuncSig) -> String {
    let ps: Vec<String> = sig.params.iter().map(|t| t.to_string()).collect();
    let ret = if sig.ret == Type::Void { "()".to_string() } else { sig.ret.to_string() };
    let throws = if sig.throws.is_some() { " throws" } else { "" };
    format!("({}){throws} -> {ret}", ps.join(", "))
}

/// How a binary operator on a user type maps onto an operator function.
pub(super) struct OperatorCall {
    pub symbol: String,
    pub name: String,
    /// Call with the operands swapped (`a > b` as `b < a`).
    pub swap: bool,
    /// Negate the result (`a != b` as `!(a == b)`).
    pub negate: bool,
    pub ret: Type,
    /// The types of the operands, in the order of the call.
    pub params: Vec<Type>,
}

impl Checker {
    /// The operator function named `name` taking two `t`s: a static method
    /// of `t` (or of a superclass) or a global function.
    pub(super) fn operator_func(&self, name: &str, t: Type) -> Option<FuncSig> {
        self.operator_func_for(name, t, t)
    }

    /// The operator function `name` taking operands of types `a` and `b`,
    /// declared in either type (or globally).
    fn operator_func_for(&self, name: &str, a: Type, b: Type) -> Option<FuncSig> {
        let ok = |arg: Type, p: Type| arg == p || self.upcastable(arg, p);
        let fits = |s: &FuncSig| s.params.len() == 2 && ok(a, s.params[0]) && ok(b, s.params[1]);
        for t in if a == b { vec![a] } else { vec![a, b] } {
            let Some(id) = self.member_owner(t) else { continue };
            let key = member_key(FuncKind::Static, name);
            let mut c = Some(id);
            while let Some(x) = c {
                let mut found: Vec<&FuncSig> = self
                    .methods
                    .iter()
                    .filter(|(k, sig)| k.0 == x && k.1 == key && fits(sig) && !self.is_forwarded(k))
                    .map(|(_, s)| s)
                    .collect();
                if found.is_empty() {
                    let more = self.method_overloads.iter().filter(|((s, k, _), _)| *s == x && *k == key);
                    found = more.flat_map(|(_, all)| all).filter(|s| fits(s)).collect();
                }
                found.sort_by(|a, b| a.symbol.cmp(&b.symbol));
                if let Some(s) = found.first() {
                    return Some((*s).clone());
                }
                c = self.struct_info(x).superclass;
            }
        }
        let mut found: Vec<&FuncSig> = self.funcs.values().filter(|s| s.name == name && fits(s)).collect();
        found.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        found.first().map(|s| (*s).clone())
    }

    /// The type of the literal `e` next to a value of type `other` that takes
    /// such literals, where the program has an operator for what the literal
    /// is by itself: `path / "name"`.
    pub(super) fn plain_operand(
        &self,
        op: BinOp,
        e: &Expr,
        other: Type,
        pair: impl Fn(Type) -> (Type, Type),
    ) -> Option<Type> {
        self.literal_label(e, other).filter(|_| matches!(other, Type::Struct(_) | Type::Enum(_) | Type::Class(_)))?;
        let all: &[Type] = match () {
            _ if is_str_lit(e) => &[Type::String],
            _ if !gives_number(e) => &[],
            _ if overloads::has_fraction(e) => &[Type::Double],
            _ => &[Type::Int, Type::Double],
        };
        all.iter().copied().find(|t| {
            let (a, b) = pair(*t);
            self.user_operator(op, a, b).is_some()
        })
    }

    /// Resolves `a op b` on a user type to an operator function, deriving
    /// `!=`, `>`, `<=` and `>=` from `==` and `<` as Swift's protocols do.
    pub(super) fn user_operator(&self, op: BinOp, t: Type, rt: Type) -> Option<OperatorCall> {
        let nominal = |t: Type| self.member_owner(t).is_some();
        if !nominal(t) && !nominal(rt) {
            return None;
        }
        if t != rt {
            let sig = self.operator_func_for(op.symbol(), t, rt)?;
            return Some(OperatorCall {
                symbol: sig.symbol.clone(),
                name: sig.name.clone(),
                swap: false,
                negate: false,
                ret: sig.ret,
                params: sig.params,
            });
        }
        let direct = op.symbol();
        let derived = match op {
            BinOp::Ne => Some(("==", false, true)),
            BinOp::Gt => Some(("<", true, false)),
            BinOp::Le => Some(("<", true, true)),
            BinOp::Ge => Some(("<", false, true)),
            _ => None,
        };
        let (sig, swap, negate) = match self.operator_func(direct, t) {
            Some(s) => (s, false, false),
            None => {
                // Only the protocols provide the derived operators.
                let (name, swap, negate) = derived?;
                let proto = if name == "==" { "Equatable" } else { "Comparable" };
                if !self.conforms_to(t, proto) {
                    return None;
                }
                (self.operator_func(name, t)?, swap, negate)
            }
        };
        Some(OperatorCall {
            symbol: sig.symbol.clone(),
            name: sig.name.clone(),
            swap,
            negate,
            ret: sig.ret,
            params: sig.params,
        })
    }
}

/// `static func == (lhs: T, rhs: T) -> Bool` comparing every stored
/// property (structs) or the case and its associated values (enums), as
/// Swift synthesizes for `Equatable`.
fn synthesized_eq(type_name: &str, fields: &[FieldDecl], cases: Option<&[EnumCaseDecl]>, span: Span) -> FuncDecl {
    let name = |n: &str| Expr::new(ExprKind::Name(n.to_string()), span);
    let member = |base: &str, f: &str| Expr::new(ExprKind::Member(Box::new(name(base)), f.to_string(), span), span);
    let and_all = |pairs: Vec<(Expr, Expr)>| {
        pairs
            .into_iter()
            .map(|(a, b)| Expr::new(ExprKind::Binary(BinOp::Eq, Box::new(a), Box::new(b)), span))
            .reduce(|acc, x| Expr::new(ExprKind::Binary(BinOp::And, Box::new(acc), Box::new(x)), span))
            .unwrap_or(Expr::new(ExprKind::Bool(true), span))
    };
    let ret = |e: Expr| Stmt { kind: StmtKind::Return(Some(e)), span };
    let case_pattern = |case: &str, binds: &[String]| Pattern {
        kind: PatternKind::EnumCase {
            type_name: None,
            case: case.to_string(),
            subpatterns: binds
                .iter()
                .map(|b| {
                    let kind = PatternKind::Bind { name: b.clone(), mutable: false, ty: Type::Unknown };
                    (None, Pattern { kind, span })
                })
                .collect(),
            resolved: None,
        },
        span,
    };
    let body = match cases {
        None => vec![ret(and_all(fields.iter().map(|f| (member("lhs", &f.name), member("rhs", &f.name))).collect()))],
        Some(cases) => {
            // switch lhs { case .a(let l0): switch rhs { case .a(let r0): return l0 == r0; default: return false } }
            let outer = cases
                .iter()
                .map(|c| {
                    let ls: Vec<String> = (0..c.payload.len()).map(|i| format!("l{i}")).collect();
                    let rs: Vec<String> = (0..c.payload.len()).map(|i| format!("r{i}")).collect();
                    let same = and_all(ls.iter().zip(&rs).map(|(l, r)| (name(l), name(r))).collect());
                    let mut inner_cases = vec![SwitchCase {
                        patterns: vec![case_pattern(&c.name, &rs)],
                        guard: None,
                        body: Block { stmts: vec![ret(same)] },
                        span,
                    }];
                    if cases.len() > 1 {
                        inner_cases.push(SwitchCase {
                            patterns: Vec::new(),
                            guard: None,
                            body: Block { stmts: vec![ret(Expr::new(ExprKind::Bool(false), span))] },
                            span,
                        });
                    }
                    let inner = Stmt { kind: StmtKind::Switch { subject: name("rhs"), cases: inner_cases }, span };
                    SwitchCase {
                        patterns: vec![case_pattern(&c.name, &ls)],
                        guard: None,
                        body: Block { stmts: vec![inner] },
                        span,
                    }
                })
                .collect();
            vec![Stmt { kind: StmtKind::Switch { subject: name("lhs"), cases: outer }, span }]
        }
    };
    let ty = TypeRef { kind: TypeRefKind::Name(type_name.to_string()), span };
    let param = |n: &str| Param {
        label: Some(n.to_string()),
        name: n.to_string(),
        ty: ty.clone(),
        span,
        default: None,
        inout: false,
        convention: ParamConvention::Default,
        escaping: false,
        variadic: false,
        autoclosure: false,
    };
    FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        throws: None,
        extern_c: None,
        is_async: false,
        mutating: false,
        kind: FuncKind::Static,
        symbol: String::new(),
        name: "==".into(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params: vec![param("lhs"), param("rhs")],
        ret: Some(TypeRef { kind: TypeRefKind::Name("Bool".into()), span }),
        body: Block { stmts: body },
        span,
    }
}

/// Whether the members that `ext` gives to conforming types are for the
/// built-in ones, too: those of a program, and the library's for
/// `RangeSet`s.
fn for_builtins(ext: &ExtensionDecl) -> bool {
    !stdlib::is_library(ext.target_span) || ext.methods.iter().any(of_range_sets)
}

/// Whether the library's member `m` gives or takes a `RangeSet`.
fn of_range_sets(m: &FuncDecl) -> bool {
    m.kind == FuncKind::Normal && m.name == "indices" || m.params.first().is_some_and(|p| p.name == "subranges")
}
