//! Access control for members, between the packages of a program (what
//! modules may name at the top level is up to `crate::modules`), and what
//! declarations may expose.
//!
//! A program's packages are compiled together, so where a declaration and
//! its use are says which modules they belong to. Swift's rules:
//!
//! * a property, method, initializer, subscript or static member without
//!   `public` cannot be used from another module, nor can the initializers
//!   the compiler writes (memberwise ones, and `init()` of a class);
//! * `public private(set) var` can be read but not changed there;
//! * only `open` classes and members can be subclassed and overridden there;
//! * a public declaration names only public types, and what a public type
//!   implements of a public protocol is public.
//!
//! `declarations` checks the last of these before types are checked,
//! `check` the uses of members afterwards, when it is known which
//! declaration each use means.

use super::*;
use crate::modules::inaccessible;

/// What the checker knows about declarations' access levels.
#[derive(Default)]
pub(super) struct Access {
    marks: HashMap<usize, AccessMark>,
    /// Where files start, and their modules (none without dependencies).
    modules: Vec<(usize, String)>,
    /// Where types and protocols (by declared name) are named.
    types: HashMap<String, Span>,
    /// Where stored properties, static or not, are declared.
    fields: HashMap<(String, String), usize>,
    /// The levels of the initializers that classes get from the compiler,
    /// by where the class is named and the argument labels.
    implicit_inits: HashMap<(usize, Vec<Option<String>>), AccessLevel>,
}

impl Access {
    pub(super) fn new(program: &mut Program) -> Access {
        let mut a = Access {
            marks: std::mem::take(&mut program.access),
            modules: std::mem::take(&mut program.file_modules),
            ..Access::default()
        };
        let mut fields = |ty: &str, fields: &[FieldDecl], statics: &[StaticDecl]| {
            let stored = fields.iter().map(|f| (&f.name, f.span.start));
            for (name, at) in stored.chain(statics.iter().map(|s| (&s.name, s.name_span.start))) {
                a.fields.insert((ty.to_string(), name.clone()), at);
            }
        };
        for item in &program.items {
            let (name, span) = match item {
                Item::Struct(s) => {
                    fields(&s.name, &s.fields, &s.statics);
                    (&s.name, s.name_span)
                }
                Item::Enum(e) => {
                    fields(&e.name, &[], &e.statics);
                    (&e.name, e.name_span)
                }
                Item::Extension(e) => {
                    fields(&e.target, &[], &e.statics);
                    continue;
                }
                Item::Protocol(p) => (&p.name, p.name_span),
                Item::TypeAlias { name, name_span, .. } => (name, *name_span),
                Item::Func(_) | Item::Stmt(_) => continue,
            };
            a.types.insert(name.clone(), span);
        }
        a
    }

    /// The module of the code at `at`: `None` for the library's.
    fn module(&self, at: usize) -> Option<&str> {
        if stdlib::is_library(Span::new(at, at)) {
            return None;
        }
        let i = self.modules.partition_point(|(start, _)| *start <= at);
        Some(self.modules.get(i.saturating_sub(1)).map_or("", |(_, m)| m))
    }

    fn mark(&self, at: usize) -> AccessMark {
        if self.module(at).is_none() {
            let level = AccessLevel::Open;
            return AccessMark { level, set: level, explicit: false };
        }
        self.marks.get(&at).copied().unwrap_or_default()
    }

    /// Whether what is declared at `decl`, with this level, can be used at
    /// `at`. (The levels below `internal` are not checked in a module.)
    fn allows(&self, decl: usize, level: AccessLevel, at: usize) -> bool {
        level >= AccessLevel::Public || self.modules.is_empty() || self.module(decl) == self.module(at)
    }

    /// The level of the type or protocol called `name`.
    fn type_level(&self, name: &str) -> AccessLevel {
        self.types.get(name).map_or(AccessLevel::Open, |s| self.mark(s.start).level)
    }

    /// Records the level of an initializer the compiler writes for the
    /// class `s`: `init()`, or a copy of its superclass's `parent`.
    pub(super) fn add_implicit_init(&mut self, s: &StructDecl, labels: Vec<Option<String>>, parent: AccessLevel) {
        let level = self.mark(s.name_span.start).level.min(parent);
        self.implicit_inits.insert((s.name_span.start, labels), level);
    }

    /// The level of an initializer of the class or struct named at `owner`.
    pub(super) fn init_level(&self, f: Span, labels: &[Option<String>], owner: Span) -> AccessLevel {
        if f != owner {
            return self.mark(f.start).level;
        }
        self.implicit_inits.get(&(f.start, labels.to_vec())).copied().unwrap_or(AccessLevel::Internal)
    }

    /// The superclass's initializers that class `s` can call and inherit,
    /// with their levels.
    pub(super) fn usable_inits(
        &self,
        s: &StructDecl,
        parent: &StructDecl,
        inits: Vec<FuncDecl>,
    ) -> Vec<(FuncDecl, AccessLevel)> {
        inits
            .into_iter()
            .map(|f| {
                let level = self.init_level(f.name_span, &param_labels(&f), parent.name_span);
                (f, level)
            })
            .filter(|(f, level)| self.allows(f.name_span.start, *level, s.name_span.start))
            .collect()
    }

    /// Checks that class `s` may inherit from `parent`.
    pub(super) fn check_superclass(&self, s: &StructDecl, parent: &str, span: Span) -> Result<()> {
        let Some(at) = self.types.get(parent) else { return Ok(()) };
        if self.mark(at.start).level < AccessLevel::Open
            && !self.modules.is_empty()
            && self.module(at.start) != self.module(s.name_span.start)
        {
            return Err(Diagnostic::error(
                span,
                format!("cannot inherit from non-open class '{parent}' outside of its defining module"),
            )
            .with_note(format!("declare '{parent}' as 'open class' to allow it")));
        }
        Ok(())
    }

    /// Whether the declaration at `at` can override the member at `parent`:
    /// `None` if it cannot see it, and otherwise whether it is open to it.
    pub(super) fn can_override(&self, parent: Span, at: Span) -> Option<bool> {
        let level = self.mark(parent.start).level;
        let same = self.modules.is_empty() || self.module(parent.start) == self.module(at.start);
        self.allows(parent.start, level, at.start).then_some(same || level == AccessLevel::Open)
    }
}

/// `an internal`, `a private`.
fn article(level: AccessLevel) -> String {
    let word = level.word();
    format!("{} {word}", if word.starts_with(['i', 'o']) { "an" } else { "a" })
}

/// Checks what public declarations name, after extensions were merged into
/// their types.
pub(super) fn declarations(program: &Program, cx: &Checker) -> Result<()> {
    let a = &cx.access;
    if a.marks.values().all(|m| m.level < AccessLevel::Public) {
        return Ok(());
    }
    let mut d = Declarations { cx, owner: String::new(), generics: Vec::new() };
    let extended: HashSet<usize> = cx.proto_ext_members.values().flatten().map(|f| f.name_span.start).collect();
    for item in &program.items {
        d.owner.clear();
        d.generics.clear();
        match item {
            Item::Struct(s) => {
                let at = s.name_span;
                let level = a.mark(at.start).level;
                if let Some((p, span)) = &s.superclass {
                    let parent = a.type_level(p);
                    if parent < AccessLevel::Public && level >= AccessLevel::Public {
                        return Err(Diagnostic::error(
                            at,
                            format!(
                                "class cannot be declared {} because its superclass is {}",
                                level.word(),
                                parent.word()
                            ),
                        ));
                    }
                    if level == AccessLevel::Open && parent < AccessLevel::Open {
                        return Err(Diagnostic::error(*span, format!("superclass '{p}' of open class must be open")));
                    }
                }
                let what = if s.is_actor {
                    "actor"
                } else if s.is_class && !s.noncopyable {
                    "class"
                } else {
                    "struct"
                };
                d.type_generics(what, &s.generics, at)?;
                d.members(&s.name, at, &s.methods, &s.statics, &extended)?;
                for f in &s.fields {
                    if let Some(t) = &f.ty {
                        d.names(a.mark(f.span.start), "property", "type", t, f.span)?;
                    }
                }
                d.witnesses(at, &s.name, &s.conforms, &s.methods, &s.fields, &s.statics)?;
            }
            Item::Enum(e) => {
                let mark = a.mark(e.name_span.start);
                d.type_generics("enum", &e.generics, e.name_span)?;
                d.members(&e.name, e.name_span, &e.methods, &e.statics, &extended)?;
                for c in &e.cases {
                    for (_, t) in &c.payload {
                        if mark.level >= AccessLevel::Public
                            && let Some(inner) = d.least(t)
                        {
                            return Err(Diagnostic::error(
                                c.span,
                                format!("enum case in a public enum uses {} type", article(inner)),
                            ));
                        }
                    }
                }
                d.witnesses(e.name_span, &e.name, &e.conforms, &e.methods, &[], &e.statics)?;
            }
            Item::TypeAlias { name, name_span, ty, .. } => {
                d.owner = name.rsplit_once('.').map_or(String::new(), |(o, _)| o.to_string());
                d.names(a.mark(name_span.start), "type alias", "underlying type", ty, *name_span)?;
            }
            Item::Func(f) => d.signature("function", f)?,
            Item::Stmt(Stmt { kind: StmtKind::VarDecl { mutable, name_span, ty: Some(t), .. }, .. }) => {
                let what = if *mutable { "variable" } else { "constant" };
                d.names(a.mark(name_span.start), what, "type", t, *name_span)?;
            }
            Item::Stmt(_) | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }
    let mut protocols: Vec<&ProtocolDecl> = cx.protocols.values().collect();
    protocols.sort_by_key(|p| p.name_span.start);
    for p in protocols {
        d.owner.clone_from(&p.name);
        d.generics = p.assoc.iter().map(|x| x.name.clone()).collect();
        if a.mark(p.name_span.start).level >= AccessLevel::Public {
            for (n, span) in &p.parents {
                let parent = a.type_level(n);
                if parent < AccessLevel::Public {
                    return Err(Diagnostic::error(
                        *span,
                        format!("public protocol cannot refine {} protocol", article(parent)),
                    ));
                }
            }
        }
        for f in p.funcs.iter().chain(cx.proto_ext_members.get(&p.name).into_iter().flatten()) {
            d.signature("method", f)?;
        }
        for x in &p.props {
            d.names(a.mark(x.name_span.start), "property", "type", &x.ty, x.name_span)?;
        }
    }
    Ok(())
}

struct Declarations<'a> {
    cx: &'a Checker,
    /// The type around the declaration, and the generic parameters in scope.
    owner: String,
    generics: Vec<String>,
}

impl Declarations<'_> {
    /// The level of a type's name, if it is below `public`.
    fn name(&self, name: &str) -> Option<AccessLevel> {
        let a = &self.cx.access;
        let first = name.split('.').next().unwrap_or(name);
        if first == "Self" || self.generics.iter().any(|g| g == first) {
            return None;
        }
        // Nested types are found from the inside out.
        let mut scope = self.owner.as_str();
        let level = loop {
            let full = if scope.is_empty() { name.to_string() } else { format!("{scope}.{name}") };
            if let Some(s) = a.types.get(&full) {
                break a.mark(s.start).level;
            }
            if scope.is_empty() {
                return None;
            }
            scope = scope.rsplit_once('.').map_or("", |(o, _)| o);
        };
        (level < AccessLevel::Public).then_some(level)
    }

    /// The lowest level of the types `t` names, if it is below `public`.
    fn least(&self, t: &TypeRef) -> Option<AccessLevel> {
        let all = |ts: &mut dyn Iterator<Item = &TypeRef>| ts.filter_map(|t| self.least(t)).min();
        match &t.kind {
            TypeRefKind::Name(n) => self.name(n),
            TypeRefKind::Optional(t) | TypeRefKind::Array(t) => self.least(t),
            TypeRefKind::Tuple(ts) => all(&mut ts.iter().map(|(_, t)| t)),
            TypeRefKind::Dict(k, v) => all(&mut [&**k, &**v].into_iter()),
            TypeRefKind::Func(ps, r, ..) => all(&mut ps.iter().chain([&**r])),
            TypeRefKind::Generic(n, args) => self.name(n).into_iter().chain(all(&mut args.iter())).min(),
            TypeRefKind::Opaque(ps) | TypeRefKind::Existential(ps) => ps.iter().filter_map(|(p, _)| self.name(p)).min(),
        }
    }

    /// Checks that the declaration `what`, if public, can name `t` as its
    /// `part`.
    fn names(&self, mark: AccessMark, what: &str, part: &str, t: &TypeRef, span: Span) -> Result<()> {
        match self.least(t) {
            Some(inner) if self.exposed(mark) => Err(self.exposes(mark, what, part, inner, span)),
            _ => Ok(()),
        }
    }

    /// Whether other modules see a member with this mark (its type may have
    /// been declared elsewhere than the extension it is in).
    fn exposed(&self, mark: AccessMark) -> bool {
        mark.level >= AccessLevel::Public
            && (self.owner.is_empty() || self.cx.access.type_level(&self.owner) >= AccessLevel::Public)
    }

    fn exposes(&self, mark: AccessMark, what: &str, part: &str, inner: AccessLevel, span: Span) -> Diagnostic {
        let must = match mark.explicit {
            true => format!("cannot be declared {}", mark.level.word()),
            false => format!("must be declared {}", inner.word()),
        };
        Diagnostic::error(span, format!("{what} {must} because its {part} uses {} type", article(inner)))
    }

    /// Checks the constraints of a generic type.
    fn type_generics(&mut self, what: &str, generics: &[GenericParam], span: Span) -> Result<()> {
        self.generics = generics.iter().map(|g| g.name.clone()).collect();
        self.constraints(self.cx.access.mark(span.start), what, generics, span)
    }

    fn constraints(&self, mark: AccessMark, what: &str, generics: &[GenericParam], span: Span) -> Result<()> {
        let inner = generics.iter().flat_map(|g| &g.constraints).filter_map(|(p, _)| self.name(p)).min();
        match inner {
            Some(inner) if self.exposed(mark) => {
                Err(self.exposes(mark, &format!("generic {what}"), "generic parameter", inner, span))
            }
            _ => Ok(()),
        }
    }

    fn members(
        &mut self,
        owner: &str,
        at: Span,
        methods: &[FuncDecl],
        statics: &[StaticDecl],
        elsewhere: &HashSet<usize>,
    ) -> Result<()> {
        self.owner = owner.to_string();
        for m in methods {
            // Not what the compiler wrote, nor the members of protocol
            // extensions, which are checked there.
            if m.name_span != at && !elsewhere.contains(&m.name_span.start) {
                self.signature("method", m)?;
            }
        }
        for s in statics {
            if let Some(t) = &s.ty {
                self.names(self.cx.access.mark(s.name_span.start), "property", "type", t, s.name_span)?;
            }
        }
        Ok(())
    }

    fn signature(&mut self, what: &str, f: &FuncDecl) -> Result<()> {
        let mark = self.cx.access.mark(f.name_span.start);
        let property = matches!(f.kind, FuncKind::Getter | FuncKind::StaticGetter | FuncKind::Setter);
        let what = match f.kind {
            FuncKind::Init => "initializer",
            _ if f.name == "subscript" => "subscript",
            _ if property => "property",
            _ => what,
        };
        let outer = self.generics.len();
        self.generics.extend(f.generics.iter().map(|g| g.name.clone()));
        let r = (|| {
            self.constraints(mark, what, &f.generics, f.name_span)?;
            let generic = !f.generics.is_empty();
            let what = if generic { format!("generic {what}") } else { what.to_string() };
            for p in &f.params {
                self.names(mark, &what, "parameter", &p.ty, f.name_span)?;
            }
            match &f.ret {
                Some(t) if what == "property" => self.names(mark, &what, "type", t, f.name_span),
                Some(t) if what == "subscript" => self.names(mark, &what, "element type", t, f.name_span),
                Some(t) => self.names(mark, &what, "result", t, f.name_span),
                None => Ok(()),
            }
        })();
        self.generics.truncate(outer);
        r
    }

    /// Checks that what a public type implements of public protocols is
    /// public.
    fn witnesses(
        &self,
        at: Span,
        name: &str,
        conforms: &[(String, Span)],
        methods: &[FuncDecl],
        fields: &[FieldDecl],
        statics: &[StaticDecl],
    ) -> Result<()> {
        let a = &self.cx.access;
        if a.type_level(name) < AccessLevel::Public || a.module(at.start).is_none() {
            return Ok(());
        }
        let stored = fields.iter().map(|f| (&f.name, f.span, false));
        let stored: Vec<_> = stored.chain(statics.iter().map(|s| (&s.name, s.name_span, true))).collect();
        for p in self.cx.protocol_closure(conforms.iter().map(|(p, _)| p.clone())) {
            if a.type_level(&p) < AccessLevel::Public {
                continue;
            }
            let fail = |what: &str, name: &str, span: Span| {
                Diagnostic::error(
                    span,
                    format!(
                        "{what} '{name}' must be declared public because it matches a requirement in public protocol '{p}'"
                    ),
                )
            };
            let hidden = |at: Span| a.mark(at.start).level < AccessLevel::Public;
            for m in methods {
                if m.name_span == at || !hidden(m.name_span) || !self.cx.requires(&p, m.kind, &m.name, &param_labels(m))
                {
                    continue;
                }
                let labels = labels_str(&param_labels(m));
                return Err(match m.kind {
                    FuncKind::Getter | FuncKind::StaticGetter => fail("property", &m.name, m.name_span),
                    FuncKind::Init => fail("initializer", &format!("init({labels})"), m.name_span),
                    _ if m.name.starts_with(|c: char| c.is_alphabetic() || c == '_') => {
                        fail("method", &format!("{}({labels})", m.name), m.name_span)
                    }
                    _ => fail("method", &m.name, m.name_span),
                });
            }
            for (f, span, is_static) in &stored {
                let kind = if *is_static { FuncKind::StaticGetter } else { FuncKind::Getter };
                // The compiler's `allCases` is where the protocol is named.
                let synthesized = conforms.iter().any(|(_, s)| s == span);
                if hidden(*span) && !synthesized && self.cx.requires(&p, kind, f, &[]) {
                    return Err(fail("property", f, *span));
                }
            }
        }
        Ok(())
    }
}

impl Checker {
    /// Whether protocol `p` itself requires this member.
    fn requires(&self, p: &str, kind: FuncKind, name: &str, labels: &[Option<String>]) -> bool {
        let Some(d) = self.protocols.get(p) else {
            return match kind {
                FuncKind::Static => matches!((p, name), ("Equatable", "==") | ("Comparable", "<" | "<=" | ">" | ">=")),
                FuncKind::Normal => matches!(
                    (p, name, labels.len()),
                    ("Sequence", "makeIterator", 0) | ("IteratorProtocol", "next", 0) | ("Hashable", "hash", 1)
                ),
                FuncKind::Getter => matches!((p, name), ("CustomStringConvertible", "description")),
                FuncKind::StaticGetter => matches!((p, name), ("CaseIterable", "allCases")),
                _ => false,
            };
        };
        let property = matches!(kind, FuncKind::Getter | FuncKind::StaticGetter | FuncKind::Setter);
        if property && name != "subscript" {
            let is_static = kind == FuncKind::StaticGetter;
            return d.props.iter().any(|x| x.name == name && x.is_static == is_static);
        }
        d.funcs.iter().any(|f| f.kind == kind && f.name == name && param_labels(f) == labels)
    }

    /// Whether the member is one that code at `at` can use because a
    /// protocol it sees requires it, whatever its own level: code that knows
    /// only the protocol (`some P`, a generic parameter) uses it too.
    fn required(&self, id: StructId, kind: FuncKind, name: &str, labels: &[Option<String>], at: usize) -> bool {
        let mut c = Some(id);
        while let Some(x) = c {
            for p in self.conformances.get(&x).into_iter().flatten() {
                let visible = match self.access.types.get(p) {
                    Some(s) => self.access.allows(s.start, self.access.mark(s.start).level, at),
                    None => true,
                };
                if visible && self.requires(p, kind, name, labels) {
                    return true;
                }
            }
            c = self.struct_info(x).superclass;
        }
        false
    }

    /// Why the member `sig` cannot be used at `at`, if it cannot: its level.
    pub(super) fn hidden_member(&self, sig: &FuncSig, at: usize) -> Option<AccessLevel> {
        // Most programs are one module.
        if self.access.modules.is_empty() || sig.decl == Span::default() {
            return None;
        }
        let (id, _) = sig.owner?;
        let level = if sig.kind == FuncKind::Init {
            self.access.init_level(sig.decl, &sig.labels, self.struct_spans[id.0 as usize])
        } else {
            let mark = self.access.mark(sig.decl.start);
            if sig.kind == FuncKind::Setter { mark.set } else { mark.level }
        };
        let ok = self.access.allows(sig.decl.start, level, at)
            || sig.kind != FuncKind::Setter && self.required(id, sig.kind, &sig.name, &sig.labels, at);
        (!ok).then_some(level)
    }

    /// The type that declares the stored property `field` of `id`, by name.
    fn field_decl(&self, id: StructId, field: &str) -> Option<usize> {
        let mut c = Some(id);
        while let Some(x) = c {
            let info = self.struct_info(x);
            let name = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
            if let Some(at) = self.access.fields.get(&(name.clone(), field.to_string())) {
                return Some(*at);
            }
            c = info.superclass;
        }
        None
    }

    /// The error for changing (`verb`, see `check_assignable`) the stored
    /// property `field` of `id` where only its value can be read.
    pub(super) fn check_setter(&self, id: StructId, field: &str, span: Span, verb: &str) -> Result<()> {
        if self.access.modules.is_empty() {
            return Ok(());
        }
        let Some(decl) = self.field_decl(id, field) else { return Ok(()) };
        let mark = self.access.mark(decl);
        // What cannot even be read is reported by `check`.
        if !self.access.allows(decl, mark.level, span.start) || self.access.allows(decl, mark.set, span.start) {
            return Ok(());
        }
        Err(setter_error(field, span, verb))
    }

    /// The same for a static property or a global, by its unique name.
    pub(super) fn check_static_setter(&self, unique: &str, span: Span, verb: &str) -> Result<()> {
        if self.access.modules.is_empty() {
            return Ok(());
        }
        let Some(((id, name), _)) = self.statics.iter().find(|(_, v)| v.unique == unique) else { return Ok(()) };
        self.check_setter(*id, name, span, verb).map_err(|mut d| {
            if self.struct_info(*id).name == FILE_GLOBALS {
                d.message = d.message.replace("assign to property", "assign to value");
            }
            d
        })
    }
}

pub(super) fn setter_error(name: &str, span: Span, verb: &str) -> Diagnostic {
    let what = match verb {
        "assign to" => "cannot assign to property",
        "pass immutable" => "cannot pass immutable value as inout argument",
        _ => "cannot use mutating member on immutable value",
    };
    Diagnostic::error(span, format!("{what}: '{}' setter is inaccessible", crate::modules::plain(name)))
}

/// Checks every use of a member in the checked `program`, and the types of
/// public properties that are declared without one.
pub(super) fn check(program: &Program, cx: &Checker) -> Result<()> {
    let mut found: Vec<Diagnostic> = Vec::new();
    inferred_types(program, cx, &mut found);
    if !cx.access.modules.is_empty() {
        let mut statics = HashMap::new();
        for item in &program.items {
            let (name, all) = match item {
                Item::Struct(s) => (&s.name, &s.statics),
                Item::Enum(e) => (&e.name, &e.statics),
                _ => continue,
            };
            // `crate::modules` has checked globals.
            if name != FILE_GLOBALS {
                statics.extend(all.iter().map(|s| (s.unique.as_str(), (cx.struct_ids[name.as_str()], s))));
            }
        }
        let mut w = Uses { cx, statics, found };
        for item in &program.items {
            match item {
                Item::Func(f) => w.block(&f.body),
                Item::Struct(StructDecl { fields, methods, statics, .. }) => {
                    fields.iter().filter_map(|f| f.default.as_ref()).for_each(|e| w.expr(e));
                    statics.iter().for_each(|s| w.expr(&s.init));
                    methods.iter().for_each(|m| w.block(&m.body));
                }
                Item::Enum(EnumDecl { methods, statics, .. }) => {
                    statics.iter().for_each(|s| w.expr(&s.init));
                    methods.iter().for_each(|m| w.block(&m.body));
                }
                Item::Stmt(s) => w.stmt(s),
                Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
            }
        }
        found = w.found;
    }
    // The first one in the source.
    match found.into_iter().min_by_key(|d| d.span.start) {
        Some(d) => Err(d),
        None => Ok(()),
    }
}

/// `public let x = Hidden()`.
fn inferred_types(program: &Program, cx: &Checker, found: &mut Vec<Diagnostic>) {
    let a = &cx.access;
    if a.marks.is_empty() {
        return;
    }
    let mut look = |what: &str, at: usize, span: Span, t: Type| {
        let mark = a.mark(at);
        if mark.level >= AccessLevel::Public
            && a.module(at).is_some()
            && let Some((name, inner)) = cx.hidden_type(t)
        {
            found.push(Diagnostic::error(
                span,
                format!(
                    "{what} cannot be declared {} because its type '{name}' uses {} type",
                    mark.level.word(),
                    article(inner)
                ),
            ));
        }
    };
    for item in &program.items {
        let (name, statics) = match item {
            Item::Struct(s) => {
                let info = cx.struct_info(cx.struct_ids[s.name.as_str()]);
                for f in s.fields.iter().filter(|f| f.ty.is_none()) {
                    if let Some((_, i)) = info.field(&f.name) {
                        look("property", f.span.start, f.span, i.ty);
                    }
                }
                (&s.name, &s.statics)
            }
            Item::Enum(e) => (&e.name, &e.statics),
            Item::Stmt(Stmt { kind: StmtKind::VarDecl { mutable, name_span, ty: None, resolved, .. }, .. }) => {
                let what = if *mutable { "variable" } else { "constant" };
                look(what, name_span.start, *name_span, *resolved);
                continue;
            }
            _ => continue,
        };
        for s in statics.iter().filter(|s| s.ty.is_none()) {
            let what = match (name == FILE_GLOBALS, s.mutable) {
                (false, _) => "property",
                (true, true) => "variable",
                (true, false) => "constant",
            };
            look(what, s.name_span.start, s.name_span, s.resolved);
        }
    }
}

impl Checker {
    /// A type in `t` that is not public, its lowest level first.
    fn hidden_type(&self, t: Type) -> Option<(String, AccessLevel)> {
        let mut out: Vec<(String, AccessLevel)> = Vec::new();
        let mut left = vec![t];
        while let Some(t) = left.pop() {
            if let Type::Struct(id) | Type::Class(id) | Type::Enum(id) = t {
                let info = self.struct_info(id);
                let (name, args) = match &info.type_args {
                    Some((n, args)) => (n, args.clone()),
                    None => (&info.name, Vec::new()),
                };
                out.push((t.to_string(), self.access.type_level(name)));
                left.extend(args);
            }
            left.extend(t.optional_inner().or(t.array_elem()));
            left.extend(t.dict_types().into_iter().flat_map(|(k, v)| [k, v]));
            left.extend(t.tuple_elems().into_iter().flatten().map(|(_, t)| t));
            left.extend(t.func_parts().into_iter().flat_map(|(mut ps, r)| {
                ps.push(r);
                ps
            }));
            for p in t.existential_protos().into_iter().flatten() {
                out.push((t.to_string(), self.access.type_level(&p)));
            }
        }
        let lowest = out.into_iter().filter(|(_, l)| *l < AccessLevel::Public).min_by_key(|(_, l)| *l);
        lowest.map(|(_, l)| (t.to_string(), l))
    }
}

struct Uses<'a> {
    cx: &'a Checker,
    /// Static stored properties by their unique names.
    statics: HashMap<&'a str, (StructId, &'a StaticDecl)>,
    found: Vec<Diagnostic>,
}

impl Uses<'_> {
    fn report(&mut self, name: &str, decl: usize, level: AccessLevel, span: Span) {
        let module = self.cx.access.module(decl).unwrap_or_default().to_string();
        self.found.push(inaccessible(name, &module, level, span));
    }

    /// Reports the member declared at `decl` of type `id` if it is not
    /// accessible at `span`.
    fn stored(&mut self, id: StructId, kind: FuncKind, name: &str, decl: usize, span: Span) {
        let level = self.cx.access.mark(decl).level;
        if !self.cx.access.allows(decl, level, span.start) && !self.cx.required(id, kind, name, &[], span.start) {
            self.report(name, decl, level, span);
        }
    }

    fn function(&mut self, symbol: &str, span: Span) {
        let Some(sig) = self.cx.all_sigs.get(symbol) else { return };
        let Some(level) = self.cx.hidden_member(sig, span.start) else { return };
        match sig.kind {
            FuncKind::Init => self.initializer(sig.owner.unwrap().0, sig.decl.start, level, span),
            FuncKind::Setter => self.found.push(setter_error(&sig.name, span, "assign to")),
            _ => self.report(&sig.name, sig.decl.start, level, span),
        }
    }

    fn initializer(&mut self, id: StructId, decl: usize, level: AccessLevel, span: Span) {
        let name = &self.cx.struct_info(id).name;
        let name = name.split('<').next().unwrap_or(name);
        let short = name.rsplit('.').next().unwrap_or(name);
        let module = self.cx.access.module(decl).unwrap_or_default();
        let mut d = Diagnostic::error(
            span,
            format!("'{short}' initializer is inaccessible due to '{}' protection level", level.word()),
        );
        d = d.with_note(match self.cx.struct_spans[id.0 as usize].start == decl {
            true => format!(
                "module '{module}' declares no 'public init' for '{short}': the initializer the compiler writes is internal"
            ),
            false => format!("it is declared in module '{module}' without 'public'"),
        });
        self.found.push(d);
    }

    fn block(&mut self, b: &Block) {
        b.stmts.iter().for_each(|s| self.stmt(s));
    }

    fn conds(&mut self, conds: &[Cond]) {
        for c in conds {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } => self.expr(e),
                Cond::Case { pattern, value } => {
                    self.expr(value);
                    self.pattern(pattern);
                }
            }
        }
    }

    fn pattern(&mut self, p: &Pattern) {
        match &p.kind {
            PatternKind::Wildcard | PatternKind::OptionalNone | PatternKind::Bind { .. } => {}
            PatternKind::Expr(e) => self.expr(e),
            PatternKind::Range { lo, hi, .. } => {
                self.expr(lo);
                self.expr(hi);
            }
            PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, p)| self.pattern(p)),
            PatternKind::OptionalSome(p) => self.pattern(p),
            PatternKind::Tuple(ps) => ps.iter().for_each(|p| self.pattern(p)),
        }
    }

    fn stmt(&mut self, s: &Stmt) {
        match &s.kind {
            StmtKind::VarDecl { init, .. } => init.iter().for_each(|e| self.expr(e)),
            StmtKind::Assign { target, value, .. } => {
                self.expr(target);
                self.expr(value);
            }
            StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::TupleDecl { init: e, .. } => self.expr(e),
            StmtKind::Return(e) => e.iter().for_each(|e| self.expr(e)),
            StmtKind::If { conds, then, els } => {
                self.conds(conds);
                self.block(then);
                els.iter().for_each(|b| self.block(b));
            }
            StmtKind::Guard { conds, els: b } | StmtKind::While { conds, body: b } => {
                self.conds(conds);
                self.block(b);
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body);
                self.expr(cond);
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject);
                for c in cases {
                    c.patterns.iter().for_each(|p| self.pattern(p));
                    c.guard.iter().for_each(|g| self.expr(g));
                    self.block(&c.body);
                }
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo);
                self.expr(hi);
                self.block(body);
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.expr(seq);
                self.block(body);
            }
            StmtKind::DoCatch { body, catches, .. } => {
                self.block(body);
                for c in catches {
                    c.pattern.iter().for_each(|p| self.pattern(p));
                    c.guard.iter().for_each(|g| self.expr(g));
                    self.block(&c.body);
                }
            }
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b),
            StmtKind::LocalFunc(f) => self.block(&f.body),
            StmtKind::Labeled { body, .. } => self.stmt(body),
        }
    }

    fn expr(&mut self, e: &Expr) {
        let cx = self.cx;
        // Library code sees everything, and only library code is there.
        if e.span != Span::default() && !stdlib::is_library(e.span) {
            match &e.kind {
                ExprKind::Member(base, name, span) => {
                    if let Type::Struct(id) | Type::Class(id) = base.ty
                        && let Some(decl) = cx.field_decl(id, name)
                    {
                        self.stored(id, FuncKind::Getter, name, decl, *span);
                    }
                }
                ExprKind::Name(unique) => {
                    if let Some(&(id, s)) = self.statics.get(unique.as_str()) {
                        self.stored(id, FuncKind::StaticGetter, &s.name, s.name_span.start, e.span);
                    }
                }
                ExprKind::FuncRef(symbol) => self.function(symbol, e.span),
                ExprKind::Call { callee, target, .. } => {
                    let span = match callee {
                        Callee::Name(_, s) | Callee::ImplicitMember(_, s) | Callee::Method(_, _, s) => *s,
                        Callee::Type(_) | Callee::Value(_) => e.span,
                    };
                    match target {
                        CallTarget::Func(s) | CallTarget::Super(s) | CallTarget::Method { symbol: s, .. } => {
                            self.function(s, span);
                        }
                        CallTarget::Init(id, _) => {
                            let decl = cx.struct_spans[id.0 as usize].start;
                            let labels: Vec<Option<String>> = match &e.kind {
                                ExprKind::Call { args, .. } => args.iter().map(|a| a.label.clone()).collect(),
                                _ => Vec::new(),
                            };
                            if !cx.access.allows(decl, AccessLevel::Internal, span.start)
                                && !cx.required(*id, FuncKind::Init, "init", &labels, span.start)
                            {
                                self.initializer(*id, decl, AccessLevel::Internal, span);
                            }
                        }
                        _ => {}
                    }
                }
                _ => {}
            }
        }
        if let ExprKind::Closure(c) = &e.kind {
            c.capture_list.iter().for_each(|(_, e)| self.expr(e));
            self.block(&c.body);
        }
        definite::children(e).into_iter().for_each(|c| self.expr(c));
    }
}
