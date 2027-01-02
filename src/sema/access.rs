//! Access control for members, in a module and between the packages of a
//! program (what may be named at the top level is up to `crate::modules`),
//! and what declarations may expose.
//!
//! A program's packages are compiled together, so where a declaration and
//! its use are says which modules, files and types they belong to. Swift's
//! rules:
//!
//! * a property, method, initializer, subscript or static member without
//!   `public` cannot be used from another module, nor can the initializers
//!   the compiler writes (memberwise ones, and `init()` of a class);
//! * a `fileprivate` one cannot be used from another file, and a `private`
//!   one only in the type that declares it (types nested in it included)
//!   and that type's extensions in the same file. A memberwise initializer
//!   that sets such a property is as private;
//! * `public private(set) var` can be read but not changed there;
//! * only `open` classes and members can be subclassed and overridden in
//!   another module;
//! * a declaration names only types that are visible wherever it is, and
//!   what a type implements of a protocol is visible wherever both are.
//!
//! `declarations` checks the last of these before types are checked,
//! `check` the uses of members afterwards, when it is known which
//! declaration each use means.

use super::*;
use crate::modules::{MARK, PRIVATE, inaccessible, is_inside, plain};

/// Where a declaration can be used, from its level and those of the types
/// around it.
#[derive(Clone, Debug, PartialEq)]
enum Scope {
    /// In this type, and its extensions in the same file.
    Type(String),
    File,
    Module,
    Package,
    Public,
}

impl Scope {
    fn rank(&self) -> u8 {
        match self {
            Scope::Type(_) => 0,
            Scope::File => 1,
            Scope::Module => 2,
            Scope::Package => 3,
            Scope::Public => 4,
        }
    }

    /// Whether all of this scope is in `other`. (Of the scopes around one
    /// place, one of any two is in the other.)
    fn within(&self, other: &Scope) -> bool {
        match (self, other) {
            (Scope::Type(a), Scope::Type(b)) => is_inside(a, b),
            _ => self.rank() <= other.rank(),
        }
    }

    /// The level that a declaration in this scope is asked to have.
    fn word(&self) -> &'static str {
        match self {
            Scope::Type(_) => "private",
            Scope::File => "fileprivate",
            Scope::Module => "internal",
            Scope::Package => "package",
            Scope::Public => "public",
        }
    }
}

/// What the checker knows about declarations' access levels.
#[derive(Default)]
pub(super) struct Access {
    marks: HashMap<usize, AccessMark>,
    /// Whether some uses can be errors: there are several modules, or
    /// something is `private` or `fileprivate`.
    checks: bool,
    /// Where files start, and their modules.
    files: Vec<(usize, String)>,
    /// Where the innermost type (by declared name) around the code changes,
    /// and to what.
    around: Vec<(usize, Option<String>)>,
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
            files: std::mem::take(&mut program.file_modules),
            ..Access::default()
        };
        a.checks = a.files.iter().any(|(_, m)| *m != a.files[0].1) || a.marks.values().any(AccessMark::restricted);
        let mut named: HashMap<usize, String> = HashMap::new();
        let mut fields = |ty: &str, fields: &[FieldDecl], statics: &[StaticDecl]| {
            let stored = fields.iter().map(|f| (&f.name, f.span.start));
            for (name, at) in stored.chain(statics.iter().map(|s| (&s.name, s.name_span.start))) {
                a.fields.insert((ty.to_string(), name.clone()), at);
            }
        };
        for item in &program.items {
            let (name, span) = match item {
                // (Its place is that of what it stands in for.)
                Item::Struct(StructDecl { name, .. }) | Item::TypeAlias { name, .. } if standins::is_stand_in(name) => {
                    continue;
                }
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
                    named.insert(e.target_span.start, e.target.clone());
                    continue;
                }
                Item::Protocol(p) => (&p.name, p.name_span),
                Item::TypeAlias { name, name_span, .. } => (name, *name_span),
                Item::Func(_) | Item::Stmt(_) => continue,
            };
            named.insert(span.start, name.clone());
            a.types.insert(name.clone(), span);
        }
        let mut open: Vec<(usize, Option<String>)> = Vec::new();
        // (A protocol in a type has moved, see `nested_protocols`.)
        let mut bodies = std::mem::take(&mut program.bodies);
        bodies.sort_by_key(|(_, body)| body.start);
        for (name, body) in bodies {
            while let Some((end, _)) = open.pop_if(|(end, _)| *end <= body.start) {
                a.around.push((end, open.last().and_then(|(_, n)| n.clone())));
            }
            let name = named.get(&name).cloned();
            a.around.push((body.start, name.clone()));
            open.push((body.end, name));
        }
        while let Some((end, _)) = open.pop() {
            a.around.push((end, open.last().and_then(|(_, n)| n.clone())));
        }
        a
    }

    /// The type whose body, or an extension of which, the code at `at` is
    /// in.
    fn owner(&self, at: usize) -> Option<&str> {
        let i = self.around.partition_point(|(start, _)| *start <= at);
        self.around.get(i.checked_sub(1)?)?.1.as_deref()
    }

    fn file(&self, at: usize) -> usize {
        self.files.partition_point(|(start, _)| *start <= at)
    }

    /// The module of the code at `at`: `None` for the library's.
    pub(super) fn module(&self, at: usize) -> Option<&str> {
        if stdlib::is_library(Span::new(at, at)) {
            return None;
        }
        Some(self.files.get(self.file(at).saturating_sub(1)).map_or("", |(_, m)| m))
    }

    fn mark(&self, at: usize) -> AccessMark {
        if self.module(at).is_none() {
            let level = AccessLevel::Open;
            return AccessMark { level, set: level, explicit: false };
        }
        self.marks.get(&at).copied().unwrap_or_default()
    }

    /// Whether something with this level that is declared at `decl` cannot
    /// be used at `at`, leaving aside what is around it.
    fn hides(&self, decl: usize, level: AccessLevel, at: usize) -> bool {
        // Library code, and code the compiler writes, sees everything, and
        // everything sees the library.
        if !self.checks || at == 0 || self.module(at).is_none() || self.module(decl).is_none() {
            return false;
        }
        match level {
            AccessLevel::Public | AccessLevel::Open => false,
            AccessLevel::Internal | AccessLevel::Package => self.module(decl) != self.module(at),
            AccessLevel::FilePrivate => self.file(decl) != self.file(at),
            AccessLevel::Private => {
                self.file(decl) != self.file(at)
                    || self.owner(decl).is_some_and(|o| !self.owner(at).is_some_and(|x| is_inside(x, o)))
            }
        }
    }

    /// The level that keeps what is declared at `decl` from being used at
    /// `at`, if one does: its own (`level`), or a type's around it.
    fn hidden(&self, mut decl: usize, mut level: AccessLevel, at: usize) -> Option<AccessLevel> {
        loop {
            if self.hides(decl, level, at) {
                return Some(level);
            }
            decl = self.types.get(self.owner(decl).filter(|_| self.checks)?)?.start;
            level = self.mark(decl).level;
        }
    }

    pub(super) fn allows(&self, decl: usize, level: AccessLevel, at: usize) -> bool {
        self.hidden(decl, level, at).is_none()
    }

    /// The same, for a declaration's own level.
    pub(super) fn allows_member(&self, decl: usize, at: usize) -> bool {
        self.allows(decl, self.level(decl), at)
    }

    pub(super) fn checks(&self) -> bool {
        self.checks
    }

    pub(super) fn level(&self, at: usize) -> AccessLevel {
        self.mark(at).level
    }

    /// Whether `at` is in the program's own code.
    pub(super) fn is_user(&self, at: usize) -> bool {
        at != 0 && self.module(at).is_some()
    }

    /// Whether the member declared at `decl` is another module's addition
    /// to the type `ty`, which is from the module of the code at `at`.
    pub(super) fn is_later(&self, at: usize, decl: usize, ty: &str) -> bool {
        let module = self.module(at);
        self.module(decl) != module && self.types.get(ty).is_some_and(|t| self.module(t.start) == module)
    }

    /// Records the new names of stored properties.
    pub(super) fn add_renamed(&mut self, names: &members::Names) {
        for ((ty, _, name), all) in names {
            let plain = self.fields.remove(&(ty.clone(), name.clone()));
            let of = plain.filter(|at| all.iter().all(|n| n.at != *at)).map(|at| (name, at));
            for (real, at) in all.iter().map(|n| (&n.real, n.at)).chain(of) {
                self.fields.insert((ty.clone(), real.clone()), at);
            }
        }
    }

    /// Where something with this level that is declared at `decl` can be
    /// used.
    fn scope(&self, mut decl: usize, mut level: AccessLevel) -> Scope {
        let mut scope = Scope::Public;
        loop {
            let owner = self.owner(decl);
            let own = match (level, owner) {
                (AccessLevel::Private, Some(o)) => Scope::Type(o.to_string()),
                (AccessLevel::Private | AccessLevel::FilePrivate, _) => Scope::File,
                (AccessLevel::Internal, _) => Scope::Module,
                (AccessLevel::Package, _) => Scope::Package,
                (AccessLevel::Public | AccessLevel::Open, _) => Scope::Public,
            };
            if own.within(&scope) {
                scope = own;
            }
            let Some(at) = owner.and_then(|o| self.types.get(o)) else { return scope };
            decl = at.start;
            level = self.mark(decl).level;
        }
    }

    /// Where the type or protocol called `name` can be used, and its level.
    fn type_scope(&self, name: &str) -> (Scope, AccessLevel) {
        match self.types.get(name) {
            Some(s) => {
                let level = self.mark(s.start).level;
                (self.scope(s.start, level), level)
            }
            None => (Scope::Public, AccessLevel::Open),
        }
    }

    /// What is wrong with the level of what is declared at `at` and names
    /// something of this scope: "must be declared private".
    fn must(&self, at: Span, scope: &Scope) -> String {
        let mark = self.mark(at.start);
        match mark.explicit {
            true if mark.level == AccessLevel::Private => "cannot be declared in this context".to_string(),
            true => format!("cannot be declared {}", mark.level.word()),
            false if scope.rank() <= 1 && self.owner(at.start).is_none() => {
                "must be declared private or fileprivate".to_string()
            }
            false => format!("must be declared {}", scope.word()),
        }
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

    /// The least visible stored property that this memberwise initializer
    /// call of a struct sets (or has to), below `internal`.
    fn memberwise(&self, info: &StructInfo, given: &[Option<usize>]) -> Option<(&str, AccessLevel)> {
        let name = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
        let set = info.fields.iter().zip(given).filter(|(f, given)| given.is_some() || !f.has_default);
        let levels = set.filter_map(|(f, _)| {
            let (key, at) = self.fields.get_key_value(&(name.clone(), f.name.clone()))?;
            Some((key.1.as_str(), self.mark(*at).level))
        });
        levels.filter(|(_, l)| *l < AccessLevel::Internal).min_by_key(|(_, l)| *l)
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
        if self.mark(at.start).level < AccessLevel::Open && self.module(at.start) != self.module(s.name_span.start) {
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
        let same = self.module(parent.start) == self.module(at.start);
        self.allows(parent.start, level, at.start).then_some(same || level == AccessLevel::Open)
    }

    /// Checks that `what`, declared at `at`, which overrides the member at
    /// `parent`, is visible wherever that and its class are.
    pub(super) fn check_override(&self, what: &str, parent: Span, at: Span) -> Result<()> {
        let level = |s: Span| self.mark(s.start).level;
        let overridden = self.scope(parent.start, level(parent));
        let Some(owner) = self.owner(at.start) else { return Ok(()) };
        let (class, _) = self.type_scope(owner);
        let needed = if overridden.within(&class) { &overridden } else { &class };
        if needed.within(&self.scope(at.start, level(at))) {
            return Ok(());
        }
        let than = if *needed == overridden { "the declaration it overrides" } else { "its enclosing type" };
        Err(Diagnostic::error(at, format!("overriding {what} must be as accessible as {than}")))
    }
}

/// The narrowest of the scopes of types that one declaration names.
fn narrowest(all: impl Iterator<Item = (Scope, AccessLevel)>) -> Option<(Scope, AccessLevel)> {
    all.reduce(|a, b| if a.0.within(&b.0) { a } else { b })
}

/// `an internal`, `a private`.
fn article(level: AccessLevel) -> String {
    let word = level.word();
    format!("{} {word}", if word.starts_with(['i', 'o']) { "an" } else { "a" })
}

/// Checks what declarations name, after extensions were merged into their
/// types.
pub(super) fn declarations(program: &Program, cx: &Checker) -> Result<()> {
    let a = &cx.access;
    // Everything is internal.
    if a.marks.values().all(|m| m.level == AccessLevel::Internal && m.set == m.level) {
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
                if a.module(at.start).is_none() || standins::is_stand_in(&s.name) {
                    continue;
                }
                let what = if s.is_actor {
                    "actor"
                } else if s.is_class && !s.noncopyable {
                    "class"
                } else {
                    "struct"
                };
                if let Some((p, span)) = &s.superclass {
                    let (scope, parent) = a.type_scope(p);
                    if !d.can_name(at, &scope) {
                        let must = d.must(at, &scope);
                        return Err(Diagnostic::error(
                            at,
                            format!("class {must} because its superclass is {}", parent.word()),
                        ));
                    }
                    if a.mark(at.start).level == AccessLevel::Open && parent < AccessLevel::Open {
                        return Err(Diagnostic::error(*span, format!("superclass '{p}' of open class must be open")));
                    }
                }
                d.type_generics(what, &s.generics, at)?;
                d.members(&s.name, at, &s.methods, &s.statics, &extended)?;
                for f in &s.fields {
                    if let Some(t) = &f.ty {
                        d.names("property", "type", t, f.span)?;
                    }
                }
                d.witnesses(at, &s.name, &s.conforms, &s.methods, &s.fields, &s.statics)?;
            }
            Item::Enum(e) => {
                if a.module(e.name_span.start).is_none() {
                    continue;
                }
                d.type_generics("enum", &e.generics, e.name_span)?;
                d.members(&e.name, e.name_span, &e.methods, &e.statics, &extended)?;
                let level = a.mark(e.name_span.start).level.clamp(AccessLevel::Internal, AccessLevel::Public);
                for c in &e.cases {
                    for (_, t) in &c.payload {
                        if let Some((scope, inner)) = d.least(t)
                            && !d.can_name(e.name_span, &scope)
                        {
                            return Err(Diagnostic::error(
                                c.span,
                                format!("enum case in {} enum uses {} type", article(level), article(inner)),
                            ));
                        }
                    }
                }
                d.witnesses(e.name_span, &e.name, &e.conforms, &e.methods, &[], &e.statics)?;
            }
            Item::TypeAlias { name, name_span, ty, .. } => {
                d.owner = name.rsplit_once('.').map_or(String::new(), |(o, _)| o.to_string());
                d.names("type alias", "underlying type", ty, *name_span)?;
            }
            Item::Func(f) => d.signature("function", f)?,
            Item::Stmt(Stmt { kind: StmtKind::VarDecl { mutable, name_span, ty: Some(t), .. }, .. }) => {
                d.names(if *mutable { "variable" } else { "constant" }, "type", t, *name_span)?;
            }
            Item::Stmt(_) | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }
    let mut protocols: Vec<&ProtocolDecl> = cx.protocols.values().collect();
    protocols.sort_by_key(|p| p.name_span.start);
    for p in protocols {
        if a.module(p.name_span.start).is_none() {
            continue;
        }
        d.owner.clone_from(&p.name);
        d.generics = p.assoc.iter().map(|x| x.name.clone()).collect();
        for (n, span) in &p.parents {
            let (scope, parent) = a.type_scope(n);
            if !d.can_name(p.name_span, &scope) {
                let mark = a.mark(p.name_span.start);
                let msg = match mark.explicit {
                    true => format!("{} protocol cannot refine {} protocol", mark.level.word(), article(parent)),
                    false => {
                        let must = d.must(p.name_span, &scope);
                        format!("protocol {must} because it refines {} protocol", article(parent))
                    }
                };
                return Err(Diagnostic::error(*span, msg));
            }
        }
        for f in p.funcs.iter().chain(cx.proto_ext_members.get(&p.name).into_iter().flatten()) {
            d.signature("method", f)?;
        }
        for x in &p.props {
            d.names("property", "type", &x.ty, x.name_span)?;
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
    /// Where the type called `name` can be used, and its level, if not
    /// everywhere.
    fn name(&self, name: &str) -> Option<(Scope, AccessLevel)> {
        let a = &self.cx.access;
        let first = name.split('.').next().unwrap_or(name);
        if first == "Self" || self.generics.iter().any(|g| g == first) {
            return None;
        }
        // Nested types are found from the inside out.
        let mut scope = self.owner.as_str();
        let found = loop {
            let full = if scope.is_empty() { name.to_string() } else { format!("{scope}.{name}") };
            if a.types.contains_key(&full) {
                break a.type_scope(&full);
            }
            if scope.is_empty() {
                return None;
            }
            scope = scope.rsplit_once('.').map_or("", |(o, _)| o);
        };
        (found.0 != Scope::Public).then_some(found)
    }

    /// The narrowest scope of the types `t` names, and that type's level,
    /// if they cannot be used everywhere.
    fn least(&self, t: &TypeRef) -> Option<(Scope, AccessLevel)> {
        let all = |ts: &mut dyn Iterator<Item = &TypeRef>| narrowest(ts.filter_map(|t| self.least(t)));
        match &t.kind {
            TypeRefKind::Name(n) => self.name(n),
            TypeRefKind::Optional(t, _) | TypeRefKind::Array(t) | TypeRefKind::Member(t, _) => self.least(t),
            TypeRefKind::Tuple(ts) => all(&mut ts.iter().map(|(_, t)| t)),
            TypeRefKind::Dict(k, v) => all(&mut [&**k, &**v].into_iter()),
            TypeRefKind::Func(ps, r, .., e) => all(&mut ps.iter().chain([&**r]).chain(e.as_deref())),
            TypeRefKind::Generic(n, args) => narrowest(self.name(n).into_iter().chain(all(&mut args.iter()))),
            TypeRefKind::Opaque(ps, _) | TypeRefKind::Existential(ps, _) => {
                narrowest(ps.iter().filter_map(|(p, _)| self.name(p)))
            }
        }
    }

    /// Whether what is declared at `at` can name a type of this scope.
    fn can_name(&self, at: Span, scope: &Scope) -> bool {
        let a = &self.cx.access;
        a.module(at.start).is_none() || a.scope(at.start, a.mark(at.start).level).within(scope)
    }

    /// What is wrong with the level of what is declared at `at` and names a
    /// type of this scope.
    fn must(&self, at: Span, scope: &Scope) -> String {
        self.cx.access.must(at, scope)
    }

    /// Checks that the declaration `what` can name `t` as its `part`.
    fn names(&self, what: &str, part: &str, t: &TypeRef, span: Span) -> Result<()> {
        match self.least(t) {
            Some((scope, inner)) if !self.can_name(span, &scope) => Err(self.exposes(what, part, &scope, inner, span)),
            _ => Ok(()),
        }
    }

    fn exposes(&self, what: &str, part: &str, scope: &Scope, inner: AccessLevel, span: Span) -> Diagnostic {
        let must = self.must(span, scope);
        Diagnostic::error(span, format!("{what} {must} because its {part} uses {} type", article(inner)))
    }

    /// Checks the constraints of a generic type.
    fn type_generics(&mut self, what: &str, generics: &[GenericParam], span: Span) -> Result<()> {
        self.generics = generics.iter().map(|g| g.name.clone()).collect();
        self.constraints(what, generics, span)
    }

    fn constraints(&self, what: &str, generics: &[GenericParam], span: Span) -> Result<()> {
        let inner = narrowest(generics.iter().flat_map(|g| &g.constraints).filter_map(|(p, _)| self.name(p)));
        match inner {
            Some((scope, inner)) if !self.can_name(span, &scope) => {
                Err(self.exposes(&format!("generic {what}"), "generic parameter", &scope, inner, span))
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
                self.names("property", "type", t, s.name_span)?;
            }
        }
        Ok(())
    }

    fn signature(&mut self, what: &str, f: &FuncDecl) -> Result<()> {
        let property = matches!(f.kind, FuncKind::Getter | FuncKind::StaticGetter | FuncKind::Setter);
        let what = match f.kind {
            FuncKind::Init => "initializer",
            _ if is_named(&f.name, "subscript") => "subscript",
            _ if property => "property",
            _ => what,
        };
        let outer = self.generics.len();
        self.generics.extend(f.generics.iter().map(|g| g.name.clone()));
        let r = (|| {
            self.constraints(what, &f.generics, f.name_span)?;
            let generic = !f.generics.is_empty();
            let what = if generic { format!("generic {what}") } else { what.to_string() };
            let part = if what.ends_with("subscript") { "index" } else { "parameter" };
            for p in f.params.iter().filter(|_| what != "property") {
                self.names(&what, part, &p.ty, f.name_span)?;
            }
            match &f.ret {
                Some(t) if what == "property" => self.names(&what, "type", t, f.name_span),
                Some(t) if what.ends_with("subscript") => self.names(&what, "element type", t, f.name_span),
                Some(t) => self.names(&what, "result", t, f.name_span),
                None => Ok(()),
            }
        })();
        self.generics.truncate(outer);
        r
    }

    /// Checks that what a type implements of protocols can be used wherever
    /// the type and the protocol can.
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
        let (own, _) = a.type_scope(name);
        let stored = fields.iter().map(|f| (&f.name, f.span, false));
        let stored: Vec<_> = stored.chain(statics.iter().map(|s| (&s.name, s.name_span, true))).collect();
        for p in self.cx.protocol_closure(conforms.iter().map(|(p, _)| p.clone())) {
            let (scope, level) = a.type_scope(&p);
            let needed = if scope.within(&own) { &scope } else { &own };
            let fail = |what: &str, span: Span| {
                let why = match *needed == scope {
                    true => format!(
                        "declared {} because it matches a requirement in {} protocol '{p}'",
                        needed.word(),
                        level.min(AccessLevel::Public).word()
                    ),
                    false => format!(
                        "as accessible as its enclosing type because it matches a requirement in protocol '{p}'"
                    ),
                };
                Diagnostic::error(span, format!("{what} must be {why}"))
            };
            let hidden = |at: Span| !needed.within(&a.scope(at.start, a.mark(at.start).level));
            let hidden_set = |at: Span| !needed.within(&a.scope(at.start, a.mark(at.start).set));
            let settable = |name: &str| {
                let p = self.cx.protocols.get(&p);
                p.is_some_and(|p| p.props.iter().any(|x| x.name == name && x.settable))
            };
            for m in methods {
                if m.name_span == at || !hidden(m.name_span) || !self.cx.requires(&p, m.kind, &m.name, &param_labels(m))
                {
                    continue;
                }
                let labels = labels_str(&param_labels(m));
                let what = match m.kind {
                    _ if is_named(&m.name, "subscript") => "subscript".to_string(),
                    FuncKind::Getter | FuncKind::StaticGetter => format!("property '{}'", m.name),
                    FuncKind::Init => format!("initializer 'init({labels})'"),
                    _ if is_named(&m.name, FAILABLE) => format!("initializer 'init({labels})'"),
                    _ => format!("method '{}'", m.name),
                };
                return Err(fail(&what, m.name_span));
            }
            for m in methods.iter().filter(|m| m.kind == FuncKind::Setter && !is_named(&m.name, "subscript")) {
                if settable(&m.name) && hidden_set(m.name_span) {
                    return Err(fail(&format!("setter for property '{}'", m.name), m.name_span));
                }
            }
            for (f, span, is_static) in &stored {
                let kind = if *is_static { FuncKind::StaticGetter } else { FuncKind::Getter };
                // The compiler's `allCases` is where the protocol is named.
                let synthesized = conforms.iter().any(|(_, s)| s == span);
                if synthesized || !self.cx.requires(&p, kind, f, &[]) {
                    continue;
                }
                if hidden(*span) {
                    return Err(fail(&format!("property '{f}'"), *span));
                }
                if settable(f) && hidden_set(*span) {
                    return Err(fail(&format!("setter for property '{f}'"), *span));
                }
            }
        }
        Ok(())
    }
}

impl Checker {
    /// Whether protocol `p` itself requires this member.
    pub(super) fn requires(&self, p: &str, kind: FuncKind, name: &str, labels: &[Option<String>]) -> bool {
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
        // Most programs are one module, and use no levels.
        if !self.access.checks || sig.decl == Span::default() {
            return None;
        }
        let (id, _) = sig.owner?;
        let level = if sig.kind == FuncKind::Init {
            self.access.init_level(sig.decl, &sig.labels, self.struct_spans[id.0 as usize])
        } else {
            let mark = self.access.mark(sig.decl.start);
            if sets(sig) { mark.set } else { mark.level }
        };
        let level = self.access.hidden(sig.decl.start, level, at)?;
        let ok = !sets(sig) && self.required(id, sig.kind, &sig.name, &sig.labels, at);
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
        if !self.access.checks {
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
        if !self.access.checks {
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

/// Whether `sig` is a setter.
fn sets(sig: &FuncSig) -> bool {
    sig.kind == FuncKind::Setter || plain(&sig.name) == crate::parser::SUBSCRIPT_SETTER
}

/// The name of the member that `sig` is of.
fn member(sig: &FuncSig) -> &str {
    let label = sig.labels.first().and_then(|l| l.as_deref());
    let subscript = if sets(sig) && sig.kind != FuncKind::Setter { "subscript" } else { &sig.name };
    label.and_then(|l| l.strip_prefix(GETTER)).unwrap_or(subscript)
}

pub(super) fn setter_error(name: &str, span: Span, verb: &str) -> Diagnostic {
    let what = match verb {
        "assign to" => "cannot assign to property",
        "pass immutable" => "cannot pass immutable value as inout argument",
        _ => "cannot use mutating member on immutable value",
    };
    if plain(name) == "subscript" {
        let what = if verb == "assign to" { "cannot assign through subscript" } else { what };
        return Diagnostic::error(span, format!("{what}: subscript setter is inaccessible"));
    }
    Diagnostic::error(span, format!("{what}: '{}' setter is inaccessible", plain(name)))
}

/// Checks every use of a member in the checked `program`, and the types of
/// public properties that are declared without one.
pub(super) fn check(program: &Program, cx: &Checker) -> Result<()> {
    let mut found: Vec<Diagnostic> = Vec::new();
    inferred_types(program, cx, &mut found);
    if cx.access.checks {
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
                Item::Struct(StructDecl { name_span, fields, methods, statics, .. }) => {
                    fields.iter().filter_map(|f| f.default.as_ref()).for_each(|e| w.expr(e));
                    statics.iter().for_each(|s| w.expr(&s.init));
                    w.methods(methods, *name_span);
                }
                Item::Enum(EnumDecl { name_span, methods, statics, .. }) => {
                    statics.iter().for_each(|s| w.expr(&s.init));
                    w.methods(methods, *name_span);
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
        if a.module(at).is_some()
            && let Some((name, scope, inner)) = cx.hidden_type(t)
            && !a.scope(at, a.mark(at).level).within(&scope)
        {
            let must = a.must(span, &scope);
            found.push(Diagnostic::error(
                span,
                format!("{what} {must} because its type '{name}' uses {} type", article(inner)),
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
    /// `t`'s name, the narrowest scope of the types in it, and that type's
    /// level, if they cannot be used everywhere.
    fn hidden_type(&self, t: Type) -> Option<(String, Scope, AccessLevel)> {
        let mut out: Vec<(Scope, AccessLevel)> = Vec::new();
        let mut left = vec![t];
        while let Some(t) = left.pop() {
            if let Type::Struct(id) | Type::Class(id) | Type::Enum(id) = t {
                let info = self.struct_info(id);
                let (name, args) = match &info.type_args {
                    Some((n, args)) => (n, args.clone()),
                    None => (&info.name, Vec::new()),
                };
                out.push(self.access.type_scope(name));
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
                out.push(self.access.type_scope(&p));
            }
        }
        let (scope, level) = narrowest(out.into_iter()).filter(|(s, _)| *s != Scope::Public)?;
        Some((t.to_string(), scope, level))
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
        // Where it is declared, or, for `private` at the top level, not.
        let a = &self.cx.access;
        let module = if level == AccessLevel::Private && a.owner(decl).is_none() { None } else { a.module(decl) };
        self.found.push(inaccessible(name, level, module, span));
    }

    /// Reports the member declared at `decl` of type `id` if it is not
    /// accessible at `span`.
    fn stored(&mut self, id: StructId, kind: FuncKind, name: &str, decl: usize, span: Span) {
        let level = self.cx.access.mark(decl).level;
        if let Some(level) = self.cx.access.hidden(decl, level, span.start)
            && !self.cx.required(id, kind, name, &[], span.start)
        {
            self.report(name, decl, level, span);
        }
    }

    fn function(&mut self, symbol: &str, span: Span) {
        let Some(sig) = self.cx.all_sigs.get(symbol) else { return };
        let Some(level) = self.cx.hidden_member(sig, span.start) else { return };
        match sig.kind {
            FuncKind::Init => self.initializer(sig.owner.unwrap().0, sig.decl.start, level, None, span),
            _ if sets(sig) => self.found.push(setter_error(member(sig), span, "assign to")),
            _ => self.report(member(sig), sig.decl.start, level, span),
        }
    }

    /// Reports the initializer declared at `decl` (at the struct itself for
    /// the memberwise one, which this property makes private).
    fn initializer(&mut self, id: StructId, decl: usize, level: AccessLevel, private: Option<&str>, span: Span) {
        let name = &self.cx.struct_info(id).name;
        let name = name.split('<').next().unwrap_or(name);
        let short = name.rsplit('.').next().unwrap_or(name);
        let module = self.cx.access.module(decl).unwrap_or_default();
        let word = level.word();
        let written = self.cx.struct_spans[id.0 as usize].start != decl;
        let note = match private {
            Some(f) => format!("the initializer the compiler writes for '{short}' is {word} because '{f}' is"),
            None if level < AccessLevel::Internal => format!("it is declared '{word}'"),
            None if written => format!("it is declared in module '{module}' without 'public'"),
            None => format!(
                "module '{module}' declares no 'public init' for '{short}': the initializer the compiler writes is internal"
            ),
        };
        let what = format!("'{short}' initializer is inaccessible due to '{word}' protection level");
        self.found.push(Diagnostic::error(span, what).with_note(note));
    }

    /// The methods of the type named at `owner`. Those the compiler writes
    /// (`==`), which are where the type is named, may use all of it.
    fn methods(&mut self, methods: &[FuncDecl], owner: Span) {
        methods.iter().filter(|m| m.name_span != owner).for_each(|m| self.block(&m.body));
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
            PatternKind::OptionalSome(p) | PatternKind::Cast(p, ..) => self.pattern(p),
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
                        CallTarget::Init(id, given) => {
                            let decl = cx.struct_spans[id.0 as usize].start;
                            let labels: Vec<Option<String>> = match &e.kind {
                                ExprKind::Call { args, .. } => args.iter().map(|a| a.label.clone()).collect(),
                                _ => Vec::new(),
                            };
                            if let Some(level) = cx.access.hidden(decl, AccessLevel::Internal, span.start)
                                && !cx.required(*id, FuncKind::Init, "init", &labels, span.start)
                            {
                                self.initializer(*id, decl, level, None, span);
                            }
                            // Private properties are declared in the
                            // struct's own body.
                            if let Some((field, level)) = cx.access.memberwise(cx.struct_info(*id), given)
                                && let Some(at) = cx.field_decl(*id, field)
                                && cx.access.hides(at, level, span.start)
                            {
                                self.initializer(*id, decl, level, Some(field), span);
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

/// Reports a function that is private to a file and declared once more, with
/// the same types, where the file sees it.
pub(super) fn redeclared(cx: &Checker) -> Result<()> {
    let private = |s: &FuncSig| s.name.split_once(MARK).is_some_and(|(_, m)| m.starts_with(PRIVATE));
    for f in cx.funcs.values().filter(|s| private(s)) {
        let twice = cx.funcs.values().find(|s| {
            !private(s)
                && plain(&s.name) == plain(&f.name)
                && (&s.labels, &s.params) == (&f.labels, &f.params)
                && cx.access.module(s.decl.start) == cx.access.module(f.decl.start)
        });
        if let Some(s) = twice {
            let last = if s.decl.start > f.decl.start { s } else { f };
            return Err(redeclared::redeclaration(&f.name, Some(&f.labels), last.decl));
        }
    }
    Ok(())
}
