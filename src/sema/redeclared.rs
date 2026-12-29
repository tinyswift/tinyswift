//! Declarations that may not share a name: `struct B` and `protocol B`,
//! `var n: Int` and `func n()`. Runs before type checking, on the program's
//! own declarations. Functions that differ in their parameter types are told
//! apart later, once those are known.

use super::access::Access;
use super::constraints::text;
use super::*;

enum What {
    /// A type, a protocol, an alias or an associated type.
    Type,
    Variable,
    /// The labels, the parameter types and result as written, and whether
    /// it is generic.
    Function(Vec<Option<String>>, String, bool),
    /// An enum case: the labels of its values, and the types that the
    /// function that makes it has.
    Case(Vec<Option<String>>, String),
}

struct Declared {
    what: What,
    at: Span,
    /// Where its access level is noted.
    mark: usize,
    /// Members of the type itself; types and enum cases are such members.
    is_static: bool,
    /// Only some instances of the generic type have it.
    conditional: bool,
}

/// Declarations by module, by the type they are in, and by name.
type Scopes<'a> = HashMap<(Option<&'a str>, String, String), Vec<Declared>>;

/// `invalid redeclaration of 'f(to:)'`. A function without any labels is
/// shown as `f`, as Swift does, or `f()` without parameters; an operator
/// has none.
pub(super) fn redeclaration(name: &str, labels: Option<&[Option<String>]>, at: Span) -> Diagnostic {
    let special = is_named(name, "init") || is_named(name, "subscript");
    let operator = !name.starts_with(|c: char| c.is_alphabetic() || c == '_');
    let shown = match labels {
        _ if operator => name.to_string(),
        Some(l) if special || l.is_empty() || l.iter().any(Option::is_some) => format!("{name}({})", labels_str(l)),
        _ => name.to_string(),
    };
    Diagnostic::error(at, format!("invalid redeclaration of '{shown}'"))
}

/// Whether two declarations of one name in one scope exclude each other.
fn conflict(a: &Declared, b: &Declared) -> bool {
    // Constraints tell functions apart, and variables, but not one from the
    // other.
    let apart = a.conditional || b.conditional;
    a.is_static == b.is_static
        && match (&a.what, &b.what) {
            (What::Type, _) | (_, What::Type) => true,
            (What::Variable, What::Variable) => !apart,
            (What::Variable, What::Function(labels, ..) | What::Case(labels, _))
            | (What::Function(labels, ..) | What::Case(labels, _), What::Variable) => labels.is_empty(),
            (What::Case(x, _), What::Case(y, _)) => x.is_empty() || y.is_empty() || x == y,
            (What::Function(x, s, false), What::Function(y, t, false)) => !apart && x == y && s == t,
            (What::Function(x, s, false), What::Case(y, t)) | (What::Case(x, s), What::Function(y, t, false)) => {
                !apart && x == y && s == t
            }
            (What::Function(..), _) | (_, What::Function(..)) => false,
        }
}

/// The types of a function as written: of its parameters, and its result.
fn signature(params: impl Iterator<Item = String>, result: &str, is_async: bool) -> String {
    format!("({}) {is_async} -> {result}", params.collect::<Vec<_>>().join(", "))
}

struct Finder<'a> {
    access: &'a Access,
    scopes: Scopes<'a>,
    /// The first declaration in the source that repeats an earlier one.
    first: Option<(Span, Diagnostic)>,
}

impl Finder<'_> {
    fn add(&mut self, scope: &str, name: &str, new: Declared) {
        let labels = |d: &Declared| match &d.what {
            What::Type | What::Variable => None,
            What::Function(labels, ..) => Some(labels.clone()),
            What::Case(labels, _) => Some(labels.clone()).filter(|l| !l.is_empty()),
        };
        let key = (self.access.module(new.at.start), scope.to_string(), name.to_string());
        let all = self.scopes.entry(key).or_default();
        let mut repeated = Vec::new();
        // Two that cannot see each other, private to their files, are apart.
        let access = self.access;
        let meet = |a: &Declared, b: &Declared| {
            access.allows_member(a.mark, b.at.start) || access.allows_member(b.mark, a.at.start)
        };
        for old in all.iter().filter(|old| conflict(old, &new) && meet(old, &new)) {
            let later = if old.at.start > new.at.start { old } else { &new };
            repeated.push((later.at, redeclaration(name, labels(later).as_deref(), later.at)));
        }
        all.push(new);
        repeated.into_iter().for_each(|(at, error)| self.report(at, error));
    }

    /// A type's name, which has the types around it in front.
    fn type_name(&mut self, name: &str, at: Span) {
        let (scope, name) = name.rsplit_once('.').unwrap_or(("", name));
        self.add(scope, name, Declared { what: What::Type, at, mark: at.start, is_static: true, conditional: false });
    }

    /// `struct S<T, T>`
    fn generics(&mut self, generics: &[GenericParam]) {
        for (i, g) in generics.iter().enumerate() {
            if generics[..i].iter().any(|h| h.name == g.name) {
                self.report(g.span, redeclaration(&g.name, None, g.span));
            }
        }
    }

    fn report(&mut self, at: Span, error: Diagnostic) {
        if self.first.as_ref().is_none_or(|(first, _)| at.start < first.start) {
            self.first = Some((at, error));
        }
    }

    fn function(&mut self, scope: &str, f: &FuncDecl, conditional: bool) {
        let conditional = conditional || !f.requires.is_empty();
        let is_static =
            scope.is_empty() || matches!(f.kind, FuncKind::Static | FuncKind::StaticGetter | FuncKind::Init);
        let what = match f.kind {
            FuncKind::Setter | FuncKind::Deinit => return,
            FuncKind::Getter | FuncKind::StaticGetter if !is_named(&f.name, "subscript") => What::Variable,
            _ => {
                let params = f.params.iter().map(|p| format!("{}{}", if p.inout { "&" } else { "" }, text(&p.ty)));
                let result = f.ret.as_ref().map_or("Void".to_string(), text);
                let own = result == "Self" || scope.rsplit('.').next() == Some(&result);
                let types = signature(params, if own { scope } else { &result }, f.is_async);
                What::Function(param_labels(f), types, !f.generics.is_empty())
            }
        };
        self.add(scope, &f.name, Declared { what, at: f.name_span, mark: f.name_span.start, is_static, conditional });
    }

    fn variable(&mut self, scope: &str, name: &str, at: Span, is_static: bool, conditional: bool) {
        self.add(scope, name, Declared { what: What::Variable, at, mark: at.start, is_static, conditional });
    }

    fn members(
        &mut self,
        scope: &str,
        fields: &[FieldDecl],
        methods: &[FuncDecl],
        statics: &[StaticDecl],
        conditional: bool,
    ) {
        for f in fields {
            let (what, at, mark) = (What::Variable, f.name_span, f.span.start);
            self.add(scope, &f.name, Declared { what, at, mark, is_static: false, conditional });
        }
        // (The getter of a property with observers is where that is.)
        let observes = |m: &FuncDecl| m.kind == FuncKind::Getter && fields.iter().any(|f| f.name_span == m.name_span);
        methods.iter().filter(|m| !observes(m)).for_each(|f| self.function(scope, f, conditional));
        statics.iter().for_each(|s| self.variable(scope, &s.name, s.name_span, true, conditional));
    }
}

pub(super) fn check(program: &Program, access: &Access) -> Result<()> {
    let mut finder = Finder { access, scopes: HashMap::new(), first: None };
    let protocols: HashSet<&str> = program
        .items
        .iter()
        .filter_map(|i| match i {
            Item::Protocol(p) => Some(p.name.as_str()),
            _ => None,
        })
        .collect();
    for item in &program.items {
        match item {
            Item::Protocol(p) => {
                finder.type_name(&p.name, p.name_span);
                p.assoc.iter().for_each(|a| finder.type_name(&format!("{}.{}", p.name, a.name), a.span));
                p.props.iter().for_each(|v| finder.variable(&p.name, &v.name, v.name_span, v.is_static, false));
                p.funcs.iter().for_each(|f| finder.function(&p.name, f, false));
            }
            Item::Extension(e) => {
                let conditional = !e.requires.is_empty() || e.arguments.is_some();
                // A protocol's requirements are apart from what extensions
                // of it have.
                let scope = match protocols.contains(e.target.as_str()) {
                    true => format!("extension {}", e.target),
                    false => e.target.clone(),
                };
                finder.members(&scope, &e.fields, &e.methods, &e.statics, conditional);
            }
            // Global variables outside `main.swift`.
            Item::Enum(e) if e.name == FILE_GLOBALS => finder.members("", &[], &e.methods, &e.statics, false),
            Item::Enum(e) => {
                finder.type_name(&e.name, e.name_span);
                finder.generics(&e.generics);
                for c in &e.cases {
                    let labels = c.payload.iter().map(|(l, _)| l.clone()).collect();
                    let types = signature(c.payload.iter().map(|(_, t)| text(t)), &e.name, false);
                    let what = What::Case(labels, types);
                    let (at, mark) = (c.span, c.span.start);
                    finder.add(&e.name, &c.name, Declared { what, at, mark, is_static: true, conditional: false });
                }
                finder.members(&e.name, &[], &e.methods, &e.statics, false);
            }
            Item::Struct(s) => {
                finder.type_name(&s.name, s.name_span);
                finder.generics(&s.generics);
                finder.members(&s.name, &s.fields, &s.methods, &s.statics, false);
            }
            Item::TypeAlias { name, name_span, .. } => finder.type_name(name, *name_span),
            Item::Func(f) => finder.function("", f, false),
            Item::Stmt(s) => match &s.kind {
                StmtKind::VarDecl { name, name_span, .. } => finder.variable("", name, *name_span, true, false),
                StmtKind::TupleDecl { names, .. } => {
                    names.iter().flatten().for_each(|(n, at)| finder.variable("", n, *at, true, false));
                }
                _ => {}
            },
        }
    }
    finder.first.map_or(Ok(()), |(_, d)| Err(d))
}
