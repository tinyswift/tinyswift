//! A namespace per module. The sources of a package and of its
//! dependencies are compiled as one program, so before type checking
//! this pass decides what every name means where it is used:
//!
//! * a file sees its own module's declarations, and the `public` ones of
//!   the modules it imports; its own module's win;
//! * `Module.name` names a declaration of that module (`qualify` makes it
//!   one token before parsing);
//! * a top-level declaration whose name another module or the library
//!   declares too is renamed `name<MARK>Module`, along with its uses, so
//!   that the type checker never sees two of one name. Messages and
//!   output show names without the mark (`plain`);
//! * functions of one name in several visible modules stay overloads of
//!   each other: a use of them names an entry of `Program::overloads`.
//!
//! Local variables and members shadow top-level names, so the pass keeps
//! track of scopes; it leaves to the type checker what it does not find.

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::ast::*;
use crate::diag::{Diagnostic, Result, SourceFile, Span};
use crate::lexer::{StrPart, Tok, Token};
use crate::sema;

/// Separates a renamed declaration's name from its module. The lexer
/// takes this private-use character for a letter, so generated code can
/// hold such names, but no Swift identifier may contain it.
pub const MARK: char = '\u{E000}';

/// What follows the mark, before the file's number, in the name of a
/// declaration private to a file. (No module's name starts with a digit.)
pub const PRIVATE: &str = "0f";

/// At the end of the name of a set of functions, for those of them that the
/// type checker does not know itself.
pub const OWN: &str = "o";

/// The modules a program is made of.
#[derive(Clone, Debug, Default, Hash)]
pub struct Modules {
    /// The module being built.
    pub root: String,
    /// The modules of its dependencies.
    pub names: Vec<String>,
    /// The dependencies' source files, by name, and their modules. Other
    /// files belong to `root`.
    pub files: Vec<(String, String)>,
}

/// `text` without the modules in renamed declarations' names.
pub fn plain(text: &str) -> Cow<'_, str> {
    if !text.contains(MARK) {
        return Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(text.len());
    let mut skipping = false;
    for c in text.chars() {
        skipping = c == MARK || skipping && (c.is_alphanumeric() || c == '_');
        if !skipping {
            out.push(c);
        }
    }
    Cow::Owned(out)
}

/// What the library's types that stand for others are called in Swift.
const SHOWN: [(&str, &str); 11] = [
    ("__UTF8View", "String.UTF8View"),
    ("__UTF8Part", "Substring.UTF8View"),
    ("__UTF16View", "String.UTF16View"),
    ("__ScalarView", "String.UnicodeScalarView"),
    ("__ScalarPart", "Substring.UnicodeScalarView"),
    ("__OwnedSlots<", "UnsafeMutablePointer<"),
    ("__MutableSlots<", "UnsafeMutablePointer<"),
    ("__Slots<", "UnsafePointer<"),
    ("__AnySequence<", "any Sequence<"),
    ("__AnyCollection<", "any Collection<"),
    ("__AnyElements<", "any IteratorProtocol<"),
];

/// `plain` for messages: when they name declarations of one name in
/// several modules, `Module.name` tells them apart.
pub fn plain_message(text: &str) -> Cow<'_, str> {
    if let Some((hidden, shown)) = SHOWN.iter().find(|(hidden, _)| text.contains(hidden)) {
        return Cow::Owned(plain_message(&text.replace(hidden, shown)).into_owned());
    }
    if let Some((before, rest)) = text.split_once("__Metatype<") {
        let mut depth = 1;
        let mut last = ' ';
        let end = rest.find(|c: char| {
            depth += match c {
                '<' => 1,
                '>' if last != '-' => -1,
                _ => 0,
            };
            last = c;
            depth == 0
        });
        if let Some(end) = end {
            let text = format!("{before}{}.Type{}", &rest[..end], &rest[end + 1..]);
            return Cow::Owned(plain_message(&text).into_owned());
        }
    }
    if !text.contains(MARK) {
        return Cow::Borrowed(text);
    }
    let is_word = |c: char| c.is_alphanumeric() || c == '_' || c == MARK;
    // Pieces that are words, and what is between them.
    let mut words: Vec<&str> = Vec::new();
    let mut rest = text;
    while let Some(first) = rest.chars().next() {
        let word = is_word(first);
        let end = rest.find(|c: char| is_word(c) != word).unwrap_or(rest.len());
        words.push(&rest[..end]);
        rest = &rest[end..];
    }
    let mut out = String::new();
    for w in &words {
        let Some((name, module)) = w.split_once(MARK) else {
            out.push_str(w);
            continue;
        };
        let others = words.iter().any(|o| o != w && o.split(MARK).next() == Some(name));
        if others && !module.starts_with(|c: char| c.is_ascii_digit()) {
            out.push_str(module);
            out.push('.');
        }
        out.push_str(name);
    }
    Cow::Owned(out)
}

/// The names declared at the top level, by module.
fn top_level(tokens: &[Token], file: &SourceFile) -> HashMap<String, HashSet<String>> {
    let mut out: HashMap<String, HashSet<String>> = HashMap::new();
    let mut depth = 0usize;
    for (i, t) in tokens.iter().enumerate() {
        match &t.tok {
            Tok::LBrace => depth += 1,
            Tok::RBrace => depth = depth.saturating_sub(1),
            Tok::Eof => depth = 0,
            _ if depth > 0 => {}
            tok => {
                let keyword = match tok {
                    Tok::Func | Tok::Struct | Tok::Enum | Tok::Let | Tok::Var => true,
                    Tok::Ident(k) => matches!(k.as_str(), "class" | "protocol" | "typealias" | "actor"),
                    _ => false,
                };
                if keyword && let Some(Tok::Ident(n)) = tokens.get(i + 1).map(|t| &t.tok) {
                    out.entry(file.module_at(t.span.start).to_string()).or_default().insert(n.clone());
                }
            }
        }
    }
    out
}

/// Turns each `Module.name` into one token, for the modules a file
/// imports and its own.
pub fn qualify(mut tokens: Vec<Token>, file: &SourceFile) -> Vec<Token> {
    if !file.has_dependencies() {
        return tokens;
    }
    let top = top_level(&tokens, file);
    // Per file, the modules it can name: those imported, but for the names
    // it (or its module, at top level) gives to something else.
    let mut visible: Vec<HashSet<String>> =
        (0..file.file_count()).map(|i| HashSet::from([file.module_at(file.file_start(i)).to_string()])).collect();
    let word = |t: Option<&Token>| match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => Some(n.clone()),
        _ => None,
    };
    for (i, t) in tokens.iter().enumerate() {
        if matches!(&t.tok, Tok::Ident(k) if k == "import")
            && let Some(m) = word(tokens.get(i + 1))
            && file.modules.contains(&m)
        {
            visible[file.file_of(t.span.start)].insert(m);
        }
    }
    for (i, names) in visible.iter_mut().enumerate() {
        let own = top.get(file.module_at(file.file_start(i)));
        names.retain(|m| own.is_none_or(|o| !o.contains(m)));
    }
    for (i, t) in tokens.iter().enumerate() {
        let next = tokens.get(i + 1);
        let declares = match &t.tok {
            Tok::Let | Tok::Var | Tok::For | Tok::Func => true,
            // A parameter: `(name: T`, `, name: T`, `label name: T`.
            Tok::LParen | Tok::Comma | Tok::Ident(_) => {
                matches!(tokens.get(i + 2).map(|t| &t.tok), Some(Tok::Colon)) && next.is_some_and(|n| !n.newline_before)
            }
            _ => false,
        };
        if declares && let Some(n) = word(next) {
            visible[file.file_of(t.span.start)].remove(&n);
        }
    }
    join(&mut tokens, file, &top, &visible);
    tokens
}

fn join(
    tokens: &mut Vec<Token>,
    file: &SourceFile,
    top: &HashMap<String, HashSet<String>>,
    visible: &[HashSet<String>],
) {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let rest = std::mem::take(tokens);
    for mut t in rest {
        if let Tok::Str(parts) = &mut t.tok {
            for p in parts {
                if let StrPart::Interp(toks) = p {
                    join(toks, file, top, visible);
                }
            }
        }
        // `module` `.` was pushed, and `t` is the name after it.
        if let Tok::Ident(n) = &t.tok
            && let [before @ .., m, dot] = out.as_slice()
            && dot.tok == Tok::Dot
            && let Tok::Ident(module) = &m.tok
            && !matches!(before.last(), Some(b) if b.tok == Tok::Dot)
            && visible[file.file_of(m.span.start)].contains(module)
            && top.get(module).is_some_and(|names| names.contains(n))
        {
            let mut joined = m.clone();
            joined.tok = Tok::Ident(format!("{n}{MARK}{module}"));
            joined.span = m.span.to(t.span);
            out.truncate(out.len() - 2);
            t = joined;
        }
        out.push(t);
    }
    *tokens = out;
}

/// A top-level declaration.
struct Decl {
    func: bool,
    level: AccessLevel,
    /// What the type checker knows it by.
    real: String,
}

impl Decl {
    fn public(&self) -> bool {
        self.level >= AccessLevel::Public
    }
}

/// What the pass knows about a type (or protocol).
#[derive(Default)]
struct TypeInfo {
    /// Members usable without `self.`, generic parameters and associated
    /// types.
    members: HashSet<String>,
    /// The superclass, protocols, and inherited protocols.
    parents: Vec<String>,
}

#[derive(Clone, Copy, PartialEq)]
enum Use {
    Type,
    Value,
}

struct Resolver<'a> {
    file: &'a SourceFile,
    /// Top-level declarations by module and name, but for those private to
    /// a file.
    decls: HashMap<String, HashMap<String, Decl>>,
    /// The latter, by file.
    private: Vec<HashMap<String, Decl>>,
    /// Where they are named.
    private_at: HashSet<usize>,
    /// The dependencies each file imports.
    imports: Vec<HashSet<String>>,
    /// Types by their real names.
    types: HashMap<String, TypeInfo>,
    /// The files and access levels of nested types, by their real names.
    nested: HashMap<String, (usize, AccessLevel)>,
    /// The names in `Program::overloads`, by what they stand for.
    sets: HashMap<Vec<(String, u8)>, String>,
    // Where the walk is.
    module: String,
    at_file: usize,
    /// The enclosing types' real names, innermost last.
    owners: Vec<String>,
    /// Local variables, functions and generic parameters.
    scopes: Vec<HashSet<String>>,
    /// Only gives these names new ones (see `rename`).
    renames: Option<&'a HashMap<String, String>>,
    seen: Mentions,
    /// Whether `self` is a type.
    in_static: bool,
}

/// What a member says of its type.
#[derive(Default)]
pub struct Mentions {
    /// `Self`
    pub names: bool,
    /// `Self(...)`, or a result `Self`
    pub makes: bool,
    /// The members of `super`.
    pub of_super: Vec<String>,
}

/// Resolves the names in `program`, parsed from `file`. Without
/// dependencies, private declarations and names the library's types have
/// too, there is one namespace, and nothing to do.
pub fn resolve(program: &mut Program, file: &SourceFile) -> Result<()> {
    program.places = file.places();
    program.file_modules =
        (0..file.file_count()).map(|i| file.file_start(i)).map(|s| (s, file.module_at(s).to_string())).collect();
    if !file.has_dependencies()
        && !program.access.values().any(AccessMark::restricted)
        && !program.items.iter().any(|i| declared_names(i).iter().any(|(n, _)| hides_library(n)))
    {
        return Ok(());
    }
    let mut imports = vec![HashSet::new(); file.file_count()];
    for (m, span) in &program.module_imports {
        imports[file.file_of(span.start)].insert(m.clone());
    }
    let (decls, private, private_at) = collect(program, file);
    let mut r = Resolver {
        file,
        decls,
        private,
        private_at,
        imports,
        types: HashMap::new(),
        nested: HashMap::new(),
        sets: HashMap::new(),
        module: String::new(),
        at_file: 0,
        owners: Vec::new(),
        scopes: vec![HashSet::new()],
        renames: None,
        seen: Mentions::default(),
        in_static: false,
    };
    let mut items = std::mem::take(&mut program.items);
    // Headers first: declarations get their real names, and what types
    // inherit is known before any body is looked at.
    for item in &mut items {
        r.enter(item_span(item));
        r.header(item)?;
        if let Item::Struct(StructDecl { name, name_span, .. })
        | Item::Enum(EnumDecl { name, name_span, .. })
        | Item::TypeAlias { name, name_span, .. } = item
            && name.contains('.')
        {
            let level = program.access.get(&name_span.start).copied().unwrap_or_default().level;
            r.nested.insert(name.clone(), (r.at_file, level));
        }
    }
    for item in &mut items {
        r.enter(item_span(item));
        r.item(item)?;
    }
    program.items = items;
    for (name, span) in program.unchecked_sendable.iter_mut().chain(&mut program.final_classes) {
        r.enter(*span);
        *name = r.item_name(name, *span)?;
    }
    for e in program.exposes.iter_mut().chain(&mut program.cdecls) {
        r.enter(e.span);
        e.func = r.item_name(&e.func, e.span)?;
    }
    if file.has_dependencies() {
        let private = r.private.iter().enumerate().map(|(i, decls)| (file.module_at(file.file_start(i)), decls));
        for (module, decls) in r.decls.iter().map(|(m, d)| (m.as_str(), d)).chain(private) {
            program.decl_modules.extend(decls.values().map(|d| (d.real.clone(), module.to_string())));
        }
    }
    program.overloads = r.sets.into_iter().map(|(names, set)| (set, names)).collect();
    // A function that the type checker itself knows comes after all others
    // (see `Checker::builtin_overload`).
    for (set, mut names) in program.overloads.clone() {
        if names.pop_if(|(n, _)| sema::is_builtin(n)).is_some() {
            program.overloads.insert(format!("{set}{OWN}"), names);
        }
    }
    Ok(())
}

/// Gives what `map` names new names in `item`, but where something else
/// hides it. (Not in `Base<T>`, for the generic type `Base`.)
pub fn rename(item: &mut Item, map: &HashMap<String, String>) {
    renamer(map, |r| r.item(item));
}

/// The same for a type.
pub fn rename_type(t: &mut TypeRef, map: &HashMap<String, String>) {
    renamer(map, |r| r.type_ref(t));
}

/// The same for what a `where` asks for.
pub fn rename_requirements(all: &mut [Requirement], map: &HashMap<String, String>) {
    renamer(map, |r| r.requirements(all));
}

fn renamer(map: &HashMap<String, String>, f: impl FnOnce(&mut Resolver) -> Result<()>) -> Mentions {
    let mut r = Resolver {
        file: &SourceFile::new("", ""),
        decls: HashMap::new(),
        private: Vec::new(),
        private_at: HashSet::new(),
        imports: Vec::new(),
        types: HashMap::new(),
        nested: HashMap::new(),
        sets: HashMap::new(),
        module: String::new(),
        at_file: 0,
        owners: Vec::new(),
        scopes: vec![HashSet::new()],
        renames: Some(map),
        seen: Mentions::default(),
        in_static: false,
    };
    // (It looks nothing up that could be missing.)
    let _ = f(&mut r);
    r.seen
}

/// The same for a function.
pub fn rename_func(f: &mut FuncDecl, map: &HashMap<String, String>) {
    renamer(map, |r| r.func(f));
}

/// What `f` says of its type.
pub fn mentions(f: &FuncDecl) -> Mentions {
    let mut f = f.clone();
    renamer(&HashMap::new(), |r| {
        r.in_static = matches!(f.kind, FuncKind::Static | FuncKind::StaticGetter);
        if let Some(t) = &mut f.ret {
            r.type_ref(t)?;
            r.seen.makes = r.seen.names;
        }
        r.func(&mut f)
    })
}

fn item_span(item: &Item) -> Span {
    match item {
        Item::Protocol(p) => p.name_span,
        Item::Extension(e) => e.target_span,
        Item::Enum(e) => e.name_span,
        Item::TypeAlias { name_span, .. } => *name_span,
        Item::Func(f) => f.name_span,
        Item::Struct(s) => s.name_span,
        Item::Stmt(s) => s.span,
    }
}

/// The names an item declares, and where.
fn declared_names(item: &Item) -> Vec<(&str, Span)> {
    match item {
        Item::Protocol(ProtocolDecl { name, .. })
        | Item::Enum(EnumDecl { name, .. })
        | Item::TypeAlias { name, .. }
        | Item::Struct(StructDecl { name, .. })
        | Item::Func(FuncDecl { name, .. }) => vec![(name, item_span(item))],
        Item::Stmt(Stmt { kind: StmtKind::VarDecl { name, name_span, .. }, .. }) => vec![(name, *name_span)],
        Item::Stmt(Stmt { kind: StmtKind::TupleDecl { names, .. }, .. }) => {
            names.iter().flatten().map(|(n, s)| (n.as_str(), *s)).collect()
        }
        Item::Stmt(_) | Item::Extension(_) => Vec::new(),
    }
}

/// Whether a declaration of `name` must be renamed because the library
/// has one: the library's own code uses that, and functions are overloads
/// of the library's. (Nor may a type of the program stand for the associated
/// types that the library's protocols name.)
fn hides_library(name: &str) -> bool {
    matches!(name, "Element" | "Index" | "Indices" | "Iterator" | "SubSequence")
        || sema::library_names().contains_key(name)
        || sema::is_builtin(name)
}

type Decls = HashMap<String, Decl>;

/// The top-level declarations of each module, with their real names, those
/// private to each file, and where the latter are named.
fn collect(program: &Program, file: &SourceFile) -> (HashMap<String, Decls>, Vec<Decls>, HashSet<usize>) {
    let mut found: Vec<(String, String, bool, AccessLevel)> = Vec::new();
    let mut private: Vec<(usize, String, bool, AccessLevel)> = Vec::new();
    let mut private_at = HashSet::new();
    for item in &program.items {
        let span = item_span(item);
        let module = file.module_at(span.start);
        let mut add = |name: &str, func: bool, at: Span| {
            let mark = program.access.get(&at.start).or(program.access.get(&span.start));
            let level = mark.copied().unwrap_or_default().level;
            // Operators belong to all modules, as in Swift, and a nested
            // type to the type around it.
            if name.starts_with(|c: char| c.is_alphabetic() || c == '_') && !name.contains('.') {
                if level < AccessLevel::Internal {
                    private.push((file.file_of(at.start), name.to_string(), func, level));
                    private_at.insert(at.start);
                } else {
                    found.push((module.to_string(), name.to_string(), func, level));
                }
            }
        };
        for (name, at) in declared_names(item) {
            add(name, matches!(item, Item::Func(_)), at);
        }
    }
    let mut modules_of: HashMap<&str, HashSet<&str>> = HashMap::new();
    for (module, name, ..) in &found {
        modules_of.entry(name).or_default().insert(module);
    }
    let root = file.root_module();
    let mut out: HashMap<String, HashMap<String, Decl>> = HashMap::new();
    for (module, name, func, level) in &found {
        let clash = module != root && modules_of[name.as_str()].len() > 1 || hides_library(name);
        let real = if clash { format!("{name}{MARK}{module}") } else { name.clone() };
        let decls = out.entry(module.clone()).or_default();
        let d = decls.entry(name.clone()).or_insert(Decl { func: *func, level: *level, real });
        // Overloads: visible if one is.
        d.level = d.level.max(*level);
    }
    // A file's private names are renamed if any other file, or the rest of
    // the module, declares them too.
    let mut hidden: Vec<Decls> = (0..file.file_count()).map(|_| HashMap::new()).collect();
    for (at, name, func, level) in &private {
        let own = out.get(file.module_at(file.file_start(*at))).and_then(|d| d.get(name));
        let elsewhere = modules_of.contains_key(name.as_str()) || private.iter().any(|(f, n, ..)| f != at && n == name);
        let real = match own {
            // Not overloads: the type checker reports them.
            Some(d) if !(d.func && *func) => d.real.clone(),
            _ if elsewhere || hides_library(name) => format!("{name}{MARK}{PRIVATE}{at}"),
            _ => name.clone(),
        };
        let d = hidden[*at].entry(name.clone()).or_insert(Decl { func: *func, level: *level, real });
        d.level = d.level.max(*level);
    }
    (out, hidden, private_at)
}

impl Resolver<'_> {
    fn enter(&mut self, span: Span) {
        self.at_file = self.file.file_of(span.start);
        self.module = self.file.module_at(span.start).to_string();
    }

    /// The real name of an item declared as `name`: a top-level name of
    /// this module, or `Outer.Inner`, where an extension may have put
    /// `Inner` into another module's type.
    fn item_name(&mut self, name: &str, span: Span) -> Result<String> {
        let (first, rest) = name.split_once('.').map_or((name, None), |(f, r)| (f, Some(r)));
        let own = self.decls.get(&self.module).and_then(|d| d.get(first));
        let private = self.private[self.at_file].get(first);
        let own = match self.private_at.contains(&span.start) {
            true => private.or(own),
            false => own.or(private),
        };
        let real = match own.map(|d| d.real.clone()) {
            Some(r) => r,
            None => self.find(first, span, Use::Type)?.unwrap_or_else(|| first.to_string()),
        };
        Ok(rest.map_or(real.clone(), |r| format!("{real}.{r}")))
    }

    fn header(&mut self, item: &mut Item) -> Result<()> {
        match item {
            Item::Struct(s) => {
                s.name = self.item_name(&s.name, s.name_span)?;
                let parents: Vec<_> = s.superclass.iter().chain(&s.conforms).cloned().collect();
                self.record(&s.name, &parents, &s.generics, &s.fields, &s.methods, &s.statics)?;
            }
            Item::Enum(e) => {
                e.name = self.item_name(&e.name, e.name_span)?;
                let mut parents = e.conforms.clone();
                if let Some(TypeRef { kind: TypeRefKind::Name(n), span }) = &e.raw_type {
                    parents.push((n.clone(), *span));
                }
                self.record(&e.name, &parents, &e.generics, &[], &e.methods, &e.statics)?;
                let info = self.types.get_mut(&e.name).unwrap();
                info.members.extend(e.cases.iter().map(|c| c.name.clone()));
                info.members.extend(["rawValue".to_string(), "allCases".to_string()]);
            }
            Item::Protocol(p) => {
                p.name = self.item_name(&p.name, p.name_span)?;
                self.record(&p.name, &p.parents.clone(), &[], &[], &p.funcs, &[])?;
                let info = self.types.get_mut(&p.name).unwrap();
                info.members.extend(p.props.iter().map(|x| x.name.clone()));
                info.members.extend(p.assoc.iter().map(|x| x.name.clone()));
            }
            Item::Extension(e) => {
                e.target = self.item_name_of_target(&e.target, e.target_span)?;
                self.record(&e.target, &e.conforms.clone(), &[], &e.fields, &e.methods, &e.statics)?;
            }
            Item::TypeAlias { name, name_span, .. } => {
                *name = self.item_name(name, *name_span)?;
                // An alias in a type is found there.
                self.nest(name);
            }
            Item::Func(f) => f.name = self.item_name(&f.name, f.name_span)?,
            Item::Stmt(s) => {
                if let StmtKind::VarDecl { name, name_span, .. } = &mut s.kind {
                    *name = self.item_name(name, *name_span)?;
                }
                if let StmtKind::TupleDecl { names, .. } = &mut s.kind {
                    for (n, span) in names.iter_mut().flatten() {
                        *n = self.item_name(n, *span)?;
                    }
                }
            }
        }
        Ok(())
    }

    fn item_name_of_target(&mut self, target: &str, span: Span) -> Result<String> {
        let mut t = target.to_string();
        self.type_name(&mut t, span)?;
        Ok(t)
    }

    /// Makes `Outer.Inner` a member of `Outer`.
    fn nest(&mut self, name: &str) {
        if let Some((outer, inner)) = name.rsplit_once('.') {
            self.types.entry(outer.to_string()).or_default().members.insert(inner.to_string());
        }
    }

    fn record(
        &mut self,
        name: &str,
        parents: &[(String, Span)],
        generics: &[GenericParam],
        fields: &[FieldDecl],
        methods: &[FuncDecl],
        statics: &[StaticDecl],
    ) -> Result<()> {
        self.nest(name);
        // Errors here come again, in source order, from the walk.
        let parents: Vec<String> = parents
            .iter()
            .map(|(p, span)| {
                let mut p = p.clone();
                let _ = self.type_name(&mut p, *span);
                p
            })
            .collect();
        let info = self.types.entry(name.to_string()).or_default();
        info.parents.extend(parents);
        info.members.extend(generics.iter().map(|g| g.name.clone()));
        info.members.extend(fields.iter().map(|f| f.name.clone()));
        info.members.extend(methods.iter().map(|m| m.name.clone()));
        info.members.extend(statics.iter().map(|s| s.name.clone()));
        Ok(())
    }

    /// Whether type `ty` has a member `name`, its own or inherited.
    fn has_member(&self, ty: &str, name: &str) -> bool {
        let mut seen = HashSet::new();
        let mut left = vec![ty];
        while let Some(t) = left.pop() {
            if !seen.insert(t) {
                continue;
            }
            if let Some(i) = self.types.get(t) {
                if i.members.contains(name) {
                    return true;
                }
                left.extend(i.parents.iter().map(String::as_str));
            }
        }
        false
    }

    /// Whether an enclosing type may have members from the library that
    /// this pass does not know.
    fn in_library_type(&self) -> bool {
        self.owners.iter().any(|o| {
            let first = o.split('.').next().unwrap_or(o);
            let mut seen = HashSet::new();
            let mut left = vec![first];
            while let Some(t) = left.pop() {
                if !seen.insert(t) {
                    continue;
                }
                if matches!(t, "Sequence" | "IteratorProtocol") {
                    return true;
                }
                left.extend(self.types.get(t).into_iter().flat_map(|i| &i.parents).map(String::as_str));
            }
            !self.decls.values().any(|d| d.values().any(|d| d.real == first))
        })
    }

    /// Whether `name` is something nearer than a top-level declaration.
    fn is_local(&self, name: &str) -> bool {
        name == "self"
            || name == "Self"
            || name == "super"
            || self.scopes.iter().any(|s| s.contains(name))
            || self.owners.iter().any(|o| {
                // The members of the types around a nested type, too.
                let mut o = o.as_str();
                loop {
                    if self.has_member(o, name) {
                        return true;
                    }
                    match o.rsplit_once('.') {
                        Some((outer, _)) => o = outer,
                        None => return false,
                    }
                }
            })
    }

    /// The real name of the top-level declaration `name` means here, or
    /// `None` to leave it as it is.
    fn find(&mut self, name: &str, span: Span, used: Use) -> Result<Option<String>> {
        if let Some(map) = self.renames {
            self.seen.names |= name == "Self";
            let hidden = self.scopes.iter().any(|s| s.contains(name));
            return Ok(map.get(name).filter(|_| !hidden).cloned());
        }
        // `Module.name`
        if let Some((n, m)) = name.split_once(MARK) {
            let private = self.private[self.at_file].get(n).filter(|_| m == self.module);
            if let Some(d) = private.or(self.decls.get(m).and_then(|d| d.get(n))) {
                if m != self.module && !d.public() {
                    return Err(inaccessible(n, d.level, Some(m), span));
                }
                return Ok(Some(d.real.clone()));
            }
            return match self.private_in(m, n) {
                Some(level) => Err(inaccessible(n, level, None, span)),
                None => Ok(None),
            };
        }
        if name.starts_with('$') || self.is_local(name) {
            return Ok(None);
        }
        let private = self.private[self.at_file].get(name);
        let own: Vec<&Decl> =
            private.into_iter().chain(self.decls.get(&self.module).and_then(|d| d.get(name))).collect();
        if let Some(d) = own.iter().find(|d| !d.func) {
            return Ok(Some(d.real.clone()));
        }
        let mut seen: Vec<(&str, &Decl)> = self.imports[self.at_file]
            .iter()
            .filter_map(|m| Some((m.as_str(), self.decls.get(m)?.get(name)?)))
            .filter(|(_, d)| d.public())
            .collect();
        seen.sort_by_key(|(m, _)| *m);
        let library = if sema::is_builtin(name) { Some(true) } else { sema::library_names().get(name).copied() };
        if own.is_empty() && seen.is_empty() {
            return match library.is_some() || sema::is_known_name(name) || self.in_library_type() {
                true => Ok(None),
                false => self.missing(name, span).map(|_| None),
            };
        }
        if !own.is_empty() {
            // Its functions are overloads of other modules' functions, but
            // hide anything else.
            seen.retain(|(_, d)| d.func);
        } else if seen.len() > 1 && !seen.iter().all(|(_, d)| d.func) {
            let msg = match used {
                Use::Type => format!("'{name}' is ambiguous for type lookup in this context"),
                Use::Value => format!("ambiguous use of '{name}'"),
            };
            let mut d = Diagnostic::error(span, msg);
            for (m, _) in seen {
                d = d.with_note(format!("found in module '{m}': write '{m}.{name}' to use this one"));
            }
            return Err(d);
        }
        let func = !own.is_empty() || seen[0].1.func;
        // The module's own functions are the nearest, the library's the
        // farthest.
        let mut names: Vec<(String, u8)> = own.iter().map(|d| (d.real.clone(), 0)).collect();
        names.extend(seen.iter().map(|(_, d)| (d.real.clone(), 1)));
        if func && library == Some(true) {
            names.push((name.to_string(), 2));
        }
        if names.len() == 1 {
            return Ok(names.pop().map(|(n, _)| n));
        }
        let next = self.sets.len();
        Ok(Some(self.sets.entry(names).or_insert_with(|| format!("{name}{MARK}{next}")).clone()))
    }

    /// Reports `name` if it is only declared where this file cannot see it.
    fn missing(&self, name: &str, span: Span) -> Result<()> {
        if self.imports[self.at_file].contains(name) {
            return Err(Diagnostic::error(span, format!("expected a member of module '{name}', as in '{name}.name'")));
        }
        let mut others: Vec<(&String, &Decl)> =
            self.decls.iter().filter_map(|(m, d)| Some((m, d.get(name)?))).collect();
        others.sort_by_key(|(m, d)| (!self.imports[self.at_file].contains(*m), !d.public(), *m));
        // One of another file of this module, or, if no other module has
        // any, of theirs.
        let mut modules = std::iter::once(self.module.as_str())
            .chain(self.imports[self.at_file].iter().filter(|_| others.is_empty()).map(String::as_str));
        if let Some(level) = modules.find_map(|m| self.private_in(m, name)) {
            return Err(inaccessible(name, level, None, span));
        }
        let Some((module, d)) = others.first() else { return Ok(()) };
        // A dependency knows nothing of the package that uses it.
        if *module == self.file.root_module() {
            return Err(Diagnostic::error(span, format!("cannot find '{name}' in scope")));
        }
        if d.public() {
            return Err(Diagnostic::error(span, format!("cannot find '{name}' in scope"))
                .with_note(format!("'{name}' is declared in module '{module}': add 'import {module}' to this file")));
        }
        Err(inaccessible(name, d.level, Some(module), span))
    }

    /// The level of the `name` that some file of `module` keeps to itself.
    fn private_in(&self, module: &str, name: &str) -> Option<AccessLevel> {
        let files = self.private.iter().enumerate();
        files
            .filter(|(i, _)| self.file.module_at(self.file.file_start(*i)) == module)
            .find_map(|(_, d)| Some(d.get(name)?.level))
    }

    /// Resolves a type's name, perhaps with nested types: `Outer.Inner`.
    fn type_name(&mut self, name: &mut String, span: Span) -> Result<()> {
        let (first, rest) = name.split_once('.').map_or((name.as_str(), ""), |(f, _)| (f, &name[f.len()..]));
        if let Some(member) = rest.split('.').nth(1) {
            self.module_member(first, span, member, span)?;
        }
        if let Some(real) = self.find(first, span, Use::Type)? {
            *name = format!("{real}{rest}");
        }
        // A nested type named inside the type around it.
        let around = self.owners.iter().rev().map(|o| format!("{o}.{name}")).find(|n| self.nested.contains_key(n));
        let full = around.as_ref().unwrap_or(name);
        for (dot, _) in full.match_indices('.').skip(1) {
            self.nested_type(&full[..dot], span)?;
        }
        self.nested_type(full, span)
    }

    /// Reports the nested type `name` (a real name) if it cannot be used
    /// here.
    fn nested_type(&self, name: &str, span: Span) -> Result<()> {
        let Some(&(file, level)) = self.nested.get(name) else { return Ok(()) };
        let (outer, short) = name.rsplit_once('.').unwrap_or(("", name));
        let module = self.file.module_at(self.file.file_start(file));
        let visible = match level {
            AccessLevel::Public | AccessLevel::Open => true,
            AccessLevel::Internal | AccessLevel::Package => module == self.module,
            AccessLevel::FilePrivate => file == self.at_file,
            AccessLevel::Private => file == self.at_file && self.owners.iter().any(|o| is_inside(o, outer)),
        };
        if visible { Ok(()) } else { Err(inaccessible(short, level, Some(module), span)) }
    }

    /// Notes the member `name` of `base` if that is `super`. A new name for
    /// `super.name` is one of `self`.
    fn of_super(&mut self, base: &mut Expr, name: &mut String) {
        if !matches!(&base.kind, ExprKind::Name(n) if n == "super") || self.scopes.iter().any(|s| s.contains("super")) {
            return;
        }
        if let Some(new) = self.renames.and_then(|r| r.get(&format!("super.{name}"))) {
            base.kind = ExprKind::SelfRef;
            name.clone_from(new);
        } else {
            self.seen.of_super.push(name.clone());
        }
    }

    /// The same for `base.member`, whose `base` has been resolved.
    fn nested_member(&self, base: &Expr, member: &str, span: Span) -> Result<()> {
        fn path(e: &Expr) -> Option<String> {
            match &e.kind {
                ExprKind::Name(n) => Some(n.clone()),
                ExprKind::Member(b, m, _) => Some(format!("{}.{m}", path(b)?)),
                _ => None,
            }
        }
        match path(base) {
            Some(p) if !self.scopes.iter().any(|s| s.contains(p.split('.').next().unwrap_or(&p))) => {
                self.nested_type(&format!("{p}.{member}"), span)
            }
            _ => Ok(()),
        }
    }

    /// `module.member`, which `qualify` left alone, is an error if `module`
    /// names nothing but an imported module.
    fn module_member(&self, module: &str, at: Span, member: &str, span: Span) -> Result<()> {
        if self.renames.is_some() {
            return Ok(());
        }
        let imports = &self.imports[self.at_file];
        let declared = |m: &str| self.decls.get(m).is_some_and(|d| d.contains_key(module));
        if self.is_local(module)
            || declared(&self.module)
            || imports.iter().any(|m| declared(m))
            || sema::library_names().contains_key(module)
        {
            return Ok(());
        }
        if imports.contains(module) {
            return Err(Diagnostic::error(span, format!("module '{module}' has no member named '{member}'")));
        }
        if self.file.modules.iter().any(|m| m == module) {
            return Err(Diagnostic::error(at, format!("cannot find '{module}' in scope"))
                .with_note(format!("'{module}' is a module: add 'import {module}' to this file")));
        }
        Ok(())
    }

    fn value_name(&mut self, name: &mut String, span: Span) -> Result<()> {
        if let Some(real) = self.find(name, span, Use::Value)? {
            *name = real;
        }
        Ok(())
    }

    fn names(&mut self, names: &mut [(String, Span)]) -> Result<()> {
        names.iter_mut().try_for_each(|(n, span)| self.type_name(n, *span))
    }

    fn type_ref(&mut self, t: &mut TypeRef) -> Result<()> {
        match &mut t.kind {
            TypeRefKind::Name(n) => self.type_name(n, t.span),
            TypeRefKind::Optional(i, _) | TypeRefKind::Array(i) | TypeRefKind::Member(i, _) => self.type_ref(i),
            TypeRefKind::Tuple(es) => es.iter_mut().try_for_each(|(_, e)| self.type_ref(e)),
            TypeRefKind::Dict(k, v) => {
                self.type_ref(k)?;
                self.type_ref(v)
            }
            TypeRefKind::Func(ps, r, .., e) => {
                ps.iter_mut().try_for_each(|p| self.type_ref(p))?;
                e.iter_mut().try_for_each(|e| self.type_ref(e))?;
                self.type_ref(r)
            }
            TypeRefKind::Generic(n, args) => {
                if self.renames.is_none() {
                    self.type_name(n, t.span)?;
                }
                args.iter_mut().try_for_each(|a| self.type_ref(a))
            }
            TypeRefKind::Opaque(ps, same) | TypeRefKind::Existential(ps, same) => {
                self.names(ps)?;
                self.associated(same)
            }
        }
    }

    fn opt_type(&mut self, t: &mut Option<TypeRef>) -> Result<()> {
        t.iter_mut().try_for_each(|t| self.type_ref(t))
    }

    fn declare(&mut self, name: &str) {
        self.scopes.last_mut().unwrap().insert(name.to_string());
    }

    /// Runs `f` in a scope of its own.
    fn scoped(&mut self, f: impl FnOnce(&mut Self) -> Result<()>) -> Result<()> {
        self.scopes.push(HashSet::new());
        let r = f(self);
        self.scopes.pop();
        r
    }

    fn generics(&mut self, generics: &mut [GenericParam]) -> Result<()> {
        for g in generics.iter() {
            self.declare(&g.name);
        }
        for g in generics {
            self.names(&mut g.constraints)?;
            self.associated(&mut g.assoc_reqs)?;
        }
        Ok(())
    }

    fn associated(&mut self, all: &mut [AssocReq]) -> Result<()> {
        all.iter_mut().try_for_each(|r| match r {
            AssocReq::Conforms(_, _, ps) => self.names(ps),
            AssocReq::Same(_, _, t) | AssocReq::Inherits(_, _, t) => self.type_ref(t),
        })
    }

    fn requirements(&mut self, all: &mut [Requirement]) -> Result<()> {
        let renames = self.renames.is_some();
        for r in all.iter_mut().filter(|_| renames) {
            if let Some(n) = self.find(&r.name, r.span, Use::Type)? {
                r.name = n;
            }
        }
        all.iter_mut().try_for_each(|r| match &mut r.kind {
            RequirementKind::Conforms(ps) => self.names(ps),
            RequirementKind::Same(t) | RequirementKind::Inherits(t) => self.type_ref(t),
        })
    }

    fn item(&mut self, item: &mut Item) -> Result<()> {
        match item {
            Item::Struct(s) => self.in_type(s.name.clone(), |r| {
                r.generics(&mut s.generics)?;
                if let Some((n, span)) = &mut s.superclass
                    && (r.renames.is_none() || s.superclass_args.is_empty())
                {
                    r.type_name(n, *span)?;
                }
                s.superclass_args.iter_mut().try_for_each(|t| r.type_ref(t))?;
                r.names(&mut s.conforms)?;
                r.members(&mut s.fields, &mut s.methods, &mut s.statics)
            }),
            Item::Enum(e) => self.in_type(e.name.clone(), |r| {
                r.generics(&mut e.generics)?;
                r.names(&mut e.conforms)?;
                r.opt_type(&mut e.raw_type)?;
                for c in &mut e.cases {
                    c.payload.iter_mut().try_for_each(|(_, t)| r.type_ref(t))?;
                    c.defaults.iter_mut().flatten().try_for_each(|e| r.expr(e))?;
                    c.raw.iter_mut().try_for_each(|x| r.expr(x))?;
                }
                r.members(&mut [], &mut e.methods, &mut e.statics)
            }),
            Item::Protocol(p) => self.in_type(p.name.clone(), |r| {
                r.names(&mut p.parents)?;
                p.props.iter_mut().try_for_each(|x| r.type_ref(&mut x.ty))?;
                for x in &mut p.assoc {
                    r.names(&mut x.constraints)?;
                    r.opt_type(&mut x.default)?;
                }
                r.requirements(&mut p.wheres)?;
                r.members(&mut [], &mut p.funcs, &mut [])
            }),
            Item::Extension(e) => self.in_type(e.target.clone(), |r| {
                r.names(&mut e.conforms)?;
                r.requirements(&mut e.requires)?;
                if let Some((args, _)) = &mut e.arguments {
                    args.iter_mut().try_for_each(|t| r.type_ref(t))?;
                }
                r.members(&mut e.fields, &mut e.methods, &mut e.statics)
            }),
            Item::TypeAlias { name, ty, .. } => match name.rsplit_once('.') {
                Some((outer, _)) => self.in_type(outer.to_string(), |r| r.type_ref(ty)),
                None => self.type_ref(ty),
            },
            Item::Func(f) => self.func(f),
            Item::Stmt(s) => match &mut s.kind {
                // Not a local: `header` named it.
                StmtKind::VarDecl { ty, init, .. } => {
                    self.opt_type(ty)?;
                    init.iter_mut().try_for_each(|e| self.expr(e))
                }
                StmtKind::TupleDecl { init, .. } => self.expr(init),
                // `guard let` declares variables for the rest of the file.
                StmtKind::Guard { conds, els } => {
                    self.scoped(|r| r.block(els))?;
                    let r = self.conds(conds);
                    let bound = std::mem::take(&mut self.scopes[0]);
                    let own = self.decls.entry(self.module.clone()).or_default();
                    for n in bound {
                        own.entry(n.clone()).or_insert(Decl { func: false, level: AccessLevel::Internal, real: n });
                    }
                    r
                }
                _ => self.stmt(s),
            },
        }
    }

    /// Runs `f` inside the type `name`, whose own name and generic
    /// parameters are in scope.
    fn in_type(&mut self, name: String, f: impl FnOnce(&mut Self) -> Result<()>) -> Result<()> {
        self.owners.push(name);
        let r = self.scoped(f);
        self.owners.pop();
        r
    }

    fn members(
        &mut self,
        fields: &mut [FieldDecl],
        methods: &mut [FuncDecl],
        statics: &mut [StaticDecl],
    ) -> Result<()> {
        for f in fields {
            self.opt_type(&mut f.ty)?;
            f.default.iter_mut().try_for_each(|e| self.expr(e))?;
        }
        for s in statics {
            self.opt_type(&mut s.ty)?;
            self.expr(&mut s.init)?;
        }
        methods.iter_mut().try_for_each(|m| self.func(m))
    }

    fn func(&mut self, f: &mut FuncDecl) -> Result<()> {
        self.scoped(|r| {
            r.generics(&mut f.generics)?;
            r.requirements(&mut f.requires)?;
            for p in &mut f.params {
                r.type_ref(&mut p.ty)?;
                p.default.iter_mut().try_for_each(|e| r.expr(e))?;
            }
            r.opt_type(&mut f.ret)?;
            if let Some(t) = &mut f.throws {
                r.opt_type(t)?;
            }
            for p in &f.params {
                r.declare(&p.name);
            }
            r.block(&mut f.body)
        })
    }

    /// The statements of `b`, in the current scope.
    fn block(&mut self, b: &mut Block) -> Result<()> {
        // Local functions can be used before their declarations.
        for s in &b.stmts {
            if let StmtKind::LocalFunc(f) = &s.kind {
                self.declare(&f.name);
            }
        }
        b.stmts.iter_mut().try_for_each(|s| self.stmt(s))
    }

    fn conds(&mut self, conds: &mut [Cond]) -> Result<()> {
        for c in conds {
            match c {
                Cond::Expr(e) => self.expr(e)?,
                Cond::Let { name, value, .. } => {
                    self.expr(value)?;
                    self.declare(name);
                }
                Cond::Case { pattern, value } => {
                    self.expr(value)?;
                    self.pattern(pattern)?;
                }
            }
        }
        Ok(())
    }

    fn stmt(&mut self, s: &mut Stmt) -> Result<()> {
        match &mut s.kind {
            StmtKind::VarDecl { name, ty, init, .. } => {
                self.opt_type(ty)?;
                init.iter_mut().try_for_each(|e| self.expr(e))?;
                self.declare(name);
            }
            StmtKind::TupleDecl { names, init, .. } => {
                self.expr(init)?;
                names.iter().flatten().for_each(|(n, _)| self.declare(n));
            }
            StmtKind::Assign { target, value, .. } => {
                self.expr(target)?;
                self.expr(value)?;
            }
            StmtKind::Expr(e) | StmtKind::Throw(e) => self.expr(e)?,
            StmtKind::Return(e) => e.iter_mut().try_for_each(|e| self.expr(e))?,
            StmtKind::If { conds, then, els } => {
                self.scoped(|r| {
                    r.conds(conds)?;
                    r.scoped(|r| r.block(then))
                })?;
                if let Some(b) = els {
                    self.scoped(|r| r.block(b))?;
                }
            }
            StmtKind::Guard { conds, els } => {
                self.scoped(|r| r.block(els))?;
                self.conds(conds)?;
            }
            StmtKind::While { conds, body } => self.scoped(|r| {
                r.conds(conds)?;
                r.scoped(|r| r.block(body))
            })?,
            StmtKind::RepeatWhile { body, cond } => {
                self.scoped(|r| r.block(body))?;
                self.expr(cond)?;
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject)?;
                for c in cases {
                    self.scoped(|r| {
                        c.patterns.iter_mut().try_for_each(|p| r.pattern(p))?;
                        c.guard.iter_mut().try_for_each(|g| r.expr(g))?;
                        r.scoped(|r| r.block(&mut c.body))
                    })?;
                }
            }
            StmtKind::ForRange { var, lo, hi, body, .. } => {
                self.expr(lo)?;
                self.expr(hi)?;
                self.scoped(|r| {
                    var.iter().for_each(|v| r.declare(v));
                    r.block(body)
                })?;
            }
            StmtKind::ForEach { vars, seq, body, .. } => {
                self.expr(seq)?;
                self.scoped(|r| {
                    vars.iter().flatten().for_each(|(v, _)| r.declare(v));
                    r.block(body)
                })?;
            }
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
            StmtKind::Block(b) | StmtKind::Defer(b) => self.scoped(|r| r.block(b))?,
            StmtKind::DoCatch { body, catches, .. } => {
                self.scoped(|r| r.block(body))?;
                for c in catches {
                    self.scoped(|r| {
                        r.declare("error");
                        r.opt_type(&mut c.ty)?;
                        c.pattern.iter_mut().try_for_each(|p| r.pattern(p))?;
                        c.guard.iter_mut().try_for_each(|g| r.expr(g))?;
                        r.block(&mut c.body)
                    })?;
                }
            }
            StmtKind::LocalFunc(f) => {
                self.declare(&f.name);
                self.func(f)?;
            }
            StmtKind::Labeled { body, .. } => self.stmt(body)?,
        }
        Ok(())
    }

    fn pattern(&mut self, p: &mut Pattern) -> Result<()> {
        match &mut p.kind {
            PatternKind::Wildcard | PatternKind::OptionalNone => Ok(()),
            PatternKind::Bind { name, .. } => {
                self.declare(name);
                Ok(())
            }
            PatternKind::Expr(e) => self.expr(e),
            PatternKind::Range { lo, hi, .. } => {
                self.expr(lo)?;
                self.expr(hi)
            }
            PatternKind::EnumCase { type_name, subpatterns, .. } => {
                if let Some(n) = type_name {
                    self.type_name(n, p.span)?;
                }
                subpatterns.iter_mut().try_for_each(|(_, p)| self.pattern(p))
            }
            PatternKind::OptionalSome(p) => self.pattern(p),
            PatternKind::Cast(p, ty, _) => {
                self.type_ref(ty)?;
                self.pattern(p)
            }
            PatternKind::Tuple(ps) => ps.iter_mut().try_for_each(|p| self.pattern(p)),
        }
    }

    fn expr(&mut self, e: &mut Expr) -> Result<()> {
        let span = e.span;
        match &mut e.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::ImplicitMember(..)
            | ExprKind::EnumLit(..)
            | ExprKind::Nil
            | ExprKind::FuncRef(_) => Ok(()),
            ExprKind::SelfRef => {
                self.seen.names |= self.in_static;
                Ok(())
            }
            ExprKind::Str(parts) => parts.iter_mut().try_for_each(|p| match p {
                InterpPart::Expr(e) => self.expr(e),
                InterpPart::Lit(_) => Ok(()),
            }),
            ExprKind::Name(n) => self.value_name(n, span),
            ExprKind::Call { callee, args, .. } => {
                let here = self.in_static;
                let is_self = |e: &Expr| {
                    matches!(&e.kind, ExprKind::Name(n) if n == "Self") || here && matches!(e.kind, ExprKind::SelfRef)
                };
                self.seen.makes |= matches!(callee, Callee::Name(n, _) if n == "Self")
                    || matches!(callee, Callee::Method(r, m, _) if m == "init" && is_self(r));
                match callee {
                    Callee::Name(n, span) => self.value_name(n, *span)?,
                    Callee::ImplicitMember(..) => {}
                    Callee::Method(recv, m, span) => {
                        self.of_super(recv, m);
                        if let ExprKind::Name(n) = &recv.kind {
                            self.module_member(n, recv.span, m, *span)?;
                        }
                        self.expr(recv)?;
                        self.nested_member(recv, m, *span)?;
                    }
                    Callee::Type(t) => self.type_ref(t)?,
                    Callee::Value(v) => self.expr(v)?,
                }
                args.iter_mut().try_for_each(|a| self.expr(&mut a.value))
            }
            ExprKind::Member(x, m, span) => {
                self.of_super(x, m);
                if let ExprKind::Name(n) = &x.kind {
                    self.module_member(n, x.span, m, *span)?;
                }
                self.expr(x)?;
                self.nested_member(x, m, *span)
            }
            ExprKind::Unary(_, x)
            | ExprKind::Consume(x)
            | ExprKind::Try(_, x)
            | ExprKind::Await(x)
            | ExprKind::Checked(x)
            | ExprKind::RawValue(x)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::BindOptional(x)
            | ExprKind::OptionalEval(x)
            | ExprKind::TupleField(x, _)
            | ExprKind::InjectOptional(x)
            | ExprKind::Paren(x)
            | ExprKind::Upcast(x)
            | ExprKind::Erase(x)
            | ExprKind::InOut(x)
            | ExprKind::Access(x, _) => self.expr(x),
            ExprKind::Binary(_, a, b) | ExprKind::Coalesce(a, b) | ExprKind::Subscript(a, b) => {
                self.expr(a)?;
                self.expr(b)
            }
            ExprKind::Ternary(a, b, c) | ExprKind::DictDefault(a, b, c) => {
                self.expr(a)?;
                self.expr(b)?;
                self.expr(c)
            }
            ExprKind::Tuple(es) => es.iter_mut().try_for_each(|(_, e)| self.expr(e)),
            ExprKind::ArrayLit(es) => es.iter_mut().try_for_each(|e| self.expr(e)),
            ExprKind::DictLit(es) => es.iter_mut().try_for_each(|(k, v)| {
                self.expr(k)?;
                self.expr(v)
            }),
            ExprKind::Cast { value, ty, .. } => {
                self.expr(value)?;
                self.type_ref(ty)
            }
            ExprKind::Closure(c) => {
                c.capture_list.iter_mut().try_for_each(|(_, e)| self.expr(e))?;
                self.scoped(|r| {
                    c.params.iter_mut().try_for_each(|(_, t, _)| r.opt_type(t))?;
                    r.opt_type(&mut c.ret)?;
                    r.opt_type(&mut c.error)?;
                    c.capture_list.iter().for_each(|(n, _)| r.declare(n));
                    c.params.iter().for_each(|(n, ..)| r.declare(n));
                    r.block(&mut c.body)
                })
            }
            ExprKind::TypeExpr(t) => self.type_ref(t),
        }
    }
}

/// Whether the type `ty` is `outer` or nested in it.
pub(crate) fn is_inside(ty: &str, outer: &str) -> bool {
    ty.strip_prefix(outer).is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
}

/// The error for using `name`, which has this level, at `span`; `module` is
/// the one that declares it.
pub(crate) fn inaccessible(name: &str, level: AccessLevel, module: Option<&str>, span: Span) -> Diagnostic {
    let d = Diagnostic::error(span, format!("'{name}' is inaccessible due to '{}' protection level", level.word()));
    match (level, module) {
        (AccessLevel::Private, Some(_)) => d.with_note(format!(
            "'{name}' can only be used in the type it is declared in and that type's extensions in the same file"
        )),
        (AccessLevel::Private | AccessLevel::FilePrivate, _) => {
            d.with_note(format!("'{name}' can only be used in the file it is declared in"))
        }
        (_, module) => {
            d.with_note(format!("'{name}' is declared in module '{}' without 'public'", module.unwrap_or_default()))
        }
    }
}
