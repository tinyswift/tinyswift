//! What a name in generic code refers to, as in Swift: that is settled once,
//! by what the constraints promise, not anew for the types of each instance.
//!
//! The first pass over a program checks each instance with its own types, so
//! a call there can take an overload, or a member of a type, that Swift does
//! not see from the generic code. The second pass checks generic code with
//! stand-ins, which have what the constraints promise and nothing else, and
//! notes here what each name refers to. Where an instance took something
//! else, the program is checked again, with a copy of the right function
//! under a name of its own, which these places use.

use super::*;
use crate::modules::MARK;
use std::cell::RefCell;

thread_local! {
    /// The places of names in generic code, and where the functions are
    /// declared that they refer to.
    static NOTED: RefCell<HashMap<usize, usize>> = RefCell::default();
    /// The same for members of `any P` values, everywhere.
    static OPENED: RefCell<HashMap<usize, usize>> = RefCell::default();
}

/// What follows the mark in the names of the copies.
const COPY: &str = "0d";

/// Forgets what an earlier check found.
pub(super) fn start() {
    NOTED.with(|n| n.borrow_mut().clear());
}

/// Forgets the members of `any P` values.
pub(super) fn start_opened() {
    OPENED.with(|n| n.borrow_mut().clear());
}

/// Calls `f` on every expression in `b`.
pub(super) fn each_expr(b: &mut Block, f: &mut dyn FnMut(&mut Expr)) {
    parallel::for_each_expr(b, &mut |e| each_in(e, f));
}

pub(super) fn each_in(e: &mut Expr, f: &mut dyn FnMut(&mut Expr)) {
    f(e);
    match &mut e.kind {
        ExprKind::Closure(c) => each_expr(&mut c.body, f),
        _ => moves::for_each_child(e, &mut |x| each_in(x, f)),
    }
}

/// The function that `e`, which is checked, calls or is, and the place of
/// its name.
fn reference(e: &Expr) -> Option<(usize, &String)> {
    match &e.kind {
        ExprKind::Call { callee, target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. }, .. } => {
            let at = match callee {
                Callee::Name(_, at) | Callee::Method(_, _, at) | Callee::ImplicitMember(_, at) => at,
                _ => return None,
            };
            Some((at.start, s))
        }
        ExprKind::FuncRef(s) => Some((e.span.start, s)),
        _ => None,
    }
}

/// Notes what the names in `f` refer to, which was checked with stand-ins.
pub(super) fn note(f: &mut FuncDecl, sigs: &HashMap<String, FuncSig>) {
    if stdlib::is_library(f.name_span) {
        return;
    }
    NOTED.with(|n| {
        let mut noted = n.borrow_mut();
        each_expr(&mut f.body, &mut |e| {
            if let Some((at, symbol)) = reference(e)
                && let Some(sig) = sigs.get(symbol)
            {
                noted.insert(at, sig.decl.start);
            }
        });
    });
}

impl Checker {
    /// Notes which member `name` of `any` the place `at` refers to, if it is
    /// not required but comes from an extension. (`labels`: of a method.)
    pub(super) fn note_member(&self, any: Type, name: &str, labels: Option<&[Option<String>]>, at: Span) {
        if stdlib::is_library(at) {
            return;
        }
        let ps = self.protocol_closure(any.existential_protos().unwrap_or_default());
        let fits = |f: &FuncDecl| {
            f.name == name
                && match labels {
                    Some(l) => f.kind == FuncKind::Normal && param_labels(f) == l,
                    None => f.kind == FuncKind::Getter,
                }
        };
        let required = ps.iter().filter_map(|p| self.protocols.get(p)).any(|d| match labels {
            Some(_) => d.funcs.iter().any(fits),
            None => d.props.iter().any(|p| p.name == name),
        });
        if required {
            return;
        }
        let of = |p: &String| -> Vec<&FuncDecl> {
            self.proto_ext_members.get(p).into_iter().flatten().filter(|f| fits(f)).collect()
        };
        // (Those of a protocol come before those of what it inherits from.)
        let Some(all) = ps.iter().map(of).find(|all| !all.is_empty()) else { return };
        if let [f] = all.as_slice() {
            OPENED.with(|n| n.borrow_mut().insert(at.start, f.name_span.start));
        }
    }
}

/// How many declarations have each name that a call can refer to.
fn names(program: &Program) -> HashMap<&str, usize> {
    let mut all: HashMap<&str, usize> = HashMap::new();
    let mut add = |n| *all.entry(n).or_default() += 1;
    for item in &program.items {
        match item {
            Item::Func(f) => add(first(&f.name)),
            Item::Struct(s) => {
                s.fields.iter().for_each(|f| add(&f.name));
                s.statics.iter().for_each(|f| add(&f.name));
                s.methods.iter().filter(|m| m.kind != FuncKind::Setter).for_each(|m| add(&m.name));
            }
            Item::Enum(e) => {
                e.statics.iter().for_each(|f| add(&f.name));
                e.methods.iter().filter(|m| m.kind != FuncKind::Setter).for_each(|m| add(&m.name));
            }
            Item::Extension(e) => {
                e.statics.iter().for_each(|f| add(&f.name));
                e.methods.iter().filter(|m| m.kind != FuncKind::Setter).for_each(|m| add(&m.name));
            }
            _ => {}
        }
    }
    all
}

/// A function that there can be a copy of.
struct Choice {
    name: String,
    /// Copies of an initializer differ in the first argument's label.
    is_init: bool,
}

/// The functions that there can be a copy of, by where they are declared:
/// those that share their name with others.
fn choices(program: &Program) -> HashMap<usize, Choice> {
    let names = names(program);
    let shared = |n: &str| names.get(n).is_some_and(|c| *c > 1);
    let mut protocols: HashMap<&str, &ProtocolDecl> = HashMap::new();
    let mut classes: HashSet<&str> = HashSet::new();
    for item in &program.items {
        match item {
            Item::Protocol(p) => {
                protocols.insert(&p.name, p);
            }
            Item::Struct(s) if s.is_class => {
                classes.insert(&s.name);
            }
            _ => {}
        }
    }
    // (What a protocol requires, each type has its own of.)
    let requires = |p: &str, m: &FuncDecl| {
        let mut left = vec![p];
        let mut seen: HashSet<&str> = HashSet::new();
        while let Some(p) = left.pop() {
            let Some(d) = protocols.get(p).filter(|_| seen.insert(p)) else { continue };
            if d.funcs.iter().any(|f| f.name == m.name && param_labels(f) == param_labels(m))
                || d.props.iter().any(|p| p.name == m.name)
            {
                return true;
            }
            left.extend(d.parents.iter().map(|q| q.0.as_str()));
        }
        false
    };
    let named = |m: &FuncDecl| {
        let kinds = [FuncKind::Normal, FuncKind::Static, FuncKind::Getter, FuncKind::Setter, FuncKind::StaticGetter];
        let init = m.kind == FuncKind::Init && m.params.first().is_some_and(|p| p.default.is_none() && !p.variadic);
        (init || kinds.contains(&m.kind)) && shared(&m.name) && !m.name.contains(['$', ' ']) && m.name != "subscript"
    };
    let mut all = HashMap::new();
    let mut add = |f: &FuncDecl| {
        all.insert(f.name_span.start, Choice { name: f.name.clone(), is_init: f.kind == FuncKind::Init })
    };
    for item in &program.items {
        match item {
            Item::Func(f) if f.extern_c.is_none() && shared(first(&f.name)) => {
                add(f);
            }
            Item::Extension(e) if !classes.contains(e.target.as_str()) => {
                e.methods.iter().filter(|m| named(m) && !requires(&e.target, m)).for_each(|m| {
                    add(m);
                });
            }
            Item::Struct(StructDecl { name, methods, .. }) | Item::Enum(EnumDecl { name, methods, .. })
                if !classes.contains(name.as_str()) =>
            {
                methods.iter().filter(|m| named(m)).for_each(|m| {
                    add(m);
                });
            }
            _ => {}
        }
    }
    all.retain(|at, c| !stdlib::is_library(Span { start: *at, ..Default::default() }) && is_word(&c.name));
    all
}

/// `n` without its module.
fn first(n: &str) -> &str {
    n.split(MARK).next().unwrap()
}

/// Whether `n` is no operator.
fn is_word(n: &str) -> bool {
    n.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

/// Whether an instance can choose what the generic code does not say.
pub(super) fn possible(program: &Program) -> bool {
    let generic = program.items.iter().any(|i| match i {
        Item::Func(f) => !f.generics.is_empty(),
        Item::Struct(StructDecl { generics, methods, .. }) | Item::Enum(EnumDecl { generics, methods, .. }) => {
            !generics.is_empty() || methods.iter().any(|m| !m.generics.is_empty())
        }
        Item::Extension(_) => true,
        _ => false,
    });
    generic && !choices(program).is_empty()
}

/// `program`, which was checked as `checked`, so that what its generic code
/// refers to does not depend on the instance; `None` if that is so already.
pub(super) fn settled(mut program: Program, checked: &mut Checked) -> Option<Program> {
    let choices = choices(&program);
    let mut noted = NOTED.with(|n| std::mem::take(&mut *n.borrow_mut()));
    let mut opened = OPENED.with(|n| std::mem::take(&mut *n.borrow_mut()));
    noted.retain(|_, decl| choices.contains_key(decl));
    opened.retain(|_, decl| choices.contains_key(decl));
    if noted.is_empty() && opened.is_empty() {
        return None;
    }
    // (A type can have its own.)
    let mut differ = !opened.is_empty();
    noted.extend(opened);
    let sigs = &checked.funcs;
    for f in checked.program.items.iter_mut().flat_map(parallel::functions) {
        each_expr(&mut f.body, &mut |e| {
            differ |= reference(e).is_some_and(|(at, symbol)| {
                noted.get(&at).is_some_and(|decl| sigs.get(symbol).is_some_and(|s| s.decl.start != *decl))
            });
        });
    }
    if !differ {
        return None;
    }
    let copy = |n: &str, at: usize| match n.contains(MARK) {
        true => format!("{n}_{COPY}{at}"),
        false => format!("{n}{MARK}{COPY}{at}"),
    };
    // The uses first, so that the copies have them, too.
    let mut used: HashSet<usize> = HashSet::new();
    let mut rename = |n: &mut String, at: usize, arg: Option<&mut Arg>| {
        let Some(decl) = noted.get(&at) else { return };
        let Choice { name, is_init } = &choices[decl];
        match arg {
            Some(arg) if *is_init => arg.label = Some(copy(arg.label.as_deref().unwrap_or("_"), *decl)),
            _ if first(n) == first(name) && !is_init => *n = copy(name, *decl),
            _ => return,
        }
        used.insert(*decl);
    };
    let mut change = |e: &mut Expr| match &mut e.kind {
        ExprKind::Name(n) => rename(n, e.span.start, None),
        ExprKind::Member(_, n, at) => rename(n, at.start, None),
        ExprKind::Call {
            callee: Callee::Name(n, at) | Callee::Method(_, n, at) | Callee::ImplicitMember(n, at),
            args,
            ..
        } => rename(n, at.start, args.first_mut()),
        _ => {}
    };
    for item in &mut program.items {
        let (fields, statics, functions): (&mut [FieldDecl], &mut [StaticDecl], &mut [FuncDecl]) = match item {
            Item::Stmt(s) => {
                parallel::stmt_exprs(s, &mut |e| each_in(e, &mut change));
                continue;
            }
            Item::Func(f) => (&mut [], &mut [], std::slice::from_mut(f)),
            Item::Struct(StructDecl { fields, statics, methods, .. })
            | Item::Extension(ExtensionDecl { fields, statics, methods, .. }) => (fields, statics, methods),
            Item::Enum(EnumDecl { statics, methods, .. }) => (&mut [], statics, methods),
            _ => continue,
        };
        fields.iter_mut().flat_map(|f| &mut f.default).for_each(|e| each_in(e, &mut change));
        statics.iter_mut().for_each(|s| each_in(&mut s.init, &mut change));
        functions.iter_mut().for_each(|f| each_expr(&mut f.body, &mut change));
    }
    let copies = |methods: &mut Vec<FuncDecl>| {
        let new: Vec<FuncDecl> = methods
            .iter()
            .filter(|m| used.contains(&m.name_span.start))
            .map(|m| {
                let (mut m, at) = (m.clone(), m.name_span.start);
                match m.kind {
                    FuncKind::Init => {
                        let p = &mut m.params[0];
                        p.label = Some(copy(p.label.as_deref().unwrap_or("_"), at));
                    }
                    _ => m.name = copy(&m.name, at),
                }
                m
            })
            .collect();
        methods.extend(new);
    };
    let mut functions = Vec::new();
    for item in &mut program.items {
        match item {
            Item::Func(f) if used.contains(&f.name_span.start) => {
                let name = copy(&f.name, f.name_span.start);
                if let Some(m) = program.decl_modules.get(&f.name).cloned() {
                    program.decl_modules.insert(name.clone(), m);
                }
                functions.push(Item::Func(FuncDecl { name, ..f.clone() }));
            }
            Item::Struct(StructDecl { methods, .. })
            | Item::Enum(EnumDecl { methods, .. })
            | Item::Extension(ExtensionDecl { methods, .. }) => copies(methods),
            _ => {}
        }
    }
    program.items.extend(functions);
    Some(program)
}
