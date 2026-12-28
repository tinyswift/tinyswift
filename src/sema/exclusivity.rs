//! Exclusive access to variables (Swift's law of exclusivity): while a call
//! changes a variable in place (as an `inout` argument, or the receiver of
//! a `mutating` method), nothing else may use that variable, and while one
//! borrows a noncopyable variable, nothing else may change it.
//!
//! Overlaps in one argument list are compile errors (`Checker::check_args`),
//! and so is a closure passed to the call that uses the variable
//! (`check_closures`). What the callee does with properties of objects, with
//! global variables and with variables that escaping closures captured only
//! shows when the program runs. As in Swift, the program then keeps a list
//! of the accesses in progress, and stops at one that overlaps another.
//!
//! The compiler sees the whole program, so it checks only where an overlap
//! could happen (`track`). An access to some storage is noted only if the
//! function called may get to code that uses the same storage, and only
//! what those functions can reach looks for noted accesses. Most programs
//! need no checks at all. An access that lasts for several statements
//! (`holds`) counts as a call of those statements.

use super::moves::for_each_child;
use super::parallel::{Part, functions, stmt_parts};
use super::*;

/// The variables with a storage of their own: globals and static
/// properties.
fn global_names(program: &Program, globals: &[(String, Type)]) -> Vec<String> {
    let mut names: Vec<String> = globals.iter().map(|g| g.0.clone()).collect();
    for item in &program.items {
        if let Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) = item {
            names.extend(statics.iter().map(|s| s.unique.clone()));
        }
    }
    names
}

/// Whether the built-in method `name` changes its receiver.
fn builtin_mutates(name: &str) -> bool {
    is_mutating_array_op(name)
        || name == "String.append"
        || name.starts_with("Dict.remove")
        || name.starts_with("Dict.update")
}

/// How a call uses its receiver, for as long as it runs.
fn receiver_use(cx: &Checker, recv: &Expr, target: &CallTarget) -> Option<bool> {
    match target {
        CallTarget::Method { symbol, mutating } => {
            if *mutating || cx.nc_mutating.contains(symbol) {
                return Some(true);
            }
            let consumes = cx.all_sigs.get(symbol).is_some_and(|s| s.consuming_self);
            (cx.noncopyable(recv.ty) && !consumes).then_some(false)
        }
        CallTarget::Builtin(b) if builtin_mutates(b) => Some(true),
        _ => None,
    }
}

impl Checker {
    pub(super) fn noncopyable(&self, t: Type) -> bool {
        match t {
            Type::Class(id) | Type::Enum(id) => self.struct_info(id).noncopyable,
            _ => t.optional_inner().is_some_and(|i| self.noncopyable(i)),
        }
    }

    /// Whether `t` is a class whose instances are shared (a noncopyable
    /// struct is an object only in the back ends).
    fn shared_object(&self, t: Type) -> bool {
        matches!(t, Type::Class(id) if !self.struct_info(id).noncopyable)
    }
}

// ---- closures passed along with a variable ---------------------------------

/// A local variable and the stored properties that lead to what is used of
/// it (nothing after a subscript: any two elements may overlap).
pub(super) type Path = Vec<String>;

/// The path of `e`, if it is part of a local variable.
pub(super) fn path(cx: &Checker, e: &Expr) -> Option<(Path, bool)> {
    let end = |p: Option<(Path, bool)>| p.map(|(p, _)| (p, true));
    match &e.kind {
        ExprKind::Name(n) => Some((vec![n.clone()], false)),
        ExprKind::SelfRef => Some((vec!["self".into()], false)),
        ExprKind::Paren(x) => path(cx, x),
        ExprKind::Member(b, ..) | ExprKind::Subscript(b, _) if b.ty.pointer_info().is_some() => None,
        ExprKind::Member(b, _, _) if cx.shared_object(b.ty) => None,
        ExprKind::Member(b, f, _) if matches!(b.ty, Type::Struct(_) | Type::Class(_)) => step(path(cx, b)?, f.clone()),
        ExprKind::TupleField(b, i) => step(path(cx, b)?, i.to_string()),
        ExprKind::Member(b, ..)
        | ExprKind::Subscript(b, _)
        | ExprKind::DictDefault(b, ..)
        | ExprKind::ForceUnwrap(b)
        | ExprKind::BindOptional(b)
        | ExprKind::OptionalEval(b) => end(path(cx, b)),
        _ => None,
    }
}

fn step((mut p, ended): (Path, bool), name: String) -> Option<(Path, bool)> {
    if !ended {
        p.push(name);
    }
    Some((p, ended))
}

/// A use of (a part of) a local variable.
#[derive(Clone)]
pub(super) struct Use {
    pub path: Path,
    /// Whether it changes the variable.
    pub write: bool,
    pub span: Span,
}

pub(super) fn overlap(p: &Path, q: &Path) -> bool {
    let n = p.len().min(q.len());
    p[..n] == q[..n]
}

pub(super) struct Scan<'a> {
    pub cx: &'a Checker,
    /// What local functions use of the functions around them.
    functions: HashMap<String, Vec<Use>>,
}

/// Adds what `e` uses to `out`, in the order it runs.
pub(super) fn uses(scan: &Scan, e: &mut Expr, write: bool, out: &mut Vec<Use>) {
    if let Some((p, _)) = path(scan.cx, e) {
        out.push(Use { path: p, write, span: e.span });
        return indexes(scan, e, out);
    }
    match &mut e.kind {
        ExprKind::InOut(x) => return uses(scan, x, true, out),
        ExprKind::Closure(c) => return block_uses(scan, &mut c.body, out),
        ExprKind::Call { callee: Callee::Method(recv, ..), args, target } => {
            let write = receiver_use(scan.cx, recv, target) == Some(true);
            args.iter_mut().for_each(|a| uses(scan, &mut a.value, false, out));
            return uses(scan, recv, write, out);
        }
        ExprKind::Call { target: CallTarget::Func(f), .. } => {
            let span = e.span;
            out.extend(scan.functions.get(f).into_iter().flatten().map(|u| Use { span, ..u.clone() }));
        }
        _ => {}
    }
    for_each_child(e, &mut |c| uses(scan, c, false, out));
}

/// The uses in the subscripts of the path `e`.
fn indexes(scan: &Scan, e: &mut Expr, out: &mut Vec<Use>) {
    match &mut e.kind {
        ExprKind::Subscript(b, i) => {
            indexes(scan, b, out);
            uses(scan, i, false, out);
        }
        ExprKind::DictDefault(b, i, d) => {
            indexes(scan, b, out);
            uses(scan, i, false, out);
            uses(scan, d, false, out);
        }
        _ => for_each_child(e, &mut |c| indexes(scan, c, out)),
    }
}

fn block_uses(scan: &Scan, b: &mut Block, out: &mut Vec<Use>) {
    for s in &mut b.stmts {
        stmt_parts(s, &mut |part| match part {
            Part::Value(e) => uses(scan, e, false, out),
            Part::Target(e) => uses(scan, e, true, out),
            Part::Func(_) => {}
        });
    }
}

impl<'a> Scan<'a> {
    pub(super) fn new(program: &mut Program, cx: &'a Checker) -> Self {
        Scan { cx, functions: local_functions(program, cx) }
    }
}

/// The variables that the local functions of `program` use of the functions
/// around them, by symbol.
fn local_functions(program: &mut Program, cx: &Checker) -> HashMap<String, Vec<Use>> {
    fn visit(b: &mut Block, f: &mut dyn FnMut(&mut FuncDecl)) {
        for s in &mut b.stmts {
            stmt_parts(s, &mut |part| {
                if let Part::Func(d) = part {
                    f(d);
                    visit(&mut d.body, f);
                }
            });
        }
    }
    let mut scan = Scan { cx, functions: HashMap::new() };
    if cx.all_sigs.values().all(|s| s.captures.is_empty()) {
        return scan.functions;
    }
    // They call each other: repeat until nothing is added.
    loop {
        let mut grew = false;
        let mut add = |f: &mut FuncDecl| {
            let Some(sig) = cx.all_sigs.get(&f.symbol).filter(|s| !s.captures.is_empty()) else { return };
            let mut used = Vec::new();
            block_uses(&scan, &mut f.body, &mut used);
            let known = scan.functions.entry(f.symbol.clone()).or_default();
            for u in used {
                let new = known.iter().all(|k| k.path != u.path || k.write != u.write);
                if new && sig.captures.iter().any(|c| c.name == u.path[0]) {
                    known.push(u);
                    grew = true;
                }
            }
        };
        for item in &mut program.items {
            if let Item::Stmt(s) = item {
                stmt_parts(s, &mut |part| {
                    if let Part::Func(d) = part {
                        add(d);
                        visit(&mut d.body, &mut add);
                    }
                });
            }
            for d in functions(item) {
                add(d);
                visit(&mut d.body, &mut add);
            }
        }
        if !grew {
            return scan.functions;
        }
    }
}

/// Rejects calls that change a local variable while a closure passed along,
/// or the local function called, uses it.
pub(super) fn check_closures(program: &mut Program, scan: &Scan) -> Result<()> {
    let cx = scan.cx;
    let globals: HashSet<String> = global_names(program, &cx.globals).into_iter().collect();
    let mut found = Ok(());
    for_each_part(program, &mut |part| {
        if let (Ok(()), Part::Value(e) | Part::Target(e)) = (&found, part) {
            found = closure_overlaps(scan, &globals, e);
        }
    });
    found
}

fn closure_overlaps(scan: &Scan, globals: &HashSet<String>, e: &mut Expr) -> Result<()> {
    let cx = scan.cx;
    let mut res = Ok(());
    if let ExprKind::Closure(c) = &mut e.kind {
        for s in &mut c.body.stmts {
            stmt_parts(s, &mut |part| {
                if let (Ok(()), Part::Value(x) | Part::Target(x)) = (&res, part) {
                    res = closure_overlaps(scan, globals, x);
                }
            });
        }
    }
    for_each_child(e, &mut |c| {
        if res.is_ok() {
            res = closure_overlaps(scan, globals, c);
        }
    });
    res?;
    let ExprKind::Call { callee, args, target } = &mut e.kind else { return Ok(()) };
    let function = match target {
        CallTarget::Func(f) => scan.functions.get(f),
        _ => None,
    };
    if function.is_none() && !args.iter().any(|a| matches!(a.value.kind, ExprKind::Closure(_))) {
        return Ok(());
    }
    let escaping = match target {
        CallTarget::Func(s) | CallTarget::Super(s) | CallTarget::Method { symbol: s, .. } => {
            cx.all_sigs.get(&**s).map(|s| s.escaping.clone()).unwrap_or_default()
        }
        _ => Vec::new(),
    };
    let owned = callee_owned(cx, target);
    let mut held: Vec<(Path, Span, bool)> = Vec::new();
    let mut hold = |x: &Expr, span: Span, write: bool| {
        if let Some((p, _)) = path(cx, x)
            && !globals.contains(&p[0])
        {
            held.push((p, span, write));
        }
    };
    if let Callee::Method(recv, ..) = callee
        && let Some(write) = receiver_use(cx, recv, target)
    {
        hold(recv, recv.span, write);
    }
    for (i, a) in args.iter().enumerate() {
        match &a.value.kind {
            ExprKind::InOut(x) => hold(x, a.value.span, true),
            _ if cx.noncopyable(a.value.ty) && !owned.get(i).copied().unwrap_or(false) => {
                hold(&a.value, a.value.span, false);
            }
            _ => {}
        }
    }
    if held.is_empty() {
        return Ok(());
    }
    let check = |used: &[Use], user: &str| {
        for (p, span, write) in &held {
            if used.iter().any(|u| (*write || u.write) && overlap(p, &u.path)) {
                let name = source_name(&p[0]);
                return Err(Diagnostic::error(*span, format!("overlapping accesses to '{name}'"))
                    .with_note(format!("{user} uses '{name}'; let it use a copy in a local constant")));
            }
        }
        Ok(())
    };
    if let Some(used) = function {
        check(used, "the local function called")?;
    }
    for (i, a) in args.iter_mut().enumerate() {
        let ExprKind::Closure(c) = &mut a.value.kind else { continue };
        if escaping.get(i).copied().unwrap_or(false) {
            continue;
        }
        let mut used = Vec::new();
        block_uses(scan, &mut c.body, &mut used);
        check(&used, "a closure passed to the same call")?;
    }
    Ok(())
}

/// Which parameters the function called takes ownership of.
fn callee_owned(cx: &Checker, target: &CallTarget) -> Vec<bool> {
    match target {
        CallTarget::Func(s) | CallTarget::Super(s) | CallTarget::Method { symbol: s, .. } => {
            cx.all_sigs.get(s).map(|s| s.owned.clone()).unwrap_or_default()
        }
        CallTarget::Init(_, m) => vec![true; m.len()],
        CallTarget::EnumCase(..) => vec![true; usize::from(u8::MAX)],
        _ => Vec::new(),
    }
}

// ---- checks in the running program -----------------------------------------

/// Storage that different parts of the program can get at.
#[derive(Clone, PartialEq, Eq, Hash)]
enum Key {
    /// A stored property, of the class that declares it.
    Property(StructId, String),
    Variable(String),
}

/// Code that can run: a function or a closure, by symbol, ...
#[derive(Clone, PartialEq, Eq, Hash)]
enum Node {
    Code(String),
    /// ... the initial value of a static property, ...
    Initializer(String),
    /// ... any function value with these parameters, ...
    Value(Vec<Type>),
    /// ... what runs without a call in sight: `deinit`s, default values,
    /// and the functions that compare, print and hash values, ...
    Implicit,
    /// ... statements that run while an access lasts, ...
    Region(usize),
    /// ... and top-level code.
    Top,
}

/// What a node does itself.
#[derive(Default)]
struct Facts {
    calls: HashSet<Node>,
    reads: HashSet<Key>,
    writes: HashSet<Key>,
}

/// A call (or a region) that uses some storage while it runs.
struct Site {
    node: Node,
    keys: Vec<(Key, bool)>,
    calls: HashSet<Node>,
}

#[derive(Default)]
struct Plan {
    /// For each site, in the order they are found, whether to note its
    /// accesses.
    noted: Vec<Vec<bool>>,
    /// The code that looks for noted accesses of each storage.
    checked: HashMap<Key, HashSet<Node>>,
}

/// Which storage different parts of the program can get at.
pub(super) struct Shared<'a> {
    cx: &'a Checker,
    globals: HashMap<String, usize>,
    /// Variables that closures captured to keep.
    escaped: HashSet<String>,
}

struct Tracker<'a> {
    cx: &'a Checker,
    shared: &'a Shared<'a>,
    overrides: &'a HashMap<String, Vec<(StructId, String)>>,
    lazy: HashSet<String>,
    facts: HashMap<Node, Facts>,
    sites: Vec<Site>,
    /// Set when the checks are put in, after the facts are known.
    plan: Option<Plan>,
    next_site: usize,
    /// The holds in progress in the current code, with their sites, and the
    /// region the current statement is in.
    holds: Vec<(String, usize)>,
    region: Option<Node>,
    regions: usize,
    /// The holds that the program needs.
    kept: HashSet<String>,
}

impl Shared<'_> {
    pub(super) fn is_shared(&self, e: &Expr) -> bool {
        self.storage(&mut e.clone()).is_some()
    }

    /// The class that declares property `name` of `id`, if it can change.
    fn property(&self, id: StructId, name: &str) -> Option<Key> {
        let (i, f) = self.cx.struct_info(id).field(name)?;
        let mut owner = id;
        while i < self.cx.struct_info(owner).own_start {
            owner = self.cx.struct_info(owner).superclass?;
        }
        f.mutable.then(|| Key::Property(owner, name.to_string()))
    }

    /// The storage that place `e` is in or part of, with the expression to
    /// mark for a check of it: the variable, or the object.
    fn storage<'e>(&self, e: &'e mut Expr) -> Option<(Key, &'e mut Expr, Access)> {
        let access =
            |name: String, field, number| Access { name, field, number, write: false, long: false, hold: None };
        if matches!(&e.kind, ExprKind::Member(b, ..) if b.ty.pointer_info().is_none() && self.cx.shared_object(b.ty)) {
            let ExprKind::Member(b, f, _) = &mut e.kind else { unreachable!() };
            let Type::Class(id) = b.ty else { unreachable!() };
            let key = self.property(id, f)?;
            let info = self.cx.struct_info(id);
            let access = access(format!("{}.{f}", info.name), Some(info.field(f)?.0), 0);
            return Some((key, b, access));
        }
        if let ExprKind::Name(n) = &e.kind {
            let global = self.globals.get(n).copied();
            if global.is_none() && !self.escaped.contains(n) {
                return None;
            }
            let access = access(source_name(n).to_string(), None, global.unwrap_or(0));
            return Some((Key::Variable(n.clone()), e, access));
        }
        match &mut e.kind {
            ExprKind::Member(b, ..) | ExprKind::Subscript(b, _) if b.ty.pointer_info().is_some() => None,
            ExprKind::Paren(b)
            | ExprKind::Member(b, ..)
            | ExprKind::TupleField(b, _)
            | ExprKind::Subscript(b, _)
            | ExprKind::DictDefault(b, ..)
            | ExprKind::ForceUnwrap(b)
            | ExprKind::BindOptional(b)
            | ExprKind::OptionalEval(b) => self.storage(b),
            _ => None,
        }
    }
}

impl Tracker<'_> {
    fn facts(&mut self, node: &Node) -> &mut Facts {
        if !self.facts.contains_key(node) {
            self.facts.insert(node.clone(), Facts::default());
        }
        self.facts.get_mut(node).unwrap()
    }

    /// A use of the place `e` that is over at once.
    fn brief(&mut self, node: &Node, e: &mut Expr, write: bool) {
        self.inner(node, e);
        let Some((key, at, access)) = self.shared.storage(e) else { return };
        if let Some(plan) = &self.plan {
            if plan.checked.get(&key).is_some_and(|c| c.contains(node)) {
                mark(at, Access { write, ..access });
            }
            return;
        }
        if let ExprKind::Name(n) = &at.kind
            && self.lazy.contains(n)
        {
            let init = Node::Initializer(n.clone());
            self.facts(node).calls.insert(init);
        }
        let facts = self.facts(node);
        if write { &mut facts.writes } else { &mut facts.reads }.insert(key);
    }

    /// What is evaluated on the way to the place `e`: objects and indexes.
    fn inner(&mut self, node: &Node, e: &mut Expr) {
        match &mut e.kind {
            ExprKind::Name(_) | ExprKind::SelfRef => {}
            ExprKind::Member(b, ..) if b.ty.pointer_info().is_some() || self.cx.shared_object(b.ty) => {
                self.expr(node, b);
            }
            ExprKind::Subscript(b, i) if b.ty.pointer_info().is_some() => {
                self.expr(node, b);
                self.expr(node, i);
            }
            ExprKind::Paren(b)
            | ExprKind::Member(b, ..)
            | ExprKind::TupleField(b, _)
            | ExprKind::ForceUnwrap(b)
            | ExprKind::BindOptional(b)
            | ExprKind::OptionalEval(b) => self.inner(node, b),
            ExprKind::Subscript(b, i) => {
                self.inner(node, b);
                self.expr(node, i);
            }
            ExprKind::DictDefault(b, i, d) => {
                self.inner(node, b);
                self.expr(node, i);
                self.expr(node, d);
            }
            _ => self.expr(node, e),
        }
    }

    fn expr(&mut self, node: &Node, e: &mut Expr) {
        match &mut e.kind {
            ExprKind::Name(_)
            | ExprKind::Paren(_)
            | ExprKind::Member(..)
            | ExprKind::TupleField(..)
            | ExprKind::Subscript(..)
            | ExprKind::DictDefault(..)
            | ExprKind::ForceUnwrap(_)
            | ExprKind::BindOptional(_)
            | ExprKind::OptionalEval(_) => self.brief(node, e, false),
            // Moves out of a variable that this code owns.
            ExprKind::Consume(_) => {}
            ExprKind::Closure(c) => {
                let code = Node::Code(c.symbol.clone());
                if self.plan.is_none() {
                    let value = Node::Value(c.param_types.clone());
                    self.facts(&value).calls.insert(code.clone());
                }
                self.code(&code, &mut c.body);
            }
            ExprKind::Access(_, Access { hold: Some(_), .. }) => self.open(node, e),
            ExprKind::FuncRef(s) => {
                if self.plan.is_none() {
                    let params = e.ty.func_parts().map(|p| p.0).unwrap_or_default();
                    let code = Node::Code(s.clone());
                    self.facts(&Node::Value(params)).calls.insert(code);
                }
            }
            ExprKind::Call { .. } => self.call(node, e),
            _ => for_each_child(e, &mut |c| self.expr(node, c)),
        }
    }

    /// What a call may run.
    fn callees(&self, e: &Expr) -> HashSet<Node> {
        let ExprKind::Call { callee, args, target } = &e.kind else { unreachable!() };
        let value = |t: Type| t.optional_inner().unwrap_or(t).func_parts().map(|p| Node::Value(p.0));
        let mut out: HashSet<Node> = HashSet::new();
        match target {
            CallTarget::Func(s) | CallTarget::Super(s) => {
                out.insert(Node::Code(s.clone()));
            }
            CallTarget::Method { symbol, .. } => {
                out.insert(Node::Code(symbol.clone()));
                out.extend(self.overrides.get(symbol).into_iter().flatten().map(|o| Node::Code(o.1.clone())));
            }
            CallTarget::Witness(slot) => {
                if let Callee::Method(r, ..) = callee
                    && let Type::Existential(p) = r.ty
                {
                    for (_, w) in self.cx.witnesses.iter().filter(|(k, _)| k.1 == p) {
                        if let Some(existentials::Witness::Method(s)) = w.get(*slot) {
                            out.insert(Node::Code(s.clone()));
                            let overriding = self.overrides.get(s).into_iter().flatten();
                            out.extend(overriding.map(|o| Node::Code(o.1.clone())));
                        }
                    }
                }
            }
            CallTarget::Closure => {
                if let Callee::Value(f) = callee {
                    out.extend(value(f.ty));
                }
            }
            // Starts a task. It has accesses of its own, so it overlaps none
            // of the caller's: with one noted, it starts later.
            CallTarget::Builtin(n) if n == "__tsCoSpawn" => out.extend(self.cx.co_entry.clone().map(Node::Code)),
            CallTarget::Builtin(_) => out.extend(args.iter().filter_map(|a| value(a.value.ty))),
            CallTarget::Unresolved | CallTarget::Init(..) | CallTarget::EnumCase(..) | CallTarget::RawInit(_) => {}
        }
        out
    }

    fn call(&mut self, node: &Node, e: &mut Expr) {
        let calls = self.callees(e);
        let ExprKind::Call { callee, args, target } = &mut e.kind else { unreachable!() };
        let owned = callee_owned(self.cx, target);
        // A built-in method without a closure runs no code of the program.
        let quick = matches!(target, CallTarget::Builtin(_)) && calls.is_empty();
        let mut places: Vec<(&mut Expr, bool)> = Vec::new();
        match callee {
            Callee::Method(recv, ..) => match receiver_use(self.cx, recv, target) {
                Some(write) if quick => self.brief(node, recv, write),
                Some(write) => {
                    self.inner(node, recv);
                    places.push((recv, write));
                }
                None => self.expr(node, recv),
            },
            Callee::Value(f) => self.expr(node, f),
            _ => {}
        }
        for (i, a) in args.iter_mut().enumerate() {
            let borrowed = self.cx.noncopyable(a.value.ty) && !owned.get(i).copied().unwrap_or(false);
            if matches!(a.value.kind, ExprKind::InOut(_)) {
                let ExprKind::InOut(x) = &mut a.value.kind else { unreachable!() };
                self.inner(node, x);
                places.push((x, true));
            } else if borrowed {
                self.inner(node, &mut a.value);
                places.push((&mut a.value, false));
            } else {
                self.expr(node, &mut a.value);
            }
        }
        let mut keys = Vec::new();
        for (place, write) in places {
            let Some((key, at, access)) = self.shared.storage(place) else { continue };
            if let Some(plan) = &self.plan
                && plan.noted[self.next_site][keys.len()]
            {
                mark(at, Access { write, long: true, ..access });
            }
            keys.push((key, write));
        }
        let site = !keys.is_empty();
        self.next_site += usize::from(site);
        if self.plan.is_some() {
            return;
        }
        let facts = self.facts(node);
        for (key, write) in &keys {
            if *write { &mut facts.writes } else { &mut facts.reads }.insert(key.clone());
        }
        facts.calls.extend(calls.iter().cloned());
        if site {
            self.sites.push(Site { node: node.clone(), keys, calls });
        }
    }

    /// Starts an access that lasts for the statements that follow.
    fn open(&mut self, node: &Node, e: &mut Expr) {
        let ExprKind::Access(inner, Access { write, hold: Some(hold), .. }) = &mut e.kind else { unreachable!() };
        let (write, hold) = (*write, std::mem::take(hold));
        let mut inner = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
        // The array of `array.mutableSpan`, or what a `switch` is about.
        let place = match &mut inner.kind {
            ExprKind::Call { args, .. } if write => {
                let ExprKind::InOut(x) = &mut args[0].value.kind else { unreachable!("a mutable span") };
                &mut **x
            }
            _ => &mut inner,
        };
        self.inner(node, place);
        let (key, at, access) = self.shared.storage(place).expect("shared storage");
        let site = self.next_site;
        self.next_site += 1;
        if let Some(plan) = &self.plan {
            if plan.noted[site][0] {
                self.kept.insert(hold.clone());
                mark(at, Access { write, long: true, hold: Some(hold.clone()), ..access });
            }
            *e = inner;
        } else {
            let facts = self.facts(node);
            if write { &mut facts.writes } else { &mut facts.reads }.insert(key.clone());
            self.sites.push(Site { node: node.clone(), keys: vec![(key, write)], calls: HashSet::new() });
            let ExprKind::Access(x, a) = &mut e.kind else { unreachable!() };
            **x = inner;
            a.hold = Some(hold.clone());
        }
        self.holds.push((hold, site));
    }

    /// Statements from here on are in a new region, of the holds in
    /// progress; they are part of the code `node`.
    fn enter_region(&mut self, node: &Node) {
        self.region = None;
        if self.holds.is_empty() {
            return;
        }
        self.regions += 1;
        let region = Node::Region(self.regions);
        if self.plan.is_none() {
            self.facts(node).calls.insert(region.clone());
            for (_, site) in &self.holds {
                self.sites[*site].calls.insert(region.clone());
            }
        }
        self.region = Some(region);
    }

    /// The body of a function or closure, which runs apart from the code
    /// around it.
    fn code(&mut self, node: &Node, b: &mut Block) {
        let around = (std::mem::take(&mut self.holds), self.region.take());
        for s in &mut b.stmts {
            self.stmt(node, s);
        }
        (self.holds, self.region) = around;
    }

    fn stmt(&mut self, node: &Node, s: &mut Stmt) {
        stmt_parts(s, &mut |part| {
            let current = self.region.clone().unwrap_or_else(|| node.clone());
            let open = self.holds.len();
            match part {
                Part::Value(e) => self.expr(&current, e),
                Part::Target(Expr { kind: ExprKind::Name(n), .. }) if holds::is_hold(n) => {
                    self.holds.retain(|h| h.0 != *n);
                }
                Part::Target(e) => self.brief(&current, e, true),
                Part::Func(f) => self.code(&Node::Code(f.symbol.clone()), &mut f.body),
            }
            if self.holds.len() != open {
                self.enter_region(node);
            }
        });
    }

    fn program(&mut self, program: &mut Program) {
        for item in &mut program.items {
            match item {
                Item::Stmt(s) => self.stmt(&Node::Top, s),
                Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) => {
                    for s in statics {
                        self.expr(&Node::Initializer(s.unique.clone()), &mut s.init);
                    }
                }
                _ => {}
            }
            if let Item::Struct(s) = item {
                for d in s.fields.iter_mut().filter_map(|f| f.default.as_mut()) {
                    self.expr(&Node::Implicit, d);
                }
            }
            for f in functions(item) {
                let code = Node::Code(f.symbol.clone());
                if f.kind == FuncKind::Deinit && self.plan.is_none() {
                    self.facts(&Node::Implicit).calls.insert(code.clone());
                }
                self.code(&code, &mut f.body);
            }
        }
    }

    /// Decides which accesses the program notes and where it looks for them.
    fn plan(&self) -> Plan {
        let mut callers: HashMap<&Node, Vec<&Node>> = HashMap::new();
        for (n, f) in &self.facts {
            for c in &f.calls {
                callers.entry(c).or_default().push(n);
            }
        }
        // The code that may come to use each storage, or to change it.
        let keys: HashSet<&Key> = self.sites.iter().flat_map(|s| &s.keys).map(|k| &k.0).collect();
        let reaching = |key: &Key, writes_only: bool| -> HashSet<&Node> {
            let uses = |f: &Facts| f.writes.contains(key) || (!writes_only && f.reads.contains(key));
            let mut work: Vec<&Node> = self.facts.iter().filter(|(_, f)| uses(f)).map(|(n, _)| n).collect();
            let mut seen = HashSet::new();
            while let Some(n) = work.pop() {
                if seen.insert(n) {
                    work.extend(callers.get(n).into_iter().flatten());
                }
            }
            seen
        };
        let users: HashMap<&Key, [HashSet<&Node>; 2]> =
            keys.into_iter().map(|k| (k, [reaching(k, true), reaching(k, false)])).collect();
        let mut plan = Plan::default();
        for s in &self.sites {
            let noted = s.keys.iter().enumerate().map(|(i, (key, write))| {
                let users = &users[key][usize::from(*write)];
                let twice = s.keys.iter().enumerate().any(|(j, (k, w))| i != j && k == key && (*write || *w));
                twice || users.contains(&Node::Implicit) || s.calls.iter().any(|c| users.contains(c))
            });
            plan.noted.push(noted.collect());
        }
        for (s, noted) in self.sites.iter().zip(&plan.noted) {
            for ((key, _), _) in s.keys.iter().zip(noted).filter(|(_, n)| **n) {
                let seen = plan.checked.entry(key.clone()).or_default();
                let mut work: Vec<&Node> = s.calls.iter().chain([&Node::Implicit]).collect();
                while let Some(n) = work.pop() {
                    if seen.insert(n.clone())
                        && let Some(f) = self.facts.get(n)
                    {
                        work.extend(&f.calls);
                    }
                }
            }
        }
        // Accesses that last look for noted ones too.
        for (s, noted) in self.sites.iter().zip(&mut plan.noted) {
            for ((key, _), n) in s.keys.iter().zip(noted) {
                *n |= plan.checked.get(key).is_some_and(|c| c.contains(&s.node));
            }
        }
        plan
    }
}

fn mark(e: &mut Expr, access: Access) {
    let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
    let (span, ty) = (inner.span, inner.ty);
    *e = Expr { kind: ExprKind::Access(Box::new(inner), access), span, ty };
}

/// Calls `f` on the parts of every statement and on the initial values of
/// the properties.
fn for_each_part(program: &mut Program, f: &mut dyn FnMut(Part)) {
    fn block(b: &mut Block, f: &mut dyn FnMut(Part)) {
        for s in &mut b.stmts {
            stmt(s, f);
        }
    }
    fn stmt(s: &mut Stmt, f: &mut dyn FnMut(Part)) {
        stmt_parts(s, &mut |part| match part {
            Part::Func(d) => block(&mut d.body, f),
            _ => f(part),
        });
    }
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            stmt(s, f);
        }
        if let Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) = item {
            statics.iter_mut().for_each(|s| f(Part::Value(&mut s.init)));
        }
        for d in functions(item) {
            block(&mut d.body, f);
        }
    }
}

/// Calls `f` on every variable and closure in `e`, with whether what gets
/// it may keep it: only arguments for non-escaping parameters, and closures
/// called on the spot, are not kept. (`by_closures`: whether to say so of
/// what closures are called with.)
fn walk_kept(
    cx: &Checker,
    e: &mut Expr,
    keeps: bool,
    by_closures: bool,
    f: &mut dyn FnMut(&Expr, bool) -> Result<()>,
) -> Result<()> {
    match &mut e.kind {
        ExprKind::Name(_) => f(e, keeps),
        ExprKind::Paren(e) => walk_kept(cx, e, keeps, by_closures, f),
        ExprKind::Closure(_) => {
            f(e, keeps)?;
            let ExprKind::Closure(c) = &mut e.kind else { unreachable!() };
            let mut r = Ok(());
            for s in &mut c.body.stmts {
                stmt_parts(s, &mut |part| match part {
                    Part::Value(x) | Part::Target(x) if r.is_ok() => r = walk_kept(cx, x, true, by_closures, f),
                    _ => {}
                });
            }
            r
        }
        ExprKind::Call { callee, args, target } => {
            let escaping = match target {
                CallTarget::Func(s) | CallTarget::Super(s) | CallTarget::Method { symbol: s, .. } => {
                    cx.all_sigs.get(&**s).filter(|s| s.kind != FuncKind::Setter).map(|s| s.escaping.clone())
                }
                CallTarget::Builtin(_) => Some(Vec::new()),
                CallTarget::Closure if !by_closures => Some(Vec::new()),
                _ => None,
            };
            match callee {
                Callee::Method(r, ..) => walk_kept(cx, r, true, by_closures, f)?,
                // A closure called on the spot.
                Callee::Value(c) => walk_kept(cx, c, false, by_closures, f)?,
                _ => {}
            }
            for (i, a) in args.iter_mut().enumerate() {
                let keeps = escaping.as_ref().is_none_or(|e| e.get(i).copied().unwrap_or(false));
                walk_kept(cx, &mut a.value, keeps, by_closures, f)?;
            }
            Ok(())
        }
        _ => {
            let mut r = Ok(());
            for_each_child(e, &mut |c| {
                if r.is_ok() {
                    r = walk_kept(cx, c, true, by_closures, f);
                }
            });
            r
        }
    }
}

/// The variables that closures capture by reference and may keep: all but
/// those that are only passed to non-escaping parameters.
fn escaped(program: &mut Program, cx: &Checker) -> HashSet<String> {
    let mut out = HashSet::new();
    for_each_part(program, &mut |part| {
        if let Part::Value(e) | Part::Target(e) = part {
            let all = walk_kept(cx, e, true, true, &mut |e, keeps| {
                if let ExprKind::Closure(c) = &e.kind
                    && keeps
                {
                    out.extend(c.captures.iter().filter(|v| v.boxed).map(|v| v.name.clone()));
                }
                Ok(())
            });
            all.expect("nothing fails");
        }
    });
    out
}

/// Rejects keeping a closure that a function gets as a parameter without
/// `@escaping`: it may use variables that are gone after the call.
pub(super) fn check_escapes(program: &mut Program, cx: &Checker) -> Result<()> {
    fn parameters(d: &mut FuncDecl, out: &mut HashSet<String>) {
        for p in d.params.iter().filter(|p| !p.escaping && !p.inout && !stdlib::is_library(p.span)) {
            if matches!(p.ty.kind, TypeRefKind::Func(..)) {
                out.insert(p.name.clone());
            }
        }
        for s in &mut d.body.stmts {
            stmt_parts(s, &mut |part| {
                if let Part::Func(d) = part {
                    parameters(d, out);
                }
            });
        }
    }
    let mut closures = HashSet::new();
    for item in &mut program.items {
        functions(item).iter_mut().filter(|d| d.kind != FuncKind::Setter).for_each(|d| parameters(d, &mut closures));
    }
    if closures.is_empty() {
        return Ok(());
    }
    let mut r = Ok(());
    for_each_part(program, &mut |part| {
        let (Part::Value(e) | Part::Target(e)) = part else { return };
        if r.is_err() {
            return;
        }
        r = walk_kept(cx, e, true, false, &mut |e, keeps| {
            let kept = match &e.kind {
                _ if !keeps => None,
                ExprKind::Name(n) if closures.contains(n) => Some(("using", n)),
                ExprKind::Closure(c) => {
                    c.captures.iter().find(|v| closures.contains(&v.name)).map(|v| ("capturing", &v.name))
                }
                _ => None,
            };
            let Some((how, name)) = kept else { return Ok(()) };
            let name = source_name(name);
            let message = match how {
                "using" => {
                    format!("using non-escaping parameter '{name}' in a context expecting an '@escaping' closure")
                }
                _ => format!("escaping closure captures non-escaping parameter '{name}'"),
            };
            Err(Diagnostic::error(e.span, message)
                .with_note(format!("declare the parameter as '{name}: @escaping ...'")))
        });
    });
    r
}

/// Marks the accesses that the running program checks. `implicit` are the
/// functions that run without being called by name. Returns whether there
/// are any such accesses, and the variables this adds to top-level code.
pub(super) fn track(
    program: &mut Program,
    cx: &Checker,
    overrides: &HashMap<String, Vec<(StructId, String)>>,
    implicit: &[String],
) -> (bool, Vec<String>) {
    let globals = global_names(program, &cx.globals).into_iter().enumerate().map(|(i, n)| (n, i + 1)).collect();
    let mut lazy = HashSet::new();
    for item in &program.items {
        if let Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) = item {
            lazy.extend(statics.iter().map(|s| s.unique.clone()));
        }
    }
    let shared = Shared { cx, globals, escaped: escaped(program, cx) };
    let (held, mut variables) = holds::insert(program, cx, &shared);
    let mut t = Tracker {
        cx,
        shared: &shared,
        overrides,
        lazy,
        facts: HashMap::new(),
        sites: Vec::new(),
        plan: None,
        next_site: 0,
        holds: Vec::new(),
        region: None,
        regions: 0,
        kept: HashSet::new(),
    };
    t.facts(&Node::Implicit).calls.extend(implicit.iter().map(|s| Node::Code(s.clone())));
    t.program(program);
    let plan = t.plan();
    let any = !plan.checked.is_empty();
    if any || held {
        t.plan = Some(plan);
        t.next_site = 0;
        t.regions = 0;
        t.program(program);
    }
    if held {
        holds::sweep(program, &t.kept);
        variables.retain(|v| t.kept.contains(v));
    }
    (any, variables)
}
