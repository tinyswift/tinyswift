//! Which tasks may run on another thread.
//!
//! A group's child task runs on any thread if nothing it could do there
//! can be seen half done by the rest of the program:
//!
//! - it captures only `Sendable` values, none of them by reference;
//! - nothing it can call belongs to the main thread: global and static
//!   variables, the program's input and arguments, code marked
//!   `@MainActor`, and actors that are
//!   handed (or hand out) values that aren't `Sendable`.
//!
//! Any other child task runs on the thread that started it, taking turns
//! with its other tasks. The library's `addTask` has a hidden parameter
//! that says which it is, and this pass sets it where the closure is in
//! sight. What a class does when it is destroyed, how a value is printed or
//! compared and what a stored property starts as aren't followed to the
//! tasks they run in: if any of those need the main thread, all tasks stay
//! on it.
//!
//! In a program with tasks on several threads, an actor has a lock, which
//! its methods hold while they run (`lock_actors`). A task holds the lock
//! of one actor at a time, and none while it waits (see `crate::coro`).

use super::moves::for_each_child;
use super::*;
use crate::coro::{ACTOR_ENTER, ACTOR_LEAVE, ACTOR_LOCK};
use std::cell::RefCell;

/// The hidden parameter of `addTask` (its first).
const FLAG: &str = "__parallel";

/// What a function (or a closure, with those inside it) does itself.
#[derive(Default)]
struct Facts {
    calls: HashSet<String>,
    needs_main: bool,
}

struct Finder<'a> {
    cx: &'a Checker,
    overrides: &'a HashMap<String, Vec<(StructId, String)>>,
    /// Global constants, which are set before any task can use them.
    constants: HashSet<String>,
    /// All other globals.
    variables: HashSet<String>,
    /// The `static let`s, which are set on first use.
    lazy: HashSet<String>,
    /// Actors that share values with others that aren't `Sendable`, or
    /// whose variables are changed from outside.
    leaky: RefCell<HashSet<StructId>>,
    /// What is marked `@MainActor` (see `Program::main_actor`), and which
    /// of that has been found.
    marks: HashSet<usize>,
    found: RefCell<HashSet<usize>>,
}

/// The name under which `Facts` has the initializer of a `static let`.
fn initializer(unique: &str) -> String {
    format!("$init {unique}")
}

impl Finder<'_> {
    /// Whether `t` is `Sendable`, without functions: what those use isn't
    /// known.
    fn sendable(&self, t: Type) -> bool {
        self.cx.is_sendable(t, &mut Vec::new()) && !self.functions(t)
    }

    fn functions(&self, t: Type) -> bool {
        self.cx.functions_in(t, &mut Vec::new())
    }

    /// The actor whose member `symbol` is.
    fn actor_of(&self, symbol: &str) -> Option<StructId> {
        let id = self.cx.all_sigs.get(symbol)?.owner?.0;
        self.cx.struct_info(id).is_actor.then_some(id)
    }

    /// Notes a use of actor member `symbol` from outside.
    fn outside_call(&self, symbol: &str) {
        let Some(id) = self.actor_of(symbol) else { return };
        let sig = &self.cx.all_sigs[symbol];
        let init = sig.kind == FuncKind::Init;
        if !sig.params.iter().all(|p| self.sendable(*p)) || !(init || self.sendable(sig.ret)) {
            self.leaky.borrow_mut().insert(id);
        }
    }

    /// Notes that the place `e` is changed.
    fn changed(&self, e: &Expr) {
        match &e.kind {
            ExprKind::Member(base, ..) => match actor(self.cx, base) {
                Some(id) => {
                    self.leaky.borrow_mut().insert(id);
                }
                None => self.changed(base),
            },
            ExprKind::Subscript(a, _)
            | ExprKind::DictDefault(a, ..)
            | ExprKind::TupleField(a, _)
            | ExprKind::ForceUnwrap(a)
            | ExprKind::BindOptional(a)
            | ExprKind::OptionalEval(a)
            | ExprKind::InOut(a)
            | ExprKind::Paren(a) => self.changed(a),
            _ => {}
        }
    }

    fn expr(&self, e: &mut Expr, facts: &mut Facts) {
        let ty = e.ty;
        match &mut e.kind {
            ExprKind::Name(n) => {
                let constant = self.constants.contains(n) || self.lazy.contains(n);
                facts.needs_main |= self.variables.contains(n) || (constant && !self.sendable(ty));
                if self.lazy.contains(n) {
                    facts.calls.insert(initializer(n));
                }
            }
            ExprKind::FuncRef(s) => {
                self.outside_call(s);
                facts.calls.insert(s.clone());
            }
            // A closure kept in an object may come from anywhere.
            ExprKind::Member(base, ..) => {
                // (A task's own is judged where the task starts.)
                facts.needs_main |=
                    matches!(base.ty, Type::Class(id) if !holds_task(self.cx, id)) && self.functions(ty);
                if let Some(id) = actor(self.cx, base)
                    && !self.sendable(ty)
                {
                    self.leaky.borrow_mut().insert(id);
                }
            }
            ExprKind::InOut(place) => self.changed(place),
            ExprKind::Closure(c) => {
                facts.needs_main |= self.marked(e.span);
                self.block(&mut c.body, facts);
            }
            ExprKind::Call { callee, target, .. } => match target {
                CallTarget::Func(s) | CallTarget::Super(s) => {
                    self.outside_call(s);
                    facts.calls.insert(s.clone());
                }
                CallTarget::Method { symbol, mutating } => {
                    if let Callee::Method(recv, ..) = callee {
                        if !matches!(recv.kind, ExprKind::SelfRef) {
                            self.outside_call(symbol);
                        }
                        if *mutating {
                            self.changed(recv);
                        }
                    }
                    facts.calls.insert(symbol.clone());
                    facts.calls.extend(self.overrides.get(symbol).into_iter().flatten().map(|o| o.1.clone()));
                }
                CallTarget::Builtin(b) => {
                    facts.needs_main |= matches!(b.as_str(), "readLine" | "__tsReadLine" | "__tsArg" | "__tsArgCount");
                }
                CallTarget::Witness(slot) => {
                    let Callee::Method(r, ..) = callee else { return facts.needs_main = true };
                    let Type::Existential(p) = r.ty else { return facts.needs_main = true };
                    for ((id, _), w) in self.cx.witnesses.iter().filter(|(k, _)| k.1 == p) {
                        match w.get(*slot) {
                            Some(existentials::Witness::Method(s)) => {
                                self.outside_call(s);
                                facts.calls.insert(s.clone());
                            }
                            _ if self.cx.struct_info(*id).is_actor => {
                                self.leaky.borrow_mut().insert(*id);
                            }
                            _ => {}
                        }
                    }
                }
                CallTarget::Unresolved => facts.needs_main = true,
                CallTarget::Init(..) | CallTarget::EnumCase(..) | CallTarget::RawInit(_) | CallTarget::Closure => {}
            },
            _ => {}
        }
        for_each_child(e, &mut |c| self.expr(c, facts));
    }

    fn block(&self, b: &mut Block, facts: &mut Facts) {
        for_each_change(b, &mut |place| self.changed(place));
        for_each_expr(b, &mut |e| self.expr(e, facts));
    }

    /// Whether what starts at `at` is marked `@MainActor`.
    fn marked(&self, at: Span) -> bool {
        let marked = self.marks.contains(&at.start);
        if marked {
            self.found.borrow_mut().insert(at.start);
        }
        marked
    }

    /// Whether type `id` or a class it inherits from is.
    fn marked_type(&self, names: &HashMap<String, Span>, id: StructId) -> bool {
        let info = self.cx.struct_info(id);
        names.get(&info.name).is_some_and(|at| self.marked(*at))
            || info.superclass.is_some_and(|s| self.marked_type(names, s))
    }

    /// Whether closure `c` may be handed to another thread.
    fn can_move(&self, c: &mut Closure, main: &HashSet<String>) -> bool {
        if c.captures.iter().any(|v| v.boxed || !self.sendable(v.ty)) {
            return false;
        }
        let mut facts = Facts::default();
        self.block(&mut c.body, &mut facts);
        !facts.needs_main && facts.calls.is_disjoint(main)
    }

    /// Sets the flag of the calls in `e` that start tasks that may move.
    /// Returns whether there are any.
    fn mark(&self, e: &mut Expr, main: &HashSet<String>) -> bool {
        let mut any = false;
        if let ExprKind::Closure(c) = &mut e.kind {
            for_each_expr(&mut c.body, &mut |x| any |= self.mark(x, main));
        }
        for_each_child(e, &mut |c| any |= self.mark(c, main));
        if let ExprKind::Call { args, .. } = &mut e.kind
            && let [flag, task] = args.as_mut_slice()
            && flag.label.as_deref() == Some(FLAG)
            && matches!(flag.value.kind, ExprKind::Bool(false))
        {
            let moves = match &mut task.value.kind {
                ExprKind::Closure(c) => self.can_move(c, main),
                ExprKind::FuncRef(s) => !main.contains(s),
                _ => false,
            };
            if moves {
                flag.value.kind = ExprKind::Bool(true);
                any = true;
            }
        }
        any
    }
}

/// Whether objects of class `id` hold what a task runs (`concurrency`).
fn holds_task(cx: &Checker, id: StructId) -> bool {
    let info = cx.struct_info(id);
    let name = info.type_args.as_ref().map_or(info.name.as_str(), |(n, _)| n.as_str());
    matches!(
        name,
        "__Coroutine"
            | "__Children"
            | "__CancelHandler"
            | "__TaskBox"
            | "__OutcomeBox"
            | "__AsyncLet"
            | "__VoidAsyncLet"
            | "__ThrowingAsyncLet"
            | "__ThrowingVoidAsyncLet"
            | "__Child"
            | "__VoidChild"
            | "__ThrowingChild"
            | "__ThrowingVoidChild"
    )
}

/// The actor `base` refers to, unless it is `self`.
fn actor(cx: &Checker, base: &Expr) -> Option<StructId> {
    match base.ty {
        Type::Class(id) if cx.struct_info(id).is_actor && !matches!(base.kind, ExprKind::SelfRef) => Some(id),
        _ => None,
    }
}

/// Calls `f` on the target of every assignment in `b` (outside closures).
fn for_each_change(b: &mut Block, f: &mut dyn FnMut(&Expr)) {
    for s in &mut b.stmts {
        if let StmtKind::Assign { target, .. } = &s.kind {
            f(target);
        }
        for_each_block(s, &mut |b| for_each_change(b, f));
    }
}

/// Calls `f` on the blocks directly in `s`.
fn for_each_block(s: &mut Stmt, f: &mut dyn FnMut(&mut Block)) {
    match &mut s.kind {
        StmtKind::If { then, els, .. } => {
            f(then);
            els.iter_mut().for_each(f);
        }
        StmtKind::Guard { els: b, .. }
        | StmtKind::While { body: b, .. }
        | StmtKind::RepeatWhile { body: b, .. }
        | StmtKind::ForRange { body: b, .. }
        | StmtKind::ForEach { body: b, .. }
        | StmtKind::Block(b)
        | StmtKind::Defer(b) => f(b),
        StmtKind::Switch { cases, .. } => cases.iter_mut().for_each(|c| f(&mut c.body)),
        StmtKind::DoCatch { body, catches, .. } => {
            f(body);
            catches.iter_mut().for_each(|c| f(&mut c.body));
        }
        StmtKind::LocalFunc(d) => f(&mut d.body),
        StmtKind::Labeled { body, .. } => for_each_block(body, f),
        _ => {}
    }
}

/// Calls `f` on every outermost expression in `b`.
pub(super) fn for_each_expr(b: &mut Block, f: &mut dyn FnMut(&mut Expr)) {
    b.stmts.iter_mut().for_each(|s| stmt_exprs(s, f));
}

fn cond_exprs(conds: &mut [Cond], f: &mut dyn FnMut(&mut Expr)) {
    for c in conds {
        match c {
            Cond::Expr(e) | Cond::Let { value: e, .. } => f(e),
            Cond::Case { pattern, value } => {
                pattern_exprs(pattern, f);
                f(value);
            }
        }
    }
}

fn pattern_exprs(p: &mut Pattern, f: &mut dyn FnMut(&mut Expr)) {
    match &mut p.kind {
        PatternKind::Wildcard | PatternKind::Bind { .. } | PatternKind::OptionalNone => {}
        PatternKind::Expr(e) => f(e),
        PatternKind::Range { lo, hi, .. } => {
            f(lo);
            f(hi);
        }
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter_mut().for_each(|(_, p)| pattern_exprs(p, f)),
        PatternKind::OptionalSome(p) | PatternKind::Cast(p, ..) => pattern_exprs(p, f),
        PatternKind::Tuple(ps) => ps.iter_mut().for_each(|p| pattern_exprs(p, f)),
    }
}

pub(super) fn stmt_exprs(s: &mut Stmt, f: &mut dyn FnMut(&mut Expr)) {
    stmt_parts(s, &mut |part| match part {
        Part::Value(e) | Part::Target(e) => f(e),
        Part::Func(d) => for_each_expr(&mut d.body, f),
    });
}

/// A part of a statement.
pub(super) enum Part<'a> {
    /// An outermost expression.
    Value(&'a mut Expr),
    /// The target of an assignment.
    Target(&'a mut Expr),
    Func(&'a mut FuncDecl),
}

/// Calls `f` on every part of `s` and of the statements in it.
pub(super) fn stmt_parts(s: &mut Stmt, f: &mut dyn FnMut(Part)) {
    if let StmtKind::Assign { target, value, .. } = &mut s.kind {
        f(Part::Target(target));
        return f(Part::Value(value));
    }
    let block = |b: &mut Block, f: &mut dyn FnMut(Part)| {
        b.stmts.iter_mut().for_each(|s| stmt_parts(s, f));
    };
    match &mut s.kind {
        StmtKind::VarDecl { init, .. } => init.iter_mut().for_each(|e| f(Part::Value(e))),
        StmtKind::Assign { .. } => {}
        StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } => {
            f(Part::Value(e))
        }
        StmtKind::Return(None) | StmtKind::Break(_) | StmtKind::Continue(_) => {}
        StmtKind::If { conds, then, els } => {
            cond_exprs(conds, &mut |e| f(Part::Value(e)));
            block(then, f);
            if let Some(b) = els {
                block(b, f);
            }
        }
        StmtKind::Guard { conds, els: body } | StmtKind::While { conds, body } => {
            cond_exprs(conds, &mut |e| f(Part::Value(e)));
            block(body, f);
        }
        StmtKind::Switch { subject, cases } => {
            f(Part::Value(subject));
            for c in cases {
                c.patterns.iter_mut().for_each(|p| pattern_exprs(p, &mut |e| f(Part::Value(e))));
                c.guard.iter_mut().for_each(|e| f(Part::Value(e)));
                block(&mut c.body, f);
            }
        }
        StmtKind::RepeatWhile { body, cond } => {
            block(body, f);
            f(Part::Value(cond));
        }
        StmtKind::ForRange { lo, hi, body, .. } => {
            f(Part::Value(lo));
            f(Part::Value(hi));
            block(body, f);
        }
        StmtKind::ForEach { seq, body, .. } => {
            f(Part::Value(seq));
            block(body, f);
        }
        StmtKind::Block(b) | StmtKind::Defer(b) => block(b, f),
        StmtKind::DoCatch { body, catches, .. } => {
            block(body, f);
            for c in catches {
                c.pattern.iter_mut().for_each(|p| pattern_exprs(p, &mut |e| f(Part::Value(e))));
                c.guard.iter_mut().chain(&mut c.cast).for_each(|e| f(Part::Value(e)));
                block(&mut c.body, f);
            }
        }
        StmtKind::LocalFunc(d) => f(Part::Func(d)),
        StmtKind::Labeled { body, .. } => stmt_parts(body, f),
    }
}

pub(super) fn functions(item: &mut Item) -> &mut [FuncDecl] {
    match item {
        Item::Func(f) => std::slice::from_mut(f),
        Item::Struct(s) => &mut s.methods,
        Item::Enum(e) => &mut e.methods,
        _ => &mut [],
    }
}

/// Finds the child tasks that may run on any thread and marks them.
/// `implicit` are the functions that run without being called by name (they
/// compare and print values). Returns whether there are any such tasks.
pub(super) fn mark_tasks(
    program: &mut Program,
    cx: &Checker,
    overrides: &HashMap<String, Vec<(StructId, String)>>,
    implicit: &[String],
) -> bool {
    if cx.co_entry.is_none() || program.main_actor_elsewhere {
        return false;
    }
    let mut constants = HashSet::new();
    let mut lazy = HashSet::new();
    let mut variables: HashSet<String> = cx.globals.iter().map(|g| g.0.clone()).collect();
    for item in &program.items {
        match item {
            Item::Stmt(Stmt { kind: StmtKind::VarDecl { mutable: false, name, .. }, .. }) => {
                constants.insert(name.clone());
            }
            Item::Stmt(Stmt { kind: StmtKind::TupleDecl { mutable: false, names, .. }, .. }) => {
                constants.extend(names.iter().flatten().map(|n| n.0.clone()));
            }
            Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) => {
                for s in statics {
                    if s.mutable { &mut variables } else { &mut lazy }.insert(s.unique.clone());
                }
            }
            _ => {}
        }
    }
    // (With several threads, random numbers don't come from this one. The
    // task-local values outside any task are only for the main thread.)
    let library = |v: &str| v.starts_with("__Random.") || v == "__TopLocals.__values";
    variables.retain(|v| !constants.contains(v) && !lazy.contains(v) && !library(v));
    if lazy.len() + variables.len() > crate::parallel::MAX_STATICS {
        return false;
    }
    let finder = Finder {
        cx,
        overrides,
        constants,
        variables,
        lazy,
        leaky: RefCell::default(),
        marks: program.main_actor.iter().copied().collect(),
        found: RefCell::default(),
    };
    let types: HashMap<String, Span> = program
        .items
        .iter()
        .filter_map(|i| match i {
            Item::Struct(s) => Some((s.name.clone(), s.name_span)),
            Item::Enum(e) => Some((e.name.clone(), e.name_span)),
            _ => None,
        })
        .collect();

    let mut all: HashMap<String, Facts> = HashMap::new();
    let mut unseen = Facts::default();
    unseen.calls.extend(implicit.iter().cloned());
    for item in &mut program.items {
        if let Item::Struct(s) = item {
            for d in s.fields.iter_mut().filter_map(|f| f.default.as_mut()) {
                finder.expr(d, &mut unseen);
            }
        }
        if let Item::Struct(StructDecl { statics, .. }) | Item::Enum(EnumDecl { statics, .. }) = item {
            for s in statics {
                let mut facts = Facts::default();
                finder.expr(&mut s.init, &mut facts);
                all.insert(initializer(&s.unique), facts);
            }
        }
        for f in functions(item) {
            let mut facts = Facts::default();
            finder.block(&mut f.body, &mut facts);
            // Code for the main actor. An object may be destroyed anywhere.
            let owner = cx.all_sigs.get(&f.symbol).and_then(|s| s.owner);
            facts.needs_main |= finder.marked(f.name_span)
                || owner.is_some_and(|(id, _)| f.kind != FuncKind::Deinit && finder.marked_type(&types, id));
            if f.kind == FuncKind::Deinit {
                unseen.calls.insert(f.symbol.clone());
            }
            all.insert(f.symbol.clone(), facts);
        }
        // Top-level code, for the actors it shares values with.
        if let Item::Stmt(s) = item {
            let mut block = Block { stmts: vec![s.clone()] };
            finder.block(&mut block, &mut Facts::default());
        }
    }
    // A mark on something this pass doesn't see, such as a local function.
    if finder.found.borrow().len() < finder.marks.len() {
        return false;
    }
    let leaky = finder.leaky.borrow().clone();
    for (symbol, facts) in &mut all {
        facts.needs_main |= finder.actor_of(symbol).is_some_and(|id| leaky.contains(&id));
    }
    // The functions that need the main thread, themselves or through others.
    let mut callers: HashMap<&str, Vec<&str>> = HashMap::new();
    for (f, facts) in &all {
        for c in &facts.calls {
            callers.entry(c).or_default().push(f);
        }
    }
    let mut work: Vec<&str> = all.iter().filter(|(_, f)| f.needs_main).map(|(s, _)| s.as_str()).collect();
    let mut main: HashSet<String> = HashSet::new();
    while let Some(f) = work.pop() {
        if main.insert(f.to_string()) {
            work.extend(callers.get(f).into_iter().flatten());
        }
    }
    if unseen.needs_main || !unseen.calls.is_disjoint(&main) {
        return false;
    }
    let mut any = false;
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            stmt_exprs(s, &mut |e| any |= finder.mark(e, &main));
        }
        for f in functions(item) {
            for_each_expr(&mut f.body, &mut |e| any |= finder.mark(e, &main));
        }
    }
    any
}

/// Gives each actor a lock: a hidden stored property, 0 when it is free.
pub(super) fn add_actor_locks(program: &mut Program) {
    for item in &mut program.items {
        if let Item::Struct(s) = item
            && s.is_actor
        {
            let span = s.name_span;
            s.fields.push(FieldDecl {
                mutable: true,
                ownership: Ownership::Strong,
                name: ACTOR_LOCK.into(),
                name_span: span,
                ty: Some(TypeRef { kind: TypeRefKind::Name("Int".into()), span }),
                default: Some(Expr::new(ExprKind::Int(0), span)),
                span,
            });
        }
    }
}

/// The library functions that start a task which stays on the actor that
/// starts it.
const TASK_STARTERS: [&str; 4] = ["__tsTask", "__tsVoidTask", "__tsThrowingTask", "__tsThrowingVoidTask"];

struct Locker<'a> {
    cx: &'a Checker,
    /// The outside reads of actors' variables, which become calls of
    /// getters: the actor, the variable, its type.
    reads: Vec<(StructId, String, Type)>,
}

/// The symbol of the getter for outside reads of a variable of an actor.
fn getter(cx: &Checker, id: StructId, name: &str) -> String {
    format!("{}.$read {name}", cx.struct_info(id).name)
}

/// Runs `body` on the actor `self`, whose type is `t`:
/// `let before = enter(self); defer { leave(self, before) }`.
fn on_actor(body: &mut Block, t: Type, span: Span) {
    let expr = |kind, ty| Expr { kind, span, ty };
    let call = |name: &str, args: Vec<Expr>, ty| {
        let args = args.into_iter().map(|value| Arg { label: None, value }).collect();
        let target = CallTarget::Builtin(name.into());
        expr(ExprKind::Call { callee: Callee::Name(name.into(), span), args, target }, ty)
    };
    let before = "$actor before".to_string();
    let me = || expr(ExprKind::SelfRef, t);
    let enter = StmtKind::VarDecl {
        mutable: false,
        name: before.clone(),
        name_span: span,
        ty: None,
        init: Some(call(ACTOR_ENTER, vec![me()], Type::Int)),
        resolved: Type::Int,
    };
    let leave = call(ACTOR_LEAVE, vec![me(), expr(ExprKind::Name(before), Type::Int)], Type::Void);
    let leave = StmtKind::Defer(Block { stmts: vec![Stmt { kind: StmtKind::Expr(leave), span }] });
    body.stmts.splice(0..0, [Stmt { kind: enter, span }, Stmt { kind: leave, span }]);
}

impl Locker<'_> {
    fn block(&mut self, b: &mut Block) {
        for_each_expr(b, &mut |e| self.expr(e));
    }

    fn expr(&mut self, e: &mut Expr) {
        for_each_child(e, &mut |c| self.expr(c));
        let (span, ty) = (e.span, e.ty);
        match &mut e.kind {
            ExprKind::Closure(c) => self.block(&mut c.body),
            ExprKind::Call { target, args, .. } => {
                let stays = matches!(target, CallTarget::Func(s)
                    if self.cx.all_sigs.get(s).is_some_and(|f| TASK_STARTERS.contains(&f.name.as_str())));
                let group = args.first().is_some_and(|a| a.label.as_deref() == Some(FLAG));
                for a in args.iter_mut().filter(|_| stays || group) {
                    let ExprKind::Closure(c) = &mut a.value.kind else { continue };
                    let Some(me) = c.captures.iter().find(|v| v.name == "self").map(|v| v.ty) else { continue };
                    let Type::Class(id) = me else { continue };
                    if self.cx.struct_info(id).is_actor && (stays || self.uses_state(&mut c.body, id)) {
                        on_actor(&mut c.body, me, span);
                    }
                }
            }
            ExprKind::Member(base, name, at) => {
                if let Some(id) = actor(self.cx, base)
                    && self.cx.struct_info(id).field(name).is_some_and(|f| f.1.mutable)
                {
                    let read = (id, name.clone(), ty);
                    let symbol = getter(self.cx, id, name);
                    if !self.reads.contains(&read) {
                        self.reads.push(read);
                    }
                    let base = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                    e.kind = ExprKind::Call {
                        callee: Callee::Method(Box::new(base), std::mem::take(name), *at),
                        args: Vec::new(),
                        target: CallTarget::Method { symbol, mutating: false },
                    };
                }
            }
            _ => {}
        }
    }

    /// Whether `b` uses the variables of `self`, actor `id`, directly.
    fn uses_state(&self, b: &mut Block, id: StructId) -> bool {
        fn uses(info: &StructInfo, e: &mut Expr) -> bool {
            let mut any = matches!(&e.kind, ExprKind::Member(base, name, _)
                if matches!(base.kind, ExprKind::SelfRef) && info.field(name).is_some_and(|f| f.1.mutable));
            if let ExprKind::Closure(c) = &mut e.kind {
                for_each_expr(&mut c.body, &mut |x| any |= uses(info, x));
            }
            for_each_child(e, &mut |c| any |= uses(info, c));
            any
        }
        let mut any = false;
        for_each_expr(b, &mut |e| any |= uses(self.cx.struct_info(id), e));
        any
    }
}

/// Makes tasks take turns on each actor: its methods, the tasks they start
/// and reads of its variables from outside hold its lock.
pub(super) fn lock_actors(program: &mut Program, cx: &mut Checker) {
    let mut locker = Locker { cx, reads: Vec::new() };
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            stmt_exprs(s, &mut |e| locker.expr(e));
        }
        for f in functions(item) {
            locker.block(&mut f.body);
            let Some((id, _)) = locker.cx.all_sigs.get(&f.symbol).and_then(|s| s.owner) else { continue };
            // (A task that an initializer starts waits for it only if that one
            // can be on the actor.)
            let isolated = (matches!(f.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter)
                || f.kind == FuncKind::Init && f.is_async)
                && !locker.cx.nonisolated.contains(&f.symbol);
            if isolated && locker.cx.struct_info(id).is_actor {
                on_actor(&mut f.body, Type::Class(id), f.name_span);
            }
        }
    }
    let reads = locker.reads;
    for (id, name, ty) in reads {
        let symbol = getter(cx, id, &name);
        let Some(decl) = program.items.iter_mut().find_map(|i| match i {
            Item::Struct(s) if s.name == cx.struct_info(id).name => Some(s),
            _ => None,
        }) else {
            unreachable!("an actor's declaration")
        };
        let span = decl.name_span;
        let me = Expr { kind: ExprKind::SelfRef, span, ty: Type::Class(id) };
        let read = Expr { kind: ExprKind::Member(Box::new(me), name.clone(), span), span, ty };
        let mut body = Block { stmts: vec![Stmt { kind: StmtKind::Return(Some(read)), span }] };
        on_actor(&mut body, Type::Class(id), span);
        decl.methods.push(FuncDecl {
            body_end: None,
            is_override: false,
            consuming: false,
            extern_c: None,
            is_async: false,
            throws: None,
            mutating: false,
            kind: FuncKind::Getter,
            symbol: symbol.clone(),
            name: name.clone(),
            name_span: span,
            generics: Vec::new(),
            requires: Vec::new(),
            params: Vec::new(),
            ret: None,
            body,
            span,
        });
        cx.all_sigs.insert(
            symbol.clone(),
            FuncSig {
                name,
                labels: Vec::new(),
                params: Vec::new(),
                ret: ty,
                owner: Some((id, false)),
                kind: FuncKind::Getter,
                decl: Span::default(),
                symbol,
                defaults: Vec::new(),
                inouts: Vec::new(),
                escaping: Vec::new(),
                captures: Vec::new(),
                passing: Vec::new(),
                rethrows: false,
                owned: Vec::new(),
                consuming_self: false,
                throws: None,
                extern_c: None,
                delegates: false,
                is_async: false,
            },
        );
    }
}

#[cfg(test)]
mod tests {
    /// Whether a group's child task with body `task` may run on any thread,
    /// in a program with declarations `decls`.
    fn moves(decls: &str, before: &str, task: &str) -> bool {
        let src = format!(
            "{decls}\nfunc run() async {{\n{before}\nawait withTaskGroup(of: Int.self) {{ group in\n\
             group.addTask {{ {task} }}\nfor await x in group {{ print(x) }}\n}}\n}}\nawait run()\n"
        );
        let program = crate::parser::parse(crate::lexer::lex(&src).unwrap()).unwrap();
        crate::sema::check(program).unwrap_or_else(|d| panic!("{}\n{src}", d.message)).parallel
    }

    #[test]
    fn independent_tasks_move() {
        assert!(moves("", "let n = 3", "n * 2"));
        assert!(moves("let names = [\"a\"]", "", "names.count"));
        assert!(moves("func f(_ n: Int) -> Int { return n < 2 ? n : f(n - 1) }", "", "f(9)"));
        assert!(moves("final class Box: Sendable { let n = 1 }", "let b = Box()", "b.n"));
        assert!(moves("final class Box { var n = 1 }", "", "let b = Box(); b.n += 1; return b.n"));
        assert!(moves("", "let xs = [1, 2]", "xs.map { $0 + 1 }.count"));
        assert!(moves("var hits = 0", "hits += 1", "1"));
        assert!(moves("func f() -> Int { return 1 }", "", "f()"));
        assert!(moves("enum E { static let n = [1] }", "", "E.n.count"));
        let actor = "actor A { var n = 0\nfunc hit() -> Int { n += 1; return n } }";
        assert!(moves(actor, "let a = A()", "await a.hit()"));
        assert!(moves(actor, "let a = A()", "await a.n"));
        let own = "final class C { var n = 1 }\nactor A { var c = C()\nfunc set(_ x: C) { c = x }\n\
                   func reset() -> Int { set(C()); return c.n } }";
        assert!(moves(own, "let a = A()", "await a.reset()"));
        assert!(moves("", "let t = Task { 1 }", "await t.value"));
        assert!(moves("@MainActor func f() -> Int { return 1 }", "", "2"));
        assert!(moves("@MainActor var n = 1", "", "2"));
        assert!(moves("", "", "Int.random(in: 1...6)"));
        let mutex = "import Synchronization\nlet m = Mutex([1])";
        assert!(moves(mutex, "", "m.withLock { $0.append(2)\nreturn $0.count }"));
        // Tasks that start tasks.
        let group = "await withTaskGroup(of: Int.self) { g in\ng.addTask { 1 }\nreturn await g.next()! }";
        assert!(moves("", "", group));
        let split = "func f(_ n: Int) async -> Int {\nif n < 2 { return n }\nasync let a = f(n - 1)\nreturn await a }";
        assert!(moves(split, "", "await f(3)"));
    }

    #[test]
    fn every_kind_of_task_moves() {
        let runs = |body: &str| {
            let src = format!(
                "struct E: Error {{}}\nfunc f() async -> Int {{ return 1 }}\nfunc g() async throws -> Int {{ throw E() }}\n\
                 func v() async {{}}\nfunc w() async throws {{ throw E() }}\n\
                 func run() async throws {{\n{body}\n}}\ntry? await run()\n"
            );
            let program = crate::parser::parse(crate::lexer::lex(&src).unwrap()).unwrap();
            crate::sema::check(program).unwrap_or_else(|d| panic!("{}\n{src}", d.message)).parallel
        };
        assert!(runs("async let x = f()\nprint(await x)"));
        assert!(runs("async let x = g()\nprint(try await x)"));
        assert!(runs("async let x: Void = v()\nawait x"));
        assert!(runs("async let x: Void = w()\ntry await x"));
        assert!(runs("print(await Task.detached { await f() }.value)"));
        assert!(runs("print(try await Task.detached { try await g() }.value)"));
        assert!(runs("await Task.detached { await v() }.value"));
        assert!(runs("try await Task.detached { try await w() }.value"));
        for (kind, result, child) in [
            ("", "Int", "await f()"),
            ("Throwing", "Int", "try await g()"),
            ("", "Void", "await v()"),
            ("Throwing", "Void", "try await w()"),
        ] {
            let wait = if kind.is_empty() { "await" } else { "try await" };
            assert!(
                runs(&format!(
                    "{wait} with{kind}TaskGroup(of: {result}.self) {{ group in\n\
                 group.addTask {{ {child} }}\n{wait} group.waitForAll()\n}}"
                )),
                "{kind} {result}"
            );
        }
    }

    #[test]
    fn tasks_that_share_state_stay() {
        // Variables captured by reference, and values that aren't Sendable.
        assert!(!moves("", "var n = 3\nn += 1", "n * 2"));
        assert!(!moves("final class Box { var n = 1 }", "let b = Box()", "b.n"));
        assert!(!moves("", "let f = { (x: Int) -> Int in x }", "f(1)"));
        // Global variables, also through other functions.
        let hits = "var hits = 0\nfunc hit() -> Int { hits += 1; return hits }\n";
        assert!(!moves(hits, "", "hits"));
        assert!(!moves(hits, "", "hit()"));
        assert!(!moves(hits, "", "[1].map { $0 + hit() }.count"));
        assert!(!moves(&format!("{hits}func g() -> Int {{ return hit() }}"), "", "g()"));
        assert!(!moves(&format!("{hits}struct S {{ var n: Int {{ return hit() }} }}"), "", "S().n"));
        assert!(!moves(
            &format!("{hits}struct S {{ var n: Int {{ get {{ return 1 }} set {{ hits = newValue }} }} }}"),
            "",
            "var s = S(); s.n = 2; return 1"
        ));
        assert!(!moves(&format!("{hits}struct S {{ var a = hit() }}"), "", "S().a"));
        assert!(!moves("enum E { static var n = 0 }", "", "E.n"));
        assert!(!moves(&format!("{hits}enum E {{ static let n = hit() }}"), "", "E.n"));
        assert!(!moves("final class C { var n = 1 }\nenum E { static let c = C() }", "", "E.c.n"));
        assert!(!moves(hits, "", "switch 3 { case hit(): return 1\ndefault: return 2 }"));
        // Overrides and protocol requirements.
        let animals =
            "class A { func n() -> Int { return 1 } }\nclass B: A { override func n() -> Int { return hit() } }";
        assert!(!moves(&format!("{hits}{animals}"), "", "let a: A = B(); return a.n()"));
        let proto = "protocol P { func n() -> Int }\nstruct S: P { func n() -> Int { return hit() } }";
        assert!(!moves(&format!("{hits}{proto}"), "", "let p: any P = S(); return p.n()"));
        assert!(!moves(&format!("{hits}{proto}\nfunc g<T: P>(_ t: T) -> Int {{ return t.n() }}"), "", "g(S())"));
        // Code that runs without a call in sight.
        let c = "final class C { let n = 1\ndeinit { hits += 1 } }";
        assert!(!moves(&format!("{hits}{c}"), "", "C().n"));
        let d = "struct D: CustomStringConvertible { var description: String { return \"\\(hit())\" } }";
        assert!(!moves(&format!("{hits}{d}"), "", "\"\\(D())\".count"));
        let e = "struct E: Equatable { let n: Int\nstatic func == (a: E, b: E) -> Bool { return hit() == 1 } }";
        assert!(!moves(&format!("{hits}{e}"), "", "[E(n: 1)] == [E(n: 1)] ? 1 : 2"));
        // Tasks inside tasks.
        let inner = "await withTaskGroup(of: Int.self) { g in g.addTask { hit() }\nreturn await g.next()! }";
        assert!(!moves(hits, "", inner));
        // Actors that share values that aren't Sendable.
        let class = "final class C { var n = 1 }";
        let keep = "actor A { var c = C()\nfunc keep(_ x: C) { c = x }\nfunc n() -> Int { return c.n } }";
        assert!(!moves(&format!("{class}\n{keep}"), "let a = A()\nlet c = C()\nawait a.keep(c)", "await a.n()"));
        let give = "actor A { var c = C()\nfunc give() -> C { return c }\nfunc n() -> Int { return c.n } }";
        assert!(!moves(&format!("{class}\n{give}"), "let a = A()\nlet c = await a.give()\nc.n += 1", "await a.n()"));
        assert!(!moves(&format!("{class}\n{give}"), "let a = A()\nlet c = await a.c\nc.n += 1", "await a.n()"));
        let made = "actor A { var c: C\ninit(_ c: C) { self.c = c }\nfunc n() -> Int { return c.n } }";
        assert!(!moves(&format!("{class}\n{made}"), "let a = A(C())", "await a.n()"));
        assert!(!moves(
            &format!("{hits}actor A {{ func f() -> Int {{ return hit() }} }}"),
            "let a = A()",
            "await a.f()"
        ));
        // The main actor, input.
        // The main actor's code, and marks this pass doesn't follow.
        let main = "@MainActor func f() -> Int { return 1 }\n@MainActor class M { func g() -> Int { return 1 } }\n\
                    class N: M {}";
        assert!(!moves(main, "", "await f()"));
        assert!(!moves(main, "", "await M().g()"));
        assert!(!moves(main, "", "await Task { @MainActor in 1 }.value"));
        assert!(!moves("struct S { @MainActor var n: Int { return 1 } }", "", "1"));
        assert!(!moves("", "", "readLine()?.count ?? 0"));
        // A mutex shares only values that are Sendable.
        let mutex = "import Synchronization\nfinal class C { var n = 1 }";
        assert!(!moves(&format!("{mutex}\nlet m = Mutex(C())"), "", "m.withLock { $0.n += 1\nreturn $0.n }"));
    }
}
