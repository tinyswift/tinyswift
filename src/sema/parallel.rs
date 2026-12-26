//! Which tasks may run on another thread.
//!
//! A group's child task runs on any thread if nothing it could do there
//! can be seen half done by the rest of the program:
//!
//! - it captures only `Sendable` values, none of them by reference;
//! - nothing it can call belongs to the main thread: global and static
//!   variables, the program's input and arguments, and (for now) actors,
//!   which count on tasks taking turns, and lazily set `static let`s.
//!
//! Any other child task runs on the thread that started it, taking turns
//! with its other tasks. The library's `addTask` has a hidden parameter
//! that says which it is, and this pass sets it where the closure is in
//! sight. What a class does when it is destroyed, how a value is printed or
//! compared and what a stored property starts as aren't followed to the
//! tasks they run in: if any of those need the main thread, all tasks stay
//! on it.

use super::moves::for_each_child;
use super::*;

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
}

impl Finder<'_> {
    fn is_actor(&self, t: Type) -> bool {
        matches!(t, Type::Class(id) if self.cx.struct_info(id).is_actor)
    }

    fn expr(&self, e: &mut Expr, facts: &mut Facts) {
        let ty = e.ty;
        match &mut e.kind {
            ExprKind::Name(n) => {
                facts.needs_main |= self.variables.contains(n)
                    || (self.constants.contains(n) && !self.cx.is_sendable(ty, &mut Vec::new()));
            }
            ExprKind::FuncRef(s) => {
                facts.calls.insert(s.clone());
            }
            // A closure kept in an object may come from anywhere.
            ExprKind::Member(base, ..) => {
                let f = ty.optional_inner().unwrap_or(ty);
                facts.needs_main |=
                    self.is_actor(base.ty) || (matches!(f, Type::Func(_)) && matches!(base.ty, Type::Class(_)));
            }
            ExprKind::Closure(c) => self.block(&mut c.body, facts),
            ExprKind::Call { callee, target, .. } => match target {
                CallTarget::Func(s) | CallTarget::Super(s) => {
                    facts.calls.insert(s.clone());
                }
                CallTarget::Method { symbol, .. } => {
                    facts.calls.insert(symbol.clone());
                    facts.calls.extend(self.overrides.get(symbol).into_iter().flatten().map(|o| o.1.clone()));
                }
                CallTarget::Builtin(b) => {
                    facts.needs_main |= matches!(b.as_str(), "readLine" | "__tsReadLine" | "__tsArg" | "__tsArgCount");
                }
                CallTarget::Witness(slot) => {
                    let Callee::Method(r, ..) = callee else { return facts.needs_main = true };
                    let Type::Existential(p) = r.ty else { return facts.needs_main = true };
                    for (_, w) in self.cx.witnesses.iter().filter(|(k, _)| k.1 == p) {
                        if let Some(existentials::Witness::Method(s)) = w.get(*slot) {
                            facts.calls.insert(s.clone());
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
        for_each_expr(b, &mut |e| self.expr(e, facts));
    }

    /// Whether closure `c` may be handed to another thread.
    fn can_move(&self, c: &mut Closure, main: &HashSet<String>) -> bool {
        if c.captures.iter().any(|v| v.boxed || !self.cx.is_sendable(v.ty, &mut Vec::new())) {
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

/// Calls `f` on every outermost expression in `b`.
fn for_each_expr(b: &mut Block, f: &mut dyn FnMut(&mut Expr)) {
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
        PatternKind::OptionalSome(p) => pattern_exprs(p, f),
        PatternKind::Tuple(ps) => ps.iter_mut().for_each(|p| pattern_exprs(p, f)),
    }
}

fn stmt_exprs(s: &mut Stmt, f: &mut dyn FnMut(&mut Expr)) {
    match &mut s.kind {
        StmtKind::VarDecl { init, .. } => init.iter_mut().for_each(f),
        StmtKind::Assign { target, value, .. } => {
            f(target);
            f(value);
        }
        StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } => {
            f(e)
        }
        StmtKind::Return(None) | StmtKind::Break(_) | StmtKind::Continue(_) => {}
        StmtKind::If { conds, then, els } => {
            cond_exprs(conds, f);
            for_each_expr(then, f);
            if let Some(b) = els {
                for_each_expr(b, f);
            }
        }
        StmtKind::Guard { conds, els: body } | StmtKind::While { conds, body } => {
            cond_exprs(conds, f);
            for_each_expr(body, f);
        }
        StmtKind::Switch { subject, cases } => {
            f(subject);
            for c in cases {
                c.patterns.iter_mut().for_each(|p| pattern_exprs(p, f));
                c.guard.iter_mut().for_each(&mut *f);
                for_each_expr(&mut c.body, f);
            }
        }
        StmtKind::RepeatWhile { body, cond } => {
            for_each_expr(body, f);
            f(cond);
        }
        StmtKind::ForRange { lo, hi, body, .. } => {
            f(lo);
            f(hi);
            for_each_expr(body, f);
        }
        StmtKind::ForEach { seq, body, .. } => {
            f(seq);
            for_each_expr(body, f);
        }
        StmtKind::Block(b) | StmtKind::Defer(b) => for_each_expr(b, f),
        StmtKind::DoCatch { body, catches, .. } => {
            for_each_expr(body, f);
            for c in catches {
                c.pattern.iter_mut().for_each(|p| pattern_exprs(p, f));
                c.guard.iter_mut().chain(&mut c.cast).for_each(&mut *f);
                for_each_expr(&mut c.body, f);
            }
        }
        StmtKind::LocalFunc(d) => for_each_expr(&mut d.body, f),
        StmtKind::Labeled { body, .. } => stmt_exprs(body, f),
    }
}

fn functions(item: &mut Item) -> &mut [FuncDecl] {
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
    // Code for the main actor isn't told apart yet.
    if cx.co_entry.is_none() || program.main_actor {
        return false;
    }
    let mut constants = HashSet::new();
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
                variables.extend(statics.iter().map(|s| s.unique.clone()));
            }
            _ => {}
        }
    }
    variables.retain(|v| !constants.contains(v));
    let finder = Finder { cx, overrides, constants, variables };

    let mut all: HashMap<String, Facts> = HashMap::new();
    let mut unseen = Facts::default();
    unseen.calls.extend(implicit.iter().cloned());
    for item in &mut program.items {
        if let Item::Struct(s) = item {
            for d in s.fields.iter_mut().filter_map(|f| f.default.as_mut()) {
                finder.expr(d, &mut unseen);
            }
        }
        for f in functions(item) {
            let mut facts = Facts::default();
            finder.block(&mut f.body, &mut facts);
            if f.kind == FuncKind::Deinit {
                unseen.calls.insert(f.symbol.clone());
            } else if cx.all_sigs.get(&f.symbol).and_then(|s| s.owner).is_some_and(|o| cx.struct_info(o.0).is_actor) {
                facts.needs_main = true;
            }
            all.insert(f.symbol.clone(), facts);
        }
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
        assert!(!moves("enum E { static let n = [1] }", "", "E.n.count"));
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
        // Actors, the main actor, input.
        assert!(!moves(
            "actor A { var n = 0\nfunc hit() -> Int { n += 1; return n } }",
            "let a = A()",
            "await a.hit()"
        ));
        assert!(!moves("@MainActor func f() -> Int { return 1 }", "", "1"));
        assert!(!moves("", "", "readLine()?.count ?? 0"));
        assert!(!moves("", "", "Int.random(in: 0..<3)"));
    }
}
