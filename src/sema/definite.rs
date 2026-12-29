//! Definite initialization.
//!
//! Runs over type-checked bodies (whose variables have unique names). A
//! local `let x: T` or `var x: T` declared without a value must be assigned
//! on every path before it is read, passed `inout` or captured by a
//! closure, and a `let` may be assigned only once.
//!
//! The analysis follows control flow: `if`/`switch` branches join (a
//! variable is initialized after the statement only if every branch that
//! falls through initializes it), paths that `return`, `throw`, `break`,
//! `continue` or call `fatalError` don't constrain the join, loop bodies may
//! run zero times (`repeat` bodies at least once), and a `let` assigned in a
//! loop body that can run again is initialized twice.

use super::moves::for_each_child;
use super::parallel::{Part, stmt_parts};
use super::*;

/// What is known at one program point about the tracked variables.
#[derive(Clone, PartialEq, Default)]
struct St {
    /// Initialized on every path.
    def: HashSet<String>,
    /// Initialized on some path.
    maybe: HashSet<String>,
}

/// `None` when the point is unreachable.
type Flow = Option<St>;

fn join(a: Flow, b: Flow) -> Flow {
    match (a, b) {
        (None, x) | (x, None) => x,
        (Some(a), Some(b)) => Some(St {
            def: a.def.intersection(&b.def).cloned().collect(),
            maybe: a.maybe.union(&b.maybe).cloned().collect(),
        }),
    }
}

struct Target {
    label: Option<String>,
    is_loop: bool,
    /// An unlabeled `break` leaves this statement (loops and `switch`).
    unlabeled: bool,
    breaks: Flow,
    continues: Flow,
    /// How many `defer`s are outside.
    defers: usize,
}

struct Di<'a> {
    sigs: &'a HashMap<String, FuncSig>,
    /// Variables declared without a value, by unique name: mutable?
    tracked: HashMap<String, bool>,
    /// `let` constants of enclosing functions declared without a value: a
    /// closure may not assign them.
    frozen: HashSet<String>,
    targets: Vec<Target>,
    /// For each enclosing `do` with `catch` clauses: the states where an
    /// error can be thrown.
    throws: Vec<(Flow, usize)>,
    /// The `defer` statements to run when the blocks they are in end.
    defers: Vec<Block>,
    /// The functions and methods still to reach in the top-level code (the
    /// first one last), with the globals without a value that they mention.
    functions: Vec<(Span, Vec<String>)>,
    /// The globals declared without a value, in the top-level code.
    late: HashSet<String>,
}

pub(super) fn check(program: &Program, sigs: &HashMap<String, FuncSig>) -> Result<()> {
    let mut top = Vec::new();
    let mut late = HashSet::new();
    let mut frozen = HashSet::new();
    for item in &program.items {
        if let Item::Stmt(s) = item {
            if let StmtKind::VarDecl { name, init: None, mutable, .. } = &s.kind {
                late.insert(name.clone());
                if !mutable {
                    frozen.insert(name.clone());
                }
            }
            top.push(s.clone());
        }
    }
    for item in &program.items {
        match item {
            Item::Func(f) => body(&f.body, &frozen, sigs)?,
            Item::Struct(StructDecl { methods, .. })
            | Item::Enum(EnumDecl { methods, .. })
            | Item::Extension(ExtensionDecl { methods, .. }) => {
                for f in methods {
                    body(&f.body, &frozen, sigs)?;
                }
            }
            _ => {}
        }
    }
    let mut di = Di { functions: users(program, &late), late, ..Di::new(&HashSet::new(), sigs) };
    let mut st = Some(St::default());
    let outside = di.defers.len();
    for s in &top {
        di.reach(s.span.start, &st)?;
        di.stmt(s, &mut st, None)?;
    }
    di.reach(usize::MAX, &st)?;
    di.leave(outside, &mut st)
}

/// Calls `f` on the variables that `b` mentions.
fn mentions(b: &mut Block, f: &mut dyn FnMut(&str)) {
    fn expr(e: &mut Expr, f: &mut dyn FnMut(&str)) {
        match &mut e.kind {
            ExprKind::Name(n) => f(n),
            ExprKind::Closure(c) => mentions(&mut c.body, f),
            _ => {}
        }
        for_each_child(e, &mut |c| expr(c, f));
    }
    for s in &mut b.stmts {
        stmt_parts(s, &mut |part| match part {
            Part::Value(e) | Part::Target(e) => expr(e, f),
            Part::Func(d) => mentions(&mut d.body, f),
        });
    }
}

/// The functions of `program` that mention a global `top` declares without a
/// value (`late`).
fn users(program: &Program, late: &HashSet<String>) -> Vec<(Span, Vec<String>)> {
    let mut all = Vec::new();
    if late.is_empty() {
        return all;
    }
    for item in &program.items {
        let functions = match item {
            Item::Func(f) => std::slice::from_ref(f),
            Item::Struct(StructDecl { methods, .. })
            | Item::Enum(EnumDecl { methods, .. })
            | Item::Extension(ExtensionDecl { methods, .. }) => methods,
            _ => continue,
        };
        for f in functions {
            let mut names = Vec::new();
            mentions(&mut f.body.clone(), &mut |n| {
                if late.contains(n) {
                    names.push(n.to_string());
                }
            });
            if !names.is_empty() {
                all.push((f.name_span, names));
            }
        }
    }
    all.sort_by_key(|(at, _)| std::cmp::Reverse(at.start));
    all
}

fn body(b: &Block, frozen: &HashSet<String>, sigs: &HashMap<String, FuncSig>) -> Result<()> {
    Di::new(frozen, sigs).block(b, &mut Some(St::default()))
}

fn what(mutable: bool) -> &'static str {
    if mutable { "variable" } else { "constant" }
}

fn is_true(conds: &[Cond]) -> bool {
    matches!(conds, [Cond::Expr(Expr { kind: ExprKind::Bool(true), .. })])
}

impl<'a> Di<'a> {
    fn new(frozen: &HashSet<String>, sigs: &'a HashMap<String, FuncSig>) -> Self {
        Di {
            sigs,
            tracked: HashMap::new(),
            frozen: frozen.clone(),
            targets: Vec::new(),
            throws: Vec::new(),
            defers: Vec::new(),
            functions: Vec::new(),
            late: HashSet::new(),
        }
    }

    /// The top-level code is at `place`: the globals that the functions
    /// before it mention must have a value, if they are declared already.
    fn reach(&mut self, place: usize, st: &Flow) -> Result<()> {
        while let Some((at, names)) = self.functions.pop_if(|(at, _)| at.start < place) {
            for n in &names {
                self.uninit(n, at, st, "used by function definition")?;
            }
        }
        Ok(())
    }

    fn block(&mut self, b: &Block, st: &mut Flow) -> Result<()> {
        let outside = self.defers.len();
        for s in &b.stmts {
            self.stmt(s, st, None)?;
        }
        self.leave(outside, st)?;
        self.defers.truncate(outside);
        Ok(())
    }

    /// Runs the `defer` statements after the first `outside` ones, the last
    /// one first.
    fn leave(&mut self, outside: usize, st: &mut Flow) -> Result<()> {
        let all = self.defers.clone();
        for i in (outside..all.len()).rev() {
            self.defers.truncate(i);
            self.block(&all[i], st)?;
        }
        self.defers = all;
        Ok(())
    }

    /// Runs `f` with a break target pushed; returns its breaks and continues.
    fn target<T>(
        &mut self,
        label: Option<&str>,
        is_loop: bool,
        unlabeled: bool,
        f: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<(T, Flow, Flow)> {
        self.targets.push(Target {
            label: label.map(str::to_string),
            is_loop,
            unlabeled,
            breaks: None,
            continues: None,
            defers: self.defers.len(),
        });
        let r = f(self);
        let t = self.targets.pop().unwrap();
        Ok((r?, t.breaks, t.continues))
    }

    /// One pass over a loop body entered with `entry`: the state flowing
    /// back to the loop head, and the state after `break`s.
    fn loop_body(&mut self, label: Option<&str>, b: &Block, entry: Flow) -> Result<(Flow, Flow)> {
        let (end, breaks, continues) = self.target(label, true, true, |di| {
            let mut s = entry;
            di.block(b, &mut s)?;
            Ok(s)
        })?;
        Ok((join(end, continues), breaks))
    }

    /// A loop whose head is reached on entry and after each iteration;
    /// `exits` says if control may leave at the head (a condition that can
    /// be false).
    fn head_loop(
        &mut self,
        label: Option<&str>,
        b: &Block,
        st: &mut Flow,
        exits: bool,
        mut at_head: impl FnMut(&mut Self, &mut Flow) -> Result<()>,
    ) -> Result<()> {
        let mut head = st.clone();
        loop {
            let mut s = head.clone();
            at_head(self, &mut s)?;
            let (back, breaks) = self.loop_body(label, b, s.clone())?;
            let next = join(head.clone(), back);
            if next == head {
                *st = join(if exits { s } else { None }, breaks);
                return Ok(());
            }
            head = next;
        }
    }

    fn stmt(&mut self, s: &Stmt, st: &mut Flow, label: Option<&str>) -> Result<()> {
        if st.is_none() {
            return Ok(());
        }
        match &s.kind {
            StmtKind::VarDecl { mutable, name, init, .. } => match init {
                Some(e) => self.expr(e, st)?,
                None => {
                    if !name.starts_with('$') {
                        self.tracked.insert(name.clone(), *mutable);
                        if let Some(s) = st {
                            s.def.remove(name);
                            s.maybe.remove(name);
                        }
                    }
                }
            },
            StmtKind::TupleDecl { init, .. } => self.expr(init, st)?,
            StmtKind::Assign { target, op, value } => {
                self.expr(value, st)?;
                match (&target.kind, op) {
                    (ExprKind::Name(n), AssignOp::Assign) if self.tracked.contains_key(n) => {
                        let s = st.as_mut().unwrap();
                        if !self.tracked[n] && s.maybe.contains(n) {
                            return Err(Diagnostic::error(
                                target.span,
                                format!("immutable value '{}' may only be initialized once", source_name(n)),
                            ));
                        }
                        s.def.insert(n.clone());
                        s.maybe.insert(n.clone());
                    }
                    (ExprKind::Name(n), AssignOp::Assign) if self.frozen.contains(n) => {
                        return Err(Diagnostic::error(
                            target.span,
                            format!("cannot assign to value: '{}' is a 'let' constant", source_name(n)),
                        ));
                    }
                    (ExprKind::Name(n), AssignOp::Compound(_)) => {
                        self.uninit(n, target.span, st, "passed by reference")?
                    }
                    _ => self.expr(target, st)?,
                }
            }
            StmtKind::Expr(e) => {
                self.expr(e, st)?;
                if is_fatal_call(e) {
                    *st = None;
                }
            }
            StmtKind::If { conds, then, els } => {
                self.conds(conds, st)?;
                let entry = st.clone();
                let ((t, e), breaks, _) = self.target(label, false, false, |di| {
                    let mut t = entry.clone();
                    di.block(then, &mut t)?;
                    let mut e = entry.clone();
                    if let Some(els) = els {
                        di.block(els, &mut e)?;
                    }
                    Ok((t, e))
                })?;
                *st = join(join(t, e), breaks);
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds, st)?;
                self.block(els, &mut st.clone())?;
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject, st)?;
                let entry = st.clone();
                let (ends, breaks, _) = self.target(label, false, true, |di| {
                    let mut ends = None;
                    for c in cases {
                        let mut s = entry.clone();
                        for p in &c.patterns {
                            di.pattern(p, &mut s)?;
                        }
                        if let Some(g) = &c.guard {
                            di.expr(g, &mut s)?;
                        }
                        di.block(&c.body, &mut s)?;
                        ends = join(ends, s);
                    }
                    Ok(ends)
                })?;
                *st = join(ends, breaks);
            }
            StmtKind::While { conds, body } => {
                self.head_loop(label, body, st, !is_true(conds), |di, s| di.conds(conds, s))?;
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo, st)?;
                self.expr(hi, st)?;
                self.head_loop(label, body, st, true, |_, _| Ok(()))?;
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.expr(seq, st)?;
                self.head_loop(label, body, st, true, |_, _| Ok(()))?;
            }
            StmtKind::RepeatWhile { body, cond } => {
                let mut head = st.clone();
                loop {
                    let (mut back, breaks) = self.loop_body(label, body, head.clone())?;
                    self.expr(cond, &mut back)?;
                    let next = join(head.clone(), back.clone());
                    if next == head {
                        *st = join(back, breaks);
                        break;
                    }
                    head = next;
                }
            }
            StmtKind::Return(e) => {
                if let Some(e) = e {
                    self.expr(e, st)?;
                }
                self.leave(0, st)?;
                *st = None;
            }
            StmtKind::Throw(e) => {
                self.expr(e, st)?;
                self.leave(self.throws.last().map_or(0, |t| t.1), st)?;
                self.thrown(st);
                *st = None;
            }
            StmtKind::Break(l) => {
                let i = self.targets.iter().rposition(|t| match l {
                    Some(l) => t.label.as_deref() == Some(l.as_str()),
                    None => t.unlabeled,
                });
                if let Some(i) = i {
                    self.leave(self.targets[i].defers, st)?;
                    let flow = st.take();
                    let t = &mut self.targets[i];
                    t.breaks = join(t.breaks.take(), flow);
                }
            }
            StmtKind::Continue(l) => {
                let i = self.targets.iter().rposition(|t| {
                    t.is_loop
                        && match l {
                            Some(l) => t.label.as_deref() == Some(l.as_str()),
                            None => true,
                        }
                });
                if let Some(i) = i {
                    self.leave(self.targets[i].defers, st)?;
                    let flow = st.take();
                    let t = &mut self.targets[i];
                    t.continues = join(t.continues.take(), flow);
                }
            }
            StmtKind::Block(b) => {
                let entry = st.clone();
                let (end, breaks, _) = self.target(label, false, false, |di| {
                    let mut s = entry;
                    di.block(b, &mut s)?;
                    Ok(s)
                })?;
                *st = join(end, breaks);
            }
            StmtKind::Defer(b) => self.defers.push(b.clone()),
            StmtKind::DoCatch { body, catches, .. } => {
                let entry = st.clone();
                let catch_all = catches.iter().any(|c| c.ty.is_none() && c.pattern.is_none() && c.guard.is_none());
                let (end, breaks, _) = self.target(label, false, false, |di| {
                    di.throws.push((None, di.defers.len()));
                    let mut end = entry;
                    let r = di.block(body, &mut end);
                    let caught = di.throws.pop().unwrap().0;
                    r?;
                    if !catch_all {
                        di.thrown(&caught);
                    }
                    for c in catches {
                        let mut s = caught.clone();
                        if let Some(g) = &c.guard {
                            di.expr(g, &mut s)?;
                        }
                        di.block(&c.body, &mut s)?;
                        end = join(end, s);
                    }
                    Ok(end)
                })?;
                *st = join(end, breaks);
            }
            StmtKind::LocalFunc(f) => body(&f.body, &self.outer_constants(), self.sigs)?,
            StmtKind::Labeled { label, body } => self.stmt(body, st, Some(label))?,
        }
        Ok(())
    }

    /// Whether `symbol` is a local function that uses variables around it.
    fn captures(&self, symbol: &str) -> bool {
        self.sigs.get(symbol).is_some_and(|s| !s.captures.is_empty())
    }

    /// The constants that closures and local functions here may not assign.
    fn outer_constants(&self) -> HashSet<String> {
        let mut frozen = self.frozen.clone();
        frozen.extend(self.tracked.iter().filter(|(_, m)| !**m).map(|(n, _)| n.clone()));
        frozen
    }

    /// An error may be thrown in state `st`.
    fn thrown(&mut self, st: &Flow) {
        if let Some(t) = self.throws.last_mut() {
            t.0 = join(t.0.take(), st.clone());
        }
    }

    fn conds(&mut self, conds: &[Cond], st: &mut Flow) -> Result<()> {
        for c in conds {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } => self.expr(e, st)?,
                Cond::Case { pattern, value } => {
                    self.expr(value, st)?;
                    self.pattern(pattern, st)?;
                }
            }
        }
        Ok(())
    }

    fn pattern(&mut self, p: &Pattern, st: &mut Flow) -> Result<()> {
        match &p.kind {
            PatternKind::Expr(e) => self.expr(e, st),
            PatternKind::Range { lo, hi, .. } => {
                self.expr(lo, st)?;
                self.expr(hi, st)
            }
            PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().try_for_each(|(_, p)| self.pattern(p, st)),
            PatternKind::OptionalSome(p) | PatternKind::Cast(p, ..) => self.pattern(p, st),
            PatternKind::Tuple(ps) => ps.iter().try_for_each(|p| self.pattern(p, st)),
            PatternKind::Wildcard | PatternKind::Bind { .. } | PatternKind::OptionalNone => Ok(()),
        }
    }

    fn uninit(&self, n: &str, span: Span, st: &Flow, verb: &str) -> Result<()> {
        if let (Some(&m), Some(s)) = (self.tracked.get(n), st)
            && !s.def.contains(n)
        {
            return Err(Diagnostic::error(
                span,
                format!("{} '{}' {verb} before being initialized", what(m), source_name(n)),
            ));
        }
        Ok(())
    }

    fn expr(&mut self, e: &Expr, st: &mut Flow) -> Result<()> {
        if st.is_none() {
            return Ok(());
        }
        match &e.kind {
            ExprKind::Name(n) => self.uninit(n, e.span, st, "used"),
            ExprKind::InOut(x) => match &x.kind {
                ExprKind::Name(n) => self.uninit(n, x.span, st, "passed by reference"),
                _ => self.expr(x, st),
            },
            ExprKind::Try(_, x) => {
                self.expr(x, st)?;
                self.thrown(st);
                Ok(())
            }
            ExprKind::Closure(c) => {
                for cap in &c.captures {
                    self.uninit(&cap.name, e.span, st, "captured by a closure")?;
                }
                if !self.late.is_empty() {
                    let mut used = Vec::new();
                    mentions(&mut c.body.clone(), &mut |n| used.push(n.to_string()));
                    for n in used.iter().filter(|n| self.late.contains(*n)) {
                        self.uninit(n, e.span, st, "captured by a closure")?;
                    }
                }
                body(&c.body, &self.outer_constants(), self.sigs)
            }
            ExprKind::Call { target: CallTarget::Func(f), .. } if self.captures(f) => {
                children(e).into_iter().try_for_each(|c| self.expr(c, st))?;
                for cap in &self.sigs[f].captures {
                    self.uninit(&cap.name, e.span, st, "captured by a local function")?;
                }
                Ok(())
            }
            _ => children(e).into_iter().try_for_each(|c| self.expr(c, st)),
        }
    }
}

/// The direct subexpressions of `e`.
pub(crate) fn children(e: &Expr) -> Vec<&Expr> {
    match &e.kind {
        ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Bool(_)
        | ExprKind::Name(_)
        | ExprKind::ImplicitMember(..)
        | ExprKind::EnumLit(..)
        | ExprKind::SelfRef
        | ExprKind::Nil
        | ExprKind::FuncRef(_)
        | ExprKind::TypeExpr(_)
        | ExprKind::Closure(_) => vec![],
        ExprKind::Str(parts) => parts
            .iter()
            .filter_map(|p| match p {
                InterpPart::Expr(x) => Some(x),
                _ => None,
            })
            .collect(),
        ExprKind::Unary(_, a)
        | ExprKind::Member(a, _, _)
        | ExprKind::Consume(a)
        | ExprKind::Try(_, a)
        | ExprKind::Await(a)
        | ExprKind::Checked(a)
        | ExprKind::RawValue(a)
        | ExprKind::ForceUnwrap(a)
        | ExprKind::BindOptional(a)
        | ExprKind::OptionalEval(a)
        | ExprKind::TupleField(a, _)
        | ExprKind::InjectOptional(a)
        | ExprKind::Paren(a)
        | ExprKind::Upcast(a)
        | ExprKind::Access(a, _)
        | ExprKind::Erase(a)
        | ExprKind::InOut(a) => vec![a],
        ExprKind::Cast { value, .. } => vec![value],
        ExprKind::Binary(_, a, b) | ExprKind::Coalesce(a, b) | ExprKind::Subscript(a, b) => vec![a, b],
        ExprKind::Ternary(a, b, c) | ExprKind::DictDefault(a, b, c) => vec![a, b, c],
        ExprKind::Tuple(es) => es.iter().map(|(_, x)| x).collect(),
        ExprKind::ArrayLit(es) => es.iter().collect(),
        ExprKind::DictLit(es) => es.iter().flat_map(|(k, v)| [k, v]).collect(),
        ExprKind::Call { callee, args, .. } => {
            let mut v: Vec<&Expr> = match callee {
                Callee::Method(r, _, _) => vec![r],
                Callee::Value(f) => vec![f],
                _ => vec![],
            };
            v.extend(args.iter().map(|a| &a.value));
            v
        }
    }
}
