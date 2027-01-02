//! Stored properties in initializers: which are set at each point of the
//! body.
//!
//! An initializer must have set all of them when it ends. While some are
//! missing, `self` is no value yet: if it is given up then, because the
//! initializer throws or replaces it, no `deinit` runs. Types where that can
//! happen have a hidden stored property that is `true` meanwhile and that
//! the `deinit` checks first (`add_flags`, `follow_init`). In a noncopyable type it is an error if
//! only some properties are set then, or if that differs between errors, as
//! in Swift.
//!
//! This looks at bodies before they are checked, as `follow_init` puts in the
//! statements that change the flag.

use super::holds::inner_blocks;
use super::*;
use crate::parser::DISCARDED;

/// Whether the hidden stored property `name` says that there is no value
/// yet (or that `discard self` ended it).
fn is_flag(name: &str) -> bool {
    name.starts_with(DISCARDED)
}

fn member(field: &str, span: Span) -> Expr {
    Expr::new(ExprKind::Member(Box::new(Expr::new(ExprKind::SelfRef, span)), field.into(), span), span)
}

/// Adds the flag `name` to the type `s`.
fn add_flag(s: &mut StructDecl, name: &str) {
    let span = s.methods.iter().find(|m| m.kind == FuncKind::Deinit).map_or(s.name_span, |d| d.span);
    s.fields.push(FieldDecl {
        mutable: true,
        ownership: Ownership::Strong,
        name: name.into(),
        name_span: span,
        ty: Some(TypeRef { kind: TypeRefKind::Name("Bool".into()), span }),
        default: Some(Expr::new(ExprKind::Bool(false), span)),
        span,
    });
}

/// Makes the `deinit` of `s` do nothing if the flag `name` is set.
fn heed_flag(s: &mut StructDecl, name: &str) {
    let Some(deinit) = s.methods.iter_mut().find(|m| m.kind == FuncKind::Deinit) else { return };
    let span = deinit.span;
    let not = Expr::new(ExprKind::Unary(UnOp::Not, Box::new(member(name, span))), span);
    let then = Block { stmts: std::mem::take(&mut deinit.body.stmts) };
    let kind = StmtKind::If { conds: vec![Cond::Expr(not)], then, els: None };
    deinit.body.stmts = vec![Stmt { kind, span }];
}

fn can_fail(s: &StructDecl) -> bool {
    s.methods.iter().any(|m| m.kind == FuncKind::Init && m.throws.is_some())
        || s.conforms.iter().any(|(p, _)| p == "Decodable" || p == "Codable")
}

/// Gives the types whose initializers can throw, and that have a `deinit`,
/// their flags. A hierarchy of classes has one, in the root class: a class
/// sets its own properties before it calls `super.init`, so all are set once
/// those of the root class are.
pub(super) fn add_flags(program: &mut Program) {
    let mut parents: HashMap<String, Option<String>> = HashMap::new();
    for item in &program.items {
        if let Item::Struct(s) = item
            && s.is_class
        {
            parents.insert(s.name.clone(), s.superclass.as_ref().map(|c| c.0.clone()));
        }
    }
    let root = |name: &str| {
        let mut seen = vec![name];
        while let Some(Some(up)) = parents.get(*seen.last().expect("not empty"))
            && !seen.contains(&up.as_str())
            && parents.contains_key(up)
        {
            seen.push(up);
        }
        seen.pop().expect("not empty").to_string()
    };
    // The root classes of what can fail, and of what has a `deinit`.
    let mut failing: HashSet<String> = HashSet::new();
    let mut ending: HashSet<String> = HashSet::new();
    for item in &program.items {
        let Item::Struct(s) = item else { continue };
        if s.is_class && can_fail(s) {
            failing.insert(root(&s.name));
        }
        if s.is_class && s.methods.iter().any(|m| m.kind == FuncKind::Deinit) {
            ending.insert(root(&s.name));
        }
    }
    for item in &mut program.items {
        let Item::Struct(s) = item else { continue };
        if s.is_class {
            let top = root(&s.name);
            if failing.contains(&top) && ending.contains(&top) {
                let name = format!("{DISCARDED} {top}");
                heed_flag(s, &name);
                if s.name == top {
                    add_flag(s, &name);
                }
            }
        } else if s.noncopyable
            && can_fail(s)
            && s.methods.iter().any(|m| m.kind == FuncKind::Deinit)
            && !s.fields.iter().any(|f| f.name == DISCARDED)
        {
            heed_flag(s, DISCARDED);
            add_flag(s, DISCARDED);
        }
    }
}

/// `e` without `try` and parentheses.
fn plain(mut e: &Expr) -> &Expr {
    while let ExprKind::Try(TryKind::Plain | TryKind::Forced, inner)
    | ExprKind::Await(inner)
    | ExprKind::Paren(inner)
    | ExprKind::ForceUnwrap(inner) = &e.kind
    {
        e = inner;
    }
    e
}

const NOT_RAW: &str =
    "a non-failable initializer cannot delegate to failable initializer 'init(rawValue:)' written with 'init?'";

/// Whether `s` is `self.init(...)` (`of` is "self") or `super.init(...)`.
fn calls_init(s: &Stmt, of: &str) -> bool {
    matches!(&s.kind, StmtKind::Expr(e) if is_init_call(e, of))
}

pub(super) fn is_init_call(e: &Expr, of: &str) -> bool {
    matches!(&plain(e).kind, ExprKind::Call { callee: Callee::Method(r, n, _), .. } if n == "init" && match &r.kind {
        ExprKind::SelfRef => of == "self",
        ExprKind::Name(n) => of == n,
        _ => false,
    })
}

/// `self.init(...)`, before it is checked.
pub(super) fn is_self_init(s: &Stmt) -> bool {
    calls_init(s, "self")
}

pub(super) fn is_self_init_call(e: &Expr) -> bool {
    is_init_call(e, "self")
}

/// Which stored properties are set at one point.
#[derive(Clone, PartialEq)]
struct Set {
    /// On every way there.
    all: Vec<String>,
    /// Whether one is on some way there.
    some: bool,
    /// Whether `super.init`, or the other initializer that this one calls,
    /// has returned on every way there (also when there is none to call).
    called: bool,
}

/// `None` when the point is unreachable.
type Flow = Option<Set>;

fn join(a: Flow, b: Flow) -> Flow {
    match (a, b) {
        (None, x) | (x, None) => x,
        (Some(a), Some(b)) => {
            let all = a.all.into_iter().filter(|f| b.all.contains(f)).collect();
            Some(Set { all, some: a.some || b.some, called: a.called && b.called })
        }
    }
}

/// Why `self` is no value yet when a statement starts.
#[derive(Clone)]
pub(super) struct Unset {
    /// The stored properties that may not have a value.
    pub fields: Vec<String>,
    /// The call that has to come first: "super.init" or "self.init".
    pub call: Option<&'static str>,
}

/// `Unset` for the statements of an initializer, by their places. `None`
/// for those that may use `self` freely.
pub(super) type UnsetAt = HashMap<Span, Option<Unset>>;

struct Target {
    /// How many `defer`s were waiting outside it.
    defers: usize,
    label: Option<String>,
    is_loop: bool,
    /// An unlabeled `break` leaves this statement (loops and `switch`).
    unlabeled: bool,
    breaks: Flow,
    continues: Flow,
}

struct Walk<'a> {
    /// The properties that the initializer must set.
    fields: &'a [String],
    /// Whether `self` may not be given up with only some of them set, when
    /// the initializer throws or replaces it.
    strict: [bool; 2],
    targets: Vec<Target>,
    /// For each enclosing `do` with `catch` clauses: the state where an
    /// error can be thrown.
    throws: Vec<Flow>,
    /// Whether `self` was complete where an error left the initializer.
    left: Option<bool>,
    /// The state where the initializer ends.
    end: Flow,
    /// The statements after which `self` is a value, by address.
    completes: HashSet<usize>,
    replaces: bool,
    /// Whether `super.init` must return first.
    subclass: bool,
    /// The address of a `super.init()` that is not in the source.
    implicit: Option<usize>,
    delegates: bool,
    /// `self` is an object of a class, which stays the same one.
    object: bool,
    /// The states in which statements start.
    before: HashMap<Span, Flow>,
    /// The `defer` blocks that have yet to run.
    defers: Vec<&'a Block>,
    /// How many of `defers` there were outside each `do` of `throws`.
    kept: Vec<usize>,
}

impl Checker {
    /// Follows the unchecked initializer `f` and puts in the statements that
    /// keep the flags right. Returns the properties it may leave unset.
    /// `implicit` is whether its last statement is a `super.init()` that is
    /// not in the source.
    pub(super) fn follow_init(
        &self,
        f: &mut FuncDecl,
        id: StructId,
        throws: bool,
        implicit: bool,
    ) -> Result<(Vec<String>, UnsetAt)> {
        let info = self.struct_info(id);
        let delegates = self.delegates_in(f);
        let own = &info.fields[info.own_start..];
        // An enum has none, but must become one of its cases.
        let fields: Vec<String> = match info.is_enum {
            true => vec!["self".into()],
            false => own.iter().filter(|f| !is_flag(&f.name)).map(|f| f.name.clone()).collect(),
        };
        let preset: Vec<String> = own
            .iter()
            .filter(|f| !is_flag(&f.name) && (f.has_default || f.ownership == Ownership::Weak))
            .filter(|_| !delegates)
            .map(|f| f.name.clone())
            .collect();
        let ends = info.noncopyable && self.methods.keys().any(|(s, k, _)| *s == id && k == "~deinit");
        let subclass = info.superclass.is_some();
        let mut walk = Walk {
            fields: &fields,
            strict: [ends, info.noncopyable && !info.is_enum],
            targets: Vec::new(),
            throws: Vec::new(),
            left: None,
            end: None,
            completes: HashSet::new(),
            replaces: false,
            subclass,
            implicit: f.body.stmts.last().filter(|_| implicit).map(address),
            delegates,
            object: info.is_class && !info.noncopyable,
            before: HashMap::new(),
            defers: Vec::new(),
            kept: Vec::new(),
        };
        let start = Set { some: !preset.is_empty(), all: preset, called: !subclass && !delegates };
        let complete = !subclass && start.all.len() == fields.len() && !delegates;
        let mut state = Some(start);
        let at = f.name_span;
        walk.block(&f.body, &mut state).map_err(|e| e.unwrap_or_else(|| Diagnostic::error(
            at,
            "conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path",
        )))?;
        let end = join(walk.end.take(), state);
        if walk.object && end.as_ref().is_some_and(|end| !end.called) {
            let call = if delegates { "self.init" } else { "super.init" };
            let text = format!("'{call}' isn't called on all paths before returning from initializer");
            return Err(Diagnostic::error(f.name_span, text));
        }
        let missing = match end {
            Some(end) => fields.iter().filter(|f| !end.all.contains(f)).cloned().collect(),
            None => Vec::new(),
        };
        let before = std::mem::take(&mut walk.before);
        let unset = before.into_iter().map(|(at, st)| (at, st.and_then(|st| walk.unset(&st)))).collect();
        let flags: Vec<String> = info.fields.iter().filter(|f| is_flag(&f.name)).map(|f| f.name.clone()).collect();
        if !flags.is_empty() && (throws || walk.replaces) {
            let completes = std::mem::take(&mut walk.completes);
            put_flags(&mut f.body, &completes, &flags);
            let first = set_flags(&flags, !complete, f.name_span);
            f.body.stmts.splice(0..0, first);
        }
        Ok((missing, unset))
    }
}

impl Checker {
    /// Whether an initializer may assign `e` before `self` has a value: a
    /// stored property that it has to set, or `self`.
    pub(super) fn may_set(&self, e: &Expr) -> bool {
        let field = match &e.kind {
            ExprKind::SelfRef => return true,
            ExprKind::Paren(e) => return self.may_set(e),
            ExprKind::Member(b, f, _) if matches!(b.kind, ExprKind::SelfRef) => match is_flag(f) {
                true => return true,
                false => f,
            },
            ExprKind::Name(n) if matches!(self.lookup(n), Some(Resolved::SelfField)) => n,
            _ => return false,
        };
        // Swift checks a `defer` block like a function of its own.
        let delegates = self.unset.as_ref().is_some_and(|u| u.call == Some("self.init"));
        self.is_own(field) && !delegates && !self.in_defer && self.closures.is_empty()
    }

    /// Whether the type being checked declares the stored property `name`
    /// itself.
    pub(super) fn is_own(&self, name: &str) -> bool {
        self.own_field(name).is_some()
    }

    fn own_field(&self, name: &str) -> Option<&FieldInfo> {
        let info = self.struct_info(self.self_ctx?.0);
        info.fields[info.own_start..].iter().find(|f| f.name == name)
    }

    /// Rejects a use of `self` before it has a value: `how` is what it is
    /// used in, and its name.
    pub(super) fn check_self_set(&self, how: Option<(&str, &str)>, span: Span) -> Result<()> {
        let Some(unset) = &self.unset else { return Ok(()) };
        let notes = |mut d: Diagnostic| {
            for f in unset.fields.iter().filter(|f| *f != "self") {
                d = d.with_note(format!("'self.{f}' not initialized"));
            }
            d
        };
        if !self.closures.is_empty() {
            return Err(notes(Diagnostic::error(
                span,
                "'self' captured by a closure before all members were initialized",
            )));
        }
        if unset.call == Some("self.init") {
            return Err(Diagnostic::error(span, "'self' used before 'self.init' call or assignment to 'self'"));
        }
        if let Some((_, name)) = how
            && let Some(field) = self.own_field(name)
        {
            if !unset.fields.iter().any(|f| f == name) {
                return Ok(());
            }
            let what = if field.mutable { "variable" } else { "constant" };
            return Err(Diagnostic::error(span, format!("{what} 'self.{name}' used before being initialized")));
        }
        let class = self.self_ctx.is_some_and(|(id, _)| self.struct_info(id).is_class);
        let used = match how {
            Some((how, name)) if class => format!("'self' used in {how} '{name}'"),
            _ => "'self' used".into(),
        };
        Err(match unset.call {
            Some(call) => Diagnostic::error(span, format!("{used} before '{call}' call")),
            None => notes(Diagnostic::error(span, format!("{used} before all stored properties are initialized"))),
        })
    }
}

fn set_flags(flags: &[String], value: bool, span: Span) -> Vec<Stmt> {
    let set = |f: &String| Stmt {
        kind: StmtKind::Assign {
            target: member(f, span),
            op: AssignOp::Assign,
            value: Expr::new(ExprKind::Bool(value), span),
        },
        span,
    };
    flags.iter().map(set).collect()
}

/// Clears the flags after the statements at the addresses `after`.
fn put_flags(b: &mut Block, after: &HashSet<usize>, flags: &[String]) {
    let found: Vec<usize> = (0..b.stmts.len()).filter(|i| after.contains(&address(&b.stmts[*i]))).collect();
    for s in &mut b.stmts {
        inner_blocks(s, &mut |b| put_flags(b, after, flags));
    }
    for i in found.into_iter().rev() {
        let span = b.stmts[i].span;
        b.stmts.splice(i + 1..i + 1, set_flags(flags, false, span));
    }
}

fn address(s: &Stmt) -> usize {
    std::ptr::from_ref(s) as usize
}

/// `Err(None)` for `self` given up with only some properties set.
type Res = std::result::Result<(), Option<Diagnostic>>;

impl<'a> Walk<'a> {
    fn is_complete(&self, st: &Set) -> bool {
        st.all.len() == self.fields.len()
    }

    /// Why `self` is no value in state `st`.
    fn unset(&self, st: &Set) -> Option<Unset> {
        let fields: Vec<String> = self.fields.iter().filter(|f| !st.all.contains(f)).cloned().collect();
        let call = (!st.called).then_some(if self.delegates { "self.init" } else { "super.init" });
        (call.is_some() || !fields.is_empty()).then_some(Unset { fields, call })
    }

    /// Notes that what is at `at` runs in state `st`, perhaps not only.
    fn starts(&mut self, at: Span, st: &Flow) {
        let known = self.before.remove(&at).flatten();
        self.before.insert(at, join(known, st.clone()));
    }

    /// The state after leaving all but the first `kept` of the `defer`
    /// blocks that wait.
    fn leave(&mut self, kept: usize, st: &Flow) -> std::result::Result<Flow, Option<Diagnostic>> {
        let mut st = st.clone();
        let waiting = self.defers.clone();
        while self.defers.len() > kept && st.is_some() {
            let b = self.defers.pop().expect("more than `kept`");
            self.block(b, &mut st)?;
        }
        self.defers = waiting;
        Ok(st)
    }

    /// `self` is given up here.
    fn give_up(&self, st: &Flow, strict: bool) -> Res {
        match st {
            Some(s) if strict && s.some && !self.is_complete(s) => Err(None),
            _ => Ok(()),
        }
    }

    fn block(&mut self, b: &'a Block, st: &mut Flow) -> Res {
        let outside = self.defers.len();
        b.stmts.iter().try_for_each(|s| self.stmt(s, st, None))?;
        *st = self.leave(outside, st)?;
        self.defers.truncate(outside);
        Ok(())
    }

    /// Runs `f` with a break target pushed; returns its breaks and continues.
    fn target(
        &mut self,
        label: Option<&str>,
        is_loop: bool,
        unlabeled: bool,
        f: impl FnOnce(&mut Self) -> Res,
    ) -> std::result::Result<(Flow, Flow), Option<Diagnostic>> {
        let label = label.map(str::to_string);
        let defers = self.defers.len();
        self.targets.push(Target { label, is_loop, unlabeled, breaks: None, continues: None, defers });
        let r = f(self);
        let t = self.targets.pop().expect("pushed above");
        r.map(|()| (t.breaks, t.continues))
    }

    /// A loop that checks `head` before each time, or `tail` after it.
    fn repeated(
        &mut self,
        label: Option<&str>,
        b: &'a Block,
        st: &mut Flow,
        exits: bool,
        head: &[Cond],
        tail: Option<&Expr>,
    ) -> Res {
        let mut entry = st.clone();
        loop {
            let mut state = entry.clone();
            self.conds(head, &state)?;
            let first = state.clone();
            let (breaks, continues) = self.target(label, true, true, |w| w.block(b, &mut state))?;
            let back = join(state, continues);
            if let Some(e) = tail {
                self.starts(e.span, &back);
                self.expr(e, &back)?;
            }
            let next = join(entry.clone(), back.clone());
            if next == entry {
                let left = if tail.is_some() { back } else { first };
                *st = join(if exits { left } else { None }, breaks);
                return Ok(());
            }
            entry = next;
        }
    }

    fn stmt(&mut self, s: &'a Stmt, st: &mut Flow, label: Option<&str>) -> Res {
        let Some(before) = st.clone() else {
            // It never runs.
            self.before.entry(s.span).or_insert(None);
            return Ok(());
        };
        self.starts(s.span, st);
        if calls_init(s, "super") {
            let StmtKind::Expr(e) = &s.kind else { unreachable!() };
            self.expr(e, st)?;
            if before.called {
                return Err(Some(Diagnostic::error(s.span, "'super.init' called multiple times in initializer")));
            }
            if let Some(f) = self.fields.iter().find(|f| !before.all.contains(f)) {
                let call =
                    if self.implicit == Some(address(s)) { "implicitly generated super.init" } else { "super.init" };
                return Err(Some(Diagnostic::error(
                    s.span,
                    format!("property 'self.{f}' not initialized at {call} call"),
                )));
            }
            self.completes.insert(address(s));
            *st = Some(Set { called: true, ..before });
            return Ok(());
        }
        let whole = match &s.kind {
            StmtKind::Assign { target, value, .. } if matches!(target.kind, ExprKind::SelfRef) => Some(value),
            StmtKind::Expr(e) if is_self_init(s) => Some(e),
            _ => None,
        };
        if let Some(value) = whole {
            self.expr(value, st)?;
            if self.object {
                self.completes.insert(address(s));
            } else {
                self.give_up(st, self.strict[1])?;
                self.replaces = true;
            }
            *st = Some(Set { all: self.fields.to_vec(), some: true, called: true });
            return Ok(());
        }
        match &s.kind {
            StmtKind::VarDecl { init, .. } => init.iter().try_for_each(|e| self.expr(e, st))?,
            StmtKind::TupleDecl { init, .. } => self.expr(init, st)?,
            StmtKind::Assign { target, op, value } => {
                self.expr(value, st)?;
                self.expr(target, st)?;
                if *op == AssignOp::Assign {
                    let mut after = before.clone();
                    self.assigned(target, &mut after);
                    if !self.subclass && self.is_complete(&after) && !self.is_complete(&before) {
                        self.completes.insert(address(s));
                    }
                    *st = Some(after);
                }
            }
            StmtKind::Expr(e) => {
                self.expr(e, st)?;
                if matches!(&plain(e).kind, ExprKind::Call { callee: Callee::Name(n, _), .. }
                    if n == "fatalError" || n == "preconditionFailure")
                {
                    *st = None;
                }
            }
            StmtKind::If { conds, then, els } => {
                self.conds(conds, st)?;
                let (mut a, mut b) = (st.clone(), st.clone());
                let (breaks, _) = self.target(label, false, false, |w| {
                    w.block(then, &mut a)?;
                    els.iter().try_for_each(|els| w.block(els, &mut b))
                })?;
                *st = join(join(a, b), breaks);
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds, st)?;
                self.block(els, &mut st.clone())?;
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject, st)?;
                let mut ends = None;
                let (breaks, _) = self.target(label, false, true, |w| {
                    for c in cases {
                        let mut inner = st.clone();
                        c.guard.iter().try_for_each(|g| w.expr(g, &inner))?;
                        w.block(&c.body, &mut inner)?;
                        ends = join(ends.take(), inner);
                    }
                    Ok(())
                })?;
                *st = join(ends, breaks);
            }
            StmtKind::While { conds, body } => {
                let forever = matches!(conds.as_slice(), [Cond::Expr(Expr { kind: ExprKind::Bool(true), .. })]);
                self.repeated(label, body, st, !forever, conds, None)?;
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo, st)?;
                self.expr(hi, st)?;
                self.repeated(label, body, st, true, &[], None)?;
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.expr(seq, st)?;
                self.repeated(label, body, st, true, &[], None)?;
            }
            StmtKind::RepeatWhile { body, cond } => self.repeated(label, body, st, true, &[], Some(cond))?,
            StmtKind::Return(e) => {
                e.iter().try_for_each(|e| self.expr(e, st))?;
                let end = self.leave(0, st)?;
                self.end = join(self.end.take(), end);
                *st = None;
            }
            StmtKind::Throw(e) => {
                self.expr(e, st)?;
                self.thrown(st)?;
                *st = None;
            }
            StmtKind::Break(l) => {
                let found = self.targets.iter().rposition(|t| match l {
                    Some(l) => t.label.as_ref() == Some(l),
                    None => t.unlabeled,
                });
                if let Some(i) = found {
                    let flow = self.leave(self.targets[i].defers, st)?;
                    let t = &mut self.targets[i];
                    t.breaks = join(t.breaks.take(), flow);
                }
                *st = None;
            }
            StmtKind::Continue(l) => {
                let found =
                    self.targets.iter().rposition(|t| t.is_loop && (l.is_none() || t.label.as_ref() == l.as_ref()));
                if let Some(i) = found {
                    let flow = self.leave(self.targets[i].defers, st)?;
                    let t = &mut self.targets[i];
                    t.continues = join(t.continues.take(), flow);
                }
                *st = None;
            }
            StmtKind::Block(b) => {
                let mut state = st.clone();
                let (breaks, _) = self.target(label, false, false, |w| w.block(b, &mut state))?;
                *st = join(state, breaks);
            }
            StmtKind::Defer(b) => self.defers.push(b),
            StmtKind::DoCatch { body, catches, .. } => {
                let mut end = st.clone();
                let (breaks, _) = self.target(label, false, false, |w| {
                    w.throws.push(None);
                    w.kept.push(w.defers.len());
                    let r = w.block(body, &mut end);
                    w.kept.pop();
                    let caught = w.throws.pop().expect("pushed above");
                    r?;
                    if !catches.iter().any(|c| c.ty.is_none() && c.pattern.is_none() && c.guard.is_none()) {
                        w.thrown(&caught)?;
                    }
                    for c in catches {
                        let mut inner = caught.clone();
                        c.guard.iter().try_for_each(|g| w.expr(g, &inner))?;
                        w.block(&c.body, &mut inner)?;
                        end = join(end.take(), inner);
                    }
                    Ok(())
                })?;
                *st = join(end, breaks);
            }
            StmtKind::LocalFunc(_) => {}
            StmtKind::Labeled { label, body } => self.stmt(body, st, Some(label))?,
        }
        Ok(())
    }

    /// `target` now has a value.
    fn assigned(&self, target: &Expr, st: &mut Set) {
        let field = match &target.kind {
            ExprKind::Paren(x) => return self.assigned(x, st),
            ExprKind::Tuple(parts) => return parts.iter().for_each(|(_, x)| self.assigned(x, st)),
            ExprKind::Name(n) => n,
            ExprKind::Member(b, f, _) if matches!(b.kind, ExprKind::SelfRef) => f,
            _ => return,
        };
        let named = |f: &&String| crate::modules::plain(f) == crate::modules::plain(field);
        if let Some(field) = self.fields.iter().find(named)
            && !st.all.contains(field)
        {
            st.all.push(field.clone());
            st.some = true;
        }
    }

    /// An error may leave the enclosing `do`, or the initializer.
    fn thrown(&mut self, st: &Flow) -> Res {
        let st = self.leave(self.kept.last().copied().unwrap_or(0), st)?;
        match self.throws.last_mut() {
            Some(t) => {
                *t = join(t.take(), st);
                Ok(())
            }
            None => {
                self.give_up(&st, self.strict[0])?;
                // It must be the same for every error.
                let Some(s) = &st else { return Ok(()) };
                let complete = self.is_complete(s);
                match self.left.replace(complete) {
                    Some(other) if self.strict[0] && other != complete => Err(None),
                    _ => Ok(()),
                }
            }
        }
    }

    fn conds(&mut self, conds: &[Cond], st: &Flow) -> Res {
        conds.iter().try_for_each(|c| match c {
            Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.expr(e, st),
        })
    }

    /// `e` is evaluated in state `st`: it may throw.
    fn expr(&mut self, e: &Expr, st: &Flow) -> Res {
        if st.is_some() && throws_out(e) { self.thrown(st) } else { Ok(()) }
    }
}

/// Whether `e` has a `try` whose errors leave it.
pub(super) fn throws_out(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Try(TryKind::Plain, _) => true,
        ExprKind::Try(..) | ExprKind::Closure(_) => false,
        _ => definite::children(e).into_iter().any(throws_out),
    }
}

impl Checker {
    /// Whether the type `id` has an initializer `init?` with these labels.
    pub(super) fn is_failable(&self, id: StructId, labels: &[Option<String>]) -> bool {
        let generic = (id, member_key(FuncKind::Static, FAILABLE), labels.to_vec());
        self.failable(id).any(|s| s.labels == labels) || self.generic_methods.contains_key(&generic)
    }

    /// The functions that stand for the calls of the initializers `init?`
    /// of `id`.
    pub(super) fn failable(&self, id: StructId) -> impl Iterator<Item = &FuncSig> {
        let name = &self.struct_info(id).name;
        let name = name.split('<').next().unwrap_or(name).to_string();
        let given = move |k: &MethodKey| self.forwarded.contains(&(name.clone(), k.1.clone(), k.2.clone()));
        self.methods.iter().filter(move |(k, f)| k.0 == id && is_named(&f.name, FAILABLE) && !given(k)).map(|(_, f)| f)
    }

    /// Whether the call `T(args)` for the type `id` is one of an `init?`.
    pub(super) fn calls_failable(
        &self,
        id: StructId,
        args: &[Arg],
        labels: &[Option<String>],
        inits: &[FuncSig],
    ) -> bool {
        if self.is_failable(id, labels) {
            return true;
        }
        !inits.iter().any(|s| s.labels == labels)
            && self.failable(id).any(|s| fill_defaults(&s.labels, &s.defaults, &s.passing, &mut args.to_vec()))
    }

    /// Whether the initializer of `id` declared at `at` is an `init?`.
    pub(super) fn is_failable_at(&self, id: StructId, at: Span) -> bool {
        self.failable(id).any(|s| s.decl == at)
            || self
                .all_generic_methods()
                .any(|(k, (m, _))| k.0 == id && is_named(&m.name, FAILABLE) && m.name_span == at)
    }

    /// Whether the initializer `init` of `id` is an `init?`. (An inherited one
    /// is declared elsewhere.)
    fn is_failable_init(&self, id: StructId, init: &FuncSig) -> bool {
        let failable = (id, member_key(FuncKind::Static, FAILABLE), init.labels.clone());
        self.members(&failable).iter().any(|s| s.params == init.params) || self.is_failable_at(id, init.decl)
    }

    /// Whether the initializer of `id` without `?` is meant by a call with
    /// these arguments, where there are both kinds with the same labels.
    pub(super) fn picks_plain_init(
        &mut self,
        id: StructId,
        args: &[Arg],
        labels: &[Option<String>],
        expected: Option<Type>,
        span: Span,
    ) -> bool {
        let key = (id, member_key(FuncKind::Init, "init"), labels.to_vec());
        let all = self.members(&key).to_vec();
        let generic = self.generic_candidates(&key);
        let plain = |cx: &Self, at: Span| !cx.is_failable_at(id, at);
        if all.iter().all(|s| self.is_failable_init(id, s)) && !generic.iter().any(|c| plain(self, c.decl.name_span)) {
            return false;
        }
        let picked = match all.len() {
            0 => None,
            1 => Some(all[0].clone()).filter(|s| self.check_args(&mut args.to_vec(), s).is_ok()),
            _ => self.pick_overload("init", args, all, expected, span).ok(),
        };
        if let Some(s) = picked
            && (generic.is_empty() || !self.prefers_generic(&s, &generic, args, expected, span))
        {
            return !self.is_failable_init(id, &s);
        }
        let generic: Vec<_> = generic.into_iter().filter(|c| plain(self, c.decl.name_span)).collect();
        self.one_takes(&generic, args, span)
    }

    /// Whether an initializer of `id` has the same labels as one without `?`.
    fn has_plain_init(&self, id: StructId, labels: &[Option<String>]) -> bool {
        let key = (id, member_key(FuncKind::Init, "init"), labels.to_vec());
        self.members(&key).iter().any(|s| !self.is_failable_init(id, s))
            || self.generic_candidates(&key).iter().any(|c| !self.is_failable_at(id, c.decl.name_span))
    }

    /// Whether an initializer of `id` without `?` meets a requirement `init?`
    /// for a call with these arguments.
    pub(super) fn gives_failable(&self, id: StructId, args: &[Arg]) -> bool {
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        !self.is_failable(id, &labels)
            && self.methods.contains_key(&(id, member_key(FuncKind::Static, FAILABLE), labels))
    }

    /// Gives the type `ty` the functions of the requirements `init?` of the
    /// protocols `all` that its initializers without `?` meet, among them the
    /// memberwise one for `fields`.
    pub(super) fn forward_failable(
        &mut self,
        ty: &str,
        methods: &mut Vec<FuncDecl>,
        fields: &[FieldDecl],
        all: &[String],
        span: Span,
    ) -> Result<()> {
        for p in all {
            let Some(d) = self.protocols.get(p) else { continue };
            for r in d.funcs.iter().filter(|r| is_named(&r.name, FAILABLE)) {
                let labels = param_labels(r);
                let same = |m: &&FuncDecl| param_labels(m) == labels;
                let own = methods.iter().filter(same).find(|m| m.kind == FuncKind::Init && m.throws.is_none());
                // (Its access level is that of the initializer.)
                let (params, requires, is_async, at) = match own {
                    Some(own) => (own.params.clone(), own.requires.clone(), own.is_async, own.name_span),
                    None => (crate::parser::memberwise_params(fields), Vec::new(), false, span),
                };
                if params.iter().map(|p| &p.label).eq(&labels)
                    && !methods.iter().filter(same).any(|m| is_named(&m.name, FAILABLE))
                {
                    let made = crate::parser::failable_factory(&params, None, false, is_async, &requires, at, at)?;
                    self.forwarded.insert((ty.to_string(), member_key(FuncKind::Static, FAILABLE), labels));
                    methods.push(made);
                }
            }
        }
        Ok(())
    }

    /// Puts `try` before the calls `self.init(...)` and `super.init(...)` of
    /// initializers `init?` in the body `b` of an initializer of `id`, which
    /// must be one, too (`failable`). `self.init(...)!` becomes `self = T(...)!`
    /// except in a class.
    pub(super) fn mark_failable(&self, b: &mut Block, id: StructId, failable: bool) -> Result<()> {
        for s in &mut b.stmts {
            if let StmtKind::Expr(e) = &mut s.kind {
                let forced = matches!(&e.kind, ExprKind::ForceUnwrap(x) if is_self_init_call(x));
                let info = self.struct_info(id);
                if forced && (!info.is_class || info.noncopyable) {
                    let ExprKind::ForceUnwrap(inner) = &mut e.kind else { unreachable!() };
                    let ExprKind::Call { callee, .. } = &mut inner.kind else { continue };
                    *callee = Callee::Name("Self".into(), e.span);
                    let value = std::mem::replace(e, Expr::new(ExprKind::Nil, s.span));
                    let target = Expr::new(ExprKind::SelfRef, s.span);
                    s.kind = StmtKind::Assign { target, op: AssignOp::Assign, value };
                    continue;
                }
                // `try!` traps for both.
                if matches!(e.kind, ExprKind::Try(TryKind::Forced, _)) {
                    continue;
                }
                let (owner, how) = match () {
                    () if is_self_init_call(e) => (Some(id), "delegate"),
                    () if is_init_call(e, "super") => (self.struct_info(id).superclass, "chain"),
                    () => continue,
                };
                let ExprKind::Call { args, .. } = &plain(e).kind else { continue };
                let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
                let inits: Vec<FuncSig> = Vec::new();
                let others = |o| self.methods.contains_key(&(o, "init".to_string(), labels.clone()));
                let Some(owner) = owner else { continue };
                // The initializer that an enum with raw values has by itself.
                let raw = labels == [Some("rawValue".to_string())] && self.struct_info(owner).raw_type.is_some();
                if raw && !others(owner) && !self.is_failable(owner, &labels) && matches!(e.kind, ExprKind::Call { .. })
                {
                    if !failable {
                        return Err(Diagnostic::error(e.span, NOT_RAW));
                    }
                    let span = e.span;
                    let ExprKind::Call { callee, .. } = &mut e.kind else { unreachable!() };
                    *callee = Callee::Name("Self".into(), span);
                    let made = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
                    let call = ExprKind::Call {
                        callee: Callee::Name("__tsOrNone".into(), span),
                        args: vec![Arg { label: None, value: made }],
                        target: CallTarget::Unresolved,
                    };
                    let value = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(Expr::new(call, span))), span);
                    let target = Expr::new(ExprKind::SelfRef, s.span);
                    s.kind = StmtKind::Assign { target, op: AssignOp::Assign, value };
                    continue;
                }
                if !self.is_failable(owner, &labels)
                    && (others(owner) || !self.calls_failable(owner, args, &labels, &inits))
                {
                    continue;
                }
                // `super.init(...)!`: a trap instead of `nil`.
                if let ExprKind::ForceUnwrap(inner) = &mut e.kind {
                    let call = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
                    *e = Expr::new(ExprKind::Try(TryKind::Forced, Box::new(call)), e.span);
                    continue;
                }
                // An initializer `init!` may be one that traps instead.
                let key = (owner, member_key(FuncKind::Static, FAILABLE), labels.clone());
                if !failable && self.methods.get(&key).is_some_and(|m| self.is_implicit_result(&m.symbol)) {
                    let call = std::mem::replace(e, Expr::new(ExprKind::Nil, s.span));
                    *e = Expr::new(ExprKind::Try(TryKind::Forced, Box::new(call)), s.span);
                    continue;
                }
                // (Which one is meant is seen when the call is checked.)
                if !failable && self.has_plain_init(owner, &labels) {
                    continue;
                }
                if !failable {
                    let text = format!(
                        "a non-failable initializer cannot {how} to failable initializer 'init({})' written with 'init?'",
                        labels_str(&labels)
                    );
                    return Err(Diagnostic::error(e.span, text));
                }
                if !matches!(e.kind, ExprKind::Try(..)) {
                    let span = e.span;
                    let call = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
                    *e = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
                }
                continue;
            }
            let mut r = Ok(());
            inner_blocks(s, &mut |b| {
                if r.is_ok() {
                    r = self.mark_failable(b, id, failable);
                }
            });
            r?;
        }
        Ok(())
    }
}

impl Checker {
    /// Whether the initializer named at `at` is marked `convenience`. (Those
    /// that the extension of a protocol gives a class are such ones, too.)
    pub(super) fn is_convenience(&self, at: Span) -> bool {
        self.convenience_spans.contains(&at.start) || self.given_inits.contains(&at.start)
    }

    /// Whether the initializer `f` leaves giving `self` a value to another.
    pub(super) fn delegates_in(&self, f: &FuncDecl) -> bool {
        f.kind == FuncKind::Init
            && (self.convenience_spans.contains(&f.name_span.start) || walk_stmts(&f.body, &mut is_self_init))
    }

    /// Of the two kinds of initializers in a class, only those marked
    /// `convenience` call another one of the class, and they must.
    pub(super) fn check_delegation(&self, f: &FuncDecl, id: StructId) -> Result<()> {
        let info = self.struct_info(id);
        if !info.is_class || info.noncopyable || info.is_actor {
            return Ok(());
        }
        let mut first = None;
        let mut both = None;
        walk_stmts(&f.body, &mut |s| {
            let of = ["self", "super"].into_iter().find(|of| calls_init(s, of));
            if of.is_some() && first.is_some() && first != of {
                both = Some(s.span);
            }
            first = first.or(of);
            both.is_some()
        });
        if let Some(at) = both {
            let text =
                "initializer cannot both delegate ('self.init') and chain to a superclass initializer ('super.init')";
            return Err(Diagnostic::error(at, text));
        }
        if !self.is_convenience(f.name_span) {
            if walk_stmts(&f.body, &mut is_self_init) {
                let text = format!(
                    "designated initializer for '{}' cannot delegate (with 'self.init'); did you mean this to be a convenience initializer?",
                    info.name
                );
                return Err(Diagnostic::error(f.name_span, text));
            }
        } else if walk_stmts(&f.body, &mut |s| calls_init(s, "super")) {
            let text = format!(
                "convenience initializer for '{}' must delegate (with 'self.init') rather than chaining to a superclass initializer (with 'super.init')",
                info.name
            );
            return Err(Diagnostic::error(f.name_span, text));
        }
        Ok(())
    }

    /// The `convenience` initializers that the class `items[class]` inherits:
    /// all of them if it has all the other ones of its superclass.
    /// `designated`: it declares one of those itself.
    pub(super) fn inherited_convenience(
        &self,
        items: &[Item],
        class: usize,
        item_of: &HashMap<StructId, usize>,
        designated: bool,
    ) -> Vec<FuncDecl> {
        let Item::Struct(s) = &items[class] else { unreachable!() };
        let Some(pid) = self.struct_info(self.struct_ids[&s.name]).superclass else { return Vec::new() };
        let Item::Struct(p) = &items[item_of[&pid]] else { unreachable!() };
        let has = |f: &FuncDecl| {
            let labels = param_labels(f);
            s.methods.iter().any(|m| m.kind == FuncKind::Init && param_labels(m) == labels)
        };
        let inits = || p.methods.iter().filter(|m| m.kind == FuncKind::Init);
        if designated && !inits().filter(|m| !self.is_convenience(m.name_span)).all(has) {
            return Vec::new();
        }
        let given = inits().filter(|m| self.is_convenience(m.name_span) && !has(m)).cloned().collect();
        let usable = self.access.usable_inits(s, p, given);
        usable.into_iter().map(|(f, _)| FuncDecl { is_override: false, ..f }).collect()
    }
}
