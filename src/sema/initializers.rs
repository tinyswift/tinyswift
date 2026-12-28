//! Stored properties in initializers: which are set at each point of the
//! body.
//!
//! An initializer must have set all of them when it ends. While some are
//! missing, `self` is no value yet: if it is given up then, because the
//! initializer throws or replaces it, no `deinit` runs. Types where that can
//! happen have a hidden stored property that is `true` meanwhile and that
//! the `deinit` checks first (`add_flags`, `follow_init`), one for each class of
//! a hierarchy that has a `deinit`. In a noncopyable type it is an error if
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

/// Adds the flag `name` to the type `s`, whose `deinit` then does nothing
/// if it is set.
fn add_flag(s: &mut StructDecl, name: String) {
    let Some(deinit) = s.methods.iter_mut().find(|m| m.kind == FuncKind::Deinit) else { return };
    let span = deinit.span;
    let not = Expr::new(ExprKind::Unary(UnOp::Not, Box::new(member(&name, span))), span);
    let then = Block { stmts: std::mem::take(&mut deinit.body.stmts) };
    let kind = StmtKind::If { conds: vec![Cond::Expr(not)], then, els: None };
    deinit.body.stmts = vec![Stmt { kind, span }];
    s.fields.push(FieldDecl {
        mutable: true,
        ownership: Ownership::Strong,
        name,
        ty: Some(TypeRef { kind: TypeRefKind::Name("Bool".into()), span }),
        default: Some(Expr::new(ExprKind::Bool(false), span)),
        span,
    });
}

fn can_fail(s: &StructDecl) -> bool {
    s.methods.iter().any(|m| m.kind == FuncKind::Init && m.throws.is_some())
        || s.conforms.iter().any(|(p, _)| p == "Decodable" || p == "Codable")
}

/// Gives the types whose initializers can throw, and that have a `deinit`,
/// their flags.
pub(super) fn add_flags(program: &mut Program) {
    let mut classes: HashMap<String, (Option<String>, bool)> = HashMap::new();
    for item in &program.items {
        if let Item::Struct(s) = item
            && s.is_class
        {
            classes.insert(s.name.clone(), (s.superclass.as_ref().map(|c| c.0.clone()), can_fail(s)));
        }
    }
    // What a class inherits may fail, and so may what inherits from it.
    let chain = |name: &str| {
        let mut out = vec![name.to_string()];
        while let Some((Some(up), _)) = classes.get(out.last().expect("not empty"))
            && !out.contains(up)
        {
            out.push(up.clone());
        }
        out
    };
    let mut flagged: HashSet<String> = HashSet::new();
    for name in classes.keys() {
        let up = chain(name);
        if up.iter().any(|c| classes.get(c).is_some_and(|c| c.1)) {
            flagged.extend(up);
        }
    }
    for item in &mut program.items {
        let Item::Struct(s) = item else { continue };
        if s.is_class && flagged.contains(&s.name) {
            add_flag(s, format!("{DISCARDED} {}", s.name));
        } else if s.noncopyable && can_fail(s) && !s.fields.iter().any(|f| f.name == DISCARDED) {
            add_flag(s, DISCARDED.into());
        }
    }
}

/// `e` without `try` and parentheses.
fn plain(mut e: &Expr) -> &Expr {
    while let ExprKind::Try(TryKind::Plain, inner) | ExprKind::Paren(inner) = &e.kind {
        e = inner;
    }
    e
}

/// Whether `s` is `self.init(...)` (`of` is "self") or `super.init(...)`.
fn calls_init(s: &Stmt, of: &str) -> bool {
    matches!(&s.kind, StmtKind::Expr(e) if is_init_call(e, of))
}

fn is_init_call(e: &Expr, of: &str) -> bool {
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
}

/// `None` when the point is unreachable.
type Flow = Option<Set>;

fn join(a: Flow, b: Flow) -> Flow {
    match (a, b) {
        (None, x) | (x, None) => x,
        (Some(a), Some(b)) => {
            Some(Set { all: a.all.into_iter().filter(|f| b.all.contains(f)).collect(), some: a.some || b.some })
        }
    }
}

struct Target {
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
    ) -> Result<Vec<String>> {
        let info = self.struct_info(id);
        let delegates = walk_stmts(&f.body, &mut is_self_init);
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
        };
        let start = Set { some: !preset.is_empty(), all: preset };
        let complete = !subclass && start.all.len() == fields.len() && !delegates;
        let mut state = Some(start);
        let at = f.name_span;
        walk.block(&f.body, &mut state).map_err(|e| e.unwrap_or_else(|| Diagnostic::error(
            at,
            "conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path",
        )))?;
        let end = join(walk.end.take(), state);
        let missing = match end {
            Some(end) => fields.iter().filter(|f| !end.all.contains(f)).cloned().collect(),
            None => Vec::new(),
        };
        let flags: Vec<String> = info.fields.iter().filter(|f| is_flag(&f.name)).map(|f| f.name.clone()).collect();
        if !flags.is_empty() && (throws || walk.replaces) {
            let completes = std::mem::take(&mut walk.completes);
            put_flags(&mut f.body, &completes, &flags);
            let first = set_flags(&flags, !complete, f.name_span);
            f.body.stmts.splice(0..0, first);
        }
        Ok(missing)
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

impl Walk<'_> {
    fn is_complete(&self, st: &Set) -> bool {
        st.all.len() == self.fields.len()
    }

    /// `self` is given up here.
    fn give_up(&self, st: &Flow, strict: bool) -> Res {
        match st {
            Some(s) if strict && s.some && !self.is_complete(s) => Err(None),
            _ => Ok(()),
        }
    }

    fn block(&mut self, b: &Block, st: &mut Flow) -> Res {
        b.stmts.iter().try_for_each(|s| self.stmt(s, st, None))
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
        self.targets.push(Target { label, is_loop, unlabeled, breaks: None, continues: None });
        let r = f(self);
        let t = self.targets.pop().expect("pushed above");
        r.map(|()| (t.breaks, t.continues))
    }

    /// A loop that checks `head` before each time, or `tail` after it.
    fn repeated(
        &mut self,
        label: Option<&str>,
        b: &Block,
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

    fn stmt(&mut self, s: &Stmt, st: &mut Flow, label: Option<&str>) -> Res {
        let Some(before) = st.clone() else { return Ok(()) };
        if calls_init(s, "super") {
            let StmtKind::Expr(e) = &s.kind else { unreachable!() };
            self.expr(e, st)?;
            if let Some(f) = self.fields.iter().find(|f| !before.all.contains(f)) {
                let call =
                    if self.implicit == Some(address(s)) { "implicitly generated super.init" } else { "super.init" };
                return Err(Some(Diagnostic::error(
                    s.span,
                    format!("property 'self.{f}' not initialized at {call} call"),
                )));
            }
            self.completes.insert(address(s));
            return Ok(());
        }
        let whole = match &s.kind {
            StmtKind::Assign { target, value, .. } if matches!(target.kind, ExprKind::SelfRef) => Some(value),
            StmtKind::Expr(e) if is_self_init(s) => Some(e),
            _ => None,
        };
        if let Some(value) = whole {
            self.expr(value, st)?;
            self.give_up(st, self.strict[1])?;
            self.replaces = true;
            *st = Some(Set { all: self.fields.to_vec(), some: true });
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
                self.end = join(self.end.take(), st.take());
            }
            StmtKind::Throw(e) => {
                self.expr(e, st)?;
                self.thrown(st)?;
                *st = None;
            }
            StmtKind::Break(l) => {
                let flow = st.take();
                let found = self.targets.iter_mut().rev().find(|t| match l {
                    Some(l) => t.label.as_ref() == Some(l),
                    None => t.unlabeled,
                });
                if let Some(t) = found {
                    t.breaks = join(t.breaks.take(), flow);
                }
            }
            StmtKind::Continue(l) => {
                let flow = st.take();
                let found = self
                    .targets
                    .iter_mut()
                    .rev()
                    .find(|t| t.is_loop && (l.is_none() || t.label.as_ref() == l.as_ref()));
                if let Some(t) = found {
                    t.continues = join(t.continues.take(), flow);
                }
            }
            StmtKind::Block(b) => {
                let mut state = st.clone();
                let (breaks, _) = self.target(label, false, false, |w| w.block(b, &mut state))?;
                *st = join(state, breaks);
            }
            // Followed where it is written; what it sets counts from there.
            StmtKind::Defer(b) => self.block(b, st)?,
            StmtKind::DoCatch { body, catches, .. } => {
                let mut end = st.clone();
                let (breaks, _) = self.target(label, false, false, |w| {
                    w.throws.push(None);
                    let r = w.block(body, &mut end);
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
        match self.throws.last_mut() {
            Some(t) => {
                *t = join(t.take(), st.clone());
                Ok(())
            }
            None => {
                self.give_up(st, self.strict[0])?;
                // It must be the same for every error.
                let Some(s) = st else { return Ok(()) };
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
