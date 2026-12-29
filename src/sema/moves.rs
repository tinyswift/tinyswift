//! Ownership checking for noncopyable (`~Copyable`) values.
//!
//! Runs over type-checked function bodies. Every use of a noncopyable value
//! is either a *borrow* (a member access, a `borrowing` argument, the
//! receiver of a non-`consuming` method) or a *consume* (a binding's
//! initializer, an assignment, a `return`, a `consuming` argument or
//! receiver, an initializer argument). A consumed variable may not be used
//! again until it is reassigned; borrowed parameters, globals and `inout`
//! parameters cannot be consumed; noncopyable values cannot be copied
//! (stored in collections, optionals or tuples, captured by closures,
//! printed). Explicit `consume x` applies the same rules to copyable
//! variables.
//!
//! Implicit consumes of local storage are rewritten into
//! `ExprKind::Consume`, so backends move the reference instead of copying
//! it. The returned set names every variable moved from.

use super::throwing::throwing_call;
use super::*;

#[derive(Clone, Copy, PartialEq)]
enum Storage {
    /// A local `let`/`var` (or a parameter the function owns).
    Owned,
    Global,
    Borrowed,
    InOut,
    /// A variable of an enclosing function, seen from a closure or local
    /// function.
    Captured,
}

#[derive(Clone, Copy)]
struct VarState {
    storage: Storage,
    noncopyable: bool,
    loop_depth: usize,
}

#[derive(Clone, Copy, PartialEq)]
enum Ctx {
    Consume,
    Borrow,
    /// Any other use: the value would be copied.
    Copy,
}

/// Consumed variables, with where they were consumed.
type Consumed = HashMap<String, Span>;

struct Loop {
    label: Option<String>,
    /// A labeled `if`: only `break label` leaves it.
    labeled_only: bool,
    /// `continue` starts it again (not an `if` or `switch`).
    repeats: bool,
    breaks: Vec<Consumed>,
    /// How many `defer`s there were before it.
    defers: usize,
}

/// What a `defer` does when its block is left.
#[derive(Default)]
struct Deferred {
    /// The noncopyable variables it uses, and where.
    uses: Vec<(String, Span)>,
    /// Those that have a value again afterwards.
    sets: Vec<String>,
    /// The nesting depth of its statements.
    depth: usize,
}

/// A `do` whose errors are caught.
struct Catching {
    /// How many `defer`s there were before it.
    defers: usize,
    /// What was consumed wherever an error may come from.
    thrown: Vec<Consumed>,
}

/// A variable or stored property (`x.field`) that a call borrows, the
/// variable's name in the source, and where the call says so.
type Lent = (String, String, Span);

/// Whether `path` is the variable or stored property `whole` or a part of it.
fn is_within(path: &str, whole: &str) -> bool {
    path.strip_prefix(whole).is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
}

struct Mover<'a> {
    structs: &'a [StructInfo],
    sigs: &'a HashMap<String, FuncSig>,
    existentials: &'a HashMap<TyId, Vec<Req>>,
    vars: HashMap<String, VarState>,
    consumed: Consumed,
    loops: Vec<Loop>,
    /// The `defer`s of the blocks around, in order.
    defers: Vec<Deferred>,
    /// The `defer` being checked.
    deferring: Option<Deferred>,
    catching: Vec<Catching>,
    loop_depth: usize,
    pending_label: Option<String>,
    top_level: bool,
    /// Block nesting (top-level code in a block declares locals).
    depth: usize,
    moved: &'a mut HashSet<String>,
    /// Noncopyable variables captured by a local function that was used. As
    /// in Swift, it counts as an escaping closure, so they may not be
    /// consumed afterwards.
    escaped: HashSet<String>,
    /// Inside a `consuming` method (where `discard self` is allowed).
    consuming_method: bool,
    /// Inside an initializer, which sets the hidden flag itself.
    initializer: bool,
    /// The variable being used is the base of a stored property access,
    /// which may be partially consumed.
    member_base: bool,
    /// Which parameters of the call whose arguments come next are
    /// `@escaping` (`None`: unknown, so every closure may escape).
    arg_escaping: Option<Vec<bool>>,
    /// The closure being checked is an argument for a non-escaping
    /// parameter, so it may borrow noncopyable variables.
    nonescaping_closure: bool,
}

pub(super) fn check(
    program: &mut Program,
    structs: &[StructInfo],
    sigs: &HashMap<String, FuncSig>,
    existentials: &HashMap<TyId, Vec<Req>>,
) -> Result<HashSet<String>> {
    let mut moved = HashSet::new();
    let is_nc = |t: Type| nc_type(structs, t);
    for s in structs {
        if s.is_enum {
            let decl = program.items.iter().find_map(|i| match i {
                Item::Enum(e) if e.name == s.name => Some(e),
                _ => None,
            });
            for c in &s.cases {
                let span = decl.and_then(|e| e.cases.iter().find(|cd| cd.name == c.name)).map(|cd| cd.span);
                for (_, t) in &c.payload {
                    check_type(structs, *t, span)?;
                    if is_nc(*t) && !s.noncopyable {
                        return Err(Diagnostic::error(
                            span.unwrap_or_default(),
                            format!(
                                "associated value '{}' of 'Copyable'-conforming enum '{}' has non-Copyable type '{t}'",
                                c.name, s.name
                            ),
                        )
                        .with_note(format!("declare the enum as 'enum {}: ~Copyable'", s.name)));
                    }
                }
            }
        }
    }
    for item in &program.items {
        let Item::Struct(sd) = item else { continue };
        let Some(info) = structs.iter().find(|s| s.name == sd.name) else { continue };
        for (fi, fd) in info.fields.iter().zip(info.fields.iter().map(|f| sd.fields.iter().find(|d| d.name == f.name)))
        {
            let span = fd.map_or(sd.name_span, |d| d.span);
            check_type(structs, fi.ty, Some(span))?;
            if is_nc(fi.ty) {
                if !info.noncopyable && !info.is_class {
                    return Err(Diagnostic::error(
                        span,
                        format!(
                            "stored property '{}' of 'Copyable'-conforming struct '{}' has non-Copyable type '{}'",
                            fi.name, info.name, fi.ty
                        ),
                    ));
                }
                if fi.ownership != Ownership::Strong {
                    return Err(Diagnostic::error(
                        span,
                        format!("'weak' and 'unowned' cannot be applied to noncopyable type '{}'", fi.ty),
                    ));
                }
            }
        }
    }
    // Top-level code, in order: its variables are globals.
    let mut m = Mover::new(structs, sigs, existentials, &mut moved, true);
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            m.stmt(s)?;
        }
    }
    for item in &mut program.items {
        match item {
            Item::Func(f) => function(structs, sigs, existentials, &mut moved, f, &HashMap::new())?,
            Item::Struct(StructDecl { methods, .. }) | Item::Enum(EnumDecl { methods, .. }) => {
                for f in methods {
                    function(structs, sigs, existentials, &mut moved, f, &HashMap::new())?;
                }
            }
            _ => {}
        }
    }
    Ok(moved)
}

/// Whether values of `t` are noncopyable: a `~Copyable` struct or enum, or
/// an optional of one.
fn nc_type(structs: &[StructInfo], t: Type) -> bool {
    match t {
        Type::Class(id) | Type::Enum(id) => structs[id.0 as usize].noncopyable,
        _ => t.optional_inner().is_some_and(|i| nc_type(structs, i)),
    }
}

/// Rejects noncopyable types inside collections, tuples and function
/// types (optionals may hold them).
fn check_type(structs: &[StructInfo], t: Type, span: Option<Span>) -> Result<()> {
    let nc = |t: Type| nc_type(structs, t);
    if let Some(i) = t.optional_inner() {
        return check_type(structs, i, span);
    }
    let mut parts: Vec<Type> = Vec::new();
    if let Some(i) = t.array_elem() {
        parts.push(i);
    }
    if let Some((k, v)) = t.dict_types() {
        parts.extend([k, v]);
    }
    if let Some(es) = t.tuple_elems() {
        parts.extend(es.into_iter().map(|e| e.1));
    }
    if let Some((ps, r)) = t.func_parts() {
        // A closure borrows its arguments, so they may be noncopyable.
        for p in ps {
            check_type(structs, p, span)?;
        }
        parts.push(r);
    }
    for p in parts {
        if nc(p) {
            return Err(Diagnostic::error(
                span.unwrap_or_default(),
                format!("type '{p}' does not conform to protocol 'Copyable'"),
            )
            .with_note(format!("noncopyable types cannot be used in '{t}' yet")));
        }
        check_type(structs, p, span)?;
    }
    Ok(())
}

fn function(
    structs: &[StructInfo],
    sigs: &HashMap<String, FuncSig>,
    existentials: &HashMap<TyId, Vec<Req>>,
    moved: &mut HashSet<String>,
    f: &mut FuncDecl,
    outer: &HashMap<String, VarState>,
) -> Result<()> {
    let Some(sig) = sigs.get(&f.symbol) else { return Ok(()) };
    let mut m = Mover::new(structs, sigs, existentials, moved, false);
    for (name, v) in outer {
        m.vars.insert(name.clone(), VarState { storage: Storage::Captured, ..*v });
    }
    // Its callers lend it the variables it uses.
    for cap in &sig.captures {
        let noncopyable = m.is_nc(cap.ty);
        let storage = if noncopyable { Storage::Borrowed } else { Storage::Captured };
        m.vars.insert(cap.name.clone(), VarState { storage, noncopyable, loop_depth: 0 });
    }
    for (p, (&t, &owned)) in f.params.iter().zip(sig.params.iter().zip(&sig.owned)) {
        check_type(structs, t, Some(p.span))?;
        let storage = if p.inout {
            Storage::InOut
        } else if owned {
            Storage::Owned
        } else {
            Storage::Borrowed
        };
        m.vars.insert(p.name.clone(), VarState { storage, noncopyable: m.is_nc(t), loop_depth: 0 });
    }
    check_type(structs, sig.ret, Some(f.name_span))?;
    if let Some((id, _)) = sig.owner
        && f.kind != FuncKind::Static
    {
        let storage = if sig.consuming_self { Storage::Owned } else { Storage::Borrowed };
        m.vars.insert(
            "self".into(),
            VarState { storage, noncopyable: structs[id.0 as usize].noncopyable, loop_depth: 0 },
        );
    }
    m.consuming_method = sig.consuming_self;
    m.initializer = sig.kind == FuncKind::Init;
    if m.block(&mut f.body)? {
        m.check_inouts()?;
    }
    Ok(())
}

impl<'a> Mover<'a> {
    fn new(
        structs: &'a [StructInfo],
        sigs: &'a HashMap<String, FuncSig>,
        existentials: &'a HashMap<TyId, Vec<Req>>,
        moved: &'a mut HashSet<String>,
        top_level: bool,
    ) -> Self {
        Mover {
            structs,
            sigs,
            existentials,
            vars: HashMap::new(),
            consumed: HashMap::new(),
            loops: Vec::new(),
            defers: Vec::new(),
            deferring: None,
            catching: Vec::new(),
            loop_depth: 0,
            pending_label: None,
            top_level,
            depth: 0,
            moved,
            escaped: HashSet::new(),
            consuming_method: false,
            initializer: false,
            member_base: false,
            arg_escaping: None,
            nonescaping_closure: false,
        }
    }
}

/// Joins the states of paths that reach the same point: a variable
/// consumed on any of them counts as consumed.
fn join(states: impl IntoIterator<Item = Consumed>) -> Consumed {
    let mut out = Consumed::new();
    for s in states {
        for (k, v) in s {
            out.entry(k).or_insert(v);
        }
    }
    out
}

impl Mover<'_> {
    fn is_nc(&self, t: Type) -> bool {
        nc_type(self.structs, t)
    }

    fn declare(&mut self, name: &str, t: Type, span: Span) -> Result<()> {
        check_type(self.structs, t, Some(span))?;
        let storage =
            if self.top_level && self.loop_depth == 0 && self.depth == 0 { Storage::Global } else { Storage::Owned };
        self.vars
            .insert(name.to_string(), VarState { storage, noncopyable: self.is_nc(t), loop_depth: self.loop_depth });
        self.consumed.remove(name);
        Ok(())
    }

    /// Walks a block; returns whether control can reach its end.
    fn block(&mut self, b: &mut Block) -> Result<bool> {
        self.depth += 1;
        let r = self.stmts(&mut b.stmts);
        self.depth -= 1;
        r
    }

    fn stmts(&mut self, stmts: &mut [Stmt]) -> Result<bool> {
        let defers = self.defers.len();
        let mut falls = true;
        for s in stmts {
            if !self.stmt(s)? {
                falls = false;
                break;
            }
        }
        if falls {
            self.leave(defers)?;
        }
        self.defers.truncate(defers);
        Ok(falls)
    }

    fn new_loop(&self, label: Option<String>, labeled_only: bool, repeats: bool) -> Loop {
        Loop { label, labeled_only, repeats, breaks: Vec::new(), defers: self.defers.len() }
    }

    /// Runs the `defer`s after the first `kept`.
    fn leave(&mut self, kept: usize) -> Result<()> {
        for d in self.defers[kept..].iter().rev() {
            for (n, span) in &d.uses {
                if self.consumed.keys().any(|c| is_within(c, n)) {
                    let shown = source_name(n);
                    return Err(Diagnostic::error(*span, format!("'{shown}' used after consume"))
                        .with_note(format!("'{shown}' is consumed before this 'defer' runs")));
                }
            }
            for n in &d.sets {
                self.consumed.retain(|k, _| !is_within(k, n));
            }
        }
        Ok(())
    }

    /// An error may leave the enclosing `do` or function here.
    fn throws(&mut self) -> Result<()> {
        let before = self.consumed.clone();
        self.leave(self.catching.last().map_or(0, |c| c.defers))?;
        let thrown = std::mem::replace(&mut self.consumed, before);
        match self.catching.last_mut() {
            Some(c) => c.thrown.push(thrown),
            None => {
                let after = std::mem::replace(&mut self.consumed, thrown);
                self.check_inouts()?;
                self.consumed = after;
            }
        }
        Ok(())
    }

    /// Walks `b` from the current state; returns the state at its end, or
    /// `None` if control cannot reach it.
    fn branch(&mut self, f: impl FnOnce(&mut Self) -> Result<bool>) -> Result<Option<Consumed>> {
        let saved = self.consumed.clone();
        let falls = f(self)?;
        let out = std::mem::replace(&mut self.consumed, saved);
        Ok(falls.then_some(out))
    }

    /// Continues from the joined states; false if there are none.
    fn merge(&mut self, states: Vec<Option<Consumed>>) -> bool {
        let live: Vec<Consumed> = states.into_iter().flatten().collect();
        if live.is_empty() {
            return false;
        }
        self.consumed = join(live);
        true
    }

    fn conds(&mut self, conds: &mut [Cond]) -> Result<()> {
        for c in conds {
            match c {
                Cond::Expr(e) => self.expr(e, Ctx::Copy)?,
                Cond::Let { name, name_span, value, ty, .. } => {
                    // Binding a noncopyable optional consumes it.
                    let ctx = if self.is_nc(value.ty) { Ctx::Consume } else { Ctx::Copy };
                    self.expr(value, ctx)?;
                    self.declare(name, *ty, *name_span)?;
                }
                Cond::Case { pattern, value } => {
                    // Unlike `switch`, `if case` consumes a noncopyable value,
                    // and its bindings own the parts.
                    if let Err(mut d) = self.expr(value, Ctx::Consume) {
                        // Swift points at the pattern.
                        if d.message.ends_with("is borrowed and cannot be consumed") {
                            d.span = pattern.span;
                        }
                        return Err(d);
                    }
                    self.pattern_owned(pattern)?;
                }
            }
        }
        Ok(())
    }

    /// Like `pattern`, for bindings that own what they bind.
    fn pattern_owned(&mut self, p: &mut Pattern) -> Result<()> {
        self.pattern(p)?;
        let mut names = Vec::new();
        bound_names(p, &mut names);
        for n in names {
            if let Some(v) = self.vars.get_mut(&n)
                && v.storage == Storage::Borrowed
            {
                v.storage = Storage::Owned;
            }
        }
        Ok(())
    }

    fn pattern(&mut self, p: &mut Pattern) -> Result<()> {
        match &mut p.kind {
            PatternKind::Bind { name, ty, .. } => {
                self.declare(name, *ty, p.span)?;
                if self.is_nc(*ty)
                    && let Some(v) = self.vars.get_mut(name.as_str())
                {
                    v.storage = Storage::Borrowed;
                }
                Ok(())
            }
            PatternKind::Expr(e) => self.expr(e, Ctx::Copy),
            PatternKind::Range { lo, hi, .. } => {
                self.expr(lo, Ctx::Copy)?;
                self.expr(hi, Ctx::Copy)
            }
            PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter_mut().try_for_each(|(_, p)| self.pattern(p)),
            PatternKind::OptionalSome(sub) => self.pattern(sub),
            PatternKind::OptionalNone => Ok(()),
            PatternKind::Tuple(elems) => elems.iter_mut().try_for_each(|p| self.pattern(p)),
            PatternKind::Wildcard => Ok(()),
        }
    }

    /// A loop: `body` may run any number of times (at least once for
    /// `repeat`). Returns whether control can continue after it.
    fn looped(&mut self, at_least_once: bool, body: impl FnOnce(&mut Self) -> Result<bool>) -> Result<bool> {
        let label = self.pending_label.take();
        let lp = self.new_loop(label, false, true);
        self.loops.push(lp);
        self.loop_depth += 1;
        let before = self.consumed.clone();
        let end = self.branch(body);
        self.loop_depth -= 1;
        let lp = self.loops.pop().unwrap();
        let end = end?;
        let mut states: Vec<Option<Consumed>> = lp.breaks.into_iter().map(Some).collect();
        states.push(end);
        if !at_least_once {
            states.push(Some(before));
        }
        Ok(self.merge(states))
    }

    fn stmt(&mut self, s: &mut Stmt) -> Result<bool> {
        match &mut s.kind {
            StmtKind::VarDecl { name, name_span, init, resolved, .. } => {
                if let Some(e) = init {
                    self.expr(e, Ctx::Consume)?;
                }
                self.declare(name, *resolved, *name_span)?;
            }
            StmtKind::TupleDecl { names, init, types, .. } => {
                self.expr(init, Ctx::Copy)?;
                for (n, t) in names.iter().zip(types.iter()) {
                    if let Some((n, span)) = n {
                        self.declare(n, *t, *span)?;
                    }
                }
            }
            StmtKind::Assign { target, op, value } => {
                self.expr(value, Ctx::Consume)?;
                match &mut target.kind {
                    ExprKind::Name(n) if *op == AssignOp::Assign => {
                        // Reinitializes a consumed variable.
                        let n = n.clone();
                        if let Some(d) = &mut self.deferring
                            && d.depth == self.depth
                        {
                            d.sets.push(n.clone());
                        }
                        self.consumed.remove(&n);
                        let prefix = format!("{n}.");
                        self.consumed.retain(|k, _| !k.starts_with(&prefix));
                    }
                    // Like Swift, a partially consumed value may only be
                    // reinitialized as a whole.
                    ExprKind::Member(base, field, _)
                        if (self.initializer || field != crate::parser::DISCARDED)
                            && matches!(base.kind, ExprKind::Name(_) | ExprKind::SelfRef) =>
                    {
                        let root = match &base.kind {
                            ExprKind::Name(n) => n.clone(),
                            _ => "self".to_string(),
                        };
                        if self.consumed.contains_key(&format!("{root}.{field}")) {
                            return Err(Diagnostic::error(
                                target.span,
                                format!(
                                    "cannot partially reinitialize '{}' after it has been consumed; only full \
                                     reinitialization is allowed",
                                    source_name(&root)
                                ),
                            ));
                        }
                        self.expr(target, Ctx::Borrow)?;
                    }
                    ExprKind::Member(base, field, _)
                        if !self.initializer
                            && field == crate::parser::DISCARDED
                            && matches!(base.kind, ExprKind::SelfRef) =>
                    {
                        if !self.consuming_method {
                            return Err(Diagnostic::error(
                                s.span,
                                "'discard self' can only appear in a consuming method",
                            ));
                        }
                        self.use_var("self", Ctx::Borrow, s.span, false)?;
                        self.consumed.insert("self".into(), s.span);
                    }
                    _ => self.expr(target, Ctx::Borrow)?,
                }
            }
            StmtKind::Expr(e) => self.expr(e, Ctx::Borrow)?,
            StmtKind::If { conds, then, els } => {
                let label = self.pending_label.take();
                self.conds(conds)?;
                let lp = self.new_loop(label, true, false);
                self.loops.push(lp);
                let mut states = vec![];
                let t = self.branch(|m| m.block(then));
                let e = match els {
                    Some(b) => self.branch(|m| m.block(b)),
                    None => Ok(Some(self.consumed.clone())),
                };
                let lp = self.loops.pop().unwrap();
                states.push(t?);
                states.push(e?);
                states.extend(lp.breaks.into_iter().map(Some));
                return Ok(self.merge(states));
            }
            StmtKind::Guard { conds, els } => {
                let before = self.consumed.clone();
                self.conds(conds)?;
                let after = self.consumed.clone();
                self.consumed = join([before, after.clone()]);
                self.block(els)?;
                self.consumed = after;
            }
            StmtKind::Switch { subject, cases } => {
                // `switch` borrows its subject, and bindings borrow parts of it.
                self.expr(subject, Ctx::Borrow)?;
                let label = self.pending_label.take();
                let lp = self.new_loop(label, false, false);
                self.loops.push(lp);
                let mut states = Vec::new();
                for c in cases.iter_mut() {
                    let st = self.branch(|m| {
                        for p in c.patterns.iter_mut() {
                            m.pattern(p)?;
                        }
                        if let Some(g) = &mut c.guard {
                            m.expr(g, Ctx::Copy)?;
                        }
                        m.block(&mut c.body)
                    });
                    match st {
                        Ok(st) => states.push(st),
                        Err(e) => {
                            self.loops.pop();
                            return Err(e);
                        }
                    }
                }
                let lp = self.loops.pop().unwrap();
                states.extend(lp.breaks.into_iter().map(Some));
                if cases.is_empty() {
                    states.push(Some(self.consumed.clone()));
                }
                return Ok(self.merge(states));
            }
            StmtKind::While { conds, body } => {
                return self.looped(false, |m| {
                    m.conds(conds)?;
                    m.block(body)
                });
            }
            StmtKind::RepeatWhile { body, cond } => {
                return self.looped(true, |m| {
                    if m.block(body)? {
                        m.expr(cond, Ctx::Copy)?;
                        return Ok(true);
                    }
                    Ok(false)
                });
            }
            StmtKind::ForRange { var, var_span, lo, hi, body, .. } => {
                self.expr(lo, Ctx::Copy)?;
                self.expr(hi, Ctx::Copy)?;
                let t = lo.ty;
                return self.looped(false, |m| {
                    if let Some(v) = var {
                        m.declare(v, t, *var_span)?;
                    }
                    m.block(body)
                });
            }
            StmtKind::ForEach { vars, seq, body, elem, tuple } => {
                self.expr(seq, Ctx::Copy)?;
                let types: Vec<Type> = if *tuple {
                    elem.tuple_elems().unwrap_or_default().into_iter().map(|e| e.1).collect()
                } else {
                    vec![*elem]
                };
                return self.looped(false, |m| {
                    for (v, t) in vars.iter().zip(types) {
                        if let Some((n, span)) = v {
                            m.declare(n, t, *span)?;
                        }
                    }
                    m.block(body)
                });
            }
            StmtKind::Return(e) => {
                if let Some(e) = e {
                    self.expr(e, Ctx::Consume)?;
                }
                self.leave(0)?;
                self.check_inouts()?;
                return Ok(false);
            }
            StmtKind::Break(label) => {
                let i = self.loops.iter().rposition(|l| match label {
                    Some(n) => l.label.as_deref() == Some(n),
                    None => !l.labeled_only,
                });
                if let Some(i) = i {
                    self.leave(self.loops[i].defers)?;
                    let st = self.consumed.clone();
                    self.loops[i].breaks.push(st);
                }
                return Ok(false);
            }
            StmtKind::Continue(label) => {
                let hit = |l: &&Loop| l.repeats && (label.is_none() || l.label == *label);
                if let Some(defers) = self.loops.iter().rev().find(hit).map(|l| l.defers) {
                    self.leave(defers)?;
                }
                return Ok(false);
            }
            StmtKind::Throw(e) => {
                self.expr(e, Ctx::Copy)?;
                self.throws()?;
                return Ok(false);
            }
            StmtKind::DoCatch { body, catches, .. } => {
                let before = self.consumed.clone();
                self.catching.push(Catching { defers: self.defers.len(), thrown: Vec::new() });
                let end = self.branch(|m| m.block(body))?;
                let thrown = self.catching.pop().unwrap().thrown;
                // (Without errors, nothing reaches the `catch` clauses.)
                let start = join(if thrown.is_empty() { vec![before] } else { thrown });
                let mut states = vec![end];
                for c in catches.iter_mut() {
                    self.consumed = start.clone();
                    let st = self.branch(|m| {
                        if let Some(x) = &mut c.cast {
                            m.expr(x, Ctx::Copy)?;
                        }
                        if let Some(p) = &mut c.pattern {
                            m.pattern(p)?;
                        }
                        if let Some(g) = &mut c.guard {
                            m.expr(g, Ctx::Copy)?;
                        }
                        m.block(&mut c.body)
                    })?;
                    states.push(st);
                }
                let any = |c: &CatchClause| {
                    let all = |p: &Pattern| matches!(p.kind, PatternKind::Bind { .. } | PatternKind::Wildcard);
                    c.cast.is_none() && c.guard.is_none() && c.pattern.as_ref().is_none_or(all)
                };
                if !catches.iter().any(any) {
                    self.consumed = start;
                    self.throws()?;
                }
                return Ok(self.merge(states));
            }
            StmtKind::Block(b) => return self.block(b),
            StmtKind::Defer(b) => {
                let before = self.consumed.clone();
                let outside: HashSet<String> = self.vars.keys().cloned().collect();
                let this = Deferred { depth: self.depth + 1, ..Default::default() };
                let around = self.deferring.replace(this);
                self.block(b)?;
                let mut this = std::mem::replace(&mut self.deferring, around).unwrap();
                this.uses.retain(|(n, _)| outside.contains(n));
                this.sets.retain(|n| outside.contains(n));
                if let Some(d) = &mut self.deferring {
                    d.uses.extend(this.uses.iter().cloned());
                }
                if let Some((n, span)) = self.consumed.iter().find(|(k, _)| !before.contains_key(*k)) {
                    return Err(Diagnostic::error(
                        *span,
                        format!("'{}' cannot be consumed in a 'defer'", source_name(n)),
                    ));
                }
                // It runs later.
                self.consumed = before;
                self.defers.push(this);
            }
            StmtKind::LocalFunc(f) => {
                let outer = self.vars.clone();
                function(self.structs, self.sigs, self.existentials, self.moved, f, &outer)?;
            }
            StmtKind::Labeled { label, body } => {
                self.pending_label = Some(label.clone());
                let r = self.stmt(body);
                self.pending_label = None;
                return r;
            }
        }
        Ok(true)
    }

    /// At a function's exit, every consumed `inout` parameter must have a
    /// value again.
    fn check_inouts(&self) -> Result<()> {
        let mut left: Vec<(&String, &Span)> = self
            .consumed
            .iter()
            .filter(|(k, _)| self.vars.get(*k).is_some_and(|v| v.storage == Storage::InOut))
            .collect();
        left.sort_by_key(|(_, s)| s.start);
        if let Some((n, span)) = left.first() {
            let n = source_name(n);
            return Err(Diagnostic::error(
                **span,
                format!("missing reinitialization of inout parameter '{n}' after consume"),
            )
            .with_note(format!("assign '{n}' a new value before the function returns")));
        }
        Ok(())
    }

    /// Whether a stored property of the variable `name` (of type `t`) may
    /// be consumed on its own (SE-0429): `name` must be owned storage of a
    /// noncopyable struct without a `deinit`.
    fn partially_consumable(&self, name: &str, t: Type, span: Span) -> Result<bool> {
        let Some(v) = self.vars.get(name) else { return Ok(false) };
        let Type::Class(id) = t else { return Ok(false) };
        if !self.structs[id.0 as usize].noncopyable || v.storage != Storage::Owned {
            return Ok(false);
        }
        let shown = source_name(name);
        if self.sigs.values().any(|f| f.kind == FuncKind::Deinit && f.owner.is_some_and(|o| o.0 == id)) {
            return Err(Diagnostic::error(
                span,
                format!("cannot partially consume '{shown}' when it has a deinitializer"),
            ));
        }
        if v.loop_depth < self.loop_depth {
            return Err(Diagnostic::error(span, format!("'{shown}' consumed in a loop"))
                .with_note("it would be used again on the next iteration"));
        }
        Ok(true)
    }

    /// A use of the variable `name` (`self` for `self`).
    fn use_var(&mut self, name: &str, ctx: Ctx, span: Span, explicit: bool) -> Result<bool> {
        let Some(v) = self.vars.get(name).copied() else { return Ok(false) };
        let shown = source_name(name);
        if v.storage == Storage::Captured {
            if v.noncopyable {
                return Err(Diagnostic::error(
                    span,
                    format!("noncopyable '{shown}' cannot be captured by a closure or local function yet"),
                ));
            }
            return Ok(false);
        }
        if let Some(d) = &mut self.deferring
            && v.noncopyable
            && !d.sets.iter().any(|n| n == name)
        {
            d.uses.push((name.to_string(), span));
        }
        if self.consumed.contains_key(name) {
            return Err(Diagnostic::error(span, format!("'{shown}' used after consume"))
                .with_note("assign it a new value first to use it again"));
        }
        if !self.member_base {
            let prefix = format!("{name}.");
            let mut parts: Vec<&String> = self.consumed.keys().filter(|k| k.starts_with(&prefix)).collect();
            parts.sort();
            if let Some(p) = parts.first() {
                return Err(Diagnostic::error(span, format!("'{shown}' used after partial consume"))
                    .with_note(format!("'{shown}.{}' was consumed", &p[prefix.len()..])));
            }
        }
        if ctx == Ctx::Copy && v.noncopyable {
            return Err(Diagnostic::error(span, format!("noncopyable '{shown}' cannot be copied here")));
        }
        if ctx != Ctx::Consume || !(v.noncopyable || explicit) {
            return Ok(false);
        }
        match v.storage {
            Storage::Global if v.noncopyable => {
                return Err(Diagnostic::error(
                    span,
                    format!("global variable '{shown}' of noncopyable type cannot be consumed"),
                ));
            }
            Storage::Borrowed if v.noncopyable => {
                return Err(Diagnostic::error(span, format!("'{shown}' is borrowed and cannot be consumed"))
                    .with_note(if name == "self" {
                        "mark the method 'consuming' to take ownership of 'self'".to_string()
                    } else {
                        format!("declare '{shown}' as a 'consuming' parameter to take ownership")
                    }));
            }
            _ => {}
        }
        if self.escaped.contains(name) {
            return Err(Diagnostic::error(
                span,
                format!(
                    "noncopyable '{shown}' cannot be consumed when captured by an escaping closure or borrowed by a \
                     non-Escapable type"
                ),
            )
            .with_note("a local function captures it"));
        }
        if v.loop_depth < self.loop_depth {
            return Err(Diagnostic::error(span, format!("'{shown}' consumed in a loop"))
                .with_note("it would be used again on the next iteration"));
        }
        self.consumed.insert(name.to_string(), span);
        if v.storage == Storage::Owned {
            self.moved.insert(name.to_string());
            return Ok(true);
        }
        Ok(false)
    }

    fn args(&mut self, args: &mut [Arg], owned: Option<&[bool]>) -> Result<()> {
        self.args_after(None, args, owned)
    }

    /// The arguments of a call, whose receiver `on` (if any) is borrowed.
    fn args_after(&mut self, on: Option<Lent>, args: &mut [Arg], owned: Option<&[bool]>) -> Result<()> {
        let mut lent: Vec<Lent> = on.into_iter().collect();
        let escaping = self.arg_escaping.take();
        for (i, a) in args.iter_mut().enumerate() {
            let closure = matches!(a.value.kind, ExprKind::Closure(_));
            self.nonescaping_closure = closure && escaping.as_ref().is_some_and(|e| !e.get(i).copied().unwrap_or(true));
            let ctx = match (&a.value.kind, owned) {
                (ExprKind::InOut(_), _) => Ctx::Borrow,
                (_, Some(o)) if o.get(i).copied().unwrap_or(false) => Ctx::Consume,
                (_, Some(_)) => Ctx::Borrow,
                (_, None) => Ctx::Copy,
            };
            self.expr(&mut a.value, ctx)?;
            if closure || ctx == Ctx::Borrow {
                lent.extend(self.lent(&a.value));
            }
        }
        // The call uses these until it returns.
        for (path, name, span) in lent {
            if self.consumed.keys().any(|c| is_within(c, &path) || is_within(&path, c)) {
                return Err(Diagnostic::error(span, format!("'{name}' used after consume"))
                    .with_note("another argument of the same call consumes it"));
            }
        }
        Ok(())
    }

    /// The noncopyable variables, or stored properties of them, that a call
    /// borrows with the argument `e`.
    fn lent(&self, e: &Expr) -> Vec<Lent> {
        match &e.kind {
            ExprKind::Paren(x)
            | ExprKind::InOut(x)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::BindOptional(x)
            | ExprKind::OptionalEval(x) => self.lent(x),
            ExprKind::Closure(c) => {
                let used = c.captures.iter().filter(|cap| self.vars.get(&cap.name).is_some_and(|v| v.noncopyable));
                used.map(|cap| (cap.name.clone(), source_name(&cap.name).to_string(), e.span)).collect()
            }
            _ if !self.is_nc(e.ty) => Vec::new(),
            ExprKind::Name(n) => vec![(n.clone(), source_name(n).to_string(), e.span)],
            ExprKind::SelfRef => vec![("self".into(), "self".into(), e.span)],
            ExprKind::Member(base, field, _) => {
                let of = self.lent(base).pop();
                of.map(|(path, name, _)| (format!("{path}.{field}"), name, e.span)).into_iter().collect()
            }
            _ => Vec::new(),
        }
    }

    fn expr(&mut self, e: &mut Expr, ctx: Ctx) -> Result<()> {
        check_type(self.structs, e.ty, Some(e.span))?;
        let nc = self.is_nc(e.ty);
        let throwing = throwing_call(self.sigs, self.existentials, e);
        match &mut e.kind {
            ExprKind::Name(n) => {
                let n = n.clone();
                if self.use_var(&n, if nc { ctx } else { Ctx::Borrow }, e.span, false)? {
                    // An implicit move out of local storage.
                    let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
                    let ty = inner.ty;
                    *e = Expr::new(ExprKind::Consume(Box::new(inner)), e.span);
                    e.ty = ty;
                }
                return Ok(());
            }
            ExprKind::SelfRef => {
                if self.use_var("self", if nc { ctx } else { Ctx::Borrow }, e.span, false)? {
                    let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
                    let ty = inner.ty;
                    *e = Expr::new(ExprKind::Consume(Box::new(inner)), e.span);
                    e.ty = ty;
                }
                return Ok(());
            }
            ExprKind::Consume(x) => {
                let name = match &x.kind {
                    ExprKind::Name(n) => n.clone(),
                    _ => "self".to_string(),
                };
                if ctx == Ctx::Copy && nc {
                    return Err(Diagnostic::error(e.span, format!("noncopyable type '{}' cannot be used here", e.ty)));
                }
                self.use_var(&name, Ctx::Consume, e.span, true)?;
                return Ok(());
            }
            ExprKind::Member(base, field, fspan) => {
                let root = match &base.kind {
                    ExprKind::Name(n) if self.vars.contains_key(n) => Some(n.clone()),
                    ExprKind::SelfRef if self.vars.contains_key("self") => Some("self".to_string()),
                    _ => None,
                };
                if let Some(r) = &root {
                    let path = format!("{r}.{field}");
                    if self.consumed.contains_key(&path) {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("'{}.{field}' used after consume", source_name(r)),
                        )
                        .with_note("assign it a new value first to use it again"));
                    }
                    if nc && ctx == Ctx::Consume && self.partially_consumable(r, base.ty, *fspan)? {
                        self.member_base = true;
                        let res = self.expr(base, Ctx::Borrow);
                        self.member_base = false;
                        res?;
                        self.consumed.insert(path, e.span);
                        let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, e.span));
                        let ty = inner.ty;
                        *e = Expr::new(ExprKind::Consume(Box::new(inner)), e.span);
                        e.ty = ty;
                        return Ok(());
                    }
                }
                if nc && ctx == Ctx::Consume {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("cannot consume noncopyable stored property '{field}'"),
                    )
                    .with_note("only whole variables and parameters can be consumed"));
                }
                if nc && ctx == Ctx::Copy {
                    return Err(Diagnostic::error(e.span, format!("noncopyable type '{}' cannot be used here", e.ty)));
                }
                self.member_base = root.is_some();
                let res = self.expr(base, Ctx::Borrow);
                self.member_base = false;
                return res;
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. } if n == crate::sema::SWAP_CONTENTS => {
                self.expr(&mut args[0].value, Ctx::Borrow)?;
                return self.expr(&mut args[1].value, Ctx::Consume);
            }
            ExprKind::Call { callee, args, target } => {
                match target {
                    CallTarget::Func(sym) => {
                        let owned = self.sigs.get(sym.as_str()).map(|s| s.owned.clone());
                        if let Callee::Value(f) = callee {
                            self.expr(f, Ctx::Borrow)?;
                        }
                        self.arg_escaping = self.sigs.get(sym.as_str()).map(|s| s.escaping.clone());
                        self.args(args, Some(owned.as_deref().unwrap_or(&[])))?;
                        let captures = self.sigs.get(sym.as_str()).map(|s| s.captures.clone()).unwrap_or_default();
                        for cap in captures {
                            self.use_var(&cap.name, Ctx::Borrow, e.span, false)?;
                            if self.vars.get(&cap.name).is_some_and(|v| v.noncopyable) {
                                self.escaped.insert(cap.name);
                            }
                        }
                    }
                    CallTarget::Method { symbol, .. } | CallTarget::Super(symbol) => {
                        let sig = self.sigs.get(symbol.as_str()).cloned();
                        let mut on = None;
                        if let Callee::Method(recv, _, _) = callee {
                            let rctx =
                                if sig.as_ref().is_some_and(|s| s.consuming_self) { Ctx::Consume } else { Ctx::Borrow };
                            self.expr(recv, rctx)?;
                            if rctx == Ctx::Borrow {
                                on = self.lent(recv).pop();
                            }
                        }
                        self.arg_escaping = sig.as_ref().map(|s| s.escaping.clone());
                        let owned = sig.map(|s| s.owned).unwrap_or_default();
                        self.args_after(on, args, Some(&owned))?;
                    }
                    // An enum case takes ownership of its associated values.
                    CallTarget::EnumCase(..) => {
                        let owned = vec![true; args.len()];
                        self.args(args, Some(&owned))?;
                    }
                    // A closure borrows its arguments.
                    CallTarget::Closure => {
                        if let Callee::Value(f) = callee {
                            self.expr(f, Ctx::Borrow)?;
                        }
                        self.args(args, Some(&[]))?;
                    }
                    _ => {
                        match callee {
                            Callee::Method(recv, _, _) => self.expr(recv, Ctx::Borrow)?,
                            Callee::Value(f) => self.expr(f, Ctx::Borrow)?,
                            _ => {}
                        }
                        self.args(args, None)?;
                    }
                }
                if nc && ctx == Ctx::Copy {
                    return Err(Diagnostic::error(e.span, format!("noncopyable type '{}' cannot be used here", e.ty)));
                }
                return if throwing { self.throws() } else { Ok(()) };
            }
            ExprKind::Closure(c) => {
                // A closure passed for a non-escaping parameter borrows the
                // noncopyable variables it uses for the duration of the call.
                let nonescaping = std::mem::take(&mut self.nonescaping_closure);
                // See `Checker::local_func_value`.
                let local_func = c.body.stmts.iter().any(|s| s.span == e.span);
                for cap in &c.captures {
                    let n = cap.name.clone();
                    self.use_var(&n, Ctx::Borrow, e.span, false)?;
                    if !nonescaping && self.vars.get(&n).is_some_and(|v| v.noncopyable) {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("noncopyable '{}' cannot be captured by an escaping closure", source_name(&n)),
                        )
                        .with_note("pass the closure directly to a non-escaping parameter to borrow it"));
                    }
                    if local_func && self.vars.get(&n).is_some_and(|v| v.noncopyable) {
                        self.escaped.insert(n);
                    }
                }
                let outer = self.vars.clone();
                let mut inner = Mover::new(self.structs, self.sigs, self.existentials, self.moved, false);
                for (name, v) in outer {
                    let storage = if v.noncopyable && nonescaping { Storage::Borrowed } else { Storage::Captured };
                    inner.vars.insert(name, VarState { storage, ..v });
                }
                // A closure borrows its arguments.
                for ((name, ..), &t) in c.params.iter().zip(&c.param_types) {
                    if inner.is_nc(t) {
                        let v = VarState { storage: Storage::Borrowed, noncopyable: true, loop_depth: 0 };
                        inner.vars.insert(name.clone(), v);
                    }
                }
                inner.block(&mut c.body)?;
                return Ok(());
            }
            // Like Swift, wrapping a noncopyable variable in an optional
            // must be marked with `consume`.
            ExprKind::InjectOptional(x)
                if self.is_nc(x.ty)
                    && matches!(&x.kind, ExprKind::Name(n) if !n.starts_with("$try"))
                        | matches!(x.kind, ExprKind::SelfRef) =>
            {
                return Err(Diagnostic::error(x.span, format!("implicit conversion to '{}' is consuming", e.ty))
                    .with_note("add 'consume' to make consumption explicit"));
            }
            ExprKind::Paren(x)
            | ExprKind::Try(_, x)
            | ExprKind::Await(x)
            | ExprKind::InjectOptional(x)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::BindOptional(x)
            | ExprKind::OptionalEval(x) => return self.expr(x, ctx),
            // Comparing with `nil` borrows.
            ExprKind::Binary(BinOp::Eq | BinOp::Ne, a, b)
                if matches!(a.kind, ExprKind::Nil) || matches!(b.kind, ExprKind::Nil) =>
            {
                self.expr(a, Ctx::Borrow)?;
                return self.expr(b, Ctx::Borrow);
            }
            // `a ?? b` consumes both sides.
            ExprKind::Coalesce(a, b) if nc => {
                self.expr(a, Ctx::Consume)?;
                return self.expr(b, Ctx::Consume);
            }
            ExprKind::InOut(x) => return self.expr(x, Ctx::Borrow),
            _ => {}
        }
        if nc && ctx == Ctx::Copy {
            return Err(Diagnostic::error(e.span, format!("noncopyable type '{}' cannot be used here", e.ty)));
        }
        let mut res = Ok(());
        for_each_child(e, &mut |c| {
            if res.is_ok() {
                res = self.expr(c, Ctx::Copy);
            }
        });
        res
    }
}

/// The variables a pattern binds.
fn bound_names(p: &Pattern, out: &mut Vec<String>) {
    match &p.kind {
        PatternKind::Bind { name, .. } => out.push(name.clone()),
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, p)| bound_names(p, out)),
        PatternKind::OptionalSome(sub) => bound_names(sub, out),
        PatternKind::Tuple(elems) => elems.iter().for_each(|p| bound_names(p, out)),
        _ => {}
    }
}

/// Calls `f` on each direct subexpression of `e` (not of closures).
pub(crate) fn for_each_child(e: &mut Expr, f: &mut impl FnMut(&mut Expr)) {
    match &mut e.kind {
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
        | ExprKind::Closure(_) => {}
        ExprKind::Str(parts) => {
            for p in parts {
                if let InterpPart::Expr(x) = p {
                    f(x);
                }
            }
        }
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
        | ExprKind::InOut(a) => f(a),
        ExprKind::Cast { value, .. } => f(value),
        ExprKind::Binary(_, a, b) | ExprKind::Coalesce(a, b) | ExprKind::Subscript(a, b) => {
            f(a);
            f(b);
        }
        ExprKind::Ternary(a, b, c) | ExprKind::DictDefault(a, b, c) => {
            f(a);
            f(b);
            f(c);
        }
        ExprKind::Tuple(es) => es.iter_mut().for_each(|(_, x)| f(x)),
        ExprKind::ArrayLit(es) => es.iter_mut().for_each(f),
        ExprKind::DictLit(es) => es.iter_mut().for_each(|(k, v)| {
            f(k);
            f(v);
        }),
        ExprKind::Call { callee, args, .. } => {
            match callee {
                Callee::Method(r, _, _) => f(r),
                Callee::Value(v) => f(v),
                _ => {}
            }
            args.iter_mut().for_each(|a| f(&mut a.value));
        }
    }
}
