//! Error handling: `throws`/`throws(E)` functions, `throw`, `try`,
//! `try?`, `try!` and `do`/`catch`. Errors are `any Error` values; a typed
//! `throws(E)` restricts what a function may throw but uses the same
//! representation.

use super::*;

impl Checker {
    /// The type `any Error`.
    pub(super) fn error_type(&mut self, span: Span) -> Result<Type> {
        self.existential_type(&[("Error".to_string(), span)])
    }

    /// Whether values of `t` can be thrown.
    pub(super) fn is_error_type(&self, t: Type) -> bool {
        if t.existential_protos().is_some_and(|ps| ps == ["Error"]) || self.conforms_to(t, "Error") {
            return true;
        }
        // Signatures are resolved before conformances are registered.
        let Some(id) = self.member_owner(t) else { return false };
        let name = &self.struct_info(id).name;
        self.declared_conforms
            .get(name)
            .is_some_and(|d| self.protocol_closure(d.iter().map(|(p, _)| p.clone())).iter().any(|p| p == "Error"))
    }

    /// Checks that an error of type `t` thrown at `span` is handled or may
    /// propagate. `call` tells a throwing call from a `throw` statement.
    pub(super) fn thrown_ok(&mut self, mut t: Type, span: Span, call: bool) -> Result<()> {
        let any = self.error_type(span)?;
        let mut via_catch = false;
        for c in self.throw_ctx.iter().rev() {
            if let ThrowCtx::Do(_, wants) = *c
                && !via_catch
            {
                // (A `throw` gives an `any Error`, a call what it throws.)
                let given = if call || wants.is_some() { t } else { any };
                if let Some(ft) = wants.filter(|ft| *ft != any && *ft != t) {
                    return Err(Diagnostic::error(
                        span,
                        format!("thrown expression type '{t}' cannot be converted to error type '{ft}'"),
                    ));
                }
                if let Some(all) = self.caught.last_mut() {
                    *all = Some(all.map_or(given, |a| if a == given { a } else { any }));
                }
            }
            match *c {
                ThrowCtx::Do(true, _) | ThrowCtx::TopLevel => return Ok(()),
                // The catch clauses rethrow what they do not handle, of a
                // type that the end of the statement knows.
                ThrowCtx::Do(false, _) => {
                    t = any;
                    via_catch = true;
                }
                ThrowCtx::Func(Some(_)) if via_catch && !self.rethrowing => return Ok(()),
                ThrowCtx::Func(Some(_)) if self.rethrowing => {
                    let what = if call { "call can throw, but the error is not handled; " } else { "" };
                    let rule = "a function declared 'rethrows' may only throw if its parameter does";
                    return Err(Diagnostic::error(span, format!("{what}{rule}")));
                }
                ThrowCtx::Func(Some(ft)) if ft == any || ft == t => return Ok(()),
                ThrowCtx::Func(Some(ft)) if ft.to_string() != NO_VALUE => {
                    return Err(Diagnostic::error(
                        span,
                        format!("thrown expression type '{t}' cannot be converted to error type '{ft}'"),
                    ));
                }
                // (An initializer `init?` only throws to return `nil`.)
                ThrowCtx::Func(_) => {
                    let msg = if via_catch {
                        "errors thrown from here are not handled because the enclosing catch is not exhaustive"
                    } else if call {
                        "errors thrown from here are not handled"
                    } else {
                        "error is not handled because the enclosing function is not declared 'throws'"
                    };
                    return Err(Diagnostic::error(span, msg));
                }
            }
        }
        Ok(())
    }

    /// After checking `e`: a call of a throwing function must be marked
    /// with `try` and its errors handled.
    pub(super) fn check_effects(&mut self, e: &Expr) -> Result<()> {
        self.check_async(e)?;
        let sym = match &e.kind {
            ExprKind::Call {
                target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. } | CallTarget::Super(s),
                ..
            } => s,
            // A call of a closure value of a throwing function type.
            ExprKind::Call { target: CallTarget::Closure, callee: Callee::Value(f), .. } if f.ty.func_throws() => {
                let error = match f.ty.func_error() {
                    Some(error) => error,
                    None => self.error_type(e.span)?,
                };
                return self.passed_on(error, e.span);
            }
            // A throwing requirement called on an `any P` value.
            ExprKind::Call { target: CallTarget::Witness(_), .. } => {
                return match witness_throws(&self.existentials, e) {
                    Some(t) => self.passed_on(t, e.span),
                    None => Ok(()),
                };
            }
            _ => return Ok(()),
        };
        let Some(t) = self.all_sigs.get(sym).and_then(|s| s.throws) else { return Ok(()) };
        // A `rethrows` function throws only if a function argument throws.
        if self.all_sigs[sym].rethrows
            && let ExprKind::Call { args, .. } = &e.kind
        {
            return match args.iter().any(|a| given_throws(&a.value)) {
                true => self.passed_on(t, e.span),
                false => Ok(()),
            };
        }
        self.try_marked(t, e.span)
    }

    /// The same for what may be a parameter's error in a `rethrows` function.
    fn passed_on(&mut self, t: Type, span: Span) -> Result<()> {
        let saved = std::mem::replace(&mut self.rethrowing, false);
        let r = self.try_marked(t, span);
        self.rethrowing = saved;
        r
    }

    /// `a && (try f())`: the right side of `&&`, `||` and `??` is evaluated
    /// only sometimes, so Swift wants `try` before the whole expression.
    pub(super) fn operator_try(&self, l: &Expr, r: &Expr) -> Result<()> {
        if self.try_depth > 0 || !expr_throws(r) {
            return Ok(());
        }
        // The operator sits between the two sides, usually after a space.
        let at = if r.span.start > l.span.end + 1 { l.span.end + 1 } else { l.span.end };
        Err(Diagnostic::error(Span::new(at, at + 1), "operator can throw but expression is not marked with 'try'")
            .with_note("write 'try' before the whole expression"))
    }

    /// A call that throws `t`: it must be marked with `try`, and its errors
    /// handled.
    fn try_marked(&mut self, t: Type, span: Span) -> Result<()> {
        if self.try_depth == 0 {
            return Err(Diagnostic::error(span, "call can throw but is not marked with 'try'")
                .with_note("mark the call with 'try', or use 'try?' or 'try!'"));
        }
        self.thrown_ok(t, span, true)
    }

    /// `try x`, `try? x`, `try! x`.
    pub(super) fn try_expr(&mut self, kind: TryKind, inner: &mut Expr, expected: Option<Type>) -> Result<Type> {
        self.try_depth += 1;
        if kind != TryKind::Plain {
            self.throw_ctx.push(ThrowCtx::Do(true, None));
            self.caught.push(None);
        }
        let want = if kind == TryKind::Optional { expected.and_then(|t| t.optional_inner()) } else { expected };
        let r = self.expr(inner, want);
        if kind != TryKind::Plain {
            self.throw_ctx.pop();
            self.caught.pop();
        }
        self.try_depth -= 1;
        let mut t = r?;
        if kind == TryKind::Optional {
            if t == Type::Nil {
                return Err(Diagnostic::error(inner.span, "'nil' requires a contextual type"));
            }
            t = self.value_of(inner, t);
        }
        Ok(match kind {
            // `try?` on an optional does not add another level.
            TryKind::Optional if t.optional_inner().is_some() => t,
            TryKind::Optional => Type::optional(t),
            _ => t,
        })
    }

    /// `throw value`.
    pub(super) fn throw_stmt(&mut self, e: &mut Expr, span: Span) -> Result<()> {
        // In a `throws(E)` function, `throw .case` is a case of `E`.
        let any = self.error_type(span)?;
        let expected = match self.throw_ctx.last() {
            Some(ThrowCtx::Func(Some(ft)) | ThrowCtx::Do(_, Some(ft))) if *ft != any => Some(*ft),
            _ => None,
        };
        let t = self.expr(e, expected)?;
        if is_never(t) {
            // (There is no such value.)
            return self.convert(e, any);
        }
        if !self.is_error_type(t) {
            return Err(Diagnostic::error(e.span, format!("thrown expression type '{t}' does not conform to 'Error'")));
        }
        self.thrown_ok(t, span, false)?;
        let any = self.error_type(span)?;
        self.convert(e, any)
    }

    /// `do { ... } catch ... { ... }`.
    pub(super) fn do_catch(
        &mut self,
        throws: Option<&TypeRef>,
        body: &mut Block,
        catches: &mut Vec<CatchClause>,
        error_var: &mut String,
        span: Span,
    ) -> Result<()> {
        let any = self.error_type(span)?;
        let catch_all = |c: &CatchClause| {
            c.ty.is_none()
                && c.guard.is_none()
                && c.pattern.as_ref().is_none_or(|p| matches!(p.kind, PatternKind::Bind { .. } | PatternKind::Wildcard))
        };
        let exhaustive = catches.last().is_some_and(catch_all);
        let wants = throws.map(|t| self.thrown_type(t)).transpose()?;
        self.throw_ctx.push(ThrowCtx::Do(exhaustive, wants));
        self.caught.push(None);
        let r = self.block(body);
        self.throw_ctx.pop();
        let caught = self.caught.pop().flatten();
        r?;
        // What the clauses see: what the statement says, or what all calls
        // in it throw.
        // (In a generic function whose `E` is `Never` nothing does.)
        let never = self.type_params.values().copied().find(|t| is_never(*t));
        let caught = wants.or(caught).or(never).unwrap_or(any);
        if caught != any {
            self.type_catches(catches, caught);
        }
        let rethrowing = std::mem::replace(&mut self.rethrowing, false);
        self.scopes.push(HashMap::new());
        let r = (|| -> Result<()> {
            *error_var = self.declare("$error", span, any, false)?;
            for c in catches.iter_mut() {
                self.scopes.push(HashMap::new());
                let r = self.catch_clause(c, any, error_var);
                self.scopes.pop();
                r?;
            }
            Ok(())
        })();
        self.scopes.pop();
        r?;
        if !exhaustive {
            let checked = self.thrown_ok(caught, span, true);
            self.rethrowing = rethrowing;
            if let Err(e) = checked {
                if e.message.starts_with("thrown expression type") {
                    return Err(e);
                }
                return Err(Diagnostic::error(
                    span,
                    "errors thrown from here are not handled because the enclosing catch is not exhaustive",
                )
                .with_note("add a 'catch' clause without a pattern"));
            }
            // What the clauses do not handle goes further out.
            let mut v = Expr::new(ExprKind::Name(error_var.clone()), span);
            v.ty = any;
            catches.push(CatchClause {
                ty: None,
                pattern: Some(Pattern { kind: PatternKind::Wildcard, span }),
                guard: None,
                body: Block { stmts: vec![Stmt { kind: StmtKind::Throw(v), span }] },
                span,
                cast: None,
            });
        }
        self.rethrowing = rethrowing;
        Ok(())
    }

    /// The type that `throws(E)` names.
    pub(super) fn thrown_type(&mut self, t: &TypeRef) -> Result<Type> {
        if matches!(&t.kind, TypeRefKind::Name(n) if n == "Error") && self.param("Error").is_none() {
            return self.error_type(t.span);
        }
        // A generic parameter checked with a stand-in type.
        if let TypeRefKind::Name(n) = &t.kind
            && let Some(ps) = self.placeholders.get(n.split('.').next().unwrap()).cloned()
        {
            let member = n.contains('.');
            if member || self.protocol_closure(ps).iter().any(|p| p == "Error") {
                return Ok(Type::any_error());
            }
            let message = format!("thrown type '{n}' does not conform to the 'Error' protocol");
            return Err(Diagnostic::error(t.span, message));
        }
        let ty = self.resolve_value_type(t)?;
        if ty != Type::Unknown && !is_never(ty) && !self.is_error_type(ty) {
            return Err(Diagnostic::error(
                t.span,
                format!("thrown type '{ty}' does not conform to the 'Error' protocol"),
            ));
        }
        Ok(ty)
    }

    /// Lets the clauses of a `do` that only throws errors of type `t` see
    /// them as such: `catch .late` is `catch .late as Failure`. One that
    /// takes every error starts with `let error = $error as! Failure`.
    fn type_catches(&mut self, catches: &mut [CatchClause], t: Type) {
        for c in catches.iter_mut().filter(|c| c.ty.is_none()) {
            let ty = self.written(t, c.span);
            if matches!(c.pattern.as_ref().map(|p| &p.kind), Some(PatternKind::Wildcard)) {
                continue;
            }
            let error = || Pattern {
                kind: PatternKind::Bind { name: "error".into(), mutable: false, ty: Type::Unknown },
                span: c.span,
            };
            let p = c.pattern.take().unwrap_or_else(error);
            match p.kind {
                PatternKind::Bind { name, mutable, .. } if c.guard.is_none() => {
                    let kind = ExprKind::Cast {
                        value: Box::new(Expr::new(ExprKind::Name("$error".into()), c.span)),
                        kind: CastKind::AsForced,
                        ty,
                        target: Type::Unknown,
                    };
                    let bound = name.clone();
                    let kind = StmtKind::VarDecl {
                        name,
                        name_span: p.span,
                        mutable,
                        ty: None,
                        init: Some(Expr::new(kind, c.span)),
                        resolved: Type::Unknown,
                    };
                    let again = |s: &Stmt| matches!(&s.kind, StmtKind::VarDecl { name, .. } if *name == bound);
                    if c.body.stmts.iter().any(again) {
                        let stmts = std::mem::take(&mut c.body.stmts);
                        c.body.stmts.push(Stmt { kind: StmtKind::Block(Block { stmts }), span: c.span });
                    }
                    c.body.stmts.insert(0, Stmt { kind, span: p.span });
                    c.pattern = Some(Pattern { kind: PatternKind::Wildcard, span: p.span });
                }
                _ => {
                    c.pattern = Some(p);
                    c.ty = Some(ty);
                }
            }
        }
    }

    fn catch_clause(&mut self, c: &mut CatchClause, any: Type, error_var: &str) -> Result<()> {
        if let Some(tr) = &c.ty {
            let et = self.resolve_value_type(tr)?;
            if !self.is_error_type(et) {
                return Err(Diagnostic::error(
                    tr.span,
                    format!("type '{et}' does not conform to the 'Error' protocol"),
                ));
            }
            let mut value = Expr::new(ExprKind::Name("$error".into()), c.span);
            value.ty = any;
            let mut cast = Expr::new(
                ExprKind::Cast {
                    value: Box::new(value),
                    kind: CastKind::AsOptional,
                    ty: tr.clone(),
                    target: Type::Unknown,
                },
                tr.span,
            );
            self.expr(&mut cast, None)?;
            c.cast = Some(cast);
            if let Some(p) = &mut c.pattern {
                self.pattern(p, et)?;
            }
        } else {
            let p = c.pattern.get_or_insert_with(|| Pattern {
                kind: PatternKind::Bind { name: "error".into(), mutable: false, ty: Type::Unknown },
                span: c.span,
            });
            self.pattern(p, any)?;
        }
        let _ = error_var;
        if let Some(g) = &mut c.guard {
            self.cond(g)?;
        }
        // (`let error = error as NSError` is another variable.)
        self.block(&mut c.body)
    }
}

/// Whether a closure body throws: it has a `try` or `throw` that no
/// exhaustive `do`/`catch` handles (nested closures aside).
pub(super) fn closure_throws(b: &Block) -> bool {
    b.stmts.iter().any(stmt_throws)
}

fn stmt_throws(s: &Stmt) -> bool {
    let block = |b: &Block| b.stmts.iter().any(stmt_throws);
    let conds = |cs: &[Cond]| {
        cs.iter().any(|c| match c {
            Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => expr_throws(e),
        })
    };
    match &s.kind {
        StmtKind::Throw(_) => true,
        StmtKind::DoCatch { body, catches, .. } => {
            let caught = catches.last().is_some_and(|c| {
                c.ty.is_none()
                    && c.guard.is_none()
                    && c.pattern
                        .as_ref()
                        .is_none_or(|p| matches!(p.kind, PatternKind::Bind { .. } | PatternKind::Wildcard))
            });
            (!caught && block(body)) || catches.iter().any(|c| block(&c.body))
        }
        StmtKind::VarDecl { init, .. } => init.as_ref().is_some_and(expr_throws),
        StmtKind::Assign { target, value, .. } => expr_throws(target) || expr_throws(value),
        StmtKind::Expr(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } => expr_throws(e),
        StmtKind::If { conds: cs, then, els } => conds(cs) || block(then) || els.as_ref().is_some_and(block),
        StmtKind::Guard { conds: cs, els } => conds(cs) || block(els),
        StmtKind::While { conds: cs, body } => conds(cs) || block(body),
        StmtKind::Switch { subject, cases } => {
            expr_throws(subject) || cases.iter().any(|c| c.guard.as_ref().is_some_and(expr_throws) || block(&c.body))
        }
        StmtKind::RepeatWhile { body, cond } => block(body) || expr_throws(cond),
        StmtKind::ForRange { lo, hi, body, .. } => expr_throws(lo) || expr_throws(hi) || block(body),
        StmtKind::ForEach { seq, body, .. } => expr_throws(seq) || block(body),
        StmtKind::Block(b) | StmtKind::Defer(b) => block(b),
        StmtKind::Labeled { body, .. } => stmt_throws(body),
        _ => false,
    }
}

pub(super) fn expr_throws(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Try(TryKind::Plain, _) => true,
        ExprKind::Closure(_) => false,
        _ => definite::children(e).into_iter().any(expr_throws),
    }
}

/// Puts every throwing call at the root of a statement, as the initializer
/// of a `let` or an expression statement, so that backends can leave for
/// the error handler right after the call with no temporaries in flight.
/// Values evaluated before a throwing call in the same statement move into
/// `let`s first, keeping Swift's left-to-right order. `try?` and `try!`
/// become `do`/`catch` statements.
/// Returns the hidden variables it declared at top level, which are globals.
/// The error type thrown by a witness-table call `e` on an `any P` value,
/// if its requirement throws.
pub fn witness_throws(existentials: &HashMap<TyId, Vec<Req>>, e: &Expr) -> Option<Type> {
    let ExprKind::Call { target: CallTarget::Witness(slot), callee: Callee::Method(recv, _, _), .. } = &e.kind else {
        return None;
    };
    let Type::Existential(tid) = recv.ty else { return None };
    existentials.get(&tid)?.get(*slot)?.throws
}

pub(super) fn normalize(
    program: &mut Program,
    sigs: &HashMap<String, FuncSig>,
    existentials: &HashMap<TyId, Vec<Req>>,
    any: Type,
) -> Result<Vec<(String, Type)>> {
    let mut globals = Vec::new();
    let mut n = Normalizer { sigs, existentials, counter: 0, any };
    let items = std::mem::take(&mut program.items);
    for mut item in items {
        match &mut item {
            Item::Stmt(s) => {
                let mut out = Vec::new();
                n.stmt(s.clone(), &mut out)?;
                for s in &out {
                    if let StmtKind::VarDecl { name, resolved, .. } = &s.kind
                        && name.starts_with('$')
                    {
                        globals.push((name.clone(), *resolved));
                    }
                }
                program.items.extend(out.into_iter().map(Item::Stmt));
                continue;
            }
            Item::Func(f) => n.block(&mut f.body)?,
            Item::Struct(StructDecl { methods, .. }) | Item::Enum(EnumDecl { methods, .. }) => {
                for f in methods {
                    n.block(&mut f.body)?;
                }
            }
            _ => {}
        }
        program.items.push(item);
    }
    Ok(globals)
}

struct Normalizer<'a> {
    sigs: &'a HashMap<String, FuncSig>,
    existentials: &'a HashMap<TyId, Vec<Req>>,
    counter: usize,
    any: Type,
}

/// How a subexpression is evaluated relative to its siblings.
#[derive(Clone, Copy, PartialEq)]
enum Eval {
    Always,
    /// Only sometimes (`&&`, `??`, ternary branches): cannot be hoisted.
    Maybe,
    /// Storage accessed in place (`&x`, a mutating receiver): left alone.
    Place,
}

/// The value an optional chain starts from: `x` in `x?.a?.b`.
fn chain_root(e: &mut Expr) -> Option<&mut Expr> {
    fn has_bind(e: &Expr) -> bool {
        match &e.kind {
            ExprKind::BindOptional(_) => true,
            ExprKind::OptionalEval(_) | ExprKind::Closure(_) => false,
            _ => definite::children(e).first().is_some_and(|c| has_bind(c)),
        }
    }
    match &e.kind {
        ExprKind::BindOptional(a) => {
            let deeper = has_bind(a);
            let ExprKind::BindOptional(a) = &mut e.kind else { unreachable!() };
            return if deeper { chain_root(a) } else { Some(a) };
        }
        ExprKind::Closure(_) => return None,
        _ => {}
    }
    let first = children(e).into_iter().next()?;
    chain_root(first.0)
}

/// Whether the argument `e` is a function that throws, or an optional one.
fn given_throws(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::InjectOptional(e) | ExprKind::Paren(e) => given_throws(e),
        ExprKind::Nil => false,
        ExprKind::Closure(c) => c.throws,
        // A closure with a capture list is made by another one: `{ [a] in f }`.
        ExprKind::Call { callee: Callee::Value(f), target: CallTarget::Closure, .. } => match &f.kind {
            ExprKind::Closure(c) => match &c.body.stmts[..] {
                [Stmt { kind: StmtKind::Expr(x) | StmtKind::Return(Some(x)), .. }] => given_throws(x),
                _ => e.ty.func_throws(),
            },
            _ => e.ty.optional_inner().unwrap_or(e.ty).func_throws(),
        },
        _ => e.ty.optional_inner().unwrap_or(e.ty).func_throws(),
    }
}

/// Whether `e` is (part of) a variable, rather than the result of a call.
fn is_storage(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Name(_) | ExprKind::SelfRef => true,
        ExprKind::Member(b, ..)
        | ExprKind::TupleField(b, _)
        | ExprKind::Subscript(b, _)
        | ExprKind::DictDefault(b, ..)
        | ExprKind::ForceUnwrap(b)
        | ExprKind::BindOptional(b)
        | ExprKind::InOut(b)
        | ExprKind::Access(b, _)
        | ExprKind::Upcast(b)
        | ExprKind::Paren(b) => is_storage(b),
        _ => false,
    }
}

/// Puts the variable `v` where the chain `e` starts, in place of `x?`, and
/// gives back `x`.
fn unbind(e: &mut Expr, v: &str) -> Option<Expr> {
    match &mut e.kind {
        ExprKind::BindOptional(a) => {
            if let Some(deeper) = unbind(a, v) {
                return Some(deeper);
            }
            let ExprKind::BindOptional(a) = std::mem::replace(&mut e.kind, ExprKind::Name(v.to_string())) else {
                unreachable!()
            };
            Some(*a)
        }
        ExprKind::OptionalEval(_) | ExprKind::Closure(_) => None,
        _ => unbind(children(e).into_iter().next()?.0, v),
    }
}

fn unsupported_try(span: Span) -> Diagnostic {
    Diagnostic::error(span, "'try' is not supported in this position yet")
        .with_note("move the throwing call into its own 'let' first")
}

/// Whether `e` itself is a call that may throw.
pub(super) fn throwing_call(sigs: &HashMap<String, FuncSig>, existentials: &HashMap<TyId, Vec<Req>>, e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call {
            target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. } | CallTarget::Super(s),
            args,
            ..
        } => sigs
            .get(s)
            .is_some_and(|sig| sig.throws.is_some() && (!sig.rethrows || args.iter().any(|a| given_throws(&a.value)))),
        ExprKind::Call { target: CallTarget::Closure, callee: Callee::Value(f), .. } => f.ty.func_throws(),
        ExprKind::Call { target: CallTarget::Witness(_), .. } => witness_throws(existentials, e).is_some(),
        _ => false,
    }
}

impl Normalizer<'_> {
    fn throwing_call(&self, e: &Expr) -> bool {
        throwing_call(self.sigs, self.existentials, e)
    }

    /// Whether evaluating `e` may throw or contains `try?`/`try!` (closure
    /// bodies aside).
    fn effect(&self, e: &mut Expr) -> bool {
        if self.throwing_call(e) || matches!(e.kind, ExprKind::Try(TryKind::Optional | TryKind::Forced, _)) {
            return true;
        }
        if matches!(e.kind, ExprKind::Closure(_)) {
            return false;
        }
        children(e).into_iter().any(|(c, _)| self.effect(c))
    }

    fn fresh(&mut self) -> String {
        self.counter += 1;
        format!("$try{}", self.counter)
    }

    fn name(&self, n: &str, ty: Type, span: Span) -> Expr {
        let mut e = Expr::new(ExprKind::Name(n.to_string()), span);
        e.ty = ty;
        e
    }

    /// Moves `e` into a new `let`, leaving a reference to it.
    fn hoist(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) {
        let n = self.fresh();
        let (span, ty) = (e.span, e.ty);
        let init = std::mem::replace(e, self.name(&n, ty, span));
        out.push(Stmt {
            kind: StmtKind::VarDecl {
                mutable: false,
                name: n,
                name_span: span,
                ty: None,
                init: Some(init),
                resolved: ty,
            },
            span,
        });
    }

    /// Moves the subscripts of an assignment's target that call anything
    /// into `let`s.
    fn hoist_indices(&mut self, t: &mut Expr, out: &mut Vec<Stmt>) {
        match &mut t.kind {
            ExprKind::Subscript(base, index) => {
                self.hoist_indices(base, out);
                if crate::codegen_c::contains_call(index) {
                    self.hoist(index, out);
                }
            }
            ExprKind::Member(base, ..) | ExprKind::TupleField(base, _) | ExprKind::Paren(base) => {
                self.hoist_indices(base, out)
            }
            _ => {}
        }
    }

    /// Moves the throwing call that the place `t` starts at, if it does, into
    /// a `let`: `try bank[1].name = "x"` where the getter of `bank[1]` throws.
    fn hoist_start(&mut self, t: &mut Expr, out: &mut Vec<Stmt>) -> Result<()> {
        if matches!(t.kind, ExprKind::Call { .. }) {
            return if self.effect(t) { self.value(t, out) } else { Ok(()) };
        }
        match &mut t.kind {
            ExprKind::Subscript(base, _)
            | ExprKind::Member(base, ..)
            | ExprKind::TupleField(base, _)
            | ExprKind::Upcast(base)
            | ExprKind::ForceUnwrap(base)
            | ExprKind::InOut(base)
            | ExprKind::Access(base, _)
            | ExprKind::Paren(base) => self.hoist_start(base, out),
            _ => Ok(()),
        }
    }

    fn block(&mut self, b: &mut Block) -> Result<()> {
        let mut out = Vec::new();
        for s in std::mem::take(&mut b.stmts) {
            self.stmt(s, &mut out)?;
        }
        b.stmts = out;
        Ok(())
    }

    /// Normalizes closure bodies inside `e`.
    fn closures(&mut self, e: &mut Expr) -> Result<()> {
        if let ExprKind::Closure(c) = &mut e.kind {
            return self.block(&mut c.body);
        }
        for (c, _) in children(e) {
            self.closures(c)?;
        }
        Ok(())
    }

    /// An expression that must not throw (a loop condition, a guard).
    fn plain(&mut self, e: &mut Expr) -> Result<()> {
        if self.effect(e) {
            return Err(unsupported_try(e.span));
        }
        self.closures(e)
    }

    /// Makes `e` free of throwing calls; statements to run first go to `out`.
    fn value(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) -> Result<()> {
        self.closures(e)?;
        self.anf(e, out, false)
    }

    /// Like `value`, but `e` itself may stay a throwing call.
    fn root(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) -> Result<()> {
        self.closures(e)?;
        self.anf(e, out, true)
    }

    fn anf(&mut self, e: &mut Expr, out: &mut Vec<Stmt>, at_root: bool) -> Result<()> {
        if let ExprKind::Try(TryKind::Plain, _) | ExprKind::Paren(_) = &e.kind {
            let (ExprKind::Try(_, inner) | ExprKind::Paren(inner)) = std::mem::replace(&mut e.kind, ExprKind::Nil)
            else {
                unreachable!()
            };
            *e = *inner;
            return self.anf(e, out, at_root);
        }
        // `try await f()` as a statement: the call stays at the root
        // (`await` itself does nothing once checked).
        if at_root
            && let ExprKind::Await(inner) = &e.kind
            && self.throwing_call(inner)
        {
            let ExprKind::Await(inner) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
            *e = *inner;
            return self.anf(e, out, at_root);
        }
        if !self.effect(e) {
            return Ok(());
        }
        if let ExprKind::Try(kind, _) = &e.kind {
            let kind = *kind;
            return self.try_value(e, kind, out);
        }
        // The value `()` of a call: the call becomes a statement.
        if e.ty == Type::unit()
            && let ExprKind::Tuple(elems) = &mut e.kind
        {
            for (_, call) in std::mem::take(elems) {
                let span = call.span;
                self.stmt(Stmt { kind: StmtKind::Expr(call), span }, out)?;
            }
            return Ok(());
        }
        if self.conditional(e, out)? {
            return Ok(());
        }
        self.kids(e, out)?;
        if self.throwing_call(e) && !at_root {
            if e.ty == Type::Void {
                return Err(unsupported_try(e.span));
            }
            self.hoist(e, out);
        }
        Ok(())
    }

    /// The subexpressions of `e`: those evaluated before the last one that
    /// throws move into `let`s, in order.
    fn kids(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) -> Result<()> {
        if matches!(e.kind, ExprKind::OptionalEval(_)) {
            // The value the chain starts from is always evaluated:
            // `(try? f())?.name`.
            if let Some(r) = chain_root(e)
                && self.effect(r)
            {
                self.anf(r, out, false)?;
                if !trivial(r) {
                    self.hoist(r, out);
                }
            }
            if self.effect(e) {
                if e.ty == Type::Void {
                    return Err(unsupported_try(e.span));
                }
                return self.chain_value(e, out);
            }
            return Ok(());
        }
        let mut ks = children(e);
        // (A receiver is evaluated first.)
        if let Some((k, Eval::Place)) = ks.first_mut() {
            self.hoist_start(k, out)?;
        }
        let Some(last) = (0..ks.len()).rev().find(|&i| self.effect(ks[i].0)) else { return Ok(()) };
        if ks[last].1 != Eval::Always {
            return Err(unsupported_try(ks[last].0.span));
        }
        for (i, (k, how)) in ks.iter_mut().enumerate().take(last + 1) {
            if *how == Eval::Place {
                self.hoist_start(k, out)?;
                if self.effect(k) {
                    return Err(unsupported_try(k.span));
                }
                continue;
            }
            self.anf(k, out, false)?;
            if i < last && !trivial(k) {
                self.hoist(k, out);
            }
        }
        Ok(())
    }

    /// `x?.f()` where `f` throws, whose value goes nowhere:
    /// `if let v = x { v.f() }`. `set` says what to do with `v.f()`.
    fn chain(&mut self, e: Expr, out: &mut Vec<Stmt>, set: &dyn Fn(&mut Self, Expr) -> StmtKind) -> Result<()> {
        let (span, ty) = (e.span, e.ty);
        let ExprKind::OptionalEval(mut inner) = e.kind else { unreachable!() };
        let v = self.fresh();
        let Some(mut root) = unbind(&mut inner, &v) else { return Err(unsupported_try(span)) };
        self.anf(&mut root, out, false)?;
        let held = root.ty.optional_inner().unwrap_or(root.ty);
        let mut rest = *inner;
        if chain_root(&mut rest).is_some() {
            rest = Expr { kind: ExprKind::OptionalEval(Box::new(rest)), span, ty };
        }
        let mut then = Vec::new();
        let kind = set(self, rest);
        self.stmt(Stmt { kind, span }, &mut then)?;
        let cond = Cond::Let { mutable: false, name: v, name_span: span, value: root, ty: held };
        out.push(Stmt { kind: StmtKind::If { conds: vec![cond], then: Block { stmts: then }, els: None }, span });
        Ok(())
    }

    /// The same for a chain whose value is used: it goes into a variable.
    fn chain_value(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) -> Result<()> {
        let (span, ty) = (e.span, e.ty);
        let t = self.fresh();
        let nil = Expr { kind: ExprKind::Nil, span, ty };
        out.push(Stmt {
            kind: StmtKind::VarDecl {
                mutable: true,
                name: t.clone(),
                name_span: span,
                ty: None,
                init: Some(nil),
                resolved: ty,
            },
            span,
        });
        let chain = std::mem::replace(e, self.name(&t, ty, span));
        self.chain(chain, out, &|n, mut value| {
            if value.ty != ty {
                value = Expr { kind: ExprKind::InjectOptional(Box::new(value)), span, ty };
            }
            StmtKind::Assign { target: n.name(&t, ty, span), op: AssignOp::Assign, value }
        })
    }

    /// `a && b`, `a || b`, `a ?? b` and `c ? x : y` where a part evaluated
    /// only sometimes throws: an `if` statement that sets a new variable.
    fn conditional(&mut self, e: &mut Expr, out: &mut Vec<Stmt>) -> Result<bool> {
        let throws_later = match &mut e.kind {
            ExprKind::Binary(BinOp::And | BinOp::Or, _, b) | ExprKind::Coalesce(_, b) => self.effect(b),
            ExprKind::Ternary(_, x, y) => self.effect(x) || self.effect(y),
            _ => false,
        };
        if !throws_later {
            return Ok(false);
        }
        let (span, ty) = (e.span, e.ty);
        if ty == Type::Void {
            return Err(unsupported_try(span));
        }
        let t = self.fresh();
        let set = |n: &mut Self, value: Expr| -> Result<Block> {
            let assign =
                Stmt { kind: StmtKind::Assign { target: n.name(&t, ty, span), op: AssignOp::Assign, value }, span };
            let mut body = Vec::new();
            n.stmt(assign, &mut body)?;
            Ok(Block { stmts: body })
        };
        let bool_lit = |b: bool| Expr { kind: ExprKind::Bool(b), span, ty: Type::Bool };
        let (init, stmt) = match std::mem::replace(&mut e.kind, ExprKind::Nil) {
            ExprKind::Binary(op, mut a, b) => {
                self.anf(&mut a, out, false)?;
                let and = op == BinOp::And;
                let assign = set(self, *b)?;
                let (then, els) = if and { (assign, None) } else { (Block { stmts: Vec::new() }, Some(assign)) };
                (Some(bool_lit(!and)), StmtKind::If { conds: vec![Cond::Expr(*a)], then, els })
            }
            ExprKind::Coalesce(mut a, b) => {
                self.anf(&mut a, out, false)?;
                let inner = a.ty.optional_inner().unwrap_or(a.ty);
                let v = self.fresh();
                let mut some = self.name(&v, inner, span);
                if inner != ty {
                    some = Expr { kind: ExprKind::InjectOptional(Box::new(some)), span, ty };
                }
                let then = set(self, some)?;
                let els = set(self, *b)?;
                let cond = Cond::Let { mutable: false, name: v, name_span: span, value: *a, ty: inner };
                (None, StmtKind::If { conds: vec![cond], then, els: Some(els) })
            }
            ExprKind::Ternary(mut c, x, y) => {
                self.anf(&mut c, out, false)?;
                let then = set(self, *x)?;
                let els = set(self, *y)?;
                (None, StmtKind::If { conds: vec![Cond::Expr(*c)], then, els: Some(els) })
            }
            _ => unreachable!(),
        };
        out.push(Stmt {
            kind: StmtKind::VarDecl { mutable: true, name: t.clone(), name_span: span, ty: None, init, resolved: ty },
            span,
        });
        out.push(Stmt { kind: stmt, span });
        *e = self.name(&t, ty, span);
        Ok(true)
    }

    /// `try? x` / `try! x` as a `do`/`catch` setting a new variable.
    fn try_value(&mut self, e: &mut Expr, kind: TryKind, out: &mut Vec<Stmt>) -> Result<()> {
        let ExprKind::Try(_, inner) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
        let (span, ty) = (e.span, e.ty);
        let t = self.fresh();
        let mut inner = *inner;
        let init = if kind == TryKind::Optional {
            if inner.ty != ty {
                let it = inner.ty;
                let mut wrapped = Expr::new(ExprKind::InjectOptional(Box::new(inner)), span);
                wrapped.ty = ty;
                let _ = it;
                inner = wrapped;
            }
            let mut nil = Expr::new(ExprKind::Nil, span);
            nil.ty = ty;
            Some(nil)
        } else {
            None
        };
        out.push(Stmt {
            kind: StmtKind::VarDecl { mutable: true, name: t.clone(), name_span: span, ty: None, init, resolved: ty },
            span,
        });
        let assign = Stmt {
            kind: StmtKind::Assign { target: self.name(&t, ty, span), op: AssignOp::Assign, value: inner },
            span,
        };
        let mut body = Vec::new();
        self.stmt(assign, &mut body)?;
        let caught = self.caught(body, kind, span);
        out.push(caught);
        let _ = self.any;
        *e = self.name(&t, ty, span);
        Ok(())
    }

    /// `do { body } catch { }`, or for `try!` a trap in the `catch`.
    fn caught(&mut self, body: Vec<Stmt>, kind: TryKind, span: Span) -> Stmt {
        let handler = if kind == TryKind::Forced {
            let msg = Expr {
                kind: ExprKind::Str(vec![InterpPart::Lit("'try!' expression unexpectedly raised an error".into())]),
                span,
                ty: Type::String,
            };
            let call = Expr {
                kind: ExprKind::Call {
                    callee: Callee::Name("fatalError".into(), span),
                    args: vec![Arg { label: None, value: msg }],
                    target: CallTarget::Builtin("fatalError".into()),
                },
                span,
                ty: Type::Void,
            };
            vec![Stmt { kind: StmtKind::Expr(call), span }]
        } else {
            Vec::new()
        };
        let error_var = self.fresh();
        Stmt {
            kind: StmtKind::DoCatch {
                throws: None,
                body: Block { stmts: body },
                catches: vec![CatchClause {
                    ty: None,
                    pattern: Some(Pattern { kind: PatternKind::Wildcard, span }),
                    guard: None,
                    body: Block { stmts: handler },
                    span,
                    cast: None,
                }],
                error_var,
            },
            span,
        }
    }

    fn conds(&mut self, conds: &mut [Cond], out: &mut Vec<Stmt>) -> Result<()> {
        for (i, c) in conds.iter_mut().enumerate() {
            let e = match c {
                Cond::Expr(e) => e,
                Cond::Let { value, .. } | Cond::Case { value, .. } => value,
            };
            if i == 0 { self.value(e, out)? } else { self.plain(e)? }
        }
        Ok(())
    }

    /// The first condition after the first that may throw, if any.
    fn later_effect(&self, conds: &mut [Cond]) -> Option<usize> {
        (1..conds.len()).find(|&i| match &mut conds[i] {
            Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.effect(e),
        })
    }

    /// `if a, try b { T } else { E }` runs `b` only once `a` holds:
    /// `var ok = false; if a { if try b { ok = true; T } }; if !ok { E }`.
    /// `guard a, try b else { E }` becomes `guard a else { E }` followed
    /// by `guard try b else { E }`.
    fn split_conds(&mut self, s: Stmt, k: usize, out: &mut Vec<Stmt>) -> Result<()> {
        let span = s.span;
        match s.kind {
            StmtKind::If { mut conds, then, els } => {
                let inner_conds = conds.split_off(k);
                let flag = els.as_ref().map(|_| self.fresh());
                let mut then = then;
                if let Some(f) = &flag {
                    let mut t = Expr::new(ExprKind::Bool(true), span);
                    t.ty = Type::Bool;
                    let set = Stmt {
                        kind: StmtKind::Assign {
                            target: self.name(f, Type::Bool, span),
                            op: AssignOp::Assign,
                            value: t,
                        },
                        span,
                    };
                    then.stmts.insert(0, set);
                    let mut no = Expr::new(ExprKind::Bool(false), span);
                    no.ty = Type::Bool;
                    out.push(Stmt {
                        kind: StmtKind::VarDecl {
                            mutable: true,
                            name: f.clone(),
                            name_span: span,
                            ty: None,
                            init: Some(no),
                            resolved: Type::Bool,
                        },
                        span,
                    });
                }
                let inner = Stmt { kind: StmtKind::If { conds: inner_conds, then, els: None }, span };
                let outer = Stmt { kind: StmtKind::If { conds, then: Block { stmts: vec![inner] }, els: None }, span };
                self.stmt(outer, out)?;
                if let (Some(f), Some(els)) = (flag, els) {
                    let mut not =
                        Expr::new(ExprKind::Unary(UnOp::Not, Box::new(self.name(&f, Type::Bool, span))), span);
                    not.ty = Type::Bool;
                    let rest = Stmt { kind: StmtKind::If { conds: vec![Cond::Expr(not)], then: els, els: None }, span };
                    self.stmt(rest, out)?;
                }
                Ok(())
            }
            StmtKind::Guard { mut conds, els } => {
                let inner_conds = conds.split_off(k);
                self.stmt(Stmt { kind: StmtKind::Guard { conds, els: els.clone() }, span }, out)?;
                self.stmt(Stmt { kind: StmtKind::Guard { conds: inner_conds, els }, span }, out)
            }
            _ => unreachable!(),
        }
    }

    fn stmt(&mut self, mut s: Stmt, out: &mut Vec<Stmt>) -> Result<()> {
        let span = s.span;
        if let StmtKind::If { conds, .. } | StmtKind::Guard { conds, .. } = &mut s.kind
            && let Some(k) = self.later_effect(conds)
        {
            return self.split_conds(s, k, out);
        }
        // A loop's condition is evaluated again every time around, so one that
        // can throw moves into the loop: `while true { guard c else { break } ... }`.
        if let StmtKind::While { conds, body } = &mut s.kind {
            let mut effect = |c: &mut Cond| match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.effect(e),
            };
            if conds.iter_mut().any(&mut effect) {
                let mut always = Expr::new(ExprKind::Bool(true), span);
                always.ty = Type::Bool;
                let conds = std::mem::replace(conds, vec![Cond::Expr(always)]);
                let els = Block { stmts: vec![Stmt { kind: StmtKind::Break(None), span }] };
                body.stmts.insert(0, Stmt { kind: StmtKind::Guard { conds, els }, span });
            }
        }
        // `await print(x)` is `print(x)`, which the back ends only take as a
        // statement, and `c ? print(x) : print(y)` is an `if`.
        if let StmtKind::Expr(e) = &mut s.kind {
            while let ExprKind::Paren(x)
            | ExprKind::Await(x)
            | ExprKind::Checked(x)
            | ExprKind::Try(TryKind::Plain, x) = &mut e.kind
            {
                *e = std::mem::replace(&mut **x, Expr::new(ExprKind::Nil, e.span));
            }
            if e.ty == Type::Void
                && let ExprKind::Ternary(..) = &e.kind
            {
                let ExprKind::Ternary(c, x, y) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
                let block = |e: Expr| Block { stmts: vec![Stmt { span: e.span, kind: StmtKind::Expr(e) }] };
                s.kind = StmtKind::If { conds: vec![Cond::Expr(*c)], then: block(*x), els: Some(block(*y)) };
                return self.stmt(s, out);
            }
            if e.ty == Type::Void && self.effect(e) {
                match std::mem::replace(&mut e.kind, ExprKind::Nil) {
                    ExprKind::Try(TryKind::Forced, inner) => {
                        let mut body = Vec::new();
                        self.stmt(Stmt { kind: StmtKind::Expr(*inner), span: s.span }, &mut body)?;
                        let caught = self.caught(body, TryKind::Forced, s.span);
                        out.push(caught);
                        return Ok(());
                    }
                    kind @ ExprKind::OptionalEval(_) => {
                        let chain = Expr { kind, span: e.span, ty: e.ty };
                        return self.chain(chain, out, &|_, value| StmtKind::Expr(value));
                    }
                    kind => e.kind = kind,
                }
            }
        }
        match &mut s.kind {
            StmtKind::VarDecl { init: Some(e), .. } | StmtKind::Expr(e) => self.root(e, out)?,
            StmtKind::VarDecl { init: None, .. } => {}
            StmtKind::Assign { target, value, .. } => {
                self.hoist_start(target, out)?;
                // Swift evaluates the target's subscripts before the value.
                if crate::codegen_c::contains_call(value) {
                    self.hoist_indices(target, out);
                }
                self.value(value, out)?;
                self.plain(target)?;
            }
            StmtKind::Return(e) => {
                if let Some(e) = e {
                    self.value(e, out)?;
                }
            }
            StmtKind::Throw(e) => self.value(e, out)?,
            StmtKind::TupleDecl { init, .. } => self.value(init, out)?,
            StmtKind::If { conds, then, els } => {
                self.conds(conds, out)?;
                self.block(then)?;
                if let Some(b) = els {
                    self.block(b)?;
                }
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds, out)?;
                self.block(els)?;
            }
            StmtKind::Switch { subject, cases } => {
                self.value(subject, out)?;
                for c in cases {
                    if let Some(g) = &mut c.guard {
                        self.plain(g)?;
                    }
                    self.block(&mut c.body)?;
                }
            }
            StmtKind::While { conds, body } => {
                for c in conds.iter_mut() {
                    match c {
                        Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.plain(e)?,
                    }
                }
                self.block(body)?;
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.plain(cond)?;
                self.block(body)?;
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.value(lo, out)?;
                if self.effect(hi) {
                    self.hoist(lo, out);
                }
                self.value(hi, out)?;
                self.block(body)?;
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.value(seq, out)?;
                self.block(body)?;
            }
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b)?,
            StmtKind::DoCatch { body, catches, .. } => {
                self.block(body)?;
                for c in catches {
                    if let Some(g) = &mut c.guard {
                        self.plain(g)?;
                    }
                    self.block(&mut c.body)?;
                }
            }
            StmtKind::LocalFunc(f) => self.block(&mut f.body)?,
            StmtKind::Labeled { body, .. } => {
                let mut inner = Vec::new();
                self.stmt((**body).clone(), &mut inner)?;
                let last = inner.pop().expect("statement");
                out.extend(inner);
                **body = last;
            }
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
        }
        out.push(s);
        Ok(())
    }
}

/// Literals and other values that cannot change.
fn trivial(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Bool(_)
        | ExprKind::Nil
        | ExprKind::EnumLit(..)
        | ExprKind::FuncRef(_)
        | ExprKind::TypeExpr(_) => true,
        ExprKind::Str(parts) => parts.iter().all(|p| matches!(p, InterpPart::Lit(_))),
        // The type in `E.some(try f())`.
        ExprKind::Name(_) | ExprKind::Member(..) => e.ty == Type::Unknown,
        _ => false,
    }
}

/// The direct subexpressions of `e` in evaluation order (closure bodies
/// aside).
fn children(e: &mut Expr) -> Vec<(&mut Expr, Eval)> {
    use Eval::*;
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
        | ExprKind::Closure(_) => vec![],
        ExprKind::Str(parts) => parts
            .iter_mut()
            .filter_map(|p| match p {
                InterpPart::Expr(x) => Some((x, Always)),
                InterpPart::Lit(_) => None,
            })
            .collect(),
        ExprKind::Unary(_, a)
        | ExprKind::Member(a, _, _)
        | ExprKind::RawValue(a)
        | ExprKind::ForceUnwrap(a)
        | ExprKind::BindOptional(a)
        | ExprKind::TupleField(a, _)
        | ExprKind::InjectOptional(a)
        | ExprKind::Paren(a)
        | ExprKind::Upcast(a)
        | ExprKind::Access(a, _)
        | ExprKind::Erase(a)
        | ExprKind::Try(_, a)
        | ExprKind::Checked(a)
        | ExprKind::Await(a) => vec![(a, Always)],
        ExprKind::OptionalEval(a) => vec![(a, Maybe)],
        ExprKind::Consume(a) | ExprKind::InOut(a) => vec![(a, Place)],
        ExprKind::Cast { value, .. } => vec![(value, Always)],
        ExprKind::Binary(op, a, b) => {
            let second = if matches!(op, BinOp::And | BinOp::Or) { Maybe } else { Always };
            vec![(a, Always), (b, second)]
        }
        ExprKind::Coalesce(a, b) => vec![(a, Always), (b, Maybe)],
        ExprKind::Subscript(a, b) => vec![(a, Always), (b, Always)],
        ExprKind::Ternary(a, b, c) => vec![(a, Always), (b, Maybe), (c, Maybe)],
        ExprKind::DictDefault(a, b, c) => vec![(a, Always), (b, Always), (c, Maybe)],
        ExprKind::Tuple(es) => es.iter_mut().map(|(_, x)| (x, Always)).collect(),
        ExprKind::ArrayLit(es) => es.iter_mut().map(|x| (x, Always)).collect(),
        ExprKind::DictLit(es) => es.iter_mut().flat_map(|(k, v)| [(k, Always), (v, Always)]).collect(),
        ExprKind::Call { callee, args, target } => {
            let recv_place = match target {
                CallTarget::Method { mutating, .. } => *mutating,
                CallTarget::Builtin(_) => true,
                _ => false,
            };
            let mut v = Vec::new();
            match callee {
                // A static method's receiver is a type, not a value.
                Callee::Method(r, _, _) if r.ty == Type::Unknown && matches!(target, CallTarget::Func(_)) => {}
                Callee::Method(r, _, _) => {
                    let how = if recv_place && is_storage(r) { Place } else { Always };
                    v.push((&mut **r, how));
                }
                Callee::Value(f) => v.push((&mut **f, Always)),
                _ => {}
            }
            for a in args.iter_mut() {
                let how = if matches!(a.value.kind, ExprKind::InOut(_)) { Place } else { Always };
                v.push((&mut a.value, how));
            }
            v
        }
    }
}
