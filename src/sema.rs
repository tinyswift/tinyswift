//! Semantic analysis: name resolution and type checking.
//!
//! On success the AST is annotated in place: every expression gets a type,
//! every variable gets a unique name (so shadowing is trivial for backends),
//! and every call is resolved to a function signature.

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use std::collections::HashMap;

#[derive(Clone, Debug)]
pub struct FuncSig {
    pub name: String,
    pub labels: Vec<Option<String>>,
    pub params: Vec<Type>,
    pub ret: Type,
    /// Unique symbol name used by backends.
    pub symbol: String,
}

impl FuncSig {
    pub fn display(&self) -> String {
        let labels: String = self
            .labels
            .iter()
            .map(|l| format!("{}:", l.as_deref().unwrap_or("_")))
            .collect();
        format!("{}({})", self.name, labels)
    }
}

/// Checked program plus the information backends need.
pub struct Checked {
    pub program: Program,
    pub funcs: Vec<FuncSig>,
    /// Global variables (top-level `let`/`var`), by unique name.
    pub globals: Vec<(String, Type)>,
}

pub fn check(mut program: Program) -> Result<Checked> {
    let mut cx = Checker {
        funcs: HashMap::new(),
        scopes: vec![HashMap::new()],
        counter: 0,
        ret_ty: None,
        globals: Vec::new(),
    };

    // Pass 1: collect function signatures.
    let mut ordered = Vec::new();
    for item in &program.items {
        if let Item::Func(f) = item {
            let sig = cx.signature(f)?;
            let key = (sig.name.clone(), sig.labels.clone());
            if cx.funcs.contains_key(&key) {
                return Err(Diagnostic::error(
                    f.name_span,
                    format!("invalid redeclaration of '{}'", sig.display()),
                ));
            }
            if is_builtin(&sig.name) {
                return Err(Diagnostic::error(
                    f.name_span,
                    format!(
                        "'{}' is a built-in function and cannot be redeclared yet",
                        sig.name
                    ),
                ));
            }
            cx.funcs.insert(key, sig.clone());
            ordered.push(sig);
        }
    }

    // Pass 2: top-level statements (their variables are globals).
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            cx.stmt(s)?;
        }
    }

    // Pass 3: function bodies, which may refer to any global.
    for item in &mut program.items {
        if let Item::Func(f) = item {
            cx.func_body(f)?;
        }
    }

    Ok(Checked {
        program,
        funcs: ordered,
        globals: cx.globals,
    })
}

fn is_builtin(name: &str) -> bool {
    matches!(
        name,
        "print"
            | "Int"
            | "Double"
            | "Bool"
            | "String"
            | "abs"
            | "min"
            | "max"
            | "precondition"
            | "fatalError"
    )
}

#[derive(Clone, Debug)]
struct VarInfo {
    ty: Type,
    mutable: bool,
    unique: String,
}

struct Checker {
    funcs: HashMap<(String, Vec<Option<String>>), FuncSig>,
    scopes: Vec<HashMap<String, VarInfo>>,
    counter: usize,
    ret_ty: Option<Type>,
    globals: Vec<(String, Type)>,
}

impl Checker {
    fn resolve_type(&self, t: &TypeRef) -> Result<Type> {
        Ok(match t.name.as_str() {
            "Int" => Type::Int,
            "Double" => Type::Double,
            "Bool" => Type::Bool,
            "String" => Type::String,
            "Void" => Type::Void,
            other => {
                return Err(Diagnostic::error(
                    t.span,
                    format!("cannot find type '{other}' in scope"),
                ));
            }
        })
    }

    fn signature(&self, f: &FuncDecl) -> Result<FuncSig> {
        let mut params = Vec::new();
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for p in &f.params {
            if seen.insert(&p.name, p.span).is_some() {
                return Err(Diagnostic::error(
                    p.span,
                    format!("invalid redeclaration of '{}'", p.name),
                ));
            }
            let ty = self.resolve_type(&p.ty)?;
            if ty == Type::Void {
                return Err(Diagnostic::error(
                    p.ty.span,
                    "parameters of type 'Void' are not supported",
                ));
            }
            params.push(ty);
        }
        let ret = match &f.ret {
            Some(t) => self.resolve_type(t)?,
            None => Type::Void,
        };
        let labels: Vec<Option<String>> = f.params.iter().map(|p| p.label.clone()).collect();
        let mut symbol = f.name.clone();
        for l in &labels {
            symbol.push_str("__");
            symbol.push_str(l.as_deref().unwrap_or("_"));
        }
        Ok(FuncSig {
            name: f.name.clone(),
            labels,
            params,
            ret,
            symbol,
        })
    }

    fn declare(&mut self, name: &str, span: Span, ty: Type, mutable: bool) -> Result<String> {
        let scope = self.scopes.last_mut().unwrap();
        if scope.contains_key(name) {
            return Err(Diagnostic::error(
                span,
                format!("invalid redeclaration of '{name}'"),
            ));
        }
        self.counter += 1;
        let unique = format!("{name}_{}", self.counter);
        scope.insert(
            name.to_string(),
            VarInfo {
                ty,
                mutable,
                unique: unique.clone(),
            },
        );
        if self.scopes.len() == 1 && self.ret_ty.is_none() {
            self.globals.push((unique.clone(), ty));
        }
        Ok(unique)
    }

    fn lookup(&self, name: &str) -> Option<&VarInfo> {
        self.scopes.iter().rev().find_map(|s| s.get(name))
    }

    fn func_body(&mut self, f: &mut FuncDecl) -> Result<()> {
        let sig = self.signature(f)?;
        self.scopes.push(HashMap::new());
        for (p, ty) in f.params.iter_mut().zip(&sig.params) {
            p.name = self.declare(&p.name, p.span, *ty, false)?;
        }
        self.ret_ty = Some(sig.ret);
        self.block_in_current_scope(&mut f.body)?;
        self.ret_ty = None;
        self.scopes.pop();
        if sig.ret != Type::Void && !block_returns(&f.body) {
            return Err(Diagnostic::error(
                Span::new(f.span.end.saturating_sub(1), f.span.end),
                format!(
                    "missing return in global function expected to return '{}'",
                    sig.ret
                ),
            ));
        }
        Ok(())
    }

    fn block(&mut self, b: &mut Block) -> Result<()> {
        self.scopes.push(HashMap::new());
        let r = self.block_in_current_scope(b);
        self.scopes.pop();
        r
    }

    fn block_in_current_scope(&mut self, b: &mut Block) -> Result<()> {
        for s in &mut b.stmts {
            self.stmt(s)?;
        }
        Ok(())
    }

    fn stmt(&mut self, s: &mut Stmt) -> Result<()> {
        match &mut s.kind {
            StmtKind::VarDecl {
                mutable,
                name,
                name_span,
                ty,
                init,
                resolved,
            } => {
                let annotated = match ty {
                    Some(t) => Some(self.resolve_type(t)?),
                    None => None,
                };
                let Some(init) = init else {
                    return Err(Diagnostic::error(
                        *name_span,
                        "declarations without an initial value are not supported yet",
                    ));
                };
                let actual = self.expr(init, annotated)?;
                if let Some(want) = annotated
                    && want != actual
                {
                    return Err(mismatch(init.span, actual, want));
                }
                if actual == Type::Void {
                    return Err(Diagnostic::error(
                        *name_span,
                        format!("constant '{name}' inferred to have type 'Void'"),
                    ));
                }
                if actual == Type::String && is_interpolated(init) {
                    return Err(interp_unsupported(init.span));
                }
                *resolved = actual;
                *name = self.declare(name, *name_span, actual, *mutable)?;
            }
            StmtKind::Assign {
                target,
                target_span,
                op,
                value,
            } => {
                let Some(info) = self.lookup(target).cloned() else {
                    return Err(Diagnostic::error(
                        *target_span,
                        format!("cannot find '{target}' in scope"),
                    ));
                };
                if !info.mutable {
                    return Err(Diagnostic::error(
                        *target_span,
                        format!("cannot assign to value: '{target}' is a 'let' constant"),
                    )
                    .with_note("change 'let' to 'var' to make it mutable"));
                }
                let vt = self.expr(value, Some(info.ty))?;
                if let AssignOp::Compound(bop) = op {
                    let ok = match bop {
                        BinOp::Rem => info.ty == Type::Int,
                        _ => matches!(info.ty, Type::Int | Type::Double),
                    };
                    if !ok {
                        return Err(Diagnostic::error(
                            *target_span,
                            format!(
                                "binary operator '{}=' cannot be applied to type '{}'",
                                bop.symbol(),
                                info.ty
                            ),
                        ));
                    }
                }
                if vt != info.ty {
                    return Err(mismatch(value.span, vt, info.ty));
                }
                if vt == Type::String && is_interpolated(value) {
                    return Err(interp_unsupported(value.span));
                }
                *target = info.unique;
            }
            StmtKind::Expr(e) => {
                let t = self.expr(e, None)?;
                if t == Type::String && is_interpolated(e) {
                    return Err(interp_unsupported(e.span));
                }
            }
            StmtKind::If { cond, then, els } => {
                self.cond(cond)?;
                self.block(then)?;
                if let Some(b) = els {
                    self.block(b)?;
                }
            }
            StmtKind::While { cond, body } => {
                self.cond(cond)?;
                self.block(body)?;
            }
            StmtKind::ForRange {
                var,
                var_span,
                lo,
                hi,
                body,
                ..
            } => {
                for e in [&mut *lo, &mut *hi] {
                    let t = self.expr(e, Some(Type::Int))?;
                    if t != Type::Int {
                        return Err(Diagnostic::error(
                            e.span,
                            format!(
                                "only 'Int' ranges can be iterated for now; this bound has type '{t}'"
                            ),
                        ));
                    }
                }
                self.scopes.push(HashMap::new());
                if let Some(v) = var {
                    *v = self.declare(v, *var_span, Type::Int, false)?;
                }
                let r = self.block(body);
                self.scopes.pop();
                r?;
            }
            StmtKind::Return(value) => {
                let Some(want) = self.ret_ty else {
                    return Err(Diagnostic::error(
                        s.span,
                        "return invalid outside of a func",
                    ));
                };
                match value {
                    None if want != Type::Void => {
                        return Err(Diagnostic::error(
                            s.span,
                            format!("non-void function should return a value of type '{want}'"),
                        ));
                    }
                    None => {}
                    Some(e) => {
                        let t = self.expr(e, Some(want))?;
                        if want == Type::Void {
                            return Err(Diagnostic::error(
                                e.span,
                                "unexpected non-void return value in void function",
                            ));
                        }
                        if t != want {
                            return Err(mismatch(e.span, t, want).with_note("in return statement"));
                        }
                        if t == Type::String && is_interpolated(e) {
                            return Err(interp_unsupported(e.span));
                        }
                    }
                }
            }
            StmtKind::Break | StmtKind::Continue => {}
            StmtKind::Block(b) => self.block(b)?,
        }
        Ok(())
    }

    fn cond(&mut self, e: &mut Expr) -> Result<()> {
        let t = self.expr(e, Some(Type::Bool))?;
        if t != Type::Bool {
            return Err(Diagnostic::error(
                e.span,
                format!("type '{t}' cannot be used as a boolean; test for '!= 0' instead"),
            ));
        }
        Ok(())
    }

    /// Type-checks an expression. `expected` is a contextual type hint used
    /// to give integer literals the type `Double` where needed.
    fn expr(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let ty = match &mut e.kind {
            ExprKind::Int(_) => {
                if expected == Some(Type::Double) {
                    Type::Double
                } else {
                    Type::Int
                }
            }
            ExprKind::Float(_) => Type::Double,
            ExprKind::Bool(_) => Type::Bool,
            ExprKind::Str(parts) => {
                for p in parts {
                    if let InterpPart::Expr(x) = p {
                        let t = self.expr(x, None)?;
                        if t == Type::Void {
                            return Err(Diagnostic::error(
                                x.span,
                                "cannot interpolate a value of type 'Void'",
                            ));
                        }
                        if t == Type::String && is_interpolated(x) {
                            return Err(interp_unsupported(x.span));
                        }
                    }
                }
                Type::String
            }
            ExprKind::Name(n) => {
                let Some(info) = self.lookup(n).cloned() else {
                    let mut d = Diagnostic::error(e.span, format!("cannot find '{n}' in scope"));
                    if self.funcs.keys().any(|(f, _)| f == n) {
                        d = d.with_note(format!("'{n}' is a function; call it with '{n}(...)'"));
                    }
                    return Err(d);
                };
                *n = info.unique;
                info.ty
            }
            ExprKind::Paren(inner) => self.expr(inner, expected)?,
            ExprKind::Unary(op, inner) => {
                let op = *op;
                let t = self.expr(inner, expected)?;
                match (op, t) {
                    (UnOp::Neg, Type::Int | Type::Double) => t,
                    (UnOp::Not, Type::Bool) => t,
                    _ => {
                        let sym = if op == UnOp::Neg { "-" } else { "!" };
                        return Err(Diagnostic::error(
                            e.span,
                            format!(
                                "unary operator '{sym}' cannot be applied to an operand of type '{t}'"
                            ),
                        ));
                    }
                }
            }
            ExprKind::Binary(op, l, r) => {
                let op = *op;
                let hint = match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem => expected,
                    BinOp::And | BinOp::Or => Some(Type::Bool),
                    _ => None,
                };
                let mut lt = self.expr(l, hint)?;
                let mut rt = self.expr(r, hint)?;
                // Integer literals adapt to a Double on the other side.
                if lt == Type::Int && rt == Type::Double && is_int_literal_expr(l) {
                    lt = self.expr(l, Some(Type::Double))?;
                } else if rt == Type::Int && lt == Type::Double && is_int_literal_expr(r) {
                    rt = self.expr(r, Some(Type::Double))?;
                }
                if lt != rt {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("binary operator '{}' cannot be applied to operands of type '{lt}' and '{rt}'", op.symbol()),
                    )
                    .with_note("tinyswift never converts numbers implicitly; use Int(x) or Double(x)"));
                }
                if lt == Type::String && (is_interpolated(l) || is_interpolated(r)) {
                    return Err(interp_unsupported(e.span));
                }
                let ok = match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div => {
                        matches!(lt, Type::Int | Type::Double)
                    }
                    BinOp::Rem => lt == Type::Int,
                    BinOp::Eq | BinOp::Ne => {
                        matches!(lt, Type::Int | Type::Double | Type::Bool | Type::String)
                    }
                    BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                        matches!(lt, Type::Int | Type::Double | Type::String)
                    }
                    BinOp::And | BinOp::Or => lt == Type::Bool,
                };
                if !ok {
                    let mut d = Diagnostic::error(
                        e.span,
                        format!(
                            "binary operator '{}' cannot be applied to two '{lt}' operands",
                            op.symbol()
                        ),
                    );
                    if op == BinOp::Rem && lt == Type::Double {
                        d = d.with_note("'%' is unavailable for Double; use truncatingRemainder(dividingBy:) (not yet supported)");
                    }
                    return Err(d);
                }
                match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem => lt,
                    _ => Type::Bool,
                }
            }
            ExprKind::Call {
                callee,
                callee_span,
                ..
            } => {
                let callee = callee.clone();
                let span = *callee_span;
                return self.call(e, &callee, span, expected);
            }
        };
        e.ty = ty;
        Ok(ty)
    }

    fn call(
        &mut self,
        e: &mut Expr,
        callee: &str,
        callee_span: Span,
        _expected: Option<Type>,
    ) -> Result<Type> {
        let ExprKind::Call { args, .. } = &mut e.kind else {
            unreachable!()
        };
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();

        // Built-ins.
        let builtin = match callee {
            "print" => {
                for a in args.iter_mut() {
                    match a.label.as_deref() {
                        None => {
                            let t = self.expr(&mut a.value, None)?;
                            if t == Type::Void {
                                return Err(Diagnostic::error(
                                    a.value.span,
                                    "cannot print a value of type 'Void'",
                                ));
                            }
                        }
                        Some("separator") | Some("terminator") => {
                            let t = self.expr(&mut a.value, Some(Type::String))?;
                            if t != Type::String {
                                return Err(mismatch(a.value.span, t, Type::String));
                            }
                        }
                        Some(l) => {
                            return Err(Diagnostic::error(
                                a.value.span,
                                format!("extraneous argument label '{l}:' in call"),
                            ));
                        }
                    }
                }
                Some(Type::Void)
            }
            "Int" | "Double" => {
                let target = if callee == "Int" {
                    Type::Int
                } else {
                    Type::Double
                };
                if args.len() != 1 || args[0].label.is_some() {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("'{callee}(_:)' takes exactly one unlabeled argument"),
                    ));
                }
                let t = self.expr(&mut args[0].value, Some(target))?;
                if !matches!(t, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!(
                            "no exact matches in call to initializer '{callee}(_:)' for type '{t}'"
                        ),
                    ));
                }
                Some(target)
            }
            "abs" => {
                self.expect_args(callee, args, &[None], e.span)?;
                let t = self.expr(&mut args[0].value, _expected)?;
                if !matches!(t, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("'abs' requires a number, found '{t}'"),
                    ));
                }
                Some(t)
            }
            "min" | "max" => {
                self.expect_args(callee, args, &[None, None], e.span)?;
                let (a, b) = args.split_at_mut(1);
                let mut ta = self.expr(&mut a[0].value, _expected)?;
                let mut tb = self.expr(&mut b[0].value, _expected)?;
                if ta == Type::Int && tb == Type::Double && is_int_literal_expr(&a[0].value) {
                    ta = self.expr(&mut a[0].value, Some(Type::Double))?;
                } else if tb == Type::Int && ta == Type::Double && is_int_literal_expr(&b[0].value)
                {
                    tb = self.expr(&mut b[0].value, Some(Type::Double))?;
                }
                if ta != tb || !matches!(ta, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(
                        e.span,
                        format!(
                            "'{callee}' requires two numbers of the same type, found '{ta}' and '{tb}'"
                        ),
                    ));
                }
                Some(ta)
            }
            "precondition" => {
                if args.is_empty() || args.len() > 2 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(
                        e.span,
                        "'precondition' takes a condition and an optional message",
                    ));
                }
                self.cond(&mut args[0].value)?;
                if args.len() == 2 {
                    let t = self.expr(&mut args[1].value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(args[1].value.span, t, Type::String));
                    }
                }
                Some(Type::Void)
            }
            "fatalError" => {
                if args.len() > 1 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(
                        e.span,
                        "'fatalError' takes an optional message",
                    ));
                }
                if let Some(a) = args.first_mut() {
                    let t = self.expr(&mut a.value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(a.value.span, t, Type::String));
                    }
                }
                Some(Type::Void)
            }
            _ => None,
        };
        if let Some(t) = builtin {
            e.ty = t;
            return Ok(t);
        }

        let key = (callee.to_string(), labels.clone());
        let Some(sig) = self.funcs.get(&key).cloned() else {
            if self.lookup(callee).is_some() {
                return Err(Diagnostic::error(
                    callee_span,
                    format!(
                        "cannot call value of non-function type '{}'",
                        self.lookup(callee).unwrap().ty
                    ),
                ));
            }
            let candidates: Vec<String> = self
                .funcs
                .values()
                .filter(|s| s.name == callee)
                .map(|s| s.display())
                .collect();
            if candidates.is_empty() {
                return Err(Diagnostic::error(
                    callee_span,
                    format!("cannot find '{callee}' in scope"),
                ));
            }
            let used: String = labels
                .iter()
                .map(|l| format!("{}:", l.as_deref().unwrap_or("_")))
                .collect();
            let mut d = Diagnostic::error(
                e.span,
                format!("no '{callee}' accepts the argument labels '({used})'"),
            );
            for c in candidates {
                d = d.with_note(format!("found candidate '{c}'"));
            }
            return Err(d);
        };
        for (a, want) in args.iter_mut().zip(&sig.params) {
            let t = self.expr(&mut a.value, Some(*want))?;
            if t != *want {
                return Err(mismatch(a.value.span, t, *want)
                    .with_note(format!("in call to '{}'", sig.display())));
            }
            if t == Type::String && is_interpolated(&a.value) {
                return Err(interp_unsupported(a.value.span));
            }
        }
        let ExprKind::Call { callee, .. } = &mut e.kind else {
            unreachable!()
        };
        *callee = sig.symbol.clone();
        e.ty = sig.ret;
        Ok(sig.ret)
    }

    fn expect_args(
        &self,
        name: &str,
        args: &[Arg],
        labels: &[Option<&str>],
        span: Span,
    ) -> Result<()> {
        if args.len() != labels.len()
            || args
                .iter()
                .zip(labels)
                .any(|(a, l)| a.label.as_deref() != *l)
        {
            let want: String = labels
                .iter()
                .map(|l| format!("{}:", l.unwrap_or("_")))
                .collect();
            return Err(Diagnostic::error(
                span,
                format!("call does not match '{name}({want})'"),
            ));
        }
        Ok(())
    }
}

fn mismatch(span: Span, got: Type, want: Type) -> Diagnostic {
    Diagnostic::error(
        span,
        format!("cannot convert value of type '{got}' to specified type '{want}'"),
    )
}

fn interp_unsupported(span: Span) -> Diagnostic {
    Diagnostic::error(
        span,
        "interpolated strings can only be passed directly to print() for now",
    )
    .with_note("full String values are planned in milestone 2 of the roadmap")
}

fn is_interpolated(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Str(parts) => parts.iter().any(|p| matches!(p, InterpPart::Expr(_))),
        ExprKind::Paren(i) => is_interpolated(i),
        _ => false,
    }
}

/// True for expressions built only from integer literals, e.g. `-(1 + 2)`.
fn is_int_literal_expr(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_) => true,
        ExprKind::Paren(i) | ExprKind::Unary(UnOp::Neg, i) => is_int_literal_expr(i),
        ExprKind::Binary(BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div, l, r) => {
            is_int_literal_expr(l) && is_int_literal_expr(r)
        }
        _ => false,
    }
}

/// Conservative "all paths return" analysis.
pub fn block_returns(b: &Block) -> bool {
    b.stmts.iter().any(stmt_returns)
}

fn stmt_returns(s: &Stmt) -> bool {
    match &s.kind {
        StmtKind::Return(_) => true,
        StmtKind::Expr(Expr {
            kind: ExprKind::Call { callee, .. },
            ..
        }) => callee == "fatalError",
        StmtKind::If {
            then,
            els: Some(els),
            ..
        } => block_returns(then) && block_returns(els),
        StmtKind::Block(b) => block_returns(b),
        StmtKind::While {
            cond:
                Expr {
                    kind: ExprKind::Bool(true),
                    ..
                },
            body,
        } => !contains_break(body),
        _ => false,
    }
}

fn contains_break(b: &Block) -> bool {
    b.stmts.iter().any(|s| match &s.kind {
        StmtKind::Break => true,
        StmtKind::If { then, els, .. } => {
            contains_break(then) || els.as_ref().is_some_and(contains_break)
        }
        StmtKind::Block(b) => contains_break(b),
        // `break` inside a nested loop targets that loop.
        _ => false,
    })
}
