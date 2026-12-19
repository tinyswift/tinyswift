//! Semantic analysis: name resolution and type checking.
//!
//! On success the AST is annotated in place: every expression gets a type,
//! every variable gets a unique name (so shadowing is trivial for backends),
//! implicit `self` member accesses are made explicit, and every call is
//! resolved to a [`CallTarget`].

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use std::collections::HashMap;

#[derive(Clone, Debug)]
pub struct FuncSig {
    pub name: String,
    pub labels: Vec<Option<String>>,
    pub params: Vec<Type>,
    pub ret: Type,
    /// For methods: the struct and whether the method is `mutating`.
    pub owner: Option<(StructId, bool)>,
    /// Unique symbol name used by backends.
    pub symbol: String,
}

impl FuncSig {
    pub fn display(&self) -> String {
        format!("{}({})", self.name, labels_str(&self.labels))
    }
}

fn labels_str(labels: &[Option<String>]) -> String {
    labels.iter().map(|l| format!("{}:", l.as_deref().unwrap_or("_"))).collect()
}

#[derive(Clone, Debug)]
pub struct FieldInfo {
    pub name: String,
    pub ty: Type,
    pub mutable: bool,
    pub has_default: bool,
}

#[derive(Clone, Debug)]
pub struct StructInfo {
    pub name: String,
    pub fields: Vec<FieldInfo>,
}

impl StructInfo {
    pub fn field(&self, name: &str) -> Option<(usize, &FieldInfo)> {
        self.fields.iter().enumerate().find(|(_, f)| f.name == name)
    }
}

/// Checked program plus the information backends need.
pub struct Checked {
    pub program: Program,
    /// All functions and methods, by symbol.
    pub funcs: HashMap<String, FuncSig>,
    pub structs: Vec<StructInfo>,
    /// Structs ordered so that each comes after the structs it contains.
    pub struct_order: Vec<StructId>,
    /// Global variables (top-level `let`/`var`), by unique name.
    pub globals: Vec<(String, Type)>,
}

type FuncKey = (String, Vec<Option<String>>);
type MethodKey = (StructId, String, Vec<Option<String>>);

pub fn check(mut program: Program) -> Result<Checked> {
    let mut cx = Checker {
        funcs: HashMap::new(),
        methods: HashMap::new(),
        structs: Vec::new(),
        struct_ids: HashMap::new(),
        scopes: vec![HashMap::new()],
        counter: 0,
        ret_ty: None,
        self_ctx: None,
        globals: Vec::new(),
        all_sigs: HashMap::new(),
    };

    // Pass 1a: struct names.
    for item in &program.items {
        if let Item::Struct(s) = item {
            if cx.struct_ids.contains_key(&s.name) || is_builtin(&s.name) || is_builtin_type(&s.name) {
                return Err(Diagnostic::error(s.name_span, format!("invalid redeclaration of '{}'", s.name)));
            }
            let id = StructId(cx.structs.len() as u32);
            cx.struct_ids.insert(s.name.clone(), id);
            cx.structs.push(StructInfo { name: s.name.clone(), fields: Vec::new() });
        }
    }
    STRUCT_NAMES.with(|n| *n.borrow_mut() = cx.structs.iter().map(|s| s.name.clone()).collect());

    // Pass 1b: annotated field types.
    for item in &program.items {
        if let Item::Struct(s) = item {
            let id = cx.struct_ids[&s.name];
            let mut fields: Vec<FieldInfo> = Vec::new();
            for f in &s.fields {
                if fields.iter().any(|x| x.name == f.name) {
                    return Err(Diagnostic::error(f.span, format!("invalid redeclaration of '{}'", f.name)));
                }
                let ty = match &f.ty {
                    Some(t) => cx.resolve_value_type(t)?,
                    None => Type::Unknown,
                };
                fields.push(FieldInfo {
                    name: f.name.clone(),
                    ty,
                    mutable: f.mutable,
                    has_default: f.default.is_some(),
                });
            }
            cx.structs[id.0 as usize].fields = fields;
        }
    }

    // Pass 1c: function and method signatures.
    for item in &mut program.items {
        match item {
            Item::Func(f) => {
                let sig = cx.signature(f, None)?;
                let key = (sig.name.clone(), sig.labels.clone());
                if cx.funcs.contains_key(&key) {
                    return Err(Diagnostic::error(
                        f.name_span,
                        format!("invalid redeclaration of '{}'", sig.display()),
                    ));
                }
                if is_builtin(&sig.name) || is_builtin_type(&sig.name) || cx.struct_ids.contains_key(&sig.name) {
                    return Err(Diagnostic::error(
                        f.name_span,
                        format!("'{}' is already declared and cannot be redeclared as a function", sig.name),
                    ));
                }
                f.symbol = sig.symbol.clone();
                cx.all_sigs.insert(sig.symbol.clone(), sig.clone());
                cx.funcs.insert(key, sig);
            }
            Item::Struct(s) => {
                let id = cx.struct_ids[&s.name];
                for m in &mut s.methods {
                    let sig = cx.signature(m, Some((id, m.mutating)))?;
                    let key = (id, sig.name.clone(), sig.labels.clone());
                    if cx.methods.contains_key(&key) {
                        return Err(Diagnostic::error(
                            m.name_span,
                            format!("invalid redeclaration of '{}'", sig.display()),
                        ));
                    }
                    m.symbol = sig.symbol.clone();
                    cx.all_sigs.insert(sig.symbol.clone(), sig.clone());
                    cx.methods.insert(key, sig);
                }
            }
            Item::Stmt(_) => {}
        }
    }

    // Pass 1d: field default values (and inferred field types).
    for item in &mut program.items {
        if let Item::Struct(s) = item {
            let id = cx.struct_ids[&s.name];
            for (i, f) in s.fields.iter_mut().enumerate() {
                if let Some(d) = &mut f.default {
                    let want = cx.structs[id.0 as usize].fields[i].ty;
                    let hint = if want == Type::Unknown { None } else { Some(want) };
                    let t = cx.expr(d, hint)?;
                    if want != Type::Unknown && t != want {
                        return Err(mismatch(d.span, t, want));
                    }
                    if t == Type::Void || is_interpolated(d) {
                        return Err(Diagnostic::error(d.span, "invalid default value for a stored property"));
                    }
                    cx.structs[id.0 as usize].fields[i].ty = t;
                }
            }
        }
    }
    let struct_order = cx.struct_order(&program)?;

    // Pass 2: top-level statements (their variables are globals).
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            cx.stmt(s)?;
        }
    }

    // Pass 3: function and method bodies, which may refer to any global.
    for item in &mut program.items {
        match item {
            Item::Func(f) => cx.func_body(f, None)?,
            Item::Struct(s) => {
                let id = cx.struct_ids[&s.name];
                for m in &mut s.methods {
                    cx.func_body(m, Some((id, m.mutating)))?;
                }
            }
            Item::Stmt(_) => {}
        }
    }

    Ok(Checked { program, funcs: cx.all_sigs, structs: cx.structs, struct_order, globals: cx.globals })
}

fn is_builtin(name: &str) -> bool {
    matches!(name, "print" | "abs" | "min" | "max" | "precondition" | "fatalError")
}

fn is_builtin_type(name: &str) -> bool {
    matches!(name, "Int" | "Double" | "Bool" | "String" | "Void")
}

#[derive(Clone, Debug)]
struct VarInfo {
    ty: Type,
    mutable: bool,
    unique: String,
}

enum Resolved {
    Var(VarInfo),
    SelfField,
}

struct Checker {
    funcs: HashMap<FuncKey, FuncSig>,
    methods: HashMap<MethodKey, FuncSig>,
    all_sigs: HashMap<String, FuncSig>,
    structs: Vec<StructInfo>,
    struct_ids: HashMap<String, StructId>,
    scopes: Vec<HashMap<String, VarInfo>>,
    counter: usize,
    ret_ty: Option<Type>,
    /// Inside a method: its struct and whether it is `mutating`.
    self_ctx: Option<(StructId, bool)>,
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
            other => match self.struct_ids.get(other) {
                Some(id) => Type::Struct(*id),
                None => return Err(Diagnostic::error(t.span, format!("cannot find type '{other}' in scope"))),
            },
        })
    }

    fn resolve_value_type(&self, t: &TypeRef) -> Result<Type> {
        let ty = self.resolve_type(t)?;
        if ty == Type::Void {
            return Err(Diagnostic::error(t.span, "values of type 'Void' are not supported here"));
        }
        Ok(ty)
    }

    fn struct_info(&self, id: StructId) -> &StructInfo {
        &self.structs[id.0 as usize]
    }

    /// Topologically orders structs by containment, rejecting cycles.
    fn struct_order(&self, program: &Program) -> Result<Vec<StructId>> {
        fn visit(
            cx: &Checker,
            id: StructId,
            state: &mut [u8],
            order: &mut Vec<StructId>,
            spans: &[Span],
        ) -> Result<()> {
            match state[id.0 as usize] {
                2 => return Ok(()),
                1 => {
                    let name = &cx.struct_info(id).name;
                    return Err(Diagnostic::error(
                        spans[id.0 as usize],
                        format!("value type '{name}' cannot have a stored property that recursively contains it"),
                    ));
                }
                _ => {}
            }
            state[id.0 as usize] = 1;
            for f in &cx.struct_info(id).fields {
                if let Type::Struct(inner) = f.ty {
                    visit(cx, inner, state, order, spans)?;
                }
            }
            state[id.0 as usize] = 2;
            order.push(id);
            Ok(())
        }
        let mut state = vec![0u8; self.structs.len()]; // 0 new, 1 visiting, 2 done
        let mut order = Vec::new();
        let spans: Vec<Span> = program
            .items
            .iter()
            .filter_map(|i| if let Item::Struct(s) = i { Some(s.name_span) } else { None })
            .collect();
        for i in 0..self.structs.len() {
            visit(self, StructId(i as u32), &mut state, &mut order, &spans)?;
        }
        Ok(order)
    }

    fn signature(&self, f: &FuncDecl, owner: Option<(StructId, bool)>) -> Result<FuncSig> {
        let mut params = Vec::new();
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for p in &f.params {
            if seen.insert(&p.name, p.span).is_some() {
                return Err(Diagnostic::error(p.span, format!("invalid redeclaration of '{}'", p.name)));
            }
            params.push(self.resolve_value_type(&p.ty)?);
        }
        let ret = match &f.ret {
            Some(t) => self.resolve_type(t)?,
            None => Type::Void,
        };
        let labels: Vec<Option<String>> = f.params.iter().map(|p| p.label.clone()).collect();
        let mut symbol = match owner {
            Some((id, _)) => format!("{}.{}", self.struct_info(id).name, f.name),
            None => f.name.clone(),
        };
        for l in &labels {
            symbol.push_str("__");
            symbol.push_str(l.as_deref().unwrap_or("_"));
        }
        Ok(FuncSig { name: f.name.clone(), labels, params, ret, owner, symbol })
    }

    fn declare(&mut self, name: &str, span: Span, ty: Type, mutable: bool) -> Result<String> {
        let scope = self.scopes.last_mut().unwrap();
        if scope.contains_key(name) {
            return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
        }
        self.counter += 1;
        let unique = format!("{name}_{}", self.counter);
        scope.insert(name.to_string(), VarInfo { ty, mutable, unique: unique.clone() });
        if self.scopes.len() == 1 && self.ret_ty.is_none() {
            self.globals.push((unique.clone(), ty));
        }
        Ok(unique)
    }

    /// Swift lookup order: locals, then members of `self`, then globals.
    fn lookup(&self, name: &str) -> Option<Resolved> {
        if let Some(v) = self.scopes[1..].iter().rev().find_map(|s| s.get(name)) {
            return Some(Resolved::Var(v.clone()));
        }
        if let Some((id, _)) = self.self_ctx
            && self.struct_info(id).field(name).is_some()
        {
            return Some(Resolved::SelfField);
        }
        self.scopes[0].get(name).map(|v| Resolved::Var(v.clone()))
    }

    fn func_body(&mut self, f: &mut FuncDecl, owner: Option<(StructId, bool)>) -> Result<()> {
        let sig = self.signature(f, owner)?;
        self.scopes.push(HashMap::new());
        for (p, ty) in f.params.iter_mut().zip(&sig.params) {
            p.name = self.declare(&p.name, p.span, *ty, false)?;
        }
        self.ret_ty = Some(sig.ret);
        self.self_ctx = owner;
        let r = self.block_in_current_scope(&mut f.body);
        self.self_ctx = None;
        self.ret_ty = None;
        self.scopes.pop();
        r?;
        if sig.ret != Type::Void && !block_returns(&f.body) {
            let what = if owner.is_some() { "instance method" } else { "global function" };
            return Err(Diagnostic::error(
                Span::new(f.span.end.saturating_sub(1), f.span.end),
                format!("missing return in {what} expected to return '{}'", sig.ret),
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
            StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved } => {
                let annotated = match ty {
                    Some(t) => Some(self.resolve_value_type(t)?),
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
            StmtKind::Assign { target, op, value } => {
                let tt = self.expr(target, None)?;
                self.check_assignable(target, "assign to")?;
                let vt = self.expr(value, Some(tt))?;
                if let AssignOp::Compound(bop) = op {
                    let ok = match bop {
                        BinOp::Rem => tt == Type::Int,
                        _ => matches!(tt, Type::Int | Type::Double),
                    };
                    if !ok {
                        return Err(Diagnostic::error(
                            target.span,
                            format!("binary operator '{}=' cannot be applied to type '{tt}'", bop.symbol()),
                        ));
                    }
                }
                if vt != tt {
                    return Err(mismatch(value.span, vt, tt));
                }
                if vt == Type::String && is_interpolated(value) {
                    return Err(interp_unsupported(value.span));
                }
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
            StmtKind::Guard { cond, els } => {
                self.cond(cond)?;
                self.block(els)?;
                if !block_exits(els) {
                    return Err(Diagnostic::error(
                        s.span,
                        "'guard' body must not fall through, consider using a 'return' or 'break' to exit the scope",
                    ));
                }
            }
            StmtKind::While { cond, body } => {
                self.cond(cond)?;
                self.block(body)?;
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body)?;
                self.cond(cond)?;
            }
            StmtKind::ForRange { var, var_span, lo, hi, body, .. } => {
                for e in [&mut *lo, &mut *hi] {
                    let t = self.expr(e, Some(Type::Int))?;
                    if t != Type::Int {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("only 'Int' ranges can be iterated for now; this bound has type '{t}'"),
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
                    return Err(Diagnostic::error(s.span, "return invalid outside of a func"));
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
                            return Err(Diagnostic::error(e.span, "unexpected non-void return value in void function"));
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

    fn var_by_unique(&self, unique: &str) -> &VarInfo {
        self.scopes.iter().rev().find_map(|s| s.values().find(|v| v.unique == unique)).expect("resolved name")
    }

    /// Checks that an already type-checked expression is a mutable place.
    /// `verb` completes "cannot <verb> value/property".
    fn check_assignable(&self, e: &Expr, verb: &str) -> Result<()> {
        match &e.kind {
            ExprKind::Name(unique) => {
                if !self.var_by_unique(unique).mutable {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("cannot {verb} value: '{}' is a 'let' constant", source_name(unique)),
                    )
                    .with_note("change 'let' to 'var' to make it mutable"));
                }
                Ok(())
            }
            ExprKind::SelfRef => match self.self_ctx {
                Some((_, true)) => Ok(()),
                _ => Err(Diagnostic::error(e.span, format!("cannot {verb} value: 'self' is immutable"))
                    .with_note("mark method 'mutating' to make 'self' mutable")),
            },
            ExprKind::Member(base, field, fspan) => {
                let Type::Struct(id) = base.ty else { unreachable!() };
                let (_, info) = self.struct_info(id).field(field).expect("checked member");
                if !info.mutable {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("cannot {verb} property: '{field}' is a 'let' constant"),
                    ));
                }
                match (self.check_assignable(base, verb), &base.kind) {
                    (Ok(()), _) => Ok(()),
                    (Err(_), ExprKind::SelfRef) => {
                        Err(Diagnostic::error(e.span, format!("cannot {verb} property: 'self' is immutable"))
                            .with_note("mark method 'mutating' to make 'self' mutable"))
                    }
                    (Err(_), ExprKind::Name(u)) => Err(Diagnostic::error(
                        e.span,
                        format!("cannot {verb} property: '{}' is a 'let' constant", source_name(u)),
                    )
                    .with_note("change 'let' to 'var' to make it mutable")),
                    (Err(d), _) => Err(d),
                }
            }
            ExprKind::Paren(inner) => self.check_assignable(inner, verb),
            _ => Err(Diagnostic::error(e.span, format!("cannot {verb} this expression: it is not a variable"))),
        }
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
                            return Err(Diagnostic::error(x.span, "cannot interpolate a value of type 'Void'"));
                        }
                        if t == Type::String && is_interpolated(x) {
                            return Err(interp_unsupported(x.span));
                        }
                    }
                }
                Type::String
            }
            ExprKind::Name(n) => match self.lookup(n) {
                Some(Resolved::Var(info)) => {
                    *n = info.unique;
                    info.ty
                }
                Some(Resolved::SelfField) => {
                    // Rewrite `x` to `self.x`.
                    let name = n.clone();
                    let span = e.span;
                    let base = Expr::new(ExprKind::SelfRef, span);
                    e.kind = ExprKind::Member(Box::new(base), name, span);
                    return self.expr(e, expected);
                }
                None => {
                    let mut d = Diagnostic::error(e.span, format!("cannot find '{n}' in scope"));
                    if self.funcs.keys().any(|(f, _)| f == n) {
                        d = d.with_note(format!("'{n}' is a function; call it with '{n}(...)'"));
                    } else if self.struct_ids.contains_key(n.as_str()) {
                        d = d.with_note(format!("'{n}' is a type; create a value with '{n}(...)'"));
                    }
                    return Err(d);
                }
            },
            ExprKind::SelfRef => match self.self_ctx {
                Some((id, _)) => Type::Struct(id),
                None => {
                    return Err(Diagnostic::error(
                        e.span,
                        "cannot find 'self' in scope; 'self' is only available in methods",
                    ));
                }
            },
            ExprKind::Member(base, field, fspan) => {
                let bt = self.expr(base, None)?;
                let Type::Struct(id) = bt else {
                    return Err(Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'")));
                };
                match self.struct_info(id).field(field) {
                    Some((_, f)) => f.ty,
                    None => {
                        let mut d = Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'"));
                        if self.methods.keys().any(|(sid, n, _)| *sid == id && n == field) {
                            d = d.with_note(format!("'{field}' is a method; call it with '{field}(...)'"));
                        }
                        return Err(d);
                    }
                }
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
                            format!("unary operator '{sym}' cannot be applied to an operand of type '{t}'"),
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
                        format!(
                            "binary operator '{}' cannot be applied to operands of type '{lt}' and '{rt}'",
                            op.symbol()
                        ),
                    )
                    .with_note("tinyswift never converts numbers implicitly; use Int(x) or Double(x)"));
                }
                if lt == Type::String && (is_interpolated(l) || is_interpolated(r)) {
                    return Err(interp_unsupported(e.span));
                }
                let ok = match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div => matches!(lt, Type::Int | Type::Double),
                    BinOp::Rem => lt == Type::Int,
                    BinOp::Eq | BinOp::Ne => matches!(lt, Type::Int | Type::Double | Type::Bool | Type::String),
                    BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                        matches!(lt, Type::Int | Type::Double | Type::String)
                    }
                    BinOp::And | BinOp::Or => lt == Type::Bool,
                };
                if !ok {
                    let mut d = Diagnostic::error(
                        e.span,
                        format!("binary operator '{}' cannot be applied to two '{lt}' operands", op.symbol()),
                    );
                    if op == BinOp::Rem && lt == Type::Double {
                        d = d.with_note(
                            "'%' is unavailable for Double; use truncatingRemainder(dividingBy:) (not yet supported)",
                        );
                    }
                    if matches!(lt, Type::Struct(_)) && matches!(op, BinOp::Eq | BinOp::Ne) {
                        d = d.with_note("Equatable conformance arrives with protocols in milestone 3");
                    }
                    return Err(d);
                }
                match op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem => lt,
                    _ => Type::Bool,
                }
            }
            ExprKind::Call { .. } => return self.call(e, expected),
        };
        e.ty = ty;
        Ok(ty)
    }

    fn call(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let span = e.span;
        let ExprKind::Call { callee, args, target } = &mut e.kind else { unreachable!() };
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();

        let (name, name_span) = match callee {
            Callee::Method(recv, name, name_span) => {
                let rt = self.expr(recv, None)?;
                let Type::Struct(id) = rt else {
                    return Err(Diagnostic::error(*name_span, format!("value of type '{rt}' has no member '{name}'")));
                };
                let key = (id, name.clone(), labels.clone());
                let Some(sig) = self.methods.get(&key).cloned() else {
                    return Err(self.no_method(id, name, &labels, *name_span, span));
                };
                let mutating = sig.owner.unwrap().1;
                if mutating {
                    self.check_assignable(recv, "use mutating member on immutable")?;
                }
                self.check_args(args, &sig)?;
                *target = CallTarget::Method { symbol: sig.symbol.clone(), mutating };
                e.ty = sig.ret;
                return Ok(sig.ret);
            }
            Callee::Name(name, name_span) => (name.clone(), *name_span),
        };

        // Implicit `self.method(...)` inside a method.
        if let Some((id, in_mutating)) = self.self_ctx
            && let Some(sig) = self.methods.get(&(id, name.clone(), labels.clone())).cloned()
        {
            let mutating = sig.owner.unwrap().1;
            if mutating && !in_mutating {
                return Err(Diagnostic::error(
                    name_span,
                    "cannot use mutating member on immutable value: 'self' is immutable",
                )
                .with_note("mark method 'mutating' to make 'self' mutable"));
            }
            self.check_args(args, &sig)?;
            let mut recv = Expr::new(ExprKind::SelfRef, name_span);
            recv.ty = Type::Struct(id);
            *callee = Callee::Method(Box::new(recv), name, name_span);
            *target = CallTarget::Method { symbol: sig.symbol.clone(), mutating };
            e.ty = sig.ret;
            return Ok(sig.ret);
        }

        // Memberwise initializer.
        if let Some(&id) = self.struct_ids.get(&name) {
            let info = self.struct_info(id).clone();
            let mut mapping = Vec::new();
            let mut next = 0;
            for f in &info.fields {
                if !f.mutable && f.has_default {
                    mapping.push(None);
                    continue;
                }
                if next < args.len() && args[next].label.as_deref() == Some(f.name.as_str()) {
                    let t = self.expr(&mut args[next].value, Some(f.ty))?;
                    if t != f.ty {
                        return Err(mismatch(args[next].value.span, t, f.ty));
                    }
                    if t == Type::String && is_interpolated(&args[next].value) {
                        return Err(interp_unsupported(args[next].value.span));
                    }
                    mapping.push(Some(next));
                    next += 1;
                } else if f.has_default {
                    mapping.push(None);
                } else {
                    let init_labels: Vec<Option<String>> = info
                        .fields
                        .iter()
                        .filter(|f| f.mutable || !f.has_default)
                        .map(|f| Some(f.name.clone()))
                        .collect();
                    let note = format!("the memberwise initializer is '{}({})'", info.name, labels_str(&init_labels));
                    let d = match args.get(next) {
                        Some(a) => Diagnostic::error(
                            a.value.span,
                            format!(
                                "incorrect argument label in call (have '{}:', expected '{}:')",
                                a.label.as_deref().unwrap_or("_"),
                                f.name
                            ),
                        ),
                        None => Diagnostic::error(span, format!("missing argument for parameter '{}' in call", f.name)),
                    };
                    return Err(d.with_note(note));
                }
            }
            if next < args.len() {
                return Err(Diagnostic::error(args[next].value.span, "extra argument in call"));
            }
            *target = CallTarget::Init(id, mapping);
            e.ty = Type::Struct(id);
            return Ok(e.ty);
        }

        if let Some(t) = self.builtin(&name, args, span, expected)? {
            *target = CallTarget::Builtin(name);
            e.ty = t;
            return Ok(t);
        }

        let key = (name.clone(), labels.clone());
        let Some(sig) = self.funcs.get(&key).cloned() else {
            if let Some(Resolved::Var(v)) = self.lookup(&name) {
                return Err(Diagnostic::error(name_span, format!("cannot call value of non-function type '{}'", v.ty)));
            }
            let candidates: Vec<String> = self.funcs.values().filter(|s| s.name == name).map(|s| s.display()).collect();
            if candidates.is_empty() {
                return Err(Diagnostic::error(name_span, format!("cannot find '{name}' in scope")));
            }
            let mut d =
                Diagnostic::error(span, format!("no '{name}' accepts the argument labels '({})'", labels_str(&labels)));
            for c in candidates {
                d = d.with_note(format!("found candidate '{c}'"));
            }
            return Err(d);
        };
        self.check_args(args, &sig)?;
        *target = CallTarget::Func(sig.symbol.clone());
        e.ty = sig.ret;
        Ok(sig.ret)
    }

    fn no_method(
        &self,
        id: StructId,
        name: &str,
        labels: &[Option<String>],
        name_span: Span,
        span: Span,
    ) -> Diagnostic {
        let sname = &self.struct_info(id).name;
        let candidates: Vec<String> =
            self.methods.iter().filter(|((sid, n, _), _)| *sid == id && n == name).map(|(_, s)| s.display()).collect();
        if candidates.is_empty() {
            let mut d = Diagnostic::error(name_span, format!("value of type '{sname}' has no member '{name}'"));
            if self.struct_info(id).field(name).is_some() {
                d = d.with_note(format!("'{name}' is a property, not a method"));
            }
            return d;
        }
        let mut d =
            Diagnostic::error(span, format!("no '{name}' accepts the argument labels '({})'", labels_str(labels)));
        for c in candidates {
            d = d.with_note(format!("found candidate '{c}'"));
        }
        d
    }

    fn check_args(&mut self, args: &mut [Arg], sig: &FuncSig) -> Result<()> {
        for (a, want) in args.iter_mut().zip(&sig.params) {
            let t = self.expr(&mut a.value, Some(*want))?;
            if t != *want {
                return Err(mismatch(a.value.span, t, *want).with_note(format!("in call to '{}'", sig.display())));
            }
            if t == Type::String && is_interpolated(&a.value) {
                return Err(interp_unsupported(a.value.span));
            }
        }
        Ok(())
    }

    /// Type-checks a call to a built-in; returns `None` if `name` isn't one.
    fn builtin(&mut self, name: &str, args: &mut [Arg], span: Span, expected: Option<Type>) -> Result<Option<Type>> {
        Ok(Some(match name {
            "print" => {
                for a in args.iter_mut() {
                    match a.label.as_deref() {
                        None => {
                            let t = self.expr(&mut a.value, None)?;
                            if t == Type::Void {
                                return Err(Diagnostic::error(a.value.span, "cannot print a value of type 'Void'"));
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
                Type::Void
            }
            "Int" | "Double" => {
                let target = if name == "Int" { Type::Int } else { Type::Double };
                if args.len() != 1 || args[0].label.is_some() {
                    return Err(Diagnostic::error(span, format!("'{name}(_:)' takes exactly one unlabeled argument")));
                }
                let t = self.expr(&mut args[0].value, Some(target))?;
                if !matches!(t, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("no exact matches in call to initializer '{name}(_:)' for type '{t}'"),
                    ));
                }
                target
            }
            "abs" => {
                expect_args(name, args, &[None], span)?;
                let t = self.expr(&mut args[0].value, expected)?;
                if !matches!(t, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(args[0].value.span, format!("'abs' requires a number, found '{t}'")));
                }
                t
            }
            "min" | "max" => {
                expect_args(name, args, &[None, None], span)?;
                let (a, b) = args.split_at_mut(1);
                let mut ta = self.expr(&mut a[0].value, expected)?;
                let mut tb = self.expr(&mut b[0].value, expected)?;
                if ta == Type::Int && tb == Type::Double && is_int_literal_expr(&a[0].value) {
                    ta = self.expr(&mut a[0].value, Some(Type::Double))?;
                } else if tb == Type::Int && ta == Type::Double && is_int_literal_expr(&b[0].value) {
                    tb = self.expr(&mut b[0].value, Some(Type::Double))?;
                }
                if ta != tb || !matches!(ta, Type::Int | Type::Double) {
                    return Err(Diagnostic::error(
                        span,
                        format!("'{name}' requires two numbers of the same type, found '{ta}' and '{tb}'"),
                    ));
                }
                ta
            }
            "precondition" => {
                if args.is_empty() || args.len() > 2 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(span, "'precondition' takes a condition and an optional message"));
                }
                self.cond(&mut args[0].value)?;
                if args.len() == 2 {
                    let t = self.expr(&mut args[1].value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(args[1].value.span, t, Type::String));
                    }
                }
                Type::Void
            }
            "fatalError" => {
                if args.len() > 1 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(span, "'fatalError' takes an optional message"));
                }
                if let Some(a) = args.first_mut() {
                    let t = self.expr(&mut a.value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(a.value.span, t, Type::String));
                    }
                }
                Type::Void
            }
            _ => return Ok(None),
        }))
    }
}

fn expect_args(name: &str, args: &[Arg], labels: &[Option<&str>], span: Span) -> Result<()> {
    if args.len() != labels.len() || args.iter().zip(labels).any(|(a, l)| a.label.as_deref() != *l) {
        let want: String = labels.iter().map(|l| format!("{}:", l.unwrap_or("_"))).collect();
        return Err(Diagnostic::error(span, format!("call does not match '{name}({want})'")));
    }
    Ok(())
}

/// The user-written name of a uniqued variable (`x_12` -> `x`).
fn source_name(unique: &str) -> &str {
    unique.rsplit_once('_').map(|(n, _)| n).unwrap_or(unique)
}

fn mismatch(span: Span, got: Type, want: Type) -> Diagnostic {
    Diagnostic::error(span, format!("cannot convert value of type '{got}' to specified type '{want}'"))
}

fn interp_unsupported(span: Span) -> Diagnostic {
    Diagnostic::error(span, "interpolated strings can only be passed directly to print() for now")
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

fn is_fatal_call(e: &Expr) -> bool {
    matches!(&e.kind, ExprKind::Call { target: CallTarget::Builtin(n), .. } if n == "fatalError")
}

/// Conservative "all paths return" analysis.
pub fn block_returns(b: &Block) -> bool {
    b.stmts.iter().any(stmt_returns)
}

fn stmt_returns(s: &Stmt) -> bool {
    match &s.kind {
        StmtKind::Return(_) => true,
        StmtKind::Expr(e) => is_fatal_call(e),
        StmtKind::If { then, els: Some(els), .. } => block_returns(then) && block_returns(els),
        StmtKind::Block(b) => block_returns(b),
        StmtKind::While { cond: Expr { kind: ExprKind::Bool(true), .. }, body } => !contains_break(body),
        _ => false,
    }
}

/// True if control cannot fall off the end of the block (for `guard`).
fn block_exits(b: &Block) -> bool {
    b.stmts.iter().any(|s| match &s.kind {
        StmtKind::Break | StmtKind::Continue => true,
        StmtKind::If { then, els: Some(els), .. } => block_exits(then) && block_exits(els),
        StmtKind::Block(b) => block_exits(b),
        _ => stmt_returns(s),
    })
}

fn contains_break(b: &Block) -> bool {
    b.stmts.iter().any(|s| match &s.kind {
        StmtKind::Break => true,
        StmtKind::If { then, els, .. } => contains_break(then) || els.as_ref().is_some_and(contains_break),
        StmtKind::Guard { els, .. } => contains_break(els),
        StmtKind::Block(b) => contains_break(b),
        // `break` inside a nested loop targets that loop.
        _ => false,
    })
}
