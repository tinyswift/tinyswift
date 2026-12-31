//! `--no-alloc` mode: rejects every construct that may allocate on the heap.
//!
//! A program that passes this check never calls `malloc`: it uses only
//! scalars, structs, enums, tuples, optionals, string literals and closures
//! that capture nothing. This is the mode for firmware, kernels and other
//! code that must run without a heap. The C runtime is also built with
//! `TS_NO_ALLOC`, which turns any allocation that slips through into a trap.

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::sema::Checked;

pub fn check(checked: &Checked) -> Result<()> {
    let w = Walker { checked };
    for item in &checked.program.items {
        match item {
            // The library allocates (arguments, lines read), which traps at
            // run time in this mode; a program that does not use it is fine.
            Item::Func(f) if crate::sema::stdlib::is_library(f.name_span) => {}
            Item::Enum(e) if crate::sema::stdlib::is_library(e.name_span) => {}
            Item::Struct(s) if crate::sema::stdlib::is_library(s.name_span) => {}
            Item::Func(f) => w.func(f)?,
            Item::Struct(s) => {
                for f in &s.fields {
                    if let Some(d) = &f.default {
                        w.expr(d)?;
                    }
                }
                for m in &s.methods {
                    w.func(m)?;
                }
                for st in &s.statics {
                    w.expr(&st.init)?;
                }
            }
            Item::Enum(e) => {
                for m in &e.methods {
                    w.func(m)?;
                }
                for st in &e.statics {
                    w.expr(&st.init)?;
                }
            }
            Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
            Item::Stmt(s) => w.stmt(s)?,
        }
    }
    Ok(())
}

fn err(span: Span, what: &str) -> Diagnostic {
    Diagnostic::error(span, format!("{what} allocates memory, which is not allowed with --no-alloc"))
}

/// Whether a value of this type owns heap memory when it is not a literal.
fn heap(t: Type) -> bool {
    match t {
        Type::String | Type::Character | Type::Array(_) | Type::Dict(_) | Type::Class(_) => true,
        Type::Optional(_) => t.optional_inner().is_some_and(heap),
        Type::Tuple(_) => t.tuple_elems().is_some_and(|es| es.iter().any(|(_, t)| heap(*t))),
        _ => false,
    }
}

fn type_desc(t: Type) -> &'static str {
    match t {
        Type::Array(_) => "creating an array",
        Type::Dict(_) => "creating a dictionary",
        Type::Class(_) => "creating a class instance",
        _ => "creating a string",
    }
}

struct Walker<'a> {
    checked: &'a Checked,
}

impl Walker<'_> {
    fn func(&self, f: &FuncDecl) -> Result<()> {
        self.block(&f.body)
    }

    fn block(&self, b: &Block) -> Result<()> {
        b.stmts.iter().try_for_each(|s| self.stmt(s))
    }

    fn conds(&self, conds: &[Cond]) -> Result<()> {
        for c in conds {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.expr(e)?,
            }
        }
        Ok(())
    }

    fn stmt(&self, s: &Stmt) -> Result<()> {
        match &s.kind {
            StmtKind::VarDecl { init, .. } => {
                if let Some(e) = init {
                    self.expr(e)?;
                }
            }
            StmtKind::Assign { target, op, value } => {
                if *op == AssignOp::Compound(BinOp::Add) && matches!(target.ty, Type::String) {
                    return Err(err(s.span, "appending to a string"));
                }
                self.expr(target)?;
                self.expr(value)?;
            }
            StmtKind::Expr(e) => self.expr(e)?,
            // Errors are boxed `any Error` values.
            StmtKind::Throw(_) => return Err(err(s.span, "throwing errors")),
            StmtKind::DoCatch { body, catches, .. } => {
                self.block(body)?;
                for c in catches {
                    self.block(&c.body)?;
                }
            }
            StmtKind::If { conds, then, els } => {
                self.conds(conds)?;
                self.block(then)?;
                if let Some(b) = els {
                    self.block(b)?;
                }
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds)?;
                self.block(els)?;
            }
            StmtKind::TupleDecl { init, .. } => self.expr(init)?,
            StmtKind::Switch { subject, cases } => {
                self.expr(subject)?;
                for c in cases {
                    for p in &c.patterns {
                        self.pattern(p)?;
                    }
                    if let Some(g) = &c.guard {
                        self.expr(g)?;
                    }
                    self.block(&c.body)?;
                }
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body)?;
                self.expr(cond)?;
            }
            StmtKind::While { conds, body } => {
                self.conds(conds)?;
                self.block(body)?;
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo)?;
                self.expr(hi)?;
                self.block(body)?;
            }
            StmtKind::ForEach { seq, body, .. } => {
                if matches!(seq.ty, Type::String) {
                    return Err(err(seq.span, "iterating over the characters of a string"));
                }
                self.expr(seq)?;
                self.block(body)?;
            }
            StmtKind::Return(e) => {
                if let Some(e) = e {
                    self.expr(e)?;
                }
            }
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b)?,
            StmtKind::LocalFunc(f) => self.func(f)?,
            StmtKind::Labeled { body, .. } => self.stmt(body)?,
        }
        Ok(())
    }

    fn pattern(&self, p: &Pattern) -> Result<()> {
        match &p.kind {
            PatternKind::Wildcard | PatternKind::Bind { .. } => Ok(()),
            PatternKind::Expr(e) => self.expr(e),
            PatternKind::Range { lo, hi, .. } => {
                self.expr(lo)?;
                self.expr(hi)
            }
            PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().try_for_each(|(_, p)| self.pattern(p)),
            PatternKind::OptionalSome(sub) | PatternKind::Cast(sub, ..) => self.pattern(sub),
            PatternKind::OptionalNone => Ok(()),
            PatternKind::Tuple(elems) => elems.iter().try_for_each(|p| self.pattern(p)),
        }
    }

    fn is_class_name(&self, name: &str, t: Type) -> bool {
        matches!(t, Type::Class(id) if self.checked.structs[id.0 as usize].name == name)
    }

    fn expr(&self, e: &Expr) -> Result<()> {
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
            | ExprKind::TypeExpr(_) => Ok(()),
            ExprKind::Str(parts) => {
                if parts.iter().any(|p| matches!(p, InterpPart::Expr(_))) {
                    return Err(err(e.span, "string interpolation"));
                }
                Ok(())
            }
            ExprKind::Unary(_, a)
            | ExprKind::RawValue(a)
            | ExprKind::ForceUnwrap(a)
            | ExprKind::BindOptional(a)
            | ExprKind::OptionalEval(a)
            | ExprKind::TupleField(a, _)
            | ExprKind::InjectOptional(a)
            | ExprKind::Paren(a)
            | ExprKind::Consume(a)
            | ExprKind::Try(_, a)
            | ExprKind::Await(a)
            | ExprKind::Checked(a)
            | ExprKind::Access(a, _)
            | ExprKind::Upcast(a) => self.expr(a),
            ExprKind::Cast { value, .. } => self.expr(value),
            ExprKind::InOut(a) => self.expr(a),
            ExprKind::Erase(a) => {
                if !matches!(a.ty, Type::Class(_)) {
                    return Err(err(e.span, "wrapping a value in an 'any' type"));
                }
                self.expr(a)
            }
            ExprKind::Binary(op, a, b) => {
                if *op == BinOp::Add && matches!(e.ty, Type::String) {
                    return Err(err(e.span, "string concatenation"));
                }
                self.expr(a)?;
                self.expr(b)
            }
            ExprKind::Coalesce(a, b) | ExprKind::Subscript(a, b) => {
                self.expr(a)?;
                self.expr(b)
            }
            ExprKind::Ternary(a, b, c) | ExprKind::DictDefault(a, b, c) => {
                self.expr(a)?;
                self.expr(b)?;
                self.expr(c)
            }
            ExprKind::Tuple(es) => es.iter().try_for_each(|(_, e)| self.expr(e)),
            ExprKind::ArrayLit(_) => Err(err(e.span, "an array literal")),
            ExprKind::DictLit(_) => Err(err(e.span, "a dictionary literal")),
            ExprKind::Closure(c) => {
                if !c.captures.is_empty() {
                    return Err(err(e.span, "a closure that captures variables"));
                }
                self.block(&c.body)
            }
            ExprKind::Member(base, name, _) => {
                // Properties of built-in values such as `s.first` or
                // `c.uppercased` build new strings; stored properties of
                // structs and classes are plain reads.
                let builtin_base = !matches!(base.ty, Type::Struct(_) | Type::Class(_) | Type::Enum(_));
                if builtin_base && heap(e.ty) {
                    return Err(err(e.span, &format!("'{name}'")));
                }
                self.expr(base)
            }
            ExprKind::Call { callee, args, target } => {
                // `s.uppercased()`, which the library does.
                if let Callee::Name(n, _) = callee
                    && let Some(m) = n.strip_prefix("__Text_")
                {
                    return Err(err(e.span, &format!("'{m}'")));
                }
                match target {
                    CallTarget::Builtin(b) => {
                        let grows = matches!(b.as_str(), "String.append");
                        if grows {
                            return Err(err(e.span, "appending to a string"));
                        }
                        if b == "Ptr.allocate" {
                            return Err(err(e.span, "allocating memory for a pointer"));
                        }
                        if b != "Character" && heap(e.ty) {
                            let what = match callee {
                                Callee::Method(_, m, _) => format!("'{m}'"),
                                _ => type_desc(e.ty).to_string(),
                            };
                            return Err(err(e.span, &what));
                        }
                    }
                    CallTarget::EnumCase(id, idx)
                        if self.checked.structs[id.0 as usize].cases[*idx].boxed.is_some() =>
                    {
                        return Err(err(e.span, "an 'indirect' enum case"));
                    }
                    CallTarget::Init(..) | CallTarget::Func(_) if matches!(e.ty, Type::Class(_)) => {
                        let ctor = match callee {
                            Callee::Name(n, _) => self.is_class_name(n, e.ty),
                            Callee::Type(_) | Callee::ImplicitMember(..) => true,
                            _ => false,
                        };
                        if ctor {
                            return Err(err(e.span, "creating a class instance"));
                        }
                    }
                    _ => {}
                }
                match callee {
                    Callee::Method(recv, ..) | Callee::Value(recv) => self.expr(recv)?,
                    _ => {}
                }
                args.iter().try_for_each(|a| self.expr(&a.value))
            }
        }
    }
}
