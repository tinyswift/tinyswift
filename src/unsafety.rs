//! `--strict-memory-safety` (Swift 6.2's strict memory safety, SE-0458):
//! every use of an unsafe construct must be marked with `unsafe`.
//!
//! Unsafe constructs are values of `UnsafePointer`/`UnsafeMutablePointer`
//! type (creating them, and reading or writing through them, which the
//! compiler cannot check) and calls of functions declared `@unsafe`.
//! `@safe` declarations and `for unsafe` loops are accepted. Marking them makes every place where memory
//! safety rests on the programmer easy to find, which is what drivers and
//! FFI code want; without the flag, `unsafe` is accepted and changes
//! nothing, as in Swift.

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::sema::Checked;

pub fn check(checked: &Checked) -> Result<()> {
    let mut unsafe_funcs = std::collections::HashMap::new();
    let decls = &checked.program.unsafe_decls;
    let mut note = |owner: &str, f: &FuncDecl| {
        if decls.contains(&f.name_span) {
            let name = if owner.is_empty() { f.name.clone() } else { format!("{owner}.{}", f.name) };
            unsafe_funcs.insert(f.symbol.clone(), name);
        }
    };
    for item in &checked.program.items {
        match item {
            Item::Func(f) => note("", f),
            Item::Struct(s) => s.methods.iter().for_each(|f| note(&s.name, f)),
            Item::Enum(e) => e.methods.iter().for_each(|f| note(&e.name, f)),
            Item::Extension(x) => x.methods.iter().for_each(|f| note(&x.target, f)),
            _ => {}
        }
    }
    let w = Walker { marked: &checked.program.unsafe_spans, unsafe_funcs };
    for item in &checked.program.items {
        match item {
            Item::Func(f) if crate::sema::stdlib::is_library(f.name_span) => {}
            Item::Enum(e) if crate::sema::stdlib::is_library(e.name_span) => {}
            Item::Struct(s) if crate::sema::stdlib::is_library(s.name_span) => {}
            Item::Func(f) => w.block(&f.body)?,
            Item::Struct(s) => {
                for f in &s.fields {
                    if let Some(d) = &f.default {
                        w.expr(d)?;
                    }
                }
                for m in &s.methods {
                    w.block(&m.body)?;
                }
                for st in &s.statics {
                    w.expr(&st.init)?;
                }
            }
            Item::Enum(e) => {
                for m in &e.methods {
                    w.block(&m.body)?;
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

struct Walker<'a> {
    marked: &'a [Span],
    /// The symbols of `@unsafe` functions, and their names.
    unsafe_funcs: std::collections::HashMap<String, String>,
}

impl Walker<'_> {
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
            StmtKind::VarDecl { init, .. } => init.iter().try_for_each(|e| self.expr(e)),
            StmtKind::Assign { target, value, .. } => {
                self.expr(target)?;
                self.expr(value)
            }
            StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::TupleDecl { init: e, .. } => self.expr(e),
            StmtKind::DoCatch { body, catches, .. } => {
                self.block(body)?;
                catches.iter().try_for_each(|c| self.block(&c.body))
            }
            StmtKind::If { conds, then, els } => {
                self.conds(conds)?;
                self.block(then)?;
                els.iter().try_for_each(|b| self.block(b))
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds)?;
                self.block(els)
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject)?;
                for c in cases {
                    c.guard.iter().try_for_each(|g| self.expr(g))?;
                    self.block(&c.body)?;
                }
                Ok(())
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body)?;
                self.expr(cond)
            }
            StmtKind::While { conds, body } => {
                self.conds(conds)?;
                self.block(body)
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo)?;
                self.expr(hi)?;
                self.block(body)
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.expr(seq)?;
                self.block(body)
            }
            StmtKind::Return(e) => e.iter().try_for_each(|e| self.expr(e)),
            StmtKind::Break(_) | StmtKind::Continue(_) => Ok(()),
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b),
            StmtKind::LocalFunc(f) => self.block(&f.body),
            StmtKind::Labeled { body, .. } => self.stmt(body),
        }
    }

    fn is_marked(&self, span: Span) -> bool {
        self.marked.iter().any(|m| m.start <= span.start && span.end <= m.end)
    }

    /// The unsafe construct `e` is, if any.
    fn unsafe_use(&self, e: &Expr) -> Option<String> {
        if e.ty.pointer_info().is_some() {
            return Some(format!("a value of unsafe type '{}'", e.ty));
        }
        if let ExprKind::Call { target: CallTarget::Func(sym) | CallTarget::Method { symbol: sym, .. }, .. } = &e.kind
            && let Some(name) = self.unsafe_funcs.get(sym)
        {
            return Some(format!("'{name}', which is declared '@unsafe'"));
        }
        // `unsafeLoad` (see `sema::spans`).
        if let ExprKind::Call { callee: Callee::Method(_, name, _), .. } = &e.kind
            && matches!(name.as_str(), "__load" | "__loadStruct")
        {
            return Some("'unsafeLoad', which is declared '@unsafe'".into());
        }
        None
    }

    fn expr(&self, e: &Expr) -> Result<()> {
        if self.is_marked(e.span) {
            return Ok(());
        }
        if let Some(what) = self.unsafe_use(e) {
            return Err(Diagnostic::error(e.span, "expression uses unsafe constructs but is not marked with 'unsafe'")
                .with_note(format!("it uses {what}; write 'unsafe' in front of the expression")));
        }
        if let ExprKind::Closure(c) = &e.kind {
            return self.block(&c.body);
        }
        crate::sema::definite::children(e).into_iter().try_for_each(|c| self.expr(c))
    }
}
