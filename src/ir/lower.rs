//! Lowering from the checked AST to tinyIR.
//!
//! SSA form is built directly while lowering, with the algorithm of Braun
//! et al., "Simple and Efficient Construction of Static Single Assignment
//! Form" (CC 2013): each block records the current value of every local
//! variable; a read in a block that does not define it looks it up in the
//! predecessors, adding a block parameter where control flow merges. A
//! block is sealed once all its predecessors are known.

use super::*;
use crate::ast::*;
use crate::diag::{Diagnostic, Span};
use crate::sema::Checked;
use std::collections::{HashMap, HashSet};

type Result<T> = std::result::Result<T, Diagnostic>;

fn unsupported(span: Span, what: &str) -> Diagnostic {
    Diagnostic::error(span, format!("tinyIR does not support {what} yet"))
}

/// Whether tinyIR can hold values of type `t` (the scalar core for now).
fn scalar(t: Type) -> bool {
    t.is_numeric() || t == Type::Bool
}

/// Lowers a whole program. Fails with the first construct outside the
/// subset tinyIR covers so far.
pub fn lower(checked: &Checked) -> Result<Module> {
    let mut m = Module::default();
    let globals: HashSet<String> = checked.globals.iter().map(|g| g.0.clone()).collect();
    for (g, t) in &checked.globals {
        if !scalar(*t) {
            return Err(unsupported(Span::default(), &format!("global variables of type '{t}'")));
        }
        m.globals.push((g.clone(), *t));
    }
    let mut top = Vec::new();
    for item in &checked.program.items {
        match item {
            Item::Func(f) => m.funcs.push(lower_func(checked, &globals, f)?),
            Item::Stmt(s) => top.push(s),
            Item::Struct(s) => {
                let what = if s.is_class { "classes" } else { "structs" };
                return Err(unsupported(s.name_span, what));
            }
            Item::Enum(e) => return Err(unsupported(e.name_span, "enums")),
            Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }
    let mut b = FnBuilder::new(&globals, "main".into(), vec![], Type::Void);
    for s in top {
        b.stmt(s)?;
    }
    b.terminate(Terminator::Return(None));
    m.funcs.push(b.finish());
    Ok(m)
}

fn lower_func(checked: &Checked, globals: &HashSet<String>, f: &FuncDecl) -> Result<Function> {
    let sig = &checked.funcs[&f.symbol];
    for (p, t) in f.params.iter().zip(&sig.params) {
        if p.inout {
            return Err(unsupported(p.span, "inout parameters"));
        }
        if !scalar(*t) {
            return Err(unsupported(p.span, &format!("parameters of type '{t}'")));
        }
    }
    if sig.ret != Type::Void && !scalar(sig.ret) {
        return Err(unsupported(f.name_span, &format!("results of type '{}'", sig.ret)));
    }
    let mut b = FnBuilder::new(globals, f.symbol.clone(), sig.params.clone(), sig.ret);
    for (i, p) in f.params.iter().enumerate() {
        let v = b.f.blocks[0].params[i].0;
        b.declare(&p.name, sig.params[i]);
        b.write(&p.name, v);
    }
    b.block(&f.body)?;
    let end = if sig.ret == Type::Void { Terminator::Return(None) } else { Terminator::Unreachable };
    b.terminate(end);
    Ok(b.finish())
}

struct LoopCtx {
    label: Option<String>,
    brk: BlockId,
    /// `None` for a labeled statement that is not a loop.
    cont: Option<BlockId>,
}

struct FnBuilder<'a> {
    globals: &'a HashSet<String>,
    f: Function,
    cur: BlockId,
    /// Whether the current block already has its terminator.
    done: bool,
    preds: Vec<Vec<BlockId>>,
    sealed: Vec<bool>,
    defs: HashMap<(String, BlockId), Value>,
    incomplete: HashMap<BlockId, Vec<(String, Value)>>,
    var_types: HashMap<String, Type>,
    loops: Vec<LoopCtx>,
    /// A label waiting for the loop statement it names.
    pending_label: Option<String>,
    hidden: u32,
}

impl<'a> FnBuilder<'a> {
    fn new(globals: &'a HashSet<String>, name: String, params: Vec<Type>, ret: Type) -> Self {
        let mut f = Function { name, params: params.clone(), ret, blocks: Vec::new(), next_value: 0 };
        f.blocks.push(super::Block { params: Vec::new(), insts: Vec::new(), term: Terminator::Unreachable });
        for t in params {
            let v = Value(f.next_value);
            f.next_value += 1;
            f.blocks[0].params.push((v, t));
        }
        FnBuilder {
            globals,
            f,
            cur: BlockId(0),
            done: false,
            preds: vec![Vec::new()],
            sealed: vec![true],
            defs: HashMap::new(),
            incomplete: HashMap::new(),
            var_types: HashMap::new(),
            loops: Vec::new(),
            pending_label: None,
            hidden: 0,
        }
    }

    fn finish(self) -> Function {
        self.f
    }

    // ---- blocks and SSA construction ------------------------------------

    fn new_block(&mut self) -> BlockId {
        self.f.blocks.push(super::Block { params: Vec::new(), insts: Vec::new(), term: Terminator::Unreachable });
        self.preds.push(Vec::new());
        self.sealed.push(false);
        BlockId(self.f.blocks.len() as u32 - 1)
    }

    fn switch_to(&mut self, b: BlockId) {
        self.cur = b;
        self.done = false;
    }

    fn new_value(&mut self) -> Value {
        let v = Value(self.f.next_value);
        self.f.next_value += 1;
        v
    }

    fn emit(&mut self, ty: Type, op: Op) -> Value {
        let v = self.new_value();
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { result: Some(v), ty, op });
        v
    }

    fn emit_void(&mut self, op: Op) {
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { result: None, ty: Type::Void, op });
    }

    /// Ends the current block. Code after a `return` or `break` is
    /// unreachable; it goes into a fresh block with no predecessors.
    fn terminate(&mut self, term: Terminator) {
        if self.done {
            return;
        }
        for t in term.targets() {
            self.preds[t.block.0 as usize].push(self.cur);
        }
        self.f.blocks[self.cur.0 as usize].term = term;
        self.done = true;
    }

    fn jump(&mut self, to: BlockId) {
        self.terminate(Terminator::Jump(Target { block: to, args: vec![] }));
    }

    fn branch(&mut self, c: Value, a: BlockId, b: BlockId) {
        self.terminate(Terminator::Branch(c, Target { block: a, args: vec![] }, Target { block: b, args: vec![] }));
    }

    /// Continues after a terminator in an unreachable block.
    fn dead_block(&mut self) {
        let b = self.new_block();
        self.sealed[b.0 as usize] = true;
        self.switch_to(b);
    }

    fn seal(&mut self, b: BlockId) {
        while let Some(list) = self.incomplete.remove(&b) {
            for (var, param) in list {
                self.add_param_operands(&var, b, param);
            }
        }
        self.sealed[b.0 as usize] = true;
    }

    fn declare(&mut self, var: &str, t: Type) {
        self.var_types.insert(var.to_string(), t);
    }

    fn write(&mut self, var: &str, v: Value) {
        self.defs.insert((var.to_string(), self.cur), v);
    }

    fn read(&mut self, var: &str) -> Value {
        self.read_in(var, self.cur)
    }

    fn read_in(&mut self, var: &str, b: BlockId) -> Value {
        if let Some(v) = self.defs.get(&(var.to_string(), b)) {
            return *v;
        }
        let ty = self.var_types[var];
        let v = if !self.sealed[b.0 as usize] {
            let p = self.add_param(b, ty);
            self.incomplete.entry(b).or_default().push((var.to_string(), p));
            p
        } else if self.preds[b.0 as usize].len() == 1 {
            let pred = self.preds[b.0 as usize][0];
            self.read_in(var, pred)
        } else if b.0 == 0 || self.preds[b.0 as usize].is_empty() {
            // Unreachable code (or a read the front end proved never runs).
            let saved = (self.cur, self.done);
            self.cur = b;
            let zero = if ty.is_float() {
                Const::Float(0.0)
            } else if ty == Type::Bool {
                Const::Bool(false)
            } else {
                Const::Int(0)
            };
            let v = self.new_value();
            self.f.blocks[b.0 as usize].insts.insert(0, Inst { result: Some(v), ty, op: Op::Const(zero) });
            (self.cur, self.done) = saved;
            v
        } else {
            let p = self.add_param(b, ty);
            self.defs.insert((var.to_string(), b), p);
            self.add_param_operands(var, b, p);
            p
        };
        self.defs.insert((var.to_string(), b), v);
        v
    }

    fn add_param(&mut self, b: BlockId, ty: Type) -> Value {
        let v = self.new_value();
        self.f.blocks[b.0 as usize].params.push((v, ty));
        v
    }

    /// Passes the value of `var` along every edge into `b`.
    fn add_param_operands(&mut self, var: &str, b: BlockId, _param: Value) {
        let preds = self.preds[b.0 as usize].clone();
        let mut seen = HashSet::new();
        for p in preds {
            if !seen.insert(p) {
                continue; // a branch with both edges into `b`
            }
            let v = self.read_in(var, p);
            for t in self.f.blocks[p.0 as usize].term.targets_mut() {
                if t.block == b {
                    t.args.push(v);
                }
            }
        }
    }

    // ---- statements -----------------------------------------------------

    fn block(&mut self, b: &crate::ast::Block) -> Result<()> {
        for s in &b.stmts {
            self.stmt(s)?;
        }
        Ok(())
    }

    fn is_global(&self, name: &str) -> bool {
        self.globals.contains(name)
    }

    fn assign_var(&mut self, name: &str, v: Value) {
        if self.is_global(name) {
            self.emit_void(Op::StoreGlobal(name.to_string(), v));
        } else {
            self.write(name, v);
        }
    }

    fn stmt(&mut self, s: &Stmt) -> Result<()> {
        if self.done {
            self.dead_block();
        }
        match &s.kind {
            StmtKind::VarDecl { name, init, resolved, name_span, .. } => {
                if !scalar(*resolved) {
                    return Err(unsupported(*name_span, &format!("variables of type '{resolved}'")));
                }
                self.declare(name, *resolved);
                if let Some(init) = init {
                    let v = self.expr(init)?;
                    self.assign_var(name, v);
                }
            }
            StmtKind::Assign { target, op, value } => {
                let ExprKind::Name(name) = &target.kind else {
                    return Err(unsupported(target.span, "assignment to this kind of target"));
                };
                let v = match op {
                    AssignOp::Assign => self.expr(value)?,
                    AssignOp::Compound(bop) => {
                        let cur = self.expr(target)?;
                        let r = self.expr(value)?;
                        self.emit(target.ty, Op::Binary(*bop, cur, r))
                    }
                };
                self.assign_var(name, v);
            }
            StmtKind::Expr(e) => {
                if let ExprKind::Call { target: CallTarget::Builtin(b), args, .. } = &e.kind
                    && b == "print"
                {
                    return self.print(args);
                }
                self.expr_any(e)?;
            }
            StmtKind::If { conds, then, els } => {
                let (t, f, j) = (self.new_block(), self.new_block(), self.new_block());
                self.conds(conds, t, f)?;
                self.seal(t);
                self.seal(f);
                self.switch_to(t);
                self.block(then)?;
                self.jump(j);
                self.switch_to(f);
                if let Some(e) = els {
                    self.block(e)?;
                }
                self.jump(j);
                self.seal(j);
                self.switch_to(j);
            }
            StmtKind::Guard { conds, els } => {
                let (ok, fail) = (self.new_block(), self.new_block());
                self.conds(conds, ok, fail)?;
                self.seal(ok);
                self.seal(fail);
                self.switch_to(fail);
                self.block(els)?;
                self.terminate(Terminator::Unreachable);
                self.switch_to(ok);
            }
            StmtKind::While { conds, body } => {
                let label = self.pending_label.take();
                let (head, body_b, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(head);
                self.switch_to(head);
                self.conds(conds, body_b, exit)?;
                self.seal(body_b);
                self.switch_to(body_b);
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(head) });
                self.block(body)?;
                self.loops.pop();
                self.jump(head);
                self.seal(head);
                self.seal(exit);
                self.switch_to(exit);
            }
            StmtKind::RepeatWhile { body, cond } => {
                let label = self.pending_label.take();
                let (body_b, check, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(body_b);
                self.switch_to(body_b);
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(check) });
                self.block(body)?;
                self.loops.pop();
                self.jump(check);
                self.seal(check);
                self.switch_to(check);
                let c = self.expr(cond)?;
                self.branch(c, body_b, exit);
                self.seal(body_b);
                self.seal(exit);
                self.switch_to(exit);
            }
            StmtKind::ForRange { var, lo, hi, inclusive, body, .. } => self.for_range(var, lo, hi, *inclusive, body)?,
            StmtKind::Return(v) => {
                let v = match v {
                    Some(e) => Some(self.expr(e)?),
                    None => None,
                };
                self.terminate(Terminator::Return(v));
            }
            StmtKind::Break(label) | StmtKind::Continue(label) => {
                let is_break = matches!(s.kind, StmtKind::Break(_));
                let ctx = match label {
                    Some(l) => self.loops.iter().rev().find(|c| c.label.as_deref() == Some(l.as_str())),
                    None => self.loops.iter().rev().find(|c| c.cont.is_some()),
                };
                let Some(ctx) = ctx else { return Err(unsupported(s.span, "this 'break'")) };
                let to = if is_break { ctx.brk } else { ctx.cont.expect("continue targets a loop") };
                self.jump(to);
            }
            StmtKind::Block(b) => self.block(b)?,
            StmtKind::Labeled { label, body } => {
                if matches!(
                    body.kind,
                    StmtKind::While { .. } | StmtKind::RepeatWhile { .. } | StmtKind::ForRange { .. }
                ) {
                    self.pending_label = Some(label.clone());
                    self.stmt(body)?;
                } else {
                    let exit = self.new_block();
                    self.loops.push(LoopCtx { label: Some(label.clone()), brk: exit, cont: None });
                    self.stmt(body)?;
                    self.loops.pop();
                    self.jump(exit);
                    self.seal(exit);
                    self.switch_to(exit);
                }
            }
            StmtKind::Defer(_) => return Err(unsupported(s.span, "'defer'")),
            StmtKind::Switch { .. } => return Err(unsupported(s.span, "'switch'")),
            StmtKind::ForEach { .. } => return Err(unsupported(s.span, "'for-in' over collections")),
            StmtKind::TupleDecl { .. } => return Err(unsupported(s.span, "tuples")),
            StmtKind::LocalFunc(f) => return Err(unsupported(f.name_span, "local functions")),
        }
        Ok(())
    }

    /// Branches to `yes` when every condition holds, else to `no`.
    fn conds(&mut self, conds: &[Cond], yes: BlockId, no: BlockId) -> Result<()> {
        for (i, c) in conds.iter().enumerate() {
            let Cond::Expr(e) = c else {
                let Cond::Let { name_span, .. } = c else { unreachable!() };
                return Err(unsupported(*name_span, "optional binding"));
            };
            let v = self.expr(e)?;
            if i + 1 == conds.len() {
                self.branch(v, yes, no);
            } else {
                let next = self.new_block();
                self.branch(v, next, no);
                self.seal(next);
                self.switch_to(next);
            }
        }
        Ok(())
    }

    /// `for i in lo..<hi` / `lo...hi`: both bounds are evaluated once, and
    /// an empty closed range traps as in Swift.
    fn for_range(
        &mut self,
        var: &Option<String>,
        lo: &Expr,
        hi: &Expr,
        inclusive: bool,
        body: &crate::ast::Block,
    ) -> Result<()> {
        let label = self.pending_label.take();
        let t = lo.ty;
        let l = self.expr(lo)?;
        let h = self.expr(hi)?;
        let ok = self.emit(Type::Bool, Op::Binary(BinOp::Le, l, h));
        self.emit_void(Op::Check(ok, "Fatal error: Range requires lowerBound <= upperBound".into()));
        self.hidden += 1;
        let counter = format!("$i{}", self.hidden);
        self.declare(&counter, t);
        self.write(&counter, l);
        let (head, body_b, next, exit) = (self.new_block(), self.new_block(), self.new_block(), self.new_block());
        if inclusive {
            self.jump(body_b);
        } else {
            self.jump(head);
        }
        // head: `i < hi` (half-open ranges only)
        self.switch_to(head);
        if inclusive {
            self.terminate(Terminator::Unreachable);
        } else {
            let i = self.read(&counter);
            let c = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, h));
            self.branch(c, body_b, exit);
        }
        self.switch_to(body_b);
        if let Some(v) = var {
            let i = self.read(&counter);
            self.declare(v, t);
            self.write(v, i);
        }
        self.loops.push(LoopCtx { label, brk: exit, cont: Some(next) });
        self.block(body)?;
        self.loops.pop();
        self.jump(next);
        self.seal(next);
        // next: advance (a closed range stops after `hi`, without overflowing)
        self.switch_to(next);
        let i = self.read(&counter);
        let one = self.emit(t, Op::Const(Const::Int(1)));
        if inclusive {
            let last = self.emit(Type::Bool, Op::Binary(BinOp::Eq, i, h));
            let step = self.new_block();
            self.branch(last, exit, step);
            self.seal(step);
            self.switch_to(step);
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write(&counter, n);
            self.jump(body_b);
        } else {
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write(&counter, n);
            self.jump(head);
        }
        self.seal(head);
        self.seal(body_b);
        self.seal(exit);
        self.switch_to(exit);
        Ok(())
    }

    fn print(&mut self, args: &[Arg]) -> Result<()> {
        let mut sep = " ".to_string();
        let mut term = "\n".to_string();
        let mut values = Vec::new();
        for a in args {
            match a.label.as_deref() {
                Some(l @ ("separator" | "terminator")) => {
                    let s = literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed print separators"))?;
                    if l == "separator" {
                        sep = s;
                    } else {
                        term = s;
                    }
                }
                _ => values.push(&a.value),
            }
        }
        for (i, v) in values.into_iter().enumerate() {
            if i > 0 {
                self.emit_void(Op::PrintStr(sep.clone()));
            }
            self.print_value(v)?;
        }
        self.emit_void(Op::PrintStr(term));
        Ok(())
    }

    fn print_value(&mut self, e: &Expr) -> Result<()> {
        match &e.kind {
            ExprKind::Str(parts) => {
                for p in parts {
                    match p {
                        InterpPart::Lit(s) => self.emit_void(Op::PrintStr(s.clone())),
                        InterpPart::Expr(x) => self.print_value(x)?,
                    }
                }
                Ok(())
            }
            ExprKind::Paren(inner) => self.print_value(inner),
            _ => {
                let v = self.expr(e)?;
                self.emit_void(Op::Print(v));
                Ok(())
            }
        }
    }

    // ---- expressions ----------------------------------------------------

    /// An expression evaluated for its effects (a `Void` call, say).
    fn expr_any(&mut self, e: &Expr) -> Result<Option<Value>> {
        if e.ty == Type::Void {
            if let ExprKind::Call { .. } = &e.kind {
                self.call(e)?;
                return Ok(None);
            }
            return Err(unsupported(e.span, "this statement"));
        }
        self.expr(e).map(Some)
    }

    fn expr(&mut self, e: &Expr) -> Result<Value> {
        if !scalar(e.ty) {
            return Err(unsupported(e.span, &format!("values of type '{}'", e.ty)));
        }
        Ok(match &e.kind {
            ExprKind::Int(v) if e.ty.is_float() => self.emit(e.ty, Op::Const(Const::Float(*v as f64))),
            ExprKind::Int(v) => self.emit(e.ty, Op::Const(Const::Int(*v))),
            ExprKind::Float(v) => self.emit(e.ty, Op::Const(Const::Float(*v))),
            ExprKind::Bool(v) => self.emit(e.ty, Op::Const(Const::Bool(*v))),
            ExprKind::Name(n) if self.is_global(n) => self.emit(e.ty, Op::LoadGlobal(n.clone())),
            ExprKind::Name(n) if self.var_types.contains_key(n) => self.read(n),
            ExprKind::Paren(inner) => self.expr(inner)?,
            ExprKind::Unary(op, x) => {
                let v = self.expr(x)?;
                let op = match op {
                    UnOp::Neg => UnaryOp::Neg,
                    UnOp::Not => UnaryOp::Not,
                    UnOp::BitNot => UnaryOp::BitNot,
                };
                self.emit(e.ty, Op::Unary(op, v))
            }
            ExprKind::Binary(op @ (BinOp::And | BinOp::Or), l, r) => {
                // Short-circuit: the right side runs only when needed.
                let lv = self.expr(l)?;
                let (rhs, join) = (self.new_block(), self.new_block());
                let p = self.add_param(join, Type::Bool);
                let short = Target { block: join, args: vec![lv] };
                let go = Target { block: rhs, args: vec![] };
                let term = if *op == BinOp::And {
                    Terminator::Branch(lv, go, short)
                } else {
                    Terminator::Branch(lv, short, go)
                };
                self.terminate(term);
                self.seal(rhs);
                self.switch_to(rhs);
                let rv = self.expr(r)?;
                self.terminate(Terminator::Jump(Target { block: join, args: vec![rv] }));
                self.seal(join);
                self.switch_to(join);
                p
            }
            ExprKind::Binary(op, l, r) => {
                if matches!(op, BinOp::Identical | BinOp::NotIdentical) {
                    return Err(unsupported(e.span, "identity comparison"));
                }
                if !scalar(l.ty) || !scalar(r.ty) {
                    return Err(unsupported(e.span, &format!("operands of type '{}'", l.ty)));
                }
                let lv = self.expr(l)?;
                let rv = self.expr(r)?;
                self.emit(e.ty, Op::Binary(*op, lv, rv))
            }
            ExprKind::Ternary(c, a, b) => {
                let cv = self.expr(c)?;
                let (ta, tb, join) = (self.new_block(), self.new_block(), self.new_block());
                let p = self.add_param(join, e.ty);
                self.branch(cv, ta, tb);
                self.seal(ta);
                self.seal(tb);
                self.switch_to(ta);
                let av = self.expr(a)?;
                self.terminate(Terminator::Jump(Target { block: join, args: vec![av] }));
                self.switch_to(tb);
                let bv = self.expr(b)?;
                self.terminate(Terminator::Jump(Target { block: join, args: vec![bv] }));
                self.seal(join);
                self.switch_to(join);
                p
            }
            ExprKind::Call { .. } => self.call(e)?.ok_or_else(|| unsupported(e.span, "this call"))?,
            _ => return Err(unsupported(e.span, "this expression")),
        })
    }

    fn call(&mut self, e: &Expr) -> Result<Option<Value>> {
        let ExprKind::Call { target, args, .. } = &e.kind else { unreachable!() };
        let mut vals = Vec::new();
        let builtin_conv = matches!(target, CallTarget::Builtin(n) if Type::numeric_by_name(n).is_some());
        for a in args {
            if a.label.is_some() && !builtin_conv && !matches!(target, CallTarget::Func(_)) {
                return Err(unsupported(a.value.span, "this argument"));
            }
            if matches!(a.value.kind, ExprKind::InOut(_)) {
                return Err(unsupported(a.value.span, "inout arguments"));
            }
            vals.push(self.expr(&a.value)?);
        }
        let ty = e.ty;
        match target {
            CallTarget::Func(sym) => {
                if ty == Type::Void {
                    self.emit_void(Op::Call(sym.clone(), vals));
                    Ok(None)
                } else {
                    Ok(Some(self.emit(ty, Op::Call(sym.clone(), vals))))
                }
            }
            CallTarget::Builtin(name) if builtin_conv => match args[0].label.as_deref() {
                None => Ok(Some(self.emit(ty, Op::Convert(vals[0])))),
                Some("truncatingIfNeeded") => Ok(Some(self.emit(ty, Op::Truncate(vals[0])))),
                Some(l) => Err(unsupported(e.span, &format!("'{name}({l}:)'"))),
            },
            CallTarget::Builtin(name) => match name.as_str() {
                "abs" => {
                    let x = vals[0];
                    let zero = if ty.is_float() { Const::Float(0.0) } else { Const::Int(0) };
                    let z = self.emit(ty, Op::Const(zero));
                    let neg = self.emit(Type::Bool, Op::Binary(BinOp::Lt, x, z));
                    if ty.is_float() {
                        // `abs(-0.0)` is `0.0`: clear the sign either way.
                        let n = self.emit(ty, Op::Unary(UnaryOp::Neg, x));
                        let pos = self.emit(Type::Bool, Op::Binary(BinOp::Gt, x, z));
                        return Ok(Some(self.select(pos, x, n, ty)));
                    }
                    let (tn, join) = (self.new_block(), self.new_block());
                    let p = self.add_param(join, ty);
                    self.terminate(Terminator::Branch(
                        neg,
                        Target { block: tn, args: vec![] },
                        Target { block: join, args: vec![x] },
                    ));
                    self.seal(tn);
                    self.switch_to(tn);
                    let n = self.emit(ty, Op::Unary(UnaryOp::Neg, x));
                    self.terminate(Terminator::Jump(Target { block: join, args: vec![n] }));
                    self.seal(join);
                    self.switch_to(join);
                    Ok(Some(p))
                }
                "min" | "max" if vals.len() == 2 => {
                    let (a, b) = (vals[0], vals[1]);
                    let op = if name == "min" { BinOp::Lt } else { BinOp::Gt };
                    let c = self.emit(Type::Bool, Op::Binary(op, b, a));
                    Ok(Some(self.select(c, b, a, ty)))
                }
                "precondition" => {
                    let msg = match args.get(1) {
                        Some(a) => literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed messages"))?,
                        None => String::new(),
                    };
                    let msg = if msg.is_empty() {
                        "Precondition failed".to_string()
                    } else {
                        format!("Precondition failed: {msg}")
                    };
                    self.emit_void(Op::Check(vals[0], msg));
                    Ok(None)
                }
                "fatalError" => {
                    let msg = match args.first() {
                        Some(a) => literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed messages"))?,
                        None => String::new(),
                    };
                    self.terminate(Terminator::Trap(format!("Fatal error: {msg}")));
                    Ok(None)
                }
                _ => Err(unsupported(e.span, &format!("'{name}'"))),
            },
            _ => Err(unsupported(e.span, "this kind of call")),
        }
    }

    /// `c ? a : b` for values already computed, through a join block.
    fn select(&mut self, c: Value, a: Value, b: Value, ty: Type) -> Value {
        let join = self.new_block();
        let p = self.add_param(join, ty);
        self.terminate(Terminator::Branch(
            c,
            Target { block: join, args: vec![a] },
            Target { block: join, args: vec![b] },
        ));
        self.seal(join);
        self.switch_to(join);
        p
    }
}

/// The text of a string literal without interpolation.
fn literal(e: &Expr) -> Option<String> {
    match &e.kind {
        ExprKind::Str(parts) => {
            let mut s = String::new();
            for p in parts {
                match p {
                    InterpPart::Lit(l) => s.push_str(l),
                    InterpPart::Expr(_) => return None,
                }
            }
            Some(s)
        }
        _ => None,
    }
}
