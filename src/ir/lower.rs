//! Lowering from the checked AST to tinyIR.
//!
//! SSA form is built directly while lowering, with the algorithm of Braun
//! et al., "Simple and Efficient Construction of Static Single Assignment
//! Form" (CC 2013): each block records the current value of every local
//! variable; a read in a block that does not define it looks it up in the
//! predecessors, adding a block parameter where control flow merges. A
//! block is sealed once all its predecessors are known.
//!
//! Value types are taken apart into their scalar leaves ("scalar
//! replacement of aggregates"): a struct is its fields' leaves in order, a
//! tuple its elements', an optional a `Bool` flag followed by its payload,
//! and an enum an `Int` tag followed by the payload of every case. tinyIR
//! itself only knows scalars, so values of these types live in SSA values
//! and never touch memory. Functions take and return leaves; `inout`
//! parameters and `mutating` methods follow Swift's copy-in/copy-out model:
//! the final values are returned after the function's result, and the
//! caller writes them back.

use super::*;
use crate::ast::*;
use crate::diag::{Diagnostic, Span};
use crate::sema::{Checked, FuncSig};
use std::collections::{HashMap, HashSet};

type Result<T> = std::result::Result<T, Diagnostic>;

fn unsupported(span: Span, what: &str) -> Diagnostic {
    Diagnostic::error(span, format!("tinyIR does not support {what} yet"))
}

/// Whether tinyIR holds values of type `t` directly.
fn scalar(t: Type) -> bool {
    t.is_numeric() || t == Type::Bool
}

const NIL_MSG: &str = "Fatal error: Unexpectedly found nil while unwrapping an Optional value";

/// Program-wide facts the lowering of every function needs.
struct Ctx<'a> {
    checked: &'a Checked,
    module: String,
    globals: HashMap<String, Type>,
    /// Default values of each struct's stored properties.
    defaults: HashMap<StructId, Vec<Option<&'a Expr>>>,
}

impl<'a> Ctx<'a> {
    fn info(&self, id: StructId) -> &'a crate::sema::StructInfo {
        &self.checked.structs[id.0 as usize]
    }

    /// The scalar leaves of `t`, or `None` when tinyIR cannot hold it yet.
    fn leaves(&self, t: Type) -> Option<Vec<Type>> {
        let mut out = Vec::new();
        self.collect_leaves(t, &mut out, 0).then_some(out)
    }

    fn collect_leaves(&self, t: Type, out: &mut Vec<Type>, depth: usize) -> bool {
        if depth > 32 {
            return false;
        }
        match t {
            _ if scalar(t) => out.push(t),
            Type::Void => {}
            Type::Tuple(_) => {
                for (_, e) in t.tuple_elems().unwrap() {
                    if !self.collect_leaves(e, out, depth + 1) {
                        return false;
                    }
                }
            }
            Type::Optional(_) => {
                out.push(Type::Bool);
                return self.collect_leaves(t.optional_inner().unwrap(), out, depth + 1);
            }
            Type::Struct(id) => {
                for f in &self.info(id).fields {
                    if !self.collect_leaves(f.ty, out, depth + 1) {
                        return false;
                    }
                }
            }
            Type::Enum(id) => {
                out.push(Type::Int);
                for c in &self.info(id).cases {
                    for (_, p) in &c.payload {
                        if !self.collect_leaves(*p, out, depth + 1) {
                            return false;
                        }
                    }
                }
            }
            _ => return false,
        }
        true
    }

    fn leaves_at(&self, t: Type, span: Span) -> Result<Vec<Type>> {
        self.leaves(t).ok_or_else(|| unsupported(span, &format!("values of type '{t}'")))
    }

    fn count(&self, t: Type) -> usize {
        self.leaves(t).map_or(0, |l| l.len())
    }

    /// Where field `idx` of struct `id` starts among its leaves.
    fn field_offset(&self, id: StructId, idx: usize) -> usize {
        self.info(id).fields[..idx].iter().map(|f| self.count(f.ty)).sum()
    }

    fn tuple_offset(&self, t: Type, idx: usize) -> usize {
        t.tuple_elems().unwrap()[..idx].iter().map(|e| self.count(e.1)).sum()
    }

    /// Where the payload of case `idx` of enum `id` starts (after the tag).
    fn case_offset(&self, id: StructId, idx: usize) -> usize {
        1 + self.info(id).cases[..idx].iter().flat_map(|c| &c.payload).map(|p| self.count(p.1)).sum::<usize>()
    }

    /// The type of `self` in members of `id`.
    fn self_type(&self, id: StructId, span: Span) -> Result<Type> {
        let info = self.info(id);
        if info.is_class {
            return Err(unsupported(span, "classes"));
        }
        Ok(if info.is_enum { Type::Enum(id) } else { Type::Struct(id) })
    }

    /// Whether a function with this signature takes `self` first.
    fn takes_self(sig: &FuncSig) -> bool {
        sig.owner.is_some() && matches!(sig.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter)
    }

    /// The leaves a function takes and returns: `self`, then the
    /// parameters; the result, then `self` again for a `mutating` member,
    /// then each `inout` parameter's final value.
    fn shape(&self, sig: &FuncSig, span: Span) -> Result<(Vec<Type>, Vec<Type>)> {
        let mut params = Vec::new();
        let mut rets = self.leaves_at(sig.ret, span)?;
        if Self::takes_self(sig) {
            let (id, mutating) = sig.owner.unwrap();
            let st = self.leaves_at(self.self_type(id, span)?, span)?;
            params.extend(st.iter().copied());
            if mutating {
                rets.extend(st);
            }
        }
        for (t, inout) in sig.params.iter().zip(&sig.inouts) {
            let l = self.leaves_at(*t, span)?;
            params.extend(l.iter().copied());
            if *inout {
                rets.extend(l);
            }
        }
        Ok((params, rets))
    }
}

/// Lowers a whole program. Fails with the first construct outside the
/// subset tinyIR covers so far. `module` is the Swift module name, which
/// appears when nested values are printed.
pub fn lower(checked: &Checked, module: &str) -> Result<Module> {
    let mut cx = Ctx { checked, module: module.to_string(), globals: HashMap::new(), defaults: HashMap::new() };
    let mut m = Module::default();
    for (g, t) in &checked.globals {
        let leaves =
            cx.leaves(*t).ok_or_else(|| unsupported(Span::default(), &format!("global variables of type '{t}'")))?;
        for (i, lt) in leaves.iter().enumerate() {
            m.globals.push((leaf_name(g, *t, i), *lt));
        }
        cx.globals.insert(g.clone(), *t);
    }
    let ids: HashMap<&str, StructId> =
        checked.structs.iter().enumerate().map(|(i, s)| (s.name.as_str(), StructId(i as u32))).collect();
    let mut funcs: Vec<&FuncDecl> = Vec::new();
    let mut top = Vec::new();
    for item in &checked.program.items {
        match item {
            Item::Func(f) => funcs.push(f),
            Item::Stmt(s) => top.push(s),
            Item::Struct(s) if s.is_class => return Err(unsupported(s.name_span, "classes")),
            Item::Struct(s) => {
                if let Some(id) = ids.get(s.name.as_str()) {
                    cx.defaults.insert(*id, s.fields.iter().map(|f| f.default.as_ref()).collect());
                }
                if let Some(st) = s.statics.first() {
                    return Err(unsupported(st.name_span, "static properties"));
                }
                funcs.extend(&s.methods);
            }
            Item::Enum(e) => {
                if let Some(st) = e.statics.first() {
                    return Err(unsupported(st.name_span, "static properties"));
                }
                funcs.extend(&e.methods);
            }
            Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }
    let cx = cx;
    for f in funcs {
        m.funcs.push(lower_func(&cx, f)?);
    }
    let mut b = FnBuilder::new(&cx, "main".into(), vec![], vec![]);
    b.push_scope();
    for s in top {
        b.stmt(s)?;
    }
    b.pop_scope()?;
    b.terminate(Terminator::Return(vec![]));
    m.funcs.push(b.finish());
    Ok(m)
}

/// The name of leaf `i` of variable `name` (just the name for scalars).
fn leaf_name(name: &str, t: Type, i: usize) -> String {
    if scalar(t) { name.to_string() } else { format!("{name}#{i}") }
}

fn lower_func<'a>(cx: &'a Ctx<'a>, f: &'a FuncDecl) -> Result<Function> {
    let sig = &cx.checked.funcs[&f.symbol];
    let (params, rets) = cx.shape(sig, f.name_span)?;
    let mut b = FnBuilder::new(cx, f.symbol.clone(), params, rets);
    let mut next = 0;
    let mut take = |b: &mut FnBuilder, name: &str, t: Type| {
        let n = cx.count(t);
        let vals: Vec<Value> = b.f.blocks[0].params[next..next + n].iter().map(|p| p.0).collect();
        next += n;
        b.declare_ty(name, t);
        b.write_var(name, vals);
    };
    if Ctx::takes_self(sig) {
        let (id, mutating) = sig.owner.unwrap();
        let st = cx.self_type(id, f.name_span)?;
        take(&mut b, "self", st);
        if mutating {
            b.self_out = true;
        }
    }
    for (p, t) in f.params.iter().zip(&sig.params) {
        take(&mut b, &p.name, *t);
        if p.inout {
            b.inouts.push(p.name.clone());
        }
    }
    if f.kind == FuncKind::Init {
        // `self` starts out with the stored property defaults.
        let (Type::Struct(id) | Type::Enum(id)) = sig.ret else {
            return Err(unsupported(f.name_span, "class initializers"));
        };
        let st = sig.ret;
        b.declare_ty("self", st);
        let mut vals = Vec::new();
        if let Type::Struct(_) = st {
            let fields = &cx.info(id).fields;
            let defaults = cx.defaults.get(&id).cloned().unwrap_or_default();
            for (i, fi) in fields.iter().enumerate() {
                match defaults.get(i).copied().flatten() {
                    Some(d) => vals.extend(b.expr(d)?),
                    None => {
                        let l = cx.leaves_at(fi.ty, f.name_span)?;
                        vals.extend(b.zeros(&l));
                    }
                }
            }
        } else {
            let l = cx.leaves_at(st, f.name_span)?;
            vals = b.zeros(&l);
        }
        b.write_var("self", vals);
        b.is_init = true;
    }
    b.push_scope();
    b.stmts(&f.body.stmts)?;
    b.pop_scope()?;
    if sig.ret == Type::Void || b.is_init {
        let vals = b.epilogue(vec![]);
        b.terminate(Terminator::Return(vals));
    } else {
        b.terminate(Terminator::Unreachable);
    }
    Ok(b.finish())
}

struct LoopCtx {
    label: Option<String>,
    brk: BlockId,
    /// `None` for a labeled statement that is not a loop, and for `switch`.
    cont: Option<BlockId>,
    /// Whether an unlabeled `break` ends this statement (loops and `switch`).
    breakable: bool,
    /// How many defer scopes were open when the statement started.
    depth: usize,
}

/// A place that can be assigned: a range of leaves of a variable.
#[derive(Clone)]
struct Place {
    var: String,
    offset: usize,
    len: usize,
}

/// Text to print, then a value (already evaluated) to print.
type PrintPart<'a> = (Option<String>, Option<(&'a Expr, Vec<Value>)>);

type Defers<'a> = Vec<Vec<&'a crate::ast::Block>>;

struct FnBuilder<'a> {
    cx: &'a Ctx<'a>,
    f: Function,
    cur: BlockId,
    /// Whether the current block already has its terminator.
    done: bool,
    preds: Vec<Vec<BlockId>>,
    sealed: Vec<bool>,
    defs: HashMap<(String, BlockId), Value>,
    incomplete: HashMap<BlockId, Vec<(String, Value)>>,
    /// The type of each local variable, and of each of their leaves.
    var_types: HashMap<String, Type>,
    leaf_types: HashMap<String, Type>,
    loops: Vec<LoopCtx>,
    /// A label waiting for the loop statement it names.
    pending_label: Option<String>,
    hidden: u32,
    /// `defer` blocks of each open scope.
    defers: Defers<'a>,
    /// The innermost optional chain's exit block and its parameter types.
    chains: Vec<(BlockId, Vec<Type>)>,
    is_init: bool,
    /// Whether this is a `mutating` member (which returns `self` at the end).
    self_out: bool,
    inouts: Vec<String>,
}

impl<'a> FnBuilder<'a> {
    fn new(cx: &'a Ctx<'a>, name: String, params: Vec<Type>, ret: Vec<Type>) -> Self {
        let mut f = Function { name, params: params.clone(), ret, blocks: Vec::new(), next_value: 0 };
        f.blocks.push(super::Block { params: Vec::new(), insts: Vec::new(), term: Terminator::Unreachable });
        for t in params {
            let v = Value(f.next_value);
            f.next_value += 1;
            f.blocks[0].params.push((v, t));
        }
        FnBuilder {
            cx,
            f,
            cur: BlockId(0),
            done: false,
            preds: vec![Vec::new()],
            sealed: vec![true],
            defs: HashMap::new(),
            incomplete: HashMap::new(),
            var_types: HashMap::new(),
            leaf_types: HashMap::new(),
            loops: Vec::new(),
            pending_label: None,
            hidden: 0,
            defers: Vec::new(),
            chains: Vec::new(),
            is_init: false,
            self_out: false,
            inouts: Vec::new(),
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
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results: vec![(v, ty)], op });
        v
    }

    fn emit_void(&mut self, op: Op) {
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results: vec![], op });
    }

    fn emit_call(&mut self, name: &str, args: Vec<Value>, rets: &[Type]) -> Vec<Value> {
        let results: Vec<(Value, Type)> = rets.iter().map(|t| (self.new_value(), *t)).collect();
        let vals = results.iter().map(|r| r.0).collect();
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results, op: Op::Call(name.to_string(), args) });
        vals
    }

    fn constant(&mut self, t: Type, c: Const) -> Value {
        self.emit(t, Op::Const(c))
    }

    fn int(&mut self, i: i128) -> Value {
        self.constant(Type::Int, Const::Int(i))
    }

    fn boolean(&mut self, b: bool) -> Value {
        self.constant(Type::Bool, Const::Bool(b))
    }

    fn zero_const(t: Type) -> Const {
        if t.is_float() {
            Const::Float(0.0)
        } else if t == Type::Bool {
            Const::Bool(false)
        } else {
            Const::Int(0)
        }
    }

    fn zeros(&mut self, tys: &[Type]) -> Vec<Value> {
        tys.iter().map(|t| self.constant(*t, Self::zero_const(*t))).collect()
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

    fn jump_with(&mut self, to: BlockId, args: Vec<Value>) {
        self.terminate(Terminator::Jump(Target { block: to, args }));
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

    /// A new block with parameters of the given types.
    fn join_block(&mut self, tys: &[Type]) -> (BlockId, Vec<Value>) {
        let b = self.new_block();
        let ps = tys.iter().map(|t| self.add_param(b, *t)).collect();
        (b, ps)
    }

    fn seal(&mut self, b: BlockId) {
        while let Some(list) = self.incomplete.remove(&b) {
            for (var, param) in list {
                self.add_param_operands(&var, b, param);
            }
        }
        self.sealed[b.0 as usize] = true;
    }

    /// Seals `b` (all its predecessors are known) and continues there.
    fn enter(&mut self, b: BlockId) {
        self.seal(b);
        self.switch_to(b);
    }

    fn declare_ty(&mut self, var: &str, t: Type) {
        self.var_types.insert(var.to_string(), t);
        for (i, lt) in self.cx.leaves(t).unwrap_or_default().into_iter().enumerate() {
            self.leaf_types.insert(leaf_name(var, t, i), lt);
        }
    }

    fn declare(&mut self, var: &str, t: Type, span: Span) -> Result<()> {
        if self.cx.leaves(t).is_none() {
            return Err(unsupported(span, &format!("variables of type '{t}'")));
        }
        self.declare_ty(var, t);
        Ok(())
    }

    fn var_type(&self, var: &str) -> Option<Type> {
        self.var_types.get(var).or_else(|| self.cx.globals.get(var)).copied()
    }

    fn is_global(&self, var: &str) -> bool {
        self.cx.globals.contains_key(var) && !self.var_types.contains_key(var)
    }

    fn read_var(&mut self, var: &str) -> Vec<Value> {
        let t = self.var_type(var).expect("declared variable");
        let leaves = self.cx.leaves(t).unwrap();
        if self.is_global(var) {
            return leaves
                .iter()
                .enumerate()
                .map(|(i, lt)| self.emit(*lt, Op::LoadGlobal(leaf_name(var, t, i))))
                .collect();
        }
        (0..leaves.len()).map(|i| self.read_leaf(&leaf_name(var, t, i), self.cur)).collect()
    }

    fn write_var(&mut self, var: &str, vals: Vec<Value>) {
        let t = self.var_type(var).expect("declared variable");
        let global = self.is_global(var);
        for (i, v) in vals.into_iter().enumerate() {
            if global {
                self.emit_void(Op::StoreGlobal(leaf_name(var, t, i), v));
            } else {
                self.defs.insert((leaf_name(var, t, i), self.cur), v);
            }
        }
    }

    fn read_leaf(&mut self, var: &str, b: BlockId) -> Value {
        if let Some(v) = self.defs.get(&(var.to_string(), b)) {
            return *v;
        }
        let ty = self.leaf_types[var];
        let v = if !self.sealed[b.0 as usize] {
            let p = self.add_param(b, ty);
            self.incomplete.entry(b).or_default().push((var.to_string(), p));
            p
        } else if self.preds[b.0 as usize].len() == 1 {
            let pred = self.preds[b.0 as usize][0];
            self.read_leaf(var, pred)
        } else if b.0 == 0 || self.preds[b.0 as usize].is_empty() {
            // Unreachable code (or a read the front end proved never runs).
            let v = self.new_value();
            let op = Op::Const(Self::zero_const(ty));
            self.f.blocks[b.0 as usize].insts.insert(0, Inst { results: vec![(v, ty)], op });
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
            let v = self.read_leaf(var, p);
            for t in self.f.blocks[p.0 as usize].term.targets_mut() {
                if t.block == b {
                    t.args.push(v);
                }
            }
        }
    }

    // ---- places ---------------------------------------------------------

    fn place(&mut self, e: &Expr) -> Result<Place> {
        match &e.kind {
            ExprKind::Name(n) if self.var_type(n).is_some() => {
                Ok(Place { var: n.clone(), offset: 0, len: self.cx.count(e.ty) })
            }
            ExprKind::SelfRef => Ok(Place { var: "self".into(), offset: 0, len: self.cx.count(e.ty) }),
            ExprKind::Paren(x) | ExprKind::InOut(x) => self.place(x),
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Struct(_)) => {
                let Type::Struct(id) = base.ty else { unreachable!() };
                let p = self.place(base)?;
                let (idx, _) = self.cx.info(id).field(name).expect("checked field");
                let off = self.cx.field_offset(id, idx);
                Ok(Place { var: p.var, offset: p.offset + off, len: self.cx.count(e.ty) })
            }
            ExprKind::TupleField(base, i) => {
                let p = self.place(base)?;
                let off = self.cx.tuple_offset(base.ty, *i);
                Ok(Place { var: p.var, offset: p.offset + off, len: self.cx.count(e.ty) })
            }
            _ => Err(unsupported(e.span, "assignment to this kind of target")),
        }
    }

    fn read_place(&mut self, p: &Place) -> Vec<Value> {
        let all = self.read_var(&p.var);
        all[p.offset..p.offset + p.len].to_vec()
    }

    fn write_place(&mut self, p: &Place, vals: Vec<Value>) {
        if self.is_global(&p.var) {
            let t = self.var_type(&p.var).unwrap();
            for (i, v) in vals.into_iter().enumerate() {
                self.emit_void(Op::StoreGlobal(leaf_name(&p.var, t, p.offset + i), v));
            }
            return;
        }
        let mut all = self.read_var(&p.var);
        all.splice(p.offset..p.offset + p.len, vals);
        self.write_var(&p.var, all);
    }

    // ---- scopes and defer -----------------------------------------------

    fn push_scope(&mut self) {
        self.defers.push(Vec::new());
    }

    /// Closes a scope that ends normally, running its `defer` blocks.
    fn pop_scope(&mut self) -> Result<()> {
        let d = self.defers.pop().expect("open scope");
        if !self.done {
            for b in d.iter().rev() {
                self.run_defer(b)?;
            }
        }
        Ok(())
    }

    fn run_defer(&mut self, b: &'a crate::ast::Block) -> Result<()> {
        // A defer body cannot leave its block, so its own scope is enough.
        self.push_scope();
        self.stmts(&b.stmts)?;
        self.pop_scope()
    }

    /// Runs the `defer` blocks of every scope from the innermost down to
    /// `depth`, for a jump out of them.
    fn unwind(&mut self, depth: usize) -> Result<()> {
        let pending: Vec<&'a crate::ast::Block> =
            self.defers[depth..].iter().rev().flat_map(|s| s.iter().rev().copied()).collect();
        for b in pending {
            self.run_defer(b)?;
        }
        Ok(())
    }

    /// The values a function returns after its result.
    fn epilogue(&mut self, mut vals: Vec<Value>) -> Vec<Value> {
        if self.is_init || self.self_out {
            vals.extend(self.read_var("self"));
        }
        for p in self.inouts.clone() {
            vals.extend(self.read_var(&p));
        }
        vals
    }

    // ---- statements -----------------------------------------------------

    fn block(&mut self, b: &'a crate::ast::Block) -> Result<()> {
        self.push_scope();
        self.stmts(&b.stmts)?;
        self.pop_scope()
    }

    fn stmts(&mut self, stmts: &'a [Stmt]) -> Result<()> {
        for s in stmts {
            self.stmt(s)?;
        }
        Ok(())
    }

    fn stmt(&mut self, s: &'a Stmt) -> Result<()> {
        if self.done {
            self.dead_block();
        }
        match &s.kind {
            StmtKind::VarDecl { name, init, resolved, name_span, .. } => {
                if !self.cx.globals.contains_key(name) {
                    self.declare(name, *resolved, *name_span)?;
                }
                if let Some(init) = init {
                    let v = self.expr(init)?;
                    self.write_var(name, v);
                }
            }
            StmtKind::TupleDecl { names, init, types, .. } => {
                let v = self.expr(init)?;
                let mut at = 0;
                for (n, t) in names.iter().zip(types) {
                    let k = self.cx.count(*t);
                    if let Some((name, span)) = n {
                        if !self.cx.globals.contains_key(name) {
                            self.declare(name, *t, *span)?;
                        }
                        self.write_var(name, v[at..at + k].to_vec());
                    }
                    at += k;
                }
            }
            StmtKind::Assign { target, op, value } => {
                let v = match op {
                    AssignOp::Assign => self.expr(value)?,
                    AssignOp::Compound(bop) => {
                        let p = self.place(target)?;
                        let cur = self.read_place(&p);
                        let r = self.one(value)?;
                        if cur.len() != 1 {
                            return Err(unsupported(target.span, "compound assignment to this type"));
                        }
                        vec![self.emit(target.ty, Op::Binary(*bop, cur[0], r))]
                    }
                };
                let p = self.place(target)?;
                self.write_place(&p, v);
            }
            StmtKind::Expr(e) => {
                if let ExprKind::Call { target: CallTarget::Builtin(b), args, .. } = &e.kind
                    && b == "print"
                {
                    return self.print(args);
                }
                self.expr(e)?;
            }
            StmtKind::If { conds, then, els } => {
                let (t, f, j) = (self.new_block(), self.new_block(), self.new_block());
                self.conds(conds, t, f)?;
                self.seal(f);
                self.enter(t);
                self.block(then)?;
                self.jump(j);
                self.switch_to(f);
                if let Some(e) = els {
                    self.block(e)?;
                }
                self.jump(j);
                self.enter(j);
            }
            StmtKind::Guard { conds, els } => {
                let (ok, fail) = (self.new_block(), self.new_block());
                self.conds(conds, ok, fail)?;
                self.seal(ok);
                self.enter(fail);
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
                self.enter(body_b);
                let depth = self.defers.len();
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(head), breakable: true, depth });
                self.block(body)?;
                self.loops.pop();
                self.jump(head);
                self.seal(head);
                self.enter(exit);
            }
            StmtKind::RepeatWhile { body, cond } => {
                let label = self.pending_label.take();
                let (body_b, check, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(body_b);
                self.switch_to(body_b);
                let depth = self.defers.len();
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(check), breakable: true, depth });
                self.block(body)?;
                self.loops.pop();
                self.jump(check);
                self.enter(check);
                let c = self.one(cond)?;
                self.branch(c, body_b, exit);
                self.seal(body_b);
                self.enter(exit);
            }
            StmtKind::ForRange { var, lo, hi, inclusive, body, .. } => self.for_range(var, lo, hi, *inclusive, body)?,
            StmtKind::Return(v) => {
                let vals = match v {
                    Some(e) => self.expr(e)?,
                    None => vec![],
                };
                self.unwind(0)?;
                let vals = self.epilogue(vals);
                self.terminate(Terminator::Return(vals));
            }
            StmtKind::Break(label) | StmtKind::Continue(label) => {
                let is_break = matches!(s.kind, StmtKind::Break(_));
                let ctx = match label {
                    Some(l) => self.loops.iter().rev().find(|c| c.label.as_deref() == Some(l.as_str())),
                    None if is_break => self.loops.iter().rev().find(|c| c.breakable),
                    None => self.loops.iter().rev().find(|c| c.cont.is_some()),
                };
                let Some(ctx) = ctx else { return Err(unsupported(s.span, "this 'break'")) };
                let to = if is_break { ctx.brk } else { ctx.cont.expect("continue targets a loop") };
                let depth = ctx.depth;
                self.unwind(depth)?;
                self.jump(to);
            }
            StmtKind::Block(b) => self.block(b)?,
            StmtKind::Labeled { label, body } => {
                if matches!(
                    body.kind,
                    StmtKind::While { .. }
                        | StmtKind::RepeatWhile { .. }
                        | StmtKind::ForRange { .. }
                        | StmtKind::Switch { .. }
                ) {
                    self.pending_label = Some(label.clone());
                    self.stmt(body)?;
                } else {
                    let exit = self.new_block();
                    let depth = self.defers.len();
                    let ctx = LoopCtx { label: Some(label.clone()), brk: exit, cont: None, breakable: false, depth };
                    self.loops.push(ctx);
                    self.stmt(body)?;
                    self.loops.pop();
                    self.jump(exit);
                    self.enter(exit);
                }
            }
            StmtKind::Defer(b) => self.defers.last_mut().expect("open scope").push(b),
            StmtKind::Switch { subject, cases } => self.switch(subject, cases)?,
            StmtKind::ForEach { .. } => return Err(unsupported(s.span, "'for-in' over collections")),
            StmtKind::LocalFunc(f) => return Err(unsupported(f.name_span, "local functions")),
        }
        Ok(())
    }

    /// Branches to `yes` when every condition holds, else to `no`, binding
    /// `if let` names on the way.
    fn conds(&mut self, conds: &'a [Cond], yes: BlockId, no: BlockId) -> Result<()> {
        for c in conds {
            let next = self.new_block();
            match c {
                Cond::Expr(e) => {
                    let v = self.one(e)?;
                    self.branch(v, next, no);
                    self.enter(next);
                }
                Cond::Let { name, name_span, value, ty, .. } => {
                    let v = self.expr(value)?;
                    self.branch(v[0], next, no);
                    self.enter(next);
                    self.declare(name, *ty, *name_span)?;
                    self.write_var(name, v[1..].to_vec());
                }
            }
        }
        self.jump(yes);
        Ok(())
    }

    /// `for i in lo..<hi` / `lo...hi`: both bounds are evaluated once, and
    /// an empty closed range traps as in Swift.
    fn for_range(
        &mut self,
        var: &Option<String>,
        lo: &'a Expr,
        hi: &'a Expr,
        inclusive: bool,
        body: &'a crate::ast::Block,
    ) -> Result<()> {
        let label = self.pending_label.take();
        let t = lo.ty;
        let l = self.one(lo)?;
        let h = self.one(hi)?;
        let ok = self.emit(Type::Bool, Op::Binary(BinOp::Le, l, h));
        self.emit_void(Op::Check(ok, "Fatal error: Range requires lowerBound <= upperBound".into()));
        self.hidden += 1;
        let counter = format!("$i{}", self.hidden);
        self.declare_ty(&counter, t);
        self.write_var(&counter, vec![l]);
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
            let i = self.read_var(&counter)[0];
            let c = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, h));
            self.branch(c, body_b, exit);
        }
        self.switch_to(body_b);
        if let Some(v) = var {
            let i = self.read_var(&counter);
            self.declare_ty(v, t);
            self.write_var(v, i);
        }
        let depth = self.defers.len();
        self.loops.push(LoopCtx { label, brk: exit, cont: Some(next), breakable: true, depth });
        self.block(body)?;
        self.loops.pop();
        self.jump(next);
        // next: advance (a closed range stops after `hi`, without overflowing)
        self.enter(next);
        let i = self.read_var(&counter)[0];
        let one = self.emit(t, Op::Const(Const::Int(1)));
        if inclusive {
            let last = self.emit(Type::Bool, Op::Binary(BinOp::Eq, i, h));
            let step = self.new_block();
            self.branch(last, exit, step);
            self.enter(step);
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write_var(&counter, vec![n]);
            self.jump(body_b);
        } else {
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write_var(&counter, vec![n]);
            self.jump(head);
        }
        self.seal(head);
        self.seal(body_b);
        self.enter(exit);
        Ok(())
    }

    fn switch(&mut self, subject: &'a Expr, cases: &'a [SwitchCase]) -> Result<()> {
        let sv = self.expr(subject)?;
        let end = self.new_block();
        let depth = self.defers.len();
        let label = self.pending_label.take();
        for case in cases {
            let (body, next) = (self.new_block(), self.new_block());
            if case.patterns.is_empty() {
                self.jump(body);
            } else {
                // Any of the patterns: each failure tries the next one.
                for (i, p) in case.patterns.iter().enumerate() {
                    let fail = if i + 1 == case.patterns.len() { next } else { self.new_block() };
                    self.pattern(p, &sv, subject.ty, fail)?;
                    if case.patterns.len() == 1 {
                        self.bind_pattern(p, &sv)?;
                    }
                    self.jump(body);
                    if fail != next {
                        self.enter(fail);
                    }
                }
            }
            self.enter(body);
            if let Some(g) = &case.guard {
                let c = self.one(g)?;
                let ok = self.new_block();
                self.branch(c, ok, next);
                self.enter(ok);
            }
            self.seal(next);
            let ctx = LoopCtx { label: label.clone(), brk: end, cont: None, breakable: true, depth };
            self.loops.push(ctx);
            self.block(&case.body)?;
            self.loops.pop();
            self.jump(end);
            self.switch_to(next);
        }
        // The front end checked that the cases are exhaustive.
        self.terminate(Terminator::Unreachable);
        self.enter(end);
        Ok(())
    }

    /// Continues in a fresh block when `vals` (of type `t`) match `p`;
    /// branches to `fail` otherwise.
    fn pattern(&mut self, p: &'a Pattern, vals: &[Value], t: Type, fail: BlockId) -> Result<()> {
        let c = match &p.kind {
            PatternKind::Wildcard | PatternKind::Bind { .. } => return Ok(()),
            PatternKind::Expr(e) => {
                let v = self.expr(e)?;
                self.equal(t, vals, &v, p.span)?
            }
            PatternKind::Range { lo, hi, inclusive } => {
                let l = self.one(lo)?;
                let h = self.one(hi)?;
                let a = self.emit(Type::Bool, Op::Binary(BinOp::Ge, vals[0], l));
                let op = if *inclusive { BinOp::Le } else { BinOp::Lt };
                let b = self.emit(Type::Bool, Op::Binary(op, vals[0], h));
                self.emit(Type::Bool, Op::Binary(BinOp::And, a, b))
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let tag = self.int(*idx as i128);
                let c = self.emit(Type::Bool, Op::Binary(BinOp::Eq, vals[0], tag));
                let ok = self.new_block();
                self.branch(c, ok, fail);
                self.enter(ok);
                let mut at = self.cx.case_offset(*id, *idx);
                let payload = &self.cx.info(*id).cases[*idx].payload;
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let pt = payload[k].1;
                    let n = self.cx.count(pt);
                    self.pattern(sp, &vals[at..at + n], pt, fail)?;
                    at += n;
                }
                return Ok(());
            }
            PatternKind::EnumCase { resolved: None, .. } => return Err(unsupported(p.span, "this pattern")),
        };
        let ok = self.new_block();
        self.branch(c, ok, fail);
        self.enter(ok);
        Ok(())
    }

    fn bind_pattern(&mut self, p: &'a Pattern, vals: &[Value]) -> Result<()> {
        match &p.kind {
            PatternKind::Bind { name, ty, .. } => {
                self.declare(name, *ty, p.span)?;
                self.write_var(name, vals.to_vec());
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let mut at = self.cx.case_offset(*id, *idx);
                let payload = &self.cx.info(*id).cases[*idx].payload;
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let n = self.cx.count(payload[k].1);
                    self.bind_pattern(sp, &vals[at..at + n])?;
                    at += n;
                }
            }
            _ => {}
        }
        Ok(())
    }

    // ---- printing -------------------------------------------------------

    fn print(&mut self, args: &'a [Arg]) -> Result<()> {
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
        // Swift evaluates every argument (and builds interpolated strings)
        // before printing anything.
        let mut parts: Vec<PrintPart<'a>> = Vec::new();
        for (i, v) in values.into_iter().enumerate() {
            if i > 0 {
                parts.push((Some(sep.clone()), None));
            }
            self.flatten_print(v, &mut parts)?;
        }
        for (text, value) in parts {
            if let Some(t) = text {
                self.text(&t);
            }
            if let Some((e, v)) = value {
                self.print_leaves(e.ty, &v, false, e.span)?;
            }
        }
        self.text(&term);
        Ok(())
    }

    /// Evaluates the values a `print` argument shows, in order, looking
    /// through string interpolation.
    fn flatten_print(&mut self, e: &'a Expr, out: &mut Vec<PrintPart<'a>>) -> Result<()> {
        match &e.kind {
            ExprKind::Str(parts) => {
                for p in parts {
                    match p {
                        InterpPart::Lit(s) => out.push((Some(s.clone()), None)),
                        InterpPart::Expr(x) => self.flatten_print(x, out)?,
                    }
                }
            }
            ExprKind::Paren(inner) => self.flatten_print(inner, out)?,
            _ => {
                let v = self.expr(e)?;
                out.push((None, Some((e, v))));
            }
        }
        Ok(())
    }

    fn text(&mut self, s: &str) {
        self.emit_void(Op::PrintStr(s.to_string()));
    }

    /// Prints the members of an aggregate, `label: value` separated by
    /// commas; `vals` holds their leaves in order.
    fn print_members(&mut self, members: &[(Option<String>, Type)], vals: &[Value], span: Span) -> Result<()> {
        let mut at = 0;
        for (i, (label, t)) in members.iter().enumerate() {
            let mut prefix = if i == 0 { String::new() } else { ", ".into() };
            if let Some(l) = label {
                prefix.push_str(&format!("{l}: "));
            }
            if !prefix.is_empty() {
                self.text(&prefix);
            }
            let n = self.cx.count(*t);
            self.print_leaves(*t, &vals[at..at + n], true, span)?;
            at += n;
        }
        Ok(())
    }

    /// Prints a value the way Swift's `print` does; `nested` values inside
    /// aggregates show their type's module-qualified name.
    fn print_leaves(&mut self, t: Type, v: &[Value], nested: bool, span: Span) -> Result<()> {
        match t {
            _ if scalar(t) => self.emit_void(Op::Print(v[0])),
            Type::Struct(id) | Type::Enum(id) if self.cx.checked.descriptions.contains_key(&id) => {
                return Err(unsupported(span, "'CustomStringConvertible'"));
            }
            Type::Struct(id) => {
                let info = self.cx.info(id);
                let name = if nested {
                    crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, t)
                } else {
                    info.name.clone()
                };
                self.text(&format!("{name}("));
                let members: Vec<(Option<String>, Type)> =
                    info.fields.iter().map(|f| (Some(f.name.clone()), f.ty)).collect();
                self.print_members(&members, v, span)?;
                self.text(")");
            }
            Type::Tuple(_) => {
                self.text("(");
                self.print_members(&t.tuple_elems().unwrap(), v, span)?;
                self.text(")");
            }
            Type::Optional(_) => {
                let inner = t.optional_inner().unwrap();
                let (some, none, end) = (self.new_block(), self.new_block(), self.new_block());
                self.branch(v[0], some, none);
                self.enter(none);
                self.text("nil");
                self.jump(end);
                self.enter(some);
                self.text("Optional(");
                self.print_leaves(inner, &v[1..], true, span)?;
                self.text(")");
                self.jump(end);
                self.enter(end);
            }
            Type::Enum(id) => {
                if nested {
                    let q = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, t);
                    self.text(&format!("{q}."));
                }
                let cases = &self.cx.info(id).cases;
                let end = self.new_block();
                for (i, c) in cases.iter().enumerate() {
                    let (yes, no) = (self.new_block(), self.new_block());
                    let tag = self.int(i as i128);
                    let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, v[0], tag));
                    self.branch(is, yes, no);
                    self.enter(yes);
                    self.text(&c.name);
                    if !c.payload.is_empty() {
                        self.text("(");
                        let at = self.cx.case_offset(id, i);
                        let n: usize = c.payload.iter().map(|p| self.cx.count(p.1)).sum();
                        self.print_members(&c.payload, &v[at..at + n], span)?;
                        self.text(")");
                    }
                    self.jump(end);
                    self.enter(no);
                }
                self.terminate(Terminator::Unreachable);
                self.enter(end);
            }
            Type::Void => self.text("()"),
            _ => return Err(unsupported(span, &format!("printing values of type '{t}'"))),
        }
        Ok(())
    }

    // ---- expressions ----------------------------------------------------

    /// A scalar expression's value.
    fn one(&mut self, e: &'a Expr) -> Result<Value> {
        let v = self.expr(e)?;
        match v.as_slice() {
            [x] => Ok(*x),
            _ => Err(unsupported(e.span, &format!("values of type '{}' here", e.ty))),
        }
    }

    /// Evaluates `e` to the leaves of its type.
    fn expr(&mut self, e: &'a Expr) -> Result<Vec<Value>> {
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        Ok(match &e.kind {
            ExprKind::Int(v) if e.ty.is_float() => vec![self.constant(e.ty, Const::Float(*v as f64))],
            ExprKind::Int(v) => vec![self.constant(e.ty, Const::Int(*v))],
            ExprKind::Float(v) => vec![self.constant(e.ty, Const::Float(*v))],
            ExprKind::Bool(v) => vec![self.constant(e.ty, Const::Bool(*v))],
            ExprKind::Name(n) if self.var_type(n).is_some() => self.read_var(n),
            ExprKind::SelfRef => self.read_var("self"),
            ExprKind::Paren(inner) => self.expr(inner)?,
            ExprKind::Unary(op, x) => {
                let v = self.one(x)?;
                let op = match op {
                    UnOp::Neg => UnaryOp::Neg,
                    UnOp::Not => UnaryOp::Not,
                    UnOp::BitNot => UnaryOp::BitNot,
                };
                vec![self.emit(e.ty, Op::Unary(op, v))]
            }
            ExprKind::Binary(op @ (BinOp::And | BinOp::Or), l, r) => {
                // Short-circuit: the right side runs only when needed.
                let lv = self.one(l)?;
                let rhs = self.new_block();
                let (join, ps) = self.join_block(&[Type::Bool]);
                let short = Target { block: join, args: vec![lv] };
                let go = Target { block: rhs, args: vec![] };
                let term = if *op == BinOp::And {
                    Terminator::Branch(lv, go, short)
                } else {
                    Terminator::Branch(lv, short, go)
                };
                self.terminate(term);
                self.enter(rhs);
                let rv = self.one(r)?;
                self.jump_with(join, vec![rv]);
                self.enter(join);
                ps
            }
            ExprKind::Binary(op @ (BinOp::Eq | BinOp::Ne), l, r) if !scalar(l.ty) => {
                let lv = self.expr(l)?;
                let rv = self.expr(r)?;
                let nil = matches!(strip(l).kind, ExprKind::Nil) || matches!(strip(r).kind, ExprKind::Nil);
                let eq = if nil && l.ty.optional_inner().is_some() {
                    // Comparing with `nil` only looks at the flag.
                    self.emit(Type::Bool, Op::Binary(BinOp::Eq, lv[0], rv[0]))
                } else {
                    self.equal(l.ty, &lv, &rv, e.span)?
                };
                if *op == BinOp::Ne { vec![self.emit(Type::Bool, Op::Unary(UnaryOp::Not, eq))] } else { vec![eq] }
            }
            ExprKind::Binary(op, l, r) => {
                if matches!(op, BinOp::Identical | BinOp::NotIdentical) {
                    return Err(unsupported(e.span, "identity comparison"));
                }
                if !scalar(l.ty) || !scalar(r.ty) {
                    return Err(unsupported(e.span, &format!("operands of type '{}'", l.ty)));
                }
                let lv = self.one(l)?;
                let rv = self.one(r)?;
                vec![self.emit(e.ty, Op::Binary(*op, lv, rv))]
            }
            ExprKind::Ternary(c, a, b) => {
                let cv = self.one(c)?;
                let (ta, tb) = (self.new_block(), self.new_block());
                let (join, ps) = self.join_block(&tys);
                self.branch(cv, ta, tb);
                self.enter(ta);
                let av = self.expr(a)?;
                self.jump_with(join, av);
                self.enter(tb);
                let bv = self.expr(b)?;
                self.jump_with(join, bv);
                self.enter(join);
                ps
            }
            ExprKind::Call { .. } => self.call(e)?,
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Struct(_)) => {
                let Type::Struct(id) = base.ty else { unreachable!() };
                let b = self.expr(base)?;
                let (idx, _) = self.cx.info(id).field(name).expect("checked field");
                let off = self.cx.field_offset(id, idx);
                b[off..off + tys.len()].to_vec()
            }
            ExprKind::TupleField(base, i) => {
                let b = self.expr(base)?;
                let off = self.cx.tuple_offset(base.ty, *i);
                b[off..off + tys.len()].to_vec()
            }
            ExprKind::Tuple(elems) => {
                let mut out = Vec::new();
                for (_, x) in elems {
                    out.extend(self.expr(x)?);
                }
                out
            }
            ExprKind::EnumLit(id, idx) => self.enum_value(*id, *idx, vec![]),
            ExprKind::Nil => {
                let mut out = vec![self.boolean(false)];
                out.extend(self.zeros(&tys[1..]));
                out
            }
            ExprKind::InjectOptional(x) => {
                let mut out = vec![self.boolean(true)];
                out.extend(self.expr(x)?);
                out
            }
            ExprKind::ForceUnwrap(x) => {
                let v = self.expr(x)?;
                self.emit_void(Op::Check(v[0], NIL_MSG.into()));
                v[1..].to_vec()
            }
            ExprKind::Coalesce(l, r) => {
                let lv = self.expr(l)?;
                let (some, none) = (self.new_block(), self.new_block());
                let (join, ps) = self.join_block(&tys);
                self.branch(lv[0], some, none);
                self.enter(some);
                let take = if e.ty == l.ty { lv.clone() } else { lv[1..].to_vec() };
                self.jump_with(join, take);
                self.enter(none);
                let rv = self.expr(r)?;
                self.jump_with(join, rv);
                self.enter(join);
                ps
            }
            ExprKind::OptionalEval(inner) => {
                let (exit, ps) = self.join_block(&tys);
                self.chains.push((exit, tys.clone()));
                let v = self.expr(inner)?;
                self.chains.pop();
                let res = if e.ty == Type::Void || inner.ty == e.ty {
                    v
                } else {
                    let mut r = vec![self.boolean(true)];
                    r.extend(v);
                    r
                };
                self.jump_with(exit, res);
                self.enter(exit);
                ps
            }
            ExprKind::BindOptional(x) => {
                let v = self.expr(x)?;
                let (exit, exit_tys) = self.chains.last().cloned().expect("optional chain");
                let (ok, nil) = (self.new_block(), self.new_block());
                self.branch(v[0], ok, nil);
                self.enter(nil);
                let z = self.zeros(&exit_tys);
                self.jump_with(exit, z);
                self.enter(ok);
                v[1..].to_vec()
            }
            ExprKind::RawValue(x) => {
                let Type::Enum(id) = x.ty else { unreachable!() };
                if !e.ty.is_integer() {
                    return Err(unsupported(e.span, &format!("raw values of type '{}'", e.ty)));
                }
                let v = self.expr(x)?;
                let (join, ps) = self.join_block(&[e.ty]);
                for (i, c) in self.cx.info(id).cases.iter().enumerate() {
                    let Some(crate::sema::RawValue::Int(raw)) = c.raw else { unreachable!() };
                    let tag = self.int(i as i128);
                    let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, v[0], tag));
                    let (yes, no) = (self.new_block(), self.new_block());
                    self.branch(is, yes, no);
                    self.enter(yes);
                    let r = self.constant(e.ty, Const::Int(raw as i128));
                    self.jump_with(join, vec![r]);
                    self.enter(no);
                }
                self.terminate(Terminator::Unreachable);
                self.enter(join);
                ps
            }
            _ => return Err(unsupported(e.span, "this expression")),
        })
    }

    /// The leaves of case `idx` of enum `id` with the given payload.
    fn enum_value(&mut self, id: StructId, idx: usize, payload: Vec<Value>) -> Vec<Value> {
        let all = self.cx.leaves(Type::Enum(id)).unwrap();
        let start = self.cx.case_offset(id, idx);
        let mut out = vec![self.int(idx as i128)];
        out.extend(self.zeros(&all[1..start]));
        let after = start + payload.len();
        out.extend(payload);
        out.extend(self.zeros(&all[after..]));
        out
    }

    /// `a == b` for values of type `t`.
    fn equal(&mut self, t: Type, a: &[Value], b: &[Value], span: Span) -> Result<Value> {
        if scalar(t) {
            return Ok(self.emit(Type::Bool, Op::Binary(BinOp::Eq, a[0], b[0])));
        }
        if let Type::Struct(id) | Type::Enum(id) = t
            && let Some((Some(sym), _)) = self.cx.checked.operators.get(&id)
        {
            let mut args = a.to_vec();
            args.extend_from_slice(b);
            return Ok(self.emit_call(sym, args, &[Type::Bool])[0]);
        }
        match t {
            Type::Enum(_) => Ok(self.emit(Type::Bool, Op::Binary(BinOp::Eq, a[0], b[0]))),
            Type::Tuple(_) | Type::Optional(_) => {
                // Component by component, stopping at the first difference;
                // for optionals, payloads only matter when both have one.
                let (join, ps) = self.join_block(&[Type::Bool]);
                let parts: Vec<Type> = match t {
                    Type::Tuple(_) => t.tuple_elems().unwrap().into_iter().map(|e| e.1).collect(),
                    _ => vec![Type::Bool, t.optional_inner().unwrap()],
                };
                let mut at = 0;
                for (i, pt) in parts.iter().enumerate() {
                    let n = self.cx.count(*pt);
                    let eq = self.equal(*pt, &a[at..at + n], &b[at..at + n], span)?;
                    let next = self.new_block();
                    let f = self.boolean(false);
                    self.terminate(Terminator::Branch(
                        eq,
                        Target { block: next, args: vec![] },
                        Target { block: join, args: vec![f] },
                    ));
                    self.enter(next);
                    if i == 0 && matches!(t, Type::Optional(_)) {
                        // Both nil: equal.
                        let more = self.new_block();
                        let tr = self.boolean(true);
                        self.terminate(Terminator::Branch(
                            a[0],
                            Target { block: more, args: vec![] },
                            Target { block: join, args: vec![tr] },
                        ));
                        self.enter(more);
                    }
                    at += n;
                }
                let tr = self.boolean(true);
                self.jump_with(join, vec![tr]);
                self.enter(join);
                Ok(ps[0])
            }
            _ => Err(unsupported(span, &format!("comparing values of type '{t}'"))),
        }
    }

    /// Arguments of a user function call: the leaves of each, and the
    /// places of `inout` arguments to write back.
    fn user_args(&mut self, args: &'a [Arg]) -> Result<(Vec<Value>, Vec<Place>)> {
        let mut vals = Vec::new();
        let mut places = Vec::new();
        for a in args {
            if let ExprKind::InOut(x) = &a.value.kind {
                let p = self.place(x)?;
                vals.extend(self.read_place(&p));
                places.push(p);
            } else {
                vals.extend(self.expr(&a.value)?);
            }
        }
        Ok((vals, places))
    }

    /// Calls `sym` and writes back `self` and `inout` arguments; returns
    /// the call's result leaves.
    fn call_user(
        &mut self,
        sym: &str,
        args: Vec<Value>,
        recv: Option<&Place>,
        places: Vec<Place>,
        span: Span,
    ) -> Result<Vec<Value>> {
        let sig = &self.cx.checked.funcs[sym];
        let (_, rets) = self.cx.shape(sig, span)?;
        let res = self.emit_call(sym, args, &rets);
        let n = self.cx.count(sig.ret);
        let mut at = n;
        if let Some(p) = recv {
            self.write_place(p, res[at..at + p.len].to_vec());
            at += p.len;
        }
        for p in places {
            self.write_place(&p, res[at..at + p.len].to_vec());
            at += p.len;
        }
        Ok(res[..n].to_vec())
    }

    fn call(&mut self, e: &'a Expr) -> Result<Vec<Value>> {
        let ExprKind::Call { target, args, callee } = &e.kind else { unreachable!() };
        match target {
            CallTarget::Func(sym) => {
                let (vals, places) = self.user_args(args)?;
                self.call_user(sym, vals, None, places, e.span)
            }
            CallTarget::Method { symbol, mutating } => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                if *mutating {
                    // Arguments first, then the in-place access to the receiver.
                    let (args, places) = self.user_args(args)?;
                    let p = self.place(recv)?;
                    let mut vals = self.read_place(&p);
                    vals.extend(args);
                    self.call_user(symbol, vals, Some(&p), places, e.span)
                } else {
                    let mut vals = self.expr(recv)?;
                    let (args, places) = self.user_args(args)?;
                    vals.extend(args);
                    self.call_user(symbol, vals, None, places, e.span)
                }
            }
            CallTarget::Init(id, mapping) => {
                let mut vals = Vec::new();
                for a in args {
                    vals.push(self.expr(&a.value)?);
                }
                let defaults = self.cx.defaults.get(id).cloned().unwrap_or_default();
                let mut out = Vec::new();
                for (i, m) in mapping.iter().enumerate() {
                    match m {
                        Some(a) => out.extend(vals[*a].clone()),
                        None => {
                            let d = defaults[i].expect("field default");
                            out.extend(self.expr(d)?);
                        }
                    }
                }
                Ok(out)
            }
            CallTarget::EnumCase(id, idx) => {
                let mut payload = Vec::new();
                for a in args {
                    payload.extend(self.expr(&a.value)?);
                }
                Ok(self.enum_value(*id, *idx, payload))
            }
            CallTarget::RawInit(id) => self.raw_init(e, *id, &args[0].value),
            CallTarget::Builtin(name) => self.builtin(e, name, args).map(|v| v.into_iter().collect()),
            _ => Err(unsupported(e.span, "this kind of call")),
        }
    }

    /// `E(rawValue: x)` for an enum with integer raw values.
    fn raw_init(&mut self, e: &Expr, id: StructId, arg: &'a Expr) -> Result<Vec<Value>> {
        let rt = arg.ty;
        if !rt.is_integer() {
            return Err(unsupported(e.span, &format!("raw values of type '{rt}'")));
        }
        let raw = self.one(arg)?;
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        let (join, ps) = self.join_block(&tys);
        for (i, c) in self.cx.info(id).cases.iter().enumerate() {
            let Some(crate::sema::RawValue::Int(r)) = c.raw else { unreachable!() };
            let rv = self.constant(rt, Const::Int(r as i128));
            let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, raw, rv));
            let (yes, no) = (self.new_block(), self.new_block());
            self.branch(is, yes, no);
            self.enter(yes);
            let mut v = vec![self.boolean(true)];
            v.extend(self.enum_value(id, i, vec![]));
            self.jump_with(join, v);
            self.enter(no);
        }
        let mut z = vec![self.boolean(false)];
        z.extend(self.zeros(&tys[1..]));
        self.jump_with(join, z);
        self.enter(join);
        Ok(ps)
    }

    fn builtin(&mut self, e: &'a Expr, name: &str, args: &'a [Arg]) -> Result<Option<Value>> {
        let ty = e.ty;
        let message = |i: usize| -> Result<String> {
            match args.get(i) {
                Some(a) => literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed messages")),
                None => Ok(String::new()),
            }
        };
        match name {
            "precondition" => {
                let c = self.one(&args[0].value)?;
                let msg = message(1)?;
                let msg = if msg.is_empty() {
                    "Precondition failed".to_string()
                } else {
                    format!("Precondition failed: {msg}")
                };
                self.emit_void(Op::Check(c, msg));
                return Ok(None);
            }
            "fatalError" => {
                let msg = message(0)?;
                self.terminate(Terminator::Trap(format!("Fatal error: {msg}")));
                return Ok(None);
            }
            _ => {}
        }
        if let Some(intrinsic) = self.intrinsic(e, name, args)? {
            return Ok(intrinsic);
        }
        let conv = Type::numeric_by_name(name).is_some();
        let mut vals = Vec::new();
        for a in args {
            if a.label.is_some() && !conv {
                return Err(unsupported(a.value.span, "this argument"));
            }
            if !scalar(a.value.ty) {
                return Err(unsupported(a.value.span, &format!("'{name}' of this argument")));
            }
            vals.push(self.one(&a.value)?);
        }
        if conv {
            return match args[0].label.as_deref() {
                None => Ok(Some(self.emit(ty, Op::Convert(vals[0])))),
                Some("truncatingIfNeeded") => Ok(Some(self.emit(ty, Op::Truncate(vals[0])))),
                Some(l) => Err(unsupported(e.span, &format!("'{name}({l}:)'"))),
            };
        }
        match name {
            "abs" => {
                let x = vals[0];
                let zero = if ty.is_float() { Const::Float(0.0) } else { Const::Int(0) };
                let z = self.emit(ty, Op::Const(zero));
                if ty.is_float() {
                    // `abs(-0.0)` is `0.0`: clear the sign either way.
                    let n = self.emit(ty, Op::Unary(UnaryOp::Neg, x));
                    let pos = self.emit(Type::Bool, Op::Binary(BinOp::Gt, x, z));
                    return Ok(Some(self.select(pos, x, n, ty)));
                }
                let neg = self.emit(Type::Bool, Op::Binary(BinOp::Lt, x, z));
                let tn = self.new_block();
                let (join, ps) = self.join_block(&[ty]);
                self.terminate(Terminator::Branch(
                    neg,
                    Target { block: tn, args: vec![] },
                    Target { block: join, args: vec![x] },
                ));
                self.enter(tn);
                let n = self.emit(ty, Op::Unary(UnaryOp::Neg, x));
                self.jump_with(join, vec![n]);
                self.enter(join);
                Ok(Some(ps[0]))
            }
            "min" | "max" if vals.len() == 2 => {
                let (a, b) = (vals[0], vals[1]);
                let op = if name == "min" { BinOp::Lt } else { BinOp::Gt };
                let c = self.emit(Type::Bool, Op::Binary(op, b, a));
                Ok(Some(self.select(c, b, a, ty)))
            }
            _ => Err(unsupported(e.span, &format!("'{name}'"))),
        }
    }

    /// The runtime library's memory intrinsics.
    fn intrinsic(&mut self, e: &'a Expr, name: &str, args: &'a [Arg]) -> Result<Option<Option<Value>>> {
        if !name.starts_with("_ts") {
            return Ok(None);
        }
        let mut vals = Vec::new();
        for a in args {
            vals.push(self.one(&a.value)?);
        }
        Ok(Some(match name {
            "_tsLoad8" | "_tsLoad32" | "_tsLoad64" => Some(self.emit(e.ty, Op::Load(vals[0]))),
            "_tsStore8" | "_tsStore32" | "_tsStore64" => {
                self.emit_void(Op::Store(vals[0], vals[1]));
                None
            }
            "_tsWrite" => {
                self.emit_void(Op::WriteMem(vals[0], vals[1]));
                None
            }
            "_tsDoubleBits" | "_tsFloatBits" => Some(self.emit(e.ty, Op::Bitcast(vals[0]))),
            _ => return Ok(None),
        }))
    }

    /// `c ? a : b` for values already computed, through a join block.
    fn select(&mut self, c: Value, a: Value, b: Value, ty: Type) -> Value {
        let (join, ps) = self.join_block(&[ty]);
        self.terminate(Terminator::Branch(
            c,
            Target { block: join, args: vec![a] },
            Target { block: join, args: vec![b] },
        ));
        self.enter(join);
        ps[0]
    }
}

/// `e` without parentheses.
fn strip(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::Paren(x) => strip(x),
        _ => e,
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
