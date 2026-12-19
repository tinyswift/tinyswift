//! Arrays: copy-on-write, reference-counted buffers in linear memory.
//!
//! An `[T]` value is a reference to an object holding the reference count,
//! the array's kind (for `$release`), its count and capacity, then the
//! elements, each the leaves of `T` in 8-byte slots. The empty array is
//! the null reference until something is appended. A mutation first makes
//! the buffer unique (`$arr_reserve`), copying it when it is shared, so
//! arrays keep Swift's value semantics.

use super::*;

const COUNT: u32 = 16;
const CAP: u32 = 24;
const ITEMS: u32 = 32;

const INDEX_MSG: &str = "Fatal error: Index out of range";

impl Ctx<'_> {
    /// The object kind of `[elem]` arrays (registering it).
    fn array_kind(&self, elem: Type) -> u32 {
        let mut all = self.arrays.borrow_mut();
        let i = match all.iter().position(|t| *t == elem) {
            Some(i) => i,
            None => {
                all.push(elem);
                all.len() - 1
            }
        };
        self.checked.structs.len() as u32 + i as u32
    }

    /// The size of one element in bytes.
    fn stride(&self, elem: Type) -> i128 {
        8 * self.count(elem) as i128
    }
}

fn alloc_name(kind: u32) -> String {
    format!("$arr_alloc{kind}")
}

fn reserve_name(kind: u32) -> String {
    format!("$arr_reserve{kind}")
}

/// The helper functions of every array kind the program uses: allocation,
/// making a buffer unique with room for more elements, and destruction.
pub(super) fn functions(cx: &Ctx) -> Vec<Function> {
    let elems = cx.arrays.borrow().clone();
    let mut out = Vec::new();
    for elem in elems {
        let kind = cx.array_kind(elem);
        let at = Type::array(elem);
        let leaves = cx.leaves(elem).unwrap_or_default();

        // $arr_alloc(capacity) -> [T]: an empty buffer.
        let mut b = FnBuilder::new(cx, alloc_name(kind), vec![Type::Int], vec![at]);
        let cap = b.f.blocks[0].params[0].0;
        let stride = b.int(cx.stride(elem));
        let items = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, stride));
        let header = b.int(ITEMS as i128);
        let size = b.emit(Type::Int, Op::Binary(BinOp::WAdd, items, header));
        let p = b.emit_call(ALLOC, vec![size], &[at])[0];
        let one = b.int(1);
        b.emit_void(Op::Store(p, one, 0));
        let k = b.int(kind as i128);
        b.emit_void(Op::Store(p, k, 8));
        let zero = b.int(0);
        b.emit_void(Op::Store(p, zero, COUNT));
        b.emit_void(Op::Store(p, cap, CAP));
        b.terminate(Terminator::Return(vec![p]));
        out.push(b.finish());

        // $arr_reserve(array, need) -> [T]: the same buffer when it is
        // unique and has room for `need` elements, else a copy that has.
        let mut b = FnBuilder::new(cx, reserve_name(kind), vec![at, Type::Int], vec![at]);
        let (p, need) = (b.f.blocks[0].params[0].0, b.f.blocks[0].params[1].0);
        let zero = b.int(0);
        let null = b.emit(Type::Bool, Op::Binary(BinOp::Eq, p, zero));
        let (check, grow) = (b.new_block(), b.new_block());
        b.branch(null, grow, check);
        b.enter(check);
        let rc = b.emit(Type::Int, Op::Load(p, 0));
        let cap = b.emit(Type::Int, Op::Load(p, CAP));
        let one = b.int(1);
        let unique = b.emit(Type::Bool, Op::Binary(BinOp::Eq, rc, one));
        let room = b.emit(Type::Bool, Op::Binary(BinOp::Ge, cap, need));
        let ok = b.emit(Type::Bool, Op::Binary(BinOp::And, unique, room));
        let keep = b.new_block();
        b.branch(ok, keep, grow);
        b.enter(keep);
        b.terminate(Terminator::Return(vec![p]));
        b.enter(grow);
        let n = b.array_count(p);
        let cap = b.load_or_zero(p, CAP);
        let two = b.int(2);
        let doubled = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, two));
        let four = b.int(4);
        let c = b.max_int(doubled, four);
        let c = b.max_int(c, need);
        let q = b.emit_call(&alloc_name(kind), vec![c], &[at])[0];
        b.for_index(n, |b, i| {
            let from = b.element_addr(p, i, elem);
            let to = b.element_addr(q, i, elem);
            for (j, t) in leaves.iter().enumerate() {
                let off = ITEMS + 8 * j as u32;
                let v = b.emit(*t, Op::Load(from, off));
                b.retain(&[v]);
                b.emit_void(Op::Store(to, v, off));
            }
            Ok(())
        })
        .expect("copying cannot fail");
        b.emit_void(Op::Store(q, n, COUNT));
        b.release(&[p]);
        b.terminate(Terminator::Return(vec![q]));
        out.push(b.finish());

        // $destroy: releases the elements and frees the buffer.
        let mut b = FnBuilder::new(cx, destroy_name(kind), vec![at], vec![]);
        let p = b.f.blocks[0].params[0].0;
        if leaves.iter().any(|t| is_ref(*t)) {
            let n = b.emit(Type::Int, Op::Load(p, COUNT));
            b.for_index(n, |b, i| {
                let a = b.element_addr(p, i, elem);
                for (j, t) in leaves.iter().enumerate() {
                    if is_ref(*t) {
                        let v = b.emit(*t, Op::Load(a, ITEMS + 8 * j as u32));
                        b.release(&[v]);
                    }
                }
                Ok(())
            })
            .expect("releasing cannot fail");
        }
        let cap = b.emit(Type::Int, Op::Load(p, CAP));
        let stride = b.int(cx.stride(elem));
        let items = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, stride));
        let header = b.int(ITEMS as i128);
        let size = b.emit(Type::Int, Op::Binary(BinOp::WAdd, items, header));
        b.emit_call(FREE, vec![p, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    out
}

impl<'a> FnBuilder<'a> {
    /// A header field of an array, or 0 for the empty (null) array.
    fn load_or_zero(&mut self, p: Value, off: u32) -> Value {
        // Reading the first page through a null reference is harmless; the
        // value is then discarded.
        let v = self.emit(Type::Int, Op::Load(p, off));
        let zero = self.int(0);
        let null = self.emit(Type::Bool, Op::Binary(BinOp::Eq, p, zero));
        self.select(null, zero, v, Type::Int)
    }

    fn array_count(&mut self, p: Value) -> Value {
        self.load_or_zero(p, COUNT)
    }

    fn max_int(&mut self, a: Value, b: Value) -> Value {
        let gt = self.emit(Type::Bool, Op::Binary(BinOp::Gt, a, b));
        self.select(gt, a, b, Type::Int)
    }

    /// The address of element `i`, minus the header (`ITEMS`), which loads
    /// and stores add as their offset.
    fn element_addr(&mut self, p: Value, i: Value, elem: Type) -> Value {
        let stride = self.int(self.cx.stride(elem));
        let off = self.emit(Type::Int, Op::Binary(BinOp::WMul, i, stride));
        self.emit(Type::Int, Op::Binary(BinOp::WAdd, p, off))
    }

    fn check_index(&mut self, i: Value, n: Value) {
        let zero = self.int(0);
        let lo = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        let hi = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
        let ok = self.emit(Type::Bool, Op::Binary(BinOp::And, lo, hi));
        self.emit_void(Op::Check(ok, INDEX_MSG.into()));
    }

    /// Element `i`'s leaves, not retained.
    fn load_element(&mut self, p: Value, i: Value, elem: Type) -> Vec<Value> {
        let a = self.element_addr(p, i, elem);
        let tys = self.cx.leaves(elem).unwrap_or_default();
        tys.iter().enumerate().map(|(j, t)| self.emit(*t, Op::Load(a, ITEMS + 8 * j as u32))).collect()
    }

    fn store_element(&mut self, p: Value, i: Value, elem: Type, vals: &[Value]) {
        let a = self.element_addr(p, i, elem);
        for (j, v) in vals.iter().enumerate() {
            self.emit_void(Op::Store(a, *v, ITEMS + 8 * j as u32));
        }
    }

    /// Runs `body` for `i` in `0..<n`.
    fn for_index(&mut self, n: Value, mut body: impl FnMut(&mut Self, Value) -> Result<()>) -> Result<()> {
        self.hidden += 1;
        let var = format!("$k{}", self.hidden);
        self.declare_ty(&var, Type::Int);
        let zero = self.int(0);
        self.write_var(&var, vec![zero]);
        let (head, body_b, exit) = (self.new_block(), self.new_block(), self.new_block());
        self.jump(head);
        self.switch_to(head);
        let i = self.read_var(&var)[0];
        let more = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
        self.branch(more, body_b, exit);
        self.enter(body_b);
        body(self, i)?;
        let one = self.int(1);
        let next = self.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one));
        self.write_var(&var, vec![next]);
        self.jump(head);
        self.seal(head);
        self.enter(exit);
        Ok(())
    }

    /// `[a, b, c]`.
    pub(super) fn array_literal(&mut self, t: Type, elems: &'a [Expr]) -> Result<Vec<Value>> {
        if elems.is_empty() {
            return Ok(vec![self.constant(t, Const::Int(0))]);
        }
        let elem = t.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        let mut vals = Vec::new();
        for e in elems {
            vals.push(self.expr(e)?);
        }
        let n = self.int(elems.len() as i128);
        let p = self.emit_call(&alloc_name(kind), vec![n], &[t])[0];
        for (i, v) in vals.iter().enumerate() {
            let i = self.int(i as i128);
            self.store_element(p, i, elem, v);
        }
        self.emit_void(Op::Store(p, n, COUNT));
        Ok(vec![p])
    }

    /// `a[i]` as a value.
    pub(super) fn subscript(&mut self, base: &'a Expr, index: &'a Expr) -> Result<Vec<Value>> {
        let elem = base.ty.array_elem().unwrap();
        let p = self.one(base)?;
        let i = self.one(index)?;
        let n = self.array_count(p);
        self.check_index(i, n);
        let v = self.load_element(p, i, elem);
        self.retain(&v);
        self.release(&[p]);
        Ok(v)
    }

    /// `a[i]` as storage: the array is made unique first.
    pub(super) fn element_place(&mut self, base: &'a Expr, index: &'a Expr, tys: Vec<Type>) -> Result<Place> {
        let elem = base.ty.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        let pb = self.place(base)?;
        let i = self.one(index)?;
        let p = self.read_place(&pb)[0];
        let n = self.array_count(p);
        self.check_index(i, n);
        let zero = self.int(0);
        let p = self.emit_call(&reserve_name(kind), vec![p, zero], &[base.ty])[0];
        self.write_place(&pb, vec![p]);
        let addr = self.element_addr(p, i, elem);
        let keep = match pb.root {
            Root::Mem { keep, .. } => keep,
            Root::Var(_) => None,
        };
        Ok(Place { root: Root::Mem { addr, header: ITEMS, keep }, offset: 0, tys })
    }

    /// `count`, `isEmpty`, `first` and `last`.
    pub(super) fn array_member(&mut self, e: &Expr, base: &'a Expr, name: &str) -> Result<Vec<Value>> {
        let elem = base.ty.array_elem().unwrap();
        let p = self.one(base)?;
        let n = self.array_count(p);
        let out = match name {
            "count" => vec![n],
            "isEmpty" => {
                let zero = self.int(0);
                vec![self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero))]
            }
            "first" | "last" => {
                let tys = self.cx.leaves_at(e.ty, e.span)?;
                let (some, none) = (self.new_block(), self.new_block());
                let (join, ps) = self.join_block(&tys);
                let zero = self.int(0);
                let has = self.emit(Type::Bool, Op::Binary(BinOp::Gt, n, zero));
                self.branch(has, some, none);
                self.enter(some);
                let i = if name == "first" {
                    self.int(0)
                } else {
                    let one = self.int(1);
                    self.emit(Type::Int, Op::Binary(BinOp::WSub, n, one))
                };
                let mut v = vec![self.boolean(true)];
                v.extend(self.load_element(p, i, elem));
                self.retain(&v);
                self.jump_with(join, v);
                self.enter(none);
                let z = self.zeros(&tys);
                self.jump_with(join, z);
                self.enter(join);
                ps
            }
            _ => return Err(unsupported(e.span, &format!("the array member '{name}'"))),
        };
        self.release(&[p]);
        Ok(out)
    }

    /// Built-in array initializers and methods.
    pub(super) fn array_call(
        &mut self,
        e: &'a Expr,
        name: &str,
        callee: &'a Callee,
        args: &'a [Arg],
    ) -> Result<Vec<Value>> {
        let Callee::Method(recv, _, _) = callee else {
            return match name {
                "Array.empty" => Ok(vec![self.constant(e.ty, Const::Int(0))]),
                "Array.repeating" => {
                    let elem = e.ty.array_elem().unwrap();
                    let kind = self.cx.array_kind(elem);
                    let x = self.expr(&args[0].value)?;
                    let n = self.one(&args[1].value)?;
                    let zero = self.int(0);
                    let ok = self.emit(Type::Bool, Op::Binary(BinOp::Ge, n, zero));
                    self.emit_void(Op::Check(ok, "Fatal error: Can't construct Array with count < 0".into()));
                    let p = self.emit_call(&alloc_name(kind), vec![n], &[e.ty])[0];
                    self.for_index(n, |b, i| {
                        b.retain(&x);
                        b.store_element(p, i, elem, &x);
                        Ok(())
                    })?;
                    self.emit_void(Op::Store(p, n, COUNT));
                    self.release(&x);
                    Ok(vec![p])
                }
                _ => Err(unsupported(e.span, &format!("'{}'", name.trim_start_matches("Array.")))),
            };
        };
        let elem = recv.ty.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        match name {
            "Array.append" => {
                let x = self.expr(&args[0].value)?;
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let n = self.array_count(p);
                let one = self.int(1);
                let need = self.emit(Type::Int, Op::Binary(BinOp::WAdd, n, one));
                let p = self.emit_call(&reserve_name(kind), vec![p, need], &[recv.ty])[0];
                self.store_element(p, n, elem, &x);
                self.emit_void(Op::Store(p, need, COUNT));
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                Ok(vec![])
            }
            "Array.removeLast" | "Array.popLast" => {
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let n = self.array_count(p);
                let zero = self.int(0);
                let has = self.emit(Type::Bool, Op::Binary(BinOp::Gt, n, zero));
                let tys = self.cx.leaves_at(e.ty, e.span)?;
                let (join, ps) = self.join_block(&tys);
                if name == "Array.removeLast" {
                    let msg = "Fatal error: Can't remove last element from an empty collection";
                    self.emit_void(Op::Check(has, msg.into()));
                } else {
                    let (some, none) = (self.new_block(), self.new_block());
                    self.branch(has, some, none);
                    self.enter(none);
                    let z = self.zeros(&tys);
                    self.jump_with(join, z);
                    self.enter(some);
                }
                let p = self.emit_call(&reserve_name(kind), vec![p, zero], &[recv.ty])[0];
                let one = self.int(1);
                let last = self.emit(Type::Int, Op::Binary(BinOp::WSub, n, one));
                // The element moves out of the buffer.
                let mut v = self.load_element(p, last, elem);
                self.emit_void(Op::Store(p, last, COUNT));
                self.write_place(&pl, vec![p]);
                if name == "Array.popLast" {
                    v.insert(0, self.boolean(true));
                }
                self.jump_with(join, v);
                self.enter(join);
                self.end_place(&pl);
                Ok(ps)
            }
            "Array.removeAll" => {
                let pl = self.place(recv)?;
                let empty = self.constant(recv.ty, Const::Int(0));
                self.assign(&pl, vec![empty]);
                self.end_place(&pl);
                Ok(vec![])
            }
            _ => Err(unsupported(e.span, &format!("'{}'", name.trim_start_matches("Array.")))),
        }
    }

    /// `for x in array`: the loop holds the array; each iteration owns a
    /// copy of its element.
    pub(super) fn for_each(
        &mut self,
        vars: &'a [Option<(String, Span)>],
        tuple: bool,
        seq: &'a Expr,
        body: &'a crate::ast::Block,
        elem: Type,
    ) -> Result<()> {
        let label = self.pending_label.take();
        let a = self.expr(seq)?;
        self.push_scope();
        self.hidden += 1;
        let held = format!("$a{}", self.hidden);
        self.declare_ty(&held, seq.ty);
        self.write_var(&held, a.clone());
        self.own(&held);
        let p = a[0];
        let n = self.array_count(p);
        let counter = format!("$i{}", self.hidden);
        self.declare_ty(&counter, Type::Int);
        let zero = self.int(0);
        self.write_var(&counter, vec![zero]);
        let depth = self.defers.len();
        let (head, body_b, next, exit) = (self.new_block(), self.new_block(), self.new_block(), self.new_block());
        self.jump(head);
        self.switch_to(head);
        let i = self.read_var(&counter)[0];
        let more = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
        self.branch(more, body_b, exit);
        self.enter(body_b);
        self.push_scope();
        let v = self.load_element(p, i, elem);
        let parts: Vec<Type> =
            if tuple { elem.tuple_elems().unwrap().into_iter().map(|e| e.1).collect() } else { vec![elem] };
        let mut at = 0;
        for (var, t) in vars.iter().zip(parts) {
            let k = self.cx.count(t);
            if let Some((name, span)) = var {
                self.declare(name, t, *span)?;
                let part = v[at..at + k].to_vec();
                self.retain(&part);
                self.write_var(name, part);
                self.own(name);
            }
            at += k;
        }
        self.loops.push(LoopCtx { label, brk: exit, cont: Some(next), breakable: true, depth });
        self.block(body)?;
        self.loops.pop();
        self.pop_scope()?;
        self.jump(next);
        self.enter(next);
        let i = self.read_var(&counter)[0];
        let one = self.int(1);
        let i = self.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one));
        self.write_var(&counter, vec![i]);
        self.jump(head);
        self.seal(head);
        self.enter(exit);
        self.pop_scope()
    }

    /// Prints `[a, b, c]` with the elements in their nested form.
    pub(super) fn print_array(&mut self, t: Type, p: Value, span: Span) -> Result<()> {
        let elem = t.array_elem().unwrap();
        self.text("[");
        let n = self.array_count(p);
        self.for_index(n, |b, i| {
            let zero = b.int(0);
            let later = b.emit(Type::Bool, Op::Binary(BinOp::Gt, i, zero));
            let (sep, go) = (b.new_block(), b.new_block());
            b.branch(later, sep, go);
            b.enter(sep);
            b.text(", ");
            b.jump(go);
            b.enter(go);
            let v = b.load_element(p, i, elem);
            b.print_leaves(elem, &v, true, span)
        })?;
        self.text("]");
        Ok(())
    }

    /// `a == b` for arrays: same count and equal elements.
    pub(super) fn arrays_equal(&mut self, t: Type, a: Value, b: Value, span: Span) -> Result<Value> {
        let elem = t.array_elem().unwrap();
        let (na, nb) = (self.array_count(a), self.array_count(b));
        self.hidden += 1;
        let var = format!("$eq{}", self.hidden);
        self.declare_ty(&var, Type::Bool);
        let same = self.emit(Type::Bool, Op::Binary(BinOp::Eq, na, nb));
        self.write_var(&var, vec![same]);
        let zero = self.int(0);
        let n = self.select(same, na, zero, Type::Int);
        self.for_index(n, |s, i| {
            let still = s.read_var(&var)[0];
            let (cmp, done) = (s.new_block(), s.new_block());
            s.branch(still, cmp, done);
            s.enter(cmp);
            let x = s.load_element(a, i, elem);
            let y = s.load_element(b, i, elem);
            let eq = s.equal(elem, &x, &y, span)?;
            s.write_var(&var, vec![eq]);
            s.jump(done);
            s.enter(done);
            Ok(())
        })?;
        Ok(self.read_var(&var)[0])
    }
}
