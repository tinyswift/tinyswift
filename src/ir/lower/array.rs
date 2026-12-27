//! Arrays: copy-on-write, reference-counted buffers in linear memory.
//!
//! An `[T]` value is a reference to an object holding the reference count,
//! the array's kind (for `$release`), its count and capacity, then the
//! elements: packed at their natural width when `T` is a narrow scalar
//! (`[Bool]`, `[UInt8]`, `[Int32]`...), else the leaves of `T` in 8-byte
//! slots. The empty array is
//! the null reference until something is appended. A mutation first makes
//! the buffer unique (`$arr_reserve`), copying it when it is shared, so
//! arrays keep Swift's value semantics.

use super::*;

const COUNT: u32 = 16;
const CAP: u32 = 24;
pub(super) const ITEMS: u32 = 32;

const INDEX_MSG: &str = "Fatal error: Index out of range";

/// The width of an element type that is packed (a scalar narrower than 8
/// bytes).
fn packed_width(elem: Type) -> Option<u32> {
    match elem {
        Type::Bool => Some(1),
        Type::Float => Some(4),
        _ => elem.int_info().and_then(|(bits, _)| (bits < 64).then_some(bits / 8)),
    }
}

/// The object kinds of arrays start here if numbers are stable.
const ARRAY_KINDS: u32 = 0x1000_0000;

/// The kinds of the arrays the program creates.
pub(super) fn kinds(cx: &Ctx) -> Vec<u32> {
    let all = cx.arrays.borrow().clone();
    all.into_iter().map(|t| cx.array_kind(t)).collect()
}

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
        // Counted, they go on from the classes' numbers.
        let family = if self.numbers.stable { ARRAY_KINDS } else { self.checked.structs.len() as u32 };
        self.numbers.get(family, i as u32, || elem.to_string())
    }

    /// The size of one element in bytes. Elements that are a single
    /// narrow scalar (`Bool`, `UInt8`, `Int32`, `Float`...) are packed at
    /// their natural width, as in Swift and C; anything else takes 8 bytes
    /// per leaf.
    fn stride(&self, elem: Type) -> i128 {
        match packed_width(elem) {
            Some(w) => w as i128,
            None => 8 * self.count(elem) as i128,
        }
    }

    /// The byte offset of each leaf within an element.
    fn leaf_offsets(&self, elem: Type) -> Vec<u32> {
        if packed_width(elem).is_some() {
            return vec![0];
        }
        (0..self.count(elem) as u32).map(|j| 8 * j).collect()
    }
}

fn sort_name(kind: u32) -> String {
    format!("$arr_sort{kind}")
}

fn sort_by_name(kind: u32) -> String {
    format!("$arr_sortby{kind}")
}

fn alloc_name(kind: u32) -> String {
    format!("$arr_alloc{kind}")
}

fn reserve_name(kind: u32) -> String {
    format!("$arr_reserve{kind}")
}

/// The helper functions of every array kind the program uses: allocation,
/// making a buffer unique with room for more elements, and destruction.
pub(super) fn functions<'a>(cx: &'a Ctx<'a>) -> Vec<Function> {
    let elems = cx.arrays.borrow().clone();
    let mut out = Vec::new();
    for elem in elems {
        let kind = cx.array_kind(elem);
        let at = Type::array(elem);
        let leaves = cx.leaves(elem).unwrap_or_default();
        let offsets = cx.leaf_offsets(elem);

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
        let rc = b.load_count(p);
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
        // Only a full buffer grows. (A shared one with room is copied as
        // large as it is: growing it too would double the capacity with
        // every append to an array that is shared again each time.)
        let two = b.int(2);
        let doubled = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, two));
        let room = b.emit(Type::Bool, Op::Binary(BinOp::Ge, cap, need));
        let c = b.select(room, cap, doubled, Type::Int);
        let four = b.int(4);
        let c = b.max_int(c, four);
        let c = b.max_int(c, need);
        let q = b.emit_call(&alloc_name(kind), vec![c], &[at])[0];
        b.for_index(n, |b, i| {
            let from = b.element_addr(p, i, elem);
            let to = b.element_addr(q, i, elem);
            for (j, t) in leaves.iter().enumerate() {
                let off = ITEMS + offsets[j];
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
                        let v = b.emit(*t, Op::Load(a, ITEMS + offsets[j]));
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

        if cx.sorted.borrow().contains(&elem) {
            out.push(sort_function(cx, elem, kind, false));
        }
        if cx.sorted_by.borrow().contains(&elem) {
            out.push(sort_function(cx, elem, kind, true));
        }
    }
    out
}

/// `$print_arr<index>(value)`: prints an array of type `t` (borrowed), or
/// in its nested form an enum with `indirect` cases.
pub(super) fn print_function<'a>(cx: &'a Ctx<'a>, index: usize, t: Type, span: Span) -> Result<Function> {
    let mut b = FnBuilder::new(cx, format!("$print_arr{index}"), cx.leaves(t).unwrap(), vec![]);
    let vals: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
    if t.array_elem().is_some() {
        b.print_array_inline(t, vals[0], span)?;
    } else {
        b.print_leaves_inline(t, &vals, true, span)?;
    }
    b.terminate(Terminator::Return(vec![]));
    Ok(b.finish())
}

/// `$describe_arr<index>(value, string) -> string`: `print_function`,
/// appending to a string being built (for string interpolation).
pub(super) fn describe_function<'a>(cx: &'a Ctx<'a>, index: usize, t: Type, span: Span) -> Result<Function> {
    let mut params = cx.leaves(t).unwrap();
    params.push(Type::String);
    let n = params.len();
    let mut b = FnBuilder::new(cx, format!("$describe_arr{index}"), params, vec![Type::String]);
    let vals: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
    let var = "$described".to_string();
    b.declare_ty(&var, Type::String);
    b.write_var(&var, vec![vals[n - 1]]);
    b.sink = Some(var.clone());
    if t.array_elem().is_some() {
        b.print_array_inline(t, vals[0], span)?;
    } else {
        b.print_leaves_inline(t, &vals[..n - 1], true, span)?;
    }
    let r = b.read_var(&var);
    b.terminate(Terminator::Return(r));
    Ok(b.finish())
}

/// `$arr_sort(array)`: sorts a unique buffer in place with a stable,
/// bottom-up merge sort (like the C runtime's), comparing with `<`.
fn sort_function<'a>(cx: &'a Ctx<'a>, elem: Type, kind: u32, by: bool) -> Function {
    let at = Type::array(elem);
    let (name, params) =
        if by { (sort_by_name(kind), vec![at, Type::Int, Type::Object]) } else { (sort_name(kind), vec![at]) };
    let mut b = FnBuilder::new(cx, name, params, vec![]);
    let p = b.f.blocks[0].params[0].0;
    // With `by`, the comparison is a function value: code and environment.
    let less_fn: Vec<Value> = b.f.blocks[0].params[1..].iter().map(|p| p.0).collect();
    let n = b.array_count(p);
    let two = b.int(2);
    let small = b.emit(Type::Bool, Op::Binary(BinOp::Lt, n, two));
    let (ret, go) = (b.new_block(), b.new_block());
    b.branch(small, ret, go);
    b.enter(ret);
    b.terminate(Terminator::Return(vec![]));
    b.enter(go);
    let stride = b.int(cx.stride(elem));
    let bytes = b.emit(Type::Int, Op::Binary(BinOp::WMul, n, stride));
    let raw = b.emit_call(ALLOC, vec![bytes], &[Type::Int])[0];
    // Addressed like an array's elements (which start ITEMS bytes in).
    let header = b.int(ITEMS as i128);
    let tmp = b.emit(Type::Int, Op::Binary(BinOp::WSub, raw, header));
    let [w, lo, i, j, k] = ["w", "lo", "i", "j", "k"].map(|v| {
        b.hidden += 1;
        let name = format!("$sort{}{v}", b.hidden);
        b.declare_ty(&name, Type::Int);
        name
    });
    let zero = b.int(0);
    for v in [&lo, &i, &j, &k] {
        b.write_var(v, vec![zero]);
    }
    let one = b.int(1);
    b.write_var(&w, vec![one]);
    b.loop_while(
        |b| {
            let wv = b.read_var(&w)[0];
            b.emit(Type::Bool, Op::Binary(BinOp::Lt, wv, n))
        },
        |b| {
            let zero = b.int(0);
            b.write_var(&lo, vec![zero]);
            b.loop_while(
                |b| {
                    let (wv, lv) = (b.read_var(&w)[0], b.read_var(&lo)[0]);
                    let limit = b.emit(Type::Int, Op::Binary(BinOp::WSub, n, wv));
                    b.emit(Type::Bool, Op::Binary(BinOp::Lt, lv, limit))
                },
                |b| {
                    let (wv, lv) = (b.read_var(&w)[0], b.read_var(&lo)[0]);
                    let mid = b.emit(Type::Int, Op::Binary(BinOp::WAdd, lv, wv));
                    let end = b.emit(Type::Int, Op::Binary(BinOp::WAdd, mid, wv));
                    let past = b.emit(Type::Bool, Op::Binary(BinOp::Lt, n, end));
                    let hi = b.select(past, n, end, Type::Int);
                    let zero = b.int(0);
                    b.write_var(&i, vec![lv]);
                    b.write_var(&j, vec![mid]);
                    b.write_var(&k, vec![zero]);
                    // Merge while both runs have elements; ties take the left.
                    b.loop_while(
                        |b| {
                            let (iv, jv) = (b.read_var(&i)[0], b.read_var(&j)[0]);
                            let x = b.emit(Type::Bool, Op::Binary(BinOp::Lt, iv, mid));
                            let y = b.emit(Type::Bool, Op::Binary(BinOp::Lt, jv, hi));
                            b.emit(Type::Bool, Op::Binary(BinOp::And, x, y))
                        },
                        |b| {
                            let (iv, jv, kv) = (b.read_var(&i)[0], b.read_var(&j)[0], b.read_var(&k)[0]);
                            let x = b.load_element(p, jv, elem);
                            let y = b.load_element(p, iv, elem);
                            let right = if by {
                                let mut a = x.clone();
                                a.extend(&y);
                                b.call_fn(&less_fn, a, &[Type::Bool])[0]
                            } else {
                                b.less(elem, &x, &y).expect("checked comparable")
                            };
                            let one = b.int(1);
                            let (take_j, take_i, next) = (b.new_block(), b.new_block(), b.new_block());
                            b.branch(right, take_j, take_i);
                            b.enter(take_j);
                            b.copy_element(p, jv, tmp, kv, elem);
                            let j1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, jv, one));
                            b.write_var(&j, vec![j1]);
                            b.jump(next);
                            b.enter(take_i);
                            b.copy_element(p, iv, tmp, kv, elem);
                            let i1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, iv, one));
                            b.write_var(&i, vec![i1]);
                            b.jump(next);
                            b.enter(next);
                            let k1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, kv, one));
                            b.write_var(&k, vec![k1]);
                        },
                    );
                    for (var, stop) in [(&i, mid), (&j, hi)] {
                        b.loop_while(
                            |b| {
                                let v = b.read_var(var)[0];
                                b.emit(Type::Bool, Op::Binary(BinOp::Lt, v, stop))
                            },
                            |b| {
                                let (v, kv) = (b.read_var(var)[0], b.read_var(&k)[0]);
                                b.copy_element(p, v, tmp, kv, elem);
                                let one = b.int(1);
                                let v1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, v, one));
                                b.write_var(var, vec![v1]);
                                let k1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, kv, one));
                                b.write_var(&k, vec![k1]);
                            },
                        );
                    }
                    let kv = b.read_var(&k)[0];
                    b.for_index(kv, |b, t| {
                        let to = b.emit(Type::Int, Op::Binary(BinOp::WAdd, lv, t));
                        b.copy_element(tmp, t, p, to, elem);
                        Ok(())
                    })
                    .expect("copying cannot fail");
                    let lo2 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, lv, wv));
                    let lo2 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, lo2, wv));
                    b.write_var(&lo, vec![lo2]);
                },
            );
            let wv = b.read_var(&w)[0];
            let two = b.int(2);
            let w2 = b.emit(Type::Int, Op::Binary(BinOp::WMul, wv, two));
            b.write_var(&w, vec![w2]);
        },
    );
    b.emit_call(FREE, vec![raw, bytes], &[]);
    b.terminate(Terminator::Return(vec![]));
    b.finish()
}

impl<'a> FnBuilder<'a> {
    /// A header field of an array, or 0 for the empty (null) array.
    pub(super) fn load_or_zero(&mut self, p: Value, off: u32) -> Value {
        // Reading the first page through a null reference is harmless; the
        // value is then discarded.
        let v = self.emit(Type::Int, Op::Load(p, off));
        let zero = self.int(0);
        let null = self.emit(Type::Bool, Op::Binary(BinOp::Eq, p, zero));
        self.select(null, zero, v, Type::Int)
    }

    pub(super) fn array_count(&mut self, p: Value) -> Value {
        self.load_or_zero(p, COUNT)
    }

    pub(super) fn max_int(&mut self, a: Value, b: Value) -> Value {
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
    pub(super) fn load_element(&mut self, p: Value, i: Value, elem: Type) -> Vec<Value> {
        let a = self.element_addr(p, i, elem);
        let tys = self.cx.leaves(elem).unwrap_or_default();
        let offsets = self.cx.leaf_offsets(elem);
        tys.iter().zip(offsets).map(|(t, o)| self.emit(*t, Op::Load(a, ITEMS + o))).collect()
    }

    pub(super) fn store_element(&mut self, p: Value, i: Value, elem: Type, vals: &[Value]) {
        let a = self.element_addr(p, i, elem);
        let offsets = self.cx.leaf_offsets(elem);
        for (v, o) in vals.iter().zip(offsets) {
            self.emit_void(Op::Store(a, *v, ITEMS + o));
        }
    }

    /// Copies element `i` of `from` over element `k` of `to`, without
    /// reference counting (the element moves).
    fn copy_element(&mut self, from: Value, i: Value, to: Value, k: Value, elem: Type) {
        let v = self.load_element(from, i, elem);
        self.store_element(to, k, elem, &v);
    }

    /// Runs `body` while `cond` holds.
    pub(super) fn loop_while(&mut self, mut cond: impl FnMut(&mut Self) -> Value, mut body: impl FnMut(&mut Self)) {
        let (head, body_b, exit) = (self.new_block(), self.new_block(), self.new_block());
        self.jump(head);
        self.switch_to(head);
        let c = cond(self);
        self.branch(c, body_b, exit);
        self.enter(body_b);
        body(self);
        self.jump(head);
        self.seal(head);
        self.enter(exit);
    }

    /// `a < b` for `Comparable` values of type `t` (borrowed).
    pub(super) fn less(&mut self, t: Type, a: &[Value], b: &[Value]) -> Option<Value> {
        if scalar(t) {
            return Some(self.emit(Type::Bool, Op::Binary(BinOp::Lt, a[0], b[0])));
        }
        if matches!(t, Type::String | Type::Character) {
            return Some(self.emit_call("rt:_tsStrLess", vec![a[0], b[0]], &[Type::Bool])[0]);
        }
        if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = t
            && let Some((_, Some(sym))) = self.cx.checked.operators.get(&id)
        {
            let mut args = a.to_vec();
            args.extend_from_slice(b);
            return Some(self.emit_call(sym, args, &[Type::Bool])[0]);
        }
        None
    }

    fn comparable(&self, t: Type) -> bool {
        scalar(t)
            || matches!(t, Type::String | Type::Character)
            || matches!(t, Type::Struct(id) | Type::Enum(id) | Type::Class(id)
                if self.cx.checked.operators.get(&id).is_some_and(|o| o.1.is_some()))
    }

    /// A new array of `n` elements of kind `kind`, still to be filled in
    /// (null when `n` is 0).
    pub(super) fn new_array(&mut self, t: Type, n: Value) -> Value {
        let kind = self.cx.array_kind(t.array_elem().unwrap());
        let zero = self.int(0);
        let empty = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero));
        let (join, ps) = self.join_block(&[t]);
        let (yes, no) = (self.new_block(), self.new_block());
        self.branch(empty, yes, no);
        self.enter(yes);
        let null = self.constant(t, Const::Int(0));
        self.jump_with(join, vec![null]);
        self.enter(no);
        let p = self.emit_call(&alloc_name(kind), vec![n], &[t])[0];
        self.emit_void(Op::Store(p, n, COUNT));
        self.jump_with(join, vec![p]);
        self.enter(join);
        ps[0]
    }

    /// Appends the elements of `q` (borrowed) to the owned array `p`,
    /// returning the result.
    pub(super) fn append_all(&mut self, t: Type, p: Value, q: Value) -> Value {
        let elem = t.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        let (n, m) = (self.array_count(p), self.array_count(q));
        // Appending nothing leaves the array as it is (null when empty).
        let (join, ps) = self.join_block(&[t]);
        let zero = self.int(0);
        let nothing = self.emit(Type::Bool, Op::Binary(BinOp::Eq, m, zero));
        let go = self.new_block();
        self.terminate(Terminator::Branch(
            nothing,
            Target { block: join, args: vec![p] },
            Target { block: go, args: vec![] },
        ));
        self.enter(go);
        let need = self.emit(Type::Int, Op::Binary(BinOp::WAdd, n, m));
        let p = self.emit_call(&reserve_name(kind), vec![p, need], &[t])[0];
        self.for_index(m, |b, i| {
            let v = b.load_element(q, i, elem);
            b.retain(&v);
            let at = b.emit(Type::Int, Op::Binary(BinOp::WAdd, n, i));
            b.store_element(p, at, elem, &v);
            Ok(())
        })
        .expect("copying cannot fail");
        self.emit_void(Op::Store(p, need, COUNT));
        self.jump_with(join, vec![p]);
        self.enter(join);
        ps[0]
    }

    /// Appends the owned leaves `x` to the owned array `p`, returning the
    /// result.
    pub(super) fn push(&mut self, t: Type, p: Value, x: &[Value]) -> Value {
        let elem = t.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        let n = self.array_count(p);
        let one = self.int(1);
        let need = self.emit(Type::Int, Op::Binary(BinOp::WAdd, n, one));
        let p = self.emit_call(&reserve_name(kind), vec![p, need], &[t])[0];
        self.store_element(p, n, elem, x);
        self.emit_void(Op::Store(p, need, COUNT));
        p
    }

    /// `map`, `filter`, `reduce`, `forEach`, searches with a predicate and
    /// sorting with a comparison: the methods that take a function value.
    fn array_closure_call(&mut self, e: &'a Expr, name: &str, recv: &'a Expr, args: &'a [Arg]) -> Result<Vec<Value>> {
        let at = recv.ty;
        let elem = at.array_elem().unwrap();
        let kind = self.cx.array_kind(elem);
        let fe = &args.last().unwrap().value;
        let (_, fr) = fe.ty.func_parts().unwrap();
        if name == "Array.sortBy" || name == "Array.sortedBy" {
            {
                let mut all = self.cx.sorted_by.borrow_mut();
                if !all.contains(&elem) {
                    all.push(elem);
                }
            }
            let f = self.expr(fe)?;
            let sort = |b: &mut Self, p: Value| -> Value {
                let n = b.array_count(p);
                let (join, ps) = b.join_block(&[at]);
                let zero = b.int(0);
                let empty = b.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero));
                let go = b.new_block();
                b.terminate(Terminator::Branch(
                    empty,
                    Target { block: join, args: vec![p] },
                    Target { block: go, args: vec![] },
                ));
                b.enter(go);
                let q = b.emit_call(&reserve_name(kind), vec![p, zero], &[at])[0];
                b.emit_call(&sort_by_name(kind), vec![q, f[0], f[1]], &[]);
                b.jump_with(join, vec![q]);
                b.enter(join);
                ps[0]
            };
            let out = if name == "Array.sortBy" {
                let pl = self.place(recv)?;
                let noted = self.begin_accesses();
                let p = self.read_place(&pl)[0];
                let p = sort(self, p);
                self.write_place(&pl, vec![p]);
                self.end_accesses(noted);
                self.end_place(&pl);
                vec![]
            } else {
                let p = self.one(recv)?;
                vec![sort(self, p)]
            };
            self.release(&f);
            return Ok(out);
        }
        if name == "Array.removeAllWhere" {
            let f = self.expr(fe)?;
            let pl = self.place(recv)?;
            let noted = self.begin_accesses();
            let p = self.read_place(&pl)[0];
            let keep = self.filter_into(at, p, &f, true);
            self.assign(&pl, vec![keep]);
            self.end_accesses(noted);
            self.end_place(&pl);
            self.release(&f);
            return Ok(vec![]);
        }
        let p = self.one(recv)?;
        let init = if name == "Array.reduce" { Some(self.expr(&args[0].value)?) } else { None };
        let f = self.expr(fe)?;
        let n = self.array_count(p);
        let rt = e.ty;
        let out = match name {
            "Array.map" | "Array.compactMap" => {
                self.hidden += 1;
                let res = format!("$map{}", self.hidden);
                self.declare_ty(&res, rt);
                let empty = self.constant(rt, Const::Int(0));
                self.write_var(&res, vec![empty]);
                let tys = self.cx.leaves_at(fr, e.span)?;
                self.for_index(n, |b, i| {
                    let x = b.load_element(p, i, elem);
                    let y = b.call_fn(&f, x, &tys);
                    let cur = b.read_var(&res)[0];
                    if name == "Array.map" {
                        let a = b.push(rt, cur, &y);
                        b.write_var(&res, vec![a]);
                    } else {
                        let (some, next) = (b.new_block(), b.new_block());
                        b.branch(y[0], some, next);
                        b.enter(some);
                        let a = b.push(rt, cur, &y[1..]);
                        b.write_var(&res, vec![a]);
                        b.jump(next);
                        b.enter(next);
                    }
                    Ok(())
                })?;
                self.read_var(&res)
            }
            "Array.filter" => vec![self.filter_into(at, p, &f, false)],
            "Array.forEach" => {
                self.for_index(n, |b, i| {
                    let x = b.load_element(p, i, elem);
                    b.call_fn(&f, x, &[]);
                    Ok(())
                })?;
                vec![]
            }
            "Array.reduce" => {
                let init = init.unwrap();
                self.hidden += 1;
                let acc = format!("$acc{}", self.hidden);
                self.declare_ty(&acc, rt);
                self.write_var(&acc, init);
                let tys = self.cx.leaves_at(rt, e.span)?;
                self.for_index(n, |b, i| {
                    let mut a = b.read_var(&acc);
                    let old = a.clone();
                    a.extend(b.load_element(p, i, elem));
                    let next = b.call_fn(&f, a, &tys);
                    b.release(&old);
                    b.write_var(&acc, next);
                    Ok(())
                })?;
                self.read_var(&acc)
            }
            "Array.containsWhere" | "Array.firstIndexWhere" | "Array.firstWhere" | "Array.allSatisfy" => {
                // Stop at the first element where the predicate holds (fails,
                // for `allSatisfy`).
                self.hidden += 1;
                let (iv, found) = (format!("$wi{}", self.hidden), format!("$wf{}", self.hidden));
                self.declare_ty(&iv, Type::Int);
                self.declare_ty(&found, Type::Bool);
                let zero = self.int(0);
                let no = self.boolean(false);
                self.write_var(&iv, vec![zero]);
                self.write_var(&found, vec![no]);
                let all = name == "Array.allSatisfy";
                self.loop_while(
                    |b| {
                        let (i, fd) = (b.read_var(&iv)[0], b.read_var(&found)[0]);
                        let more = b.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
                        let not = b.emit(Type::Bool, Op::Unary(UnaryOp::Not, fd));
                        b.emit(Type::Bool, Op::Binary(BinOp::And, more, not))
                    },
                    |b| {
                        let i = b.read_var(&iv)[0];
                        let x = b.load_element(p, i, elem);
                        let mut hit = b.call_fn(&f, x, &[Type::Bool])[0];
                        if all {
                            hit = b.emit(Type::Bool, Op::Unary(UnaryOp::Not, hit));
                        }
                        b.write_var(&found, vec![hit]);
                        let one = b.int(1);
                        let next = b.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one));
                        let i = b.select(hit, i, next, Type::Int);
                        b.write_var(&iv, vec![i]);
                    },
                );
                let (i, fd) = (self.read_var(&iv)[0], self.read_var(&found)[0]);
                match name {
                    "Array.containsWhere" => vec![fd],
                    "Array.allSatisfy" => vec![self.emit(Type::Bool, Op::Unary(UnaryOp::Not, fd))],
                    "Array.firstIndexWhere" => {
                        let zero = self.int(0);
                        vec![fd, self.select(fd, i, zero, Type::Int)]
                    }
                    _ => {
                        let tys = self.cx.leaves_at(rt, e.span)?;
                        let (join, ps) = self.join_block(&tys);
                        let (some, none) = (self.new_block(), self.new_block());
                        self.branch(fd, some, none);
                        self.enter(some);
                        let x = self.load_element(p, i, elem);
                        self.retain(&x);
                        let v = self.opt_some(rt, x);
                        self.jump_with(join, v);
                        self.enter(none);
                        let z = self.zeros(&tys);
                        self.jump_with(join, z);
                        self.enter(join);
                        ps
                    }
                }
            }
            _ => return Err(unsupported(e.span, &format!("'{}'", name.trim_start_matches("Array.")))),
        };
        self.release(&f);
        self.release(&[p]);
        Ok(out)
    }

    /// A new array of the elements of `p` (borrowed) for which `f` holds
    /// (or, with `invert`, does not).
    fn filter_into(&mut self, at: Type, p: Value, f: &[Value], invert: bool) -> Value {
        let elem = at.array_elem().unwrap();
        let n = self.array_count(p);
        self.hidden += 1;
        let res = format!("$keep{}", self.hidden);
        self.declare_ty(&res, at);
        let empty = self.constant(at, Const::Int(0));
        self.write_var(&res, vec![empty]);
        self.for_index(n, |b, i| {
            let x = b.load_element(p, i, elem);
            let mut hit = b.call_fn(f, x.clone(), &[Type::Bool])[0];
            if invert {
                hit = b.emit(Type::Bool, Op::Unary(UnaryOp::Not, hit));
            }
            let (yes, next) = (b.new_block(), b.new_block());
            b.branch(hit, yes, next);
            b.enter(yes);
            b.retain(&x);
            let cur = b.read_var(&res)[0];
            let a = b.push(at, cur, &x);
            b.write_var(&res, vec![a]);
            b.jump(next);
            b.enter(next);
            Ok(())
        })
        .expect("filtering cannot fail");
        self.read_var(&res)[0]
    }

    /// Checks that arrays of `elem` can be sorted, and registers their
    /// sort function.
    fn need_sort(&mut self, elem: Type, span: Span) -> Result<()> {
        if !self.comparable(elem) {
            return Err(unsupported(span, &format!("sorting values of type '{elem}'")));
        }
        let mut all = self.cx.sorted.borrow_mut();
        if !all.contains(&elem) {
            all.push(elem);
        }
        Ok(())
    }

    /// Sorts the owned array `p` (copying it first when it is shared).
    fn sorted_copy(&mut self, t: Type, p: Value) -> Value {
        let kind = self.cx.array_kind(t.array_elem().unwrap());
        let n = self.array_count(p);
        let (join, ps) = self.join_block(&[t]);
        let zero = self.int(0);
        let empty = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero));
        let go = self.new_block();
        self.terminate(Terminator::Branch(
            empty,
            Target { block: join, args: vec![p] },
            Target { block: go, args: vec![] },
        ));
        self.enter(go);
        let q = self.emit_call(&reserve_name(kind), vec![p, zero], &[t])[0];
        self.emit_call(&sort_name(kind), vec![q], &[]);
        self.jump_with(join, vec![q]);
        self.enter(join);
        ps[0]
    }

    /// Runs `body` for `i` in `0..<n`.
    pub(super) fn for_index(&mut self, n: Value, mut body: impl FnMut(&mut Self, Value) -> Result<()>) -> Result<()> {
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

    /// Replaces element `i` of the array `p`, even if others share it.
    pub(super) fn set_shared(&mut self, p: Value, i: Value, elem: Type, v: &[Value]) {
        let n = self.array_count(p);
        self.check_index(i, n);
        let old = self.load_element(p, i, elem);
        self.store_element(p, i, elem, v);
        self.release(&old);
        self.release(&[p]);
    }

    /// `a[i]` as storage: the array is made unique first.
    pub(super) fn element_place(&mut self, base: &'a Expr, index: &'a Expr, tys: Vec<Type>) -> Result<Place> {
        let elem = base.ty.array_elem().unwrap();
        let pb = self.place(base)?;
        let i = self.one(index)?;
        let place = self.element_of(pb, i, elem);
        Ok(Place { tys, ..place })
    }

    /// Element `i` of the array in `pb`, which no other array shares then.
    pub(super) fn element_of(&mut self, pb: Place, i: Value, elem: Type) -> Place {
        let kind = self.cx.array_kind(elem);
        let p = self.read_place(&pb)[0];
        let n = self.array_count(p);
        self.check_index(i, n);
        let zero = self.int(0);
        let p = self.emit_call(&reserve_name(kind), vec![p, zero], &[Type::array(elem)])[0];
        self.write_place(&pb, vec![p]);
        let addr = self.element_addr(p, i, elem);
        let keep = match pb.root {
            Root::Mem { keep, .. } => keep,
            Root::Var(_) => None,
        };
        let within = Some(std::rc::Rc::new(Within::Array { base: pb, index: i, elem }));
        let tys = self.cx.leaves(elem).expect("an element");
        Place { root: Root::Mem { addr, header: ITEMS, keep, offsets: None, frozen: false, within }, offset: 0, tys }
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
                let x = self.load_element(p, i, elem);
                self.retain(&x);
                let v = self.opt_some(e.ty, x);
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
                "Array.from" if args[0].value.ty == Type::String => {
                    let s = self.one(&args[0].value)?;
                    let chars = self.string_chars(s);
                    self.release(&[s]);
                    Ok(vec![chars])
                }
                "Array.from" => self.expr(&args[0].value),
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
        let takes_fn = matches!(
            name,
            "Array.map"
                | "Array.compactMap"
                | "Array.filter"
                | "Array.forEach"
                | "Array.reduce"
                | "Array.containsWhere"
                | "Array.firstIndexWhere"
                | "Array.firstWhere"
                | "Array.allSatisfy"
                | "Array.sortBy"
                | "Array.sortedBy"
                | "Array.removeAllWhere"
        );
        if takes_fn {
            return self.array_closure_call(e, name, recv, args);
        }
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
                    v = self.opt_some(e.ty, v);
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
            "Array.appendContentsOf" => {
                let q = self.one(&args[0].value)?;
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let p = self.append_all(recv.ty, p, q);
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                self.release(&[q]);
                Ok(vec![])
            }
            "Array.insert" => {
                let x = self.expr(&args[0].value)?;
                let i = self.one(&args[1].value)?;
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let n = self.array_count(p);
                let zero = self.int(0);
                let lo = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
                let hi = self.emit(Type::Bool, Op::Binary(BinOp::Le, i, n));
                let ok = self.emit(Type::Bool, Op::Binary(BinOp::And, lo, hi));
                self.emit_void(Op::Check(ok, "Fatal error: Array index is out of range".into()));
                let one = self.int(1);
                let need = self.emit(Type::Int, Op::Binary(BinOp::WAdd, n, one));
                let p = self.emit_call(&reserve_name(kind), vec![p, need], &[recv.ty])[0];
                // Shift the tail up by one, from the end.
                let moved = self.emit(Type::Int, Op::Binary(BinOp::WSub, n, i));
                self.for_index(moved, |b, k| {
                    let to = b.emit(Type::Int, Op::Binary(BinOp::WSub, n, k));
                    let one = b.int(1);
                    let from = b.emit(Type::Int, Op::Binary(BinOp::WSub, to, one));
                    b.copy_element(p, from, p, to, elem);
                    Ok(())
                })?;
                self.store_element(p, i, elem, &x);
                self.emit_void(Op::Store(p, need, COUNT));
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                Ok(vec![])
            }
            "Array.remove" | "Array.removeFirst" => {
                let i = match args.first() {
                    Some(a) => Some(self.one(&a.value)?),
                    None => None,
                };
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let n = self.array_count(p);
                let i = match i {
                    Some(i) => {
                        self.check_index(i, n);
                        i
                    }
                    None => {
                        let zero = self.int(0);
                        let has = self.emit(Type::Bool, Op::Binary(BinOp::Gt, n, zero));
                        let msg = "Fatal error: Can't remove first element from an empty collection";
                        self.emit_void(Op::Check(has, msg.into()));
                        zero
                    }
                };
                let zero = self.int(0);
                let p = self.emit_call(&reserve_name(kind), vec![p, zero], &[recv.ty])[0];
                let v = self.load_element(p, i, elem);
                let one = self.int(1);
                let last = self.emit(Type::Int, Op::Binary(BinOp::WSub, n, one));
                let moved = self.emit(Type::Int, Op::Binary(BinOp::WSub, last, i));
                self.for_index(moved, |b, k| {
                    let to = b.emit(Type::Int, Op::Binary(BinOp::WAdd, i, k));
                    let one = b.int(1);
                    let from = b.emit(Type::Int, Op::Binary(BinOp::WAdd, to, one));
                    b.copy_element(p, from, p, to, elem);
                    Ok(())
                })?;
                self.emit_void(Op::Store(p, last, COUNT));
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                Ok(v)
            }
            "Array.swapAt" => {
                let i = self.one(&args[0].value)?;
                let j = self.one(&args[1].value)?;
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let n = self.array_count(p);
                self.check_index(i, n);
                self.check_index(j, n);
                let zero = self.int(0);
                let p = self.emit_call(&reserve_name(kind), vec![p, zero], &[recv.ty])[0];
                let x = self.load_element(p, i, elem);
                let y = self.load_element(p, j, elem);
                self.store_element(p, i, elem, &y);
                self.store_element(p, j, elem, &x);
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                Ok(vec![])
            }
            "Array.sort" => {
                self.need_sort(elem, e.span)?;
                let pl = self.place(recv)?;
                let p = self.read_place(&pl)[0];
                let p = self.sorted_copy(recv.ty, p);
                self.write_place(&pl, vec![p]);
                self.end_place(&pl);
                Ok(vec![])
            }
            "Array.sorted" => {
                self.need_sort(elem, e.span)?;
                let p = self.one(recv)?;
                Ok(vec![self.sorted_copy(recv.ty, p)])
            }
            "Array.reversed" => {
                let p = self.one(recv)?;
                let n = self.array_count(p);
                let q = self.new_array(recv.ty, n);
                self.for_index(n, |b, i| {
                    let one = b.int(1);
                    let last = b.emit(Type::Int, Op::Binary(BinOp::WSub, n, one));
                    let from = b.emit(Type::Int, Op::Binary(BinOp::WSub, last, i));
                    let v = b.load_element(p, from, elem);
                    b.retain(&v);
                    b.store_element(q, i, elem, &v);
                    Ok(())
                })?;
                self.release(&[p]);
                Ok(vec![q])
            }
            "Array.enumerated" => {
                let p = self.one(recv)?;
                let n = self.array_count(p);
                let q = self.new_array(e.ty, n);
                let pair = e.ty.array_elem().unwrap();
                self.for_index(n, |b, i| {
                    let mut v = vec![i];
                    let x = b.load_element(p, i, elem);
                    b.retain(&x);
                    v.extend(x);
                    b.store_element(q, i, pair, &v);
                    Ok(())
                })?;
                self.release(&[p]);
                Ok(vec![q])
            }
            "Array.contains" | "Array.firstIndex" if args.len() == 1 && args[0].value.ty == elem => {
                let p = self.one(recv)?;
                let x = self.expr(&args[0].value)?;
                let n = self.array_count(p);
                self.hidden += 1;
                let (iv, found) = (format!("$fi{}", self.hidden), format!("$ff{}", self.hidden));
                self.declare_ty(&iv, Type::Int);
                self.declare_ty(&found, Type::Bool);
                let zero = self.int(0);
                let no = self.boolean(false);
                self.write_var(&iv, vec![zero]);
                self.write_var(&found, vec![no]);
                let mut failed = None;
                self.loop_while(
                    |b| {
                        let (i, f) = (b.read_var(&iv)[0], b.read_var(&found)[0]);
                        let more = b.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
                        let not = b.emit(Type::Bool, Op::Unary(UnaryOp::Not, f));
                        b.emit(Type::Bool, Op::Binary(BinOp::And, more, not))
                    },
                    |b| {
                        let i = b.read_var(&iv)[0];
                        let y = b.load_element(p, i, elem);
                        match b.equal(elem, &y, &x, e.span) {
                            Ok(eq) => {
                                b.write_var(&found, vec![eq]);
                                let one = b.int(1);
                                let next = b.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one));
                                let i = b.select(eq, i, next, Type::Int);
                                b.write_var(&iv, vec![i]);
                            }
                            Err(d) => failed = Some(d),
                        }
                    },
                );
                if let Some(d) = failed {
                    return Err(d);
                }
                self.release(&[p]);
                self.release(&x);
                let (i, f) = (self.read_var(&iv)[0], self.read_var(&found)[0]);
                if name == "Array.contains" {
                    return Ok(vec![f]);
                }
                let zero = self.int(0);
                let i = self.select(f, i, zero, Type::Int);
                Ok(vec![f, i])
            }
            "Array.min" | "Array.max" if args.is_empty() => {
                if !self.comparable(elem) {
                    return Err(unsupported(e.span, &format!("'{}' on '{}'", &name[6..], recv.ty)));
                }
                let p = self.one(recv)?;
                let n = self.array_count(p);
                self.hidden += 1;
                let best = format!("$best{}", self.hidden);
                self.declare_ty(&best, Type::Int);
                let zero = self.int(0);
                self.write_var(&best, vec![zero]);
                self.for_index(n, |b, i| {
                    let k = b.read_var(&best)[0];
                    let x = b.load_element(p, i, elem);
                    let y = b.load_element(p, k, elem);
                    // The first of equal extremes wins, as in Swift.
                    let better = if name == "Array.min" { b.less(elem, &x, &y) } else { b.less(elem, &y, &x) };
                    let k = b.select(better.expect("comparable"), i, k, Type::Int);
                    b.write_var(&best, vec![k]);
                    Ok(())
                })?;
                let tys = self.cx.leaves_at(e.ty, e.span)?;
                let (join, ps) = self.join_block(&tys);
                let has = self.emit(Type::Bool, Op::Binary(BinOp::Gt, n, zero));
                let (some, none) = (self.new_block(), self.new_block());
                self.branch(has, some, none);
                self.enter(some);
                let k = self.read_var(&best)[0];
                let x = self.load_element(p, k, elem);
                self.retain(&x);
                let v = self.opt_some(e.ty, x);
                self.jump_with(join, v);
                self.enter(none);
                let z = self.zeros(&tys);
                self.jump_with(join, z);
                self.enter(join);
                self.release(&[p]);
                Ok(ps)
            }
            "Array.joined" if elem == Type::String => {
                let p = self.one(recv)?;
                let sep = match args.first() {
                    Some(a) => Some(self.one(&a.value)?),
                    None => None,
                };
                let n = self.array_count(p);
                let s = self.build_string(|b| {
                    b.for_index(n, |b, i| {
                        if let Some(sep) = sep {
                            let zero = b.int(0);
                            let later = b.emit(Type::Bool, Op::Binary(BinOp::Gt, i, zero));
                            let (yes, next) = (b.new_block(), b.new_block());
                            b.branch(later, yes, next);
                            b.enter(yes);
                            b.append("rt:_tsStrAppend", vec![sep]);
                            b.jump(next);
                            b.enter(next);
                        }
                        let x = b.load_element(p, i, elem);
                        b.append("rt:_tsStrAppend", x);
                        Ok(())
                    })
                })?;
                self.release(&[p]);
                if let Some(sep) = sep {
                    self.release(&[sep]);
                }
                Ok(vec![s])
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
        // A string's characters: grapheme clusters, by byte offset.
        let text = seq.ty == Type::String;
        let n = if text { self.emit_call("rt:_tsStrCount", vec![p], &[Type::Int])[0] } else { self.array_count(p) };
        let end_var = format!("$e{}", self.hidden);
        if text {
            self.declare_ty(&end_var, Type::Int);
        }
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
        let v = if text {
            let end = self.emit_call("rt:_tsGraphemeEnd", vec![p, i], &[Type::Int])[0];
            self.write_var(&end_var, vec![end]);
            self.emit_call("rt:_tsSubstring", vec![p, i, end], &[elem])
        } else {
            self.load_element(p, i, elem)
        };
        let parts: Vec<Type> =
            if tuple { elem.tuple_elems().unwrap().into_iter().map(|e| e.1).collect() } else { vec![elem] };
        let mut at = 0;
        for (var, t) in vars.iter().zip(parts) {
            let k = self.cx.count(t);
            if let Some((name, span)) = var {
                self.declare(name, t, *span)?;
                let part = v[at..at + k].to_vec();
                if !text {
                    self.retain(&part);
                }
                self.write_var(name, part);
                self.own(name);
            } else if text {
                self.release(&v);
            }
            at += k;
        }
        self.loops.push(LoopCtx { label, brk: exit, cont: Some(next), breakable: true, depth });
        self.block(body)?;
        self.loops.pop();
        self.pop_scope()?;
        self.jump(next);
        self.enter(next);
        let i = if text {
            self.read_var(&end_var)[0]
        } else {
            let i = self.read_var(&counter)[0];
            let one = self.int(1);
            self.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one))
        };
        self.write_var(&counter, vec![i]);
        self.jump(head);
        self.seal(head);
        self.enter(exit);
        self.pop_scope()
    }

    /// Prints `[a, b, c]` with the elements in their nested form.
    /// Prints an array, with a call of its type's print function.
    pub(super) fn print_array(&mut self, t: Type, p: Value, span: Span) -> Result<()> {
        self.print_by_function(t, vec![p], span)
    }

    /// Prints a value of type `t` (in its nested form) with a call of the
    /// type's print function, so that recursive types print.
    pub(super) fn print_by_function(&mut self, t: Type, vals: Vec<Value>, span: Span) -> Result<()> {
        let index = {
            let mut all = self.cx.printed.borrow_mut();
            match all.iter().position(|(u, _)| *u == t) {
                Some(i) => i,
                None => {
                    all.push((t, span));
                    all.len() - 1
                }
            }
        };
        match self.sink.clone() {
            // Into the string being built.
            Some(var) => {
                let mut all = vals;
                all.extend(self.read_var(&var));
                let r = self.emit_call(&format!("$describe_arr{index}"), all, &[Type::String]);
                self.write_var(&var, r);
            }
            None => {
                self.emit_call(&format!("$print_arr{index}"), vals, &[]);
            }
        }
        Ok(())
    }

    fn print_array_inline(&mut self, t: Type, p: Value, span: Span) -> Result<()> {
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
