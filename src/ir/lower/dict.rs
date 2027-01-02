//! Dictionaries: copy-on-write hash tables in one heap object.
//!
//! `[rc][kind][count][used][capacity][slot count]`, then `capacity`
//! entries in insertion order, each `[hash][live][key leaves][value
//! leaves]` in 8-byte words, then the slots: open addressing with linear
//! probing, each holding an entry's index plus one (0 for an empty slot,
//! so a new table needs no initialization). Removing an entry leaves a
//! dead one behind until the table is rebuilt. The empty dictionary is
//! null. This is the C runtime's design, so iteration orders agree.

use super::*;

const COUNT: u32 = 16;
const USED: u32 = 24;
const CAP: u32 = 32;
const NSLOTS: u32 = 40;
const ENTRIES: u32 = 48;

/// The value of an entry that is added because it is missing.
pub(super) enum Missing<'a> {
    Value(&'a Expr),
    /// Already worked out, and used up in any case.
    Ready(Vec<Value>),
    /// None yet.
    Zeros,
}

/// Whether `e` reads the variable that the place `base` is a part of.
fn reads_root(base: &Expr, e: &Expr) -> bool {
    fn names<'e>(e: &'e Expr, out: &mut Vec<&'e str>) {
        if let ExprKind::Name(n) = &e.kind {
            out.push(n);
        }
        crate::sema::definite::children(e).into_iter().for_each(|c| names(c, out));
    }
    let mut root = base;
    while let ExprKind::Member(b, ..)
    | ExprKind::Subscript(b, _)
    | ExprKind::DictDefault(b, ..)
    | ExprKind::ForceUnwrap(b) = &root.kind
    {
        root = b;
    }
    let (mut roots, mut read) = (Vec::new(), Vec::new());
    names(root, &mut roots);
    names(e, &mut read);
    roots.iter().any(|r| read.contains(r))
}

const DUPLICATE_MSG: &str = "Fatal error: Dictionary literal contains duplicate keys";

fn build_name(kind: u32) -> String {
    format!("$dict_build{kind}")
}
fn find_name(kind: u32) -> String {
    format!("$dict_find{kind}")
}
fn unique_name(kind: u32) -> String {
    format!("$dict_unique{kind}")
}
fn add_name(kind: u32) -> String {
    format!("$dict_add{kind}")
}

/// Object kinds of dictionaries start here.
pub(super) const DICT_KINDS: u32 = 0x6000_0000;

impl Ctx<'_> {
    fn dict_kind(&self, t: Type) -> u32 {
        let mut all = self.dicts.borrow_mut();
        let i = all.iter().position(|d| *d == t).unwrap_or_else(|| {
            all.push(t);
            all.len() - 1
        });
        self.numbers.get(DICT_KINDS, i as u32, || t.to_string())
    }

    /// Leaf counts of the key and the value, and the entry size in bytes.
    fn dict_shape(&self, t: Type) -> (usize, usize, i128) {
        let (k, v) = t.dict_types().unwrap();
        let (nk, nv) = (self.count(k), self.count(v));
        (nk, nv, 16 + 8 * (nk + nv) as i128)
    }
}

pub(super) fn kinds(cx: &Ctx) -> Vec<u32> {
    let all = cx.dicts.borrow().clone();
    all.into_iter().map(|t| cx.dict_kind(t)).collect()
}

/// The helpers of every dictionary type the program uses.
pub(super) fn functions<'a>(cx: &'a Ctx<'a>) -> Vec<Function> {
    let mut out = Vec::new();
    let all = cx.dicts.borrow().clone();
    for t in all {
        let kind = cx.dict_kind(t);
        let (kt, vt) = t.dict_types().unwrap();
        let kl = cx.leaves(kt).unwrap_or_default();
        let vl = cx.leaves(vt).unwrap_or_default();
        let (nk, nv, esize) = cx.dict_shape(t);
        let words = 2 + nk + nv;
        let leaf_tys: Vec<Type> = kl.iter().chain(&vl).copied().collect();

        // $dict_build(capacity, source, share) -> table holding the live
        // entries of `source` (retained when `share`, else moved).
        let mut b = FnBuilder::new(cx, build_name(kind), vec![Type::Int, t, Type::Bool], vec![t]);
        let ps: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let (cap, src, share) = (ps[0], ps[1], ps[2]);
        let four = b.int(4);
        let cap = b.max_int(cap, four);
        b.hidden += 1;
        let ns = format!("$ns{}", b.hidden);
        b.declare_ty(&ns, Type::Int);
        let eight = b.int(8);
        b.write_var(&ns, vec![eight]);
        b.loop_while(
            |b| {
                let n = b.read_var(&ns)[0];
                let two = b.int(2);
                let want = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, two));
                b.emit(Type::Bool, Op::Binary(BinOp::Lt, n, want))
            },
            |b| {
                let n = b.read_var(&ns)[0];
                let two = b.int(2);
                let n = b.emit(Type::Int, Op::Binary(BinOp::WMul, n, two));
                b.write_var(&ns, vec![n]);
            },
        );
        let nslots = b.read_var(&ns)[0];
        let size = b.dict_size(cap, nslots, esize);
        let d = b.emit_call(ALLOC, vec![size], &[t])[0];
        let one = b.int(1);
        b.emit_void(Op::Store(d, one, 0));
        let k = b.int(kind as i128);
        b.emit_void(Op::Store(d, k, 8));
        b.emit_void(Op::Store(d, cap, CAP));
        b.emit_void(Op::Store(d, nslots, NSLOTS));
        let n = b.load_or_zero(src, USED);
        b.for_index(n, |b, i| {
            let from = b.entry_addr(src, i, esize);
            let live = b.emit(Type::Int, Op::Load(from, ENTRIES + 8));
            let zero = b.int(0);
            let is = b.emit(Type::Bool, Op::Binary(BinOp::Ne, live, zero));
            let (copy, next) = (b.new_block(), b.new_block());
            b.branch(is, copy, next);
            b.enter(copy);
            let k = b.emit(Type::Int, Op::Load(d, USED));
            let to = b.entry_addr(d, k, esize);
            for w in 0..words {
                let ty = if w < 2 { Type::Int } else { leaf_tys[w - 2] };
                let v = b.emit(ty, Op::Load(from, ENTRIES + 8 * w as u32));
                b.emit_void(Op::Store(to, v, ENTRIES + 8 * w as u32));
                if w >= 2 && is_ref(ty) {
                    let (r, done) = (b.new_block(), b.new_block());
                    b.branch(share, r, done);
                    b.enter(r);
                    b.retain(&[v]);
                    b.jump(done);
                    b.enter(done);
                }
            }
            let h = b.emit(Type::Int, Op::Load(from, ENTRIES));
            b.insert_slot(d, h, k, esize);
            let one = b.int(1);
            let k1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, k, one));
            b.emit_void(Op::Store(d, k1, USED));
            b.jump(next);
            b.enter(next);
            Ok(())
        })
        .expect("copying cannot fail");
        let used = b.emit(Type::Int, Op::Load(d, USED));
        b.emit_void(Op::Store(d, used, COUNT));
        b.terminate(Terminator::Return(vec![d]));
        out.push(b.finish());

        // $dict_find(table, hash, key...) -> the live entry's index, or -1.
        let mut params = vec![t, Type::Int];
        params.extend(&kl);
        let mut b = FnBuilder::new(cx, find_name(kind), params, vec![Type::Int]);
        let ps: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let (d, h, key) = (ps[0], ps[1], ps[2..].to_vec());
        let count = b.load_or_zero(d, COUNT);
        let zero = b.int(0);
        let empty = b.emit(Type::Bool, Op::Binary(BinOp::Eq, count, zero));
        let (none, go) = (b.new_block(), b.new_block());
        b.branch(empty, none, go);
        b.enter(none);
        let minus = b.int(-1);
        b.terminate(Terminator::Return(vec![minus]));
        b.enter(go);
        let nslots = b.emit(Type::Int, Op::Load(d, NSLOTS));
        let one = b.int(1);
        let mask = b.emit(Type::Int, Op::Binary(BinOp::WSub, nslots, one));
        let s0 = b.emit(Type::Int, Op::Binary(BinOp::BitAnd, h, mask));
        b.hidden += 1;
        let sv = format!("$s{}", b.hidden);
        b.declare_ty(&sv, Type::Int);
        b.write_var(&sv, vec![s0]);
        let yes = b.boolean(true);
        b.loop_while(
            |_| yes,
            |b| {
                let s = b.read_var(&sv)[0];
                let slot = b.slot_addr(d, s, esize);
                let k1 = b.emit(Type::Int, Op::Load(slot, 0));
                let zero = b.int(0);
                let free = b.emit(Type::Bool, Op::Binary(BinOp::Eq, k1, zero));
                let (miss, probe) = (b.new_block(), b.new_block());
                b.branch(free, miss, probe);
                b.enter(miss);
                let minus = b.int(-1);
                b.terminate(Terminator::Return(vec![minus]));
                b.enter(probe);
                let one = b.int(1);
                let k = b.emit(Type::Int, Op::Binary(BinOp::WSub, k1, one));
                let e = b.entry_addr(d, k, esize);
                let live = b.emit(Type::Int, Op::Load(e, ENTRIES + 8));
                let eh = b.emit(Type::Int, Op::Load(e, ENTRIES));
                let l = b.emit(Type::Bool, Op::Binary(BinOp::Ne, live, zero));
                let same = b.emit(Type::Bool, Op::Binary(BinOp::Eq, eh, h));
                let cand = b.emit(Type::Bool, Op::Binary(BinOp::And, l, same));
                let (cmp, next) = (b.new_block(), b.new_block());
                b.branch(cand, cmp, next);
                b.enter(cmp);
                let ek: Vec<Value> = kl
                    .iter()
                    .enumerate()
                    .map(|(j, lt)| b.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * j as u32)))
                    .collect();
                let eq = b.equal(kt, &ek, &key, Span::default()).expect("hashable keys can be compared");
                let (hit, _) = (b.new_block(), ());
                b.branch(eq, hit, next);
                b.enter(hit);
                b.terminate(Terminator::Return(vec![k]));
                b.enter(next);
                let s1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, s, one));
                let s1 = b.emit(Type::Int, Op::Binary(BinOp::BitAnd, s1, mask));
                b.write_var(&sv, vec![s1]);
            },
        );
        b.terminate(Terminator::Unreachable);
        out.push(b.finish());

        // $dict_unique(table, adding) -> a uniquely held table (with room
        // for one more entry when `adding`); consumes `table`.
        let mut b = FnBuilder::new(cx, unique_name(kind), vec![t, Type::Bool], vec![t]);
        let ps: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let (d, adding) = (ps[0], ps[1]);
        let zero = b.int(0);
        let null = b.emit(Type::Bool, Op::Binary(BinOp::Eq, d, zero));
        let (shared, check) = (b.new_block(), b.new_block());
        b.branch(null, shared, check);
        b.enter(check);
        let rc = b.load_count(d);
        let one = b.int(1);
        let unique = b.emit(Type::Bool, Op::Binary(BinOp::Eq, rc, one));
        let mine = b.new_block();
        b.branch(unique, mine, shared);
        b.enter(mine);
        let used = b.emit(Type::Int, Op::Load(d, USED));
        let cap = b.emit(Type::Int, Op::Load(d, CAP));
        let room = b.emit(Type::Bool, Op::Binary(BinOp::Lt, used, cap));
        let not_adding = b.emit(Type::Bool, Op::Unary(UnaryOp::Not, adding));
        let fine = b.emit(Type::Bool, Op::Binary(BinOp::Or, not_adding, room));
        let (keep, rebuild) = (b.new_block(), b.new_block());
        b.branch(fine, keep, rebuild);
        b.enter(keep);
        b.terminate(Terminator::Return(vec![d]));
        b.enter(rebuild);
        // Full: rebuild without dead entries, growing when mostly live.
        let count = b.emit(Type::Int, Op::Load(d, COUNT));
        let two = b.int(2);
        let twice = b.emit(Type::Int, Op::Binary(BinOp::WMul, count, two));
        let busy = b.emit(Type::Bool, Op::Binary(BinOp::Gt, twice, cap));
        let bigger = b.emit(Type::Int, Op::Binary(BinOp::WMul, cap, two));
        let new_cap = b.select(busy, bigger, cap, Type::Int);
        let no = b.boolean(false);
        let n = b.emit_call(&build_name(kind), vec![new_cap, d, no], &[t])[0];
        // The entries moved: nothing left for the old table to release.
        b.emit_void(Op::Store(d, zero, USED));
        b.release(&[d]);
        b.terminate(Terminator::Return(vec![n]));
        b.enter(shared);
        let n = b.load_or_zero(d, COUNT);
        let one = b.int(1);
        let n1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, n, one));
        let cap = b.select(adding, n1, n, Type::Int);
        let yes = b.boolean(true);
        let c = b.emit_call(&build_name(kind), vec![cap, d, yes], &[t])[0];
        b.release(&[d]);
        b.terminate(Terminator::Return(vec![c]));
        out.push(b.finish());

        // $dict_add(table, hash, key..., value...): a new entry (taking
        // over the references); the table has room.
        let mut params = vec![t, Type::Int];
        params.extend(&leaf_tys);
        let mut b = FnBuilder::new(cx, add_name(kind), params, vec![]);
        let ps: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let (d, h) = (ps[0], ps[1]);
        let k = b.emit(Type::Int, Op::Load(d, USED));
        let e = b.entry_addr(d, k, esize);
        b.emit_void(Op::Store(e, h, ENTRIES));
        let one = b.int(1);
        b.emit_void(Op::Store(e, one, ENTRIES + 8));
        for (j, v) in ps[2..].iter().enumerate() {
            b.emit_void(Op::Store(e, *v, ENTRIES + 16 + 8 * j as u32));
        }
        b.insert_slot(d, h, k, esize);
        let k1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, k, one));
        b.emit_void(Op::Store(d, k1, USED));
        let c = b.emit(Type::Int, Op::Load(d, COUNT));
        let c1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, c, one));
        b.emit_void(Op::Store(d, c1, COUNT));
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());

        // $destroy: releases the live entries' references, frees the table.
        let mut b = FnBuilder::destructor(cx, kind, t);
        let d = b.f.blocks[0].params[0].0;
        if leaf_tys.iter().any(|t| is_ref(*t)) {
            let n = b.emit(Type::Int, Op::Load(d, USED));
            b.for_index(n, |b, i| {
                let e = b.entry_addr(d, i, esize);
                let live = b.emit(Type::Int, Op::Load(e, ENTRIES + 8));
                let zero = b.int(0);
                let is = b.emit(Type::Bool, Op::Binary(BinOp::Ne, live, zero));
                let (rel, next) = (b.new_block(), b.new_block());
                b.branch(is, rel, next);
                b.enter(rel);
                for (j, lt) in leaf_tys.iter().enumerate() {
                    if is_ref(*lt) {
                        let v = b.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * j as u32));
                        b.release(&[v]);
                    }
                }
                b.jump(next);
                b.enter(next);
                Ok(())
            })
            .expect("releasing cannot fail");
        }
        let cap = b.emit(Type::Int, Op::Load(d, CAP));
        let nslots = b.emit(Type::Int, Op::Load(d, NSLOTS));
        let size = b.dict_size(cap, nslots, esize);
        b.emit_call(FREE, vec![d, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    out
}

impl<'a> FnBuilder<'a> {
    fn dict_size(&mut self, cap: Value, nslots: Value, esize: i128) -> Value {
        let es = self.int(esize);
        let entries = self.emit(Type::Int, Op::Binary(BinOp::WMul, cap, es));
        let eight = self.int(8);
        let slots = self.emit(Type::Int, Op::Binary(BinOp::WMul, nslots, eight));
        let header = self.int(ENTRIES as i128);
        let a = self.emit(Type::Int, Op::Binary(BinOp::WAdd, entries, slots));
        self.emit(Type::Int, Op::Binary(BinOp::WAdd, a, header))
    }

    /// Entry `i`'s address minus `ENTRIES` (which loads and stores add).
    fn entry_addr(&mut self, d: Value, i: Value, esize: i128) -> Value {
        let es = self.int(esize);
        let off = self.emit(Type::Int, Op::Binary(BinOp::WMul, i, es));
        self.emit(Type::Int, Op::Binary(BinOp::WAdd, d, off))
    }

    /// The address of slot `s`.
    fn slot_addr(&mut self, d: Value, s: Value, esize: i128) -> Value {
        let cap = self.emit(Type::Int, Op::Load(d, CAP));
        let es = self.int(esize);
        let entries = self.emit(Type::Int, Op::Binary(BinOp::WMul, cap, es));
        let eight = self.int(8);
        let off = self.emit(Type::Int, Op::Binary(BinOp::WMul, s, eight));
        let header = self.int(ENTRIES as i128);
        let a = self.emit(Type::Int, Op::Binary(BinOp::WAdd, d, entries));
        let a = self.emit(Type::Int, Op::Binary(BinOp::WAdd, a, off));
        self.emit(Type::Int, Op::Binary(BinOp::WAdd, a, header))
    }

    /// Points the first free slot from `h`'s home at entry `k`.
    fn insert_slot(&mut self, d: Value, h: Value, k: Value, esize: i128) {
        let nslots = self.emit(Type::Int, Op::Load(d, NSLOTS));
        let one = self.int(1);
        let mask = self.emit(Type::Int, Op::Binary(BinOp::WSub, nslots, one));
        let s0 = self.emit(Type::Int, Op::Binary(BinOp::BitAnd, h, mask));
        self.hidden += 1;
        let sv = format!("$is{}", self.hidden);
        self.declare_ty(&sv, Type::Int);
        self.write_var(&sv, vec![s0]);
        self.loop_while(
            |b| {
                let s = b.read_var(&sv)[0];
                let a = b.slot_addr(d, s, esize);
                let v = b.emit(Type::Int, Op::Load(a, 0));
                let zero = b.int(0);
                b.emit(Type::Bool, Op::Binary(BinOp::Ne, v, zero))
            },
            |b| {
                let s = b.read_var(&sv)[0];
                let one = b.int(1);
                let s1 = b.emit(Type::Int, Op::Binary(BinOp::WAdd, s, one));
                let s1 = b.emit(Type::Int, Op::Binary(BinOp::BitAnd, s1, mask));
                b.write_var(&sv, vec![s1]);
            },
        );
        let s = self.read_var(&sv)[0];
        let a = self.slot_addr(d, s, esize);
        let k1 = self.emit(Type::Int, Op::Binary(BinOp::WAdd, k, one));
        self.emit_void(Op::Store(a, k1, 0));
    }

    /// The hash of a key of type `t` (borrowed leaves), as the C backend
    /// computes it.
    pub(super) fn hash_key(&mut self, t: Type, v: &[Value], span: Span) -> Result<Value> {
        if let Some((_, sym)) = self.cx.checked.hashers.iter().find(|(h, _)| *h == t) {
            return Ok(self.emit_call(sym, v.to_vec(), &[Type::Int])[0]);
        }
        let mix = |b: &mut Self, x: Value| b.emit_call("rt:_tsMix", vec![x], &[Type::Int])[0];
        Ok(match t {
            Type::String | Type::Character => self.emit_call("rt:_tsStrHash", vec![v[0]], &[Type::Int])[0],
            Type::Bool => {
                let (one, zero) = (self.int(1), self.int(0));
                let x = self.select(v[0], one, zero, Type::Int);
                mix(self, x)
            }
            Type::Float | Type::Double => {
                // -0.0 hashes like 0.0.
                let d = if t == Type::Float { self.emit(Type::Double, Op::Convert(v[0])) } else { v[0] };
                let z = self.constant(Type::Double, Const::Float(0.0));
                let is_zero = self.emit(Type::Bool, Op::Binary(BinOp::Eq, d, z));
                let d = self.select(is_zero, z, d, Type::Double);
                let bits = self.emit(Type::UInt64, Op::Bitcast(d));
                let x = self.emit(Type::Int, Op::Truncate(bits));
                mix(self, x)
            }
            _ if t.is_integer() => {
                let x = if t == Type::Int { v[0] } else { self.emit(Type::Int, Op::Truncate(v[0])) };
                mix(self, x)
            }
            Type::Enum(_) | Type::Pointer(_) => mix(self, v[0]),
            Type::Struct(id) => {
                let mut h = self.int(0);
                let mut at = 0;
                for f in &self.cx.info(id).fields {
                    let n = self.cx.count(f.ty);
                    if f.name.starts_with(crate::parser::LAZY) {
                        at += n;
                        continue;
                    }
                    let x = self.hash_key(f.ty, &v[at..at + n], span)?;
                    h = self.emit_call("rt:_tsHashCombine", vec![h, x], &[Type::Int])[0];
                    at += n;
                }
                h
            }
            _ => return Err(unsupported(span, &format!("dictionary keys of type '{t}'"))),
        })
    }

    /// `[k: v, ...]`.
    pub(super) fn dict_literal(&mut self, t: Type, pairs: &'a [(Expr, Expr)]) -> Result<Vec<Value>> {
        if pairs.is_empty() {
            return Ok(vec![self.constant(t, Const::Int(0))]);
        }
        let kind = self.cx.dict_kind(t);
        let (kt, _) = t.dict_types().unwrap();
        let mut vals = Vec::new();
        for (k, v) in pairs {
            let kv = self.expr(k)?;
            let vv = self.expr(v)?;
            vals.push((k.span, kv, vv));
        }
        let n = self.int(pairs.len() as i128);
        let null = self.constant(t, Const::Int(0));
        let no = self.boolean(false);
        let d = self.emit_call(&build_name(kind), vec![n, null, no], &[t])[0];
        for (span, kv, vv) in vals {
            let h = self.hash_key(kt, &kv, span)?;
            let mut a = vec![d, h];
            a.extend(&kv);
            let at = self.emit_call(&find_name(kind), a, &[Type::Int])[0];
            let zero = self.int(0);
            let fresh = self.emit(Type::Bool, Op::Binary(BinOp::Lt, at, zero));
            self.emit_void(Op::Check(fresh, DUPLICATE_MSG.into()));
            let mut a = vec![d, h];
            a.extend(kv);
            a.extend(vv);
            self.emit_call(&add_name(kind), a, &[]);
        }
        Ok(vec![d])
    }

    /// Looks `key` (borrowed) up in `d` (borrowed): the entry's index or -1.
    fn dict_find(&mut self, t: Type, d: Value, key: &[Value], span: Span) -> Result<(Value, Value)> {
        let kind = self.cx.dict_kind(t);
        let (kt, _) = t.dict_types().unwrap();
        let h = self.hash_key(kt, key, span)?;
        let mut a = vec![d, h];
        a.extend(key);
        Ok((self.emit_call(&find_name(kind), a, &[Type::Int])[0], h))
    }

    /// The value leaves of entry `i` (not retained).
    fn dict_value(&mut self, t: Type, d: Value, i: Value) -> Vec<Value> {
        let (_, vt) = t.dict_types().unwrap();
        let (nk, _, esize) = self.cx.dict_shape(t);
        let e = self.entry_addr(d, i, esize);
        let tys = self.cx.leaves(vt).unwrap_or_default();
        tys.iter().enumerate().map(|(j, lt)| self.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * (nk + j) as u32))).collect()
    }

    /// `d[key]` (an optional value) and `d[key, default: x]`.
    pub(super) fn dict_get(
        &mut self,
        e: &Expr,
        base: &'a Expr,
        key: &'a Expr,
        dflt: Option<&'a Expr>,
    ) -> Result<Vec<Value>> {
        let t = base.ty;
        let d = self.one(base)?;
        let k = self.expr(key)?;
        let (i, _) = self.dict_find(t, d, &k, key.span)?;
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        let (join, ps) = self.join_block(&tys);
        let zero = self.int(0);
        let found = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        let (some, none) = (self.new_block(), self.new_block());
        self.branch(found, some, none);
        self.enter(some);
        let v = self.dict_value(t, d, i);
        self.retain(&v);
        let v = if dflt.is_some() { v } else { self.opt_some(e.ty, v) };
        self.jump_with(join, v);
        self.enter(none);
        let z = match dflt {
            Some(x) => self.expr(x)?,
            None => self.zeros(&tys),
        };
        self.jump_with(join, z);
        self.enter(join);
        self.release(&k);
        self.release(&[d]);
        Ok(ps)
    }

    /// `d[key, default: x]` as storage: the entry is added first if
    /// missing.
    pub(super) fn dict_default_place(
        &mut self,
        base: &'a Expr,
        key: &'a Expr,
        dflt: &'a Expr,
        tys: Vec<Type>,
    ) -> Result<Place> {
        let k = self.expr(key)?;
        // `a.map[1, default: a]`: the value is `a` as it was before.
        let before = if reads_root(base, dflt) { Some(self.expr(dflt)?) } else { None };
        let pb = self.place(base)?;
        let dflt = before.map_or(Missing::Value(dflt), Missing::Ready);
        let place = self.entry_of(pb, base.ty, &k, dflt, key.span)?;
        Ok(Place { tys, ..place })
    }

    /// The value in `d[key]!`, or `d[key]?` if not `forced`, as storage.
    pub(super) fn dict_value_place(&mut self, base: &'a Expr, key: &'a Expr, forced: bool) -> Result<Place> {
        let k = self.expr(key)?;
        let pb = self.place(base)?;
        let d = self.read_place(&pb)[0];
        let (i, _) = self.dict_find(base.ty, d, &k, key.span)?;
        let zero = self.int(0);
        let found = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        self.need_value(found, forced, &pb, &k);
        self.entry_of(pb, base.ty, &k, Missing::Zeros, key.span)
    }

    /// The value for key `k` in the dictionary (of type `t`) in `pb`. If there
    /// is none, it is `dflt`.
    pub(super) fn entry_of(&mut self, pb: Place, t: Type, k: &[Value], dflt: Missing<'a>, span: Span) -> Result<Place> {
        let kind = self.cx.dict_kind(t);
        let (nk, _, esize) = self.cx.dict_shape(t);
        let tys = self.cx.leaves(t.dict_types().unwrap().1).expect("a value");
        let d = self.read_place(&pb)[0];
        let yes = self.boolean(true);
        let d = self.emit_call(&unique_name(kind), vec![d, yes], &[t])[0];
        self.write_place(&pb, vec![d]);
        let (i, h) = self.dict_find(t, d, k, span)?;
        let (join, ps) = self.join_block(&[Type::Int]);
        let zero = self.int(0);
        let found = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        let add = self.new_block();
        if let Missing::Ready(unused) = &dflt {
            let drop = self.new_block();
            self.branch(found, drop, add);
            self.enter(drop);
            self.release(unused);
            self.jump_with(join, vec![i]);
        } else {
            self.terminate(Terminator::Branch(
                found,
                Target { block: join, args: vec![i] },
                Target { block: add, args: vec![] },
            ));
        }
        self.enter(add);
        let v = match dflt {
            Missing::Value(e) => self.expr(e)?,
            Missing::Ready(v) => v,
            Missing::Zeros => self.zeros(&tys),
        };
        let mut a = vec![d, h];
        a.extend(k);
        a.extend(v);
        self.retain(k);
        self.emit_call(&add_name(kind), a, &[]);
        let used = self.emit(Type::Int, Op::Load(d, USED));
        let one = self.int(1);
        let last = self.emit(Type::Int, Op::Binary(BinOp::WSub, used, one));
        self.jump_with(join, vec![last]);
        self.enter(join);
        let addr = self.entry_addr(d, ps[0], esize);
        let keep = match pb.root {
            Root::Mem { keep, .. } => keep,
            Root::Var(_) => None,
        };
        let within = Some(std::rc::Rc::new(Within::Dict { base: pb, t, key: k.to_vec(), span }));
        Ok(Place {
            root: Root::Mem { addr, header: ENTRIES + 16 + 8 * nk as u32, keep, offsets: None, frozen: false, within },
            offset: 0,
            tys,
        })
    }

    /// `d[key] = value` (an optional: `nil` removes the entry).
    pub(super) fn dict_assign(&mut self, base: &'a Expr, key: &'a Expr, value: &'a Expr) -> Result<()> {
        let v = self.expr(value)?;
        let k = self.expr(key)?;
        let (join, _) = self.join_block(&[]);
        let (set, remove) = (self.new_block(), self.new_block());
        let (has, payload) = self.opt_parts(value.ty, &v);
        self.branch(has, set, remove);
        self.enter(set);
        let old = self.dict_set(base, &k, payload, key.span)?;
        self.release(&old);
        self.jump(join);
        self.enter(remove);
        let old = self.dict_remove(base, &k, key.span)?;
        self.release(&old);
        self.jump(join);
        self.enter(join);
        self.release(&k);
        Ok(())
    }

    /// Stores owned `v` for `key` (borrowed); returns the old value as an
    /// optional (owned).
    fn dict_set(&mut self, base: &'a Expr, k: &[Value], v: Vec<Value>, span: Span) -> Result<Vec<Value>> {
        let t = base.ty;
        let kind = self.cx.dict_kind(t);
        let (_, vt) = t.dict_types().unwrap();
        let (nk, _, esize) = self.cx.dict_shape(t);
        let pb = self.place(base)?;
        let d = self.read_place(&pb)[0];
        let yes = self.boolean(true);
        let d = self.emit_call(&unique_name(kind), vec![d, yes], &[t])[0];
        let (i, h) = self.dict_find(t, d, k, span)?;
        let ot = Type::optional(vt);
        let otys = self.cx.leaves_at(ot, span)?;
        let (join, ps) = self.join_block(&otys);
        let zero = self.int(0);
        let found = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        let (replace, add) = (self.new_block(), self.new_block());
        self.branch(found, replace, add);
        self.enter(replace);
        let old = self.dict_value(t, d, i);
        let e = self.entry_addr(d, i, esize);
        for (j, x) in v.iter().enumerate() {
            self.emit_void(Op::Store(e, *x, ENTRIES + 16 + 8 * (nk + j) as u32));
        }
        let o = self.opt_some(ot, old);
        self.jump_with(join, o);
        self.enter(add);
        self.retain(k);
        let mut a = vec![d, h];
        a.extend(k);
        a.extend(v);
        self.emit_call(&add_name(kind), a, &[]);
        let z = self.zeros(&otys);
        self.jump_with(join, z);
        self.enter(join);
        self.write_place(&pb, vec![d]);
        self.end_place(&pb);
        Ok(ps)
    }

    /// Removes `key` (borrowed); returns its value as an optional (owned).
    fn dict_remove(&mut self, base: &'a Expr, k: &[Value], span: Span) -> Result<Vec<Value>> {
        let t = base.ty;
        let kind = self.cx.dict_kind(t);
        let (_, vt) = t.dict_types().unwrap();
        let (nk, _, esize) = self.cx.dict_shape(t);
        let ot = Type::optional(vt);
        let otys = self.cx.leaves_at(ot, span)?;
        let pb = self.place(base)?;
        let d = self.read_place(&pb)[0];
        let (i, h) = self.dict_find(t, d, k, span)?;
        let (join, ps) = self.join_block(&otys);
        let zero = self.int(0);
        let found = self.emit(Type::Bool, Op::Binary(BinOp::Ge, i, zero));
        let (hit, miss) = (self.new_block(), self.new_block());
        self.branch(found, hit, miss);
        self.enter(miss);
        let z = self.zeros(&otys);
        self.jump_with(join, z);
        self.enter(hit);
        let no = self.boolean(false);
        let d2 = self.emit_call(&unique_name(kind), vec![d, no], &[t])[0];
        self.write_place(&pb, vec![d2]);
        let mut a = vec![d2, h];
        a.extend(k);
        let i = self.emit_call(&find_name(kind), a, &[Type::Int])[0];
        let e = self.entry_addr(d2, i, esize);
        let kl = self.cx.leaves(t.dict_types().unwrap().0).unwrap_or_default();
        let ek: Vec<Value> =
            kl.iter().enumerate().map(|(j, lt)| self.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * j as u32))).collect();
        self.release(&ek);
        let v = self.dict_value(t, d2, i);
        self.emit_void(Op::Store(e, zero, ENTRIES + 8));
        let c = self.emit(Type::Int, Op::Load(d2, COUNT));
        let one = self.int(1);
        let c1 = self.emit(Type::Int, Op::Binary(BinOp::WSub, c, one));
        self.emit_void(Op::Store(d2, c1, COUNT));
        let _ = nk;
        let o = self.opt_some(ot, v);
        self.jump_with(join, o);
        self.enter(join);
        self.end_place(&pb);
        Ok(ps)
    }

    /// `removeValue(forKey:)`, `updateValue(_:forKey:)` and `removeAll()`.
    pub(super) fn dict_call(
        &mut self,
        e: &'a Expr,
        name: &str,
        callee: &'a Callee,
        args: &'a [Arg],
    ) -> Result<Vec<Value>> {
        let Callee::Method(recv, _, _) = callee else {
            // `[K: V]()`
            return Ok(vec![self.constant(e.ty, Const::Int(0))]);
        };
        match name {
            "Dict.removeAll" => {
                let pl = self.place(recv)?;
                let null = self.constant(recv.ty, Const::Int(0));
                self.assign(&pl, vec![null]);
                self.end_place(&pl);
                Ok(vec![])
            }
            "Dict.removeValue" => {
                let k = self.expr(&args[0].value)?;
                let r = self.dict_remove(recv, &k, e.span)?;
                self.release(&k);
                Ok(r)
            }
            "Dict.updateValue" => {
                let v = self.expr(&args[0].value)?;
                let k = self.expr(&args[1].value)?;
                let r = self.dict_set(recv, &k, v, e.span)?;
                self.release(&k);
                Ok(r)
            }
            _ => Err(unsupported(e.span, &format!("'{}'", name.trim_start_matches("Dict.")))),
        }
    }

    /// Runs `body` with each live entry's index.
    fn dict_entries(&mut self, t: Type, d: Value, mut body: impl FnMut(&mut Self, Value) -> Result<()>) -> Result<()> {
        let (_, _, esize) = self.cx.dict_shape(t);
        let n = self.load_or_zero(d, USED);
        self.for_index(n, |b, i| {
            let e = b.entry_addr(d, i, esize);
            let live = b.emit(Type::Int, Op::Load(e, ENTRIES + 8));
            let zero = b.int(0);
            let is = b.emit(Type::Bool, Op::Binary(BinOp::Ne, live, zero));
            let (go, next) = (b.new_block(), b.new_block());
            b.branch(is, go, next);
            b.enter(go);
            body(b, i)?;
            b.jump(next);
            b.enter(next);
            Ok(())
        })
    }

    /// `count`, `isEmpty`, `keys` and `values`.
    pub(super) fn dict_member(&mut self, e: &Expr, base: &'a Expr, name: &str) -> Result<Vec<Value>> {
        let t = base.ty;
        let d = self.one(base)?;
        let out = match name {
            "count" => vec![self.load_or_zero(d, COUNT)],
            "isEmpty" => {
                let n = self.load_or_zero(d, COUNT);
                let zero = self.int(0);
                vec![self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero))]
            }
            "keys" | "values" => {
                let at = e.ty;
                let (nk, _, esize) = self.cx.dict_shape(t);
                let (kt, vt) = t.dict_types().unwrap();
                let (ct, first) = if name == "keys" { (kt, 0) } else { (vt, nk) };
                let tys = self.cx.leaves_at(ct, e.span)?;
                self.hidden += 1;
                let res = format!("$col{}", self.hidden);
                self.declare_ty(&res, at);
                let empty = self.constant(at, Const::Int(0));
                self.write_var(&res, vec![empty]);
                self.dict_entries(t, d, |b, i| {
                    let a = b.entry_addr(d, i, esize);
                    let v: Vec<Value> = tys
                        .iter()
                        .enumerate()
                        .map(|(j, lt)| b.emit(*lt, Op::Load(a, ENTRIES + 16 + 8 * (first + j) as u32)))
                        .collect();
                    b.retain(&v);
                    let cur = b.read_var(&res)[0];
                    let r = b.push(at, cur, &v);
                    b.write_var(&res, vec![r]);
                    Ok(())
                })?;
                self.read_var(&res)
            }
            _ => return Err(unsupported(e.span, &format!("the dictionary member '{name}'"))),
        };
        self.release(&[d]);
        Ok(out)
    }

    /// `for (k, v) in d`: the loop holds the table.
    pub(super) fn dict_for_each(
        &mut self,
        vars: &'a [Option<(String, Span)>],
        tuple: bool,
        seq: &'a Expr,
        body: &'a crate::ast::Block,
        elem: Type,
    ) -> Result<()> {
        let t = seq.ty;
        let (_, _, esize) = self.cx.dict_shape(t);
        let label = self.pending_label.take();
        let a = self.expr(seq)?;
        self.push_scope();
        self.hidden += 1;
        let held = format!("$d{}", self.hidden);
        self.declare_ty(&held, t);
        self.write_var(&held, a.clone());
        self.own(&held);
        let d = a[0];
        let n = self.load_or_zero(d, USED);
        let counter = format!("$i{}", self.hidden);
        self.declare_ty(&counter, Type::Int);
        let zero = self.int(0);
        self.write_var(&counter, vec![zero]);
        let depth = self.defers.len();
        let (head, check, body_b, next, exit) =
            (self.new_block(), self.new_block(), self.new_block(), self.new_block(), self.new_block());
        self.jump(head);
        self.switch_to(head);
        let i = self.read_var(&counter)[0];
        let more = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
        self.branch(more, check, exit);
        self.enter(check);
        let en = self.entry_addr(d, i, esize);
        let live = self.emit(Type::Int, Op::Load(en, ENTRIES + 8));
        let is = self.emit(Type::Bool, Op::Binary(BinOp::Ne, live, zero));
        self.branch(is, body_b, next);
        self.enter(body_b);
        self.push_scope();
        let tys = self.cx.leaves(elem).unwrap_or_default();
        let v: Vec<Value> =
            tys.iter().enumerate().map(|(j, lt)| self.emit(*lt, Op::Load(en, ENTRIES + 16 + 8 * j as u32))).collect();
        let parts: Vec<Type> =
            if tuple { elem.tuple_elems().unwrap().into_iter().map(|e| e.1).collect() } else { vec![elem] };
        let mut at = 0;
        for (var, pt) in vars.iter().zip(parts) {
            let k = self.cx.count(pt);
            if let Some((name, span)) = var {
                self.declare(name, pt, *span)?;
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

    /// `a == b` for dictionaries (borrowed).
    pub(super) fn dicts_equal(&mut self, t: Type, a: Value, b: Value, span: Span) -> Result<Value> {
        let (kt, vt) = t.dict_types().unwrap();
        let (nk, _, esize) = self.cx.dict_shape(t);
        let kl = self.cx.leaves_at(kt, span)?;
        let (na, nb) = (self.load_or_zero(a, COUNT), self.load_or_zero(b, COUNT));
        self.hidden += 1;
        let var = format!("$deq{}", self.hidden);
        self.declare_ty(&var, Type::Bool);
        let same = self.emit(Type::Bool, Op::Binary(BinOp::Eq, na, nb));
        self.write_var(&var, vec![same]);
        let mut failed = None;
        self.dict_entries(t, a, |s, i| {
            let still = s.read_var(&var)[0];
            let (cmp, done) = (s.new_block(), s.new_block());
            s.branch(still, cmp, done);
            s.enter(cmp);
            let e = s.entry_addr(a, i, esize);
            let k: Vec<Value> =
                kl.iter().enumerate().map(|(j, lt)| s.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * j as u32))).collect();
            let (j, _) = s.dict_find(t, b, &k, span)?;
            let zero = s.int(0);
            let found = s.emit(Type::Bool, Op::Binary(BinOp::Ge, j, zero));
            let (both, no) = (s.new_block(), s.new_block());
            s.branch(found, both, no);
            s.enter(no);
            let f = s.boolean(false);
            s.write_var(&var, vec![f]);
            s.jump(done);
            s.enter(both);
            let x = s.dict_value(t, a, i);
            let y = s.dict_value(t, b, j);
            match s.equal(vt, &x, &y, span) {
                Ok(eq) => s.write_var(&var, vec![eq]),
                Err(d) => failed = Some(d),
            }
            s.jump(done);
            s.enter(done);
            Ok(())
        })?;
        let _ = nk;
        if let Some(d) = failed {
            return Err(d);
        }
        Ok(self.read_var(&var)[0])
    }

    /// Prints `[k: v, ...]`, or `[:]` when empty.
    pub(super) fn print_dict(&mut self, t: Type, d: Value, span: Span) -> Result<()> {
        let (kt, vt) = t.dict_types().unwrap();
        let (nk, nv, esize) = self.cx.dict_shape(t);
        let kl = self.cx.leaves_at(kt, span)?;
        let vl = self.cx.leaves_at(vt, span)?;
        let n = self.load_or_zero(d, COUNT);
        let zero = self.int(0);
        let empty = self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero));
        let (none, some, end) = (self.new_block(), self.new_block(), self.new_block());
        self.branch(empty, none, some);
        self.enter(none);
        self.text("[:]");
        self.jump(end);
        self.enter(some);
        self.text("[");
        self.hidden += 1;
        let first = format!("$first{}", self.hidden);
        self.declare_ty(&first, Type::Bool);
        let yes = self.boolean(true);
        self.write_var(&first, vec![yes]);
        self.dict_entries(t, d, |b, i| {
            let f = b.read_var(&first)[0];
            let (sep, go) = (b.new_block(), b.new_block());
            b.branch(f, go, sep);
            b.enter(sep);
            b.text(", ");
            b.jump(go);
            b.enter(go);
            let no = b.boolean(false);
            b.write_var(&first, vec![no]);
            let e = b.entry_addr(d, i, esize);
            let k: Vec<Value> =
                kl.iter().enumerate().map(|(j, lt)| b.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * j as u32))).collect();
            b.print_leaves(kt, &k, true, span)?;
            b.text(": ");
            let v: Vec<Value> = vl
                .iter()
                .enumerate()
                .map(|(j, lt)| b.emit(*lt, Op::Load(e, ENTRIES + 16 + 8 * (nk + j) as u32)))
                .collect();
            b.print_leaves(vt, &v, true, span)
        })?;
        let _ = nv;
        self.text("]");
        self.jump(end);
        self.enter(end);
        Ok(())
    }
}
