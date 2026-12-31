//! The optimizer with a memory: optimized tinyIR per function, kept
//! between builds, so that rebuilding a program after an edit optimizes
//! only the functions the edit affects.
//!
//! [`opt::optimize`] works in rounds: every function is simplified, then
//! twice more after calls of small functions are inlined. What a round
//! makes of a function depends on what the round before made of it and of
//! the small functions it calls, and on nothing else. So each round has a
//! key per function:
//!
//! * round 0: a hash of the function as it was lowered;
//! * round n + 1: its key for round n, and for each function it calls then,
//!   that function's key for round n if its calls may be replaced by its
//!   body, or else just the fact that they may not.
//!
//! The cache maps the keys of the first two rounds to what the next round's
//! keys need (whether the function is small, and what it calls), and those
//! of the last round to the optimized function. Editing the body of a
//! function that is never inlined therefore leaves its callers' keys as
//! they were.
//!
//! **Types.** tinyIR's types refer to tables (of the program's nominal and
//! structural types) by numbers that change between builds: `Class(7)` may
//! be another class once a declaration is added. So functions are written
//! with *labels* in place of types: hashes of what a type is (its name, or
//! its structure), which are read back as this build's numbers. Reusing a
//! function is right even if a label's meaning changed, because the
//! optimizer only ever compares types: two functions that differ in
//! nothing but the names of their types are optimized alike. What it takes
//! is that different types have different labels within a build, which
//! [`Labels::new`] checks.

use super::opt;
use super::*;
use crate::ast::{Composite, StructId, TyId, Type};
use std::collections::BTreeSet;
use std::hash::Hasher;
use std::path::Path;

/// 128 bits: two independently seeded hashes.
type Key = [u8; 16];

fn hash(bytes: &[u8]) -> Key {
    let mut out = [0; 16];
    for (i, half) in out.chunks_mut(8).enumerate() {
        let mut h = std::collections::hash_map::DefaultHasher::new();
        h.write_u8(i as u8);
        h.write(bytes);
        half.copy_from_slice(&h.finish().to_le_bytes());
    }
    out
}

/// What the cache knows about a function after a round (but the last).
#[derive(Clone, Default)]
struct Summary {
    /// Whether calls of it may be replaced by its body.
    inlinable: bool,
    calls: Vec<String>,
}

impl Summary {
    fn of(f: &Function) -> Self {
        let mut calls = BTreeSet::new();
        for inst in f.blocks.iter().flat_map(|b| &b.insts) {
            if let Op::Call(c, _) = &inst.op {
                calls.insert(c.as_str());
            }
        }
        Summary { inlinable: opt::inlinable(f), calls: calls.into_iter().map(str::to_string).collect() }
    }
}

/// How many functions a build had, and how many of them it took from the
/// cache.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Reused {
    pub reused: usize,
    pub total: usize,
}

/// [`opt::optimize_program`], with the results of earlier builds in the file
/// `path`. `salt` identifies the compiler: another compiler's results are
/// not used. The file keeps the functions of the latest build.
pub fn optimize(m: &mut Module, path: &Path, salt: &[u8]) -> Reused {
    opt::remove_unused_functions(m);
    let total = m.funcs.len();
    let index: FastMap<&str, usize> = m.funcs.iter().enumerate().map(|(i, f)| (f.name.as_str(), i)).collect();
    let labels = Labels::new();
    let (Some(labels), true) = (labels, index.len() == total) else {
        opt::optimize_program(m);
        return Reused { reused: 0, total };
    };
    let mut store = Store::load(path, salt);
    let raw = &m.funcs;
    let all: Vec<usize> = (0..total).collect();
    let mut keys: Vec<Key> = opt::map_parallel(&all, |&i| hash(&encode(&raw[i], &labels)));

    // The functions as each round left them, where they were needed.
    let mut rounds: [Vec<Option<Function>>; opt::ROUNDS - 1] = std::array::from_fn(|_| vec![None; total]);
    let mut summaries: Vec<Vec<Summary>> = Vec::new();
    for round in 0..opt::ROUNDS - 1 {
        let known: Vec<Option<Summary>> = keys.iter().map(|k| store.summary(round, k)).collect();
        let missing: Vec<usize> = all.iter().copied().filter(|i| known[*i].is_none()).collect();
        run_round(raw, &index, &summaries, &mut rounds, round, &missing);
        let summary: Vec<Summary> = known
            .into_iter()
            .enumerate()
            .map(|(i, s)| s.unwrap_or_else(|| Summary::of(rounds[round][i].as_ref().expect("the round ran"))))
            .collect();
        for (k, s) in keys.iter().zip(&summary) {
            store.put_summary(round, k, s);
        }
        keys = (0..total)
            .map(|i| {
                let mut w = Writer::default();
                w.bytes(&keys[i]);
                for c in &summary[i].calls {
                    w.str(c);
                    match index.get(c.as_str()).filter(|j| summary[**j].inlinable) {
                        Some(j) => {
                            w.u64(1);
                            w.bytes(&keys[*j]);
                        }
                        None => w.u64(0),
                    }
                }
                hash(&w.0)
            })
            .collect();
        summaries.push(summary);
    }

    // The last round: from the cache, or run now.
    let last = opt::ROUNDS - 1;
    let mut done: Vec<Option<Function>> =
        opt::map_parallel(&all, |&i| decode(store.body(&keys[i])?, &labels).filter(|f| f.name == raw[i].name));
    let missing: Vec<usize> = all.iter().copied().filter(|i| done[*i].is_none()).collect();
    let mut made = compute(raw, &index, &summaries, &mut rounds, last, &missing);
    made.iter_mut().for_each(opt::finish);
    let bytes = opt::map_parallel(&made, |f| encode(f, &labels));
    store.finish(path, salt, &keys, missing.iter().copied().zip(bytes).collect());
    for (i, f) in missing.iter().zip(made) {
        done[*i] = Some(f);
    }
    let old = std::mem::replace(&mut m.funcs, done.into_iter().map(|f| f.expect("cached or made")).collect());
    // Freeing a big program's functions takes a while; nothing waits for it.
    std::thread::spawn(move || drop((old, rounds)));
    opt::remove_unused_functions(m);
    Reused { reused: total - missing.len(), total }
}

/// Makes sure `rounds[round]` has the functions `wanted`.
fn run_round(
    raw: &[Function],
    index: &FastMap<&str, usize>,
    summaries: &[Vec<Summary>],
    rounds: &mut [Vec<Option<Function>>],
    round: usize,
    wanted: &[usize],
) {
    let wanted: Vec<usize> = wanted.iter().copied().filter(|i| rounds[round][*i].is_none()).collect();
    let made = compute(raw, index, summaries, rounds, round, &wanted);
    for (i, f) in wanted.into_iter().zip(made) {
        rounds[round][i] = Some(f);
    }
}

/// The functions `wanted` as `round` leaves them.
fn compute(
    raw: &[Function],
    index: &FastMap<&str, usize>,
    summaries: &[Vec<Summary>],
    rounds: &mut [Vec<Option<Function>>],
    round: usize,
    wanted: &[usize],
) -> Vec<Function> {
    if wanted.is_empty() {
        return Vec::new();
    }
    let Some(before) = round.checked_sub(1) else {
        return opt::map_parallel(wanted, |&i| {
            let mut f = raw[i].clone();
            opt::simplify(&mut f);
            f
        });
    };
    // What it starts from: the functions, and the small ones they call, as
    // the round before left them.
    let summary = &summaries[before];
    let mut needed: BTreeSet<usize> = wanted.iter().copied().collect();
    for &i in wanted {
        let callees = summary[i].calls.iter().filter_map(|c| index.get(c.as_str()).copied());
        needed.extend(callees.filter(|j| summary[*j].inlinable));
    }
    run_round(raw, index, summaries, rounds, before, &Vec::from_iter(needed));
    let start = &rounds[before];
    let small = |name: &str| start[*index.get(name)?].as_ref().filter(|g| opt::inlinable(g));
    opt::map_parallel(wanted, |&i| {
        let mut f = start[i].clone().expect("the round before ran");
        opt::inline(&mut f, &small);
        opt::simplify(&mut f);
        f
    })
}

// ---- types --------------------------------------------------------------

/// Names for this build's types that mean the same in every build.
struct Labels {
    structs: Vec<Key>,
    composites: Vec<Key>,
    /// The types by label.
    types: FastMap<Key, Type>,
}

impl Labels {
    /// Labels every type of the program; `None` in the (all but impossible)
    /// case that two get the same one.
    fn new() -> Option<Self> {
        let mut l = Labels { structs: Vec::new(), composites: Vec::new(), types: FastMap::default() };
        let mut same_name: FastMap<String, u64> = FastMap::default();
        crate::ast::STRUCT_NAMES.with(|names| {
            for name in names.borrow().iter() {
                let nth = same_name.entry(name.clone()).or_default();
                let mut w = Writer::default();
                w.str(name);
                w.u64(*nth);
                *nth += 1;
                l.structs.push(hash(&w.0));
            }
        });
        // A structural type's parts were interned before it.
        for (_, c) in crate::ast::composites() {
            let mut w = Writer::default();
            match &c {
                Composite::Optional(t) => {
                    w.u64(0);
                    l.write(&mut w, *t);
                }
                Composite::Tuple(elems) => {
                    w.u64(1);
                    for (name, t) in elems {
                        w.u64(name.is_some() as u64);
                        w.str(name.as_deref().unwrap_or_default());
                        l.write(&mut w, *t);
                    }
                }
                Composite::Array(t) => {
                    w.u64(2);
                    l.write(&mut w, *t);
                }
                Composite::Dict(k, v) => {
                    w.u64(3);
                    l.write(&mut w, *k);
                    l.write(&mut w, *v);
                }
                Composite::Func(params, ret, throws, is_async, error) => {
                    w.u64(4 | (*throws as u64) << 3 | (*is_async as u64) << 4 | (error.is_some() as u64) << 5);
                    error.iter().for_each(|t| l.write(&mut w, *t));
                    l.write(&mut w, *ret);
                    params.iter().for_each(|t| l.write(&mut w, *t));
                }
                Composite::Existential(protocols) => {
                    w.u64(5);
                    protocols.iter().for_each(|p| w.str(p));
                }
                Composite::Pointer(t, mutable) => {
                    w.u64(6 | (*mutable as u64) << 3);
                    l.write(&mut w, *t);
                }
                Composite::InOut(t) => {
                    w.u64(7);
                    l.write(&mut w, *t);
                }
            }
            l.composites.push(hash(&w.0));
        }
        let structs = (0..l.structs.len() as u32).map(StructId);
        let nominal = structs.flat_map(|id| [Type::Struct(id), Type::Class(id), Type::Enum(id)]);
        let structural = crate::ast::composites().into_iter().map(|(id, c)| match c {
            Composite::Optional(_) => Type::Optional(id),
            Composite::Tuple(_) => Type::Tuple(id),
            Composite::Array(_) => Type::Array(id),
            Composite::Dict(..) => Type::Dict(id),
            Composite::Func(..) => Type::Func(id),
            Composite::Existential(_) => Type::Existential(id),
            Composite::Pointer(..) | Composite::InOut(_) => Type::Pointer(id),
        });
        for t in SIMPLE_TYPES.into_iter().chain(nominal).chain(structural) {
            let mut w = Writer::default();
            l.write(&mut w, t);
            if l.types.insert(hash(&w.0), t).is_some() {
                return None;
            }
        }
        Some(l)
    }

    fn write(&self, w: &mut Writer, t: Type) {
        if let Type::Struct(id) | Type::Class(id) | Type::Enum(id) = t
            && id.0 as usize >= self.structs.len()
        {
            // Part of a structural type left from a program this process
            // checked earlier, which had more types.
            w.u64(4);
            w.u64(matches!(t, Type::Class(_)) as u64 | (matches!(t, Type::Enum(_)) as u64) << 1);
            return w.u64(id.0 as u64);
        }
        let nominal = |id: StructId| &self.structs[id.0 as usize];
        let structural = |id: TyId| &self.composites[id.0 as usize];
        let (tag, label) = match t {
            Type::Struct(id) => (0, nominal(id)),
            Type::Class(id) => (1, nominal(id)),
            Type::Enum(id) => (2, nominal(id)),
            Type::Optional(id)
            | Type::Tuple(id)
            | Type::Array(id)
            | Type::Dict(id)
            | Type::Func(id)
            | Type::Existential(id)
            | Type::Pointer(id) => (3, structural(id)),
            _ => {
                let i = SIMPLE_TYPES.iter().position(|s| *s == t).expect("a simple type");
                return w.u64(5 + i as u64);
            }
        };
        w.u64(tag);
        w.bytes(label);
    }

    fn of(&self, t: Type) -> Key {
        let mut w = Writer::default();
        self.write(&mut w, t);
        hash(&w.0)
    }
}

/// The types without parts.
const SIMPLE_TYPES: [Type; 19] = [
    Type::Int,
    Type::Int8,
    Type::Int16,
    Type::Int32,
    Type::Int64,
    Type::UInt,
    Type::UInt8,
    Type::UInt16,
    Type::UInt32,
    Type::UInt64,
    Type::Float,
    Type::Double,
    Type::Bool,
    Type::String,
    Type::Character,
    Type::Void,
    Type::Object,
    Type::Nil,
    Type::Unknown,
];

// ---- functions as bytes --------------------------------------------------

/// Writes numbers in as few bytes as they need, 7 bits in each.
#[derive(Default)]
struct Writer(Vec<u8>);

impl Writer {
    fn bytes(&mut self, b: &[u8]) {
        self.0.extend_from_slice(b);
    }
    fn u64(&mut self, mut n: u64) {
        while n >= 0x80 {
            self.0.push(n as u8 | 0x80);
            n >>= 7;
        }
        self.0.push(n as u8);
    }
    fn len(&mut self, n: usize) {
        self.u64(n as u64);
    }
    fn str(&mut self, s: &str) {
        self.len(s.len());
        self.bytes(s.as_bytes());
    }
    fn value(&mut self, v: Value) {
        self.u64(v.0 as u64);
    }
    fn values(&mut self, vs: &[Value]) {
        self.len(vs.len());
        vs.iter().for_each(|v| self.value(*v));
    }
    fn target(&mut self, t: &Target) {
        self.u64(t.block.0 as u64);
        self.values(&t.args);
    }
}

/// Reads what a [`Writer`] wrote; `None` at the end or for bytes it cannot
/// have written.
struct Reader<'a>(&'a [u8]);

impl<'a> Reader<'a> {
    fn bytes(&mut self, n: usize) -> Option<&'a [u8]> {
        let (b, rest) = self.0.split_at_checked(n)?;
        self.0 = rest;
        Some(b)
    }
    fn key(&mut self) -> Option<Key> {
        self.bytes(16)?.try_into().ok()
    }
    fn u64(&mut self) -> Option<u64> {
        let mut n = 0;
        for shift in (0..64).step_by(7) {
            let (b, rest) = self.0.split_first()?;
            self.0 = rest;
            n |= ((b & 0x7F) as u64) << shift;
            if b & 0x80 == 0 {
                return Some(n);
            }
        }
        None
    }
    fn u32(&mut self) -> Option<u32> {
        self.u64()?.try_into().ok()
    }
    /// A number of things that take at least a byte each.
    fn len(&mut self) -> Option<usize> {
        self.u64().map(|n| n as usize).filter(|n| *n <= self.0.len())
    }
    fn str(&mut self) -> Option<String> {
        let n = self.len()?;
        String::from_utf8(self.bytes(n)?.to_vec()).ok()
    }
    fn value(&mut self) -> Option<Value> {
        self.u32().map(Value)
    }
    fn many<T>(&mut self, mut one: impl FnMut(&mut Self) -> Option<T>) -> Option<Vec<T>> {
        (0..self.len()?).map(|_| one(self)).collect()
    }
    fn values(&mut self) -> Option<Vec<Value>> {
        self.many(Self::value)
    }
    fn target(&mut self) -> Option<Target> {
        Some(Target { block: BlockId(self.u32()?), args: self.values()? })
    }
}

/// `f` as bytes: the labels of the types it uses, then its parts, with
/// types by their place in that list. Different functions have different
/// bytes.
fn encode(f: &Function, labels: &Labels) -> Vec<u8> {
    let mut w = Writer::default();
    let mut used: Vec<Type> = Vec::new();
    let mut ty = |w: &mut Writer, t: Type| {
        let i = used.iter().position(|u| *u == t).unwrap_or_else(|| {
            used.push(t);
            used.len() - 1
        });
        w.len(i);
    };
    w.str(&f.name);
    for ts in [&f.params, &f.ret] {
        w.len(ts.len());
        ts.iter().for_each(|t| ty(&mut w, *t));
    }
    w.u64(f.next_value as u64);
    w.len(f.blocks.len());
    for b in &f.blocks {
        w.len(b.params.len());
        for (v, t) in &b.params {
            w.value(*v);
            ty(&mut w, *t);
        }
        w.len(b.insts.len());
        for inst in &b.insts {
            w.len(inst.results.len());
            for (v, t) in &inst.results {
                w.value(*v);
                ty(&mut w, *t);
            }
            encode_op(&mut w, &inst.op);
        }
        match &b.term {
            Terminator::Jump(t) => {
                w.u64(0);
                w.target(t);
            }
            Terminator::Branch(c, yes, no) => {
                w.u64(1);
                w.value(*c);
                w.target(yes);
                w.target(no);
            }
            Terminator::Return(vs) => {
                w.u64(2);
                w.values(vs);
            }
            Terminator::Trap(msg) => {
                w.u64(3);
                w.str(msg);
            }
            Terminator::Unreachable => w.u64(4),
        }
    }
    let mut frozen: Vec<(Value, Value)> = f.frozen.iter().map(|(v, o)| (*v, *o)).collect();
    frozen.sort();
    w.len(frozen.len());
    for (v, o) in frozen {
        w.value(v);
        w.value(o);
    }
    let mut out = Writer::default();
    out.len(used.len());
    used.iter().for_each(|t| out.bytes(&labels.of(*t)));
    out.bytes(&w.0);
    out.0
}

/// The function `encode` wrote, with this build's types; `None` if the
/// bytes are damaged or a type is not in this build.
fn decode(bytes: &[u8], labels: &Labels) -> Option<Function> {
    let mut r = Reader(bytes);
    let used: Vec<Type> = r.many(|r| labels.types.get(&r.key()?).copied())?;
    let ty = |r: &mut Reader| used.get(r.u64()? as usize).copied();
    let typed = |r: &mut Reader| Some((r.value()?, ty(r)?));
    let f = Function {
        name: r.str()?,
        params: r.many(ty)?,
        ret: r.many(ty)?,
        next_value: r.u32()?,
        blocks: r.many(|r| {
            Some(Block {
                params: r.many(typed)?,
                insts: r.many(|r| Some(Inst { results: r.many(typed)?, op: decode_op(r)? }))?,
                term: match r.u64()? {
                    0 => Terminator::Jump(r.target()?),
                    1 => Terminator::Branch(r.value()?, r.target()?, r.target()?),
                    2 => Terminator::Return(r.values()?),
                    3 => Terminator::Trap(r.str()?),
                    4 => Terminator::Unreachable,
                    _ => return None,
                },
            })
        })?,
        frozen: r.many(|r| Some((r.value()?, r.value()?)))?.into_iter().collect(),
    };
    r.0.is_empty().then_some(f)
}

const BIN_OPS: [BinOp; 25] = [
    BinOp::Add,
    BinOp::Sub,
    BinOp::Mul,
    BinOp::Div,
    BinOp::Rem,
    BinOp::Eq,
    BinOp::Ne,
    BinOp::Lt,
    BinOp::Le,
    BinOp::Gt,
    BinOp::Ge,
    BinOp::And,
    BinOp::Or,
    BinOp::BitAnd,
    BinOp::BitOr,
    BinOp::BitXor,
    BinOp::Shl,
    BinOp::Shr,
    BinOp::WAdd,
    BinOp::WSub,
    BinOp::WMul,
    BinOp::MShl,
    BinOp::MShr,
    BinOp::Identical,
    BinOp::NotIdentical,
];

fn encode_op(w: &mut Writer, op: &Op) {
    let mut tagged = |tag: u64, vs: &[Value]| {
        w.u64(tag);
        vs.iter().for_each(|v| w.value(*v));
    };
    match op {
        Op::Const(Const::Int(n)) => {
            w.u64(0);
            // Small numbers of either sign take few bytes.
            let z = ((n << 1) ^ (n >> 127)) as u128;
            w.u64(z as u64);
            w.u64((z >> 64) as u64);
        }
        Op::Const(Const::Float(x)) => {
            w.u64(1);
            w.bytes(&x.to_bits().to_le_bytes());
        }
        Op::Const(Const::Bool(b)) => w.u64(2 + *b as u64),
        Op::Binary(o, a, b) => {
            w.u64(4);
            w.len(BIN_OPS.iter().position(|x| x == o).expect("a binary operator"));
            w.value(*a);
            w.value(*b);
        }
        Op::Unary(UnaryOp::Neg, a) => tagged(5, &[*a]),
        Op::Unary(UnaryOp::Not, a) => tagged(6, &[*a]),
        Op::Unary(UnaryOp::BitNot, a) => tagged(7, &[*a]),
        Op::Convert(a) => tagged(8, &[*a]),
        Op::Truncate(a) => tagged(9, &[*a]),
        Op::Call(f, args) => {
            w.u64(10);
            w.str(f);
            w.values(args);
        }
        Op::FuncAddr(f) => {
            w.u64(11);
            w.str(f);
        }
        Op::CallIndirect(f, args) => {
            tagged(12, &[*f]);
            w.values(args);
        }
        Op::LoadGlobal(g) => {
            w.u64(13);
            w.str(g);
        }
        Op::StoreGlobal(g, v) => {
            tagged(14, &[*v]);
            w.str(g);
        }
        Op::StrConst(s) => {
            w.u64(15);
            w.str(s);
        }
        Op::Print(v) => tagged(16, &[*v]),
        Op::PrintStr(s) => {
            w.u64(17);
            w.str(s);
        }
        Op::Check(v, msg) => {
            tagged(18, &[*v]);
            w.str(msg);
        }
        Op::Load(a, off) => {
            tagged(19, &[*a]);
            w.u64(*off as u64);
        }
        Op::Store(a, v, off) => {
            tagged(20, &[*a, *v]);
            w.u64(*off as u64);
        }
        Op::MemorySize => tagged(21, &[]),
        Op::MemoryGrow(n) => tagged(22, &[*n]),
        Op::Bitcast(v) => tagged(23, &[*v]),
        Op::Take(v) => tagged(37, &[*v]),
        Op::WriteMem(a, n) => tagged(24, &[*a, *n]),
        Op::ReadMem(a, n) => tagged(25, &[*a, *n]),
        Op::ArgsSizes => tagged(26, &[]),
        Op::ArgsGet(a) => tagged(27, &[*a]),
        Op::FileOpen(a, b, c) => tagged(28, &[*a, *b, *c]),
        Op::FileRead(a, b, c) => tagged(29, &[*a, *b, *c]),
        Op::FileWrite(a, b, c) => tagged(30, &[*a, *b, *c]),
        Op::FileClose(a) => tagged(31, &[*a]),
        Op::FileRemove(a, b) => tagged(32, &[*a, *b]),
        Op::Now(clock) => {
            w.u64(33);
            w.u64(*clock as u64);
        }
        Op::AtomicLoad(a) => tagged(34, &[*a]),
        Op::AtomicAdd(a, n) => tagged(35, &[*a, *n]),
        Op::ThreadBase => tagged(36, &[]),
        Op::TrapMem(a, n) => tagged(38, &[*a, *n]),
    }
}

fn decode_op(r: &mut Reader) -> Option<Op> {
    Some(match r.u64()? {
        0 => {
            let z = r.u64()? as u128 | (r.u64()? as u128) << 64;
            Op::Const(Const::Int((z >> 1) as i128 ^ -((z & 1) as i128)))
        }
        1 => Op::Const(Const::Float(f64::from_bits(u64::from_le_bytes(r.bytes(8)?.try_into().ok()?)))),
        2 => Op::Const(Const::Bool(false)),
        3 => Op::Const(Const::Bool(true)),
        4 => Op::Binary(*BIN_OPS.get(r.u64()? as usize)?, r.value()?, r.value()?),
        5 => Op::Unary(UnaryOp::Neg, r.value()?),
        6 => Op::Unary(UnaryOp::Not, r.value()?),
        7 => Op::Unary(UnaryOp::BitNot, r.value()?),
        8 => Op::Convert(r.value()?),
        9 => Op::Truncate(r.value()?),
        10 => Op::Call(r.str()?, r.values()?),
        11 => Op::FuncAddr(r.str()?),
        12 => Op::CallIndirect(r.value()?, r.values()?),
        13 => Op::LoadGlobal(r.str()?),
        14 => {
            let v = r.value()?;
            Op::StoreGlobal(r.str()?, v)
        }
        15 => Op::StrConst(r.str()?),
        16 => Op::Print(r.value()?),
        17 => Op::PrintStr(r.str()?),
        18 => Op::Check(r.value()?, r.str()?),
        19 => Op::Load(r.value()?, r.u32()?),
        20 => Op::Store(r.value()?, r.value()?, r.u32()?),
        21 => Op::MemorySize,
        22 => Op::MemoryGrow(r.value()?),
        23 => Op::Bitcast(r.value()?),
        37 => Op::Take(r.value()?),
        24 => Op::WriteMem(r.value()?, r.value()?),
        25 => Op::ReadMem(r.value()?, r.value()?),
        26 => Op::ArgsSizes,
        27 => Op::ArgsGet(r.value()?),
        28 => Op::FileOpen(r.value()?, r.value()?, r.value()?),
        29 => Op::FileRead(r.value()?, r.value()?, r.value()?),
        30 => Op::FileWrite(r.value()?, r.value()?, r.value()?),
        31 => Op::FileClose(r.value()?),
        32 => Op::FileRemove(r.value()?, r.value()?),
        33 => Op::Now(r.u64()?.try_into().ok()?),
        34 => Op::AtomicLoad(r.value()?),
        35 => Op::AtomicAdd(r.value()?, r.value()?),
        36 => Op::ThreadBase,
        38 => Op::TrapMem(r.value()?, r.value()?),
        _ => return None,
    })
}

// ---- the file ------------------------------------------------------------

/// The cache file: a hash of the compiler's identity, then entries of a
/// kind (the round of a summary, or that of a body), a key, and bytes with
/// their length and a checksum. A damaged file reads as the entries before
/// the damage.
struct Store {
    data: Vec<u8>,
    /// Where each entry's bytes are in `data`.
    entries: FastMap<(u64, Key), std::ops::Range<usize>>,
    /// This build's entries, for the file it leaves.
    out: Writer,
    /// Whether any of them is not in the file.
    new: bool,
    count: usize,
}

const LAST: u64 = opt::ROUNDS as u64 - 1;

impl Store {
    fn load(path: &Path, salt: &[u8]) -> Self {
        let data = std::fs::read(path).unwrap_or_default();
        let mut entries = FastMap::default();
        let mut r = Reader(&data);
        if r.key() == Some(hash(salt)) {
            let mut next = || {
                let (kind, key) = (r.u64()?, r.key()?);
                let n = r.len()?;
                let sum = r.bytes(8)?;
                let at = data.len() - r.0.len();
                let bytes = r.bytes(n)?;
                (checksum(bytes) == sum).then_some(((kind, key), at..at + n))
            };
            while let Some((k, at)) = next() {
                entries.insert(k, at);
            }
        }
        let mut out = Writer::default();
        out.bytes(&hash(salt));
        Store { data, entries, out, new: false, count: 0 }
    }

    fn get(&self, kind: u64, key: &Key) -> Option<&[u8]> {
        self.entries.get(&(kind, *key)).map(|at| &self.data[at.clone()])
    }

    fn put(&mut self, kind: u64, key: &Key, bytes: &[u8]) {
        self.new |= !self.entries.contains_key(&(kind, *key));
        self.count += 1;
        self.out.u64(kind);
        self.out.bytes(key);
        self.out.len(bytes.len());
        self.out.bytes(&checksum(bytes));
        self.out.bytes(bytes);
    }

    fn summary(&self, round: usize, key: &Key) -> Option<Summary> {
        let mut r = Reader(self.get(round as u64, key)?);
        Some(Summary { inlinable: r.u64()? == 1, calls: r.many(Reader::str)? })
    }

    fn put_summary(&mut self, round: usize, key: &Key, s: &Summary) {
        let mut w = Writer::default();
        w.u64(s.inlinable as u64);
        w.len(s.calls.len());
        s.calls.iter().for_each(|c| w.str(c));
        self.put(round as u64, key, &w.0);
    }

    fn body(&self, key: &Key) -> Option<&[u8]> {
        self.get(LAST, key)
    }

    /// Writes this build's entries, with the bodies `made` by it (by
    /// function), unless the file has just those already. A concurrent
    /// build reads the old file or the new one.
    fn finish(mut self, path: &Path, salt: &[u8], keys: &[Key], made: FastMap<usize, Vec<u8>>) {
        for (i, k) in keys.iter().enumerate() {
            match made.get(&i) {
                Some(bytes) => {
                    self.put(LAST, k, bytes);
                    self.new = true;
                }
                None => {
                    let bytes = self.get(LAST, k).expect("read before").to_vec();
                    self.put(LAST, k, &bytes);
                }
            }
        }
        debug_assert!(self.out.0.starts_with(&hash(salt)));
        if !self.new && self.count == self.entries.len() {
            return;
        }
        let tmp = path.with_extension(format!("tmp{}", std::process::id()));
        if std::fs::write(&tmp, &self.out.0).is_ok() {
            let _ = std::fs::rename(&tmp, path);
        }
        let _ = std::fs::remove_file(&tmp);
    }
}

fn checksum(bytes: &[u8]) -> [u8; 8] {
    let mut h = FastHasher::default();
    h.write(bytes);
    h.finish().to_le_bytes()
}
