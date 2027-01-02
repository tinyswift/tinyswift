//! tinyIR optimizations: constant folding (including branches on
//! constants), removal of unreachable blocks, removal of block parameters
//! that always receive the same value (the trivial phis that SSA
//! construction leaves behind), dead code elimination, and removal of
//! reference counting operations that cancel out (`arc_pairs`, within a
//! block and across blocks), and
//! inlining of small functions.

use super::interp::{self, Val};
use super::lower::ARRAY_ITEMS as ITEMS;
use super::*;
use super::{FastMap as HashMap, FastSet as HashSet};
use crate::ast::Type;

/// How often functions are simplified, with calls of small functions
/// inlined in between.
pub(super) const ROUNDS: usize = 3;

/// Optimizes every function until nothing changes, inlining small
/// functions along the way. (`cache::optimize` does the same, but keeps
/// results between builds: it relies on what each round looks at.)
pub fn optimize(m: &mut Module) {
    for_each_parallel(&mut m.funcs, simplify);
    for _ in 1..ROUNDS {
        let small: HashMap<String, Function> =
            m.funcs.iter().filter(|g| inlinable(g)).map(|g| (g.name.clone(), g.clone())).collect();
        for_each_parallel(&mut m.funcs, |f| {
            inline(f, &|name| small.get(name));
            simplify(f);
        });
    }
    for_each_parallel(&mut m.funcs, finish);
}

/// Replaces each `take` by the value it takes, when no more reference
/// counting will be removed, and simplifies what that allows.
pub(super) fn finish(f: &mut Function) {
    let mut map: HashMap<Value, Value> = HashMap::default();
    for b in &mut f.blocks {
        b.insts.retain(|i| match (&i.op, i.result()) {
            (Op::Take(v), Some(r)) => {
                map.insert(r, *v);
                false
            }
            _ => true,
        });
    }
    if map.is_empty() {
        return;
    }
    for k in Vec::from_iter(map.keys().copied()) {
        let mut v = map[&k];
        while let Some(&n) = map.get(&v) {
            v = n;
        }
        map.insert(k, v);
    }
    replace_uses(f, &map);
    simplify_with(f, false);
}

/// Simplifies a function that has gone through [`finish`].
pub(super) fn tidy(f: &mut Function) {
    simplify_with(f, false);
}

/// [`optimize`] for a program: only what `main` reaches, which most of the
/// library isn't, before (to save the work) and after inlining.
pub fn optimize_program(m: &mut Module) {
    remove_unused_functions(m);
    optimize(m);
    remove_unused_functions(m);
}

/// How many threads to share `jobs` pieces of work among.
fn threads(jobs: usize) -> usize {
    if cfg!(target_family = "wasm") { 1 } else { std::thread::available_parallelism().map_or(1, |n| n.get()).min(jobs) }
}

/// Runs `work` on each function, on all cores: the functions are
/// independent, and a shared queue hands the next one to whichever thread
/// is free (sizes vary a lot).
fn for_each_parallel(funcs: &mut [Function], work: impl Fn(&mut Function) + Sync) {
    let threads = threads(funcs.len());
    if threads <= 1 {
        funcs.iter_mut().for_each(work);
        return;
    }
    let queue = std::sync::Mutex::new(funcs.iter_mut());
    let next = || queue.lock().unwrap_or_else(|e| e.into_inner()).next();
    std::thread::scope(|s| {
        for _ in 0..threads {
            s.spawn(|| {
                while let Some(f) = next() {
                    work(f);
                }
            });
        }
    });
}

/// `work` of each item, in order, computed on all cores.
pub(super) fn map_parallel<'a, T: Sync, R: Send>(items: &'a [T], work: impl Fn(&'a T) -> R + Sync) -> Vec<R> {
    let threads = threads(items.len());
    if threads <= 1 {
        return items.iter().map(work).collect();
    }
    let next = std::sync::atomic::AtomicUsize::new(0);
    let run = || {
        let mut out = Vec::new();
        while let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            && let Some(item) = items.get(i)
        {
            out.push((i, work(item)));
        }
        out
    };
    let mut all: Vec<(usize, R)> = std::thread::scope(|s| {
        let handles: Vec<_> = (0..threads).map(|_| s.spawn(run)).collect();
        handles.into_iter().flat_map(|h| h.join().unwrap_or_else(|panic| std::panic::resume_unwind(panic))).collect()
    });
    all.sort_unstable_by_key(|(i, _)| *i);
    all.into_iter().map(|(_, r)| r).collect()
}

/// Drops the functions that `main` cannot reach by calls or addresses
/// (for a program; the runtime library has no meaningful `main`).
pub fn remove_unused_functions(m: &mut Module) {
    if !m.funcs.iter().any(|f| f.name == "main") {
        return;
    }
    let index: HashMap<&str, usize> = m.funcs.iter().enumerate().map(|(i, f)| (f.name.as_str(), i)).collect();
    // What each function calls or takes the address of.
    let uses = map_parallel(&m.funcs, |f| {
        let mut uses: HashSet<&str> = HashSet::default();
        let mut tys = None;
        for inst in f.blocks.iter().flat_map(|b| &b.insts) {
            match &inst.op {
                Op::Call(c, _) | Op::FuncAddr(c) => {
                    if uses.insert(c) && crate::wasm::import_allocates(c) {
                        uses.insert("$cabi_realloc");
                    }
                    // Whatever waits will save its state.
                    if super::suspend::WAITING.contains(&c.as_str()) {
                        uses.insert(super::suspend::SAVE);
                    }
                }
                // The Wasm backend prints floating-point values with these.
                Op::Print(v) => {
                    match tys.get_or_insert_with(|| types(f))[v.0 as usize] {
                        Type::Double => uses.insert("rt:_tsPrintDouble"),
                        Type::Float => uses.insert("rt:_tsPrintFloat"),
                        _ => false,
                    };
                }
                _ => {}
            }
        }
        uses
    });
    let mut work = vec!["main"];
    // Exported functions are called from outside.
    work.extend(m.exports.iter().map(|e| e.func.as_str()));
    if m.exports.iter().any(|e| e.strings) {
        work.push("$cabi_realloc");
    }
    let mut live = vec![false; m.funcs.len()];
    while let Some(n) = work.pop() {
        if let Some(&i) = index.get(n)
            && !std::mem::replace(&mut live[i], true)
        {
            work.extend(&uses[i]);
        }
    }
    let mut live = live.into_iter();
    m.funcs.retain(|_| live.next() == Some(true));
}

pub(super) fn simplify(f: &mut Function) {
    simplify_with(f, true);
}

/// `counts`: whether to remove reference counting.
fn simplify_with(f: &mut Function, counts: bool) {
    {
        for _ in 0..16 {
            let mut changed = fold(f);
            changed |= remove_unreachable(f);
            changed |= remove_trivial_params(f);
            changed |= remove_dead(f);
            if counts {
                changed |= arc_pairs(f);
                changed |= arc_pairs_across(f);
                changed |= borrow_frozen(f);
            }
            changed |= dead_stores(f);
            changed |= merge_blocks(f);
            changed |= forward_values(f);
            if !changed {
                break;
            }
        }
    }
}

/// A pure instruction with its operands and result type.
#[derive(Clone, PartialEq, Eq, Hash)]
enum PureKey {
    Int(i128, Type),
    Float(u64, Type),
    Bool(bool),
    Binary(crate::ast::BinOp, Value, Value, Type),
    Unary(crate::ir::UnaryOp, Value, Type),
    Convert(Value, Type),
    Truncate(Value, Type),
    Bitcast(Value, Type),
}

fn pure_key(op: &Op, t: Type) -> Option<PureKey> {
    Some(match op {
        Op::Const(Const::Int(n)) => PureKey::Int(*n, t),
        Op::Const(Const::Float(x)) => PureKey::Float(x.to_bits(), t),
        Op::Const(Const::Bool(b)) => PureKey::Bool(*b),
        Op::Binary(o, a, b) => PureKey::Binary(*o, *a, *b, t),
        Op::Unary(o, a) => PureKey::Unary(*o, *a, t),
        Op::Convert(a) => PureKey::Convert(*a, t),
        Op::Truncate(a) => PureKey::Truncate(*a, t),
        Op::Bitcast(a) => PureKey::Bitcast(*a, t),
        _ => return None,
    })
}

/// What is known at a point of a function: the values of globals and of
/// memory words loaded or stored since the last instruction that could
/// change them, the pure instructions computed, and the arrays known to be
/// uniquely referenced.
#[derive(Clone, Default)]
struct Known {
    globals: HashMap<String, Value>,
    mem: HashMap<(Value, u32, Type), Value>,
    pure: HashMap<PureKey, Value>,
    checked: HashSet<Value>,
    unique: HashSet<Value>,
    /// Branches to one block with different arguments (selects), by
    /// condition and arguments: the parameters they bound.
    selects: HashMap<(Value, Vec<Value>, Vec<Value>), Vec<Value>>,
}

/// Redundant loads, pure instructions and checks, removed along chains of
/// blocks where each block has the one before as its only predecessor (so
/// the earlier values dominate): a global or memory word loaded again
/// without a store or call in between, an operation computed again, a
/// condition checked again, and an array made unique again by
/// `$arr_unique(a)` (copy on write) with nothing in between that could
/// have retained it.
fn forward_values(f: &mut Function) -> bool {
    let n = f.blocks.len();
    let mut preds = vec![0usize; n];
    let mut only_pred = vec![usize::MAX; n];
    for (b, blk) in f.blocks.iter().enumerate() {
        let mut seen = HashSet::default();
        for t in blk.term.targets() {
            let t = t.block.0 as usize;
            if seen.insert(t) {
                preds[t] += 1;
                only_pred[t] = b;
            }
        }
    }
    let tys = types(f);
    let mut zero: HashSet<Value> = HashSet::default();
    for blk in &f.blocks {
        for inst in &blk.insts {
            if let (Op::Const(Const::Int(0)), Some((r, _))) = (&inst.op, inst.results.first()) {
                zero.insert(*r);
            }
        }
    }
    let mut at_end: Vec<Option<Known>> = vec![None; n];
    let mut map: HashMap<Value, Value> = HashMap::default();
    let resolve = |map: &HashMap<Value, Value>, mut v: Value| {
        while let Some(x) = map.get(&v) {
            v = *x;
        }
        v
    };
    let mut changed = false;
    for b in 0..n {
        let mut k = if b > 0 && preds[b] == 1 && only_pred[b] < b {
            at_end[only_pred[b]].clone().unwrap_or_default()
        } else {
            Known::default()
        };
        // A select the same as one before binds the same values.
        if b > 0
            && preds[b] == 1
            && only_pred[b] < b
            && let Terminator::Branch(c, t1, t2) = &f.blocks[only_pred[b]].term
            && t1.block.0 as usize == b
            && t2.block.0 as usize == b
        {
            let key = (*c, t1.args.clone(), t2.args.clone());
            let params: Vec<Value> = f.blocks[b].params.iter().map(|(v, _)| *v).collect();
            match k.selects.get(&key) {
                Some(earlier) => {
                    for (p, e) in params.iter().zip(earlier) {
                        map.insert(*p, *e);
                    }
                    changed = true;
                }
                None => {
                    k.selects.insert(key, params);
                }
            }
        }
        let insts = std::mem::take(&mut f.blocks[b].insts);
        let mut kept = Vec::with_capacity(insts.len());
        for mut inst in insts {
            inst.op.for_each_operand_mut(|v| *v = resolve(&map, *v));
            let result = inst.results.first().map(|(r, t)| (*r, *t));
            let mut redundant = None;
            match &inst.op {
                Op::LoadGlobal(g) => match k.globals.get(g) {
                    Some(v) => redundant = Some(*v),
                    None => {
                        if let Some((r, _)) = result {
                            k.globals.insert(g.clone(), r);
                        }
                    }
                },
                Op::StoreGlobal(g, v) => {
                    k.globals.insert(g.clone(), *v);
                }
                Op::Load(p, off) => {
                    if let Some((r, t)) = result {
                        match k.mem.get(&(*p, *off, t)) {
                            Some(v) => redundant = Some(*v),
                            None => {
                                k.mem.insert((*p, *off, t), r);
                            }
                        }
                    }
                }
                Op::Store(p, v, off) => {
                    // Words at other addresses may be the same memory,
                    // unless they are at least 8 bytes away from the same
                    // base (no value is wider), or one is an array's count
                    // or capacity and the other an element.
                    let header = |v: Value, o: u32| o < ITEMS && matches!(tys[v.0 as usize], Type::Array(_));
                    k.mem.retain(|(q, o, _), _| {
                        q == p && o.abs_diff(*off) >= 8
                            || header(*q, *o) && *off >= ITEMS
                            || header(*p, *off) && *o >= ITEMS
                    });
                    k.mem.insert((*p, *off, tys[v.0 as usize]), *v);
                }
                Op::Check(c, _) => {
                    if !k.checked.insert(*c) {
                        changed = true;
                        continue;
                    }
                }
                Op::Const(_) | Op::Binary(..) | Op::Unary(..) | Op::Convert(_) | Op::Truncate(_) | Op::Bitcast(_) => {
                    if let Some((r, t)) = result
                        && let Some(key) = pure_key(&inst.op, t)
                    {
                        match k.pure.get(&key) {
                            Some(v) => redundant = Some(*v),
                            None => {
                                k.pure.insert(key, r);
                            }
                        }
                    }
                }
                Op::Call(name, args) if name.starts_with("$arr_unique") => {
                    if k.unique.contains(&args[0]) {
                        redundant = Some(args[0]);
                    } else {
                        // A copy has as many elements.
                        let count = k.mem.remove(&(args[0], 16, Type::Int));
                        k.mem.clear();
                        if let (Some((r, _)), Some(n)) = (result, count) {
                            k.mem.insert((r, 16, Type::Int), n);
                        }
                        k.globals.clear();
                        k.unique.clear();
                        if let Some((r, _)) = result {
                            k.unique.insert(r);
                        }
                    }
                }
                Op::Take(v) => {
                    // Nil isn't counted.
                    if zero.contains(v) {
                        redundant = Some(*v);
                    }
                }
                // Counting nil does nothing.
                Op::Call(name, args)
                    if (name == "$retain" || name == "$release") && args.len() == 1 && zero.contains(&args[0]) =>
                {
                    changed = true;
                    continue;
                }
                // A retain writes only the object's count (offset 0), but
                // the object may be an array known to be unique.
                Op::Call(name, args) if name == "$retain" && args.len() == 1 => {
                    k.mem.retain(|(_, off, _), _| *off != 0);
                    k.unique.clear();
                }
                Op::Call(name, _) if name.starts_with("c:") && crate::ir::is_c_math(&name[2..]) => {}
                Op::FuncAddr(_) | Op::StrConst(_) | Op::MemorySize | Op::ThreadBase => {}
                _ => {
                    k = Known {
                        pure: std::mem::take(&mut k.pure),
                        checked: std::mem::take(&mut k.checked),
                        selects: std::mem::take(&mut k.selects),
                        ..Known::default()
                    }
                }
            }
            match (redundant, result) {
                (Some(v), Some((r, _))) if v != r => {
                    map.insert(r, v);
                    changed = true;
                }
                _ => kept.push(inst),
            }
        }
        f.blocks[b].insts = kept;
        f.blocks[b].term.for_each_operand_mut(|v| *v = resolve(&map, *v));
        at_end[b] = Some(k);
    }
    if changed {
        replace_uses(f, &map);
    }
    changed
}

pub(super) fn types(f: &Function) -> Vec<Type> {
    let mut t = vec![Type::Void; f.next_value as usize];
    for b in &f.blocks {
        for (v, ty) in &b.params {
            t[v.0 as usize] = *ty;
        }
        for i in &b.insts {
            for (r, ty) in &i.results {
                t[r.0 as usize] = *ty;
            }
        }
    }
    t
}

fn to_val(c: &Const) -> Val {
    match c {
        Const::Int(i) => Val::Int(*i),
        Const::Float(x) => Val::Float(*x),
        Const::Bool(b) => Val::Bool(*b),
    }
}

fn to_const(v: Val) -> Option<Const> {
    match v {
        Val::Int(i) => Some(Const::Int(i)),
        Val::Float(x) => Some(Const::Float(x)),
        Val::Bool(b) => Some(Const::Bool(b)),
        Val::Void => None,
    }
}

/// Evaluates instructions whose operands are constants (unless they would
/// trap, which must stay a runtime trap), and turns branches on constants
/// into jumps.
fn fold(f: &mut Function) -> bool {
    let types = types(f);
    let mut consts: HashMap<Value, Const> = HashMap::default();
    let mut changed = false;
    for b in &mut f.blocks {
        for inst in &mut b.insts {
            let ty = inst.results.first().map_or(Type::Void, |r| r.1);
            let get = |v: &Value| consts.get(v).map(to_val);
            let folded = match &inst.op {
                Op::Binary(op, a, c) => match (get(a), get(c)) {
                    (Some(x), Some(y)) => interp::binary(*op, x, y, types[a.0 as usize]).ok(),
                    _ => None,
                },
                Op::Unary(op, a) => match (op, get(a)) {
                    (UnaryOp::Not, Some(Val::Bool(x))) => Some(Val::Bool(!x)),
                    (UnaryOp::Neg, Some(Val::Float(x))) => Some(Val::Float(-x)),
                    (UnaryOp::Neg, Some(Val::Int(x))) => interp::binary(BinOp::Sub, Val::Int(0), Val::Int(x), ty).ok(),
                    (UnaryOp::BitNot, Some(Val::Int(x))) => Some(Val::Int(interp::wrap(!x, ty))),
                    _ => None,
                },
                Op::Convert(a) => get(a).and_then(|x| interp::convert(x, types[a.0 as usize], ty).ok()),
                Op::Truncate(a) => match get(a) {
                    Some(Val::Int(x)) => Some(Val::Int(interp::wrap(x, ty))),
                    _ => None,
                },
                _ => None,
            };
            if let Some(c) = folded.and_then(to_const) {
                inst.op = Op::Const(c);
                changed = true;
            }
            if let (Some(r), Op::Const(c)) = (inst.result(), &inst.op) {
                consts.insert(r, c.clone());
            }
        }
        if let Terminator::Branch(c, yes, no) = &b.term
            && let Some(Const::Bool(x)) = consts.get(c)
        {
            b.term = Terminator::Jump(if *x { yes.clone() } else { no.clone() });
            changed = true;
        }
    }
    changed
}

/// Drops blocks that control never reaches and renumbers the rest.
fn remove_unreachable(f: &mut Function) -> bool {
    let mut reachable = vec![false; f.blocks.len()];
    let mut stack = vec![0usize];
    while let Some(b) = stack.pop() {
        if std::mem::replace(&mut reachable[b], true) {
            continue;
        }
        for t in f.blocks[b].term.targets() {
            stack.push(t.block.0 as usize);
        }
    }
    if reachable.iter().all(|r| *r) {
        return false;
    }
    let mut map = vec![0u32; f.blocks.len()];
    let mut kept = Vec::new();
    for (i, b) in std::mem::take(&mut f.blocks).into_iter().enumerate() {
        if reachable[i] {
            map[i] = kept.len() as u32;
            kept.push(b);
        }
    }
    for b in &mut kept {
        for t in b.term.targets_mut() {
            t.block = BlockId(map[t.block.0 as usize]);
        }
    }
    f.blocks = kept;
    true
}

fn replace_uses(f: &mut Function, map: &HashMap<Value, Value>) {
    let resolve = |mut v: Value| {
        while let Some(n) = map.get(&v) {
            v = *n;
        }
        v
    };
    for b in &mut f.blocks {
        for inst in &mut b.insts {
            inst.op.for_each_operand_mut(|v| *v = resolve(*v));
        }
        b.term.for_each_operand_mut(|v| *v = resolve(*v));
    }
    // A replacement is the same reference as the value it replaces.
    if !f.frozen.is_empty() {
        let frozen: Vec<(Value, Value)> = f.frozen.iter().map(|(v, o)| (resolve(*v), resolve(*o))).collect();
        for (v, o) in frozen {
            if v != o {
                f.frozen.entry(v).or_insert(o);
            }
        }
        for o in f.frozen.values_mut() {
            *o = resolve(*o);
        }
    }
}

/// Removes the parameters marked in `gone` (per block) and the matching
/// arguments of every jump.
fn remove_params(f: &mut Function, gone: &[Vec<bool>]) {
    for (b, blk) in f.blocks.iter_mut().enumerate() {
        if gone[b].contains(&true) {
            let mut k = 0;
            blk.params.retain(|_| {
                k += 1;
                !gone[b][k - 1]
            });
        }
    }
    for blk in &mut f.blocks {
        for t in blk.term.targets_mut() {
            let g = &gone[t.block.0 as usize];
            if g.contains(&true) {
                let mut k = 0;
                t.args.retain(|_| {
                    k += 1;
                    !g[k - 1]
                });
            }
        }
    }
}

/// A parameter whose incoming values are all one value `v` (or itself)
/// is replaced by `v`.
fn remove_trivial_params(f: &mut Function) -> bool {
    let mut changed = false;
    loop {
        // Every parameter's incoming values (other than itself), found in
        // one pass over the jumps.
        let mut incoming: Vec<Vec<Option<Value>>> = f.blocks.iter().map(|b| vec![None; b.params.len()]).collect();
        let mut many: Vec<Vec<bool>> = f.blocks.iter().map(|b| vec![false; b.params.len()]).collect();
        for blk in &f.blocks {
            for t in blk.term.targets() {
                let b = t.block.0 as usize;
                for (k, a) in t.args.iter().enumerate() {
                    if *a == f.blocks[b].params[k].0 {
                        continue;
                    }
                    match incoming[b][k] {
                        None => incoming[b][k] = Some(*a),
                        Some(x) if x != *a => many[b][k] = true,
                        _ => {}
                    }
                }
            }
        }
        let mut map = HashMap::default();
        // Parameters to remove, per block (removed together below: one at a
        // time is quadratic in big functions).
        let mut gone: Vec<Vec<bool>> = f.blocks.iter().map(|b| vec![false; b.params.len()]).collect();
        for b in (1..f.blocks.len()).rev() {
            for k in (0..f.blocks[b].params.len()).rev() {
                if let (Some(v), false) = (incoming[b][k], many[b][k]) {
                    let p = f.blocks[b].params[k].0;
                    // `replace_uses` follows chains; never let one loop
                    // (parameters that only pass each other around).
                    let mut x = v;
                    while let Some(n) = map.get(&x) {
                        x = *n;
                    }
                    if x == p {
                        continue;
                    }
                    map.insert(p, v);
                    gone[b][k] = true;
                }
            }
        }
        if map.is_empty() {
            return changed;
        }
        remove_params(f, &gone);
        replace_uses(f, &map);
        changed = true;
    }
}

/// Removes instructions without effects whose results are unused, and
/// unused block parameters.
fn remove_dead(f: &mut Function) -> bool {
    let mut changed = false;
    loop {
        let mut used = HashSet::default();
        for b in &mut f.blocks {
            for inst in &b.insts {
                inst.op.for_each_operand(|v| {
                    used.insert(v);
                });
            }
            b.term.for_each_operand_mut(|v| {
                used.insert(*v);
            });
        }
        let mut removed = false;
        for b in &mut f.blocks {
            let before = b.insts.len();
            b.insts.retain(|i| i.op.has_effects() || i.results.iter().any(|(r, _)| used.contains(r)));
            removed |= b.insts.len() != before;
        }
        // A parameter is dead if only jumps pass it along to itself.
        let mut live: HashSet<Value> = HashSet::default();
        for blk in &f.blocks {
            for inst in &blk.insts {
                inst.op.for_each_operand(|v| {
                    live.insert(v);
                });
            }
            match &blk.term {
                Terminator::Branch(c, ..) => {
                    live.insert(*c);
                }
                Terminator::Return(vs) => live.extend(vs.iter().copied()),
                _ => {}
            }
            for t in blk.term.targets() {
                let params = &f.blocks[t.block.0 as usize].params;
                for (j, a) in t.args.iter().enumerate() {
                    if params[j].0 != *a {
                        live.insert(*a);
                    }
                }
            }
        }
        let gone: Vec<Vec<bool>> = f
            .blocks
            .iter()
            .enumerate()
            .map(|(b, blk)| blk.params.iter().map(|(p, _)| b > 0 && !live.contains(p)).collect())
            .collect();
        if gone.iter().flatten().any(|&g| g) {
            remove_params(f, &gone);
            removed = true;
        }
        if !removed {
            return changed;
        }
        changed = true;
    }
}

/// The value a `$retain` (`true`) or `$release` (`false`) call counts.
fn arc_op(inst: &Inst) -> Option<(bool, Value)> {
    match &inst.op {
        Op::Call(name, args) if args.len() == 1 && name == "$retain" => Some((true, args[0])),
        Op::Call(name, args) if args.len() == 1 && name == "$release" => Some((false, args[0])),
        _ => None,
    }
}

/// Whether `inst` reads or writes a reference count directly (the
/// uniqueness checks of copy-on-write do).
fn touches_count(inst: &Inst) -> bool {
    matches!(inst.op, Op::Load(_, 0) | Op::Store(_, _, 0))
}

/// Whether the runtime library's function `name` only reads what it is given.
fn only_reads(name: &str) -> bool {
    const READERS: [&str; 11] = [
        "_tsStrCount",
        "_tsStrByteAt",
        "_tsScalarStart",
        "_tsGraphemeEnd",
        "_tsGraphemeStart",
        "_tsFindCharacter",
        "_tsStrEq",
        "_tsStrLess",
        "_tsStrHasPrefix",
        "_tsStrHasSuffix",
        "_tsStrHash",
    ];
    name.strip_prefix("rt:").is_some_and(|n| READERS.contains(&n))
}

/// Whether `inst` may release references (and so destroy objects).
fn may_release(inst: &Inst) -> bool {
    match &inst.op {
        Op::Call(name, _) => name != "$retain" && !only_reads(name),
        Op::CallIndirect(..) => true,
        _ => false,
    }
}

/// Whether `inst` may take over (consume) the reference `v`: storing it,
/// handing it over (`take`), or passing it to a runtime or collection helper, which may keep or free
/// it. User functions, dispatchers and thunks borrow their arguments; the
/// runtime library's string functions may take over only their first one
/// (the buffer they append to).
fn consumes(inst: &Inst, v: Value) -> bool {
    match &inst.op {
        Op::Store(_, x, _) | Op::Take(x) => *x == v,
        Op::Call(_, args) if !args.contains(&v) => false,
        Op::Call(name, _) if only_reads(name) => false,
        Op::Call(name, args) if name.starts_with("rt:") => args.first() == Some(&v),
        Op::Call(name, _) => {
            name.starts_with("$arr")
                || name.starts_with("$dict")
                || name.starts_with("$destroy")
                || name.starts_with("$release")
        }
        Op::CallIndirect(_, args) => args.contains(&v),
        _ => false,
    }
}

/// Whether an earlier `$retain` of `v` in `insts[..i]` still holds its
/// reference at `i`: no release, consumption or count check since.
fn retained_before(insts: &[Inst], i: usize, v: Value) -> bool {
    for inst in insts[..i].iter().rev() {
        match arc_op(inst) {
            Some((true, w)) if w == v => return true,
            Some((false, w)) if w == v => return false,
            _ => {}
        }
        if touches_count(inst) || consumes(inst, v) {
            return false;
        }
    }
    false
}

/// Whether `v` is a fresh object allocated earlier in `insts[..i]` whose
/// reference has not been released or handed on since: its owner (the
/// variable it was created for) still holds it at `i`.
fn fresh_before(insts: &[Inst], i: usize, v: Value) -> bool {
    for inst in insts[..i].iter().rev() {
        if inst.result() == Some(v) {
            return matches!(&inst.op, Op::Call(name, _) if name == "rt:_tsAlloc");
        }
        if arc_op(inst) == Some((false, v)) || consumes(inst, v) {
            return false;
        }
    }
    false
}

/// Whether something other than a `$retain` at `insts[i]` keeps `v` alive
/// from there on, as long as nothing releases or takes over `v` itself:
/// the caller (for a parameter), an earlier retain, or the owner of a
/// fresh allocation. Gives the objects that hold `v` in a `let` property,
/// which pin it only until they are let go themselves (see `lets_go`).
fn pinned(
    params: &HashSet<Value>,
    frozen: &HashMap<Value, Value>,
    insts: &[Inst],
    i: usize,
    v: Value,
) -> Option<Vec<Value>> {
    if params.contains(&v) || retained_before(insts, i, v) || fresh_before(insts, i, v) {
        return Some(Vec::new());
    }
    // (The caller keeps a parameter alive whatever happens here.)
    let owner = *frozen.get(&v).filter(|o| **o != v)?;
    let mut holders = pinned(params, frozen, insts, i, owner)?;
    if !params.contains(&owner) {
        holders.push(owner);
    }
    Some(holders)
}

/// Whether `inst` releases or takes over one of the `holders` of a value
/// (see `pinned`), which may end its life.
fn lets_go(inst: &Inst, holders: &Option<Vec<Value>>) -> bool {
    holders.iter().flatten().any(|o| arc_op(inst) == Some((false, *o)) || consumes(inst, *o))
}

/// Whether a jump or branch passes `v` on to a block parameter (an alias
/// the analysis would lose track of).
fn passes_on(t: &Terminator, v: Value) -> bool {
    t.targets().iter().any(|t| t.args.contains(&v))
}

/// The cross-block form of [`arc_pairs`]: removes a `$retain` of `v` and
/// the `$release`s of `v` that every path from it reaches first, when
/// those blocks are entered only through the retain's block and nothing on
/// the way can tell the difference (as in `arc_pairs`). This catches the
/// retain and release around an `if` or a lazily created weak box.
fn arc_pairs_across(f: &mut Function) -> bool {
    const MAX_BLOCKS: usize = 64;
    let params: HashSet<Value> = f.blocks[0].params.iter().map(|p| p.0).collect();
    let frozen = f.frozen.clone();
    let mut preds: Vec<Vec<usize>> = vec![Vec::new(); f.blocks.len()];
    for (b, blk) in f.blocks.iter().enumerate() {
        for t in blk.term.targets() {
            preds[t.block.0 as usize].push(b);
        }
    }
    let mut changed = false;
    for x in 0..f.blocks.len() {
        let mut i = 0;
        while i < f.blocks[x].insts.len() {
            let insts = &f.blocks[x].insts;
            let Some((true, v)) = arc_op(&insts[i]) else {
                i += 1;
                continue;
            };
            // Only looked up if something on the way may release objects.
            let pin = std::cell::LazyCell::new(|| pinned(&params, &frozen, insts, i, v));
            let barrier = |inst: &Inst| {
                arc_op(inst).is_some_and(|(_, w)| w == v)
                    || touches_count(inst)
                    || consumes(inst, v)
                    || (may_release(inst) && pin.is_none())
                    || lets_go(inst, &pin)
            };
            let found = (|| {
                if insts[i + 1..].iter().any(barrier) || passes_on(&f.blocks[x].term, v) {
                    return None;
                }
                // Blocks reached before a release, and the releases found.
                let mut region: Vec<usize> = Vec::new();
                let mut releases: Vec<(usize, usize)> = Vec::new();
                let mut work: Vec<usize> = f.blocks[x].term.targets().iter().map(|t| t.block.0 as usize).collect();
                while let Some(b) = work.pop() {
                    if b == x {
                        return None;
                    }
                    if region.contains(&b) || releases.iter().any(|r| r.0 == b) {
                        continue;
                    }
                    if region.len() + releases.len() >= MAX_BLOCKS {
                        return None;
                    }
                    let blk = &f.blocks[b];
                    let stop = blk.insts.iter().position(|inst| arc_op(inst).is_some_and(|(_, w)| w == v));
                    match stop {
                        Some(j) if arc_op(&blk.insts[j]) == Some((false, v)) => {
                            if blk.insts[..j].iter().any(barrier) {
                                return None;
                            }
                            releases.push((b, j));
                        }
                        Some(_) => return None,
                        None => {
                            if blk.insts.iter().any(barrier) || passes_on(&blk.term, v) {
                                return None;
                            }
                            // A path that returns keeps the reference.
                            if matches!(blk.term, Terminator::Return(_)) {
                                return None;
                            }
                            region.push(b);
                            work.extend(blk.term.targets().iter().map(|t| t.block.0 as usize));
                        }
                    }
                }
                if matches!(f.blocks[x].term, Terminator::Return(_)) || releases.is_empty() {
                    return None;
                }
                // Every block on the way is entered only from the retain's
                // side, so each release runs once per retain.
                let inside = |p: &usize| *p == x || region.contains(p);
                let closed = region.iter().chain(releases.iter().map(|r| &r.0)).all(|b| preds[*b].iter().all(inside));
                closed.then_some(releases)
            })();
            match found {
                Some(releases) => {
                    for (b, j) in releases {
                        f.blocks[b].insts.remove(j);
                    }
                    f.blocks[x].insts.remove(i);
                    changed = true;
                }
                None => i += 1,
            }
        }
    }
    changed
}

/// Removes a `$retain` of a value and a later `$release` of the same value
/// in the same block when nothing between them can tell the difference:
/// nothing reads a reference count or takes the value over, and nothing
/// can release objects unless something else keeps the value alive (it is
/// a parameter of the function, which the caller keeps alive, or an
/// earlier retain in the block still holds it).
/// Likewise a `$release` followed by a `$retain` of the same value with
/// nothing between that can release objects: the value was alive after the
/// release, so it did not reach zero.
fn arc_pairs(f: &mut Function) -> bool {
    let params: HashSet<Value> = f.blocks[0].params.iter().map(|p| p.0).collect();
    let frozen = f.frozen.clone();
    let mut changed = false;
    for b in &mut f.blocks {
        let mut i = 0;
        while i < b.insts.len() {
            let Some((first, v)) = arc_op(&b.insts[i]) else {
                i += 1;
                continue;
            };
            let holders = if first { pinned(&params, &frozen, &b.insts, i, v) } else { None };
            let mut pinned = holders.is_some();
            // A later release of `v` in this block, after the one that
            // would pair with the retain, is of a reference held all along:
            // `retain v; f(v); release v; ...; release v`.
            if first && !pinned {
                pinned = released_later(&b.insts, i, v);
            }
            let mut found = None;
            for (j, inst) in b.insts.iter().enumerate().skip(i + 1) {
                if let Some((kind, w)) = arc_op(inst)
                    && w == v
                {
                    if kind != first {
                        found = Some(j);
                    }
                    break;
                }
                // Storing an unpinned `v` hands the retained reference on;
                // that is safe without the pair, because a release through
                // an alias (a call) ends the search anyway.
                let stored = matches!(inst.op, Op::Store(..)) && !pinned;
                if touches_count(inst)
                    || (consumes(inst, v) && !stored)
                    || (may_release(inst) && !pinned)
                    || lets_go(inst, &holders)
                {
                    break;
                }
            }
            match found {
                Some(j) => {
                    b.insts.remove(j);
                    b.insts.remove(i);
                    changed = true;
                }
                None => i += 1,
            }
        }
    }
    changed
}

/// Removes a store that a later store of the same type to the same place
/// overwrites before anything reads memory (as when an initializer's
/// zeroing is followed by the real values).
fn dead_stores(f: &mut Function) -> bool {
    let tys = types(f);
    let mut changed = false;
    for b in &mut f.blocks {
        let mut dead = vec![false; b.insts.len()];
        for (i, inst) in b.insts.iter().enumerate() {
            let Op::Store(a, x, off) = inst.op else { continue };
            for later in &b.insts[i + 1..] {
                match later.op {
                    Op::Store(a2, x2, off2) => {
                        if a2 == a && off2 == off && tys[x2.0 as usize] == tys[x.0 as usize] {
                            dead[i] = true;
                            break;
                        }
                    }
                    Op::Const(_)
                    | Op::Binary(..)
                    | Op::Unary(..)
                    | Op::Convert(_)
                    | Op::Truncate(_)
                    | Op::Check(..) => {}
                    _ => break,
                }
            }
        }
        if dead.contains(&true) {
            let mut k = 0;
            b.insts.retain(|_| {
                k += 1;
                !dead[k - 1]
            });
            changed = true;
        }
    }
    changed
}

/// Removes the retains and releases of a value read from a `let` property
/// of a parameter object (or of such a value, recursively): the object
/// holds it for the whole call. Only when the function merely borrows it
/// (calls user functions with it, reads its fields, compares it), so that
/// along every path its retains and releases cancel out.
fn borrow_frozen(f: &mut Function) -> bool {
    if f.frozen.is_empty() {
        return false;
    }
    let params: HashSet<Value> = f.blocks[0].params.iter().map(|p| p.0).collect();
    let held = |mut v: Value| {
        for _ in 0..8 {
            match f.frozen.get(&v) {
                Some(o) if params.contains(o) => return true,
                Some(o) => v = *o,
                None => return false,
            }
        }
        false
    };
    let mut cands: HashSet<Value> = f.frozen.keys().copied().filter(|v| held(*v)).collect();
    if cands.is_empty() {
        return false;
    }
    // Anything but a borrow disqualifies.
    for b in &f.blocks {
        for inst in &b.insts {
            if arc_op(inst).is_some() {
                continue;
            }
            match &inst.op {
                Op::Load(a, off) if *off != 0 => {
                    let _ = a;
                }
                Op::Binary(..) => {}
                Op::Call(name, args) if !name.starts_with("rt:") && !name.starts_with("c:") => {
                    for a in args {
                        if consumes(inst, *a) {
                            cands.remove(a);
                        }
                    }
                }
                _ => {
                    for a in inst.op.operands() {
                        cands.remove(&a);
                    }
                }
            }
        }
        let mut term = b.term.clone();
        for v in term.operands_mut() {
            cands.remove(v);
        }
    }
    if cands.is_empty() {
        return false;
    }
    let mut changed = false;
    for b in &mut f.blocks {
        let before = b.insts.len();
        b.insts.retain(|inst| !arc_op(inst).is_some_and(|(_, v)| cands.contains(&v)));
        changed |= b.insts.len() != before;
    }
    changed
}

/// Whether, after the retain of `v` at `insts[i]`, a release of `v` pairs
/// with it and a second release of `v` follows, with no other counting of
/// `v`, consumption of it or count check in between: the second release
/// is of a reference that keeps `v` alive across the pair.
fn released_later(insts: &[Inst], i: usize, v: Value) -> bool {
    let mut releases = 0;
    for inst in &insts[i + 1..] {
        match arc_op(inst) {
            Some((false, w)) if w == v => {
                releases += 1;
                if releases == 2 {
                    return true;
                }
                continue;
            }
            Some((true, w)) if w == v => return false,
            _ => {}
        }
        if touches_count(inst) || consumes(inst, v) {
            return false;
        }
    }
    false
}

/// Merges a block into its predecessor when that predecessor ends with an
/// unconditional jump to it and nothing else jumps to it.
fn merge_blocks(f: &mut Function) -> bool {
    let mut preds = vec![0usize; f.blocks.len()];
    for b in &f.blocks {
        for t in b.term.targets() {
            preds[t.block.0 as usize] += 1;
        }
    }
    let mut map = HashMap::default();
    let mut changed = false;
    for x in 0..f.blocks.len() {
        // Keep absorbing successors into `x` while it ends in a jump to a
        // block that only `x` jumps to.
        while let Terminator::Jump(t) = &f.blocks[x].term {
            let y = t.block.0 as usize;
            if y == 0 || y == x || preds[y] != 1 {
                break;
            }
            let args = t.args.clone();
            for (p, a) in f.blocks[y].params.iter().map(|p| p.0).zip(args) {
                map.insert(p, a);
            }
            let insts = std::mem::take(&mut f.blocks[y].insts);
            let term = std::mem::replace(&mut f.blocks[y].term, Terminator::Unreachable);
            f.blocks[y].params.clear();
            preds[y] = 0;
            f.blocks[x].insts.extend(insts);
            f.blocks[x].term = term;
            changed = true;
        }
    }
    if changed {
        // Parameters may map to other merged parameters: resolve chains.
        let keys: Vec<Value> = map.keys().copied().collect();
        for k in keys {
            let mut v = map[&k];
            while let Some(&n) = map.get(&v) {
                v = n;
            }
            map.insert(k, v);
        }
        replace_uses(f, &map);
    }
    // The absorbed blocks are now unreachable; `remove_unreachable` drops them.
    changed
}

/// The most instructions a function may have to be inlined.
const INLINE_LIMIT: usize = 24;
/// Functions stop growing by inlining at this many instructions.
const GROWTH_LIMIT: usize = 4000;

/// Whether calls of `g` may be replaced by its body.
pub(super) fn inlinable(g: &Function) -> bool {
    let size: usize = g.blocks.iter().map(|b| b.insts.len() + 1).sum();
    !g.name.starts_with('$')
        && !g.name.starts_with("rt:")
        && g.name != "main"
        && size <= INLINE_LIMIT
        && g.blocks.len() <= 8
        && !g.blocks.iter().flat_map(|b| &b.insts).any(|i| matches!(&i.op, Op::Call(c, _) if *c == g.name))
}

/// Replaces calls of small functions by their bodies: those `small` finds,
/// by name.
pub(super) fn inline<'a>(f: &mut Function, small: &impl Fn(&str) -> Option<&'a Function>) {
    if f.name.starts_with("rt:") {
        return;
    }
    // Blocks copied from callees are not searched again this round, so
    // that (mutually) recursive functions do not unfold indefinitely.
    let mut copied = HashSet::default();
    let mut b = 0;
    while b < f.blocks.len() {
        let size: usize = f.blocks.iter().map(|b| b.insts.len()).sum();
        if size > GROWTH_LIMIT {
            break;
        }
        let at = if copied.contains(&b) {
            None
        } else {
            f.blocks[b].insts.iter().position(|i| match &i.op {
                Op::Call(c, _) => *c != f.name && small(c).is_some(),
                _ => false,
            })
        };
        match at {
            Some(i) => {
                let n = f.blocks.len();
                inline_call(f, b, i, small);
                // Block `n` holds the rest of `b`; the callee's follow.
                copied.extend(n + 1..f.blocks.len());
            }
            None => b += 1,
        }
    }
}

/// Inlines the call at instruction `i` of block `b`: the block ends with
/// a jump into a copy of the callee, whose returns jump to a new block
/// that holds the rest of `b` and takes the call's results.
fn inline_call<'a>(f: &mut Function, b: usize, i: usize, small: &impl Fn(&str) -> Option<&'a Function>) {
    let call = f.blocks[b].insts[i].clone();
    let Op::Call(name, args) = &call.op else { unreachable!() };
    let g = small(name).expect("a small function");
    let base = f.next_value;
    f.next_value += g.next_value;
    let val = |v: Value| Value(v.0 + base);
    f.frozen.extend(g.frozen.iter().map(|(v, o)| (val(*v), val(*o))));
    let cont = f.blocks.len();
    let first = cont + 1;
    let blk = |id: BlockId| BlockId(id.0 + first as u32);
    let rest = f.blocks[b].insts.split_off(i + 1);
    f.blocks[b].insts.pop();
    let term = std::mem::replace(
        &mut f.blocks[b].term,
        Terminator::Jump(Target { block: BlockId(first as u32), args: args.clone() }),
    );
    f.blocks.push(Block { params: call.results.clone(), insts: rest, term });
    for gb in &g.blocks {
        let params = gb.params.iter().map(|(v, t)| (val(*v), *t)).collect();
        let mut insts = gb.insts.clone();
        for inst in &mut insts {
            for (v, _) in &mut inst.results {
                *v = val(*v);
            }
            for v in inst.op.operands_mut() {
                *v = val(*v);
            }
        }
        let mut term = match &gb.term {
            Terminator::Return(vs) => Terminator::Jump(Target { block: BlockId(cont as u32), args: vs.clone() }),
            t => t.clone(),
        };
        for v in term.operands_mut() {
            *v = val(*v);
        }
        if !matches!(gb.term, Terminator::Return(_)) {
            for t in term.targets_mut() {
                t.block = blk(t.block);
            }
        }
        f.blocks.push(Block { params, insts, term });
    }
}
