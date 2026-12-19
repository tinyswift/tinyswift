//! tinyIR optimizations: constant folding (including branches on
//! constants), removal of unreachable blocks, removal of block parameters
//! that always receive the same value (the trivial phis that SSA
//! construction leaves behind), dead code elimination, and removal of
//! reference counting operations that cancel out (`arc_pairs`).

use super::interp::{self, Val};
use super::*;
use crate::ast::Type;
use std::collections::{HashMap, HashSet};

/// Optimizes every function until nothing changes.
pub fn optimize(m: &mut Module) {
    for f in &mut m.funcs {
        for _ in 0..16 {
            let mut changed = fold(f);
            changed |= remove_unreachable(f);
            changed |= remove_trivial_params(f);
            changed |= remove_dead(f);
            changed |= arc_pairs(f);
            if !changed {
                break;
            }
        }
    }
}

fn types(f: &Function) -> Vec<Type> {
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
    let mut consts: HashMap<Value, Const> = HashMap::new();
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
            for v in inst.op.operands_mut() {
                *v = resolve(*v);
            }
        }
        for v in b.term.operands_mut() {
            *v = resolve(*v);
        }
    }
}

/// Removes parameter `k` of block `b` and the matching argument of every
/// jump into `b`.
fn remove_param(f: &mut Function, b: usize, k: usize) {
    f.blocks[b].params.remove(k);
    for blk in &mut f.blocks {
        for t in blk.term.targets_mut() {
            if t.block.0 as usize == b {
                t.args.remove(k);
            }
        }
    }
}

/// A parameter whose incoming values are all one value `v` (or itself)
/// is replaced by `v`.
fn remove_trivial_params(f: &mut Function) -> bool {
    let mut changed = false;
    loop {
        let mut found = None;
        'search: for b in 1..f.blocks.len() {
            for k in 0..f.blocks[b].params.len() {
                let p = f.blocks[b].params[k].0;
                let mut incoming = HashSet::new();
                for blk in &f.blocks {
                    for t in blk.term.targets() {
                        if t.block.0 as usize == b && t.args[k] != p {
                            incoming.insert(t.args[k]);
                        }
                    }
                }
                if incoming.len() == 1 {
                    found = Some((b, k, p, *incoming.iter().next().unwrap()));
                    break 'search;
                }
            }
        }
        let Some((b, k, p, v)) = found else { return changed };
        remove_param(f, b, k);
        replace_uses(f, &HashMap::from([(p, v)]));
        changed = true;
    }
}

/// Removes instructions without effects whose results are unused, and
/// unused block parameters.
fn remove_dead(f: &mut Function) -> bool {
    let mut changed = false;
    loop {
        let mut used = HashSet::new();
        for b in &mut f.blocks {
            for inst in &b.insts {
                used.extend(inst.op.operands());
            }
            used.extend(b.term.operands_mut().into_iter().map(|v| *v));
        }
        let mut removed = false;
        for b in &mut f.blocks {
            let before = b.insts.len();
            b.insts.retain(|i| i.op.has_effects() || i.results.iter().any(|(r, _)| used.contains(r)));
            removed |= b.insts.len() != before;
        }
        // A parameter is dead if only jumps pass it along to itself.
        for b in 1..f.blocks.len() {
            let mut k = 0;
            while k < f.blocks[b].params.len() {
                let p = f.blocks[b].params[k].0;
                let used_elsewhere = f.blocks.iter().any(|blk| {
                    blk.insts.iter().any(|inst| inst.op.operands().contains(&p))
                        || match &blk.term {
                            Terminator::Branch(c, ..) if *c == p => true,
                            Terminator::Return(vs) if vs.contains(&p) => true,
                            t => t.targets().iter().any(|t| {
                                t.args.iter().enumerate().any(|(j, a)| *a == p && !(t.block.0 as usize == b && j == k))
                            }),
                        }
                });
                if used_elsewhere {
                    k += 1;
                } else {
                    remove_param(f, b, k);
                    removed = true;
                }
            }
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

/// Whether `inst` may release references (and so destroy objects).
fn may_release(inst: &Inst) -> bool {
    match &inst.op {
        Op::Call(name, _) => name != "$retain",
        Op::CallIndirect(..) => true,
        _ => false,
    }
}

/// Whether `inst` may take over (consume) the reference `v`: storing it,
/// or passing it to a runtime or collection helper, which may keep or free
/// it. User functions, dispatchers and thunks borrow their arguments; the
/// runtime library's string functions may take over only their first one
/// (the buffer they append to).
fn consumes(inst: &Inst, v: Value) -> bool {
    match &inst.op {
        Op::Store(_, x, _) => *x == v,
        Op::Call(name, args) if name.starts_with("rt:") => args.first() == Some(&v),
        Op::Call(name, args) => {
            args.contains(&v)
                && (name.starts_with("$arr")
                    || name.starts_with("$dict")
                    || name.starts_with("$destroy")
                    || name == "$release")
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
    let mut changed = false;
    for b in &mut f.blocks {
        let mut i = 0;
        while i < b.insts.len() {
            let Some((first, v)) = arc_op(&b.insts[i]) else {
                i += 1;
                continue;
            };
            let pinned = first && (params.contains(&v) || retained_before(&b.insts, i, v));
            let mut found = None;
            for j in i + 1..b.insts.len() {
                let inst = &b.insts[j];
                if let Some((kind, w)) = arc_op(inst)
                    && w == v
                {
                    if kind != first {
                        found = Some(j);
                    }
                    break;
                }
                if touches_count(inst) || consumes(inst, v) || (may_release(inst) && !pinned) {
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
