//! tinyIR optimizations: constant folding (including branches on
//! constants), removal of unreachable blocks, removal of block parameters
//! that always receive the same value (the trivial phis that SSA
//! construction leaves behind), and dead code elimination.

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
