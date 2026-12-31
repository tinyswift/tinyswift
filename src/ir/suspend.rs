//! Tasks that suspend where a program cannot switch stacks: in the
//! interpreter and in WebAssembly. (Natively each task has a stack of its
//! own, see `crate::coro`.)
//!
//! The scheduler is part of the runtime library (`runtime.swift`, "tasks").
//! A task suspends by returning: the runtime function that makes it wait
//! sets a mode, and every function the task is in, seeing it after its
//! call, saves the values it still needs and returns too, until the
//! scheduler is reached. To resume the task, the scheduler sets another mode
//! and calls the task's function again. Each function then finds its
//! saved values, jumps to the call it was in and makes it again, until
//! the runtime function is reached, which clears the mode and returns.
//! (Binaryen's Asyncify does the same to finished Wasm modules.)
//!
//! Only functions that may be on the stack of a task when it suspends are
//! changed: those that call the waiting functions of the runtime, directly
//! or through others. A call through a function address may reach every
//! function of the same type whose address is taken.
//!
//! A changed function looks like this, for `x = f(a); g(x, b)` in a loop:
//!
//! ```text
//! entry:  mode == resuming? -> dispatch, else -> start
//! dispatch: which call? -> loop header, passing on the answer
//! header(.., call): call == 0? -> body, else -> restore
//! restore: loads b                          -> call
//! call(a, b): x = f(a); mode == suspending? -> save, else -> rest
//! save:   stores b and which call this is; returns
//! rest:   g(x, b) ...
//! ```
//!
//! Jumping into a loop goes through its header, because WebAssembly only
//! has structured control flow.

use super::*;
use std::collections::{BTreeMap, BTreeSet as Set};

/// The functions of `crate::coro` and the scheduler's for them.
const SCHEDULER: [(&str, &str); 12] = [
    ("ts_co_spawn", "rt:_tsCoSpawn"),
    ("ts_co_wake", "rt:_tsCoWake"),
    ("ts_par_mutex_lock", "rt:_tsCoHold"),
    ("ts_par_mutex_unlock", "rt:_tsCoUnhold"),
    ("ts_co_park", "rt:_tsCoPark"),
    ("ts_co_park_for", "rt:_tsCoParkFor"),
    ("ts_co_current", "rt:_tsCoRunning"),
    ("ts_co_yield", "rt:_tsCoYield"),
    ("ts_co_sleep", "rt:_tsCoSleep"),
    ("ts_co_run", "rt:_tsCoRun"),
    // Only WebAssembly has these: waiting for a WASI 0.2 pollable.
    (POLL, "rt:_tsCoPoll"),
    ("ts_co_unpoll", "rt:_tsCoUnpoll"),
];
const POLL: &str = "ts_co_poll";
/// Makes room for the state of a function that is being suspended.
pub(super) const SAVE: &str = "rt:_tsCoSave";
/// Those that suspend the running task.
pub(super) const WAITING: [&str; 6] =
    ["rt:_tsCoPark", "rt:_tsCoParkFor", "rt:_tsCoYield", "rt:_tsCoSleep", "rt:_tsCoRun", "rt:_tsCoPoll"];

/// What runs the program, and so how it waits when no task can go on.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Host {
    Interpreter,
    /// A WebAssembly module for WASI preview 1.
    Preview1,
    /// A WASI 0.2 component.
    Preview2,
}

const SUSPENDING: i128 = 1;
const RESUMING: i128 = 2;

type Signature = (Vec<Type>, Vec<Type>);

/// Makes the program call the scheduler in the runtime library, before that
/// is linked. Returns the runtime's function for `ts_host_wait`.
pub(super) fn use_scheduler(m: &mut Module, host: Host) -> &'static str {
    let mut polls = false;
    for b in m.funcs.iter_mut().flat_map(|f| &mut f.blocks) {
        b.insts.retain_mut(|i| {
            let Op::Call(name, _) = &mut i.op else { return true };
            let Some(c) = name.strip_prefix("c:") else { return true };
            let c = c.split('#').next().unwrap_or_default();
            // Tasks take turns, so nobody else wants these locks.
            if matches!(c, "ts_co_lock" | "ts_co_unlock") {
                return false;
            }
            if let Some((theirs, ours)) = SCHEDULER.iter().find(|(name, _)| *name == c) {
                polls |= *theirs == POLL;
                *name = ours.to_string();
            }
            true
        });
    }
    match host {
        // Whatever makes pollables has the functions for them.
        _ if polls => "rt:_tsWaitPolling",
        Host::Interpreter => "rt:_tsWaitSpinning",
        Host::Preview1 => "rt:_tsWaitPreview1",
        Host::Preview2 => "rt:_tsWaitPreview2",
    }
}

/// Makes every function that may have to suspend able to.
pub(super) fn instrument(m: &mut Module) {
    let calls = Calls::new(m);
    if calls.suspends.is_empty() {
        return;
    }
    // `main` is never in a task: it waits by running the others.
    let work: Vec<usize> = (0..m.funcs.len())
        .filter(|&i| m.funcs[i].name != "main" && calls.suspends.contains(&m.funcs[i].name))
        .collect();
    for i in work {
        let f = Rewriter::new(m.funcs[i].clone(), &calls).run();
        m.funcs[i] = f;
        opt::tidy(&mut m.funcs[i]);
    }
}

/// Which calls may suspend the task they are made in.
struct Calls {
    /// The functions that may, by name.
    suspends: FastSet<String>,
    /// The types of those among them whose address is taken.
    indirect: std::collections::HashSet<Signature>,
}

impl Calls {
    fn new(m: &Module) -> Calls {
        // Who calls each function, and who calls through an address.
        let mut callers: FastMap<&str, Vec<usize>> = FastMap::default();
        let mut callers_by_type: std::collections::HashMap<Signature, Vec<usize>> = Default::default();
        let mut addressed: FastSet<&str> = FastSet::default();
        for (i, f) in m.funcs.iter().enumerate().filter(|(_, f)| !f.name.starts_with("rt:")) {
            let types = opt::types(f);
            for inst in f.blocks.iter().flat_map(|b| &b.insts) {
                match &inst.op {
                    Op::Call(name, _) => callers.entry(name).or_default().push(i),
                    Op::CallIndirect(_, args) => {
                        callers_by_type.entry(call_type(&types, args, inst)).or_default().push(i);
                    }
                    Op::FuncAddr(name) => {
                        addressed.insert(name);
                    }
                    _ => {}
                }
            }
        }
        let index: FastMap<&str, &Function> = m.funcs.iter().map(|f| (f.name.as_str(), f)).collect();
        let mut calls = Calls { suspends: FastSet::default(), indirect: Default::default() };
        let mut work: Vec<&str> = WAITING.to_vec();
        while let Some(name) = work.pop() {
            let mut found = callers.get(name).cloned().unwrap_or_default();
            if addressed.contains(name) {
                let f = index[name];
                let key = (f.params.clone(), f.ret.clone());
                if !calls.indirect.contains(&key) {
                    found.extend(callers_by_type.get(&key).into_iter().flatten());
                    calls.indirect.insert(key);
                }
            }
            for i in found {
                if calls.suspends.insert(m.funcs[i].name.clone()) {
                    work.push(&m.funcs[i].name);
                }
            }
        }
        calls
    }

    fn may_suspend(&self, types: &[Type], inst: &Inst) -> bool {
        match &inst.op {
            Op::Call(name, _) => self.suspends.contains(name) || WAITING.contains(&name.as_str()),
            Op::CallIndirect(_, args) => self.indirect.contains(&call_type(types, args, inst)),
            _ => false,
        }
    }
}

/// The type of the function that `inst` calls through an address.
fn call_type(types: &[Type], args: &[Value], inst: &Inst) -> Signature {
    (args.iter().map(|a| types[a.0 as usize]).collect(), inst.results.iter().map(|r| r.1).collect())
}

/// A call that may suspend.
struct Site {
    /// The block that makes it, and nothing else ...
    call: usize,
    /// ... and the one that goes on after it.
    rest: usize,
}

struct Rewriter<'a> {
    f: Function,
    calls: &'a Calls,
    types: Vec<Type>,
    sites: Vec<Site>,
}

impl<'a> Rewriter<'a> {
    fn new(f: Function, calls: &'a Calls) -> Self {
        let types = opt::types(&f);
        Rewriter { f, calls, types, sites: Vec::new() }
    }

    fn run(mut self) -> Function {
        self.free_entry();
        self.split();
        // The values to save at each call: what is used after it.
        let live = liveness(&self.f);
        let mut saved = Vec::new();
        for s in &self.sites {
            let call = &self.f.blocks[s.call].insts[0];
            let mut keep = live[s.rest].clone();
            for (r, _) in &call.results {
                keep.remove(r);
            }
            if let Op::CallIndirect(callee, _) = &call.op {
                keep.insert(*callee);
            }
            saved.push(Vec::from_iter(keep));
        }

        // The loops around each call, outermost first, and the values that
        // get a second definition: the restored one, or a placeholder in the
        // headers of those loops.
        let loops = loops(&self.f);
        let mut paths = Vec::new();
        let mut again: Set<Value> = Set::new();
        for s in &self.sites {
            let mut path: Vec<usize> = loops.iter().filter(|(_, body)| body[s.call]).map(|(h, _)| *h).collect();
            path.sort_by_key(|h| std::cmp::Reverse(loops[h].iter().filter(|x| **x).count()));
            again.extend(&live[s.call]);
            for h in &path {
                again.extend(&live[*h]);
            }
            paths.push(path);
        }

        // Where resuming can lead: these blocks take the values as parameters.
        let mut reached = vec![false; self.f.blocks.len()];
        let mut stack: Vec<usize> = self.sites.iter().map(|s| s.call).chain(paths.iter().flatten().copied()).collect();
        while let Some(b) = stack.pop() {
            if !std::mem::replace(&mut reached[b], true) {
                stack.extend(self.f.blocks[b].term.targets().iter().map(|t| t.block.0 as usize));
            }
        }
        let extra: Vec<Vec<Value>> = (0..self.f.blocks.len())
            .map(|b| if reached[b] { live[b].intersection(&again).copied().collect() } else { Vec::new() })
            .collect();
        self.rename(&extra);

        self.save_blocks(&extra, &saved);
        self.resume(&extra, &saved, &paths);
        // Only the passes that remove reference counting read this.
        self.f.frozen.clear();
        self.f
    }

    fn value(&mut self, t: Type) -> Value {
        self.types.push(t);
        self.f.next_value += 1;
        Value(self.f.next_value - 1)
    }

    fn block(&mut self, insts: Vec<Inst>, term: Terminator) -> usize {
        self.f.blocks.push(Block { params: Vec::new(), insts, term });
        self.f.blocks.len() - 1
    }

    fn emit(&mut self, insts: &mut Vec<Inst>, t: Type, op: Op) -> Value {
        let v = self.value(t);
        insts.push(Inst { results: vec![(v, t)], op });
        v
    }

    fn int(&mut self, insts: &mut Vec<Inst>, n: i128) -> Value {
        self.emit(insts, Type::Int, Op::Const(Const::Int(n)))
    }

    /// Loads one of the runtime's words.
    fn word(&mut self, insts: &mut Vec<Inst>, at: u32) -> Value {
        let at = self.int(insts, at as i128);
        self.emit(insts, Type::Int, Op::Load(at, 0))
    }

    /// Values of the given types that nothing will look at.
    fn placeholders(&mut self, insts: &mut Vec<Inst>, types: &[Type]) -> Vec<Value> {
        let zero = |t: Type| match t {
            Type::Bool => Const::Bool(false),
            _ if t.is_float() => Const::Float(0.0),
            _ => Const::Int(0),
        };
        types.iter().map(|t| self.emit(insts, *t, Op::Const(zero(*t)))).collect()
    }

    /// Moves the entry block's code, which may be a loop, out of the way.
    fn free_entry(&mut self) {
        let start = BlockId(self.f.blocks.len() as u32);
        let params = self.f.params.clone();
        let params: Vec<(Value, Type)> = params.into_iter().map(|t| (self.value(t), t)).collect();
        let args = params.iter().map(|p| p.0).collect();
        let entry = Block { params, insts: Vec::new(), term: Terminator::Jump(Target { block: start, args }) };
        let old = std::mem::replace(&mut self.f.blocks[0], entry);
        self.f.blocks.push(old);
        for t in self.f.blocks.iter_mut().skip(1).flat_map(|b| b.term.targets_mut()) {
            if t.block.0 == 0 {
                t.block = start;
            }
        }
    }

    /// Gives every call that may suspend a block of its own.
    fn split(&mut self) {
        // The calls' own blocks, which are done.
        let mut calls: FastSet<usize> = FastSet::default();
        let mut b = 0;
        while b < self.f.blocks.len() {
            if calls.contains(&b) {
                b += 1;
                continue;
            }
            let at = self.f.blocks[b].insts.iter().position(|i| self.calls.may_suspend(&self.types, i));
            let Some(i) = at else {
                b += 1;
                continue;
            };
            let n = self.f.blocks.len();
            let to = |b: usize| Terminator::Jump(Target { block: BlockId(b as u32), args: Vec::new() });
            let block = &mut self.f.blocks[b];
            let rest = block.insts.split_off(i + 1);
            let call = block.insts.pop().expect("the call");
            let term = std::mem::replace(&mut block.term, to(n));
            self.block(vec![call], to(n + 1));
            self.block(rest, term);
            self.sites.push(Site { call: n, rest: n + 1 });
            // The next turns find the calls in `rest`.
            calls.insert(n);
            b += 1;
        }
    }

    /// Makes the values in `extra[b]` parameters of block `b`, and every use
    /// refer to the definition that reaches it.
    fn rename(&mut self, extra: &[Vec<Value>]) {
        for (b, extra) in extra.iter().enumerate() {
            let mut names: FastMap<Value, Value> = FastMap::default();
            for v in extra {
                let t = self.types[v.0 as usize];
                let p = self.value(t);
                self.f.blocks[b].params.push((p, t));
                names.insert(*v, p);
            }
            let rename = |v: &mut Value| *v = names.get(v).copied().unwrap_or(*v);
            for inst in &mut self.f.blocks[b].insts {
                inst.op.for_each_operand_mut(rename);
            }
            self.f.blocks[b].term.for_each_operand_mut(rename);
        }
        for b in 0..extra.len() {
            // The block's own names again, for the arguments it adds.
            let first = self.f.blocks[b].params.len() - extra[b].len();
            let names: FastMap<Value, Value> =
                extra[b].iter().copied().zip(self.f.blocks[b].params[first..].iter().map(|p| p.0)).collect();
            for t in self.f.blocks[b].term.targets_mut() {
                t.args.extend(extra[t.block.0 as usize].iter().map(|v| names.get(v).copied().unwrap_or(*v)));
            }
        }
    }

    /// After each call: if the task is being suspended, saves the values
    /// in `saved` and the call's number, from 1, and returns.
    fn save_blocks(&mut self, extra: &[Vec<Value>], saved: &[Vec<Value>]) {
        for k in 0..self.sites.len() {
            let Site { call, rest } = self.sites[k];
            // The call's block has them all as parameters.
            let names: Vec<Value> = saved[k]
                .iter()
                .map(|v| self.f.blocks[call].params[extra[call].binary_search(v).expect("live there")].0)
                .collect();
            let mut insts = Vec::new();
            let size = self.int(&mut insts, 8 * (saved[k].len() as i128 + 1));
            let area = self.emit(&mut insts, Type::Int, Op::Call(SAVE.into(), vec![size]));
            for (i, v) in names.iter().enumerate() {
                insts.push(Inst { results: Vec::new(), op: Op::Store(area, *v, 8 * i as u32) });
            }
            let number = self.int(&mut insts, k as i128 + 1);
            insts.push(Inst { results: Vec::new(), op: Op::Store(area, number, 8 * names.len() as u32) });
            let ret = self.f.ret.clone();
            let results = self.placeholders(&mut insts, &ret);
            let save = self.block(insts, Terminator::Return(results));

            let mut check = Vec::new();
            let mode = self.word(&mut check, rt::TASK_MODE);
            let suspending = self.int(&mut check, SUSPENDING);
            let c = self.emit(&mut check, Type::Bool, Op::Binary(BinOp::Eq, mode, suspending));
            let block = &mut self.f.blocks[call];
            block.insts.append(&mut check);
            let Terminator::Jump(on) = block.term.clone() else { unreachable!("made by `split`") };
            debug_assert_eq!(on.block.0 as usize, rest);
            block.term = Terminator::Branch(c, Target { block: BlockId(save as u32), args: Vec::new() }, on);
        }
    }

    /// Where execution goes when the task is resumed: from the entry, through
    /// the headers of the loops around the call, to a block that restores
    /// the values saved there.
    fn resume(&mut self, extra: &[Vec<Value>], saved: &[Vec<Value>], paths: &[Vec<usize>]) {
        // Restores the values of each call, and jumps to it.
        let mut restore = Vec::new();
        for (k, saved) in saved.iter().enumerate() {
            let call = self.sites[k].call;
            let mut insts = Vec::new();
            let end = self.word(&mut insts, rt::TASK_STATE_END);
            let size = self.int(&mut insts, 8 * (saved.len() as i128 + 1));
            let area = self.emit(&mut insts, Type::Int, Op::Binary(BinOp::WSub, end, size));
            let at = self.int(&mut insts, rt::TASK_STATE_END as i128);
            insts.push(Inst { results: Vec::new(), op: Op::Store(at, area, 0) });
            let mut args = Vec::new();
            for v in &extra[call] {
                let t = self.types[v.0 as usize];
                args.push(match saved.binary_search(v) {
                    Ok(i) => self.emit(&mut insts, t, Op::Load(area, 8 * i as u32)),
                    Err(_) => self.placeholders(&mut insts, &[t])[0],
                });
            }
            restore.push(self.block(insts, Terminator::Jump(Target { block: BlockId(call as u32), args })));
        }

        // The headers take one more parameter: the number of the call to
        // resume, or 0.
        let headers: Set<usize> = paths.iter().flatten().copied().collect();
        for b in 0..self.f.blocks.len() {
            if self.f.blocks[b].term.targets().iter().any(|t| headers.contains(&(t.block.0 as usize))) {
                let mut insts = std::mem::take(&mut self.f.blocks[b].insts);
                let zero = self.int(&mut insts, 0);
                self.f.blocks[b].insts = insts;
                for t in self.f.blocks[b].term.targets_mut() {
                    if headers.contains(&(t.block.0 as usize)) {
                        t.args.push(zero);
                    }
                }
            }
        }
        for &h in &headers {
            let number = self.value(Type::Int);
            self.f.blocks[h].params.push((number, Type::Int));
        }
        // Where the way to call `k` leads after `depth` loop headers.
        let next = |k: usize, depth: usize| match paths[k].get(depth) {
            Some(h) => Goal::Loop(*h),
            None => Goal::Call(restore[k]),
        };
        for &h in &headers {
            let ways: Vec<(usize, Goal)> = (0..paths.len())
                .filter_map(|k| paths[k].iter().position(|x| *x == h).map(|depth| (k + 1, next(k, depth + 1))))
                .collect();
            let number = self.f.blocks[h].params.last().expect("just added").0;
            let dispatch = self.dispatch(number, &ways);
            let insts = std::mem::take(&mut self.f.blocks[h].insts);
            let term = std::mem::replace(&mut self.f.blocks[h].term, Terminator::Unreachable);
            let body = self.block(insts, term);
            self.f.blocks[h].term = self.if_equal(h, number, 0, body, dispatch);
        }

        let ways: Vec<(usize, Goal)> = (0..paths.len()).map(|k| (k + 1, next(k, 0))).collect();
        let mut insts = Vec::new();
        let end = self.word(&mut insts, rt::TASK_STATE_END);
        let eight = self.int(&mut insts, 8);
        let last = self.emit(&mut insts, Type::Int, Op::Binary(BinOp::WSub, end, eight));
        let number = self.emit(&mut insts, Type::Int, Op::Load(last, 0));
        let dispatch = self.dispatch(number, &ways);
        let resume = self.block(insts, Terminator::Jump(Target { block: BlockId(dispatch as u32), args: Vec::new() }));
        let start = std::mem::replace(&mut self.f.blocks[0].term, Terminator::Unreachable);
        let start = self.block(Vec::new(), start);
        let mut insts = std::mem::take(&mut self.f.blocks[0].insts);
        let mode = self.word(&mut insts, rt::TASK_MODE);
        self.f.blocks[0].insts = insts;
        self.f.blocks[0].term = self.if_equal(0, mode, RESUMING, resume, start);
    }

    /// Ends block `b` with a comparison: on to `yes` if `v` is `n`, else `no`.
    fn if_equal(&mut self, b: usize, v: Value, n: i128, yes: usize, no: usize) -> Terminator {
        let mut insts = std::mem::take(&mut self.f.blocks[b].insts);
        let n = self.int(&mut insts, n);
        let c = self.emit(&mut insts, Type::Bool, Op::Binary(BinOp::Eq, v, n));
        self.f.blocks[b].insts = insts;
        let to = |b: usize| Target { block: BlockId(b as u32), args: Vec::new() };
        Terminator::Branch(c, to(yes), to(no))
    }

    /// A block that goes where `ways` (sorted) says for `number`.
    fn dispatch(&mut self, number: Value, ways: &[(usize, Goal)]) -> usize {
        let to = |b: usize, args: Vec<Value>| Target { block: BlockId(b as u32), args };
        let mut insts = Vec::new();
        if ways.iter().all(|w| w.1 == ways[0].1) {
            let target = match ways[0].1 {
                Goal::Call(restore) => to(restore, Vec::new()),
                Goal::Loop(h) => {
                    let mut types: Vec<Type> = self.f.blocks[h].params.iter().map(|p| p.1).collect();
                    types.pop();
                    let mut args = self.placeholders(&mut insts, &types);
                    args.push(number);
                    to(h, args)
                }
            };
            return self.block(insts, Terminator::Jump(target));
        }
        let (low, high) = ways.split_at(ways.len() / 2);
        let (low, first) = (self.dispatch(number, low), high[0].0);
        let high = self.dispatch(number, high);
        let first = self.int(&mut insts, first as i128);
        let c = self.emit(&mut insts, Type::Bool, Op::Binary(BinOp::Lt, number, first));
        self.block(insts, Terminator::Branch(c, to(low, Vec::new()), to(high, Vec::new())))
    }
}

/// The next stop on the way to a call: the header of a loop around it, or the
/// block that restores its values.
#[derive(Clone, Copy, PartialEq)]
enum Goal {
    Loop(usize),
    Call(usize),
}

/// The values each block needs from the ones before it.
fn liveness(f: &Function) -> Vec<Set<Value>> {
    let words = (f.next_value as usize).div_ceil(64);
    let set = |s: &mut [u64], v: Value| s[v.0 as usize / 64] |= 1 << (v.0 % 64);
    // What each block uses before defining it, and what it defines.
    let mut live = vec![vec![0u64; words]; f.blocks.len()];
    let mut defined = live.clone();
    for (b, blk) in f.blocks.iter().enumerate() {
        blk.params.iter().for_each(|(p, _)| set(&mut defined[b], *p));
        for inst in &blk.insts {
            // Definitions come before uses, so the order doesn't matter.
            inst.op.for_each_operand(|v| set(&mut live[b], v));
            inst.results.iter().for_each(|(r, _)| set(&mut defined[b], *r));
        }
        blk.term.clone().for_each_operand_mut(|v| set(&mut live[b], *v));
        live[b].iter_mut().zip(&defined[b]).for_each(|(l, d)| *l &= !d);
    }
    let mut changed = true;
    while changed {
        changed = false;
        for b in (0..f.blocks.len()).rev() {
            for t in f.blocks[b].term.targets() {
                for w in 0..words {
                    let new = live[b][w] | live[t.block.0 as usize][w] & !defined[b][w];
                    changed |= new != live[b][w];
                    live[b][w] = new;
                }
            }
        }
    }
    let has = |s: &[u64], v: u32| s[v as usize / 64] >> (v % 64) & 1 == 1;
    live.iter().map(|s| (0..f.next_value).filter(|v| has(s, *v)).map(Value).collect()).collect()
}

/// The loops of a function: their headers, and which blocks are in them.
fn loops(f: &Function) -> BTreeMap<usize, Vec<bool>> {
    let doms = Dominators::new(f);
    let mut out: BTreeMap<usize, Vec<bool>> = BTreeMap::new();
    for &b in &doms.order {
        for t in f.blocks[b].term.targets() {
            let h = t.block.0 as usize;
            if !doms.dominates(h, b) {
                continue;
            }
            let body = out.entry(h).or_insert_with(|| {
                let mut body = vec![false; f.blocks.len()];
                body[h] = true;
                body
            });
            let mut stack = vec![b];
            while let Some(x) = stack.pop() {
                if !std::mem::replace(&mut body[x], true) {
                    stack.extend(&doms.preds[x]);
                }
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Both compiled forms of the program behave the same when its tasks
    /// suspend in nested loops, with values of every type alive.
    #[test]
    fn values_survive_in_nested_loops() {
        let src = "
            func pause(_ n: Int) async -> Int {
                await Task.yield()
                return n
            }
            func work(_ id: Int, _ scale: Double, _ small: Float, _ on: Bool) async -> String {
                var text = \"\"
                var total: UInt8 = 0
                for i in 0..<3 {
                    let row = Double(i) * scale
                    for j in 0..<2 where on {
                        let a = await pause(i * j)
                        total &+= UInt8(a) &+ 100
                        let b = await pause(a + 1)
                        text += \"\\(a)\\(b) \"
                    }
                    text += \"\\(row) \\(await pause(id)) \\(small) \"
                }
                return text + \"\\(total)\"
            }
            func both() async {
                let a = Task { await work(1, 0.5, 1.25, true) }
                let b = Task { await work(2, 1.5, 2.5, false) }
                print(await a.value)
                print(await b.value)
            }
            await both()
        ";
        let want = "01 01 0.0 1 1.25 01 12 0.5 1 1.25 01 23 1.0 1 1.25 91\n\
                    0.0 2 2.5 1.5 2 2.5 3.0 2 2.5 0\n";
        let checked = crate::check(src).unwrap_or_else(|d| panic!("{}", d.message)).one_thread();
        for optimize in [false, true] {
            let mut m = lower::lower(&checked, "main").unwrap_or_else(|d| panic!("{}", d.message));
            if optimize {
                opt::optimize_program(&mut m);
            }
            rt::link_portable(&mut m, Host::Interpreter);
            assert_eq!(verify(&m), Ok(()));
            let mut out = String::new();
            // Nothing leaks either.
            assert_eq!(interp::run(&m, &mut out), Ok(0));
            assert_eq!(out, want);
        }
    }

    /// Code that never waits stays as it was, in programs with tasks too.
    #[test]
    fn only_what_waits_is_changed() {
        let src = "
            func plain(_ n: Int) -> Int { return n < 2 ? n : plain(n - 1) + plain(n - 2) }
            func waits(_ n: Int) async -> Int {
                if n > 0 {
                    await Task.yield()
                    return await waits(n - 1)
                }
                return plain(10)
            }
            let t = Task { await waits(3) }
            print(await t.value)
        ";
        let checked = crate::check(src).unwrap_or_else(|d| panic!("{}", d.message)).one_thread();
        let mut m = lower::lower(&checked, "main").unwrap_or_else(|d| panic!("{}", d.message));
        opt::optimize_program(&mut m);
        let wait = use_scheduler(&mut m, Host::Interpreter);
        rt::link_with(&mut m, Some(wait));
        let before = m.clone();
        instrument(&mut m);
        let same = |name: &str| before.func(name) == m.func(name);
        let named =
            |part: &str| m.funcs.iter().map(|f| f.name.clone()).filter(|n| n.contains(part)).collect::<Vec<_>>();
        assert!(!named("plain").is_empty() && !named("waits").is_empty());
        assert!(named("plain").iter().all(|n| same(n)));
        assert!(named("waits").iter().all(|n| !same(n)));
        assert!(same("main") && same("$release"));
    }
}
