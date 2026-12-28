//! Versions of the runtime library's sort for what a program sorts: its
//! functions (`runtime.swift`) take the size of an item and the comparison as
//! arguments that never change, so for each combination there is a copy of
//! them with these as constants, and the comparison, if it is small, inlined.
//! That is most of the time a sort takes: called through its address, the
//! comparison would cost several times what it does.

use super::*;
use super::{FastMap as HashMap, FastSet as HashSet};

/// The runtime library's sort.
pub(super) const SORT: &str = "rt:_tsSort";

/// How large a comparison may be to be inlined, in instructions.
const COMPARISON: usize = 60;

/// How many of the first arguments of `name` are constants to look at.
fn constant_params(name: &str) -> usize {
    let is = |start: &str| name.starts_with(start);
    if is("rt:_sortMove") || is("rt:_sortSwap") || is("$arr_less") {
        1
    } else if name == SORT || is("rt:_sort") {
        4
    } else {
        0
    }
}

/// An argument that is a constant.
#[derive(Clone, PartialEq)]
enum Known {
    Int(i128),
    Function(String),
}

impl std::fmt::Display for Known {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Known::Int(n) => write!(f, "{n}"),
            Known::Function(name) => write!(f, "{name}"),
        }
    }
}

/// The functions that have versions, and the versions made so far.
struct Versions {
    originals: HashMap<String, Function>,
    made: HashSet<String>,
    /// Versions whose calls are still those of the original.
    new: Vec<Function>,
}

impl Versions {
    /// Makes the calls in `f` calls of versions for their constants.
    fn redirect(&mut self, f: &mut Function) {
        let mut known: HashMap<Value, Known> = HashMap::default();
        for i in f.blocks.iter().flat_map(|b| &b.insts) {
            let k = match &i.op {
                Op::Const(Const::Int(n)) => Known::Int(*n),
                Op::FuncAddr(name) => Known::Function(name.clone()),
                _ => continue,
            };
            known.extend(i.result().map(|r| (r, k)));
        }
        for op in f.blocks.iter_mut().flat_map(|b| &mut b.insts).map(|i| &mut i.op) {
            if let Op::CallIndirect(callee, args) = op
                && let Some(Known::Function(name)) = known.get(callee)
            {
                *op = Op::Call(name.clone(), std::mem::take(args));
            }
            let Op::Call(name, args) = op else { continue };
            let constants: Vec<Option<&Known>> =
                args.iter().take(constant_params(name)).map(|a| known.get(a)).collect();
            if constants.iter().all(|k| k.is_none()) {
                continue;
            }
            let part = |k: &Option<&Known>| k.map_or("_".to_string(), |k| k.to_string());
            let version = format!("$for:{}:{name}", constants.iter().map(part).collect::<Vec<_>>().join(":"));
            if self.made.insert(version.clone()) {
                let g = with_constants(&self.originals[name.as_str()], &version, &constants);
                self.new.push(g);
            }
            *name = version;
            let mut rest = constants.iter();
            args.retain(|_| !matches!(rest.next(), Some(Some(_))));
        }
    }
}

/// `f` as `name`, without the parameters that are `constants`.
fn with_constants(f: &Function, name: &str, constants: &[Option<&Known>]) -> Function {
    let mut f = f.clone();
    f.name = name.to_string();
    let entry = &mut f.blocks[0];
    let mut insts = Vec::new();
    for (k, (v, t)) in constants.iter().zip(&entry.params) {
        let op = match k {
            None => continue,
            Some(Known::Int(n)) => Op::Const(Const::Int(*n)),
            Some(Known::Function(name)) => Op::FuncAddr(name.clone()),
        };
        insts.push(Inst { results: vec![(*v, *t)], op });
    }
    insts.append(&mut entry.insts);
    entry.insts = insts;
    let mut rest = constants.iter();
    entry.params.retain(|_| !matches!(rest.next(), Some(Some(_))));
    f.params = entry.params.iter().map(|p| p.1).collect();
    opt::tidy(&mut f);
    f
}

/// Makes the versions of the sort that `m`, which has the runtime library,
/// uses. They are the program's functions, not the library's: one may be
/// suspended if the comparison may be.
pub(super) fn specialize(m: &mut Module) {
    let is_sort = |i: &Inst| matches!(&i.op, Op::Call(c, _) if c == SORT);
    if !m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts).any(is_sort) {
        return;
    }
    let originals = m.funcs.iter().filter(|f| constant_params(&f.name) > 0).map(|f| (f.name.clone(), f.clone()));
    let mut versions = Versions { originals: originals.collect(), made: HashSet::default(), new: Vec::new() };
    m.funcs.iter_mut().filter(|f| !f.name.starts_with("rt:")).for_each(|f| versions.redirect(f));
    let (mut parts, mut sorts) = (Vec::new(), Vec::new());
    while let Some(mut f) = versions.new.pop() {
        versions.redirect(&mut f);
        // The parts are what the sort does with one or two items.
        let part = f.name.contains(":rt:_sortMove") || f.name.contains(":$arr_less") && !f.name.contains(":rt:");
        if part { parts.push(f) } else { sorts.push(f) }
    }
    // First the program's comparison goes into `$arr_less...`, then that into
    // the sort.
    let mut small: HashMap<String, Function> = HashMap::default();
    small.extend(m.funcs.iter().filter(|f| !f.name.starts_with("rt:")).filter_map(comparison));
    for fs in [&mut parts, &mut sorts] {
        for f in fs.iter_mut() {
            opt::inline(f, &|name| small.get(name));
            opt::tidy(f);
        }
        small.extend(fs.iter().filter_map(comparison));
        m.funcs.append(fs);
    }
}

/// `f` with its name, if it is small enough to be inlined.
fn comparison(f: &Function) -> Option<(String, Function)> {
    let insts = || f.blocks.iter().flat_map(|b| &b.insts);
    let recursive = || insts().any(|i| matches!(&i.op, Op::Call(c, _) if *c == f.name));
    (insts().count() + f.blocks.len() <= COMPARISON && !recursive()).then(|| (f.name.clone(), f.clone()))
}
