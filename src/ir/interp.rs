//! A reference interpreter for tinyIR. It defines what each instruction
//! means (Swift's trapping arithmetic, smart shifts, checked conversions,
//! `print` formatting) and lets the test suite run lowered programs and
//! compare them with the C backend before other backends exist.

use super::*;
use crate::ast::Type;
use std::collections::HashMap;

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Val {
    Int(i128),
    Float(f64),
    Bool(bool),
    Void,
}

/// A trap: the program stops with this message on stderr.
#[derive(Debug, PartialEq)]
pub struct Trap(pub String);

/// Stands before the status in the message of a program that called `exit`.
const EXIT: &str = "\0exit ";

impl Trap {
    /// The status of a program that called `exit`, and how many heap blocks
    /// were still allocated then.
    pub fn exit_status(&self) -> Option<(i32, u64)> {
        let (status, live) = self.0.strip_prefix(EXIT)?.split_once(' ')?;
        Some((status.parse().ok()?, live.parse().ok()?))
    }
}

/// Runs the module's `main` (linked with the runtime library), appending
/// its output to `out`. Returns how many heap blocks are still allocated
/// at the end.
pub fn run(m: &Module, out: &mut String) -> Result<u64, Trap> {
    run_limited(m, out, u64::MAX)
}

/// Like `run`, but traps after executing `steps` basic blocks (for running
/// untrusted programs, such as from an AI agent, without hanging). The
/// program cannot touch files.
pub fn run_limited(m: &Module, out: &mut String, steps: u64) -> Result<u64, Trap> {
    run_with(m, out, steps, Process { args: vec!["main".into()], stdin: None, files: false, errors: None })
}

/// `run_limited` on a thread with enough stack for deeply recursive
/// programs: the output, what went to standard error and how it ended.
pub fn run_sandboxed(m: Module, steps: u64) -> (String, String, Result<u64, Trap>) {
    std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(move || {
            let (mut out, mut errors) = (String::new(), String::new());
            let process = Process { args: vec!["main".into()], stdin: None, files: false, errors: Some(&mut errors) };
            let r = run_with(&m, &mut out, steps, process);
            (out, errors, r)
        })
        .expect("interpreter thread")
        .join()
        .unwrap_or_else(|_| (String::new(), String::new(), Err(Trap("internal error: the interpreter crashed".into()))))
}

/// What a program sees of its process: its command-line arguments (the
/// first is the program's path) and its standard input (empty if `None`).
/// The time of a clock (see [`Op::Now`]) in nanoseconds.
fn now(clock: u8) -> i128 {
    use std::time::{Instant, SystemTime, UNIX_EPOCH};
    static START: std::sync::OnceLock<Instant> = std::sync::OnceLock::new();
    if clock == crate::ir::CLOCK_WALL {
        SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |d| d.as_nanos() as i128)
    } else {
        START.get_or_init(Instant::now).elapsed().as_nanos() as i128 + 1
    }
}

pub struct Process<'a> {
    pub args: Vec<String>,
    pub stdin: Option<&'a mut dyn std::io::Read>,
    /// Whether the program may open and delete files (when false, every
    /// attempt fails, as for a missing file).
    pub files: bool,
    /// Where its standard error goes, or to this process's.
    pub errors: Option<&'a mut String>,
}

/// Like `run_limited`, with arguments and standard input.
pub fn run_with<'a>(m: &'a Module, out: &'a mut String, steps: u64, process: Process<'a>) -> Result<u64, Trap> {
    let (data, strings) = super::rt::StaticData::new(m);
    let (segments, pages) = data.segments();
    let mut it = Interp {
        m,
        funcs: m.funcs.iter().rev().map(|f| (f.name.as_str(), f)).collect(),
        out,
        process,
        // Standard input, output and error are none of these.
        files: vec![None, None, None],
        fuel: steps,
        globals: HashMap::new(),
        types: HashMap::new(),
        depth: 0,
        memory: vec![0; pages * PAGE],
        strings,
    };
    for (at, bytes) in segments {
        let at = at as usize;
        it.memory[at..at + bytes.len()].copy_from_slice(&bytes);
    }
    for (g, t) in &m.globals {
        it.globals.insert(g.clone(), zero(*t));
    }
    it.call("main", vec![])?;
    Ok(it.live())
}

/// Class references are compared as unsigned addresses.
fn address_as_int(t: Type) -> Type {
    if let Type::Class(_) | Type::Array(_) | Type::Dict(_) | Type::String | Type::Character | Type::Object = t {
        Type::UInt64
    } else {
        t
    }
}

/// Linear memory grows in pages of 64 KiB, like WebAssembly's.
pub const PAGE: usize = 1 << 16;
/// The memory a program starts with: the runtime's data and scratch space
/// in the first page, the heap from the second.
pub const INITIAL_PAGES: usize = 2;
/// 4 GiB, the most a 32-bit WebAssembly memory can have.
const MAX_PAGES: i128 = 1 << 16;

/// The width in memory of a scalar of type `t`, in bytes.
fn width(t: Type) -> usize {
    match t {
        Type::Bool => 1,
        Type::Float => 4,
        Type::Double => 8,
        _ => t.int_info().map_or(8, |(bits, _)| bits as usize / 8),
    }
}

fn zero(t: Type) -> Val {
    if t.is_float() {
        Val::Float(0.0)
    } else if t == Type::Bool {
        Val::Bool(false)
    } else {
        Val::Int(0)
    }
}

struct Interp<'a> {
    m: &'a Module,
    /// The module's functions by name.
    funcs: FastMap<&'a str, &'a Function>,
    out: &'a mut String,
    process: Process<'a>,
    /// Open files: handle `i` is `files[i]`.
    files: Vec<Option<std::fs::File>>,
    globals: HashMap<String, Val>,
    /// The type of every value, per function.
    types: HashMap<String, Vec<Type>>,
    depth: usize,
    /// Basic blocks left to run.
    fuel: u64,
    /// Linear memory for the runtime library's intrinsics.
    memory: Vec<u8>,
    /// The address of each string literal's static object.
    strings: HashMap<String, u32>,
}

fn fatal(msg: &str) -> Trap {
    Trap(format!("Fatal error: {msg}"))
}

/// Reduces `v` to the width and signedness of integer type `t`.
pub fn wrap(v: i128, t: Type) -> i128 {
    let (bits, signed) = t.int_info().expect("integer type");
    let mask = (1i128 << bits) - 1;
    let u = v & mask;
    if signed && u >> (bits - 1) == 1 { u - (1i128 << bits) } else { u }
}

fn in_range(v: i128, t: Type) -> bool {
    let (lo, hi) = t.int_range().expect("integer type");
    lo <= v && v <= hi
}

fn int(v: Val) -> i128 {
    match v {
        Val::Int(i) => i,
        other => panic!("expected an integer, found {other:?}"),
    }
}

fn float(v: Val) -> f64 {
    match v {
        Val::Float(f) => f,
        other => panic!("expected a float, found {other:?}"),
    }
}

fn boolean(v: Val) -> bool {
    match v {
        Val::Bool(b) => b,
        other => panic!("expected a Bool, found {other:?}"),
    }
}

/// Rounds to `Float` precision when `t` is `Float`.
fn fp(v: f64, t: Type) -> f64 {
    if t == Type::Float { v as f32 as f64 } else { v }
}

fn shl(a: i128, n: i128, t: Type) -> i128 {
    let bits = t.int_info().unwrap().0 as i128;
    if n < 0 {
        return shr(a, -n, t);
    }
    if n >= bits { 0 } else { wrap(a << n, t) }
}

fn shr(a: i128, n: i128, t: Type) -> i128 {
    let bits = t.int_info().unwrap().0 as i128;
    if n < 0 {
        return shl(a, -n, t);
    }
    if n >= bits { if a < 0 { -1 } else { 0 } } else { a >> n }
}

/// Evaluates a binary operation on operands of type `t`.
pub fn binary(op: BinOp, a: Val, b: Val, t: Type) -> Result<Val, Trap> {
    use BinOp::*;
    let t = address_as_int(t);
    if let (Val::Bool(x), Val::Bool(y)) = (a, b) {
        return Ok(Val::Bool(match op {
            Eq => x == y,
            Ne => x != y,
            And => x && y,
            Or => x || y,
            _ => panic!("bad Bool operation {op:?}"),
        }));
    }
    if t.is_float() {
        let (x, y) = (float(a), float(b));
        return Ok(match op {
            Add => Val::Float(fp(x + y, t)),
            Sub => Val::Float(fp(x - y, t)),
            Mul => Val::Float(fp(x * y, t)),
            Div => Val::Float(fp(x / y, t)),
            Eq => Val::Bool(x == y),
            Ne => Val::Bool(x != y),
            Lt => Val::Bool(x < y),
            Le => Val::Bool(x <= y),
            Gt => Val::Bool(x > y),
            Ge => Val::Bool(x >= y),
            _ => panic!("bad floating-point operation {op:?}"),
        });
    }
    let (x, y) = (int(a), int(b));
    let checked = |r: i128| if in_range(r, t) { Ok(Val::Int(r)) } else { Err(fatal("Arithmetic overflow")) };
    let signed = t.int_info().unwrap().1;
    let min = t.int_range().unwrap().0;
    Ok(match op {
        Add => checked(x + y)?,
        Sub => checked(x - y)?,
        Mul => checked(x.checked_mul(y).unwrap_or(i128::MAX))?,
        Div => {
            if y == 0 {
                return Err(fatal("Division by zero"));
            }
            if signed && x == min && y == -1 {
                return Err(fatal("Division results in an overflow"));
            }
            Val::Int(x / y)
        }
        Rem => {
            if y == 0 {
                return Err(fatal("Division by zero in remainder operation"));
            }
            if signed && y == -1 {
                if x == min {
                    return Err(fatal("Division results in an overflow in remainder operation"));
                }
                return Ok(Val::Int(0));
            }
            Val::Int(x % y)
        }
        WAdd => Val::Int(wrap(x.wrapping_add(y), t)),
        WSub => Val::Int(wrap(x.wrapping_sub(y), t)),
        WMul => Val::Int(wrap(x.wrapping_mul(y), t)),
        BitAnd => Val::Int(x & y),
        BitOr => Val::Int(x | y),
        BitXor => Val::Int(wrap(x ^ y, t)),
        Shl => Val::Int(shl(x, y, t)),
        Shr => Val::Int(shr(x, y, t)),
        MShl => {
            let bits = t.int_info().unwrap().0 as i128;
            Val::Int(wrap(x << (y & (bits - 1)), t))
        }
        MShr => {
            let bits = t.int_info().unwrap().0 as i128;
            Val::Int(x >> (y & (bits - 1)))
        }
        Eq => Val::Bool(x == y),
        Ne => Val::Bool(x != y),
        Lt => Val::Bool(x < y),
        Le => Val::Bool(x <= y),
        Gt => Val::Bool(x > y),
        Ge => Val::Bool(x >= y),
        And | Or | Identical | NotIdentical => panic!("bad integer operation {op:?}"),
    })
}

/// Converts `v` of type `from` to numeric type `to`, trapping like Swift's
/// `Int(_:)` initializers when the value does not fit.
pub fn convert(v: Val, from: Type, to: Type) -> Result<Val, Trap> {
    if to.is_float() {
        return Ok(Val::Float(match v {
            Val::Int(i) => fp(i as f64, to),
            Val::Float(f) => fp(f, to),
            _ => panic!("bad conversion"),
        }));
    }
    let (bits, signed) = to.int_info().unwrap();
    match v {
        Val::Int(i) => {
            if !signed && i < 0 {
                return Err(fatal("Negative value is not representable"));
            }
            if !in_range(i, to) {
                return Err(fatal("Not enough bits to represent the passed value"));
            }
            Ok(Val::Int(i))
        }
        Val::Float(f) => {
            let why = |w: &str| fatal(&format!("{from} value cannot be converted to {to} because {w}"));
            if f.is_nan() || f.is_infinite() {
                return Err(why("it is either infinite or NaN"));
            }
            let t = f.trunc();
            let low = if signed { t < -(2f64.powi(bits as i32 - 1)) } else { t < 0.0 };
            if low {
                return Err(why("the result would be less than the minimum"));
            }
            if t >= 2f64.powi(if signed { bits as i32 - 1 } else { bits as i32 }) {
                return Err(why("the result would be greater than the maximum"));
            }
            Ok(Val::Int(t as i128))
        }
        _ => panic!("bad conversion"),
    }
}

/// Swift's `description` of a floating-point value: the shortest digits
/// that round-trip, in positional form unless very small or large.
pub fn format_float(v: f64, is_float: bool) -> String {
    if v.is_nan() {
        return "nan".into();
    }
    if v.is_infinite() {
        return if v < 0.0 { "-inf".into() } else { "inf".into() };
    }
    if v == 0.0 {
        return if v.is_sign_negative() { "-0.0".into() } else { "0.0".into() };
    }
    let sci = if is_float { format!("{:e}", v as f32) } else { format!("{v:e}") };
    let (mant, exp) = sci.split_once('e').unwrap();
    let exp10: i32 = exp.parse().unwrap();
    let neg = mant.starts_with('-');
    let digits: String = mant.chars().filter(|c| c.is_ascii_digit()).collect();
    let n = digits.len() as i32;
    let mut s = String::new();
    if neg {
        s.push('-');
    }
    let limit = if is_float { 16777216.0 } else { 9007199254740992.0 };
    if exp10 < -4 || v.abs() > limit {
        s.push_str(&digits[..1]);
        if n > 1 {
            s.push('.');
            s.push_str(&digits[1..]);
        }
        s.push_str(&format!("e{}{:02}", if exp10 < 0 { '-' } else { '+' }, exp10.abs()));
    } else if exp10 < 0 {
        s.push_str("0.");
        for _ in 0..(-exp10 - 1) {
            s.push('0');
        }
        s.push_str(&digits);
    } else {
        for i in 0..=exp10 {
            s.push(digits.as_bytes().get(i as usize).map(|b| *b as char).unwrap_or('0'));
        }
        s.push('.');
        if n > exp10 + 1 {
            s.push_str(&digits[(exp10 + 1) as usize..]);
        } else {
            s.push('0');
        }
    }
    s
}

impl Interp<'_> {
    /// C's `malloc`, `realloc` and `free`, with memory of the runtime's: its
    /// size is in the 16 bytes before it.
    fn c_memory(&mut self, name: &str, args: &[Val]) -> Result<Option<Val>, Trap> {
        const HEAD: usize = 16;
        let (old, size) = match (name, args) {
            ("malloc", [Val::Int(size)]) => (0, *size),
            ("realloc", [Val::Int(p), Val::Int(size)]) => (*p as usize, *size),
            ("free", [Val::Int(p)]) => (*p as usize, 0),
            _ => return Ok(None),
        };
        if !self.funcs.contains_key("rt:_tsAlloc") || !self.funcs.contains_key("rt:_tsFree") {
            return Ok(None);
        }
        let mut new = 0;
        if name != "free" {
            let Val::Int(p) = self.call("rt:_tsAlloc", vec![Val::Int(size + HEAD as i128)])?[0] else {
                unreachable!("an address is a number")
            };
            new = p as usize + HEAD;
            self.memory[new - HEAD..new - HEAD + 8].copy_from_slice(&(size as u64).to_le_bytes());
        }
        if old != 0 {
            let had = u64::from_le_bytes(self.memory[old - HEAD..old - HEAD + 8].try_into().unwrap()) as usize;
            if new != 0 {
                self.memory.copy_within(old..old + had.min(size as usize), new);
            }
            self.call("rt:_tsFree", vec![Val::Int((old - HEAD) as i128), Val::Int((had + HEAD) as i128)])?;
        }
        Ok(Some(Val::Int(new as i128)))
    }

    /// How many heap blocks are allocated.
    fn live(&self) -> u64 {
        let at = super::rt::LIVE_BLOCKS as usize;
        u64::from_le_bytes(self.memory[at..at + 8].try_into().unwrap())
    }

    fn value_types(&mut self, f: &Function) -> Vec<Type> {
        if let Some(t) = self.types.get(&f.name) {
            return t.clone();
        }
        let mut types = vec![Type::Void; f.next_value as usize];
        for b in &f.blocks {
            for (v, t) in &b.params {
                types[v.0 as usize] = *t;
            }
            for i in &b.insts {
                for (r, t) in &i.results {
                    types[r.0 as usize] = *t;
                }
            }
        }
        self.types.insert(f.name.clone(), types.clone());
        types
    }

    /// Stops a program that counts a reference to an object that is freed.
    /// The first word of a free block links to the next one, so it is zero or
    /// an address, which hardly any object has references. (What is below
    /// 4096 is no object: `$retain` leaves it, too.)
    fn check_alive(&self, at: usize) -> Result<(), Trap> {
        let Some(count) = self.memory.get(at..at + 8).filter(|_| at >= 4096) else { return Ok(()) };
        let count = u64::from_le_bytes(count.try_into().unwrap());
        if count == 0 || (count >= 65536 && count < self.memory.len() as u64 && count % 8 == 0) {
            return Err(Trap(format!("Fatal error: internal error: the object at {at} is used after it was freed")));
        }
        Ok(())
    }

    fn call(&mut self, name: &str, args: Vec<Val>) -> Result<Vec<Val>, Trap> {
        if let Some(c) = name.strip_prefix("c:") {
            if let Some((module, f)) = crate::ast::wasm_import(c) {
                return Err(Trap(format!(
                    "Fatal error: the tinyIR interpreter cannot call '{f}' of Wasm module '{module}'"
                )));
            }
            let c = c.split('#').next().unwrap_or(c);
            if let ("exit", Some(Val::Int(status))) = (c, args.first()) {
                return Err(Trap(format!("{EXIT}{status} {}", self.live())));
            }
            if let Some(r) = self.c_memory(c, &args)? {
                return Ok(vec![r]);
            }
            return c_call(c, &args)
                .map(|v| vec![v])
                .ok_or_else(|| Trap(format!("Fatal error: the tinyIR interpreter cannot call the C function '{c}'")));
        }
        if let ("$retain" | "$release", Some(Val::Int(at))) = (name, args.first()) {
            self.check_alive(*at as usize)?;
        }
        let f = *self.funcs.get(name).unwrap_or_else(|| panic!("unknown function @{name}"));
        self.depth += 1;
        if self.depth > 100_000 {
            return Err(Trap("Fatal error: stack overflow".into()));
        }
        let types = self.value_types(f);
        let mut vals = vec![Val::Void; f.next_value as usize];
        let mut block = 0usize;
        let mut incoming = args;
        loop {
            if self.fuel == 0 {
                return Err(Trap("Fatal error: the program ran too long (step limit reached)".into()));
            }
            self.fuel -= 1;
            let b = &f.blocks[block];
            for ((p, _), v) in b.params.iter().zip(incoming.drain(..)) {
                vals[p.0 as usize] = v;
            }
            for inst in &b.insts {
                let get = |v: &Value| vals[v.0 as usize];
                let ty = inst.results.first().map_or(Type::Void, |r| r.1);
                let direct = match &inst.op {
                    Op::Call(name, args) => Some((name.as_str(), args.iter().map(get).collect::<Vec<_>>())),
                    Op::CallIndirect(callee, args) => {
                        let at = int(get(callee)) as usize;
                        Some((self.m.funcs[at].name.as_str(), args.iter().map(get).collect()))
                    }
                    _ => None,
                };
                if let Some((name, args)) = direct {
                    let rs = self.call(name, args)?;
                    for ((res, _), r) in inst.results.iter().zip(rs) {
                        vals[res.0 as usize] = r;
                    }
                    continue;
                }
                let r = match &inst.op {
                    Op::Const(Const::Int(i)) => Val::Int(*i),
                    Op::Const(Const::Float(x)) => Val::Float(fp(*x, ty)),
                    Op::Const(Const::Bool(x)) => Val::Bool(*x),
                    Op::Binary(op, a, b) => binary(*op, get(a), get(b), types[a.0 as usize])?,
                    Op::Unary(op, a) => match (op, get(a)) {
                        (UnaryOp::Neg, Val::Int(x)) => binary(BinOp::Sub, Val::Int(0), Val::Int(x), ty)?,
                        (UnaryOp::Neg, Val::Float(x)) => Val::Float(-x),
                        (UnaryOp::Not, Val::Bool(x)) => Val::Bool(!x),
                        (UnaryOp::BitNot, Val::Int(x)) => Val::Int(wrap(!x, ty)),
                        (op, v) => panic!("bad unary {op:?} on {v:?}"),
                    },
                    Op::Convert(a) => convert(get(a), types[a.0 as usize], ty)?,
                    Op::Truncate(a) => Val::Int(wrap(int(get(a)), ty)),
                    Op::Call(..) | Op::CallIndirect(..) => unreachable!(),
                    Op::FuncAddr(name) => {
                        Val::Int(self.m.funcs.iter().position(|f| f.name == *name).expect("verified") as i128)
                    }
                    Op::LoadGlobal(g) => self.globals[g],
                    Op::StoreGlobal(g, v) => {
                        self.globals.insert(g.clone(), get(v));
                        Val::Void
                    }
                    Op::Print(v) => {
                        let s = match get(v) {
                            Val::Int(i) => i.to_string(),
                            Val::Float(x) => format_float(x, types[v.0 as usize] == Type::Float),
                            Val::Bool(b) => b.to_string(),
                            Val::Void => "()".into(),
                        };
                        self.out.push_str(&s);
                        Val::Void
                    }
                    Op::PrintStr(s) => {
                        self.out.push_str(s);
                        Val::Void
                    }
                    Op::Load(a, off) => {
                        let at = int(get(a)) as usize + *off as usize;
                        let n = width(ty);
                        let mut b = [0u8; 16];
                        b[..n].copy_from_slice(&self.memory[at..at + n]);
                        let bits = u128::from_le_bytes(b);
                        match ty {
                            Type::Bool => Val::Bool(bits != 0),
                            Type::Float => Val::Float(f32::from_bits(bits as u32) as f64),
                            Type::Double => Val::Float(f64::from_bits(bits as u64)),
                            _ if ty.is_integer() => Val::Int(wrap(bits as i128, ty)),
                            _ => Val::Int(bits as i128),
                        }
                    }
                    Op::Store(a, v, off) => {
                        let at = int(get(a)) as usize + *off as usize;
                        let vt = types[v.0 as usize];
                        let n = width(vt);
                        let bits: u128 = match get(v) {
                            Val::Bool(b) => b as u128,
                            Val::Float(x) if vt == Type::Float => (x as f32).to_bits() as u128,
                            Val::Float(x) => x.to_bits() as u128,
                            Val::Int(i) => i as u128,
                            Val::Void => panic!("storing a Void value"),
                        };
                        self.memory[at..at + n].copy_from_slice(&bits.to_le_bytes()[..n]);
                        Val::Void
                    }
                    Op::StrConst(t) => Val::Int(self.strings[t] as i128),
                    Op::MemorySize => Val::Int((self.memory.len() / PAGE) as i128),
                    Op::MemoryGrow(n) => {
                        let old = self.memory.len() / PAGE;
                        let n = int(get(n));
                        if n < 0 || old as i128 + n > MAX_PAGES {
                            Val::Int(-1)
                        } else {
                            self.memory.resize((old + n as usize) * PAGE, 0);
                            Val::Int(old as i128)
                        }
                    }
                    Op::Take(v) => get(v),
                    Op::Bitcast(v) => match types[v.0 as usize] {
                        _ if inst.results[0].1 == Type::Double => Val::Float(f64::from_bits(int(get(v)) as u64)),
                        _ if inst.results[0].1 == Type::Float => Val::Float(f32::from_bits(int(get(v)) as u32) as f64),
                        Type::Float => Val::Int((float(get(v)) as f32).to_bits() as i128),
                        _ => Val::Int(float(get(v)).to_bits() as i128),
                    },
                    Op::WriteMem(a, n) => {
                        let (at, n) = (int(get(a)) as usize, int(get(n)) as usize);
                        self.out.push_str(&String::from_utf8_lossy(&self.memory[at..at + n]));
                        Val::Void
                    }
                    Op::TrapMem(a, n) => {
                        let (at, n) = (int(get(a)) as usize, int(get(n)) as usize);
                        return Err(Trap(
                            String::from_utf8_lossy(&self.memory[at..at + n]).trim_end_matches('\n').into(),
                        ));
                    }
                    Op::ReadMem(a, n) => {
                        let (at, n) = (int(get(a)) as usize, int(get(n)) as usize);
                        let got = match &mut self.process.stdin {
                            Some(r) => r.read(&mut self.memory[at..at + n]).unwrap_or(0),
                            None => 0,
                        };
                        Val::Int(got as i128)
                    }
                    // One thread: `Checked::parallel` is for native code.
                    Op::AtomicLoad(_) | Op::AtomicAdd(..) | Op::ThreadBase => {
                        panic!("multi-threaded code in the interpreter")
                    }
                    Op::Now(clock) => Val::Int(now(*clock)),
                    Op::ArgsSizes => {
                        let args = &self.process.args;
                        let bytes: usize = args.iter().map(|a| a.len() + 1).sum();
                        Val::Int((args.len() as i128) << 32 | bytes as i128)
                    }
                    Op::ArgsGet(a) => {
                        let mut at = int(get(a)) as usize;
                        for arg in &self.process.args {
                            self.memory[at..at + arg.len()].copy_from_slice(arg.as_bytes());
                            self.memory[at + arg.len()] = 0;
                            at += arg.len() + 1;
                        }
                        Val::Void
                    }
                    Op::FileOpen(_, _, _) | Op::FileRemove(_, _) if !self.process.files => Val::Int(-1),
                    Op::FileOpen(p, n, mode) => {
                        let (at, n) = (int(get(p)) as usize, int(get(n)) as usize);
                        let path = String::from_utf8_lossy(&self.memory[at..at + n]).into_owned();
                        let file =
                            if int(get(mode)) == 0 { std::fs::File::open(&path) } else { std::fs::File::create(&path) };
                        match file {
                            Ok(f) => {
                                self.files.push(Some(f));
                                Val::Int(self.files.len() as i128 - 1)
                            }
                            Err(_) => Val::Int(-1),
                        }
                    }
                    Op::FileRead(h, a, n) => {
                        use std::io::Read;
                        let (at, n) = (int(get(a)) as usize, int(get(n)) as usize);
                        let file = self.files.get_mut(int(get(h)) as usize).and_then(Option::as_mut);
                        let got = file.map(|f| f.read(&mut self.memory[at..at + n]));
                        Val::Int(match got {
                            Some(Ok(k)) => k as i128,
                            _ => -1,
                        })
                    }
                    Op::FileWrite(h, a, n) => {
                        use std::io::Write;
                        let (at, n) = (int(get(a)) as usize, int(get(n)) as usize);
                        let bytes = &self.memory[at..at + n];
                        let done = match int(get(h)) {
                            1 => {
                                self.out.push_str(&String::from_utf8_lossy(bytes));
                                true
                            }
                            2 => match &mut self.process.errors {
                                Some(errors) => {
                                    errors.push_str(&String::from_utf8_lossy(bytes));
                                    true
                                }
                                None => std::io::stderr().write_all(bytes).is_ok(),
                            },
                            h => {
                                let file = self.files.get_mut(h as usize).and_then(Option::as_mut);
                                file.is_some_and(|f| f.write_all(bytes).is_ok())
                            }
                        };
                        Val::Int(if done { n as i128 } else { -1 })
                    }
                    Op::FileClose(h) => {
                        let file = self.files.get_mut(int(get(h)) as usize).and_then(Option::take);
                        Val::Int(if file.is_some() { 0 } else { -1 })
                    }
                    Op::FileRemove(p, n) => {
                        let (at, n) = (int(get(p)) as usize, int(get(n)) as usize);
                        let path = String::from_utf8_lossy(&self.memory[at..at + n]).into_owned();
                        Val::Int(if std::fs::remove_file(path).is_ok() { 0 } else { -1 })
                    }
                    Op::Check(c, msg) => {
                        if !boolean(get(c)) {
                            return Err(Trap(msg.clone()));
                        }
                        Val::Void
                    }
                };
                if let Some(res) = inst.result() {
                    vals[res.0 as usize] = r;
                }
            }
            let take = |t: &Target, vals: &[Val]| -> (usize, Vec<Val>) {
                (t.block.0 as usize, t.args.iter().map(|a| vals[a.0 as usize]).collect())
            };
            match &b.term {
                Terminator::Jump(t) => (block, incoming) = take(t, &vals),
                Terminator::Branch(c, a, e) => {
                    let t = if boolean(vals[c.0 as usize]) { a } else { e };
                    (block, incoming) = take(t, &vals);
                }
                Terminator::Return(v) => {
                    self.depth -= 1;
                    return Ok(v.iter().map(|v| vals[v.0 as usize]).collect());
                }
                Terminator::Trap(msg) => return Err(Trap(msg.clone())),
                Terminator::Unreachable => panic!("@{name}: reached an unreachable block"),
            }
        }
    }
}

/// The C library functions the interpreter provides: the integer `abs`
/// family and the `<math.h>` functions on `double`.
fn c_call(name: &str, args: &[Val]) -> Option<Val> {
    let f = |i: usize| match args.get(i) {
        Some(Val::Float(x)) => Some(*x),
        _ => None,
    };
    Some(match (name, args) {
        // One address space: C's addresses are linear-memory ones.
        ("ts_ptr_from_raw" | "ts_ptr_to_raw", [v]) => *v,
        ("ts_co_wait_fd", [_, _]) => Val::Int(1),
        ("ts_co_unwait_fd", [_]) => Val::Void,
        ("abs", [Val::Int(x)]) => Val::Int(wrap(x.abs(), Type::Int32)),
        ("labs" | "llabs", [Val::Int(x)]) => Val::Int(wrap(x.abs(), Type::Int)),
        (_, [_]) => Val::Float(match name {
            "sqrt" => f(0)?.sqrt(),
            "floor" => f(0)?.floor(),
            "ceil" => f(0)?.ceil(),
            "trunc" => f(0)?.trunc(),
            "round" => f(0)?.round(),
            "rint" => f(0)?.round_ties_even(),
            "fabs" => f(0)?.abs(),
            "sin" => f(0)?.sin(),
            "cos" => f(0)?.cos(),
            "tan" => f(0)?.tan(),
            "exp" => f(0)?.exp(),
            "log" => f(0)?.ln(),
            "log2" => f(0)?.log2(),
            "log10" => f(0)?.log10(),
            "asin" => f(0)?.asin(),
            "acos" => f(0)?.acos(),
            "atan" => f(0)?.atan(),
            "sinh" => f(0)?.sinh(),
            "cosh" => f(0)?.cosh(),
            "tanh" => f(0)?.tanh(),
            "asinh" => f(0)?.asinh(),
            "acosh" => f(0)?.acosh(),
            "atanh" => f(0)?.atanh(),
            "exp2" => f(0)?.exp2(),
            "expm1" => f(0)?.exp_m1(),
            "log1p" => f(0)?.ln_1p(),
            "cbrt" => f(0)?.cbrt(),
            _ => return None,
        }),
        (_, [_, _]) => Val::Float(match name {
            "pow" => f(0)?.powf(f(1)?),
            "atan2" => f(0)?.atan2(f(1)?),
            "hypot" => f(0)?.hypot(f(1)?),
            "fmod" => f(0)? % f(1)?,
            "fmin" => f(0)?.min(f(1)?),
            "fmax" => f(0)?.max(f(1)?),
            _ => return None,
        }),
        _ => return None,
    })
}
