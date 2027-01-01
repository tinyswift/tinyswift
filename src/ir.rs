//! tinyIR: a typed SSA mid-level IR between the checked AST and backends.
//!
//! A function is a list of basic blocks. Values are defined once, by an
//! instruction or as a block parameter; block parameters take the place of
//! phi nodes (as in Cranelift and MLIR), and jumps pass their arguments.
//! Scalar types reuse the front end's `Type` (integers keep their width
//! and signedness, which arithmetic traps and printing depend on).
//!
//! The first version covers the scalar core of the language (numbers,
//! `Bool`, control flow, functions, globals, `print`); `lower` reports the
//! first construct outside it. Backends that consume tinyIR (WebAssembly
//! first) grow together with that subset.

pub mod cache;
pub mod interp;
pub mod lower;
pub mod opt;
pub mod rt;
mod specialize;
pub mod suspend;
pub mod text;

use crate::ast::{BinOp, Type};
use std::fmt::{self, Write};

/// A fast hasher for the compiler's own tables, mostly keyed by small
/// integers (no table is keyed by anything an attacker could choose, so
/// the standard library's SipHash is wasted time here).
#[derive(Default)]
pub struct FastHasher(u64);

impl std::hash::Hasher for FastHasher {
    fn write(&mut self, bytes: &[u8]) {
        let (words, rest) = bytes.as_chunks::<8>();
        for w in words {
            self.write_u64(u64::from_le_bytes(*w));
        }
        for &b in rest {
            self.write_u64(b as u64);
        }
    }
    fn write_u8(&mut self, n: u8) {
        self.write_u64(n as u64);
    }
    fn write_u32(&mut self, n: u32) {
        self.write_u64(n as u64);
    }
    fn write_u64(&mut self, n: u64) {
        self.0 = (self.0.rotate_left(5) ^ n).wrapping_mul(0x51_7c_c1_b7_27_22_0a_95);
    }
    fn write_usize(&mut self, n: usize) {
        self.write_u64(n as u64);
    }
    fn finish(&self) -> u64 {
        // The tables index by the low bits; the high ones are mixed best.
        self.0.rotate_left(26)
    }
}

pub type FastMap<K, V> = std::collections::HashMap<K, V, std::hash::BuildHasherDefault<FastHasher>>;
pub type FastSet<K> = std::collections::HashSet<K, std::hash::BuildHasherDefault<FastHasher>>;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Value(pub u32);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct BlockId(pub u32);

#[derive(Clone, Debug, PartialEq)]
pub enum Const {
    Int(i128),
    Float(f64),
    Bool(bool),
}

/// Unary operations.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum UnaryOp {
    /// Integer negation traps on overflow; float negation flips the sign.
    Neg,
    Not,
    BitNot,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Op {
    Const(Const),
    /// Swift semantics: `+ - * / %` trap on overflow and division by zero,
    /// `<< >>` are smart shifts, comparisons produce `Bool`. Operands have
    /// the same type (the left operand's type for shifts).
    Binary(BinOp, Value, Value),
    Unary(UnaryOp, Value),
    /// Numeric conversion to the instruction's type; integer results trap
    /// when the value does not fit (`Int8(300)`, `Int(Double.nan)`).
    Convert(Value),
    /// Bit-preserving integer conversion (`Int8(truncatingIfNeeded:)`).
    Truncate(Value),
    /// A direct call of a function in the module.
    Call(String, Vec<Value>),
    /// A function's address (`Int`): a value `CallIndirect` can call.
    FuncAddr(String),
    /// A call through a function address. The arguments' and results'
    /// types must match the function's.
    CallIndirect(Value, Vec<Value>),
    LoadGlobal(String),
    StoreGlobal(String, Value),
    /// The address of a string literal's object (`String`): a static
    /// object whose reference count never reaches zero.
    StrConst(String),
    /// The value itself, whose reference is handed over: to a function that
    /// returns the variable's new value (an `inout` argument) or releases it
    /// (`consuming`), and by its caller to that function. The passes that
    /// remove reference counting must not count on that reference any more;
    /// once they are done (`opt::finish`), these are gone.
    Take(Value),
    /// Writes a value (in Swift's `print` format) or text to stdout.
    Print(Value),
    PrintStr(String),
    /// Traps with `message` when the condition is false.
    Check(Value, String),
    /// A scalar of the result's type read from linear memory at an
    /// address (an integer or class reference) plus a constant offset.
    /// Integers take their width in bytes, `Bool` one byte, class
    /// references eight.
    Load(Value, u32),
    /// A scalar stored there (its type gives the width).
    Store(Value, Value, u32),
    /// The size of linear memory in 64 KiB pages, ...
    MemorySize,
    /// ... and growing it by a number of pages: the old size, or -1.
    MemoryGrow(Value),
    /// Runtime-library intrinsics: ...
    /// ... a float's bits as an unsigned integer of the same width, ...
    Bitcast(Value),
    /// ... and `len` bytes of memory at an address written to stdout, ...
    WriteMem(Value, Value),
    /// Traps with the message (a line of text, with its end) at address `a`,
    /// `n` bytes long.
    TrapMem(Value, Value),
    /// ... up to `len` bytes read from stdin into memory at an address: the
    /// number read, 0 at the end of input, ...
    ReadMem(Value, Value),
    /// ... the command-line arguments' sizes: their count in the high 32
    /// bits, the bytes they take (each with a terminating 0) in the low, ...
    ArgsSizes,
    /// ... and the arguments copied to memory at an address, one after
    /// another, each with a terminating 0. The memory must have room for
    /// 8 more bytes per argument, used as scratch space.
    ArgsGet(Value),
    /// Files: a path (its address and byte count, followed by a 0 byte)
    /// opened for reading (mode 0) or writing, created or truncated (1): a
    /// handle, or -1. Relative paths are relative to the working directory.
    FileOpen(Value, Value, Value),
    /// Up to `len` bytes read from a handle into memory at an address: the
    /// number read, 0 at the end, -1 on an error.
    FileRead(Value, Value, Value),
    /// `len` bytes at an address written to a handle: the number written,
    /// or -1.
    FileWrite(Value, Value, Value),
    /// Closes a handle: 0, or -1 on an error.
    FileClose(Value),
    /// Deletes the file at a path (address and byte count): 0, or -1.
    FileRemove(Value, Value),
    /// The time in nanoseconds: since the Unix epoch for [`CLOCK_WALL`],
    /// since an unspecified start for [`CLOCK_MONOTONIC`].
    Now(u8),
    /// In programs that run tasks on several threads (`Checked::parallel`):
    /// the reference count at an address, read so that what other threads
    /// did before lowering it is seen, ...
    AtomicLoad(Value),
    /// ... an amount added to it atomically: the count before, ...
    AtomicAdd(Value, Value),
    /// ... and the address of the running thread's runtime state, which
    /// is laid out like memory from 0 (the main thread's).
    ThreadBase,
}

/// The clocks of [`Op::Now`], numbered as WASI numbers them.
pub const CLOCK_WALL: u8 = 0;
pub const CLOCK_MONOTONIC: u8 = 1;

impl Op {
    /// Whether the instruction does anything besides computing its value.
    pub fn has_effects(&self) -> bool {
        match self {
            Op::Const(_)
            | Op::LoadGlobal(_)
            | Op::Truncate(_)
            | Op::Load(..)
            | Op::Bitcast(_)
            | Op::Take(_)
            | Op::MemorySize
            | Op::ThreadBase
            | Op::FuncAddr(_)
            | Op::StrConst(_) => false,
            Op::Binary(op, ..) => {
                matches!(op, BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem)
            }
            Op::Unary(UnaryOp::Neg, _) | Op::Convert(_) => true, // may trap
            Op::Unary(..) => false,
            _ => true,
        }
    }

    pub fn operands(&self) -> Vec<Value> {
        match self {
            Op::Const(_)
            | Op::LoadGlobal(_)
            | Op::PrintStr(_)
            | Op::MemorySize
            | Op::ThreadBase
            | Op::ArgsSizes
            | Op::Now(_)
            | Op::StrConst(_)
            | Op::FuncAddr(_) => {
                vec![]
            }
            Op::Binary(_, a, b) => vec![*a, *b],
            Op::Unary(_, a) | Op::Convert(a) | Op::Truncate(a) | Op::Print(a) | Op::Check(a, _) => vec![*a],
            Op::StoreGlobal(_, a)
            | Op::Load(a, _)
            | Op::Bitcast(a)
            | Op::Take(a)
            | Op::MemoryGrow(a)
            | Op::ArgsGet(a)
            | Op::AtomicLoad(a)
            | Op::FileClose(a) => vec![*a],
            Op::Store(a, b, _)
            | Op::AtomicAdd(a, b)
            | Op::WriteMem(a, b)
            | Op::TrapMem(a, b)
            | Op::ReadMem(a, b)
            | Op::FileRemove(a, b) => vec![*a, *b],
            Op::FileOpen(a, b, c) | Op::FileRead(a, b, c) | Op::FileWrite(a, b, c) => vec![*a, *b, *c],
            Op::Call(_, args) => args.clone(),
            Op::CallIndirect(f, args) => std::iter::once(*f).chain(args.iter().copied()).collect(),
        }
    }

    /// Calls `f` on every operand, without allocating.
    pub fn for_each_operand(&self, mut f: impl FnMut(Value)) {
        match self {
            Op::Const(_)
            | Op::LoadGlobal(_)
            | Op::PrintStr(_)
            | Op::MemorySize
            | Op::ThreadBase
            | Op::ArgsSizes
            | Op::Now(_)
            | Op::StrConst(_)
            | Op::FuncAddr(_) => {}
            Op::Binary(_, a, b)
            | Op::Store(a, b, _)
            | Op::AtomicAdd(a, b)
            | Op::WriteMem(a, b)
            | Op::TrapMem(a, b)
            | Op::ReadMem(a, b)
            | Op::FileRemove(a, b) => {
                f(*a);
                f(*b);
            }
            Op::FileOpen(a, b, c) | Op::FileRead(a, b, c) | Op::FileWrite(a, b, c) => {
                f(*a);
                f(*b);
                f(*c);
            }
            Op::Unary(_, a) | Op::Convert(a) | Op::Truncate(a) | Op::Print(a) | Op::Check(a, _) => f(*a),
            Op::StoreGlobal(_, a)
            | Op::Load(a, _)
            | Op::Bitcast(a)
            | Op::Take(a)
            | Op::MemoryGrow(a)
            | Op::ArgsGet(a)
            | Op::AtomicLoad(a)
            | Op::FileClose(a) => f(*a),
            Op::Call(_, args) => args.iter().for_each(|a| f(*a)),
            Op::CallIndirect(c, args) => {
                f(*c);
                args.iter().for_each(|a| f(*a));
            }
        }
    }

    /// Calls `f` on every operand, mutably, without allocating.
    pub fn for_each_operand_mut(&mut self, mut f: impl FnMut(&mut Value)) {
        match self {
            Op::Const(_)
            | Op::LoadGlobal(_)
            | Op::PrintStr(_)
            | Op::MemorySize
            | Op::ThreadBase
            | Op::ArgsSizes
            | Op::Now(_)
            | Op::StrConst(_)
            | Op::FuncAddr(_) => {}
            Op::Binary(_, a, b)
            | Op::Store(a, b, _)
            | Op::AtomicAdd(a, b)
            | Op::WriteMem(a, b)
            | Op::TrapMem(a, b)
            | Op::ReadMem(a, b)
            | Op::FileRemove(a, b) => {
                f(a);
                f(b);
            }
            Op::FileOpen(a, b, c) | Op::FileRead(a, b, c) | Op::FileWrite(a, b, c) => {
                f(a);
                f(b);
                f(c);
            }
            Op::Unary(_, a) | Op::Convert(a) | Op::Truncate(a) | Op::Print(a) | Op::Check(a, _) => f(a),
            Op::StoreGlobal(_, a)
            | Op::Load(a, _)
            | Op::Bitcast(a)
            | Op::Take(a)
            | Op::MemoryGrow(a)
            | Op::ArgsGet(a)
            | Op::AtomicLoad(a)
            | Op::FileClose(a) => f(a),
            Op::Call(_, args) => args.iter_mut().for_each(f),
            Op::CallIndirect(c, args) => {
                f(c);
                args.iter_mut().for_each(f);
            }
        }
    }

    pub fn operands_mut(&mut self) -> Vec<&mut Value> {
        match self {
            Op::Const(_)
            | Op::LoadGlobal(_)
            | Op::PrintStr(_)
            | Op::MemorySize
            | Op::ThreadBase
            | Op::ArgsSizes
            | Op::Now(_)
            | Op::StrConst(_)
            | Op::FuncAddr(_) => {
                vec![]
            }
            Op::Binary(_, a, b) => vec![a, b],
            Op::Unary(_, a) | Op::Convert(a) | Op::Truncate(a) | Op::Print(a) | Op::Check(a, _) => vec![a],
            Op::StoreGlobal(_, a)
            | Op::Load(a, _)
            | Op::Bitcast(a)
            | Op::Take(a)
            | Op::MemoryGrow(a)
            | Op::ArgsGet(a)
            | Op::AtomicLoad(a)
            | Op::FileClose(a) => vec![a],
            Op::Store(a, b, _)
            | Op::AtomicAdd(a, b)
            | Op::WriteMem(a, b)
            | Op::TrapMem(a, b)
            | Op::ReadMem(a, b)
            | Op::FileRemove(a, b) => vec![a, b],
            Op::FileOpen(a, b, c) | Op::FileRead(a, b, c) | Op::FileWrite(a, b, c) => vec![a, b, c],
            Op::Call(_, args) => args.iter_mut().collect(),
            Op::CallIndirect(f, args) => std::iter::once(f).chain(args.iter_mut()).collect(),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Inst {
    /// The defined values and their types: none for instructions used only
    /// for effects, several for calls of functions with several results.
    pub results: Vec<(Value, Type)>,
    pub op: Op,
}

impl Inst {
    /// The single result of an instruction that has exactly one.
    pub fn result(&self) -> Option<Value> {
        match self.results.as_slice() {
            [(v, _)] => Some(*v),
            _ => None,
        }
    }
}

/// A jump target with the arguments for its block parameters.
#[derive(Clone, Debug, PartialEq)]
pub struct Target {
    pub block: BlockId,
    pub args: Vec<Value>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Terminator {
    Jump(Target),
    Branch(Value, Target, Target),
    /// Returns the function's results (aggregates are passed as their
    /// scalar leaves, so a function can have any number of results).
    Return(Vec<Value>),
    Trap(String),
    /// Control never reaches the end of the block (checked by the front end).
    Unreachable,
}

impl Terminator {
    pub fn targets(&self) -> Vec<&Target> {
        match self {
            Terminator::Jump(t) => vec![t],
            Terminator::Branch(_, a, b) => vec![a, b],
            _ => vec![],
        }
    }

    pub fn targets_mut(&mut self) -> Vec<&mut Target> {
        match self {
            Terminator::Jump(t) => vec![t],
            Terminator::Branch(_, a, b) => vec![a, b],
            _ => vec![],
        }
    }

    /// Calls `f` on every operand, mutably, without allocating.
    pub fn for_each_operand_mut(&mut self, mut f: impl FnMut(&mut Value)) {
        match self {
            Terminator::Jump(t) => t.args.iter_mut().for_each(f),
            Terminator::Branch(c, a, b) => {
                f(c);
                a.args.iter_mut().for_each(&mut f);
                b.args.iter_mut().for_each(f);
            }
            Terminator::Return(vs) => vs.iter_mut().for_each(f),
            _ => {}
        }
    }

    pub fn operands_mut(&mut self) -> Vec<&mut Value> {
        let mut out = Vec::new();
        match self {
            Terminator::Jump(t) => out.extend(t.args.iter_mut()),
            Terminator::Branch(c, a, b) => {
                out.push(c);
                out.extend(a.args.iter_mut());
                out.extend(b.args.iter_mut());
            }
            Terminator::Return(vs) => out.extend(vs.iter_mut()),
            _ => {}
        }
        out
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Block {
    pub params: Vec<(Value, Type)>,
    pub insts: Vec<Inst>,
    pub term: Terminator,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Function {
    /// The symbol the front end assigned (`main` for top-level code).
    pub name: String,
    pub params: Vec<Type>,
    pub ret: Vec<Type>,
    /// `blocks[0]` is the entry; its parameters are the function's.
    pub blocks: Vec<Block>,
    /// Values are numbered `0..next_value`.
    pub next_value: u32,
    /// Values loaded from a `let` stored property of an object, and that
    /// object: they stay alive while the object does.
    pub frozen: FastMap<Value, Value>,
}

/// C library functions that only compute (the `abs` family and the
/// `<math.h>` functions on `double`): every backend provides them, and
/// calls need not flush output.
pub fn is_c_math(name: &str) -> bool {
    matches!(
        name,
        "ts_ptr_from_raw"
            | "ts_ptr_to_raw"
            | "abs"
            | "labs"
            | "llabs"
            | "sqrt"
            | "floor"
            | "ceil"
            | "trunc"
            | "round"
            | "rint"
            | "fabs"
            | "sin"
            | "cos"
            | "tan"
            | "exp"
            | "log"
            | "log2"
            | "log10"
            | "pow"
            | "asin"
            | "acos"
            | "atan"
            | "sinh"
            | "cosh"
            | "tanh"
            | "asinh"
            | "acosh"
            | "atanh"
            | "exp2"
            | "expm1"
            | "log1p"
            | "cbrt"
            | "atan2"
            | "hypot"
            | "fmod"
            | "fmin"
            | "fmax"
    )
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Module {
    pub funcs: Vec<Function>,
    /// Top-level variables, zero-initialized; `main` assigns them in order.
    pub globals: Vec<(String, Type)>,
    /// Functions exported from Wasm (`@_expose(wasm)`), or to the C source
    /// of a library.
    pub exports: Vec<Export>,
    /// C source that native code links with: shims through which C
    /// functions taking or returning structs by value are called.
    pub c_source: String,
    /// See `Checked::parallel`.
    pub parallel: bool,
    /// For a static C library: what the runtime's names end with (see
    /// `crate::library`). Empty for a program.
    pub library: String,
}

/// A function exported from Wasm.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Export {
    /// The function's symbol.
    pub func: String,
    /// The core module's export name.
    pub name: String,
    /// The parameters' names, for the component's function type.
    pub params: Vec<String>,
    /// The Swift types of the parameters and the result.
    pub types: Vec<crate::ast::Type>,
    pub result: Option<crate::ast::Type>,
    /// Whether strings or arrays cross the boundary (which needs
    /// `cabi_realloc` and the module's memory).
    pub strings: bool,
    /// The names and fields of the structs among `types` and `result`
    /// (records).
    pub records: Vec<Record>,
}

/// A struct crossing an export's boundary: its type, name and fields (or
/// an enum: its cases, with their payload's type or `Void`).
pub type Record = (crate::ast::Type, String, Vec<(String, crate::ast::Type)>);

impl Module {
    pub fn func(&self, name: &str) -> Option<&Function> {
        self.funcs.iter().find(|f| f.name == name)
    }
}

// ---- text form ----------------------------------------------------------

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "%{}", self.0)
    }
}

impl fmt::Display for BlockId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "b{}", self.0)
    }
}

/// A function's or global's name: quoted if it has characters that would
/// end it (as in `Box<(Int, Int)>.empty`).
struct Name<'a>(&'a str);

impl fmt::Display for Name<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.0.contains([' ', '(', ')', ',', '"']) { write!(f, "@{:?}", self.0) } else { write!(f, "@{}", self.0) }
    }
}

fn list(vs: &[Value]) -> String {
    vs.iter().map(|v| v.to_string()).collect::<Vec<_>>().join(", ")
}

impl fmt::Display for Target {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.args.is_empty() {
            write!(f, "{}", self.block)
        } else {
            write!(f, "{}({})", self.block, list(&self.args))
        }
    }
}

impl fmt::Display for Op {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Op::Const(Const::Int(v)) => write!(f, "const {v}"),
            Op::Const(Const::Float(v)) => write!(f, "const {v:?}"),
            Op::Const(Const::Bool(v)) => write!(f, "const {v}"),
            Op::Binary(op, a, b) => write!(f, "{} {a}, {b}", bin_name(*op)),
            Op::Unary(op, a) => write!(f, "{} {a}", format!("{op:?}").to_lowercase()),
            Op::Convert(a) => write!(f, "convert {a}"),
            Op::Truncate(a) => write!(f, "truncate {a}"),
            Op::Call(name, args) => write!(f, "call {}({})", Name(name), list(args)),
            Op::FuncAddr(name) => write!(f, "addr {}", Name(name)),
            Op::CallIndirect(callee, args) => write!(f, "call_indirect {callee}({})", list(args)),
            Op::LoadGlobal(g) => write!(f, "load {}", Name(g)),
            Op::StoreGlobal(g, v) => write!(f, "store {}, {v}", Name(g)),
            Op::Print(v) => write!(f, "print {v}"),
            Op::PrintStr(s) => write!(f, "print {s:?}"),
            Op::Check(v, msg) => write!(f, "check {v}, {msg:?}"),
            Op::Load(a, 0) => write!(f, "load [{a}]"),
            Op::Load(a, o) => write!(f, "load [{a} + {o}]"),
            Op::Store(a, v, 0) => write!(f, "store [{a}], {v}"),
            Op::Store(a, v, o) => write!(f, "store [{a} + {o}], {v}"),
            Op::MemorySize => write!(f, "memory.size"),
            Op::AtomicLoad(p) => write!(f, "atomic.load [{p}]"),
            Op::AtomicAdd(p, n) => write!(f, "atomic.add [{p}], {n}"),
            Op::ThreadBase => write!(f, "thread.base"),
            Op::StrConst(t) => write!(f, "string {t:?}"),
            Op::MemoryGrow(n) => write!(f, "memory.grow {n}"),
            Op::Bitcast(v) => write!(f, "bitcast {v}"),
            Op::Take(v) => write!(f, "take {v}"),
            Op::WriteMem(a, n) => write!(f, "write [{a}], {n}"),
            Op::TrapMem(a, n) => write!(f, "trap.write [{a}], {n}"),
            Op::ReadMem(a, n) => write!(f, "read [{a}], {n}"),
            Op::ArgsSizes => write!(f, "args.sizes"),
            Op::Now(c) => write!(f, "now {c}"),
            Op::ArgsGet(a) => write!(f, "args.get [{a}]"),
            Op::FileOpen(p, n, m) => write!(f, "file.open [{p}], {n}, {m}"),
            Op::FileRead(h, a, n) => write!(f, "file.read {h}, [{a}], {n}"),
            Op::FileWrite(h, a, n) => write!(f, "file.write {h}, [{a}], {n}"),
            Op::FileClose(h) => write!(f, "file.close {h}"),
            Op::FileRemove(p, n) => write!(f, "file.remove [{p}], {n}"),
        }
    }
}

fn bin_name(op: BinOp) -> &'static str {
    match op {
        BinOp::Add => "add",
        BinOp::Sub => "sub",
        BinOp::Mul => "mul",
        BinOp::Div => "div",
        BinOp::Rem => "rem",
        BinOp::Eq => "eq",
        BinOp::Ne => "ne",
        BinOp::Lt => "lt",
        BinOp::Le => "le",
        BinOp::Gt => "gt",
        BinOp::Ge => "ge",
        BinOp::And => "and",
        BinOp::Or => "or",
        BinOp::BitAnd => "bitand",
        BinOp::BitOr => "bitor",
        BinOp::BitXor => "bitxor",
        BinOp::Shl => "shl",
        BinOp::Shr => "shr",
        BinOp::WAdd => "wadd",
        BinOp::WSub => "wsub",
        BinOp::WMul => "wmul",
        BinOp::MShl => "mshl",
        BinOp::MShr => "mshr",
        BinOp::Identical => "identical",
        BinOp::NotIdentical => "notidentical",
    }
}

impl fmt::Display for Function {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let ps: Vec<String> = self.params.iter().map(|t| t.to_string()).collect();
        let rs: Vec<String> = self.ret.iter().map(|t| t.to_string()).collect();
        writeln!(f, "func {}({}) -> ({}) {{", Name(&self.name), ps.join(", "), rs.join(", "))?;
        for (i, b) in self.blocks.iter().enumerate() {
            let params: Vec<String> = b.params.iter().map(|(v, t)| format!("{v}: {t}")).collect();
            if params.is_empty() {
                writeln!(f, "b{i}:")?;
            } else {
                writeln!(f, "b{i}({}):", params.join(", "))?;
            }
            for inst in &b.insts {
                let mut line = String::new();
                if !inst.results.is_empty() {
                    let rs: Vec<String> = inst.results.iter().map(|(v, t)| format!("{v}: {t}")).collect();
                    write!(line, "{} = ", rs.join(", "))?;
                }
                write!(line, "{}", inst.op)?;
                writeln!(f, "    {line}")?;
            }
            let term = match &b.term {
                Terminator::Jump(t) => format!("jump {t}"),
                Terminator::Branch(c, a, b) => format!("branch {c}, {a}, {b}"),
                Terminator::Return(vs) if vs.is_empty() => "return".to_string(),
                Terminator::Return(vs) => format!("return {}", list(vs)),
                Terminator::Trap(m) => format!("trap {m:?}"),
                Terminator::Unreachable => "unreachable".to_string(),
            };
            writeln!(f, "    {term}")?;
        }
        writeln!(f, "}}")
    }
}

impl fmt::Display for Module {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.parallel {
            writeln!(f, "parallel")?;
        }
        for (g, t) in &self.globals {
            writeln!(f, "global {}: {t}", Name(g))?;
        }
        if !self.globals.is_empty() {
            writeln!(f)?;
        }
        for (i, func) in self.funcs.iter().enumerate() {
            if i > 0 {
                writeln!(f)?;
            }
            write!(f, "{func}")?;
        }
        Ok(())
    }
}

// ---- verifier -----------------------------------------------------------

/// Checks structural invariants: every value is defined once and only used
/// where its definition dominates, jump arguments match block parameters,
/// and called functions exist with matching arity.
pub fn verify(m: &Module) -> Result<(), String> {
    let mut funcs: FastMap<&str, &Function> = FastMap::default();
    for f in &m.funcs {
        funcs.entry(&f.name).or_insert(f);
    }
    opt::map_parallel(&m.funcs, |f| verify_function(f, &funcs)).into_iter().collect()
}

fn verify_function(f: &Function, funcs: &FastMap<&str, &Function>) -> Result<(), String> {
    let mut defined = vec![false; f.next_value as usize];
    let mut def = |v: Value, what: &str| -> Result<(), String> {
        let slot = defined.get_mut(v.0 as usize).ok_or_else(|| format!("@{}: {v} out of range", f.name))?;
        if *slot {
            return Err(format!("@{}: {v} defined twice ({what})", f.name));
        }
        *slot = true;
        Ok(())
    };
    for b in &f.blocks {
        for (v, _) in &b.params {
            def(*v, "block parameter")?;
        }
        for inst in &b.insts {
            for (r, _) in &inst.results {
                def(*r, "instruction")?;
            }
        }
    }
    if f.blocks.first().map(|b| b.params.len()) != Some(f.params.len()) {
        return Err(format!("@{}: entry block parameters do not match the signature", f.name));
    }
    for (i, b) in f.blocks.iter().enumerate() {
        for inst in &b.insts {
            for v in inst.op.operands() {
                if !defined.get(v.0 as usize).copied().unwrap_or(false) {
                    return Err(format!("@{}: b{i} uses undefined {v}", f.name));
                }
            }
            if let Op::FuncAddr(name) = &inst.op
                && !funcs.contains_key(name.as_str())
            {
                return Err(format!("@{}: address of unknown function @{name}", f.name));
            }
            if let Op::Call(name, args) = &inst.op {
                match funcs.get(name.as_str()) {
                    Some(callee) if callee.params.len() == args.len() && callee.ret.len() == inst.results.len() => {}
                    Some(_) => return Err(format!("@{}: call @{name} does not match its signature", f.name)),
                    // The runtime library's functions are linked in later.
                    None if name.starts_with("rt:") || name.starts_with("c:") => {}
                    None => return Err(format!("@{}: call of unknown function @{name}", f.name)),
                }
            }
        }
        for t in b.term.targets() {
            let target =
                f.blocks.get(t.block.0 as usize).ok_or_else(|| format!("@{}: jump to missing {}", f.name, t.block))?;
            if target.params.len() != t.args.len() {
                return Err(format!(
                    "@{}: b{i} jumps to {} with {} arguments, expected {}",
                    f.name,
                    t.block,
                    t.args.len(),
                    target.params.len()
                ));
            }
        }
    }
    dominance(f)
}

/// Which blocks control always passes through on its way to others.
pub(crate) struct Dominators {
    /// The reachable blocks in reverse postorder.
    pub order: Vec<usize>,
    /// The reachable predecessors of each block.
    pub preds: Vec<Vec<usize>>,
    idom: Vec<usize>,
}

impl Dominators {
    pub fn new(f: &Function) -> Dominators {
        let n = f.blocks.len();
        let mut order = Vec::new();
        let mut seen = vec![false; n];
        let mut stack = vec![(0usize, 0usize)];
        seen[0] = true;
        while let Some((b, i)) = stack.pop() {
            let targets = f.blocks[b].term.targets();
            if let Some(t) = targets.get(i) {
                stack.push((b, i + 1));
                let s = t.block.0 as usize;
                if !seen[s] {
                    seen[s] = true;
                    stack.push((s, 0));
                }
            } else {
                order.push(b);
            }
        }
        order.reverse();
        let mut rpo = vec![usize::MAX; n];
        for (i, b) in order.iter().enumerate() {
            rpo[*b] = i;
        }
        let mut preds = vec![Vec::new(); n];
        for &b in &order {
            for t in f.blocks[b].term.targets() {
                preds[t.block.0 as usize].push(b);
            }
        }
        // Cooper, Harvey and Kennedy's iterative algorithm.
        let mut idom = vec![usize::MAX; n];
        idom[0] = 0;
        let mut changed = true;
        while changed {
            changed = false;
            for &b in order.iter().skip(1) {
                let mut new = usize::MAX;
                for &p in &preds[b] {
                    if idom[p] == usize::MAX {
                        continue;
                    }
                    new = if new == usize::MAX {
                        p
                    } else {
                        let (mut x, mut y) = (p, new);
                        while x != y {
                            while rpo[x] > rpo[y] {
                                x = idom[x];
                            }
                            while rpo[y] > rpo[x] {
                                y = idom[y];
                            }
                        }
                        x
                    };
                }
                if idom[b] != new {
                    idom[b] = new;
                    changed = true;
                }
            }
        }
        Dominators { order, preds, idom }
    }

    /// Whether `a` dominates `b`, a reachable block.
    pub fn dominates(&self, a: usize, mut b: usize) -> bool {
        loop {
            if a == b {
                return true;
            }
            if b == 0 {
                return false;
            }
            b = self.idom[b];
        }
    }
}

/// Checks that every use of a value in a reachable block is dominated by
/// its definition.
fn dominance(f: &Function) -> Result<(), String> {
    let doms = Dominators::new(f);
    // Where each value is defined: (block, position; 0 for parameters).
    let mut at = vec![(usize::MAX, 0usize); f.next_value as usize];
    for (bi, b) in f.blocks.iter().enumerate() {
        for (v, _) in &b.params {
            at[v.0 as usize] = (bi, 0);
        }
        for (k, inst) in b.insts.iter().enumerate() {
            for (r, _) in &inst.results {
                at[r.0 as usize] = (bi, k + 1);
            }
        }
    }
    let check = |v: Value, b: usize, pos: usize| -> Result<(), String> {
        let (db, dpos) = at[v.0 as usize];
        if (db == b && dpos <= pos) || (db != b && doms.dominates(db, b)) {
            Ok(())
        } else {
            Err(format!("@{}: {v} is used in b{b} where its definition does not dominate", f.name))
        }
    };
    for &b in &doms.order {
        let blk = &f.blocks[b];
        for (k, inst) in blk.insts.iter().enumerate() {
            for v in inst.op.operands() {
                check(v, b, k)?;
            }
        }
        let mut term = blk.term.clone();
        for v in term.operands_mut() {
            check(*v, b, blk.insts.len())?;
        }
    }
    Ok(())
}
