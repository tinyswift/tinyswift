//! Reads tinyIR's text form, which `emit-ir` prints: `parse` is the inverse
//! of `Module`'s `Display`. It lets another front end (the one written in
//! tinyswift, see selfhost/README.md) hand programs to the optimizer and
//! the back ends.
//!
//! The text says less than a module holds. A nominal type is only a name,
//! which is all that back ends need: any type that isn't a number, `Bool`,
//! a pointer or a built-in object is read as a class of that name, a
//! counted reference. Wasm exports, C shims and which values are `frozen`
//! (a hint for the optimizer) aren't written. Two kinds of lines can only be
//! read: `export @f ts_lib_f` names a function for C code (see
//! `crate::library`), and `source "..."` is C source to link with. The C runtime for tasks comes
//! with every program that calls it. A program whose tasks run on several
//! threads starts with the line `parallel`.

use super::*;
use crate::ast::{STRUCT_NAMES, StructId};

/// Reads a module, or says what is wrong, and in which line.
pub fn parse(text: &str) -> Result<Module, String> {
    let mut m = Module::default();
    let mut types = Types::default();
    let mut func: Option<Function> = None;
    for (i, line) in text.lines().enumerate() {
        let mut c = Cursor { rest: line.trim(), types: &mut types };
        if c.rest.is_empty() {
            continue;
        }
        parse_line(&mut c, &mut m, &mut func).map_err(|what| format!("line {}: {what}", i + 1))?;
    }
    if let Some(f) = func {
        return Err(format!("@{} has no end", f.name));
    }
    let insts = || m.funcs.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.insts);
    if insts().any(|i| matches!(&i.op, Op::Call(n, _) if n.strip_prefix("c:").is_some_and(crate::coro::is_runtime))) {
        m.c_source = format!("#include <stdint.h>\n#include <stdbool.h>\n\n{}{}", crate::coro::CORO_C, m.c_source);
    }
    Ok(m)
}

/// What the C back end of the self-hosted compiler
/// (`selfhost/driver/cbackend.swift`) reads: `m`, linked with the runtime
/// library, and what else goes into the program. That is lines like
/// `export @f name` and `data 16384 0x2 0x7f` (the Unicode tables, as 64-bit
/// words), the line `library` for a C library, and at the end the line
/// `source` followed by the runtime's C source.
pub fn linked(m: &Module, source: &str) -> String {
    let mut out = String::new();
    if !m.library.is_empty() {
        out.push_str("library\n");
    }
    for (at, bytes) in rt::tables(m) {
        let _ = write!(out, "data {at}");
        for w in bytes.as_chunks::<8>().0 {
            let _ = write!(out, " {:#x}", u64::from_le_bytes(*w));
        }
        out.push('\n');
    }
    for e in &m.exports {
        let _ = writeln!(out, "export {} {}", Name(&e.func), e.name);
    }
    let _ = write!(out, "{m}\nsource\n{source}");
    out
}

fn parse_line(c: &mut Cursor, m: &mut Module, func: &mut Option<Function>) -> Result<(), String> {
    let Some(f) = func else {
        if c.rest == "parallel" {
            m.parallel = true;
            c.rest = "";
        } else if c.eat("export ") {
            let func = c.name()?;
            c.expect(" ")?;
            let name = std::mem::take(&mut c.rest).to_string();
            m.exports.push(Export { func, name, ..Export::default() });
        } else if c.eat("source ") {
            m.c_source.push_str(&c.string()?);
        } else if c.eat("global ") {
            let name = c.name()?;
            c.expect(": ")?;
            let t = c.ty()?;
            m.globals.push((name, t));
        } else {
            c.expect("func ")?;
            let name = c.name()?;
            let params = c.type_list()?;
            c.expect(" -> ")?;
            let ret = c.type_list()?;
            c.expect(" {")?;
            *func = Some(Function { name, params, ret, blocks: Vec::new(), next_value: 0, frozen: FastMap::default() });
        }
        return c.end();
    };
    if c.rest == "}" {
        m.funcs.extend(func.take());
        return Ok(());
    }
    if c.rest.starts_with('b') && c.rest.ends_with(':') && !c.rest.starts_with("branch ") {
        let at = c.block()?;
        if at.0 as usize != f.blocks.len() {
            return Err(format!("expected b{}", f.blocks.len()));
        }
        let mut params = Vec::new();
        if c.eat("(") {
            params = c.typed_values()?;
            c.expect(")")?;
        }
        c.expect(":")?;
        for (v, _) in &params {
            f.next_value = f.next_value.max(v.0 + 1);
        }
        // Without its last line, a block doesn't return.
        f.blocks.push(Block { params, insts: Vec::new(), term: Terminator::Unreachable });
        return c.end();
    }
    let block = f.blocks.last_mut().ok_or("expected a block")?;
    if let Some(t) = c.terminator()? {
        block.term = t;
        return c.end();
    }
    let mut results = Vec::new();
    if c.rest.starts_with('%') {
        results = c.typed_values()?;
        c.expect(" = ")?;
    }
    let ty = results.first().map(|r| r.1);
    let op = c.op(ty)?;
    for (v, _) in &results {
        f.next_value = f.next_value.max(v.0 + 1);
    }
    block.insts.push(Inst { results, op });
    c.end()
}

/// The types read so far, by text.
#[derive(Default)]
struct Types(FastMap<String, Type>);

impl Types {
    fn get(&mut self, text: &str) -> Type {
        if let Some(t) = self.0.get(text) {
            return *t;
        }
        let simple = [Type::Bool, Type::String, Type::Character, Type::Object, Type::Void];
        let t = if let Some(t) = Type::numeric_by_name(text) {
            t
        } else if let Some(t) = simple.into_iter().find(|t| t.to_string() == text) {
            t
        } else if let Some((mutable, pointee)) = pointee(text) {
            let pointee = pointee.map_or(Type::Void, |p| self.get(p));
            Type::pointer(pointee, mutable)
        } else {
            STRUCT_NAMES.with(|names| {
                let mut names = names.borrow_mut();
                names.push(text.to_string());
                Type::Class(StructId(names.len() as u32 - 1))
            })
        };
        self.0.insert(text.to_string(), t);
        t
    }
}

/// Of a pointer type: whether it is mutable, and what it points to unless
/// it is raw.
fn pointee(text: &str) -> Option<(bool, Option<&str>)> {
    let rest = text.strip_prefix("Unsafe")?;
    let (mutable, rest) = rest.strip_prefix("Mutable").map_or((false, rest), |r| (true, r));
    if rest == "RawPointer" {
        return Some((mutable, None));
    }
    Some((mutable, Some(rest.strip_prefix("Pointer<")?.strip_suffix('>')?)))
}

struct Cursor<'a> {
    rest: &'a str,
    types: &'a mut Types,
}

impl<'a> Cursor<'a> {
    fn eat(&mut self, s: &str) -> bool {
        match self.rest.strip_prefix(s) {
            Some(r) => {
                self.rest = r;
                true
            }
            None => false,
        }
    }

    fn expect(&mut self, s: &str) -> Result<(), String> {
        if self.eat(s) { Ok(()) } else { Err(format!("expected '{s}' at '{}'", self.rest)) }
    }

    fn end(&self) -> Result<(), String> {
        if self.rest.is_empty() { Ok(()) } else { Err(format!("unexpected '{}'", self.rest)) }
    }

    fn take(&mut self, n: usize) -> &'a str {
        let (a, b) = self.rest.split_at(n);
        self.rest = b;
        a
    }

    /// Everything up to one of `stops`.
    fn until(&mut self, stops: &[char]) -> &'a str {
        self.take(self.rest.find(stops).unwrap_or(self.rest.len()))
    }

    fn name(&mut self) -> Result<String, String> {
        self.expect("@")?;
        if self.rest.starts_with('"') {
            return self.string();
        }
        // A name may have colons, as in `rt:_tsAlloc`, but doesn't end in one.
        let n = self.rest.find([' ', '(', ')', ',']).unwrap_or(self.rest.len());
        let n = self.rest[..n].trim_end_matches(':').len();
        if n == 0 { Err(format!("expected a name at '{}'", self.rest)) } else { Ok(self.take(n).to_string()) }
    }

    /// A string in quotes, with Rust's escapes.
    fn string(&mut self) -> Result<String, String> {
        self.expect("\"")?;
        let mut out = String::new();
        loop {
            let n = self.rest.find(['"', '\\']).ok_or("a string has no end")?;
            out.push_str(self.take(n));
            if self.eat("\"") {
                return Ok(out);
            }
            self.take(1);
            let e = self.rest.chars().next().ok_or("a string has no end")?;
            self.take(e.len_utf8());
            out.push(match e {
                'n' => '\n',
                't' => '\t',
                'r' => '\r',
                '0' => '\0',
                '"' | '\'' | '\\' => e,
                'u' => {
                    self.expect("{")?;
                    let digits = self.until(&['}']);
                    self.expect("}")?;
                    let code = u32::from_str_radix(digits, 16).ok().and_then(char::from_u32);
                    code.ok_or_else(|| format!("no character has the number '{digits}'"))?
                }
                _ => return Err(format!("unknown escape '\\{e}'")),
            });
        }
    }

    fn number<T: std::str::FromStr>(&mut self) -> Result<T, String> {
        let digits = self.until(&[' ', ',', ')', '(', ']', ':']);
        digits.parse().map_err(|_| format!("expected a number at '{digits}{}'", self.rest))
    }

    fn value(&mut self) -> Result<Value, String> {
        self.expect("%")?;
        self.number().map(Value)
    }

    fn block(&mut self) -> Result<BlockId, String> {
        self.expect("b")?;
        self.number().map(BlockId)
    }

    /// A type: everything up to a comma, an equals sign or a closing
    /// parenthesis outside its own brackets.
    fn ty(&mut self) -> Result<Type, String> {
        let bytes = self.rest.as_bytes();
        let (mut depth, mut n) = (0, 0);
        while n < bytes.len() {
            match bytes[n] {
                b'-' if bytes.get(n + 1) == Some(&b'>') => n += 1,
                b'(' | b'[' | b'<' => depth += 1,
                b')' | b',' if depth == 0 => break,
                b' ' if depth == 0 && bytes[n..].starts_with(b" = ") => break,
                b')' | b']' | b'>' => depth -= 1,
                _ => {}
            }
            n += 1;
        }
        if n == 0 {
            return Err(format!("expected a type at '{}'", self.rest));
        }
        let text = self.take(n);
        Ok(self.types.get(text))
    }

    /// `(T, U)`
    fn type_list(&mut self) -> Result<Vec<Type>, String> {
        self.expect("(")?;
        let mut out = Vec::new();
        while !self.eat(")") {
            if !out.is_empty() {
                self.expect(", ")?;
            }
            out.push(self.ty()?);
        }
        Ok(out)
    }

    /// `%1: T, %2: U`
    fn typed_values(&mut self) -> Result<Vec<(Value, Type)>, String> {
        let mut out = Vec::new();
        loop {
            let v = self.value()?;
            self.expect(": ")?;
            out.push((v, self.ty()?));
            if !self.eat(", ") {
                return Ok(out);
            }
        }
    }

    fn values(&mut self) -> Result<Vec<Value>, String> {
        let mut out = vec![self.value()?];
        while self.eat(", ") {
            out.push(self.value()?);
        }
        Ok(out)
    }

    /// `(%1, %2)`
    fn args(&mut self) -> Result<Vec<Value>, String> {
        self.expect("(")?;
        if self.eat(")") {
            return Ok(Vec::new());
        }
        let out = self.values()?;
        self.expect(")")?;
        Ok(out)
    }

    fn target(&mut self) -> Result<Target, String> {
        let block = self.block()?;
        let args = if self.rest.starts_with('(') { self.args()? } else { Vec::new() };
        Ok(Target { block, args })
    }

    /// `[%1 + 8]`, or `[%1]` for no offset.
    fn address(&mut self) -> Result<(Value, u32), String> {
        self.expect("[")?;
        let v = self.value()?;
        let offset = if self.eat(" + ") { self.number()? } else { 0 };
        self.expect("]")?;
        Ok((v, offset))
    }

    /// `, %2`
    fn next(&mut self) -> Result<Value, String> {
        self.expect(", ")?;
        self.value()
    }

    fn terminator(&mut self) -> Result<Option<Terminator>, String> {
        Ok(Some(if self.eat("jump ") {
            Terminator::Jump(self.target()?)
        } else if self.eat("branch ") {
            let c = self.value()?;
            self.expect(", ")?;
            let a = self.target()?;
            self.expect(", ")?;
            Terminator::Branch(c, a, self.target()?)
        } else if self.eat("return") {
            Terminator::Return(if self.eat(" ") { self.values()? } else { Vec::new() })
        } else if self.eat("trap ") {
            Terminator::Trap(self.string()?)
        } else if self.eat("unreachable") {
            Terminator::Unreachable
        } else {
            return Ok(None);
        }))
    }

    /// An operation; `ty` is its first result's type.
    fn op(&mut self, ty: Option<Type>) -> Result<Op, String> {
        let name = self.until(&[' ']);
        self.eat(" ");
        if let Some(op) = BIN_OPS.into_iter().find(|op| bin_name(*op) == name) {
            return Ok(Op::Binary(op, self.value()?, self.next()?));
        }
        Ok(match name {
            "const" => Op::Const(match ty {
                Some(Type::Bool) => Const::Bool(self.number()?),
                // A `Float` constant is the nearest one to the text.
                Some(Type::Float) => Const::Float(self.number::<f32>()? as f64),
                Some(Type::Double) => Const::Float(self.number()?),
                _ => Const::Int(self.number()?),
            }),
            "neg" => Op::Unary(UnaryOp::Neg, self.value()?),
            "not" => Op::Unary(UnaryOp::Not, self.value()?),
            "bitnot" => Op::Unary(UnaryOp::BitNot, self.value()?),
            "convert" => Op::Convert(self.value()?),
            "truncate" => Op::Truncate(self.value()?),
            "bitcast" => Op::Bitcast(self.value()?),
            "take" => Op::Take(self.value()?),
            "call" => Op::Call(self.name()?, self.args()?),
            "addr" => Op::FuncAddr(self.name()?),
            "call_indirect" => Op::CallIndirect(self.value()?, self.args()?),
            "load" if self.rest.starts_with('@') => Op::LoadGlobal(self.name()?),
            "store" if self.rest.starts_with('@') => Op::StoreGlobal(self.name()?, self.next()?),
            "load" => {
                let (v, offset) = self.address()?;
                Op::Load(v, offset)
            }
            "store" => {
                let (v, offset) = self.address()?;
                Op::Store(v, self.next()?, offset)
            }
            "print" if self.rest.starts_with('"') => Op::PrintStr(self.string()?),
            "print" => Op::Print(self.value()?),
            "check" => {
                let v = self.value()?;
                self.expect(", ")?;
                Op::Check(v, self.string()?)
            }
            "string" => Op::StrConst(self.string()?),
            "memory.size" => Op::MemorySize,
            "memory.grow" => Op::MemoryGrow(self.value()?),
            "atomic.load" => Op::AtomicLoad(self.address()?.0),
            "atomic.add" => Op::AtomicAdd(self.address()?.0, self.next()?),
            "thread.base" => Op::ThreadBase,
            "trap.write" => Op::TrapMem(self.address()?.0, self.next()?),
            "write" => Op::WriteMem(self.address()?.0, self.next()?),
            "read" => Op::ReadMem(self.address()?.0, self.next()?),
            "args.sizes" => Op::ArgsSizes,
            "args.get" => Op::ArgsGet(self.address()?.0),
            "now" => Op::Now(self.number()?),
            "file.open" => Op::FileOpen(self.address()?.0, self.next()?, self.next()?),
            "file.read" | "file.write" => {
                let handle = self.value()?;
                self.expect(", ")?;
                let (at, _) = self.address()?;
                let n = self.next()?;
                if name == "file.read" { Op::FileRead(handle, at, n) } else { Op::FileWrite(handle, at, n) }
            }
            "file.close" => Op::FileClose(self.value()?),
            "file.remove" => Op::FileRemove(self.address()?.0, self.next()?),
            _ => return Err(format!("unknown instruction '{name}'")),
        })
    }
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn says_what_is_wrong() {
        let error = |body: &str| parse(&format!("func @main() -> () {{\nb0:\n    {body}\n}}\n")).unwrap_err();
        assert_eq!(error("%0: Int = frob %1"), "line 3: unknown instruction 'frob'");
        assert_eq!(error("%0: Int = add %1"), "line 3: expected ', ' at ''");
        assert_eq!(error("%0: Bool = const 1"), "line 3: expected a number at '1'");
        assert_eq!(error("trap \"x"), "line 3: a string has no end");
        assert_eq!(parse("func @f() -> () {\n").unwrap_err(), "@f has no end");
    }

    #[test]
    fn reads_odd_names_and_types() {
        let text = "global @\"Box<(Int, Int)>.x\": [(Int) -> Int]\n\nfunc @f(any P & Q, UnsafePointer<Int8>) -> () {\n\
                    b0(%0: any P & Q, %1: UnsafePointer<Int8>):\n    %2: [Int: Double?] = string \"a\\u{7f}\\\"\"\n    \
                    %3: Double = const inf\n    return\n}\n";
        assert_eq!(parse(text).unwrap().to_string(), text);
    }
}
