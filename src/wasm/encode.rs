//! A minimal WebAssembly binary encoder: just the sections and
//! instructions the tinyswift backend emits.

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ValType {
    I32,
    I64,
    F32,
    F64,
}

impl ValType {
    /// The name in Wasm's text format.
    pub fn name(self) -> &'static str {
        match self {
            ValType::I32 => "i32",
            ValType::I64 => "i64",
            ValType::F32 => "f32",
            ValType::F64 => "f64",
        }
    }

    fn byte(self) -> u8 {
        match self {
            ValType::I32 => 0x7f,
            ValType::I64 => 0x7e,
            ValType::F32 => 0x7d,
            ValType::F64 => 0x7c,
        }
    }
}

pub fn uleb(out: &mut Vec<u8>, mut v: u64) {
    loop {
        let b = (v & 0x7f) as u8;
        v >>= 7;
        if v == 0 {
            out.push(b);
            return;
        }
        out.push(b | 0x80);
    }
}

pub fn sleb(out: &mut Vec<u8>, mut v: i64) {
    loop {
        let b = (v & 0x7f) as u8;
        v >>= 7;
        let done = (v == 0 && b & 0x40 == 0) || (v == -1 && b & 0x40 != 0);
        if done {
            out.push(b);
            return;
        }
        out.push(b | 0x80);
    }
}

fn name(out: &mut Vec<u8>, s: &str) {
    uleb(out, s.len() as u64);
    out.extend_from_slice(s.as_bytes());
}

/// Instruction opcodes (MVP plus multi-value block types).
pub mod op {
    pub const UNREACHABLE: u8 = 0x00;
    pub const BLOCK: u8 = 0x02;
    pub const LOOP: u8 = 0x03;
    pub const IF: u8 = 0x04;
    pub const ELSE: u8 = 0x05;
    pub const END: u8 = 0x0b;
    pub const BR: u8 = 0x0c;
    pub const BR_IF: u8 = 0x0d;
    pub const RETURN: u8 = 0x0f;
    pub const CALL: u8 = 0x10;
    pub const CALL_INDIRECT: u8 = 0x11;
    pub const RETURN_CALL: u8 = 0x12;
    pub const RETURN_CALL_INDIRECT: u8 = 0x13;
    pub const DROP: u8 = 0x1a;
    pub const SELECT: u8 = 0x1b;
    pub const LOCAL_GET: u8 = 0x20;
    pub const LOCAL_SET: u8 = 0x21;
    pub const LOCAL_TEE: u8 = 0x22;
    pub const GLOBAL_GET: u8 = 0x23;
    pub const GLOBAL_SET: u8 = 0x24;
    pub const I32_LOAD: u8 = 0x28;
    pub const I64_LOAD: u8 = 0x29;
    pub const F32_LOAD: u8 = 0x2a;
    pub const F64_LOAD: u8 = 0x2b;
    pub const I32_LOAD8_U: u8 = 0x2d;
    pub const I64_LOAD8_S: u8 = 0x30;
    pub const I64_LOAD8_U: u8 = 0x31;
    pub const I64_LOAD16_S: u8 = 0x32;
    pub const I64_LOAD16_U: u8 = 0x33;
    pub const I64_LOAD32_S: u8 = 0x34;
    pub const I64_LOAD32_U: u8 = 0x35;
    pub const I64_STORE: u8 = 0x37;
    pub const F32_STORE: u8 = 0x38;
    pub const F64_STORE: u8 = 0x39;
    pub const I64_STORE8: u8 = 0x3c;
    pub const I64_STORE16: u8 = 0x3d;
    pub const I64_STORE32: u8 = 0x3e;
    pub const MEMORY_SIZE: u8 = 0x3f;
    pub const MEMORY_GROW: u8 = 0x40;
    pub const I32_STORE: u8 = 0x36;
    pub const I32_STORE8: u8 = 0x3a;
    pub const I32_CONST: u8 = 0x41;
    pub const I64_CONST: u8 = 0x42;
    pub const F32_CONST: u8 = 0x43;
    pub const F64_CONST: u8 = 0x44;
    pub const I32_EQZ: u8 = 0x45;
    pub const I32_EQ: u8 = 0x46;
    pub const I32_NE: u8 = 0x47;
    pub const I32_LT_U: u8 = 0x49;
    pub const I32_GT_U: u8 = 0x4b;
    pub const I32_GE_U: u8 = 0x4f;
    pub const I64_EQZ: u8 = 0x50;
    pub const I64_EQ: u8 = 0x51;
    pub const I64_NE: u8 = 0x52;
    pub const I64_LT_S: u8 = 0x53;
    pub const I64_LT_U: u8 = 0x54;
    pub const I64_GT_S: u8 = 0x55;
    pub const I64_GT_U: u8 = 0x56;
    pub const I64_LE_S: u8 = 0x57;
    pub const I64_LE_U: u8 = 0x58;
    pub const I64_GE_S: u8 = 0x59;
    pub const I64_GE_U: u8 = 0x5a;
    pub const F32_EQ: u8 = 0x5b;
    pub const F64_EQ: u8 = 0x61;
    pub const F64_NE: u8 = 0x62;
    pub const F64_LT: u8 = 0x63;
    pub const F64_GE: u8 = 0x66;
    pub const I32_ADD: u8 = 0x6a;
    pub const I32_SUB: u8 = 0x6b;
    pub const I32_AND: u8 = 0x71;
    pub const I32_SHL: u8 = 0x74;
    pub const I32_OR: u8 = 0x72;
    pub const I64_ADD: u8 = 0x7c;
    pub const I64_SUB: u8 = 0x7d;
    pub const I64_MUL: u8 = 0x7e;
    pub const I64_DIV_S: u8 = 0x7f;
    pub const I64_DIV_U: u8 = 0x80;
    pub const I64_REM_S: u8 = 0x81;
    pub const I64_REM_U: u8 = 0x82;
    pub const I64_AND: u8 = 0x83;
    pub const I64_OR: u8 = 0x84;
    pub const I64_XOR: u8 = 0x85;
    pub const I64_SHL: u8 = 0x86;
    pub const I64_SHR_S: u8 = 0x87;
    pub const I64_SHR_U: u8 = 0x88;
    pub const F32_NEG: u8 = 0x8c;
    pub const F32_ADD: u8 = 0x92;
    pub const F64_ABS: u8 = 0x99;
    pub const F64_NEG: u8 = 0x9a;
    pub const F64_CEIL: u8 = 0x9b;
    pub const F64_FLOOR: u8 = 0x9c;
    pub const F64_TRUNC: u8 = 0x9d;
    pub const F64_NEAREST: u8 = 0x9e;
    pub const F64_SQRT: u8 = 0x9f;
    pub const F64_ADD: u8 = 0xa0;
    pub const F64_SUB: u8 = 0xa1;
    pub const F64_COPYSIGN: u8 = 0xa6;
    pub const I32_WRAP_I64: u8 = 0xa7;
    pub const I64_EXTEND_I32_S: u8 = 0xac;
    pub const I64_EXTEND_I32_U: u8 = 0xad;
    pub const I64_TRUNC_F64_S: u8 = 0xb0;
    pub const I64_TRUNC_F64_U: u8 = 0xb1;
    pub const F32_CONVERT_I64_S: u8 = 0xb4;
    pub const F32_CONVERT_I64_U: u8 = 0xb5;
    pub const F32_DEMOTE_F64: u8 = 0xb6;
    pub const F64_CONVERT_I32_U: u8 = 0xb8;
    pub const F64_CONVERT_I64_S: u8 = 0xb9;
    pub const F64_CONVERT_I64_U: u8 = 0xba;
    pub const F64_PROMOTE_F32: u8 = 0xbb;
    pub const I32_REINTERPRET_F32: u8 = 0xbc;
    pub const F32_REINTERPRET_I32: u8 = 0xbe;
    pub const I64_REINTERPRET_F64: u8 = 0xbd;
    pub const F64_REINTERPRET_I64: u8 = 0xbf;
    /// Offsets from `F32_ADD`/`F64_ADD` and `F32_EQ`/`F64_EQ`.
    pub const FSUB: u8 = 1;
    pub const FMUL: u8 = 2;
    pub const FDIV: u8 = 3;
    pub const FNE: u8 = 1;
    pub const FLT: u8 = 2;
    pub const FGT: u8 = 3;
    pub const FLE: u8 = 4;
    pub const FGE: u8 = 5;
}

/// The body of one function being assembled.
#[derive(Default)]
pub struct Code {
    pub bytes: Vec<u8>,
    /// Call sites: where in `bytes` each `call`'s function index goes (it
    /// is written when the module is encoded, as imports nobody calls are
    /// left out and the indices after them shift).
    calls: Vec<(usize, u32)>,
}

/// A block type: no results, or one value.
#[derive(Clone, Copy)]
pub enum BlockType {
    Empty,
    Value(ValType),
}

impl Code {
    pub fn op(&mut self, o: u8) -> &mut Self {
        self.bytes.push(o);
        self
    }

    fn idx(&mut self, o: u8, i: u32) -> &mut Self {
        self.bytes.push(o);
        uleb(&mut self.bytes, i as u64);
        self
    }

    pub fn get(&mut self, local: u32) -> &mut Self {
        self.idx(op::LOCAL_GET, local)
    }

    pub fn set(&mut self, local: u32) -> &mut Self {
        self.idx(op::LOCAL_SET, local)
    }

    pub fn tee(&mut self, local: u32) -> &mut Self {
        self.idx(op::LOCAL_TEE, local)
    }

    pub fn global_get(&mut self, g: u32) -> &mut Self {
        self.idx(op::GLOBAL_GET, g)
    }

    pub fn global_set(&mut self, g: u32) -> &mut Self {
        self.idx(op::GLOBAL_SET, g)
    }

    pub fn call(&mut self, f: u32) -> &mut Self {
        self.bytes.push(op::CALL);
        self.calls.push((self.bytes.len(), f));
        self
    }

    /// A tail call (Wasm 3.0): returns what `f` returns, reusing the frame.
    pub fn return_call(&mut self, f: u32) -> &mut Self {
        self.bytes.push(op::RETURN_CALL);
        self.calls.push((self.bytes.len(), f));
        self
    }

    /// The bytes with call sites filled in.
    fn finish(&self, remap: &impl Fn(u32) -> u32) -> Vec<u8> {
        let mut out = Vec::with_capacity(self.bytes.len() + 2 * self.calls.len());
        let mut at = 0;
        for &(pos, f) in &self.calls {
            out.extend_from_slice(&self.bytes[at..pos]);
            uleb(&mut out, remap(f) as u64);
            at = pos;
        }
        out.extend_from_slice(&self.bytes[at..]);
        out
    }

    /// Calls the function at the table index on the stack, of type `ty`.
    pub fn call_indirect(&mut self, ty: u32) -> &mut Self {
        self.idx(op::CALL_INDIRECT, ty);
        self.bytes.push(0);
        self
    }

    /// `call_indirect` as a tail call.
    pub fn return_call_indirect(&mut self, ty: u32) -> &mut Self {
        self.idx(op::RETURN_CALL_INDIRECT, ty);
        self.bytes.push(0);
        self
    }

    pub fn br(&mut self, depth: u32) -> &mut Self {
        self.idx(op::BR, depth)
    }

    pub fn br_if(&mut self, depth: u32) -> &mut Self {
        self.idx(op::BR_IF, depth)
    }

    pub fn i32(&mut self, v: i32) -> &mut Self {
        self.bytes.push(op::I32_CONST);
        sleb(&mut self.bytes, v as i64);
        self
    }

    pub fn i64(&mut self, v: i64) -> &mut Self {
        self.bytes.push(op::I64_CONST);
        sleb(&mut self.bytes, v);
        self
    }

    pub fn f32(&mut self, v: f32) -> &mut Self {
        self.bytes.push(op::F32_CONST);
        self.bytes.extend_from_slice(&v.to_le_bytes());
        self
    }

    pub fn f64(&mut self, v: f64) -> &mut Self {
        self.bytes.push(op::F64_CONST);
        self.bytes.extend_from_slice(&v.to_le_bytes());
        self
    }

    fn structured(&mut self, o: u8, bt: BlockType) -> &mut Self {
        self.bytes.push(o);
        self.bytes.push(match bt {
            BlockType::Empty => 0x40,
            BlockType::Value(t) => t.byte(),
        });
        self
    }

    pub fn block(&mut self) -> &mut Self {
        self.structured(op::BLOCK, BlockType::Empty)
    }

    pub fn loop_(&mut self) -> &mut Self {
        self.structured(op::LOOP, BlockType::Empty)
    }

    pub fn if_(&mut self) -> &mut Self {
        self.structured(op::IF, BlockType::Empty)
    }

    pub fn if_value(&mut self, t: ValType) -> &mut Self {
        self.structured(op::IF, BlockType::Value(t))
    }

    pub fn else_(&mut self) -> &mut Self {
        self.op(op::ELSE)
    }

    pub fn end(&mut self) -> &mut Self {
        self.op(op::END)
    }

    /// A memory access with natural alignment `align` (log2) and offset.
    pub fn mem(&mut self, o: u8, align: u32, offset: u32) -> &mut Self {
        self.bytes.push(o);
        uleb(&mut self.bytes, align as u64);
        uleb(&mut self.bytes, offset as u64);
        self
    }
}

pub struct Func {
    pub params: Vec<ValType>,
    pub results: Vec<ValType>,
    pub locals: Vec<ValType>,
    pub code: Code,
}

/// Call sites refer to the module's `more_imports` by position from here.
pub const MORE_IMPORTS: u32 = 1 << 31;

/// An import; one that no code calls is left out of the module.
#[derive(Clone, PartialEq, Eq)]
pub struct Import {
    pub module: String,
    pub name: String,
    pub params: Vec<ValType>,
    pub results: Vec<ValType>,
}

#[derive(Default)]
pub struct Module {
    pub imports: Vec<Import>,
    /// Imports found while generating code, called as `MORE_IMPORTS + i`.
    pub more_imports: Vec<Import>,
    pub funcs: Vec<Func>,
    /// Mutable globals, zero-initialized.
    pub globals: Vec<ValType>,
    /// Minimum memory size in 64 KiB pages.
    pub pages: u32,
    /// Import the memory as `env.memory` instead of defining it (inside a
    /// component, where the memory is shared with the WASI adapter).
    pub import_memory: bool,
    pub data: Vec<(u32, Vec<u8>)>,
    /// Exported functions (by index, counting imports first).
    pub exports: Vec<(String, u32)>,
    /// Function types registered ahead of the rest, for `call_indirect`
    /// (whose type indices are these positions).
    pub types: Vec<(Vec<ValType>, Vec<ValType>)>,
    /// The function table's entries (function indices); no table when
    /// empty.
    pub table: Vec<u32>,
    /// Define a table with one empty entry and export it as `table`.
    pub export_table: bool,
}

impl Module {
    pub fn encode(&self) -> Vec<u8> {
        // Imports no code calls are left out; the indices after them shift.
        let n = self.imports.len() as u32;
        let mut called = vec![false; n as usize];
        for f in &self.funcs {
            for &(_, i) in &f.code.calls {
                if i < n {
                    called[i as usize] = true;
                }
            }
        }
        let mut new_index = Vec::new();
        let mut kept = 0;
        for c in &called {
            new_index.push(kept);
            kept += *c as u32;
        }
        let more = self.more_imports.len() as u32;
        let remap = |f: u32| match f {
            _ if f >= MORE_IMPORTS => kept + (f - MORE_IMPORTS),
            _ if f < n => new_index[f as usize],
            _ => f - (n - kept) + more,
        };
        let imports: Vec<&Import> =
            self.imports.iter().zip(&called).filter(|(_, c)| **c).map(|(i, _)| i).chain(&self.more_imports).collect();
        let mut out = b"\0asm\x01\0\0\0".to_vec();
        let mut types = self.types.clone();
        let mut type_of = |p: &[ValType], r: &[ValType]| -> u32 {
            let key = (p.to_vec(), r.to_vec());
            match types.iter().position(|t| *t == key) {
                Some(i) => i as u32,
                None => {
                    types.push(key);
                    types.len() as u32 - 1
                }
            }
        };
        let import_types: Vec<u32> = imports.iter().map(|i| type_of(&i.params, &i.results)).collect();
        let func_types: Vec<u32> = self.funcs.iter().map(|f| type_of(&f.params, &f.results)).collect();

        let section = |out: &mut Vec<u8>, id: u8, body: Vec<u8>| {
            out.push(id);
            uleb(out, body.len() as u64);
            out.extend(body);
        };
        let vec_of = |n: usize, body: &mut Vec<u8>| uleb(body, n as u64);

        let mut s = Vec::new();
        vec_of(types.len(), &mut s);
        for (p, r) in &types {
            s.push(0x60);
            uleb(&mut s, p.len() as u64);
            s.extend(p.iter().map(|t| t.byte()));
            uleb(&mut s, r.len() as u64);
            s.extend(r.iter().map(|t| t.byte()));
        }
        section(&mut out, 1, s);

        let mut s = Vec::new();
        vec_of(imports.len() + self.import_memory as usize, &mut s);
        for (i, imp) in imports.iter().enumerate() {
            name(&mut s, &imp.module);
            name(&mut s, &imp.name);
            s.push(0x00);
            uleb(&mut s, import_types[i] as u64);
        }
        if self.import_memory {
            name(&mut s, "env");
            name(&mut s, "memory");
            s.push(0x02);
            s.push(0x00);
            uleb(&mut s, self.pages as u64);
        }
        section(&mut out, 2, s);

        let mut s = Vec::new();
        vec_of(self.funcs.len(), &mut s);
        for t in &func_types {
            uleb(&mut s, *t as u64);
        }
        section(&mut out, 3, s);

        if !self.table.is_empty() || self.export_table {
            let mut s = Vec::new();
            vec_of(1, &mut s);
            s.push(0x70); // funcref
            s.push(0x00);
            uleb(&mut s, self.table.len().max(1) as u64);
            section(&mut out, 4, s);
        }

        if !self.import_memory {
            let mut s = Vec::new();
            vec_of(1, &mut s);
            s.push(0x00);
            uleb(&mut s, self.pages as u64);
            section(&mut out, 5, s);
        }

        let mut s = Vec::new();
        vec_of(self.globals.len(), &mut s);
        for g in &self.globals {
            s.push(g.byte());
            s.push(0x01);
            let mut init = Code::default();
            match g {
                ValType::I32 => init.i32(0),
                ValType::I64 => init.i64(0),
                ValType::F32 => init.f32(0.0),
                ValType::F64 => init.f64(0.0),
            };
            init.end();
            s.extend(init.bytes);
        }
        section(&mut out, 6, s);

        let mut s = Vec::new();
        vec_of(self.exports.len() + 1 + self.export_table as usize, &mut s);
        name(&mut s, "memory");
        s.push(0x02);
        uleb(&mut s, 0);
        if self.export_table {
            name(&mut s, "table");
            s.push(0x01);
            uleb(&mut s, 0);
        }
        for (n, f) in &self.exports {
            name(&mut s, n);
            s.push(0x00);
            uleb(&mut s, remap(*f) as u64);
        }
        section(&mut out, 7, s);

        if !self.table.is_empty() {
            // One active segment filling the table from 0.
            let mut s = Vec::new();
            vec_of(1, &mut s);
            s.push(0x00);
            let mut c = Code::default();
            c.i32(0).end();
            s.extend(c.bytes);
            vec_of(self.table.len(), &mut s);
            for f in &self.table {
                uleb(&mut s, remap(*f) as u64);
            }
            section(&mut out, 9, s);
        }

        let mut s = Vec::new();
        vec_of(self.funcs.len(), &mut s);
        for f in &self.funcs {
            let mut body = Vec::new();
            // Locals, run-length encoded.
            let mut runs: Vec<(u32, ValType)> = Vec::new();
            for t in &f.locals {
                match runs.last_mut() {
                    Some((n, lt)) if lt == t => *n += 1,
                    _ => runs.push((1, *t)),
                }
            }
            uleb(&mut body, runs.len() as u64);
            for (n, t) in runs {
                uleb(&mut body, n as u64);
                body.push(t.byte());
            }
            body.extend(f.code.finish(&remap));
            body.push(op::END);
            uleb(&mut s, body.len() as u64);
            s.extend(body);
        }
        section(&mut out, 10, s);

        let mut s = Vec::new();
        vec_of(self.data.len(), &mut s);
        for (offset, bytes) in &self.data {
            s.push(0x00);
            let mut c = Code::default();
            c.i32(*offset as i32).end();
            s.extend(c.bytes);
            uleb(&mut s, bytes.len() as u64);
            s.extend_from_slice(bytes);
        }
        section(&mut out, 11, s);
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn leb128() {
        let mut v = Vec::new();
        uleb(&mut v, 624485);
        assert_eq!(v, [0xe5, 0x8e, 0x26]);
        let mut v = Vec::new();
        sleb(&mut v, -123456);
        assert_eq!(v, [0xc0, 0xbb, 0x78]);
        let mut v = Vec::new();
        sleb(&mut v, 64);
        assert_eq!(v, [0xc0, 0x00]);
    }
}
