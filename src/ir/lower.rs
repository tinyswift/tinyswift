//! Lowering from the checked AST to tinyIR.
//!
//! SSA form is built directly while lowering, with the algorithm of Braun
//! et al., "Simple and Efficient Construction of Static Single Assignment
//! Form" (CC 2013): each block records the current value of every local
//! variable; a read in a block that does not define it looks it up in the
//! predecessors, adding a block parameter where control flow merges. A
//! block is sealed once all its predecessors are known.
//!
//! Value types are taken apart into their scalar leaves ("scalar
//! replacement of aggregates"): a struct is its fields' leaves in order, a
//! tuple its elements', an optional a `Bool` flag followed by its payload
//! (an optional class reference is just the reference, null for `nil`),
//! and an enum an `Int` tag followed by the payload of every case. tinyIR
//! itself only knows scalars, so values of these types live in SSA values
//! and never touch memory. Functions take and return leaves; `inout`
//! parameters and `mutating` methods follow Swift's copy-in/copy-out model:
//! the final values are returned after the function's result, and the
//! caller writes them back.
//!
//! Class instances live on the heap: a reference count, the class's id,
//! then the leaves of the stored properties in 8-byte slots. References
//! are counted with "owned" values throughout: every expression produces
//! a +1 value that its consumer takes over (a variable, an aggregate, a
//! call's caller) or releases. Parameters and `self` are borrowed (the
//! caller keeps its references alive across the call); `inout` values are
//! moved in and back out. Each scope releases its variables when control
//! leaves it, after its `defer` blocks. Payloads of inactive enum cases
//! and of `nil` are zero, so releasing every reference leaf of a value is
//! always right (releasing a null reference does nothing).

use super::*;
use crate::ast::*;
use crate::diag::{Diagnostic, Span};
use crate::sema::{Checked, FuncSig, Nested, bound_before_arguments, escaped_deinit};
use std::collections::{HashMap, HashSet};

mod array;
pub use array::ITEMS as ARRAY_ITEMS;
mod class;
mod closure;
mod dict;
mod existential;
mod string;

type Result<T> = std::result::Result<T, Diagnostic>;

fn unsupported(span: Span, what: &str) -> Diagnostic {
    Diagnostic::error(span, format!("tinyIR does not support {what} yet"))
}

/// Whether tinyIR holds values of type `t` directly.
fn scalar(t: Type) -> bool {
    t.is_numeric() || t == Type::Bool
}

/// Whether values of type `t` are counted references to heap objects.
fn is_ref(t: Type) -> bool {
    matches!(t, Type::Class(_) | Type::Array(_) | Type::Dict(_) | Type::String | Type::Character | Type::Object)
}

/// Whether an optional is one nullable word, `nil` being 0: a class
/// reference (as `Node?` is) or a pointer. Other optionals are a flag
/// followed by the payload.
fn nullable(t: Type) -> bool {
    // Empty strings, arrays and dictionaries are null references, so only
    // class instances leave null free.
    matches!(t.optional_inner(), Some(Type::Class(_) | Type::Pointer(_)))
}

/// Where the first stored property of a class instance is, after the
/// reference count and the class id.
const OBJ_HEADER: u32 = 16;
/// The header of a class instance: the reference count, the class id and
/// the weak reference box (see `class`).
const CLASS_HEADER: u32 = 24;

/// The reference count objects get while their `deinit` runs, so that
/// retains and releases of `self` there cannot free them again.
const DYING: i128 = 1 << 40;
/// The reference count of an object while its deinitializers run: what they
/// retain they must release again.
const ENDING: i128 = 1 << 38;

const NIL_MSG: &str = "Fatal error: Unexpectedly found nil while unwrapping an Optional value";

/// The scalar leaves of a type.
type Leaves = std::rc::Rc<[Type]>;

/// Numbers for the program's nominal types and the kinds of its objects
/// (the word at offset 8). A kind belongs to a family, whose numbers start
/// at a multiple of 2^28.
struct Numbers {
    /// Whether a number comes from the name of what it stands for, so that
    /// it stays the same when other declarations are added, and the code
    /// that contains it can be reused. Otherwise they count from 0, which
    /// makes for smaller and faster dispatch code.
    stable: bool,
    /// The number of each (family, index) in use, ...
    given: std::cell::RefCell<FastMap<(u32, u32), u32>>,
    /// ... and those numbers.
    used: std::cell::RefCell<FastSet<u32>>,
}

impl Numbers {
    /// The number of the `index`th member of the family that starts at
    /// `family`, called `name`.
    fn get(&self, family: u32, index: u32, name: impl FnOnce() -> String) -> u32 {
        if !self.stable {
            return family + index;
        }
        let mut used = self.used.borrow_mut();
        *self.given.borrow_mut().entry((family, index)).or_insert_with(|| {
            let mut h = std::collections::hash_map::DefaultHasher::new();
            std::hash::Hash::hash(&name(), &mut h);
            let mut n = std::hash::Hasher::finish(&h) as u32;
            // The next free one, should two names (or their hashes) agree.
            while !used.insert(family | n & 0x0FFF_FFFF) {
                n = n.wrapping_add(1);
            }
            family | n & 0x0FFF_FFFF
        })
    }
}

/// Program-wide facts the lowering of every function needs.
struct Ctx<'a> {
    checked: &'a Checked,
    module: String,
    globals: HashMap<String, Type>,
    /// Default values of each struct's stored properties.
    defaults: HashMap<StructId, Vec<Option<&'a Expr>>>,
    /// The numbers of nominal types and object kinds.
    numbers: Numbers,
    /// The element types of the arrays the program creates.
    arrays: std::cell::RefCell<Vec<Type>>,
    /// Closures to lower (their index gives their environments' kind).
    closures: std::cell::RefCell<Vec<&'a crate::ast::Closure>>,
    /// Functions used as values, which need a thunk.
    thunks: std::cell::RefCell<Vec<String>>,
    /// The dictionary types the program uses (their index gives their kind).
    dicts: std::cell::RefCell<Vec<Type>>,
    /// Struct and enum types boxed as `any P` values.
    eboxes: std::cell::RefCell<HashSet<StructId>>,
    /// Requirements called on `any P` values: (existential, slot).
    witness_calls: std::cell::RefCell<HashSet<(TyId, usize)>>,
    /// Types held in boxes (captured variables).
    boxes: std::cell::RefCell<Vec<Type>>,
    /// The element types of the arrays the program sorts.
    sorted: std::cell::RefCell<Vec<Type>>,
    /// The array types the program prints (each printed by a function of
    /// its own, `$print_arr<index>`, so recursive types print), and where.
    printed: std::cell::RefCell<Vec<(Type, Span)>>,
    /// ... and of those it sorts with a comparison function.
    sorted_by: std::cell::RefCell<Vec<Type>>,
    /// Static stored properties: globals initialized on first use.
    statics: HashSet<String>,
    /// Whether the program handles strings (and needs their destructor).
    uses_strings: std::cell::Cell<bool>,
    /// C shims by name, for C functions with struct parameters or results.
    c_shims: std::cell::RefCell<std::collections::BTreeMap<String, String>>,
    /// The leaves of each type looked up so far (see `leaves`).
    leaves: std::cell::RefCell<FastMap<Type, Option<Leaves>>>,
    /// Closures passed to C as function pointers (each called through a
    /// function without the environment parameter).
    c_callbacks: std::cell::RefCell<Vec<&'a crate::ast::Closure>>,
}

impl<'a> Ctx<'a> {
    /// The name to call the function `sym` by: a C function is called by
    /// its symbol name, as `c:name`.
    fn call_name(&self, sym: &str) -> String {
        let sig = &self.checked.funcs[sym];
        let Some(c) = &sig.extern_c else { return sym.to_string() };
        // The task runtime's own functions (`ts_co_wait_fd`).
        if c.starts_with("ts_co_") {
            self.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
        }
        if sig.params.iter().chain(std::iter::once(&sig.ret)).any(|t| matches!(t, Type::Struct(_))) {
            return self.c_shim(c, &sig.params, sig.ret);
        }
        // `c:name#mask` marks pointer parameters and results ('p'), which
        // native code translates to and from real addresses, and which are
        // `i32` in a Wasm import. Raw pointers
        // are C's own addresses, passed through as they are.
        let wasm = crate::ast::wasm_import(c).is_some();
        let ptr = |t: &Type| if t.pointer_info().is_some_and(|(p, _)| wasm || p != Type::Void) { 'p' } else { '.' };
        let mask: String = sig.params.iter().chain(std::iter::once(&sig.ret)).map(ptr).collect();
        if mask.contains('p') { format!("c:{c}#{mask}") } else { format!("c:{c}") }
    }

    /// The C type of a C function's parameter or result.
    fn c_decl_type(&self, t: Type) -> String {
        match t {
            Type::Struct(id) => format!("struct ts_c{}", id.0),
            Type::Void => "void".into(),
            Type::Bool => "bool".into(),
            Type::Float => "float".into(),
            Type::Double => "double".into(),
            _ if t.pointer_info().is_some() => "void *".into(),
            _ => match t.int_info() {
                Some((bits, true)) => format!("int{bits}_t"),
                Some((bits, false)) => format!("uint{bits}_t"),
                None => "int64_t".into(),
            },
        }
    }

    /// The C definition of struct `id` (with the structs it holds first),
    /// unless in `done`.
    fn c_struct_decl(&self, id: u32, done: &mut HashSet<u32>) -> String {
        if !done.insert(id) {
            return String::new();
        }
        let mut out = String::new();
        let mut fields = String::new();
        for (i, f) in self.info(StructId(id)).fields.iter().enumerate() {
            if let Type::Struct(inner) = f.ty {
                out.push_str(&self.c_struct_decl(inner.0, done));
            }
            fields.push_str(&format!(" {} f{i};", self.c_decl_type(f.ty)));
        }
        out.push_str(&format!("struct ts_c{id} {{{fields} }};\n"));
        out
    }

    /// The C expression that builds a value of type `t` from the shim's
    /// parameters, from `next` on.
    fn c_build(&self, t: Type, next: &mut usize) -> String {
        match t {
            Type::Struct(id) => {
                let parts: Vec<String> = self.info(id).fields.iter().map(|f| self.c_build(f.ty, next)).collect();
                format!("(struct ts_c{}){{{}}}", id.0, parts.join(", "))
            }
            _ => {
                *next += 1;
                format!("a{}", *next - 1)
            }
        }
    }

    /// The shim through which C function `c` with struct parameters or
    /// result is called: it takes every scalar leaf, and the address to
    /// store a struct result at, so that native code needs no struct ABI.
    fn c_shim(&self, c: &str, params: &[Type], ret: Type) -> String {
        let name = format!("ts_shim_{c}");
        let mut leaves = Vec::new();
        for p in params {
            leaves.extend(self.c_leaves(*p));
        }
        let struct_ret = matches!(ret, Type::Struct(_));
        let ptr = |t: &Type| if t.pointer_info().is_some_and(|(p, _)| p != Type::Void) { 'p' } else { '.' };
        let mut mask: String = leaves.iter().map(ptr).collect();
        // The out address, then the result.
        if struct_ret {
            mask.push_str("p.");
        } else {
            mask.push(ptr(&ret));
        }
        let mut shims = self.c_shims.borrow_mut();
        if !shims.contains_key(&name) {
            let mut src = String::new();
            for t in params.iter().chain(std::iter::once(&ret)) {
                if let Type::Struct(id) = t {
                    src.push_str(&format!("// struct {}\n", id.0));
                }
            }
            let decl_params: Vec<String> = params.iter().map(|t| self.c_decl_type(*t)).collect();
            let decl_params = if decl_params.is_empty() { "void".to_string() } else { decl_params.join(", ") };
            src.push_str(&format!("{} {c}({decl_params});\n", self.c_decl_type(ret)));
            let mut shim_params: Vec<String> =
                leaves.iter().enumerate().map(|(i, t)| format!("{} a{i}", self.c_decl_type(*t))).collect();
            if struct_ret {
                shim_params.push("void *out".into());
            }
            let shim_params = if shim_params.is_empty() { "void".to_string() } else { shim_params.join(", ") };
            let mut next = 0;
            let args: Vec<String> = params.iter().map(|t| self.c_build(*t, &mut next)).collect();
            let call = format!("{c}({})", args.join(", "));
            let (shim_ret, body) = if struct_ret {
                (
                    "void".to_string(),
                    format!("{} r = {call}; __builtin_memcpy(out, &r, sizeof r);", self.c_decl_type(ret)),
                )
            } else if ret == Type::Void {
                ("void".to_string(), format!("{call};"))
            } else {
                (self.c_decl_type(ret), format!("return {call};"))
            };
            src.push_str(&format!("{shim_ret} {name}({shim_params}) {{ {body} }}\n\n"));
            shims.insert(name.clone(), src);
        }
        format!("c:{name}#{mask}")
    }

    /// The number of nominal type `id`: the kind of its instances if it is
    /// a class, and what tells the type of an `any P` value.
    fn type_number(&self, id: StructId) -> u32 {
        self.numbers.get(0, id.0, || self.info(id).name.clone())
    }

    fn info(&self, id: StructId) -> &'a crate::sema::StructInfo {
        &self.checked.structs[id.0 as usize]
    }

    /// The scalar leaves of `t`, or `None` when tinyIR cannot hold it yet.
    fn leaves(&self, t: Type) -> Option<Vec<Type>> {
        self.shared_leaves(t).map(|l| l.to_vec())
    }

    /// `leaves`, computed once per type.
    fn shared_leaves(&self, t: Type) -> Option<Leaves> {
        if let Some(known) = self.leaves.borrow().get(&t) {
            return known.clone();
        }
        let mut out = Vec::new();
        let l = self.collect_leaves(t, &mut out, 0).then(|| out.into());
        self.leaves.borrow_mut().insert(t, l.clone());
        l
    }

    fn collect_leaves(&self, t: Type, out: &mut Vec<Type>, depth: usize) -> bool {
        if depth > 32 {
            return false;
        }
        match t {
            _ if scalar(t) || is_ref(t) => out.push(t),
            // The code's address and the environment.
            Type::Func(_) => out.extend([Type::Int, Type::Object]),
            // The box and the concrete type's id.
            Type::Existential(_) => out.extend([Type::Object, Type::Int]),
            // An address in linear memory.
            Type::Pointer(_) => match t.inout_type() {
                Some(t) => return self.collect_leaves(t, out, depth + 1),
                None => out.push(Type::Int),
            },
            Type::Void => {}
            Type::Tuple(_) => {
                for (_, e) in t.tuple_elems().unwrap() {
                    if !self.collect_leaves(e, out, depth + 1) {
                        return false;
                    }
                }
            }
            Type::Optional(_) => {
                if !nullable(t) {
                    out.push(Type::Bool);
                }
                return self.collect_leaves(t.optional_inner().unwrap(), out, depth + 1);
            }
            Type::Struct(id) => {
                for f in &self.info(id).fields {
                    if !self.collect_leaves(f.ty, out, depth + 1) {
                        return false;
                    }
                }
            }
            Type::Enum(id) => {
                out.push(Type::Int);
                for c in &self.info(id).cases {
                    for p in c.stored() {
                        if !self.collect_leaves(p, out, depth + 1) {
                            return false;
                        }
                    }
                }
            }
            _ => return false,
        }
        true
    }

    /// The C layout of a pointee (a C scalar or a struct of those): its
    /// stride, alignment and the byte offset of each leaf.
    fn c_layout(&self, t: Type) -> (u32, u32, Vec<u32>) {
        match t {
            Type::Struct(_) | Type::Tuple(_) => {
                let (mut size, mut align, mut offsets) = (0u32, 1u32, Vec::new());
                let parts: Vec<Type> = match t {
                    Type::Struct(id) => self.info(id).fields.iter().map(|f| f.ty).collect(),
                    _ => t.tuple_elems().unwrap().into_iter().map(|e| e.1).collect(),
                };
                for ft in parts {
                    let (s, a, o) = self.c_layout(ft);
                    size = size.next_multiple_of(a);
                    offsets.extend(o.iter().map(|x| x + size));
                    size += s;
                    align = align.max(a);
                }
                (size.next_multiple_of(align).max(1), align, offsets)
            }
            _ => {
                let n = match t {
                    Type::Bool => 1,
                    Type::Float => 4,
                    Type::Double => 8,
                    _ => t.int_info().map_or(8, |(bits, _)| bits / 8),
                };
                (n, n, vec![0])
            }
        }
    }

    /// The leaves of a C type (a C scalar, pointer or struct of those),
    /// keeping pointer types (which are `Int` among `leaves`).
    fn c_leaves(&self, t: Type) -> Vec<Type> {
        match t {
            Type::Struct(id) => self.info(id).fields.iter().flat_map(|f| self.c_leaves(f.ty)).collect(),
            Type::Tuple(_) => t.tuple_elems().unwrap().into_iter().flat_map(|e| self.c_leaves(e.1)).collect(),
            // An optional pointer is the pointer, 0 for `nil`.
            Type::Optional(_) => vec![t.optional_inner().unwrap()],
            _ => vec![t],
        }
    }

    /// The layout of C memory holding a `t`: each leaf's offset, and
    /// whether it is a typed pointer (stored as C's address).
    fn c_memory(&self, t: Type) -> std::rc::Rc<CMemory> {
        let offsets = self.c_layout(t).2;
        let pointers = self.c_leaves(t).into_iter().map(typed_pointer).collect();
        std::rc::Rc::new(CMemory { offsets, pointers })
    }

    /// The size in bytes of a pointer type's pointee.
    fn pointee_size(&self, pt: Type) -> u32 {
        self.c_layout(pt.pointer_info().expect("pointer type").0).0
    }

    fn leaves_at(&self, t: Type, span: Span) -> Result<Vec<Type>> {
        self.leaves(t).ok_or_else(|| unsupported(span, &format!("values of type '{t}'")))
    }

    fn count(&self, t: Type) -> usize {
        self.shared_leaves(t).map_or(0, |l| l.len())
    }

    /// Where field `idx` of struct `id` starts among its leaves.
    fn field_offset(&self, id: StructId, idx: usize) -> usize {
        self.info(id).fields[..idx].iter().map(|f| self.count(f.ty)).sum()
    }

    fn tuple_offset(&self, t: Type, idx: usize) -> usize {
        t.tuple_elems().unwrap()[..idx].iter().map(|e| self.count(e.1)).sum()
    }

    /// Where the payload of case `idx` of enum `id` starts (after the tag).
    fn case_offset(&self, id: StructId, idx: usize) -> usize {
        1 + self.info(id).cases[..idx].iter().flat_map(|c| c.stored()).map(|p| self.count(p)).sum::<usize>()
    }

    /// The type of `self` in members of `id`.
    fn self_type(&self, id: StructId) -> Type {
        self.info(id).self_type(id)
    }

    /// Whether a function with this signature takes `self` first.
    fn takes_self(sig: &FuncSig) -> bool {
        sig.owner.is_some()
            && matches!(sig.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter | FuncKind::Deinit)
    }

    /// The size of an instance of class `id` in bytes.
    fn object_size(&self, id: StructId) -> i128 {
        CLASS_HEADER as i128 + 8 * self.count(Type::Struct(id)) as i128
    }

    /// The leaves a function takes and returns: `self`, then the
    /// parameters; the result, then `self` again for a `mutating` member,
    /// then each `inout` parameter's final value.
    fn shape(&self, sig: &FuncSig, span: Span) -> Result<(Vec<Type>, Vec<Type>)> {
        let mut params = self.capture_slots(&sig.captures);
        let mut rets = self.leaves_at(sig.ret, span)?;
        if Self::takes_self(sig) {
            let (id, mutating) = sig.owner.unwrap();
            let st = self.leaves_at(self.self_type(id), span)?;
            params.extend(st.iter().copied());
            if mutating {
                rets.extend(st);
            }
        }
        for (t, inout) in sig.params.iter().zip(&sig.inouts) {
            let l = self.leaves_at(*t, span)?;
            params.extend(l.iter().copied());
            if *inout {
                rets.extend(l);
            }
        }
        Ok((params, rets))
    }
}

/// Lowers a whole program. Fails with the first construct outside the
/// subset tinyIR covers so far. `module` is the Swift module name, which
/// appears when nested values are printed.
pub fn lower(checked: &Checked, module: &str) -> Result<Module> {
    lower_with(checked, module, false)
}

/// `lower`, for builds that reuse code from earlier ones if `stable`: types
/// and object kinds then get numbers that other declarations do not change.
pub fn lower_with(checked: &Checked, module: &str, stable: bool) -> Result<Module> {
    let mut cx = Ctx {
        checked,
        module: module.to_string(),
        globals: HashMap::new(),
        defaults: HashMap::new(),
        numbers: Numbers { stable, given: Default::default(), used: Default::default() },
        arrays: Default::default(),
        statics: HashSet::new(),
        uses_strings: Default::default(),
        c_shims: Default::default(),
        sorted: Default::default(),
        printed: Default::default(),
        sorted_by: Default::default(),
        closures: Default::default(),
        thunks: Default::default(),
        boxes: Default::default(),
        dicts: Default::default(),
        eboxes: Default::default(),
        witness_calls: Default::default(),
        leaves: Default::default(),
        c_callbacks: Default::default(),
    };
    let mut m = Module { exports: checked.wasm_exports.clone(), parallel: checked.parallel, ..Module::default() };
    for (g, t) in &checked.globals {
        let leaves =
            cx.leaves(*t).ok_or_else(|| unsupported(Span::default(), &format!("global variables of type '{t}'")))?;
        for (i, lt) in leaves.iter().enumerate() {
            m.globals.push((leaf_name(g, *t, i), *lt));
        }
        cx.globals.insert(g.clone(), *t);
    }
    let ids: HashMap<&str, StructId> =
        checked.structs.iter().enumerate().map(|(i, s)| (s.name.as_str(), StructId(i as u32))).collect();
    let mut funcs: Vec<&FuncDecl> = Vec::new();
    let mut top = Vec::new();
    let mut statics: Vec<&crate::ast::StaticDecl> = Vec::new();
    for item in &checked.program.items {
        match item {
            Item::Func(f) => funcs.push(f),
            Item::Stmt(s) => top.push(s),
            Item::Struct(s) => {
                if let Some(id) = ids.get(s.name.as_str()) {
                    cx.defaults.insert(*id, s.fields.iter().map(|f| f.default.as_ref()).collect());
                }
                statics.extend(&s.statics);
                funcs.extend(&s.methods);
            }
            Item::Enum(e) => {
                statics.extend(&e.statics);
                funcs.extend(&e.methods);
            }
            Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }
    for st in &statics {
        let done = static_done(&st.unique);
        m.globals.push((done.clone(), Type::Bool));
        cx.globals.insert(done, Type::Bool);
        cx.statics.insert(st.unique.clone());
    }
    cx.inherit_defaults();
    // Local functions capture nothing, so they are lowered like top-level
    // ones.
    let mut local = Vec::new();
    for f in &funcs {
        local_funcs(&f.body.stmts, &mut local);
    }
    local_funcs_in(top.iter().copied(), &mut local);
    funcs.extend(local);
    funcs.retain(|f| f.extern_c.is_none());
    let cx = cx;
    for (i, st) in statics.into_iter().enumerate() {
        m.funcs.push(static_init(&cx, st, i)?);
    }
    // Classes with initializers that call others.
    let delegating: HashSet<StructId> =
        (cx.checked.funcs.values()).filter(|s| s.delegates).filter_map(|s| s.owner.map(|(id, _)| id)).collect();
    for f in funcs {
        m.funcs.push(lower_func(&cx, f, false)?);
        if f.kind == FuncKind::Init
            && let Some(Type::Class(id)) = cx.checked.funcs.get(&f.symbol).map(|s| s.ret)
            && (cx.has_subclasses(id) || delegating.contains(&id))
        {
            m.funcs.push(lower_func(&cx, f, true)?);
        }
    }
    let mut b = FnBuilder::new(&cx, "main".into(), vec![], vec![]);
    b.push_scope();
    for s in top {
        b.stmt(s)?;
    }
    b.pop_scope()?;
    b.terminate(Terminator::Return(vec![]));
    m.funcs.push(b.finish());
    m.funcs.extend(closure::functions(&cx)?);
    m.funcs.extend(class::dispatchers(&cx)?);
    m.funcs.extend(existential::functions(&cx)?);
    // Printing an array's elements may print other arrays.
    let mut i = 0;
    while i < cx.printed.borrow().len() {
        let (t, span) = cx.printed.borrow()[i];
        m.funcs.push(array::print_function(&cx, i, t, span)?);
        m.funcs.push(array::describe_function(&cx, i, t, span)?);
        i += 1;
    }
    let exports = std::mem::take(&mut m.exports);
    for e in exports {
        let (f, e) = export_wrapper(&cx, e)?;
        m.funcs.push(f);
        if let Some(t) = e.result.filter(|t| t.array_elem().is_some()) {
            m.globals.push((format!("{EXPORT_ARRAY}{}", e.name), t));
            if t.array_elem() == Some(Type::String) {
                m.globals.push((format!("{EXPORT_BUFFER}{}", e.name), Type::Int));
                m.globals.push((format!("{EXPORT_BUFFER}{}:size", e.name), Type::Int));
            }
        }
        m.exports.push(e);
    }
    let strings = m.exports.iter().any(|e| e.strings);
    let imports = checked.funcs.values().filter_map(|s| s.extern_c.as_deref());
    if strings || imports.into_iter().any(|c| crate::wasm::import_allocates(&format!("c:{c}"))) {
        m.funcs.push(cabi_realloc(&cx));
    }
    if strings {
        m.globals.push((EXPORT_STRING.into(), Type::String));
        m.globals.push((EXPORT_AREA.into(), Type::Int));
    }
    // Last: lowering registers the object kinds these functions cover.
    m.funcs.extend(arc_functions(&cx));
    let shims = cx.c_shims.borrow();
    if !shims.is_empty() {
        m.c_source = "#include <stdint.h>\n#include <stdbool.h>\n\n".to_string();
        let mut done = HashSet::new();
        for t in shims.values().flat_map(|s| s.lines().filter_map(|l| l.strip_prefix("// struct "))) {
            m.c_source.push_str(&cx.c_struct_decl(t.parse().unwrap_or(0), &mut done));
        }
        for s in shims.values() {
            m.c_source.push_str(s);
        }
    }
    drop(shims);
    Ok(m)
}

/// The string an exported function returned last, kept alive until the
/// next call so the host can read it (the canonical ABI's result).
const EXPORT_STRING: &str = "$export_string";
/// The 16 bytes the result's address and length are written to.
const EXPORT_AREA: &str = "$export_area";
/// `$export_array:<name>`: the array that export returned last.
const EXPORT_ARRAY: &str = "$export_array:";
/// `$export_buffer:<name>` (and `...:size`): the addresses and lengths of
/// the strings of the `[String]` that export returned last.
const EXPORT_BUFFER: &str = "$export_buffer:";

/// The size of an element of type `t` in the canonical ABI (which is how
/// arrays store numbers and `Bool`s too).
fn canonical_size(t: Type) -> i128 {
    match t {
        Type::Bool => 1,
        // A string's address and length.
        Type::String => 8,
        Type::Float => 4,
        Type::Double => 8,
        _ => t.int_info().map_or(8, |(bits, _)| bits.max(8) as i128 / 8),
    }
}

/// `$export:<name>`: an `@_expose(wasm)` function as the host calls it.
/// A `String` parameter arrives as the address and length of UTF-8 bytes
/// the host wrote to memory it got from `cabi_realloc` (freed here); a
/// `String` result is returned as the address of its bytes' address and
/// length (`i32`s), as in the component model's canonical ABI.
/// The type of the value that carries an enum's payloads across a Wasm
/// export, if its cases have any: the canonical ABI's join of their flat
/// types (`i32` as `UInt32`, `i64` as `Int`).
fn variant_slot(cx: &Ctx, id: StructId) -> Option<Type> {
    let flat = |t: Type| match t {
        Type::Float | Type::Double => t,
        _ if t.int_info().is_some_and(|(bits, _)| bits == 64) => Type::Int,
        _ => Type::UInt32,
    };
    cx.info(id).cases.iter().flat_map(|c| c.stored()).map(flat).reduce(|a, b| match (a, b) {
        _ if a == b => a,
        (Type::UInt32, Type::Float) | (Type::Float, Type::UInt32) => Type::UInt32,
        _ => Type::Int,
    })
}

/// A payload of type `t` from the value `s` (of type `slot`, see
/// `variant_slot`) that carries it.
fn from_slot(b: &mut FnBuilder, s: Value, slot: Type, t: Type) -> Value {
    match t {
        _ if t == slot => s,
        Type::Bool => {
            let x = b.emit(Type::Int, Op::Truncate(s));
            let zero = b.int(0);
            b.emit(Type::Bool, Op::Binary(BinOp::Ne, x, zero))
        }
        Type::Float => {
            let bits = b.emit(Type::UInt32, Op::Truncate(s));
            b.emit(Type::Float, Op::Bitcast(bits))
        }
        Type::Double => b.emit(Type::Double, Op::Bitcast(s)),
        _ => b.emit(t, Op::Truncate(s)),
    }
}

fn export_wrapper<'a>(cx: &'a Ctx<'a>, e: Export) -> Result<(Function, Export)> {
    let sig = &cx.checked.funcs[&e.func];
    let span = Span::new(0, 0);
    let (params, rets) = cx.shape(sig, span)?;
    // Strings and arrays travel as an address and a length.
    let in_memory = |t: &Type| *t == Type::String || t.array_elem().is_some();
    // A struct of more than one field is returned in memory, through the
    // address of its fields (a record, as the canonical ABI lays it out).
    let record = matches!(e.result, Some(Type::Struct(_))) && rets.len() > 1;
    let strings = params.iter().chain(&rets).any(in_memory) || record;
    // Enums travel as their case's index, an `i32`, and their payload, in
    // a value of a type that holds any case's (a variant, as the canonical
    // ABI flattens it): the enum starting at each leaf, if one does.
    let mut tags = Vec::new();
    for t in &sig.params {
        match t {
            Type::Enum(id) => {
                tags.push(Some(*id));
                tags.extend(std::iter::repeat_n(None, cx.count(*t) - 1));
            }
            _ => tags.extend(std::iter::repeat_n(None, cx.count(*t))),
        }
    }
    let enum_result = matches!(e.result, Some(Type::Enum(_)));
    let variant_result = matches!(e.result, Some(Type::Enum(id)) if variant_slot(cx, id).is_some());
    let mut host_params: Vec<Type> = Vec::new();
    let mut i = 0;
    while i < params.len() {
        if let Some(id) = tags[i] {
            host_params.push(Type::UInt32);
            host_params.extend(variant_slot(cx, id));
            i += cx.count(Type::Enum(id));
            continue;
        }
        if in_memory(&params[i]) {
            host_params.extend([Type::UInt32; 2]);
        } else {
            host_params.push(params[i]);
        }
        i += 1;
    }
    let strings = strings || variant_result;
    let host_rets: Vec<Type> = if record || enum_result {
        vec![Type::UInt32]
    } else {
        rets.iter().map(|t| if in_memory(t) { Type::UInt32 } else { *t }).collect()
    };
    let name = format!("$export:{}", e.name);
    let mut b = FnBuilder::new(cx, name.clone(), host_params.clone(), host_rets);
    let ins: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
    let mut args = Vec::new();
    let mut made = Vec::new();
    let mut k = 0;
    let mut skip = 0;
    for (t, tag) in params.iter().zip(&tags) {
        if skip > 0 {
            skip -= 1;
            continue;
        }
        if let Some(id) = tag {
            let v = b.emit(Type::Int, Op::Convert(ins[k]));
            k += 1;
            let info = cx.info(*id);
            let n = b.int(info.cases.len() as i128);
            let ok = b.emit(Type::Bool, Op::Binary(BinOp::Lt, v, n));
            b.emit_void(Op::Check(ok, "Fatal error: not a case of the enum".into()));
            args.push(v);
            skip = cx.count(Type::Enum(*id)) - 1;
            // Each case's payload, read from the shared value.
            if let Some(slot) = variant_slot(cx, *id) {
                let s = ins[k];
                k += 1;
                for c in &info.cases {
                    for p in c.stored() {
                        args.push(from_slot(&mut b, s, slot, p));
                    }
                }
            }
        } else if *t == Type::String {
            let ptr = b.emit(Type::Int, Op::Convert(ins[k]));
            let len = b.emit(Type::Int, Op::Convert(ins[k + 1]));
            k += 2;
            let zero = b.int(0);
            let s = b.emit_call("rt:_tsStrAppendBytes", vec![zero, ptr, len], &[Type::String])[0];
            // An empty string may come with any address and no memory.
            let has = b.emit(Type::Bool, Op::Binary(BinOp::Gt, len, zero));
            let (free, done) = (b.new_block(), b.new_block());
            b.branch(has, free, done);
            b.enter(free);
            free_host(&mut b, ptr);
            b.jump_with(done, vec![]);
            b.enter(done);
            args.push(s);
            made.push(s);
        } else if let Some(elem) = t.array_elem() {
            // Elements as the canonical ABI lays them out, copied into a
            // new array; the host's buffer is freed.
            let ptr = b.emit(Type::Int, Op::Convert(ins[k]));
            let len = b.emit(Type::Int, Op::Convert(ins[k + 1]));
            k += 2;
            let arr = b.new_array(*t, len);
            let size = b.int(canonical_size(elem));
            b.for_index(len, |b, i| {
                let off = b.emit(Type::Int, Op::Binary(BinOp::WMul, i, size));
                let at = b.emit(Type::Int, Op::Binary(BinOp::WAdd, ptr, off));
                let v = if elem == Type::String {
                    // Each string's bytes, in a buffer of their own.
                    let sp = b.emit(Type::UInt32, Op::Load(at, 0));
                    let sp = b.emit(Type::Int, Op::Convert(sp));
                    let sn = b.emit(Type::UInt32, Op::Load(at, 4));
                    let sn = b.emit(Type::Int, Op::Convert(sn));
                    let zero = b.int(0);
                    let s = b.emit_call("rt:_tsStrAppendBytes", vec![zero, sp, sn], &[Type::String])[0];
                    let has = b.emit(Type::Bool, Op::Binary(BinOp::Gt, sn, zero));
                    let (free, done) = (b.new_block(), b.new_block());
                    b.branch(has, free, done);
                    b.enter(free);
                    free_host(b, sp);
                    b.jump_with(done, vec![]);
                    b.enter(done);
                    s
                } else {
                    b.emit(elem, Op::Load(at, 0))
                };
                b.store_element(arr, i, elem, &[v]);
                Ok(())
            })
            .expect("copying cannot fail");
            let zero = b.int(0);
            let has = b.emit(Type::Bool, Op::Binary(BinOp::Gt, len, zero));
            let (free, done) = (b.new_block(), b.new_block());
            b.branch(has, free, done);
            b.enter(free);
            free_host(&mut b, ptr);
            b.jump_with(done, vec![]);
            b.enter(done);
            args.push(arr);
            made.push(arr);
        } else {
            args.push(ins[k]);
            k += 1;
        }
    }
    let rs = b.emit_call(&e.func, args, &rets);
    b.release(&made);
    if variant_result {
        // The case's index in a byte, then its payload.
        let Some(Type::Enum(id)) = e.result else { unreachable!() };
        let area = export_area(&mut b);
        let tag = b.emit(Type::UInt8, Op::Truncate(rs[0]));
        b.emit_void(Op::Store(area, tag, 0));
        let cases = &cx.info(id).cases;
        let at = cases.iter().flat_map(|c| c.stored()).map(|p| canonical_size(p) as u32).max().unwrap_or(1);
        let mut leaf = 1;
        for (i, c) in cases.iter().enumerate() {
            for _ in c.stored() {
                let n = b.int(i as i128);
                let is = b.emit(Type::Bool, Op::Binary(BinOp::Eq, rs[0], n));
                let (store, done) = (b.new_block(), b.new_block());
                b.branch(is, store, done);
                b.enter(store);
                b.emit_void(Op::Store(area, rs[leaf], at));
                b.jump_with(done, vec![]);
                b.enter(done);
                leaf += 1;
            }
        }
        let out = vec![b.emit(Type::UInt32, Op::Truncate(area))];
        b.terminate(Terminator::Return(out));
        let mut f = b.finish();
        f.name = name.clone();
        return Ok((f, Export { func: name, strings, ..e }));
    }
    if enum_result {
        let out = vec![b.emit(Type::UInt32, Op::Truncate(rs[0]))];
        b.terminate(Terminator::Return(out));
        let mut f = b.finish();
        f.name = name.clone();
        return Ok((f, Export { func: name, strings, ..e }));
    }
    if record {
        let area = export_area(&mut b);
        let mut off: u32 = 0;
        for (r, t) in rs.iter().zip(&rets) {
            let size = canonical_size(*t) as u32;
            off = off.next_multiple_of(size);
            b.emit_void(Op::Store(area, *r, off));
            off += size;
        }
        let out = vec![b.emit(Type::UInt32, Op::Truncate(area))];
        b.terminate(Terminator::Return(out));
        let mut f = b.finish();
        f.name = name.clone();
        return Ok((f, Export { func: name, strings, ..e }));
    }
    let mut out = Vec::new();
    for (r, t) in rs.into_iter().zip(&rets) {
        if !in_memory(t) {
            out.push(r);
            continue;
        }
        let keep = if *t == Type::String { EXPORT_STRING.to_string() } else { format!("{EXPORT_ARRAY}{}", e.name) };
        let old = b.emit(*t, Op::LoadGlobal(keep.clone()));
        b.release(&[old]);
        b.emit_void(Op::StoreGlobal(keep, r));
        let area = export_area(&mut b);
        let zero = b.int(0);
        // The bytes (or elements) start 32 bytes into a string (array)
        // object; the empty string (array) is null: address 0, length 0.
        let n =
            if *t == Type::String { b.emit_call("rt:_tsStrCount", vec![r], &[Type::Int])[0] } else { b.array_count(r) };
        let is_null = b.emit(Type::Bool, Op::Binary(BinOp::Eq, r, zero));
        let thirty_two = b.int(array::ITEMS as i128);
        let data = b.emit(Type::Int, Op::Binary(BinOp::WAdd, r, thirty_two));
        let mut data = b.select(is_null, zero, data, Type::Int);
        if t.array_elem() == Some(Type::String) {
            data = string_list(&mut b, &e.name, r, n);
        }
        // Little-endian: the length's store overwrites the address's high
        // half, which is zero.
        b.emit_void(Op::Store(area, data, 0));
        b.emit_void(Op::Store(area, n, 4));
        out.push(b.emit(Type::UInt32, Op::Truncate(area)));
    }
    b.terminate(Terminator::Return(out));
    let mut f = b.finish();
    f.name = name.clone();
    Ok((f, Export { func: name, strings, ..e }))
}

/// The address of the area results are returned in, allocated by the
/// first call: 256 bytes, enough for 16 fields of 8 bytes, aligned.
fn export_area(b: &mut FnBuilder<'_>) -> Value {
    let area = b.emit(Type::Int, Op::LoadGlobal(EXPORT_AREA.into()));
    let zero = b.int(0);
    let none = b.emit(Type::Bool, Op::Binary(BinOp::Eq, area, zero));
    let (alloc, have) = (b.new_block(), b.new_block());
    b.branch(none, alloc, have);
    b.enter(alloc);
    let size = b.int(256);
    let a = b.emit_call("rt:_tsAlloc", vec![size], &[Type::Int])[0];
    b.emit_void(Op::StoreGlobal(EXPORT_AREA.into(), a));
    b.jump_with(have, vec![]);
    b.enter(have);
    b.emit(Type::Int, Op::LoadGlobal(EXPORT_AREA.into()))
}

/// The canonical ABI's `list<string>` for the strings of `[String]` `r`
/// (`n` of them): a buffer of each string's address and length, which
/// replaces (and frees) the export's previous one. Returns its address.
fn string_list(b: &mut FnBuilder<'_>, export: &str, r: Value, n: Value) -> Value {
    let buf = format!("{EXPORT_BUFFER}{export}");
    let size = format!("{buf}:size");
    let zero = b.int(0);
    let old = b.emit(Type::Int, Op::LoadGlobal(buf.clone()));
    let had = b.emit(Type::Bool, Op::Binary(BinOp::Ne, old, zero));
    let (free, done) = (b.new_block(), b.new_block());
    b.branch(had, free, done);
    b.enter(free);
    let old_size = b.emit(Type::Int, Op::LoadGlobal(size.clone()));
    b.emit_call("rt:_tsFree", vec![old, old_size], &[]);
    b.jump_with(done, vec![]);
    b.enter(done);
    // 8 bytes a string, and 4 more: each length is stored as 8 bytes.
    let eight = b.int(8);
    let four = b.int(4);
    let bytes = b.emit(Type::Int, Op::Binary(BinOp::WMul, n, eight));
    let bytes = b.emit(Type::Int, Op::Binary(BinOp::WAdd, bytes, four));
    let p = b.emit_call("rt:_tsAlloc", vec![bytes], &[Type::Int])[0];
    b.emit_void(Op::StoreGlobal(buf, p));
    b.emit_void(Op::StoreGlobal(size, bytes));
    b.for_index(n, |b, i| {
        let s = b.load_element(r, i, Type::String)[0];
        let count = b.emit_call("rt:_tsStrCount", vec![s], &[Type::Int])[0];
        let zero = b.int(0);
        let is_null = b.emit(Type::Bool, Op::Binary(BinOp::Eq, s, zero));
        let thirty_two = b.int(32);
        let data = b.emit(Type::Int, Op::Binary(BinOp::WAdd, s, thirty_two));
        let data = b.select(is_null, zero, data, Type::Int);
        let eight = b.int(8);
        let off = b.emit(Type::Int, Op::Binary(BinOp::WMul, i, eight));
        let at = b.emit(Type::Int, Op::Binary(BinOp::WAdd, p, off));
        // Little-endian: the length's store overwrites the address's high
        // half, which is zero.
        b.emit_void(Op::Store(at, data, 0));
        b.emit_void(Op::Store(at, count, 4));
        Ok(())
    })
    .expect("copying cannot fail");
    p
}

/// `cabi_realloc(old, old_size, align, size)`: memory for the host to write
/// an exported function's string arguments to, or an imported function's
/// result. It is laid out like `UnsafeMutablePointer.allocate`'s (after
/// its size), so Swift code can `deallocate()` it.
fn cabi_realloc<'a>(cx: &'a Ctx<'a>) -> Function {
    let mut b = FnBuilder::new(cx, "$cabi_realloc".into(), vec![Type::Int; 4], vec![Type::Int]);
    let align = b.f.blocks[0].params[2].0;
    let size = b.f.blocks[0].params[3].0;
    // Nothing to allocate (an empty list): any aligned address will do.
    let zero = b.int(0);
    let empty = b.emit(Type::Bool, Op::Binary(BinOp::Eq, size, zero));
    let (none, some) = (b.new_block(), b.new_block());
    b.branch(empty, none, some);
    b.enter(none);
    b.terminate(Terminator::Return(vec![align]));
    b.enter(some);
    let eight = b.int(8);
    let total = b.emit(Type::Int, Op::Binary(BinOp::Add, size, eight));
    let base = b.emit_call(ALLOC, vec![total], &[Type::Int])[0];
    b.emit_void(Op::Store(base, total, 0));
    let p = b.emit(Type::Int, Op::Binary(BinOp::WAdd, base, eight));
    b.terminate(Terminator::Return(vec![p]));
    b.finish()
}

/// Frees memory from `cabi_realloc`.
fn free_host(b: &mut FnBuilder, p: Value) {
    let eight = b.int(8);
    let base = b.emit(Type::Int, Op::Binary(BinOp::WSub, p, eight));
    let total = b.emit(Type::Int, Op::Load(base, 0));
    b.emit_call(FREE, vec![base, total], &[]);
}

/// Collects the functions declared in `stmts`, including nested ones.
fn local_funcs<'a>(stmts: &'a [Stmt], out: &mut Vec<&'a FuncDecl>) {
    local_funcs_in(stmts.iter(), out);
}

fn local_funcs_in<'a>(stmts: impl Iterator<Item = &'a Stmt>, out: &mut Vec<&'a FuncDecl>) {
    for s in stmts {
        match &s.kind {
            StmtKind::LocalFunc(f) => {
                out.push(f);
                local_funcs(&f.body.stmts, out);
            }
            StmtKind::If { then, els, .. } => {
                local_funcs(&then.stmts, out);
                if let Some(e) = els {
                    local_funcs(&e.stmts, out);
                }
            }
            StmtKind::Guard { els: b, .. }
            | StmtKind::While { body: b, .. }
            | StmtKind::RepeatWhile { body: b, .. }
            | StmtKind::ForRange { body: b, .. }
            | StmtKind::ForEach { body: b, .. }
            | StmtKind::Block(b)
            | StmtKind::Defer(b) => local_funcs(&b.stmts, out),
            StmtKind::DoCatch { body, catches, .. } => {
                local_funcs(&body.stmts, out);
                for c in catches {
                    local_funcs(&c.body.stmts, out);
                }
            }
            StmtKind::Switch { cases, .. } => {
                for c in cases {
                    local_funcs(&c.body.stmts, out);
                }
            }
            StmtKind::Labeled { body, .. } => local_funcs_in(std::iter::once(&**body), out),
            _ => {}
        }
    }
}

/// The flag global saying whether static property `unique` is set.
fn static_done(unique: &str) -> String {
    format!("{unique}$done")
}

fn static_init_name(unique: &str) -> String {
    format!("$init:{unique}")
}

/// The function that initializes a static stored property on first use,
/// as Swift does.
fn static_init<'a>(cx: &'a Ctx<'a>, st: &'a crate::ast::StaticDecl, index: usize) -> Result<Function> {
    let mut b = FnBuilder::new(cx, static_init_name(&st.unique), vec![], vec![]);
    let done = static_done(&st.unique);
    let parallel = cx.checked.parallel;
    let index = b.int(index as i128);
    let (ret, go) = (b.new_block(), b.new_block());
    if parallel {
        let first = b.emit_call("c:ts_par_once", vec![index], &[Type::Int])[0];
        let zero = b.int(0);
        let set = b.emit(Type::Bool, Op::Binary(BinOp::Eq, first, zero));
        b.branch(set, ret, go);
    } else {
        let set = b.emit(Type::Bool, Op::LoadGlobal(done.clone()));
        b.branch(set, ret, go);
    }
    b.enter(ret);
    b.terminate(Terminator::Return(vec![]));
    b.enter(go);
    if !parallel {
        let t = b.boolean(true);
        b.emit_void(Op::StoreGlobal(done, t));
    }
    b.push_scope();
    let v = b.expr(&st.init)?;
    for (i, v) in v.into_iter().enumerate() {
        b.emit_void(Op::StoreGlobal(leaf_name(&st.unique, st.resolved, i), v));
    }
    b.pop_scope()?;
    if parallel {
        b.emit_call("c:ts_par_once_done", vec![index], &[]);
    }
    b.terminate(Terminator::Return(vec![]));
    Ok(b.finish())
}

/// The reference counting functions, `$retain(object)` and
/// `$release(object)`, which destroys an object when its last reference
/// goes away: it runs the class's `deinit`, releases the references among
/// its stored properties and frees its memory.
fn arc_functions<'a>(cx: &'a Ctx<'a>) -> Vec<Function> {
    let classes: Vec<StructId> =
        (0..cx.checked.structs.len() as u32).map(StructId).filter(|id| cx.info(*id).is_class).collect();
    let arrays = array::kinds(cx);
    let strings = cx.uses_strings.get();
    let mut closure_kinds = closure::kinds(cx);
    closure_kinds.extend(dict::kinds(cx));
    if cx.uses_weak() {
        closure_kinds.push(class::WBOX_KIND);
    }
    closure_kinds.extend(cx.ebox_kinds());
    // Even a program without objects may release a function value's empty
    // context, so these always exist; unused ones are removed later.
    let mut kinds: Vec<u32> = classes.iter().map(|c| cx.type_number(*c)).chain(arrays).collect();
    if strings {
        kinds.push(super::rt::STRING_KIND);
    }
    kinds.extend(&closure_kinds);
    let mut out = Vec::new();

    let mut b = FnBuilder::new(cx, RETAIN.into(), vec![Type::Int], vec![]);
    let p = b.f.blocks[0].params[0].0;
    b.if_nonnull(p);
    let rc = b.emit(Type::Int, Op::Load(p, 0));
    let one = b.int(1);
    if cx.checked.parallel {
        b.return_if_uncounted(rc);
        b.emit(Type::Int, Op::AtomicAdd(p, one));
    } else {
        let n = b.emit(Type::Int, Op::Binary(BinOp::WAdd, rc, one));
        b.emit_void(Op::Store(p, n, 0));
    }
    b.terminate(Terminator::Return(vec![]));
    out.push(b.finish());

    for name in [RELEASE, RELEASE_AT] {
        let params = if name == RELEASE { vec![Type::Int] } else { vec![Type::Int, Type::Int] };
        let mut b = FnBuilder::new(cx, name.into(), params, vec![]);
        let p = b.f.blocks[0].params[0].0;
        let depth = b.f.blocks[0].params.get(1).map(|d| d.0);
        b.if_nonnull(p);
        let rc = b.load_count(p);
        let one = b.int(1);
        let (dec, destroy) = (b.new_block(), b.new_block());
        if cx.checked.parallel && cx.uses_weak() {
            // A weak reference may be turned into a strong one at any time, so
            // even the last reference is given up atomically (`weak_read`).
            b.jump(dec);
        } else {
            // The last reference: no other thread has the object.
            let last = b.emit(Type::Bool, Op::Binary(BinOp::Eq, rc, one));
            b.branch(last, destroy, dec);
        }
        b.enter(dec);
        if cx.checked.parallel {
            b.return_if_uncounted(rc);
            let minus = b.int(-1);
            let before = b.emit(Type::Int, Op::AtomicAdd(p, minus));
            let last = b.emit(Type::Bool, Op::Binary(BinOp::Eq, before, one));
            let keep = b.new_block();
            b.branch(last, destroy, keep);
            b.enter(keep);
        } else {
            let n = b.emit(Type::Int, Op::Binary(BinOp::WSub, rc, one));
            b.emit_void(Op::Store(p, n, 0));
        }
        b.terminate(Terminator::Return(vec![]));
        b.enter(destroy);
        let dying = b.int(DYING);
        b.emit_void(Op::Store(p, dying, 0));
        match depth {
            Some(depth) => {
                b.emit_call(DESTROY, vec![p, depth], &[]);
            }
            None => {
                let zero = b.int(0);
                b.emit_call(DESTROY, vec![p, zero], &[]);
                let waiting = b.emit_call("rt:_tsAnyWaiting", vec![], &[Type::Bool])[0];
                let (some, none) = (b.new_block(), b.new_block());
                b.branch(waiting, some, none);
                b.enter(some);
                b.emit_call(DESTROY_WAITING, vec![], &[]);
                b.jump(none);
                b.enter(none);
            }
        }
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }

    let mut b = FnBuilder::new(cx, DESTROY.into(), vec![Type::Int, Type::Int], vec![]);
    let (p, depth) = (b.f.blocks[0].params[0].0, b.f.blocks[0].params[1].0);
    let limit = b.int(MAX_DEPTH);
    let deep = b.emit(Type::Bool, Op::Binary(BinOp::Ge, depth, limit));
    let (wait, go) = (b.new_block(), b.new_block());
    b.branch(deep, wait, go);
    b.enter(wait);
    b.emit_call("rt:_tsWait", vec![p], &[]);
    b.terminate(Terminator::Return(vec![]));
    b.enter(go);
    let one = b.int(1);
    let below = b.emit(Type::Int, Op::Binary(BinOp::WAdd, depth, one));
    let class = b.emit(Type::Int, Op::Load(p, 8));
    for kind in &kinds {
        let k = b.int(*kind as i128);
        let is = b.emit(Type::Bool, Op::Binary(BinOp::Eq, class, k));
        let (yes, no) = (b.new_block(), b.new_block());
        b.branch(is, yes, no);
        b.enter(yes);
        b.emit_call(&destroy_name(*kind), vec![p, below], &[]);
        b.terminate(Terminator::Return(vec![]));
        b.enter(no);
    }
    b.terminate(Terminator::Unreachable);
    out.push(b.finish());

    // The objects that had to wait, once the outermost one is destroyed.
    let mut b = FnBuilder::new(cx, DESTROY_WAITING.into(), vec![], vec![]);
    let zero = b.int(0);
    let again = b.new_block();
    b.jump(again);
    b.switch_to(again);
    let next = b.emit_call("rt:_tsNextWaiting", vec![], &[Type::Int])[0];
    b.if_nonnull(next);
    b.emit_call(DESTROY, vec![next, zero], &[]);
    b.jump(again);
    b.seal(again);
    out.push(b.finish());

    for id in classes {
        let t = Type::Class(id);
        let mut b = FnBuilder::destructor(cx, cx.type_number(id), t);
        let p = b.f.blocks[0].params[0].0;
        if cx.uses_weak() {
            b.clear_weak(p);
        }
        // Deinitializers run from the class up to the root class.
        let deinits = cx.checked.deinits(id);
        if !deinits.is_empty() {
            let ending = b.int(ENDING);
            b.emit_void(Op::Store(p, ending, 0));
            for d in deinits {
                b.emit_call(&d.symbol, vec![p], &[]);
            }
            // The weak ones that they made: nobody can use one after this.
            if cx.uses_weak() {
                b.clear_weak(p);
            }
            // A reference that is left would be to freed memory.
            let count = b.emit(Type::Int, Op::Load(p, 0));
            let same = b.emit(Type::Bool, Op::Binary(BinOp::Eq, count, ending));
            let (fine, left) = (b.new_block(), b.new_block());
            b.branch(same, fine, left);
            b.enter(left);
            b.terminate(Terminator::Trap(format!("Fatal error: {}", escaped_deinit(&cx.info(id).name))));
            b.enter(fine);
            let dying = b.int(DYING);
            b.emit_void(Op::Store(p, dying, 0));
        }
        // Unowned references are not counted; a weak one holds a box.
        let mut i = 0;
        for f in &cx.info(id).fields {
            let leaves = cx.leaves(f.ty).unwrap_or_default();
            for lt in &leaves {
                if is_ref(*lt) && f.ownership != Ownership::Unowned {
                    let v = b.emit(*lt, Op::Load(p, CLASS_HEADER + 8 * i as u32));
                    b.release(&[v]);
                }
                i += 1;
            }
        }
        let size = b.int(cx.object_size(id));
        b.emit_call(FREE, vec![p, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    out.extend(array::functions(cx));
    out.extend(closure::destructors(cx));
    out.extend(dict::functions(cx));
    out.extend(class::weak_box_destructor(cx));
    if strings {
        // A string's buffer: the header, then `capacity` bytes.
        let mut b = FnBuilder::destructor(cx, super::rt::STRING_KIND, Type::Int);
        let p = b.f.blocks[0].params[0].0;
        let cap = b.emit(Type::Int, Op::Load(p, 24));
        let header = b.int(32);
        let size = b.emit(Type::Int, Op::Binary(BinOp::WAdd, cap, header));
        b.emit_call(FREE, vec![p, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    out
}

const RETAIN: &str = "$retain";
const RELEASE: &str = "$release";
/// `$releaseAt(object, depth)`: a release by an object that is being
/// destroyed. Destroying an object may release others, and so on, so at
/// `MAX_DEPTH` they wait until the outermost one is destroyed: a long list
/// must not need a stack as deep as it is long.
const RELEASE_AT: &str = "$releaseAt";
const MAX_DEPTH: i128 = 500;
/// `$destroy(object, depth)` calls the destructor for the object's kind.
const DESTROY: &str = "$destroy";
const DESTROY_WAITING: &str = "$destroyWaiting";
/// The runtime library's allocator (see `rt`).
const ALLOC: &str = "rt:_tsAlloc";

/// The receiver type of a method call.
fn e_recv_ty(callee: &Callee) -> Type {
    match callee {
        Callee::Method(r, ..) => r.ty,
        _ => unreachable!(),
    }
}
const FREE: &str = "rt:_tsFree";
/// ... and what makes a block larger where it is, if it can.
const EXTEND: &str = "rt:_tsExtend";

/// The function that destroys objects of this kind (a class id, or an
/// array kind).
fn destroy_name(kind: u32) -> String {
    format!("$destroy{kind}")
}

/// The name of leaf `i` of variable `name` (just the name for scalars).
fn leaf_name(name: &str, t: Type, i: usize) -> String {
    if scalar(t) { name.to_string() } else { format!("{name}#{i}") }
}

/// Lowers a function. `body_only`, for a class initializer: the variant
/// that `super.init` calls, which runs the body on an existing object.
fn lower_func<'a>(cx: &'a Ctx<'a>, f: &'a FuncDecl, body_only: bool) -> Result<Function> {
    let sig = &cx.checked.funcs[&f.symbol];
    let (mut params, mut rets) = cx.shape(sig, f.name_span)?;
    let mut name = f.symbol.clone();
    if body_only {
        params.insert(0, sig.ret);
        rets.clear();
        name = class::init_body_name(&f.symbol);
    }
    let mut b = FnBuilder::new(cx, name, params, rets);
    if sig.throws.is_some() {
        // An initializer's result is `self`, which the epilogue adds.
        let ret = if f.kind == FuncKind::Init { Type::Void } else { sig.ret };
        b.throws = Some(cx.leaves_at(ret, f.name_span)?);
    }
    let mut next = 0;
    let mut take = |b: &mut FnBuilder, name: &str, t: Type, handed_over: bool| {
        let n = cx.count(t);
        let mut vals: Vec<Value> = b.f.blocks[0].params[next..next + n].iter().map(|p| p.0).collect();
        next += n;
        if handed_over {
            vals = b.hand_over(vals);
        }
        b.declare_ty(name, t);
        if b.is_boxed(name) {
            b.new_box(name, t);
        }
        b.write_var(name, vals);
    };
    // The variables of enclosing functions, or their boxes.
    for cap in &sig.captures {
        if cap.boxed {
            take(&mut b, &closure::box_var(&cap.name), Type::Object, false);
            b.declare_ty(&cap.name, cap.ty);
        } else {
            take(&mut b, &cap.name, cap.ty, false);
        }
    }
    if body_only {
        take(&mut b, "self", sig.ret, false);
    } else if Ctx::takes_self(sig) {
        let (id, mutating) = sig.owner.unwrap();
        let st = cx.self_type(id);
        take(&mut b, "self", st, mutating || sig.consuming_self);
        if mutating {
            b.self_out = true;
        }
    }
    for (i, (p, t)) in f.params.iter().zip(&sig.params).enumerate() {
        let owned = sig.owned.get(i).copied().unwrap_or(false);
        take(&mut b, &p.name, *t, p.inout || owned);
        // A `consuming` parameter of a copyable type is a copy, as the
        // caller keeps its value.
        if !owned && p.convention == ParamConvention::Consuming {
            let v = b.read_var(&p.name);
            b.retain(&v);
        }
        if p.inout {
            b.inouts.push(p.name.clone());
        }
    }
    if f.kind == FuncKind::Init && !body_only {
        // `self` starts out with the stored property defaults (a new
        // object holding them, for a class).
        let (id, _) = sig.owner.expect("an initializer is a member");
        let st = sig.ret;
        b.declare_ty("self", st);
        let mut vals = Vec::new();
        if let Type::Struct(_) | Type::Class(_) = st {
            let fields = &cx.info(id).fields;
            let mut defaults = cx.defaults.get(&id).cloned().unwrap_or_default();
            if sig.delegates {
                defaults.clear();
            }
            for d in &mut defaults {
                *d = d.filter(|d| !f.takes_default(d));
            }
            // `super.init` sets the inherited ones.
            let inherited = if cx.info(id).superclass.is_some() { cx.info(id).own_start } else { 0 };
            for (i, fi) in fields.iter().enumerate() {
                match defaults.get(i).copied().flatten().filter(|_| i >= inherited) {
                    Some(d) => vals.extend(b.expr(d)?),
                    None => {
                        let l = cx.leaves_at(fi.ty, f.name_span)?;
                        vals.extend(b.zeros(&l));
                    }
                }
            }
        } else {
            let l = cx.leaves_at(st, f.name_span)?;
            vals = b.zeros(&l);
        }
        if let Type::Class(_) = st {
            vals = vec![b.new_object(id, vals)];
            b.class_init = true;
        }
        b.write_var("self", vals);
        b.is_init = true;
    }
    if body_only
        && !sig.delegates
        && let Type::Class(id) = sig.ret
    {
        b.own_defaults(id)?;
    }
    b.push_scope();
    // Parameters the callee owns are released when it returns.
    for (p, &o) in f.params.iter().zip(&sig.owned) {
        if o || p.convention == ParamConvention::Consuming {
            b.own(&p.name);
        }
    }
    if sig.consuming_self {
        b.own("self");
    }
    // An error may be on its way while an object ends.
    let around = (f.kind == FuncKind::Deinit).then(|| b.put_error_aside());
    b.stmts(&f.body.stmts)?;
    b.pop_scope()?;
    if sig.ret == Type::Void || b.is_init || body_only {
        let vals = b.epilogue(vec![]);
        b.terminate(Terminator::Return(vals));
    } else {
        b.terminate(Terminator::Unreachable);
    }
    if let Some(error) = around {
        for i in 0..b.f.blocks.len() {
            if matches!(b.f.blocks[i].term, Terminator::Return(_)) {
                b.cur = BlockId(i as u32);
                b.restore_error(error);
            }
        }
    }
    Ok(b.finish())
}

struct LoopCtx {
    label: Option<String>,
    brk: BlockId,
    /// `None` for a labeled statement that is not a loop, and for `switch`.
    cont: Option<BlockId>,
    /// Whether an unlabeled `break` ends this statement (loops and `switch`).
    breakable: bool,
    /// How many defer scopes were open when the statement started.
    depth: usize,
}

/// A place that can be assigned: a range of leaves of a variable or of a
/// class instance's stored properties.
#[derive(Clone)]
struct Place {
    root: Root,
    offset: usize,
    /// The types of the leaves.
    tys: Vec<Type>,
}

#[derive(Clone)]
enum Root {
    Var(String),
    /// Memory: leaf `i` is at `addr + header + 8 * i`, or at
    /// `addr + offsets[i]` for a pointee laid out as in C. `keep` is an
    /// object kept alive (+1) until `end_place`.
    Mem {
        addr: Value,
        header: u32,
        keep: Option<Value>,
        offsets: Option<std::rc::Rc<CMemory>>,
        /// A `let` stored property of the object at `addr`, read outside
        /// initializers: its value lives as long as the object.
        frozen: bool,
        /// Of an item, where to find it again.
        within: Option<std::rc::Rc<Within>>,
    },
}

/// The array or dictionary that an item is in, which other tasks may replace
/// during an `async` call.
enum Within {
    Array {
        base: Place,
        index: Value,
        elem: Type,
    },
    /// Its key is kept alive (+1) until `end_place`.
    Dict {
        base: Place,
        t: Type,
        key: Vec<Value>,
        span: Span,
    },
}

/// Memory laid out as in C.
struct CMemory {
    offsets: Vec<u32>,
    pointers: Vec<bool>,
}

impl Root {
    fn obj(obj: Value) -> Root {
        Root::Mem { addr: obj, header: CLASS_HEADER, keep: Some(obj), offsets: None, frozen: false, within: None }
    }

    /// The byte offset of leaf `i` from the address.
    fn leaf_offset(header: u32, offsets: &Option<std::rc::Rc<CMemory>>, i: usize) -> u32 {
        match offsets {
            Some(o) => o.offsets[i],
            None => header + 8 * i as u32,
        }
    }
}

impl Place {
    fn len(&self) -> usize {
        self.tys.len()
    }
}

/// A call's argument leaves, with the storage of the receiver of a
/// `mutating` method and of `inout` arguments (written back after the
/// call), and the owned arguments to release after it.
#[derive(Default)]
struct CallArgs {
    vals: Vec<Value>,
    recv: Option<Place>,
    places: Vec<Place>,
    temps: Vec<Value>,
}

/// Text to print, then a value (already evaluated) to print.
type PrintPart<'a> = (Option<String>, Option<(&'a Expr, Vec<Value>)>);

type Defers<'a> = Vec<Vec<&'a crate::ast::Block>>;

struct FnBuilder<'a> {
    cx: &'a Ctx<'a>,
    f: Function,
    cur: BlockId,
    /// In a destructor, the depth it runs at (`RELEASE_AT`).
    dying: Option<Value>,
    /// Whether the current block already has its terminator.
    done: bool,
    preds: Vec<Vec<BlockId>>,
    sealed: Vec<bool>,
    /// Each leaf's current value per block, by leaf id (see `leaf_id`).
    defs: FastMap<(u32, BlockId), Value>,
    incomplete: HashMap<BlockId, Vec<(u32, Value)>>,
    /// The type of each local variable, and of each of their leaves.
    var_types: FastMap<String, Type>,
    /// Leaf variable names (`x`, `p#1`) by id, and their types.
    leaf_ids: FastMap<String, u32>,
    leaf_tys: Vec<Type>,
    /// The leaf ids of each local variable, as last declared.
    var_leaves: FastMap<String, std::rc::Rc<[u32]>>,
    loops: Vec<LoopCtx>,
    /// A label waiting for the loop statement it names.
    pending_label: Option<String>,
    hidden: u32,
    /// `defer` blocks of each open scope.
    defers: Defers<'a>,
    /// The innermost optional chain's exit block and its parameter types.
    chains: Vec<(BlockId, Vec<Type>)>,
    is_init: bool,
    /// In a class initializer (not the body that `super.init` calls).
    class_init: bool,
    /// Whether this is a `mutating` member (which returns `self` at the end).
    self_out: bool,
    inouts: Vec<String>,
    /// The type of every value, by number.
    types: Vec<Type>,
    /// The variables each open scope owns references in (parallel to
    /// `defers`): released when the scope ends.
    owned: Vec<Vec<String>>,
    /// The hidden variable a string being built is in, while printing
    /// appends to it instead of writing to stdout.
    pub(super) sink: Option<String>,
    /// For a throwing function: the leaf types of its result (returned as
    /// zeros when an error propagates).
    pub(super) throws: Option<Vec<Type>>,
    /// The `catch` dispatch blocks of the enclosing `do` statements, with
    /// the scope depth each one continues at.
    handlers: Vec<(BlockId, usize)>,
    /// The accesses that start with the call being lowered: what identifies
    /// the storage, whether they change it, and its name.
    accesses: Vec<(Value, bool, String)>,
}

impl<'a> FnBuilder<'a> {
    /// The function that destroys an object of type `t`, of this kind. Its
    /// second parameter is how many destructors are running.
    fn destructor(cx: &'a Ctx<'a>, kind: u32, t: Type) -> Self {
        let mut b = FnBuilder::new(cx, destroy_name(kind), vec![t, Type::Int], vec![]);
        b.dying = Some(b.f.blocks[0].params[1].0);
        b
    }

    fn new(cx: &'a Ctx<'a>, name: String, params: Vec<Type>, ret: Vec<Type>) -> Self {
        if params.contains(&Type::String) {
            cx.uses_strings.set(true);
        }
        let mut f = Function {
            name,
            params: params.clone(),
            ret,
            blocks: Vec::new(),
            next_value: 0,
            frozen: FastMap::default(),
        };
        f.blocks.push(super::Block { params: Vec::new(), insts: Vec::new(), term: Terminator::Unreachable });
        for t in &params {
            let v = Value(f.next_value);
            f.next_value += 1;
            f.blocks[0].params.push((v, *t));
        }
        FnBuilder {
            cx,
            f,
            cur: BlockId(0),
            done: false,
            preds: vec![Vec::new()],
            sealed: vec![true],
            defs: FastMap::default(),
            incomplete: HashMap::new(),
            var_types: FastMap::default(),
            leaf_ids: FastMap::default(),
            leaf_tys: Vec::new(),
            var_leaves: FastMap::default(),
            loops: Vec::new(),
            pending_label: None,
            hidden: 0,
            defers: Vec::new(),
            chains: Vec::new(),
            is_init: false,
            class_init: false,
            self_out: false,
            inouts: Vec::new(),
            types: params,
            dying: None,
            owned: Vec::new(),
            sink: None,
            throws: None,
            handlers: Vec::new(),
            accesses: Vec::new(),
        }
    }

    fn finish(self) -> Function {
        self.f
    }

    // ---- blocks and SSA construction ------------------------------------

    fn new_block(&mut self) -> BlockId {
        self.f.blocks.push(super::Block { params: Vec::new(), insts: Vec::new(), term: Terminator::Unreachable });
        self.preds.push(Vec::new());
        self.sealed.push(false);
        BlockId(self.f.blocks.len() as u32 - 1)
    }

    fn switch_to(&mut self, b: BlockId) {
        self.cur = b;
        self.done = false;
    }

    fn new_value(&mut self, t: Type) -> Value {
        if t == Type::String {
            self.cx.uses_strings.set(true);
        }
        let v = Value(self.f.next_value);
        self.f.next_value += 1;
        self.types.push(t);
        v
    }

    fn emit(&mut self, ty: Type, op: Op) -> Value {
        let v = self.new_value(ty);
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results: vec![(v, ty)], op });
        v
    }

    fn emit_void(&mut self, op: Op) {
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results: vec![], op });
    }

    fn emit_call(&mut self, name: &str, args: Vec<Value>, rets: &[Type]) -> Vec<Value> {
        let results: Vec<(Value, Type)> = rets.iter().map(|t| (self.new_value(*t), *t)).collect();
        let vals = results.iter().map(|r| r.0).collect();
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results, op: Op::Call(name.to_string(), args) });
        vals
    }

    fn constant(&mut self, t: Type, c: Const) -> Value {
        // A `Float` literal is the nearest `Float`.
        let c = match c {
            Const::Float(x) if t == Type::Float => Const::Float(x as f32 as f64),
            c => c,
        };
        self.emit(t, Op::Const(c))
    }

    fn int(&mut self, i: i128) -> Value {
        self.constant(Type::Int, Const::Int(i))
    }

    fn boolean(&mut self, b: bool) -> Value {
        self.constant(Type::Bool, Const::Bool(b))
    }

    fn zero_const(t: Type) -> Const {
        if t.is_float() {
            Const::Float(0.0)
        } else if t == Type::Bool {
            Const::Bool(false)
        } else {
            Const::Int(0)
        }
    }

    fn zeros(&mut self, tys: &[Type]) -> Vec<Value> {
        tys.iter().map(|t| self.constant(*t, Self::zero_const(*t))).collect()
    }

    /// Whether the optional (of type `t`) `v` has a value, and its payload.
    fn opt_parts(&mut self, t: Type, v: &[Value]) -> (Value, Vec<Value>) {
        if nullable(t) { (self.non_null(v[0]), v.to_vec()) } else { (v[0], v[1..].to_vec()) }
    }

    /// Goes on if `has`, which tells whether the optional in place `p` has a
    /// value. Otherwise traps if `forced`, and ends the optional chain with
    /// `nil`, without the place and the values `held`, if not.
    fn need_value(&mut self, has: Value, forced: bool, p: &Place, held: &[Value]) {
        if forced {
            self.emit_void(Op::Check(has, NIL_MSG.into()));
        } else {
            self.leave_chain_unless(has, |lw| {
                lw.release(held);
                lw.end_place(p);
            });
        }
    }

    /// Ends the optional chain with `nil`, after `done`, where `has` is
    /// false.
    fn leave_chain_unless(&mut self, has: Value, done: impl FnOnce(&mut Self)) {
        let (exit, exit_tys) = self.chains.last().cloned().expect("optional chain");
        let (ok, nil) = (self.new_block(), self.new_block());
        self.branch(has, ok, nil);
        self.enter(nil);
        done(self);
        let z = self.zeros(&exit_tys);
        self.jump_with(exit, z);
        self.enter(ok);
    }

    /// Whether the optional `v` has a value.
    fn opt_has(&mut self, t: Type, v: &[Value]) -> Value {
        if nullable(t) { self.non_null(v[0]) } else { v[0] }
    }

    /// The payload of the optional `v`.
    fn opt_payload(t: Type, v: &[Value]) -> &[Value] {
        if nullable(t) { v } else { &v[1..] }
    }

    fn non_null(&mut self, r: Value) -> Value {
        let ty = self.types[r.0 as usize];
        let null = self.constant(ty, Const::Int(0));
        self.emit(Type::Bool, Op::Binary(BinOp::Ne, r, null))
    }

    /// An optional of type `t` holding `payload`.
    fn opt_some(&mut self, t: Type, payload: Vec<Value>) -> Vec<Value> {
        if nullable(t) {
            return payload;
        }
        let mut v = vec![self.boolean(true)];
        v.extend(payload);
        v
    }

    /// Ends the current block. Code after a `return` or `break` is
    /// unreachable; it goes into a fresh block with no predecessors.
    fn terminate(&mut self, term: Terminator) {
        if self.done {
            return;
        }
        for t in term.targets() {
            self.preds[t.block.0 as usize].push(self.cur);
        }
        self.f.blocks[self.cur.0 as usize].term = term;
        self.done = true;
    }

    fn jump(&mut self, to: BlockId) {
        self.terminate(Terminator::Jump(Target { block: to, args: vec![] }));
    }

    fn jump_with(&mut self, to: BlockId, args: Vec<Value>) {
        self.terminate(Terminator::Jump(Target { block: to, args }));
    }

    fn branch(&mut self, c: Value, a: BlockId, b: BlockId) {
        self.terminate(Terminator::Branch(c, Target { block: a, args: vec![] }, Target { block: b, args: vec![] }));
    }

    /// Continues after a terminator in an unreachable block.
    fn dead_block(&mut self) {
        let b = self.new_block();
        self.sealed[b.0 as usize] = true;
        self.switch_to(b);
    }

    /// A new block with parameters of the given types.
    fn join_block(&mut self, tys: &[Type]) -> (BlockId, Vec<Value>) {
        let b = self.new_block();
        let ps = tys.iter().map(|t| self.add_param(b, *t)).collect();
        (b, ps)
    }

    fn seal(&mut self, b: BlockId) {
        while let Some(list) = self.incomplete.remove(&b) {
            for (var, param) in list {
                self.add_param_operands(var, b, param);
            }
        }
        self.sealed[b.0 as usize] = true;
    }

    /// Seals `b` (all its predecessors are known) and continues there.
    fn enter(&mut self, b: BlockId) {
        self.seal(b);
        self.switch_to(b);
    }

    /// The id of leaf variable `name`, for the SSA construction's tables.
    fn leaf_id(&mut self, name: &str) -> u32 {
        if let Some(id) = self.leaf_ids.get(name) {
            return *id;
        }
        let id = self.leaf_tys.len() as u32;
        self.leaf_ids.insert(name.to_string(), id);
        self.leaf_tys.push(Type::Void);
        id
    }

    fn declare_ty(&mut self, var: &str, t: Type) {
        self.var_types.insert(var.to_string(), t);
        let leaves = self.cx.shared_leaves(t).unwrap_or_default();
        let ids = leaves.iter().enumerate().map(|(i, lt)| {
            let id = self.leaf_id(&leaf_name(var, t, i));
            self.leaf_tys[id as usize] = *lt;
            id
        });
        let ids = ids.collect();
        self.var_leaves.insert(var.to_string(), ids);
    }

    fn declare(&mut self, var: &str, t: Type, span: Span) -> Result<()> {
        if self.cx.shared_leaves(t).is_none() {
            return Err(unsupported(span, &format!("variables of type '{t}'")));
        }
        self.declare_ty(var, t);
        if self.is_boxed(var) {
            self.new_box(var, t);
        }
        Ok(())
    }

    fn var_type(&self, var: &str) -> Option<Type> {
        self.var_types.get(var).or_else(|| self.cx.globals.get(var)).copied()
    }

    fn is_global(&self, var: &str) -> bool {
        self.cx.globals.contains_key(var) && !self.var_types.contains_key(var)
    }

    fn read_var(&mut self, var: &str) -> Vec<Value> {
        let t = self.var_type(var).expect("declared variable");
        let leaves = self.cx.shared_leaves(t).unwrap();
        if self.is_boxed(var) {
            let bx = self.read_var(&closure::box_var(var))[0];
            return leaves
                .iter()
                .enumerate()
                .map(|(i, lt)| self.emit(*lt, Op::Load(bx, OBJ_HEADER + 8 * i as u32)))
                .collect();
        }
        self.init_static(var);
        if self.is_global(var) {
            return leaves
                .iter()
                .enumerate()
                .map(|(i, lt)| self.emit(*lt, Op::LoadGlobal(leaf_name(var, t, i))))
                .collect();
        }
        let ids = self.var_leaves[var].clone();
        ids.iter().map(|id| self.read_leaf(*id, self.cur)).collect()
    }

    fn write_var(&mut self, var: &str, vals: Vec<Value>) {
        let t = self.var_type(var).expect("declared variable");
        if self.is_boxed(var) {
            let bx = self.read_var(&closure::box_var(var))[0];
            for (i, v) in vals.into_iter().enumerate() {
                self.emit_void(Op::Store(bx, v, OBJ_HEADER + 8 * i as u32));
            }
            return;
        }
        let global = self.is_global(var);
        self.init_static(var);
        if global {
            for (i, v) in vals.into_iter().enumerate() {
                self.emit_void(Op::StoreGlobal(leaf_name(var, t, i), v));
            }
            return;
        }
        let ids = self.var_leaves[var].clone();
        for (id, v) in ids.iter().zip(vals) {
            self.defs.insert((*id, self.cur), v);
        }
    }

    /// Makes sure static property `var` is initialized before it is used.
    fn init_static(&mut self, var: &str) {
        if self.is_global(var) && self.cx.statics.contains(var) {
            self.emit_call(&static_init_name(var), vec![], &[]);
        }
    }

    fn read_leaf(&mut self, var: u32, b: BlockId) -> Value {
        if let Some(v) = self.defs.get(&(var, b)) {
            return *v;
        }
        let ty = self.leaf_tys[var as usize];
        let v = if !self.sealed[b.0 as usize] {
            let p = self.add_param(b, ty);
            self.incomplete.entry(b).or_default().push((var, p));
            p
        } else if self.preds[b.0 as usize].len() == 1 {
            let pred = self.preds[b.0 as usize][0];
            self.read_leaf(var, pred)
        } else if b.0 == 0 || self.preds[b.0 as usize].is_empty() {
            // Unreachable code (or a read the front end proved never runs).
            let v = self.new_value(ty);
            let op = Op::Const(Self::zero_const(ty));
            self.f.blocks[b.0 as usize].insts.insert(0, Inst { results: vec![(v, ty)], op });
            v
        } else {
            let p = self.add_param(b, ty);
            self.defs.insert((var, b), p);
            self.add_param_operands(var, b, p);
            p
        };
        self.defs.insert((var, b), v);
        v
    }

    fn add_param(&mut self, b: BlockId, ty: Type) -> Value {
        let v = self.new_value(ty);
        self.f.blocks[b.0 as usize].params.push((v, ty));
        v
    }

    /// Passes the value of `var` along every edge into `b`.
    fn add_param_operands(&mut self, var: u32, b: BlockId, _param: Value) {
        for i in 0..self.preds[b.0 as usize].len() {
            let p = self.preds[b.0 as usize][i];
            if i > 0 && self.preds[b.0 as usize][i - 1] == p {
                continue; // a branch with both edges into `b`
            }
            let v = self.read_leaf(var, p);
            let (t1, t2) = match &mut self.f.blocks[p.0 as usize].term {
                Terminator::Jump(t) => (Some(t), None),
                Terminator::Branch(_, t1, t2) => (Some(t1), Some(t2)),
                _ => (None, None),
            };
            for t in t1.into_iter().chain(t2) {
                if t.block == b {
                    t.args.push(v);
                }
            }
        }
    }

    // ---- reference counting ---------------------------------------------

    /// The reference count of `p`, to find out whether it is unique.
    fn load_count(&mut self, p: Value) -> Value {
        self.emit(Type::Int, if self.cx.checked.parallel { Op::AtomicLoad(p) } else { Op::Load(p, 0) })
    }

    /// Retains the class references among `vals`.
    fn retain(&mut self, vals: &[Value]) {
        for v in vals {
            if is_ref(self.types[v.0 as usize]) {
                self.emit_call(RETAIN, vec![*v], &[]);
            }
        }
    }

    /// `vals`, whose references are handed over to a function.
    fn hand_over(&mut self, vals: Vec<Value>) -> Vec<Value> {
        vals.into_iter()
            .map(|v| {
                let t = self.types[v.0 as usize];
                if is_ref(t) { self.emit(t, Op::Take(v)) } else { v }
            })
            .collect()
    }

    /// Releases the class references among `vals`.
    fn release(&mut self, vals: &[Value]) {
        for v in vals {
            if is_ref(self.types[v.0 as usize]) {
                match self.dying {
                    Some(depth) => self.emit_call(RELEASE_AT, vec![*v, depth], &[]),
                    None => self.emit_call(RELEASE, vec![*v], &[]),
                };
            }
        }
    }

    /// Returns from the function when `rc` is the count of an object that
    /// is not counted: a string literal, which all threads share, or one
    /// whose `deinit` runs.
    fn return_if_uncounted(&mut self, rc: Value) {
        let limit = self.int(DYING / 2);
        let skip = self.emit(Type::Bool, Op::Binary(BinOp::Ge, rc, limit));
        let (ret, go) = (self.new_block(), self.new_block());
        self.branch(skip, ret, go);
        self.enter(ret);
        self.terminate(Terminator::Return(vec![]));
        self.enter(go);
    }

    /// Returns from the function when the reference `p` is null.
    fn if_nonnull(&mut self, p: Value) {
        let zero = self.int(0);
        let null = self.emit(Type::Bool, Op::Binary(BinOp::Eq, p, zero));
        let (ret, go) = (self.new_block(), self.new_block());
        self.branch(null, ret, go);
        self.enter(ret);
        self.terminate(Terminator::Return(vec![]));
        self.enter(go);
    }

    fn has_refs(&self, t: Type) -> bool {
        self.cx.leaves(t).is_some_and(|l| l.into_iter().any(is_ref))
    }

    /// Allocates an instance of class `id` holding the (owned) leaves of
    /// its stored properties.
    fn new_object(&mut self, id: StructId, fields: Vec<Value>) -> Value {
        let size = self.int(self.cx.object_size(id));
        let obj = self.emit_call(ALLOC, vec![size], &[Type::Class(id)])[0];
        let one = self.int(1);
        self.emit_void(Op::Store(obj, one, 0));
        let class = self.int(self.cx.type_number(id) as i128);
        self.emit_void(Op::Store(obj, class, 8));
        let zero = self.int(0);
        self.emit_void(Op::Store(obj, zero, class::WBOX_SLOT));
        let tys = self.cx.leaves(Type::Struct(id)).unwrap_or_default();
        self.write_place(&Place { root: Root::obj(obj), offset: 0, tys }, fields);
        obj
    }

    /// Sets the stored properties that class `id` itself declares, in the
    /// object `self`, to their defaults.
    fn own_defaults(&mut self, id: StructId) -> Result<()> {
        let info = self.cx.info(id);
        let defaults = self.cx.defaults.get(&id).cloned().unwrap_or_default();
        let start = if info.superclass.is_some() { info.own_start } else { 0 };
        let obj = self.read_var("self")[0];
        let mut offset = 0;
        for (i, fi) in info.fields.iter().enumerate() {
            let tys = self.cx.leaves(fi.ty).unwrap_or_default();
            let size = tys.len();
            if i >= start
                && let Some(d) = defaults.get(i).copied().flatten()
            {
                let v = self.expr(d)?;
                self.write_place(&Place { root: Root::obj(obj), offset, tys }, v);
            }
            offset += size;
        }
        Ok(())
    }

    /// Makes the innermost scope own the references `var` holds.
    fn own(&mut self, var: &str) {
        if self.is_boxed(var) {
            let bx = closure::box_var(var);
            self.owned.last_mut().expect("open scope").push(bx);
            return;
        }
        if self.var_types.get(var).is_some_and(|t| self.has_refs(*t)) {
            self.owned.last_mut().expect("open scope").push(var.to_string());
        }
    }

    /// A global that `guard` declares lives until the top-level code ends
    /// (other globals are never destroyed), as in Swift.
    fn own_global(&mut self, var: &str, t: Type) {
        if self.has_refs(t) {
            self.owned.last_mut().expect("open scope").push(var.to_string());
        }
    }

    /// Releases the variables the scope at `depth` owns.
    fn release_owned(&mut self, depth: usize) {
        for var in self.owned[depth].clone().iter().rev() {
            let v = self.read_var(var);
            self.release(&v);
        }
    }

    /// A variable's value as an owned (+1) value.
    fn load_var(&mut self, var: &str) -> Vec<Value> {
        let v = self.read_var(var);
        self.retain(&v);
        v
    }

    // ---- places ---------------------------------------------------------

    /// Whether `e` names storage (`place` succeeds on it).
    fn is_place(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(n) => self.var_type(n).is_some(),
            ExprKind::SelfRef => true,
            ExprKind::Paren(x) | ExprKind::InOut(x) | ExprKind::TupleField(x, _) | ExprKind::Access(x, _) => {
                self.is_place(x)
            }
            ExprKind::Member(base, _, _) | ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => true,
            ExprKind::Member(base, _, _) => match base.ty {
                Type::Class(_) => true,
                Type::Struct(_) => self.is_place(base),
                _ => false,
            },
            _ => false,
        }
    }

    /// The storage `e` names. A class instance's property evaluates the
    /// instance; call `end_place` when done with the place.
    fn place(&mut self, e: &'a Expr) -> Result<Place> {
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        match &e.kind {
            ExprKind::Name(n) if self.var_type(n).is_some() => Ok(Place { root: Root::Var(n.clone()), offset: 0, tys }),
            ExprKind::SelfRef => Ok(Place { root: Root::Var("self".into()), offset: 0, tys }),
            ExprKind::Paren(x) | ExprKind::InOut(x) => self.place(x),
            ExprKind::Access(x, a) => {
                self.access(x, a, None);
                self.place(x)
            }
            ExprKind::Member(base, _, _) if base.ty.pointer_info().is_some() => {
                let addr = self.one(base)?;
                Ok(self.pointee_place(base.ty, addr, tys))
            }
            ExprKind::Subscript(base, index) if base.ty.pointer_info().is_some() => {
                let p = self.one(base)?;
                let i = self.one(index)?;
                let addr = self.pointer_offset(base.ty, p, i, BinOp::WAdd);
                Ok(self.pointee_place(base.ty, addr, tys))
            }
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Struct(_) | Type::Class(_)) => {
                let (Type::Struct(id) | Type::Class(id)) = base.ty else { unreachable!() };
                let (idx, _) = self.cx.info(id).field(name).expect("checked field");
                let off = self.cx.field_offset(id, idx);
                if let Type::Class(_) = base.ty {
                    let obj = self.one(base)?;
                    let info = self.cx.info(id);
                    let mut root = Root::obj(obj);
                    if let Root::Mem { frozen, .. } = &mut root {
                        *frozen = !info.fields[idx].mutable && !info.noncopyable && !self.is_init;
                    }
                    return Ok(Place { root, offset: off, tys });
                }
                let p = self.place(base)?;
                Ok(Place { root: p.root, offset: p.offset + off, tys })
            }
            ExprKind::TupleField(base, i) => {
                let p = self.place(base)?;
                let off = self.cx.tuple_offset(base.ty, *i);
                Ok(Place { root: p.root, offset: p.offset + off, tys })
            }
            ExprKind::Subscript(base, index) if matches!(base.ty, Type::Array(_)) => {
                self.element_place(base, index, tys)
            }
            ExprKind::DictDefault(base, key, dflt) => self.dict_default_place(base, key, dflt, tys),
            ExprKind::ForceUnwrap(x) | ExprKind::BindOptional(x) => {
                let forced = matches!(e.kind, ExprKind::ForceUnwrap(_));
                if let ExprKind::Subscript(base, key) = &x.without_parens().kind
                    && matches!(base.ty, Type::Dict(_))
                {
                    let place = self.dict_value_place(base, key, forced)?;
                    return Ok(Place { tys, ..place });
                }
                let p = self.place(x)?;
                let v = self.read_place(&p);
                let has = self.opt_has(x.ty, &v);
                self.need_value(has, forced, &p, &[]);
                // The value follows the flag, if there is one.
                let flag = usize::from(!nullable(x.ty));
                Ok(Place { root: p.root, offset: p.offset + flag, tys })
            }
            _ => Err(unsupported(e.span, "assignment to this kind of target")),
        }
    }

    /// An access that the program checks for overlaps with others: at once,
    /// or, for one that lasts for a call, when `begin_accesses` starts it.
    /// `x` is a variable, or `obj` the object whose property it is.
    fn access(&mut self, x: &Expr, a: &crate::ast::Access, obj: Option<Value>) {
        // Properties take at least 8 bytes each, so an object's address
        // plus a property's number is in no other object.
        let id = match (obj, &x.kind) {
            (Some(obj), _) => {
                let n = self.int(a.field.unwrap_or(0) as i128);
                self.emit(Type::Int, Op::Binary(BinOp::WAdd, obj, n))
            }
            (None, ExprKind::Name(n)) if self.is_boxed(n) => {
                let bx = self.read_var(&closure::box_var(n))[0];
                let zero = self.int(0);
                self.emit(Type::Int, Op::Binary(BinOp::WAdd, bx, zero))
            }
            _ => self.int(-(a.number as i128)),
        };
        if let Some(hold) = &a.hold {
            let write = self.boolean(a.write);
            let held = self.emit_call("rt:_tsAccessHold", vec![id, write], &[Type::Int])[0];
            self.write_var(hold, vec![held]);
            let zero = self.int(0);
            let ok = self.emit(Type::Bool, Op::Binary(BinOp::Ne, held, zero));
            let message = crate::codegen_c::overlap_message(&a.name);
            self.emit_void(Op::Check(ok, format!("Fatal error: {message}")));
        } else if a.long {
            self.accesses.push((id, a.write, a.name.clone()));
        } else {
            self.check_access("rt:_tsAccessOK", id, a.write, &a.name);
        }
    }

    fn check_access(&mut self, f: &str, id: Value, write: bool, name: &str) {
        let write = self.boolean(write);
        let ok = self.emit_call(f, vec![id, write], &[Type::Bool])[0];
        self.emit_void(Op::Check(ok, format!("Fatal error: {}", crate::codegen_c::overlap_message(name))));
    }

    /// Notes the accesses that last for the call about to be made. Returns
    /// how many `end_accesses` must end after it.
    fn begin_accesses(&mut self) -> usize {
        let all = std::mem::take(&mut self.accesses);
        for (id, write, name) in &all {
            self.check_access("rt:_tsAccessBegin", *id, *write, name);
        }
        all.len()
    }

    fn end_accesses(&mut self, n: usize) {
        for _ in 0..n {
            self.emit_call("rt:_tsAccessEnd", vec![], &[]);
        }
    }

    /// Calls a function of the task runtime that may run other tasks: the
    /// accesses in progress are this task's own.
    fn switch_call(&mut self, name: &str, mut args: Vec<Value>, rets: &[Type]) -> Vec<Value> {
        let spawns = name == "c:ts_co_spawn";
        if !self.cx.checked.tracks_access {
            if spawns {
                args.push(self.int(0));
            }
            return self.emit_call(name, args, rets);
        }
        let mut slot = self.int(super::rt::ACCESSES as i128);
        if self.cx.checked.parallel {
            let base = self.emit(Type::Int, Op::ThreadBase);
            slot = self.emit(Type::Int, Op::Binary(BinOp::WAdd, base, slot));
        }
        let mine = self.emit(Type::Int, Op::Load(slot, 0));
        if spawns {
            args.push(mine);
        }
        let zero = self.int(0);
        self.emit_void(Op::Store(slot, zero, 0));
        let r = self.emit_call(name, args, rets);
        self.emit_void(Op::Store(slot, mine, 0));
        r
    }

    /// The leaf types of pointer type `pt`'s pointee.
    fn leaf_types(&self, pt: Type) -> Vec<Type> {
        self.cx.leaves(pt.pointer_info().expect("pointer type").0).expect("C pointee")
    }

    /// The pointee of pointer type `pt` at `addr`.
    fn pointee_place(&self, pt: Type, addr: Value, tys: Vec<Type>) -> Place {
        let offsets = self.cx.c_memory(pt.pointer_info().expect("pointer type").0);
        Place {
            root: Root::Mem { addr, header: 0, keep: None, offsets: Some(offsets), frozen: false, within: None },
            offset: 0,
            tys,
        }
    }

    /// The leaves stored in a place, not retained.
    fn read_place(&mut self, p: &Place) -> Vec<Value> {
        match &p.root {
            Root::Var(var) => {
                let all = self.read_var(var);
                all[p.offset..p.offset + p.len()].to_vec()
            }
            Root::Mem { addr, header, offsets, frozen, .. } => {
                let (addr, header) = (*addr, *header);
                p.tys
                    .iter()
                    .enumerate()
                    .map(|(i, t)| {
                        let v = self.emit(*t, Op::Load(addr, Root::leaf_offset(header, offsets, p.offset + i)));
                        if *frozen {
                            self.f.frozen.insert(v, addr);
                        }
                        // C memory holds C's addresses.
                        if offsets.as_ref().is_some_and(|o| o.pointers[p.offset + i]) {
                            self.typed_from_c(v)[0]
                        } else {
                            v
                        }
                    })
                    .collect()
            }
        }
    }

    /// Stores into a place without releasing what it held.
    fn write_place(&mut self, p: &Place, vals: Vec<Value>) {
        match &p.root {
            Root::Var(var) if self.is_global(var) => {
                let t = self.var_type(var).unwrap();
                for (i, v) in vals.into_iter().enumerate() {
                    self.emit_void(Op::StoreGlobal(leaf_name(var, t, p.offset + i), v));
                }
            }
            Root::Var(var) => {
                let var = var.clone();
                let mut all = self.read_var(&var);
                all.splice(p.offset..p.offset + p.len(), vals);
                self.write_var(&var, all);
            }
            Root::Mem { addr, header, offsets, .. } => {
                let (addr, header) = (*addr, *header);
                for (i, v) in vals.into_iter().enumerate() {
                    let v = if offsets.as_ref().is_some_and(|o| o.pointers[p.offset + i]) {
                        self.typed_to_c(v)[0]
                    } else {
                        v
                    };
                    self.emit_void(Op::Store(addr, v, Root::leaf_offset(header, offsets, p.offset + i)));
                }
            }
        }
    }

    /// Assigns an owned value to a place, releasing the old value.
    fn assign(&mut self, p: &Place, vals: Vec<Value>) {
        let old = self.read_place(p);
        self.write_place(p, vals);
        self.release(&old);
    }

    fn end_place(&mut self, p: &Place) {
        if let Root::Mem { keep, within, .. } = &p.root {
            let mut around = within.clone();
            while let Some(w) = around {
                let (Within::Array { base, .. } | Within::Dict { base, .. }) = &*w;
                if let Within::Dict { key, .. } = &*w {
                    self.release(key);
                }
                around = match &base.root {
                    Root::Mem { within, .. } => within.clone(),
                    Root::Var(_) => None,
                };
            }
            if let Some(obj) = *keep {
                self.release(&[obj]);
            }
        }
    }

    /// Whether other tasks can get at `p`.
    fn is_shared(&self, p: &Place) -> bool {
        match &p.root {
            Root::Var(var) => self.is_global(var) || self.is_boxed(var),
            Root::Mem { .. } => true,
        }
    }

    /// Stores what an `async` call made of the value of `p`. Other tasks may
    /// have used `p` meanwhile, or replaced what it is in, so it still holds
    /// (a reference to) a value of its own.
    fn write_back(&mut self, p: &Place, vals: Vec<Value>) -> Result<()> {
        let p = self.find_again(p)?;
        let old = self.read_place(&p);
        self.write_place(&p, vals);
        self.release(&old);
        Ok(())
    }

    fn find_again(&mut self, p: &Place) -> Result<Place> {
        let Root::Mem { within: Some(within), .. } = &p.root else { return Ok(p.clone()) };
        let found = match &*within.clone() {
            Within::Array { base, index, elem } => {
                let base = self.find_again(base)?;
                self.element_of(base, *index, *elem)
            }
            Within::Dict { base, t, key, span } => {
                let base = self.find_again(base)?;
                self.entry_of(base, *t, key, dict::Missing::Zeros, *span)?
            }
        };
        Ok(Place { root: found.root, offset: p.offset, tys: p.tys.clone() })
    }

    // ---- scopes and defer -----------------------------------------------

    fn push_scope(&mut self) {
        self.defers.push(Vec::new());
        self.owned.push(Vec::new());
    }

    /// Closes a scope that ends normally, running its `defer` blocks and
    /// releasing its variables.
    fn pop_scope(&mut self) -> Result<()> {
        let d = self.defers.last().cloned().expect("open scope");
        if !self.done {
            for b in d.iter().rev() {
                self.run_defer(b)?;
            }
            self.release_owned(self.owned.len() - 1);
        }
        self.defers.pop();
        self.owned.pop();
        Ok(())
    }

    fn run_defer(&mut self, b: &'a crate::ast::Block) -> Result<()> {
        // A defer body cannot leave its block, so its own scope is enough.
        self.push_scope();
        self.stmts(&b.stmts)?;
        self.pop_scope()
    }

    /// Leaves every scope from the innermost down to `depth`, for a jump
    /// out of them: runs their `defer` blocks and releases their variables.
    fn unwind(&mut self, depth: usize) -> Result<()> {
        for d in (depth..self.defers.len()).rev() {
            for b in self.defers[d].clone().iter().rev() {
                self.run_defer(b)?;
            }
            self.release_owned(d);
        }
        Ok(())
    }

    // ---- errors ---------------------------------------------------------

    /// The address of the (running thread's) error slot.
    fn error_slot(&mut self) -> Value {
        let slot = self.int(super::rt::ERROR_SLOT as i128);
        if !self.cx.checked.parallel {
            return slot;
        }
        let base = self.emit(Type::Int, Op::ThreadBase);
        self.emit(Type::Int, Op::Binary(BinOp::WAdd, base, slot))
    }

    /// After a call of a throwing function: leaves for the handler if an
    /// error is in flight.
    pub(super) fn check_error(&mut self) -> Result<()> {
        let slot = self.error_slot();
        let bx = self.emit(Type::Int, Op::Load(slot, 0));
        let zero = self.int(0);
        let failed = self.emit(Type::Bool, Op::Binary(BinOp::Ne, bx, zero));
        let (err, ok) = (self.new_block(), self.new_block());
        self.branch(failed, err, ok);
        self.enter(err);
        self.raise()?;
        self.enter(ok);
        Ok(())
    }

    /// With an error in the error slot: continues at the innermost `catch`
    /// dispatch, returns it to the caller of a throwing function, or stops
    /// the program.
    fn raise(&mut self) -> Result<()> {
        if let Some(&(h, depth)) = self.handlers.last() {
            self.unwind_error(depth)?;
            self.jump(h);
        } else if let Some(tys) = self.throws.clone() {
            self.unwind_error(0)?;
            let zeros = self.zeros(&tys);
            let mut vals = self.epilogue(zeros);
            if self.is_init && self.class_init {
                // A class initializer that fails frees the new object.
                let obj = vals[tys.len()];
                self.release(&[obj]);
                vals[tys.len()] = self.zeros(&[Type::Object])[0];
            } else if self.is_init {
                // Any other lets go of the properties it has set.
                let set = self.read_var("self");
                self.release(&set);
                let kinds: Vec<Type> = set.iter().map(|v| self.types[v.0 as usize]).collect();
                let zeros = self.zeros(&kinds);
                vals[tys.len()..tys.len() + set.len()].copy_from_slice(&zeros);
            }
            self.terminate(Terminator::Return(vals));
        } else {
            self.terminate(Terminator::Trap("Fatal error: Error raised at top level".into()));
        }
        Ok(())
    }

    /// `unwind` with an error in the error slot. What `defer` blocks throw and
    /// catch meanwhile is theirs.
    fn unwind_error(&mut self, depth: usize) -> Result<()> {
        if self.defers[depth..].iter().all(|d| d.is_empty()) {
            return self.unwind(depth);
        }
        let error = self.put_error_aside();
        self.unwind(depth)?;
        self.restore_error(error);
        Ok(())
    }

    /// Empties the error slot and returns what was in it.
    fn put_error_aside(&mut self) -> [Value; 2] {
        let slot = self.error_slot();
        let bx = self.emit(Type::Int, Op::Load(slot, 0));
        let id = self.emit(Type::Int, Op::Load(slot, 8));
        let zero = self.int(0);
        self.emit_void(Op::Store(slot, zero, 0));
        [bx, id]
    }

    fn restore_error(&mut self, [bx, id]: [Value; 2]) {
        let slot = self.error_slot();
        self.emit_void(Op::Store(slot, bx, 0));
        self.emit_void(Op::Store(slot, id, 8));
    }

    fn do_catch(&mut self, body: &'a crate::ast::Block, catches: &'a [CatchClause], error_var: &str) -> Result<()> {
        let (handler, end) = (self.new_block(), self.new_block());
        self.handlers.push((handler, self.defers.len()));
        let r = self.block(body);
        self.handlers.pop();
        r?;
        self.jump(end);
        self.enter(handler);
        // The scope owns the error, taken out of the slot.
        self.push_scope();
        let slot = self.error_slot();
        let bx = self.emit(Type::Object, Op::Load(slot, 0));
        let id = self.emit(Type::Int, Op::Load(slot, 8));
        let zero = self.int(0);
        self.emit_void(Op::Store(slot, zero, 0));
        let err = vec![bx, id];
        let any = Type::existential(vec!["Error".to_string()]);
        self.declare_ty(error_var, any);
        self.write_var(error_var, err.clone());
        self.own(error_var);
        let handler_scope = self.owned.len() - 1;
        for c in catches {
            let next = self.new_block();
            self.push_scope();
            let (vals, ty) = match &c.cast {
                Some(cast) => {
                    let cv = self.expr(cast)?;
                    let inner = cast.ty.optional_inner().expect("optional cast");
                    self.hidden += 1;
                    let hidden = format!("$c{}", self.hidden);
                    self.declare_ty(&hidden, cast.ty);
                    self.write_var(&hidden, cv.clone());
                    self.own(&hidden);
                    let (ok, fail) = (self.new_block(), self.new_block());
                    let (has, payload) = self.opt_parts(cast.ty, &cv);
                    self.branch(has, ok, fail);
                    self.enter(fail);
                    self.release(&cv);
                    self.jump(next);
                    self.enter(ok);
                    (payload, inner)
                }
                None => (err.clone(), any),
            };
            let fail = self.new_block();
            let mut bound = Vec::new();
            if let Some(p) = &c.pattern {
                self.pattern(p, &vals, ty, fail)?;
                self.bind_pattern(p, &vals, ty, &mut bound)?;
            }
            self.push_scope();
            for var in &bound {
                let v = self.load_var(var);
                self.write_var(var, v);
                self.own(var);
            }
            let (ok, guard_fail) = (self.new_block(), self.new_block());
            match &c.guard {
                Some(g) => {
                    let gv = self.one(g)?;
                    self.branch(gv, ok, guard_fail);
                }
                None => self.jump(ok),
            }
            self.enter(guard_fail);
            self.release_owned(self.owned.len() - 1);
            self.jump(fail);
            self.enter(fail);
            self.release_owned(self.owned.len() - 2);
            self.jump(next);
            self.enter(ok);
            self.stmts(&c.body.stmts)?;
            self.pop_scope()?;
            self.pop_scope()?;
            if !self.done {
                self.release_owned(handler_scope);
            }
            self.jump(end);
            self.enter(next);
        }
        // The type checker made the last clause catch everything.
        self.terminate(Terminator::Unreachable);
        self.pop_scope()?;
        self.enter(end);
        Ok(())
    }

    /// The values a function returns after its result.
    fn epilogue(&mut self, mut vals: Vec<Value>) -> Vec<Value> {
        if self.is_init || self.self_out {
            vals.extend(self.read_var("self"));
        }
        for p in self.inouts.clone() {
            let v = self.read_var(&p);
            if self.is_boxed(&p) {
                // The box that closures had ends here.
                self.retain(&v);
                let bx = self.read_var(&closure::box_var(&p));
                self.release(&bx);
            }
            vals.extend(v);
        }
        vals
    }

    // ---- statements -----------------------------------------------------

    fn block(&mut self, b: &'a crate::ast::Block) -> Result<()> {
        self.push_scope();
        self.stmts(&b.stmts)?;
        self.pop_scope()
    }

    fn stmts(&mut self, stmts: &'a [Stmt]) -> Result<()> {
        for s in stmts {
            self.stmt(s)?;
        }
        Ok(())
    }

    fn stmt(&mut self, s: &'a Stmt) -> Result<()> {
        if self.done {
            self.dead_block();
        }
        match &s.kind {
            StmtKind::VarDecl { name, init, resolved, name_span, .. } => {
                let local = !self.cx.globals.contains_key(name);
                if local {
                    self.declare(name, *resolved, *name_span)?;
                }
                let v = match init {
                    Some(init) => self.expr(init)?,
                    // Null until assigned, so that a scope exit before the
                    // assignment releases nothing.
                    None if local => {
                        let l = self.cx.leaves_at(*resolved, *name_span)?;
                        self.zeros(&l)
                    }
                    None => vec![],
                };
                if !v.is_empty() {
                    self.write_var(name, v);
                }
                if local {
                    self.own(name);
                }
            }
            StmtKind::TupleDecl { names, init, types, .. } => {
                let v = self.expr(init)?;
                let mut at = 0;
                for (n, t) in names.iter().zip(types) {
                    let k = self.cx.count(*t);
                    match n {
                        Some((name, span)) => {
                            let local = !self.cx.globals.contains_key(name);
                            if local {
                                self.declare(name, *t, *span)?;
                            }
                            self.write_var(name, v[at..at + k].to_vec());
                            if local {
                                self.own(name);
                            }
                        }
                        None => self.release(&v[at..at + k]),
                    }
                    at += k;
                }
            }
            StmtKind::Assign { target, op: AssignOp::Assign, value } if matches!(&target.kind, ExprKind::Subscript(b, _) if matches!(b.ty, Type::Dict(_))) =>
            {
                let ExprKind::Subscript(base, key) = &target.kind else { unreachable!() };
                self.dict_assign(base, key, value)?;
            }
            StmtKind::Assign { target, op, value } => {
                // (What the value calls may move the array that the target
                // is in. In `x.list[0] = x` the array has another user.)
                let first = crate::places::acts(value) || !scalar(target.ty);
                let ready = match in_array(target) && first {
                    true => Some(self.expr(value)?),
                    false => None,
                };
                let p = self.place(target)?;
                let value = |f: &mut Self| ready.map_or_else(|| f.expr(value), Ok);
                match op {
                    AssignOp::Assign => {
                        let v = value(self)?;
                        let own = match &target.kind {
                            ExprKind::Member(base, name, _) => self.cx.field_ownership(base.ty, name),
                            _ => Ownership::Strong,
                        };
                        match own {
                            Ownership::Weak => self.weak_assign(&p, v),
                            Ownership::Unowned => self.unowned_assign(&p, v),
                            Ownership::Strong => self.assign(&p, v),
                        }
                    }
                    AssignOp::Compound(BinOp::Add) if matches!(target.ty, Type::Array(_)) => {
                        let r = value(self)?[0];
                        let cur = self.read_place(&p);
                        let v = self.append_all(target.ty, cur[0], r);
                        self.write_place(&p, vec![v]);
                        self.release(&[r]);
                    }
                    AssignOp::Compound(BinOp::Add) if target.ty == Type::String => {
                        let r = value(self)?[0];
                        let cur = self.read_place(&p);
                        let v = self.emit_call("rt:_tsStrAppend", vec![cur[0], r], &[Type::String]);
                        self.write_place(&p, v);
                        self.release(&[r]);
                    }
                    AssignOp::Compound(bop) => {
                        if p.len() != 1 || !scalar(target.ty) {
                            return Err(unsupported(target.span, "compound assignment to this type"));
                        }
                        let r = value(self)?[0];
                        let cur = self.read_place(&p);
                        let v = self.emit(target.ty, Op::Binary(*bop, cur[0], r));
                        self.write_place(&p, vec![v]);
                    }
                }
                self.end_place(&p);
            }
            StmtKind::Expr(e) => {
                if let ExprKind::Call { target: CallTarget::Builtin(b), args, .. } = &e.kind
                    && b == "print"
                {
                    return self.print(args);
                }
                let v = self.expr(e)?;
                self.release(&v);
            }
            StmtKind::If { conds, then, els } => {
                let (t, f, j) = (self.new_block(), self.new_block(), self.new_block());
                // `if let` bindings belong to a scope around the `then` block.
                self.push_scope();
                self.conds(conds, t, f)?;
                self.seal(f);
                self.enter(t);
                self.block(then)?;
                self.pop_scope()?;
                self.jump(j);
                self.switch_to(f);
                if let Some(e) = els {
                    self.block(e)?;
                }
                self.jump(j);
                self.enter(j);
            }
            StmtKind::Guard { conds, els } => {
                let (ok, fail) = (self.new_block(), self.new_block());
                let before = self.owned.last().map_or(0, Vec::len);
                self.conds(conds, ok, fail)?;
                self.seal(ok);
                self.enter(fail);
                // The names the conditions bind do not exist in `else` (a
                // `break` there must not release them).
                let bound = self.owned.last_mut().map(|s| s.split_off(before.min(s.len())));
                self.block(els)?;
                if let (Some(s), Some(bound)) = (self.owned.last_mut(), bound) {
                    s.extend(bound);
                }
                self.terminate(Terminator::Unreachable);
                self.switch_to(ok);
            }
            StmtKind::While { conds, body } => {
                let label = self.pending_label.take();
                let (head, body_b, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(head);
                self.switch_to(head);
                let depth = self.defers.len();
                self.push_scope();
                self.conds(conds, body_b, exit)?;
                self.enter(body_b);
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(head), breakable: true, depth });
                self.block(body)?;
                self.loops.pop();
                self.pop_scope()?;
                self.jump(head);
                self.seal(head);
                self.enter(exit);
            }
            StmtKind::RepeatWhile { body, cond } => {
                let label = self.pending_label.take();
                let (body_b, check, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(body_b);
                self.switch_to(body_b);
                let depth = self.defers.len();
                self.loops.push(LoopCtx { label, brk: exit, cont: Some(check), breakable: true, depth });
                self.block(body)?;
                self.loops.pop();
                self.jump(check);
                self.enter(check);
                let c = self.one(cond)?;
                self.branch(c, body_b, exit);
                self.seal(body_b);
                self.enter(exit);
            }
            StmtKind::ForRange { var, lo, hi, inclusive, body, .. } => self.for_range(var, lo, hi, *inclusive, body)?,
            StmtKind::Return(v) => {
                let vals = match v {
                    Some(e) => self.expr(e)?,
                    None => vec![],
                };
                self.unwind(0)?;
                let vals = self.epilogue(vals);
                self.terminate(Terminator::Return(vals));
            }
            StmtKind::Break(label) | StmtKind::Continue(label) => {
                let is_break = matches!(s.kind, StmtKind::Break(_));
                let ctx = match label {
                    Some(l) => self.loops.iter().rev().find(|c| c.label.as_deref() == Some(l.as_str())),
                    None if is_break => self.loops.iter().rev().find(|c| c.breakable),
                    None => self.loops.iter().rev().find(|c| c.cont.is_some()),
                };
                let Some(ctx) = ctx else { return Err(unsupported(s.span, "this 'break'")) };
                let to = if is_break { ctx.brk } else { ctx.cont.expect("continue targets a loop") };
                let depth = ctx.depth;
                self.unwind(depth)?;
                self.jump(to);
            }
            StmtKind::Block(b) => self.block(b)?,
            StmtKind::Throw(e) => {
                let v = self.expr(e)?;
                let slot = self.error_slot();
                self.emit_void(Op::Store(slot, v[0], 0));
                self.emit_void(Op::Store(slot, v[1], 8));
                self.raise()?;
            }
            StmtKind::DoCatch { body, catches, error_var, .. } => self.do_catch(body, catches, error_var)?,
            StmtKind::Labeled { label, body } => {
                if matches!(
                    body.kind,
                    StmtKind::While { .. }
                        | StmtKind::RepeatWhile { .. }
                        | StmtKind::ForRange { .. }
                        | StmtKind::ForEach { .. }
                        | StmtKind::Switch { .. }
                ) {
                    self.pending_label = Some(label.clone());
                    self.stmt(body)?;
                } else {
                    let exit = self.new_block();
                    let depth = self.defers.len();
                    let ctx = LoopCtx { label: Some(label.clone()), brk: exit, cont: None, breakable: false, depth };
                    self.loops.push(ctx);
                    self.stmt(body)?;
                    self.loops.pop();
                    self.jump(exit);
                    self.enter(exit);
                }
            }
            StmtKind::Defer(b) => self.defers.last_mut().expect("open scope").push(b),
            StmtKind::Switch { subject, cases } => self.switch(subject, cases)?,
            StmtKind::ForEach { vars, tuple, seq, body, elem } if matches!(seq.ty, Type::Dict(_)) => {
                self.dict_for_each(vars, *tuple, seq, body, *elem)?;
            }
            StmtKind::ForEach { vars, tuple, seq, body, elem } if matches!(seq.ty, Type::Array(_) | Type::String) => {
                self.for_each(vars, *tuple, seq, body, *elem)?
            }
            StmtKind::ForEach { .. } => return Err(unsupported(s.span, "'for-in' over this kind of sequence")),
            // Lowered with the top-level functions (they capture nothing).
            StmtKind::LocalFunc(_) => {}
        }
        Ok(())
    }

    /// Branches to `yes` when every condition holds, else to `no`, binding
    /// `if let` names on the way. The innermost scope owns the bindings;
    /// the way to `no` releases those already made.
    fn conds(&mut self, conds: &'a [Cond], yes: BlockId, no: BlockId) -> Result<()> {
        let mut bound: Vec<String> = Vec::new();
        for c in conds {
            let mut case_names: Vec<String> = Vec::new();
            let next = self.new_block();
            let fail = if bound.is_empty() { no } else { self.new_block() };
            let payload = match c {
                Cond::Expr(e) => {
                    let v = self.one(e)?;
                    self.branch(v, next, fail);
                    None
                }
                Cond::Let { value, .. } => {
                    let v = self.expr(value)?;
                    let (has, payload) = self.opt_parts(value.ty, &v);
                    self.branch(has, next, fail);
                    Some(payload)
                }
                Cond::Case { pattern, value } => {
                    // The value is a temporary: the bindings copy its parts.
                    let v = self.expr(value)?;
                    let no_match = self.new_block();
                    self.pattern(pattern, &v, value.ty, no_match)?;
                    self.bind_pattern(pattern, &v, value.ty, &mut case_names)?;
                    for var in &case_names {
                        let x = self.load_var(var);
                        self.write_var(var, x);
                        match self.cx.globals.get(var).copied() {
                            Some(t) => self.own_global(var, t),
                            None => self.own(var),
                        }
                    }
                    self.release(&v);
                    self.jump(next);
                    self.enter(no_match);
                    self.release(&v);
                    self.jump(fail);
                    None
                }
            };
            if fail != no {
                self.enter(fail);
                for var in bound.iter().rev() {
                    let var = if self.is_boxed(var) { closure::box_var(var) } else { var.clone() };
                    let v = self.read_var(&var);
                    self.release(&v);
                }
                self.jump(no);
            }
            self.enter(next);
            for var in case_names {
                let t = self.var_type(&var).expect("declared variable");
                if self.has_refs(t) || self.is_boxed(&var) {
                    bound.push(var);
                }
            }
            if let (Cond::Let { name, name_span, ty, .. }, Some(v)) = (c, payload) {
                // `guard let` at the top level declares a global.
                if self.cx.globals.contains_key(name) {
                    self.write_var(name, v);
                    self.own_global(name, *ty);
                    continue;
                }
                self.declare(name, *ty, *name_span)?;
                self.write_var(name, v);
                self.own(name);
                if self.has_refs(*ty) || self.is_boxed(name) {
                    bound.push(name.clone());
                }
            }
        }
        self.jump(yes);
        Ok(())
    }

    /// `for i in lo..<hi` / `lo...hi`: both bounds are evaluated once, and
    /// an empty closed range traps as in Swift.
    fn for_range(
        &mut self,
        var: &Option<String>,
        lo: &'a Expr,
        hi: &'a Expr,
        inclusive: bool,
        body: &'a crate::ast::Block,
    ) -> Result<()> {
        let label = self.pending_label.take();
        let t = lo.ty;
        let l = self.one(lo)?;
        let h = self.one(hi)?;
        let ok = self.emit(Type::Bool, Op::Binary(BinOp::Le, l, h));
        self.emit_void(Op::Check(ok, "Fatal error: Range requires lowerBound <= upperBound".into()));
        self.hidden += 1;
        let counter = format!("$i{}", self.hidden);
        self.declare_ty(&counter, t);
        self.write_var(&counter, vec![l]);
        let (head, body_b, next, exit) = (self.new_block(), self.new_block(), self.new_block(), self.new_block());
        if inclusive {
            self.jump(body_b);
        } else {
            self.jump(head);
        }
        // head: `i < hi` (half-open ranges only)
        self.switch_to(head);
        if inclusive {
            self.terminate(Terminator::Unreachable);
        } else {
            let i = self.read_var(&counter)[0];
            let c = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, h));
            self.branch(c, body_b, exit);
        }
        self.switch_to(body_b);
        if let Some(v) = var {
            let i = self.read_var(&counter);
            self.declare_ty(v, t);
            self.write_var(v, i);
        }
        let depth = self.defers.len();
        self.loops.push(LoopCtx { label, brk: exit, cont: Some(next), breakable: true, depth });
        self.block(body)?;
        self.loops.pop();
        self.jump(next);
        // next: advance (a closed range stops after `hi`, without overflowing)
        self.enter(next);
        let i = self.read_var(&counter)[0];
        let one = self.emit(t, Op::Const(Const::Int(1)));
        if inclusive {
            let last = self.emit(Type::Bool, Op::Binary(BinOp::Eq, i, h));
            let step = self.new_block();
            self.branch(last, exit, step);
            self.enter(step);
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write_var(&counter, vec![n]);
            self.jump(body_b);
        } else {
            let n = self.emit(t, Op::Binary(BinOp::WAdd, i, one));
            self.write_var(&counter, vec![n]);
            self.jump(head);
        }
        self.seal(head);
        self.seal(body_b);
        self.enter(exit);
        Ok(())
    }

    fn switch(&mut self, subject: &'a Expr, cases: &'a [SwitchCase]) -> Result<()> {
        // The subject lives in a hidden variable until the switch ends.
        let sv = self.expr(subject)?;
        self.push_scope();
        self.hidden += 1;
        let hidden = format!("$s{}", self.hidden);
        self.declare_ty(&hidden, subject.ty);
        self.write_var(&hidden, sv.clone());
        self.own(&hidden);
        let end = self.new_block();
        let depth = self.defers.len();
        let label = self.pending_label.take();
        for case in cases {
            let (body, next) = (self.new_block(), self.new_block());
            let mut bound = Vec::new();
            if case.patterns.is_empty() {
                self.jump(body);
            } else {
                // Any of the patterns: each failure tries the next one.
                for (i, p) in case.patterns.iter().enumerate() {
                    let fail = if i + 1 == case.patterns.len() { next } else { self.new_block() };
                    self.pattern(p, &sv, subject.ty, fail)?;
                    if case.patterns.len() == 1 {
                        self.bind_pattern(p, &sv, subject.ty, &mut bound)?;
                    }
                    self.jump(body);
                    if fail != next {
                        self.enter(fail);
                    }
                }
            }
            self.enter(body);
            // The case's bindings are copies the case owns.
            self.push_scope();
            for var in &bound {
                let v = self.load_var(var);
                self.write_var(var, v);
                self.own(var);
            }
            if let Some(g) = &case.guard {
                let c = self.one(g)?;
                let (ok, fail) = (self.new_block(), self.new_block());
                self.branch(c, ok, fail);
                self.enter(fail);
                self.release_owned(self.owned.len() - 1);
                self.jump(next);
                self.enter(ok);
            }
            self.seal(next);
            let ctx = LoopCtx { label: label.clone(), brk: end, cont: None, breakable: true, depth };
            self.loops.push(ctx);
            self.block(&case.body)?;
            self.loops.pop();
            self.pop_scope()?;
            self.jump(end);
            self.switch_to(next);
        }
        // The front end checked that the cases are exhaustive.
        self.terminate(Terminator::Unreachable);
        self.enter(end);
        self.pop_scope()
    }

    /// Continues in a fresh block when `vals` (of type `t`) match `p`;
    /// branches to `fail` otherwise.
    fn pattern(&mut self, p: &'a Pattern, vals: &[Value], t: Type, fail: BlockId) -> Result<()> {
        let c = match &p.kind {
            PatternKind::Wildcard | PatternKind::Bind { .. } => return Ok(()),
            PatternKind::Expr(e) => {
                let v = self.expr(e)?;
                let eq = self.equal(t, vals, &v, p.span)?;
                self.release(&v);
                eq
            }
            PatternKind::Range { lo, hi, inclusive } => {
                let op = if *inclusive { BinOp::Le } else { BinOp::Lt };
                let mut both = None;
                for (b, op) in [(lo, BinOp::Ge), (hi, op)] {
                    if b.is_no_bound() {
                        continue;
                    }
                    let v = self.one(b)?;
                    let test = self.compare(op, t, vals[0], v);
                    self.release(&[v]);
                    both = Some(match both {
                        Some(a) => self.emit(Type::Bool, Op::Binary(BinOp::And, a, test)),
                        None => test,
                    });
                }
                both.expect("a range with a bound")
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let tag = self.int(*idx as i128);
                let c = self.emit(Type::Bool, Op::Binary(BinOp::Eq, vals[0], tag));
                let ok = self.new_block();
                self.branch(c, ok, fail);
                self.enter(ok);
                let (vals, mut at) = self.case_payload(*id, *idx, vals);
                let payload = &self.cx.info(*id).cases[*idx].payload;
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let pt = payload[k].1;
                    let n = self.cx.count(pt);
                    self.pattern(sp, &vals[at..at + n], pt, fail)?;
                    at += n;
                }
                return Ok(());
            }
            PatternKind::EnumCase { resolved: None, .. } => return Err(unsupported(p.span, "this pattern")),
            PatternKind::OptionalSome(sub) => {
                let ok = self.new_block();
                let (has, payload) = self.opt_parts(t, vals);
                self.branch(has, ok, fail);
                self.enter(ok);
                return self.pattern(sub, &payload, t.optional_inner().unwrap(), fail);
            }
            PatternKind::Cast(sub, _, [_, to]) => {
                let is = self.cast_test(vals, t, *to, p.span)?;
                let ok = self.new_block();
                self.branch(is, ok, fail);
                self.enter(ok);
                let vals = self.cast_value(vals, t, *to);
                return self.pattern(sub, &vals, *to, fail);
            }
            PatternKind::OptionalNone => {
                let has = self.opt_has(t, vals);
                self.emit(Type::Bool, Op::Unary(UnaryOp::Not, has))
            }
            PatternKind::Tuple(elems) => {
                for (k, (sp, (_, et))) in elems.iter().zip(t.tuple_elems().unwrap()).enumerate() {
                    let at = self.cx.tuple_offset(t, k);
                    let n = self.cx.count(et);
                    self.pattern(sp, &vals[at..at + n], et, fail)?;
                }
                return Ok(());
            }
        };
        let ok = self.new_block();
        self.branch(c, ok, fail);
        self.enter(ok);
        Ok(())
    }

    /// Binds the names in `p` to (borrowed) parts of `vals`, adding them
    /// to `bound`.
    fn bind_pattern(&mut self, p: &'a Pattern, vals: &[Value], t: Type, bound: &mut Vec<String>) -> Result<()> {
        match &p.kind {
            PatternKind::Bind { name, ty, .. } => {
                if !self.cx.globals.contains_key(name) {
                    self.declare(name, *ty, p.span)?;
                }
                self.write_var(name, vals.to_vec());
                bound.push(name.clone());
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let (vals, mut at) = self.case_payload(*id, *idx, vals);
                let payload = &self.cx.info(*id).cases[*idx].payload;
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let pt = payload[k].1;
                    let n = self.cx.count(pt);
                    self.bind_pattern(sp, &vals[at..at + n], pt, bound)?;
                    at += n;
                }
            }
            PatternKind::Cast(sub, _, [_, to]) => {
                let vals = self.cast_value(vals, t, *to);
                self.bind_pattern(sub, &vals, *to, bound)?
            }
            PatternKind::OptionalSome(sub) => {
                self.bind_pattern(sub, Self::opt_payload(t, vals), t.optional_inner().unwrap(), bound)?
            }
            PatternKind::Tuple(elems) => {
                for (k, (sp, (_, et))) in elems.iter().zip(t.tuple_elems().unwrap()).enumerate() {
                    let at = self.cx.tuple_offset(t, k);
                    let n = self.cx.count(et);
                    self.bind_pattern(sp, &vals[at..at + n], et, bound)?;
                }
            }
            _ => {}
        }
        Ok(())
    }

    // ---- printing -------------------------------------------------------

    fn print(&mut self, args: &'a [Arg]) -> Result<()> {
        let mut sep = " ".to_string();
        let mut term = "\n".to_string();
        let mut values = Vec::new();
        for a in args {
            match a.label.as_deref() {
                Some(l @ ("separator" | "terminator")) => {
                    let s = literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed print separators"))?;
                    if l == "separator" {
                        sep = s;
                    } else {
                        term = s;
                    }
                }
                _ => values.push(&a.value),
            }
        }
        // Swift evaluates every argument (and builds interpolated strings)
        // before printing anything.
        let mut parts: Vec<PrintPart<'a>> = Vec::new();
        for (i, v) in values.into_iter().enumerate() {
            if i > 0 {
                parts.push((Some(sep.clone()), None));
            }
            self.flatten_print(v, &mut parts)?;
        }
        for (text, value) in &parts {
            if let Some(t) = text {
                self.text(t);
            }
            if let Some((e, v)) = value {
                self.print_leaves(e.ty, v, false, e.span)?;
            }
        }
        self.text(&term);
        for (_, value) in &parts {
            if let Some((_, v)) = value {
                self.release(v);
            }
        }
        Ok(())
    }

    /// Evaluates the values a `print` argument shows, in order, looking
    /// through string interpolation.
    fn flatten_print(&mut self, e: &'a Expr, out: &mut Vec<PrintPart<'a>>) -> Result<()> {
        match &e.kind {
            ExprKind::Str(parts) => {
                for p in parts {
                    match p {
                        InterpPart::Lit(s) => out.push((Some(s.clone()), None)),
                        InterpPart::Expr(x) => self.flatten_print(x, out)?,
                    }
                }
            }
            ExprKind::Paren(inner) => self.flatten_print(inner, out)?,
            _ => {
                let v = self.expr(e)?;
                out.push((None, Some((e, v))));
            }
        }
        Ok(())
    }

    fn text(&mut self, s: &str) {
        if self.sink.is_none() {
            self.emit_void(Op::PrintStr(s.to_string()));
        } else if !s.is_empty() {
            let c = self.emit(Type::String, Op::StrConst(s.to_string()));
            self.append("rt:_tsStrAppend", vec![c]);
        }
    }

    /// Appends to the string being built with runtime function `f`, which
    /// takes the string and `args` and returns the new string.
    fn append(&mut self, f: &str, args: Vec<Value>) {
        let var = self.sink.clone().expect("a string being built");
        let mut all = self.read_var(&var);
        all.extend(args);
        let r = self.emit_call(f, all, &[Type::String]);
        self.write_var(&var, r);
    }

    /// Prints scalar `v`, to stdout or to the string being built.
    fn print_scalar(&mut self, v: Value) {
        if self.sink.is_none() {
            return self.emit_void(Op::Print(v));
        }
        let t = self.types[v.0 as usize];
        match t {
            Type::Bool => {
                let (yes, no) = (
                    self.emit(Type::String, Op::StrConst("true".into())),
                    self.emit(Type::String, Op::StrConst("false".into())),
                );
                let s = self.select(v, yes, no, Type::String);
                self.append("rt:_tsStrAppend", vec![s]);
            }
            Type::Double => self.append("rt:_tsStrAppendDouble", vec![v]),
            Type::Float => self.append("rt:_tsStrAppendFloat", vec![v]),
            _ if t.int_info().is_some_and(|(_, signed)| signed) => {
                let w = if t == Type::Int { v } else { self.emit(Type::Int, Op::Convert(v)) };
                self.append("rt:_tsStrAppendInt", vec![w]);
            }
            _ => {
                let w = if t == Type::UInt64 { v } else { self.emit(Type::UInt64, Op::Convert(v)) };
                self.append("rt:_tsStrAppendUInt", vec![w]);
            }
        }
    }

    /// Prints the address `v` to the string being built.
    fn print_address(&mut self, v: Value) {
        self.text("0x");
        for k in (0..16).rev() {
            let number = |b: &mut Self, n: i64| b.constant(Type::Int, Const::Int(n.into()));
            let (by, low) = (number(self, 4 * k), number(self, 15));
            let high = self.emit(Type::Int, Op::Binary(BinOp::MShr, v, by));
            let digit = self.emit(Type::Int, Op::Binary(BinOp::BitAnd, high, low));
            // 39 more from `a` on.
            let (six, four) = (number(self, 6), number(self, 4));
            let over = self.emit(Type::Int, Op::Binary(BinOp::WAdd, digit, six));
            let letter = self.emit(Type::Int, Op::Binary(BinOp::MShr, over, four));
            let (gap, zero) = (number(self, 39), number(self, 48));
            let more = self.emit(Type::Int, Op::Binary(BinOp::WMul, letter, gap));
            let from = self.emit(Type::Int, Op::Binary(BinOp::WAdd, digit, zero));
            let all = self.emit(Type::Int, Op::Binary(BinOp::WAdd, from, more));
            let byte = self.emit(Type::UInt8, Op::Truncate(all));
            self.append("rt:_tsStrAppendByte", vec![byte]);
        }
    }

    /// Builds a string by printing to it: `body` prints the parts.
    fn build_string(&mut self, body: impl FnOnce(&mut Self) -> Result<()>) -> Result<Value> {
        let var = format!("$str{}", self.hidden);
        self.hidden += 1;
        self.declare_ty(&var, Type::String);
        let empty = self.constant(Type::String, Const::Int(0));
        self.write_var(&var, vec![empty]);
        let saved = self.sink.replace(var.clone());
        let r = body(self);
        self.sink = saved;
        r?;
        Ok(self.read_var(&var)[0])
    }

    /// Prints the description of a `CustomStringConvertible` value.
    fn print_description(&mut self, t: Type, id: StructId, v: &[Value], nested: bool) {
        let (property, from, shown) = self.cx.checked.shown(id, nested).expect("a description");
        if let Nested::Type(t) = shown {
            let name = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, t);
            return self.text(&name);
        }
        let s = match from {
            crate::sema::Description::Getter(sym) => {
                let name = self.cx.callee_name(sym);
                self.emit_call(&name, v.to_vec(), &[Type::String])[0]
            }
            crate::sema::Description::Field => {
                let info = self.cx.info(id);
                let (idx, _) = info.field(property).expect("checked description");
                let off = self.cx.field_offset(id, idx);
                let s = if matches!(t, Type::Class(_)) {
                    self.emit(Type::String, Op::Load(v[0], CLASS_HEADER + 8 * off as u32))
                } else {
                    v[off]
                };
                self.retain(&[s]);
                s
            }
        };
        if let Nested::Named(name) = shown {
            self.text(&format!("{name}("));
        }
        self.print_string(s, shown == Nested::Quoted);
        if let Nested::Named(_) = shown {
            self.text(")");
        }
        self.release(&[s]);
    }

    /// Prints string `s` (quoted and escaped when `nested`).
    fn print_string(&mut self, s: Value, nested: bool) {
        match (self.sink.is_some(), nested) {
            (false, false) => {
                self.emit_call("rt:_tsWriteString", vec![s], &[]);
            }
            (false, true) => {
                self.emit_call("rt:_tsWriteEscaped", vec![s], &[]);
            }
            (true, false) => self.append("rt:_tsStrAppend", vec![s]),
            (true, true) => self.append("rt:_tsStrAppendEscaped", vec![s]),
        }
    }

    /// Prints the members of an aggregate, `label: value` separated by
    /// commas; `vals` holds their leaves in order.
    fn print_members(&mut self, members: &[(Option<String>, Type)], vals: &[Value], span: Span) -> Result<()> {
        let mut at = 0;
        for (i, (label, t)) in members.iter().enumerate() {
            let mut prefix = if i == 0 { String::new() } else { ", ".into() };
            if let Some(l) = label {
                prefix.push_str(&format!("{l}: "));
            }
            if !prefix.is_empty() {
                self.text(&prefix);
            }
            let n = self.cx.count(*t);
            self.print_leaves(*t, &vals[at..at + n], true, span)?;
            at += n;
        }
        Ok(())
    }

    /// Prints a value the way Swift's `print` does; `nested` values inside
    /// aggregates show their type's module-qualified name.
    fn print_leaves(&mut self, t: Type, v: &[Value], nested: bool, span: Span) -> Result<()> {
        // An enum with `indirect` cases can contain itself: nested, it is
        // printed by a function of its own.
        if let Type::Enum(id) = t
            && nested
            && self.cx.checked.shown(id, true).is_none()
            && self.cx.info(id).cases.iter().any(|c| c.boxed.is_some())
        {
            return self.print_by_function(t, v.to_vec(), span);
        }
        // So does a value of a type that holds an `any P` of a protocol
        // it conforms to, or a dictionary with such values.
        if matches!(t, Type::Existential(_) | Type::Dict(_)) && nested {
            return self.print_by_function(t, v.to_vec(), span);
        }
        self.print_leaves_inline(t, v, nested, span)
    }

    pub(super) fn print_leaves_inline(&mut self, t: Type, v: &[Value], nested: bool, span: Span) -> Result<()> {
        match t {
            _ if scalar(t) => self.print_scalar(v[0]),
            Type::String | Type::Character => self.print_string(v[0], nested),
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) if self.cx.checked.shown(id, nested).is_some() => {
                self.print_description(t, id, v, nested);
            }
            Type::Class(id) => self.print_class_name(id, v[0]),
            Type::Existential(_) => self.print_existential(t, v, nested, span)?,
            Type::Struct(id) => {
                let info = self.cx.info(id);
                let name = if nested {
                    crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, t)
                } else {
                    crate::codegen_c::unqualified(&info.name).to_string()
                };
                self.text(&format!("{name}("));
                let members: Vec<(Option<String>, Type)> =
                    info.fields.iter().map(|f| (Some(f.name.clone()), f.ty)).collect();
                self.print_members(&members, v, span)?;
                self.text(")");
            }
            Type::Tuple(_) => {
                self.text("(");
                self.print_members(&t.tuple_elems().unwrap(), v, span)?;
                self.text(")");
            }
            Type::Optional(_) => {
                let inner = t.optional_inner().unwrap();
                let (some, none, end) = (self.new_block(), self.new_block(), self.new_block());
                let (has, payload) = self.opt_parts(t, v);
                self.branch(has, some, none);
                self.enter(none);
                self.text("nil");
                self.jump(end);
                self.enter(some);
                self.text("Optional(");
                self.print_leaves(inner, &payload, true, span)?;
                self.text(")");
                self.jump(end);
                self.enter(end);
            }
            Type::Enum(id) => {
                if nested {
                    let q = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, t);
                    self.text(&format!("{q}."));
                }
                let cases = &self.cx.info(id).cases;
                let end = self.new_block();
                for (i, c) in cases.iter().enumerate() {
                    let (yes, no) = (self.new_block(), self.new_block());
                    let tag = self.int(i as i128);
                    let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, v[0], tag));
                    self.branch(is, yes, no);
                    self.enter(yes);
                    self.text(&c.name);
                    if !c.payload.is_empty() {
                        self.text(if c.has_parens() { "(" } else { "" });
                        let (v, at) = self.case_payload(id, i, v);
                        let n: usize = c.payload.iter().map(|p| self.cx.count(p.1)).sum();
                        self.print_members(&c.payload, &v[at..at + n], span)?;
                        self.text(if c.has_parens() { ")" } else { "" });
                    }
                    self.jump(end);
                    self.enter(no);
                }
                self.terminate(Terminator::Unreachable);
                self.enter(end);
            }
            Type::Void => self.text("()"),
            Type::Func(_) => self.text("(Function)"),
            Type::Pointer(_) => {
                let typed = t.pointer_info().is_some_and(|(of, _)| of != Type::Void);
                let at = if typed { self.typed_to_c(v[0])[0] } else { v[0] };
                if self.sink.is_some() {
                    self.print_address(at);
                    return Ok(());
                }
                let digits = self.build_string(|b| {
                    b.print_address(at);
                    Ok(())
                })?;
                self.print_string(digits, false);
                self.release(&[digits]);
            }
            Type::Array(_) => self.print_array(t, v[0], span)?,
            Type::Dict(_) => self.print_dict(t, v[0], span)?,
            _ => return Err(unsupported(span, &format!("printing values of type '{t}'"))),
        }
        Ok(())
    }

    // ---- expressions ----------------------------------------------------

    /// A scalar expression's value.
    /// `p ± i` elements, wrapping.
    fn pointer_offset(&mut self, pt: Type, p: Value, i: Value, op: BinOp) -> Value {
        let size = self.cx.pointee_size(pt);
        let n = self.int(size as i128);
        let bytes = self.emit(Type::Int, Op::Binary(BinOp::WMul, i, n));
        self.emit(Type::Int, Op::Binary(op, p, bytes))
    }

    /// The typed pointer for the C address `p`: the native backends turn it
    /// into a linear-memory address (others have one address space).
    fn typed_from_c(&mut self, p: Value) -> Vec<Value> {
        self.emit_call("c:ts_ptr_from_raw", vec![p], &[Type::Int])
    }

    /// The C address of the typed pointer `p`.
    fn typed_to_c(&mut self, p: Value) -> Vec<Value> {
        self.emit_call("c:ts_ptr_to_raw", vec![p], &[Type::Int])
    }

    /// Pointer operations. A block from `allocate` starts with its size,
    /// 8 bytes before the address, for `deallocate`.
    fn pointer_call(&mut self, e: &'a Expr, name: &str, callee: &'a Callee, args: &'a [Arg]) -> Result<Vec<Value>> {
        let recv = match callee {
            Callee::Method(r, ..) if !matches!(r.kind, ExprKind::TypeExpr(_)) => Some(self.one(r)?),
            _ => None,
        };
        let mut vals = Vec::new();
        for a in args {
            vals.push(self.expr(&a.value)?);
        }
        let first = vals.first().and_then(|v| v.first().copied());
        Ok(match (name, recv) {
            ("Ptr.allocate", _) => {
                let n = first.expect("count");
                let zero = self.int(0);
                let ok = self.emit(Type::Bool, Op::Binary(BinOp::Ge, n, zero));
                self.emit_void(Op::Check(
                    ok,
                    "Fatal error: UnsafeMutablePointer.allocate with negative capacity".into(),
                ));
                let size = self.int(self.cx.pointee_size(e.ty) as i128);
                let bytes = self.emit(Type::Int, Op::Binary(BinOp::Mul, n, size));
                let eight = self.int(8);
                let total = self.emit(Type::Int, Op::Binary(BinOp::Add, bytes, eight));
                let base = self.emit_call(ALLOC, vec![total], &[Type::Int])[0];
                self.emit_void(Op::Store(base, total, 0));
                vec![self.emit(Type::Int, Op::Binary(BinOp::WAdd, base, eight))]
            }
            ("Ptr.cast" | "Ptr.bits" | "Ptr.fromBits", _) => vals[0].clone(),
            // Raw pointers are C's addresses; typed ones address linear
            // memory in the native backends: C identity functions whose
            // pointer masks translate between the two.
            ("Ptr.fromRaw", Some(p)) => self.typed_from_c(p),
            ("Ptr.toRaw", _) => self.typed_to_c(first.expect("pointer")),
            ("Ptr.deallocate", Some(p)) => {
                let eight = self.int(8);
                let base = self.emit(Type::Int, Op::Binary(BinOp::WSub, p, eight));
                let total = self.emit(Type::Int, Op::Load(base, 0));
                self.emit_call("rt:_tsFree", vec![base, total], &[]);
                vec![]
            }
            ("Ptr.advanced", Some(p)) => {
                vec![self.pointer_offset(e_recv_ty(callee), p, first.expect("offset"), BinOp::WAdd)]
            }
            ("Ptr.initializeTo", Some(p)) => {
                let place = self.pointee_place(e_recv_ty(callee), p, self.leaf_types(e_recv_ty(callee)));
                self.write_place(&place, vals[0].clone());
                vec![]
            }
            ("Ptr.initialize", Some(p)) => {
                // for i in 0..<count { p[i] = value }
                let (v, n) = (vals[0].clone(), vals[1][0]);
                let zero = self.int(0);
                let ok = self.emit(Type::Bool, Op::Binary(BinOp::Ge, n, zero));
                self.emit_void(Op::Check(
                    ok,
                    "Fatal error: UnsafeMutablePointer.initialize(repeating:count:): negative count".into(),
                ));
                self.hidden += 1;
                let iv = format!("$pi{}", self.hidden);
                self.declare_ty(&iv, Type::Int);
                self.write_var(&iv, vec![zero]);
                let (head, body, exit) = (self.new_block(), self.new_block(), self.new_block());
                self.jump(head);
                self.switch_to(head);
                let i = self.read_var(&iv)[0];
                let more = self.emit(Type::Bool, Op::Binary(BinOp::Lt, i, n));
                self.branch(more, body, exit);
                self.enter(body);
                let at = self.pointer_offset(e_recv_ty(callee), p, i, BinOp::WAdd);
                let place = self.pointee_place(e_recv_ty(callee), at, self.leaf_types(e_recv_ty(callee)));
                self.write_place(&place, v.clone());
                let one = self.int(1);
                let next = self.emit(Type::Int, Op::Binary(BinOp::WAdd, i, one));
                self.write_var(&iv, vec![next]);
                self.jump(head);
                self.seal(head);
                self.enter(exit);
                vec![]
            }
            _ => unreachable!("pointer operation {name}"),
        })
    }

    fn one(&mut self, e: &'a Expr) -> Result<Value> {
        let v = self.expr(e)?;
        match v.as_slice() {
            [x] => Ok(*x),
            _ => Err(unsupported(e.span, &format!("values of type '{}' here", e.ty))),
        }
    }

    /// Evaluates `e` to the leaves of its type.
    fn expr(&mut self, e: &'a Expr) -> Result<Vec<Value>> {
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        Ok(match &e.kind {
            ExprKind::Int(v) if e.ty.is_float() => vec![self.constant(e.ty, Const::Float(*v as f64))],
            ExprKind::Int(v) => vec![self.constant(e.ty, Const::Int(*v))],
            ExprKind::Float(v) => vec![self.constant(e.ty, Const::Float(*v))],
            ExprKind::Bool(v) => vec![self.constant(e.ty, Const::Bool(*v))],
            // A stored property moved out of a noncopyable struct (partial
            // consumption): the instance no longer holds it.
            ExprKind::Consume(x)
                if matches!(&x.kind, ExprKind::Member(base, _, _)
                    if matches!(base.ty, Type::Class(id) if self.cx.info(id).noncopyable)) =>
            {
                let p = self.place(x)?;
                let v = self.read_place(&p);
                let z = self.zeros(&p.tys);
                self.write_place(&p, z);
                self.end_place(&p);
                v
            }
            ExprKind::Consume(x) => {
                // Moving out of storage this function owns clears it;
                // anything else is copied.
                let name = match &x.kind {
                    ExprKind::Name(n) => n.as_str(),
                    _ => "self",
                };
                let owner = if self.is_boxed(name) { closure::box_var(name) } else { name.to_string() };
                if self.var_types.contains_key(name) && self.owned.iter().flatten().any(|v| *v == owner) {
                    let v = self.read_var(name);
                    let tys: Vec<Type> = v.iter().map(|x| self.types[x.0 as usize]).collect();
                    let z = self.zeros(&tys);
                    self.write_var(name, z);
                    v
                } else {
                    self.expr(x)?
                }
            }
            ExprKind::Name(n) if self.var_type(n).is_some() => self.load_var(n),
            ExprKind::SelfRef => self.load_var("self"),
            ExprKind::Paren(inner) | ExprKind::Checked(inner) | ExprKind::Try(_, inner) | ExprKind::Await(inner) => {
                self.expr(inner)?
            }
            ExprKind::Access(x, a) if a.field.is_some() => {
                let obj = self.one(x)?;
                self.access(x, a, Some(obj));
                vec![obj]
            }
            ExprKind::Access(x, a) => {
                self.access(x, a, None);
                self.expr(x)?
            }
            ExprKind::Unary(op, x) => {
                let v = self.one(x)?;
                let op = match op {
                    UnOp::Neg => UnaryOp::Neg,
                    UnOp::Not => UnaryOp::Not,
                    UnOp::BitNot => UnaryOp::BitNot,
                };
                vec![self.emit(e.ty, Op::Unary(op, v))]
            }
            ExprKind::Binary(op @ (BinOp::And | BinOp::Or), l, r) => {
                // Short-circuit: the right side runs only when needed.
                let lv = self.one(l)?;
                let rhs = self.new_block();
                let (join, ps) = self.join_block(&[Type::Bool]);
                let short = Target { block: join, args: vec![lv] };
                let go = Target { block: rhs, args: vec![] };
                let term = if *op == BinOp::And {
                    Terminator::Branch(lv, go, short)
                } else {
                    Terminator::Branch(lv, short, go)
                };
                self.terminate(term);
                self.enter(rhs);
                let rv = self.one(r)?;
                self.jump_with(join, vec![rv]);
                self.enter(join);
                ps
            }
            ExprKind::Binary(op @ (BinOp::Eq | BinOp::Ne), l, r) if !scalar(l.ty) => {
                let lv = self.expr(l)?;
                let rv = self.expr(r)?;
                let nil = matches!(strip(l).kind, ExprKind::Nil) || matches!(strip(r).kind, ExprKind::Nil);
                let eq = if nil && l.ty.optional_inner().is_some() {
                    // Comparing with `nil` only looks at the flag.
                    self.emit(Type::Bool, Op::Binary(BinOp::Eq, lv[0], rv[0]))
                } else {
                    self.equal(l.ty, &lv, &rv, e.span)?
                };
                self.release(&lv);
                self.release(&rv);
                if *op == BinOp::Ne { vec![self.emit(Type::Bool, Op::Unary(UnaryOp::Not, eq))] } else { vec![eq] }
            }
            ExprKind::Binary(op @ (BinOp::Identical | BinOp::NotIdentical), l, r) => {
                // Class references (or optional ones, whose payload is
                // null when they are `nil`) compare as addresses.
                let lv = self.expr(l)?;
                let rv = self.expr(r)?;
                let reference = |t: Type, v: &[Value]| -> Result<Value> {
                    let any = matches!(t.optional_inner().unwrap_or(t), Type::Existential(_));
                    Ok(v[v.len() - if any { 2 } else { 1 }])
                };
                let (a, b) = (reference(l.ty, &lv)?, reference(r.ty, &rv)?);
                let cmp = if *op == BinOp::Identical { BinOp::Eq } else { BinOp::Ne };
                let res = self.emit(Type::Bool, Op::Binary(cmp, a, b));
                self.release(&lv);
                self.release(&rv);
                vec![res]
            }
            ExprKind::Binary(BinOp::Add, l, r) if matches!(l.ty, Type::Array(_)) => {
                let lv = self.one(l)?;
                let rv = self.one(r)?;
                let p = self.append_all(l.ty, lv, rv);
                self.release(&[rv]);
                vec![p]
            }
            ExprKind::Binary(BinOp::Add, l, r) if l.ty == Type::String => {
                let lv = self.one(l)?;
                let rv = self.one(r)?;
                let s = self.emit_call("rt:_tsStrAppend", vec![lv, rv], &[Type::String]);
                self.release(&[rv]);
                s
            }
            ExprKind::Binary(op @ (BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge), l, r)
                if matches!(l.ty, Type::String | Type::Character) =>
            {
                let lv = self.one(l)?;
                let rv = self.one(r)?;
                let res = self.compare(*op, l.ty, lv, rv);
                self.release(&[lv, rv]);
                vec![res]
            }
            ExprKind::Str(parts) => {
                if let Some(text) = literal(e) {
                    if text.is_empty() {
                        vec![self.constant(e.ty, Const::Int(0))]
                    } else {
                        vec![self.emit(e.ty, Op::StrConst(text))]
                    }
                } else {
                    let s = self.build_string(|b| {
                        for p in parts {
                            match p {
                                InterpPart::Lit(text) => b.text(text),
                                InterpPart::Expr(x) => {
                                    // Evaluated with output going to stdout as
                                    // usual, then appended.
                                    let sink = b.sink.take();
                                    let v = b.expr(x);
                                    b.sink = sink;
                                    let v = v?;
                                    b.print_leaves(x.ty, &v, false, x.span)?;
                                    b.release(&v);
                                }
                            }
                        }
                        Ok(())
                    })?;
                    vec![s]
                }
            }
            ExprKind::Member(base, name, _) if base.ty == Type::Character => {
                self.character_member(base, name, e.span)?
            }
            ExprKind::Member(base, name, _) if base.ty == Type::String && name == "count" => {
                let s = self.one(base)?;
                let n = self.emit_call("rt:_tsCharCount", vec![s], &[Type::Int]);
                self.release(&[s]);
                n
            }
            ExprKind::Member(base, name, _) if base.ty == Type::String && (name == "first" || name == "last") => {
                let s = self.one(base)?;
                let n = self.emit_call("rt:_tsStrCount", vec![s], &[Type::Int])[0];
                let zero = self.int(0);
                let has = self.emit(Type::Bool, Op::Binary(BinOp::Gt, n, zero));
                let (join, ps) = self.join_block(&[Type::Bool, Type::Character]);
                let (some, none) = (self.new_block(), self.new_block());
                self.branch(has, some, none);
                self.enter(some);
                let (i, j) = if name == "first" {
                    (zero, self.emit_call("rt:_tsGraphemeEnd", vec![s, zero], &[Type::Int])[0])
                } else {
                    (self.emit_call("rt:_tsLastGrapheme", vec![s], &[Type::Int])[0], n)
                };
                let c = self.emit_call("rt:_tsSubstring", vec![s, i, j], &[Type::Character])[0];
                let yes = self.boolean(true);
                self.jump_with(join, vec![yes, c]);
                self.enter(none);
                let no = self.boolean(false);
                let null = self.constant(Type::Character, Const::Int(0));
                self.jump_with(join, vec![no, null]);
                self.enter(join);
                self.release(&[s]);
                ps
            }
            ExprKind::Member(base, name, _) if base.ty == Type::String && name == "isEmpty" => {
                let s = self.one(base)?;
                let n = self.emit_call("rt:_tsStrCount", vec![s], &[Type::Int])[0];
                self.release(&[s]);
                let zero = self.int(0);
                vec![self.emit(Type::Bool, Op::Binary(BinOp::Eq, n, zero))]
            }
            ExprKind::Binary(op, l, r) if l.ty.pointer_info().is_some() => {
                let a = self.one(l)?;
                let b = self.one(r)?;
                match op {
                    BinOp::Add => vec![self.pointer_offset(l.ty, a, b, BinOp::WAdd)],
                    BinOp::Sub => vec![self.pointer_offset(l.ty, a, b, BinOp::WSub)],
                    _ => vec![self.emit(Type::Bool, Op::Binary(*op, a, b))],
                }
            }
            ExprKind::Member(base, _, _) | ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => {
                let p = self.place(e)?;
                self.read_place(&p)
            }
            ExprKind::Binary(op, l, r) => {
                if !scalar(l.ty) || !scalar(r.ty) {
                    return Err(unsupported(e.span, &format!("operands of type '{}'", l.ty)));
                }
                let lv = self.one(l)?;
                let rv = self.one(r)?;
                vec![self.emit(e.ty, Op::Binary(*op, lv, rv))]
            }
            ExprKind::Ternary(c, a, b) => {
                let cv = self.one(c)?;
                let (ta, tb) = (self.new_block(), self.new_block());
                let (join, ps) = self.join_block(&tys);
                self.branch(cv, ta, tb);
                self.enter(ta);
                let av = self.expr(a)?;
                self.jump_with(join, av);
                self.enter(tb);
                let bv = self.expr(b)?;
                self.jump_with(join, bv);
                self.enter(join);
                ps
            }
            ExprKind::Call { .. } => self.call(e)?,
            ExprKind::ArrayLit(elems) => self.array_literal(e.ty, elems)?,
            ExprKind::DictLit(pairs) => self.dict_literal(e.ty, pairs)?,
            ExprKind::Subscript(base, key) if matches!(base.ty, Type::Dict(_)) => self.dict_get(e, base, key, None)?,
            ExprKind::DictDefault(base, key, dflt) => self.dict_get(e, base, key, Some(dflt))?,
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Dict(_)) => self.dict_member(e, base, name)?,
            ExprKind::Closure(c) => self.closure_value(c)?,
            ExprKind::Upcast(x) => self.expr(x)?,
            ExprKind::Cast { value, kind, target, .. } if matches!(value.ty, Type::Existential(_)) => {
                self.existential_cast(e, value, *kind, *target)?
            }
            ExprKind::Cast { value, kind, target, .. } => self.class_cast(e, value, *kind, *target)?,
            ExprKind::Erase(x) => self.erase(e, x)?,
            ExprKind::FuncRef(symbol) => self.func_ref(symbol),
            ExprKind::Subscript(base, index) if matches!(base.ty, Type::Array(_)) => self.subscript(base, index)?,
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Array(_)) => self.array_member(e, base, name)?,
            ExprKind::Member(base, name, _) if self.cx.field_ownership(base.ty, name) == Ownership::Weak => {
                self.weak_read(base, name, e.ty)?
            }
            ExprKind::Member(..) | ExprKind::TupleField(..) if self.is_place(e) => {
                // Straight from storage, copying only this part.
                let p = self.place(e)?;
                let v = self.read_place(&p);
                self.retain(&v);
                self.end_place(&p);
                v
            }
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Struct(_)) => {
                let Type::Struct(id) = base.ty else { unreachable!() };
                let b = self.expr(base)?;
                let (idx, _) = self.cx.info(id).field(name).expect("checked field");
                let off = self.cx.field_offset(id, idx);
                self.project(&b, off, tys.len())
            }
            ExprKind::TupleField(base, i) => {
                let b = self.expr(base)?;
                let off = self.cx.tuple_offset(base.ty, *i);
                self.project(&b, off, tys.len())
            }
            ExprKind::Tuple(elems) => {
                let mut out = Vec::new();
                for (_, x) in elems {
                    // (`()` holds a call that gives nothing.)
                    if let ExprKind::Call { target: CallTarget::Builtin(b), args, .. } = &x.kind
                        && b == "print"
                    {
                        self.print(args)?;
                        continue;
                    }
                    out.extend(self.expr(x)?);
                }
                out
            }
            ExprKind::EnumLit(id, idx) => self.enum_value(*id, *idx, vec![]),
            // All zeros: no flag, or a null reference.
            ExprKind::Nil => self.zeros(&tys),
            ExprKind::InjectOptional(x) => {
                let v = self.expr(x)?;
                self.opt_some(e.ty, v)
            }
            ExprKind::ForceUnwrap(x) => {
                let v = self.expr(x)?;
                let (has, payload) = self.opt_parts(x.ty, &v);
                self.emit_void(Op::Check(has, NIL_MSG.into()));
                payload
            }
            ExprKind::Coalesce(l, r) => {
                let lv = self.expr(l)?;
                let (some, none) = (self.new_block(), self.new_block());
                let (join, ps) = self.join_block(&tys);
                let (has, payload) = self.opt_parts(l.ty, &lv);
                self.branch(has, some, none);
                self.enter(some);
                let take = if e.ty == l.ty { lv.clone() } else { payload };
                self.jump_with(join, take);
                self.enter(none);
                let rv = self.expr(r)?;
                self.jump_with(join, rv);
                self.enter(join);
                ps
            }
            ExprKind::OptionalEval(inner) => {
                let (exit, ps) = self.join_block(&tys);
                self.chains.push((exit, tys.clone()));
                if let Some(bound) = bound_before_arguments(inner) {
                    // (Its accesses are those of `inner`, which comes again.)
                    let noted = self.accesses.len();
                    let v = self.expr(bound)?;
                    self.accesses.truncate(noted);
                    self.release(&v);
                }
                let v = self.expr(inner)?;
                self.chains.pop();
                let res = if e.ty == Type::Void || inner.ty == e.ty { v } else { self.opt_some(e.ty, v) };
                self.jump_with(exit, res);
                self.enter(exit);
                ps
            }
            ExprKind::BindOptional(x) => {
                let v = self.expr(x)?;
                let (has, payload) = self.opt_parts(x.ty, &v);
                self.leave_chain_unless(has, |_| ());
                payload
            }
            ExprKind::RawValue(x) => {
                let Type::Enum(id) = x.ty else { unreachable!() };
                if !e.ty.is_integer() && e.ty != Type::String {
                    return Err(unsupported(e.span, &format!("raw values of type '{}'", e.ty)));
                }
                let v = self.expr(x)?;
                let (join, ps) = self.join_block(&[e.ty]);
                for (i, c) in self.cx.info(id).cases.iter().enumerate() {
                    let tag = self.int(i as i128);
                    let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, v[0], tag));
                    let (yes, no) = (self.new_block(), self.new_block());
                    self.branch(is, yes, no);
                    self.enter(yes);
                    let r = match &c.raw {
                        Some(crate::sema::RawValue::Int(raw)) => self.constant(e.ty, Const::Int(*raw as i128)),
                        Some(crate::sema::RawValue::Str(t)) if t.is_empty() => self.constant(e.ty, Const::Int(0)),
                        Some(crate::sema::RawValue::Str(t)) => self.emit(e.ty, Op::StrConst(t.clone())),
                        None => unreachable!(),
                    };
                    self.jump_with(join, vec![r]);
                    self.enter(no);
                }
                self.terminate(Terminator::Unreachable);
                self.enter(join);
                ps
            }
            _ => return Err(unsupported(e.span, "this expression")),
        })
    }

    /// Leaves `at..at + n` of an owned value, releasing the rest.
    fn project(&mut self, vals: &[Value], at: usize, n: usize) -> Vec<Value> {
        self.release(&vals[..at]);
        self.release(&vals[at + n..]);
        vals[at..at + n].to_vec()
    }

    /// The (borrowed) leaves holding the payload of case `idx` in the
    /// leaves `vals` of an enum value, and where the payload starts among
    /// them: an `indirect` case's payload is loaded from its box.
    fn case_payload(&mut self, id: StructId, idx: usize, vals: &[Value]) -> (Vec<Value>, usize) {
        let at = self.cx.case_offset(id, idx);
        match self.cx.info(id).cases[idx].box_elem() {
            Some(elem) => {
                let zero = self.int(0);
                (self.load_element(vals[at], zero, elem), 0)
            }
            None => (vals.to_vec(), at),
        }
    }

    /// The leaves of case `idx` of enum `id` with the given payload.
    fn enum_value(&mut self, id: StructId, idx: usize, mut payload: Vec<Value>) -> Vec<Value> {
        let case = &self.cx.info(id).cases[idx];
        if let (Some(boxed), Some(elem)) = (case.boxed, case.box_elem()) {
            let one = self.int(1);
            let p = self.new_array(boxed, one);
            let zero = self.int(0);
            self.store_element(p, zero, elem, &payload);
            payload = vec![p];
        }
        let all = self.cx.leaves(Type::Enum(id)).unwrap();
        let start = self.cx.case_offset(id, idx);
        let mut out = vec![self.int(idx as i128)];
        out.extend(self.zeros(&all[1..start]));
        let after = start + payload.len();
        out.extend(payload);
        out.extend(self.zeros(&all[after..]));
        out
    }

    /// `a == b` for values of type `t`.
    fn equal(&mut self, t: Type, a: &[Value], b: &[Value], span: Span) -> Result<Value> {
        if scalar(t) || t.pointer_info().is_some() {
            return Ok(self.emit(Type::Bool, Op::Binary(BinOp::Eq, a[0], b[0])));
        }
        if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = t
            && let Some((Some(sym), _)) = self.cx.checked.operators.get(&id)
        {
            let mut args = a.to_vec();
            args.extend_from_slice(b);
            return Ok(self.emit_call(sym, args, &[Type::Bool])[0]);
        }
        match t {
            Type::Enum(_) => Ok(self.emit(Type::Bool, Op::Binary(BinOp::Eq, a[0], b[0]))),
            Type::Array(_) => self.arrays_equal(t, a[0], b[0], span),
            Type::Dict(_) => self.dicts_equal(t, a[0], b[0], span),
            Type::String | Type::Character => Ok(self.emit_call("rt:_tsStrEq", vec![a[0], b[0]], &[Type::Bool])[0]),
            Type::Optional(_) => {
                // Equal when both are nil, or both have equal payloads.
                let (ha, pa) = self.opt_parts(t, a);
                let (hb, pb) = self.opt_parts(t, b);
                let (join, ps) = self.join_block(&[Type::Bool]);
                let same = self.emit(Type::Bool, Op::Binary(BinOp::Eq, ha, hb));
                let (next, more) = (self.new_block(), self.new_block());
                let f = self.boolean(false);
                self.terminate(Terminator::Branch(
                    same,
                    Target { block: next, args: vec![] },
                    Target { block: join, args: vec![f] },
                ));
                self.enter(next);
                let tr = self.boolean(true);
                self.terminate(Terminator::Branch(
                    ha,
                    Target { block: more, args: vec![] },
                    Target { block: join, args: vec![tr] },
                ));
                self.enter(more);
                let eq = self.equal(t.optional_inner().unwrap(), &pa, &pb, span)?;
                self.jump_with(join, vec![eq]);
                self.enter(join);
                Ok(ps[0])
            }
            Type::Tuple(_) => {
                // Component by component, stopping at the first difference.
                let (join, ps) = self.join_block(&[Type::Bool]);
                let parts: Vec<Type> = t.tuple_elems().unwrap().into_iter().map(|e| e.1).collect();
                let mut at = 0;
                for pt in parts.iter() {
                    let n = self.cx.count(*pt);
                    let eq = self.equal(*pt, &a[at..at + n], &b[at..at + n], span)?;
                    let next = self.new_block();
                    let f = self.boolean(false);
                    self.terminate(Terminator::Branch(
                        eq,
                        Target { block: next, args: vec![] },
                        Target { block: join, args: vec![f] },
                    ));
                    self.enter(next);
                    at += n;
                }
                let tr = self.boolean(true);
                self.jump_with(join, vec![tr]);
                self.enter(join);
                Ok(ps[0])
            }
            _ => Err(unsupported(span, &format!("comparing values of type '{t}'"))),
        }
    }

    /// Evaluates the arguments of a user function call into `call`.
    fn user_args(&mut self, sym: &str, args: &'a [Arg], call: &mut CallArgs) -> Result<()> {
        let owned = self.cx.checked.funcs.get(sym).map(|s| s.owned.clone()).unwrap_or_default();
        let extern_c = self.cx.checked.funcs.get(sym).is_some_and(|s| s.extern_c.is_some());
        // Where the values of `inout` arguments go.
        let mut inouts = Vec::new();
        for (i, a) in args.iter().enumerate() {
            if extern_c && let ExprKind::FuncRef(f) = &strip(&a.value).kind {
                // A C function pointer: the function's own code, which
                // takes C's arguments as they are.
                let addr = self.emit(Type::Int, Op::FuncAddr(f.clone()));
                call.vals.push(addr);
                continue;
            }
            if extern_c && let ExprKind::Closure(c) = &strip(&a.value).kind {
                // A closure that captures nothing, called through a
                // function that takes C's arguments.
                self.closure_value(c)?;
                let mut all = self.cx.c_callbacks.borrow_mut();
                if !all.iter().any(|x| x.symbol == c.symbol) {
                    all.push(c);
                }
                drop(all);
                let addr = self.emit(Type::Int, Op::FuncAddr(closure::c_callback_name(c)));
                call.vals.push(addr);
                continue;
            }
            if let ExprKind::InOut(x) = &a.value.kind {
                // Moved out of its storage, and back in after the call. The
                // access starts after the other arguments are evaluated:
                // they could still change what the storage is in.
                let last = !args[i + 1..]
                    .iter()
                    .any(|b| !crate::codegen_c::is_inout(b) && crate::codegen_c::contains_call(&b.value));
                let p = if last { Some(self.place(x)?) } else { None };
                inouts.push((call.vals.len(), x, p));
            } else {
                let v = self.expr(&a.value)?;
                // A parameter the callee owns takes over the reference.
                if owned.get(i).copied().unwrap_or(false) {
                    let v = self.hand_over(v);
                    call.vals.extend(v);
                } else {
                    call.vals.extend(&v);
                    call.temps.extend(v);
                }
            }
        }
        let mut places = Vec::new();
        for (at, x, p) in inouts {
            let p = match p {
                Some(p) => p,
                None => self.place(x)?,
            };
            places.push((at, p));
        }
        let is_async = self.cx.checked.funcs.get(sym).is_some_and(|s| s.is_async);
        let mut added = 0;
        for (at, p) in places {
            let v = self.read_place(&p);
            if is_async && self.is_shared(&p) {
                self.retain(&v);
            }
            let v = self.hand_over(v);
            let at = at + added;
            added += v.len();
            call.vals.splice(at..at, v);
            call.places.push(p);
        }
        Ok(())
    }

    /// Calls `sym`, writes back `self` and `inout` arguments and releases
    /// the arguments; returns the call's result leaves.
    fn call_user(&mut self, sym: &str, call: CallArgs, span: Span) -> Result<Vec<Value>> {
        let name = self.cx.call_name(sym);
        self.call_user_as(sym, &name, call, span)
    }

    /// Calls the function named `name` with the signature of `sym`.
    fn call_user_as(&mut self, sym: &str, name: &str, mut call: CallArgs, span: Span) -> Result<Vec<Value>> {
        let sig = &self.cx.checked.funcs[sym];
        if sig.extern_c.is_some() && matches!(sig.ret, Type::Struct(_)) {
            // Through the shim, which stores the struct in a scratch block.
            let size = self.cx.c_layout(sig.ret).0;
            let offsets = self.cx.c_memory(sig.ret);
            let total = self.int(size.next_multiple_of(8) as i128);
            let area = self.emit_call(ALLOC, vec![total], &[Type::Int])[0];
            call.vals.push(area);
            self.emit_call(name, call.vals, &[]);
            let tys = self.cx.leaves(sig.ret).expect("C struct");
            let place = Place {
                root: Root::Mem {
                    addr: area,
                    header: 0,
                    keep: None,
                    offsets: Some(offsets),
                    frozen: false,
                    within: None,
                },
                offset: 0,
                tys,
            };
            let res = self.read_place(&place);
            self.emit_call("rt:_tsFree", vec![area, total], &[]);
            self.release(&call.temps);
            return Ok(res);
        }
        let (_, rets) = self.cx.shape(sig, span)?;
        if !sig.captures.is_empty() {
            let mut vals = Vec::new();
            for cap in &sig.captures {
                let var = if cap.boxed { closure::box_var(&cap.name) } else { cap.name.clone() };
                vals.extend(self.read_var(&var));
            }
            vals.append(&mut call.vals);
            call.vals = vals;
        }
        let noted = self.begin_accesses();
        let res = if name.starts_with("c:ts_co_") {
            self.switch_call(name, call.vals, &rets)
        } else {
            self.emit_call(name, call.vals, &rets)
        };
        let n = self.cx.count(sig.ret);
        let mut at = n;
        for p in call.recv.iter().chain(&call.places) {
            let vals = res[at..at + p.len()].to_vec();
            if sig.is_async && self.is_shared(p) {
                self.write_back(p, vals)?;
            } else {
                self.write_place(p, vals);
            }
            at += p.len();
            self.end_place(p);
        }
        self.end_accesses(noted);
        self.release(&call.temps);
        if sig.throws.is_some() {
            self.check_error()?;
        }
        Ok(res[..n].to_vec())
    }

    fn call(&mut self, e: &'a Expr) -> Result<Vec<Value>> {
        let outer = std::mem::take(&mut self.accesses);
        let r = self.call_inner(e);
        self.accesses = outer;
        r
    }

    fn call_inner(&mut self, e: &'a Expr) -> Result<Vec<Value>> {
        let ExprKind::Call { target, args, callee } = &e.kind else { unreachable!() };
        match target {
            CallTarget::Func(sym) => {
                let mut call = CallArgs::default();
                self.user_args(sym, args, &mut call)?;
                self.call_user(sym, call, e.span)
            }
            CallTarget::Method { symbol, mutating } => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let mut call = CallArgs::default();
                if *mutating {
                    // Arguments first, then the in-place access to the receiver.
                    let mut args_call = CallArgs::default();
                    self.user_args(symbol, args, &mut args_call)?;
                    let p = self.place(recv)?;
                    let v = self.read_place(&p);
                    if self.cx.checked.funcs[symbol].is_async && self.is_shared(&p) {
                        self.retain(&v);
                    }
                    call.vals = self.hand_over(v);
                    call.recv = Some(p);
                    call.vals.extend(args_call.vals);
                    call.temps = args_call.temps;
                    call.places = args_call.places;
                } else {
                    let v = self.expr(recv)?;
                    if self.cx.checked.funcs[symbol].consuming_self {
                        call.vals = self.hand_over(v);
                    } else {
                        call.vals.extend(&v);
                        call.temps.extend(v);
                    }
                    self.user_args(symbol, args, &mut call)?;
                }
                let name = self.cx.callee_name(symbol);
                self.call_user_as(symbol, &name, call, e.span)
            }
            CallTarget::Init(id, mapping) => {
                let mut vals = Vec::new();
                for a in args {
                    vals.push(self.expr(&a.value)?);
                }
                let defaults = self.cx.defaults.get(id).cloned().unwrap_or_default();
                // A class's own defaults run before those it inherits.
                let mut order = Vec::new();
                let mut end = mapping.len();
                let mut class = Some(*id);
                while let Some(c) = class {
                    let info = self.cx.info(c);
                    let start = if info.superclass.is_some() { info.own_start } else { 0 };
                    order.extend(start..end);
                    end = start;
                    class = info.superclass;
                }
                let mut parts = vec![Vec::new(); mapping.len()];
                for i in order {
                    parts[i] = match mapping[i] {
                        Some(a) => vals[a].clone(),
                        None => self.expr(defaults[i].expect("field default"))?,
                    };
                }
                let out = parts.concat();
                if self.cx.info(*id).is_class {
                    return Ok(vec![self.new_object(*id, out)]);
                }
                Ok(out)
            }
            CallTarget::EnumCase(id, idx) => {
                let mut payload = Vec::new();
                for a in args {
                    payload.extend(self.expr(&a.value)?);
                }
                Ok(self.enum_value(*id, *idx, payload))
            }
            CallTarget::RawInit(id) => self.raw_init(e, *id, &args[0].value),
            CallTarget::Closure => {
                let Callee::Value(f) = callee else { unreachable!() };
                self.call_value(e, f, args)
            }
            CallTarget::Super(sym) => self.super_call(e, sym, callee, args),
            CallTarget::Witness(slot) => self.witness_call(e, *slot, callee, args),
            CallTarget::Builtin(name) if name.starts_with("Ptr.") => self.pointer_call(e, name, callee, args),
            CallTarget::Builtin(name) if name.starts_with("Array.") => self.array_call(e, name, callee, args),
            CallTarget::Builtin(name) if name.starts_with("String.") => self.string_call(e, name, callee, args),
            CallTarget::Builtin(name) if name.starts_with("Dict.") => self.dict_call(e, name, callee, args),
            CallTarget::Builtin(name)
                if Type::numeric_by_name(name).is_some() && args.len() == 1 && args[0].value.ty == Type::String =>
            {
                self.parse_number(Type::numeric_by_name(name).unwrap(), &args[0].value)
            }
            CallTarget::Builtin(name) if name == "Character" => self.character_from(&args[0].value),
            CallTarget::Builtin(name) if name == "__tsReadFile" => {
                let path = self.one(&args[0].value)?;
                let r = self.emit_call("rt:_tsReadFile", vec![path], &[Type::Bool, Type::String]);
                self.release(&[path]);
                Ok(r)
            }
            CallTarget::Builtin(name) if name == "__tsReadLine" => {
                // `String?`: whether there is a line, and the line.
                let strip = self.one(&args[0].value)?;
                Ok(self.emit_call("rt:_tsReadLine", vec![strip], &[Type::Bool, Type::String]))
            }
            CallTarget::Builtin(name) if name == "__tsGetShared" => {
                let p = self.one(&args[0].value)?;
                let i = self.one(&args[1].value)?;
                let v = self.load_element(p, i, e.ty);
                self.retain(&v);
                self.release(&[p]);
                Ok(v)
            }
            CallTarget::Builtin(name) => self.builtin(e, name, args).map(|v| v.into_iter().collect()),
            _ => Err(unsupported(e.span, "this kind of call")),
        }
    }

    /// `E(rawValue: x)` for an enum with integer raw values.
    fn raw_init(&mut self, e: &Expr, id: StructId, arg: &'a Expr) -> Result<Vec<Value>> {
        let rt = arg.ty;
        if !rt.is_integer() && rt != Type::String {
            return Err(unsupported(e.span, &format!("raw values of type '{rt}'")));
        }
        let raw = self.one(arg)?;
        let tys = self.cx.leaves_at(e.ty, e.span)?;
        let (join, ps) = self.join_block(&tys);
        for (i, c) in self.cx.info(id).cases.iter().enumerate() {
            let is = match &c.raw {
                Some(crate::sema::RawValue::Int(r)) => {
                    let rv = self.constant(rt, Const::Int(*r as i128));
                    self.emit(Type::Bool, Op::Binary(BinOp::Eq, raw, rv))
                }
                Some(crate::sema::RawValue::Str(t)) => {
                    let rv = if t.is_empty() {
                        self.constant(rt, Const::Int(0))
                    } else {
                        self.emit(rt, Op::StrConst(t.clone()))
                    };
                    self.emit_call("rt:_tsStrEq", vec![raw, rv], &[Type::Bool])[0]
                }
                None => unreachable!(),
            };
            let (yes, no) = (self.new_block(), self.new_block());
            self.branch(is, yes, no);
            self.enter(yes);
            let mut v = vec![self.boolean(true)];
            v.extend(self.enum_value(id, i, vec![]));
            self.jump_with(join, v);
            self.enter(no);
        }
        let mut z = vec![self.boolean(false)];
        z.extend(self.zeros(&tys[1..]));
        self.jump_with(join, z);
        self.enter(join);
        self.release(&[raw]);
        Ok(ps)
    }

    /// `l op r` for two numbers or texts of type `t`.
    fn compare(&mut self, op: BinOp, t: Type, l: Value, r: Value) -> Value {
        if !matches!(t, Type::String | Type::Character) {
            return self.emit(Type::Bool, Op::Binary(op, l, r));
        }
        // Everything follows from `<`: a > b is b < a, a <= b is !(b < a).
        let (a, b) = if matches!(op, BinOp::Lt | BinOp::Ge) { (l, r) } else { (r, l) };
        let less = self.emit_call("rt:_tsStrLess", vec![a, b], &[Type::Bool])[0];
        if matches!(op, BinOp::Le | BinOp::Ge) { self.emit(Type::Bool, Op::Unary(UnaryOp::Not, less)) } else { less }
    }

    /// Traps with a computed message.
    fn trap_saying(&mut self, prefix: &str, message: &'a Expr) -> Result<()> {
        let s = self.one(message)?;
        let prefix = self.emit(Type::String, Op::StrConst(prefix.to_string()));
        self.emit_call("rt:_tsTrapSaying", vec![prefix, s], &[]);
        self.terminate(Terminator::Unreachable);
        Ok(())
    }

    fn builtin(&mut self, e: &'a Expr, name: &str, args: &'a [Arg]) -> Result<Option<Value>> {
        let ty = e.ty;
        let message = |i: usize| -> Result<String> {
            match args.get(i) {
                Some(a) => literal(&a.value).ok_or_else(|| unsupported(a.value.span, "computed messages")),
                None => Ok(String::new()),
            }
        };
        let computed = |i: usize| args.get(i).is_some_and(|a| literal(&a.value).is_none());
        match name {
            "precondition" if computed(1) => {
                // The message is only computed if the condition is false.
                let c = self.one(&args[0].value)?;
                let (fail, good) = (self.new_block(), self.new_block());
                self.branch(c, good, fail);
                self.enter(fail);
                self.trap_saying("Precondition failed: ", &args[1].value)?;
                self.enter(good);
                return Ok(None);
            }
            "fatalError" if computed(0) => {
                self.trap_saying("Fatal error: ", &args[0].value)?;
                return Ok(None);
            }
            // `self = value` in a noncopyable struct (see `codegen_c`).
            crate::sema::SWAP_CONTENTS => {
                let obj = self.one(&args[0].value)?;
                let v = self.one(&args[1].value)?;
                let Type::Class(id) = args[0].value.ty else { unreachable!("noncopyable struct") };
                let mut leaves = Vec::new();
                for f in &self.cx.info(id).fields {
                    leaves.extend(self.cx.leaves_at(f.ty, e.span)?);
                }
                let at = |addr| Place {
                    root: Root::Mem {
                        addr,
                        header: CLASS_HEADER,
                        keep: None,
                        offsets: None,
                        frozen: false,
                        within: None,
                    },
                    offset: 0,
                    tys: leaves.clone(),
                };
                let (a, b) = (at(obj), at(v));
                let (x, y) = (self.read_place(&a), self.read_place(&b));
                self.write_place(&a, y);
                self.write_place(&b, x);
                self.release(&[obj, v]);
                return Ok(None);
            }
            "__tsUTF8" => {
                let s = self.one(&args[0].value)?;
                let n = self.emit_call("rt:_tsStrCount", vec![s], &[Type::Int])[0];
                let p = self.new_array(ty, n);
                let header = self.int(array::ITEMS as i128);
                let [to, from] = [p, s].map(|x| self.emit(Type::Int, Op::Binary(BinOp::WAdd, x, header)));
                self.emit_call("rt:_tsCopyBytes", vec![to, from, n], &[]);
                self.release(&[s]);
                return Ok(Some(p));
            }
            "__tsStringFromUTF8" | "__tsStringFromBytes" => {
                let p = self.one(&args[0].value)?;
                let n = self.array_count(p);
                let empty = self.constant(Type::String, Const::Int(0));
                let header = self.int(array::ITEMS as i128);
                let from = self.emit(Type::Int, Op::Binary(BinOp::WAdd, p, header));
                let s = self.emit_call("rt:_tsStrAppendBytes", vec![empty, from, n], &[Type::String])[0];
                let s = match name {
                    "__tsStringFromBytes" => s,
                    _ => self.emit_call("rt:_tsStrRepairUTF8", vec![s], &[Type::String])[0],
                };
                self.release(&[p]);
                return Ok(Some(s));
            }
            "__tsSetShared" => {
                let p = self.one(&args[0].value)?;
                let i = self.one(&args[1].value)?;
                let v = self.expr(&args[2].value)?;
                self.set_shared(p, i, args[0].value.ty.array_elem().unwrap(), &v);
                return Ok(None);
            }
            crate::sema::holds::DROP => {
                let held = self.one(&args[0].value)?;
                return Ok(Some(self.emit_call("rt:_tsAccessDrop", vec![held], &[Type::Int])[0]));
            }
            "__tsHash" => {
                let t = args[0].value.ty;
                let v = self.expr(&args[0].value)?;
                let h = self.hash_key(t, &v, args[0].value.span)?;
                self.release(&v);
                return Ok(Some(h));
            }
            "__tsRawItems" => return Ok(Some(self.one(&args[0].value)?)),
            "__tsRawLoad" | "__tsRawStore" => {
                let p = self.one(&args[0].value)?;
                // The elements are packed: only the offset counts.
                let i = self.one(&args[2].value)?;
                let at = self.emit(Type::Int, Op::Binary(BinOp::WAdd, p, i));
                let r = match args.get(4) {
                    Some(v) => {
                        let v = self.one(&v.value)?;
                        self.emit_void(Op::Store(at, v, array::ITEMS));
                        None
                    }
                    None => Some(self.emit(e.ty, Op::Load(at, array::ITEMS))),
                };
                self.release(&[p]);
                return Ok(r);
            }
            "__tsObjectBits" => {
                let x = self.one(&args[0].value)?;
                let zero = self.int(0);
                let r = self.emit(Type::Int, Op::Binary(BinOp::WAdd, x, zero));
                self.release(&[x]);
                return Ok(Some(r));
            }
            "__tsKept" | "__tsTaken" => {
                let x = self.one(&args[0].value)?;
                let x = self.hand_over(vec![x])[0];
                let zero = self.int(0);
                return Ok(Some(self.emit(e.ty, Op::Binary(BinOp::WAdd, x, zero))));
            }
            "__tsReferences" => {
                let object = self.one(&args[0].value)?;
                return Ok(Some(self.emit(Type::Int, Op::Load(object, 0))));
            }
            "__tsVolatileLoad" | "__tsVolatileStore" => {
                return Err(unsupported(e.span, "memory-mapped registers (they need the C backend)"));
            }
            // A task's coroutine runs `__tsCoEntry(co)`; the C runtime is
            // added to the module's C source.
            "__tsCoSpawn" => {
                let co = self.one(&args[0].value)?;
                let entry = self.cx.checked.co_entry.clone().expect("checked spawn");
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                let f = self.emit(Type::Int, Op::FuncAddr(entry));
                let parallel = self.one(&args[1].value)?;
                self.switch_call("c:ts_co_spawn", vec![f, co, parallel], &[]);
                self.release(&[co]);
                return Ok(None);
            }
            "__tsCoYield" => {
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                return Ok(Some(self.switch_call("c:ts_co_yield", vec![], &[Type::Int])[0]));
            }
            "__tsCoCurrent" | "__tsCoSelf" => {
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                let r = self.emit_call("c:ts_co_current", vec![], &[e.ty]);
                if name == "__tsCoSelf" {
                    self.retain(&r);
                }
                return Ok(Some(r[0]));
            }
            "__tsCoParkFor" => {
                let (obj, ns) = (self.one(&args[0].value)?, self.one(&args[1].value)?);
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                let r = self.switch_call("c:ts_co_park_for", vec![obj, ns], &[Type::Int])[0];
                self.release(&[obj]);
                return Ok(Some(r));
            }
            "__tsCoSleep" => {
                let ns = self.one(&args[0].value)?;
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                return Ok(Some(self.switch_call("c:ts_co_sleep", vec![ns], &[Type::Int])[0]));
            }
            "__tsCoLock" | "__tsCoUnlock" | "__tsCoPark" | "__tsCoWake" => {
                let obj = self.one(&args[0].value)?;
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                let f = crate::coro::KEYED.iter().find(|k| k.0 == name).expect("listed").1;
                let results: &[Type] = if name == "__tsCoPark" { &[Type::Int] } else { &[] };
                let r = if name == "__tsCoPark" {
                    self.switch_call(&format!("c:{f}"), vec![obj], results)
                } else {
                    self.emit_call(&format!("c:{f}"), vec![obj], results)
                };
                self.release(&[obj]);
                return Ok(r.first().copied());
            }
            crate::coro::ACTOR_ENTER | crate::coro::ACTOR_LEAVE => {
                if !self.cx.checked.parallel {
                    return Ok(Some(self.int(0))); // one thread: tasks take turns anyway
                }
                let Type::Class(id) = args[0].value.ty else { unreachable!("an actor") };
                let (field, _) = self.cx.info(id).field(crate::coro::ACTOR_LOCK).expect("an actor's lock");
                let obj = self.one(&args[0].value)?;
                let offset = self.int(CLASS_HEADER as i128 + 8 * self.cx.field_offset(id, field) as i128);
                let lock = self.emit(Type::Int, Op::Binary(BinOp::WAdd, obj, offset));
                let mut results = vec![];
                if name == crate::coro::ACTOR_ENTER {
                    results = self.switch_call("c:ts_co_actor_enter#p.", vec![lock], &[Type::Int]);
                } else {
                    let before = self.one(&args[1].value)?;
                    self.emit_call("c:ts_co_actor_leave#p..", vec![lock, before], &[]);
                }
                self.release(&[obj]);
                return Ok(results.first().copied());
            }
            "__tsMutexLock" | "__tsMutexUnlock" => {
                // Without other threads, it only holds back tasks started meanwhile.
                if self.cx.checked.co_entry.is_none() {
                    return Ok(None);
                }
                self.cx.c_shims.borrow_mut().entry(" coro".into()).or_insert_with(|| crate::coro::CORO_C.into());
                let Type::Class(id) = args[0].value.ty else { unreachable!("a mutex") };
                let (field, _) = self.cx.info(id).field(crate::coro::MUTEX_LOCK).expect("a mutex's lock");
                let obj = self.one(&args[0].value)?;
                let offset = self.int(CLASS_HEADER as i128 + 8 * self.cx.field_offset(id, field) as i128);
                let lock = self.emit(Type::Int, Op::Binary(BinOp::WAdd, obj, offset));
                let c = crate::coro::MUTEX.iter().find(|m| m.0 == name).unwrap().1;
                self.emit_call(&format!("c:{c}#p."), vec![lock], &[]);
                self.release(&[obj]);
                return Ok(None);
            }
            "__tsArgCount" => return Ok(Some(self.emit_call("rt:_tsArgCount", vec![], &[Type::Int])[0])),
            "__tsRandomShared" if self.cx.checked.parallel => {
                return Ok(Some(self.emit_call("c:ts_par_random", vec![], &[Type::UInt64])[0]));
            }
            "__tsRandomShared" => return Ok(Some(self.constant(Type::UInt64, Const::Int(0)))),
            "__tsWallNanos" => return Ok(Some(self.emit(Type::Int, Op::Now(crate::ir::CLOCK_WALL)))),
            "__tsMonotonicNanos" => return Ok(Some(self.emit(Type::Int, Op::Now(crate::ir::CLOCK_MONOTONIC)))),
            "__tsWriteFile" | "__tsFileExists" | "__tsRemoveFile" | "__tsWriteStream" => {
                let mut vals = Vec::new();
                for a in args {
                    vals.push(self.one(&a.value)?);
                }
                let r = self.emit_call(&format!("rt:_{}", &name[2..]), vals.clone(), &[Type::Bool])[0];
                self.release(&vals);
                return Ok(Some(r));
            }
            "__tsArg" => {
                let i = self.one(&args[0].value)?;
                return Ok(Some(self.emit_call("rt:_tsArg", vec![i], &[Type::String])[0]));
            }
            "precondition" => {
                let c = self.one(&args[0].value)?;
                let msg = message(1)?;
                let msg = if msg.is_empty() {
                    "Precondition failed".to_string()
                } else {
                    format!("Precondition failed: {msg}")
                };
                self.emit_void(Op::Check(c, msg));
                return Ok(None);
            }
            "fatalError" => {
                let msg = message(0)?;
                self.terminate(Terminator::Trap(format!("Fatal error: {msg}")));
                return Ok(None);
            }
            "String" if args.len() == 2 => {
                let s = self.one(&args[0].value)?;
                let n = self.one(&args[1].value)?;
                let r = self.emit_call("rt:_tsStrRepeat", vec![s, n], &[Type::String])[0];
                self.release(&[s]);
                return Ok(Some(r));
            }
            "String"
                if args.len() == 1 && args[0].label.is_none() && args[0].value.ty == Type::array(Type::Character) =>
            {
                let p = self.one(&args[0].value)?;
                let s = self.string_from_chars(p)?;
                self.release(&[p]);
                return Ok(Some(s));
            }
            "String" if args.len() == 1 && matches!(args[0].label.as_deref(), None | Some("describing")) => {
                // What `print` would show.
                let x = &args[0].value;
                let v = self.expr(x)?;
                if x.ty == Type::String {
                    return Ok(Some(v[0]));
                }
                let s = self.build_string(|b| b.print_leaves(x.ty, &v, false, x.span))?;
                self.release(&v);
                return Ok(Some(s));
            }
            _ => {}
        }
        if let Some(intrinsic) = self.intrinsic(e, name, args)? {
            return Ok(intrinsic);
        }
        let conv = Type::numeric_by_name(name).is_some();
        let mut vals = Vec::new();
        for a in args {
            if a.label.is_some() && !conv {
                return Err(unsupported(a.value.span, "this argument"));
            }
            if !scalar(a.value.ty) {
                return Err(unsupported(a.value.span, &format!("'{name}' of this argument")));
            }
            vals.push(self.one(&a.value)?);
        }
        if conv {
            return match args[0].label.as_deref() {
                None => Ok(Some(self.emit(ty, Op::Convert(vals[0])))),
                Some("truncatingIfNeeded") => Ok(Some(self.emit(ty, Op::Truncate(vals[0])))),
                Some(l) => Err(unsupported(e.span, &format!("'{name}({l}:)'"))),
            };
        }
        match name {
            "abs" => {
                let x = vals[0];
                let zero = if ty.is_float() { Const::Float(0.0) } else { Const::Int(0) };
                let z = self.emit(ty, Op::Const(zero));
                if ty.is_float() {
                    // `abs` of both zeros is `0.0`, as `0.0 - x` is.
                    let n = self.emit(ty, Op::Binary(BinOp::Sub, z, x));
                    let pos = self.emit(Type::Bool, Op::Binary(BinOp::Gt, x, z));
                    return Ok(Some(self.select(pos, x, n, ty)));
                }
                let neg = self.emit(Type::Bool, Op::Binary(BinOp::Lt, x, z));
                let tn = self.new_block();
                let (join, ps) = self.join_block(&[ty]);
                self.terminate(Terminator::Branch(
                    neg,
                    Target { block: tn, args: vec![] },
                    Target { block: join, args: vec![x] },
                ));
                self.enter(tn);
                let n = self.emit(ty, Op::Unary(UnaryOp::Neg, x));
                self.jump_with(join, vec![n]);
                self.enter(join);
                Ok(Some(ps[0]))
            }
            "min" | "max" if vals.len() == 2 => {
                let (a, b) = (vals[0], vals[1]);
                // The first of two equal numbers for `min`, the second for `max`.
                let op = if name == "min" { BinOp::Lt } else { BinOp::Ge };
                let c = self.emit(Type::Bool, Op::Binary(op, b, a));
                Ok(Some(self.select(c, b, a, ty)))
            }
            _ => Err(unsupported(e.span, &format!("'{name}'"))),
        }
    }

    /// The runtime library's memory intrinsics.
    fn intrinsic(&mut self, e: &'a Expr, name: &str, args: &'a [Arg]) -> Result<Option<Option<Value>>> {
        if !name.starts_with("_ts") {
            return Ok(None);
        }
        let mut vals = Vec::new();
        for a in args {
            vals.push(self.one(&a.value)?);
        }
        Ok(Some(match name {
            "_tsLoad8" | "_tsLoad32" | "_tsLoad64" => Some(self.emit(e.ty, Op::Load(vals[0], 0))),
            "_tsStore8" | "_tsStore32" | "_tsStore64" => {
                self.emit_void(Op::Store(vals[0], vals[1], 0));
                None
            }
            "_tsWrite" => {
                self.emit_void(Op::WriteMem(vals[0], vals[1]));
                None
            }
            "_tsTrapWrite" => {
                self.emit_void(Op::TrapMem(vals[0], vals[1]));
                None
            }
            "_tsStrMoveEnd" if args[0].value.ty == Type::String => {
                self.emit_call("rt:_tsStrMoveEnd", vals.clone(), &[]);
                self.release(&vals[..1]);
                self.release(&vals[2..]);
                None
            }
            "_tsFindCharacter" if args[0].value.ty == Type::String => {
                let r = self.emit_call("rt:_tsFindCharacter", vals.clone(), &[Type::Int])[0];
                self.release(&vals[..1]);
                self.release(&vals[2..]);
                Some(r)
            }
            "_tsStrCount" | "_tsGraphemeEnd" | "_tsGraphemeStart" | "_tsScalarStart" | "_tsSubstring"
            | "_tsCharacterAt" | "_tsStrByteAt"
                if args[0].value.ty == Type::String =>
            {
                let r = self.emit_call(&format!("rt:{name}"), vals.clone(), &[e.ty])[0];
                self.release(&vals[..1]);
                Some(r)
            }
            "_tsDoubleBits" | "_tsFloatBits" | "_tsDoubleFromBits" => Some(self.emit(e.ty, Op::Bitcast(vals[0]))),
            "_tsMemorySize" => Some(self.emit(Type::Int, Op::MemorySize)),
            "_tsRead" => Some(self.emit(Type::Int, Op::ReadMem(vals[0], vals[1]))),
            "_tsArgsSizes" => Some(self.emit(Type::Int, Op::ArgsSizes)),
            "_tsFileOpen" => Some(self.emit(Type::Int, Op::FileOpen(vals[0], vals[1], vals[2]))),
            "_tsFileRead" => Some(self.emit(Type::Int, Op::FileRead(vals[0], vals[1], vals[2]))),
            "_tsFileWrite" => Some(self.emit(Type::Int, Op::FileWrite(vals[0], vals[1], vals[2]))),
            "_tsFileClose" => Some(self.emit(Type::Int, Op::FileClose(vals[0]))),
            "_tsFileRemove" => Some(self.emit(Type::Int, Op::FileRemove(vals[0], vals[1]))),
            "_tsArgsGet" => {
                self.emit_void(Op::ArgsGet(vals[0]));
                None
            }
            "_tsParallel" => Some(self.boolean(self.cx.checked.parallel)),
            "_tsThread" if self.cx.checked.parallel => Some(self.emit(Type::Int, Op::ThreadBase)),
            "_tsThread" => Some(self.int(0)),
            "_tsHeapRefill" => Some(self.emit_call("c:ts_par_refill#p..", vec![vals[0], vals[1]], &[Type::Int])[0]),
            "_tsHeapSpill" => {
                self.emit_call("c:ts_par_spill#p..", vec![vals[0], vals[1]], &[]);
                None
            }
            "_tsHeapFree" => {
                self.emit_call("c:ts_par_free#p...", vec![vals[0], vals[1], vals[2]], &[]);
                None
            }
            "_tsCallTask" => {
                self.emit_void(Op::CallIndirect(vals[0], vec![vals[1]]));
                None
            }
            "_tsCallLess" => Some(self.emit(Type::Bool, Op::CallIndirect(vals[0], vals[1..].to_vec()))),
            "_tsMemoryGrow" => Some(self.emit(Type::Int, Op::MemoryGrow(vals[0]))),
            _ => return Ok(None),
        }))
    }

    /// `c ? a : b` for values already computed, through a join block.
    fn select(&mut self, c: Value, a: Value, b: Value, ty: Type) -> Value {
        let (join, ps) = self.join_block(&[ty]);
        self.terminate(Terminator::Branch(
            c,
            Target { block: join, args: vec![a] },
            Target { block: join, args: vec![b] },
        ));
        self.enter(join);
        ps[0]
    }
}

/// `e` without parentheses.
fn strip(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::Paren(x) => strip(x),
        _ => e,
    }
}

/// The text of a string literal without interpolation.
fn literal(e: &Expr) -> Option<String> {
    match &e.kind {
        ExprKind::Str(parts) => {
            let mut s = String::new();
            for p in parts {
                match p {
                    InterpPart::Lit(l) => s.push_str(l),
                    InterpPart::Expr(_) => return None,
                }
            }
            Some(s)
        }
        _ => None,
    }
}

/// Whether `t` is a typed pointer: an address in linear memory, which the
/// native backends translate to and from C's addresses.
fn typed_pointer(t: Type) -> bool {
    t.pointer_info().is_some_and(|(p, _)| p != Type::Void)
}

/// Whether the assignment target `e` is an element of an array or a
/// dictionary, or part of one.
fn in_array(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Subscript(..) => true,
        ExprKind::Member(x, ..) | ExprKind::Paren(x) | ExprKind::ForceUnwrap(x) => in_array(x),
        _ => crate::sema::definite::children(e).first().is_some_and(|x| in_array(x)),
    }
}
