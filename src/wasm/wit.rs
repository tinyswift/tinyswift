//! The component imports: from the WASI interfaces in `wasi.wit` and the
//! functions a program calls, the instance types to import, the lowered
//! functions and their core signatures.
//!
//! The parser covers the WIT that file uses: `use`, `type`, resources with
//! methods and static functions, records, variants, enums and functions.

use super::component::{Component, name};
use super::encode::{ValType, uleb};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::OnceLock;

/// A value type.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Ty {
    /// A primitive, by its encoding.
    Prim(u8),
    Named(String),
    List(Box<Ty>),
    Option(Box<Ty>),
    Result(Option<Box<Ty>>, Option<Box<Ty>>),
    Tuple(Vec<Ty>),
    Borrow(String),
}

const STRING: u8 = 0x73;

#[derive(Debug)]
enum Def {
    Resource,
    Alias(Ty),
    Record(Vec<(String, Ty)>),
    Variant(Vec<(String, Option<Ty>)>),
    Enum(Vec<String>),
    /// The same type of an earlier interface.
    Use(String),
}

#[derive(Debug)]
struct Function {
    params: Vec<(String, Ty)>,
    result: Option<Ty>,
}

#[derive(Debug)]
struct Interface {
    /// `wasi:io/streams@0.2.0`.
    name: String,
    defs: Vec<(String, Def)>,
    /// Methods are named `[method]resource.name`.
    funcs: Vec<(String, Function)>,
}

/// A core function type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Signature {
    pub params: Vec<ValType>,
    pub results: Vec<ValType>,
}

impl std::fmt::Display for Signature {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let list = |ts: &[ValType]| ts.iter().map(|t| t.name()).collect::<Vec<_>>().join(", ");
        write!(f, "({}) -> ({})", list(&self.params), list(&self.results))
    }
}

/// A function to import: the interface's name and the function's.
#[derive(Clone, Debug)]
pub struct Request {
    pub interface: String,
    pub func: String,
    /// The core function that allocates the memory for a list or string it
    /// returns.
    pub realloc: u32,
}

const DROP: &str = "[resource-drop]";

fn interfaces() -> &'static [Interface] {
    static PARSED: OnceLock<Vec<Interface>> = OnceLock::new();
    PARSED.get_or_init(|| Parser::new(include_str!("wasi.wit")).file())
}

fn interface(n: &str) -> Option<&'static Interface> {
    interfaces().iter().find(|i| i.name == n)
}

// ---- parsing -----------------------------------------------------------------

/// Parses `wasi.wit`, which is part of the compiler: errors are panics.
struct Parser {
    toks: Vec<String>,
    pos: usize,
}

impl Parser {
    fn new(src: &str) -> Self {
        let mut toks: Vec<String> = Vec::new();
        for line in src.lines() {
            let line = line.split("//").next().unwrap_or_default();
            let mut word = String::new();
            for c in line.chars().chain([' ']) {
                if c.is_ascii_alphanumeric() || "-_%".contains(c) {
                    word.push(c);
                    continue;
                }
                if c == '>' && word == "-" {
                    word.clear();
                    toks.push("->".into());
                    continue;
                }
                if !word.is_empty() {
                    toks.push(std::mem::take(&mut word));
                }
                if !c.is_whitespace() {
                    toks.push(c.into());
                }
            }
        }
        Parser { toks, pos: 0 }
    }

    fn peek(&self) -> &str {
        self.toks.get(self.pos).map_or("", |t| t)
    }

    fn next(&mut self) -> String {
        self.pos += 1;
        self.toks[self.pos - 1].clone()
    }

    fn eat(&mut self, t: &str) -> bool {
        let hit = self.peek() == t;
        self.pos += hit as usize;
        hit
    }

    fn expect(&mut self, t: &str) {
        let found = self.next();
        assert_eq!(found, t, "wasi.wit, after {:?}", &self.toks[self.pos.saturating_sub(8)..self.pos - 1]);
    }

    /// Everything up to `end`, joined.
    fn until(&mut self, end: &str) -> String {
        let mut s = String::new();
        while self.peek() != end {
            s.push_str(&self.next());
        }
        s
    }

    /// `item` after `item`, separated by commas, up to `end`.
    fn list<T>(&mut self, end: &str, mut item: impl FnMut(&mut Self) -> T) -> Vec<T> {
        let mut out = Vec::new();
        while !self.eat(end) {
            out.push(item(self));
            if !self.eat(",") {
                self.expect(end);
                break;
            }
        }
        out
    }

    fn file(mut self) -> Vec<Interface> {
        let mut out = Vec::new();
        while self.pos < self.toks.len() {
            self.expect("package");
            let package = self.until("{");
            let (package, version) = package.split_once('@').expect("a package version");
            self.expect("{");
            while self.eat("interface") {
                let n = self.next();
                out.push(self.interface(package, version, &n));
            }
            self.expect("}");
        }
        out
    }

    fn interface(&mut self, package: &str, version: &str, n: &str) -> Interface {
        let mut i = Interface { name: format!("{package}/{n}@{version}"), defs: Vec::new(), funcs: Vec::new() };
        self.expect("{");
        while !self.eat("}") {
            let word = self.next();
            match word.as_str() {
                "use" => {
                    // `poll.{pollable}` or `wasi:io/poll@0.2.0.{pollable}`.
                    let path = self.until("{");
                    let path = path.strip_suffix('.').expect("'.{'");
                    let from =
                        if path.contains('/') { path.to_string() } else { format!("{package}/{path}@{version}") };
                    self.expect("{");
                    for n in self.list("}", |p| p.next()) {
                        i.defs.push((n, Def::Use(from.clone())));
                    }
                    self.expect(";");
                }
                "type" => {
                    let n = self.next();
                    self.expect("=");
                    let t = self.ty();
                    self.expect(";");
                    i.defs.push((n, Def::Alias(t)));
                }
                "record" => {
                    let n = self.next();
                    self.expect("{");
                    let fields = self.list("}", |p| {
                        let f = p.next();
                        p.expect(":");
                        (f, p.ty())
                    });
                    i.defs.push((n, Def::Record(fields)));
                }
                "variant" => {
                    let n = self.next();
                    self.expect("{");
                    let cases = self.list("}", |p| {
                        let c = p.next();
                        let payload = p.eat("(").then(|| {
                            let t = p.ty();
                            p.expect(")");
                            t
                        });
                        (c, payload)
                    });
                    i.defs.push((n, Def::Variant(cases)));
                }
                "enum" => {
                    let n = self.next();
                    self.expect("{");
                    let cases = self.list("}", |p| p.next());
                    i.defs.push((n, Def::Enum(cases)));
                }
                "resource" => {
                    let r = self.next();
                    i.defs.push((r.clone(), Def::Resource));
                    if self.eat(";") {
                        continue;
                    }
                    self.expect("{");
                    while !self.eat("}") {
                        let n = self.next();
                        self.expect(":");
                        let is_static = self.eat("static");
                        let mut f = self.func();
                        if is_static {
                            i.funcs.push((format!("[static]{r}.{n}"), f));
                        } else {
                            f.params.insert(0, ("self".into(), Ty::Borrow(r.clone())));
                            i.funcs.push((format!("[method]{r}.{n}"), f));
                        }
                    }
                }
                n => {
                    self.expect(":");
                    let f = self.func();
                    i.funcs.push((n.to_string(), f));
                }
            }
        }
        i
    }

    fn func(&mut self) -> Function {
        self.expect("func");
        self.expect("(");
        let params = self.list(")", |p| {
            let n = p.next();
            p.expect(":");
            (n, p.ty())
        });
        let result = self.eat("->").then(|| self.ty());
        self.expect(";");
        Function { params, result }
    }

    fn ty(&mut self) -> Ty {
        let t = self.next();
        let prim = match t.as_str() {
            "bool" => 0x7f,
            "s8" => 0x7e,
            "u8" => 0x7d,
            "s16" => 0x7c,
            "u16" => 0x7b,
            "s32" => 0x7a,
            "u32" => 0x79,
            "s64" => 0x78,
            "u64" => 0x77,
            "f32" => 0x76,
            "f64" => 0x75,
            "char" => 0x74,
            "string" => STRING,
            _ => 0,
        };
        if prim != 0 {
            return Ty::Prim(prim);
        }
        match t.as_str() {
            "list" | "option" | "borrow" => {
                self.expect("<");
                let inner = self.ty();
                self.expect(">");
                match (t.as_str(), inner) {
                    ("list", e) => Ty::List(e.into()),
                    ("option", e) => Ty::Option(e.into()),
                    (_, Ty::Named(r)) => Ty::Borrow(r),
                    _ => panic!("wasi.wit: 'borrow' of something else than a resource"),
                }
            }
            "tuple" => {
                self.expect("<");
                Ty::Tuple(self.list(">", |p| p.ty()))
            }
            "result" => {
                if !self.eat("<") {
                    return Ty::Result(None, None);
                }
                let mut sides = self.list(">", |p| if p.eat("_") { None } else { Some(Box::new(p.ty())) }).into_iter();
                Ty::Result(sides.next().flatten(), sides.next().flatten())
            }
            _ => Ty::Named(t),
        }
    }
}

// ---- types -------------------------------------------------------------------

impl Interface {
    fn def(&self, n: &str) -> &Def {
        &self.defs.iter().find(|(d, _)| d == n).unwrap_or_else(|| panic!("wasi.wit: no type '{n}' in {}", self.name)).1
    }

    fn func(&self, n: &str) -> Option<&Function> {
        self.funcs.iter().find(|(f, _)| f == n).map(|(_, f)| f)
    }

    /// The names `t` mentions directly.
    fn names(t: &Ty, out: &mut Vec<String>) {
        match t {
            Ty::Prim(_) => {}
            Ty::Named(n) | Ty::Borrow(n) => out.push(n.clone()),
            Ty::List(e) | Ty::Option(e) => Self::names(e, out),
            Ty::Result(a, b) => a.iter().chain(b).for_each(|t| Self::names(t, out)),
            Ty::Tuple(ts) => ts.iter().for_each(|t| Self::names(t, out)),
        }
    }

    /// The core types that carry a value of type `t`.
    fn flat(&self, t: &Ty) -> Vec<ValType> {
        use ValType::*;
        match t {
            Ty::Prim(0x77 | 0x78) => vec![I64],
            Ty::Prim(0x76) => vec![F32],
            Ty::Prim(0x75) => vec![F64],
            Ty::Prim(STRING) | Ty::List(_) => vec![I32, I32],
            Ty::Prim(_) | Ty::Borrow(_) => vec![I32],
            Ty::Option(e) => self.flat_cases([None, Some(&**e)]),
            Ty::Result(a, b) => self.flat_cases([a.as_deref(), b.as_deref()]),
            Ty::Tuple(ts) => ts.iter().flat_map(|t| self.flat(t)).collect(),
            Ty::Named(n) => match self.def(n) {
                Def::Resource | Def::Enum(_) => vec![I32],
                Def::Alias(t) => self.flat(t),
                Def::Record(fs) => fs.iter().flat_map(|(_, t)| self.flat(t)).collect(),
                Def::Variant(cs) => self.flat_cases(cs.iter().map(|(_, t)| t.as_ref())),
                Def::Use(i) => interface(i).expect("an interface of wasi.wit").flat(t),
            },
        }
    }

    /// A variant: the case's index, then what carries any case's payload.
    fn flat_cases<'a>(&self, cases: impl IntoIterator<Item = Option<&'a Ty>>) -> Vec<ValType> {
        use ValType::*;
        let mut joined: Vec<ValType> = Vec::new();
        for t in cases.into_iter().flatten() {
            for (i, v) in self.flat(t).into_iter().enumerate() {
                match joined.get_mut(i) {
                    None => joined.push(v),
                    Some(j) if *j == v => {}
                    Some(j) => *j = if matches!((*j, v), (I32 | F32, I32 | F32)) { I32 } else { I64 },
                }
            }
        }
        joined.insert(0, I32);
        joined
    }

    /// Whether `t` holds a list or string, whose contents are in memory.
    fn in_memory(&self, t: &Ty) -> bool {
        match t {
            Ty::Prim(p) => *p == STRING,
            Ty::List(_) => true,
            Ty::Borrow(_) => false,
            Ty::Option(e) => self.in_memory(e),
            Ty::Result(a, b) => a.iter().chain(b).any(|t| self.in_memory(t)),
            Ty::Tuple(ts) => ts.iter().any(|t| self.in_memory(t)),
            Ty::Named(n) => match self.def(n) {
                Def::Resource | Def::Enum(_) => false,
                Def::Alias(t) => self.in_memory(t),
                Def::Record(fs) => fs.iter().any(|(_, t)| self.in_memory(t)),
                Def::Variant(cs) => cs.iter().filter_map(|c| c.1.as_ref()).any(|t| self.in_memory(t)),
                Def::Use(i) => interface(i).expect("an interface of wasi.wit").in_memory(t),
            },
        }
    }
}

/// The canonical ABI's limits on flattened parameters and results.
const MAX_FLAT_PARAMS: usize = 16;
const MAX_FLAT_RESULTS: usize = 1;

/// The type of the core function that `func` of `interface_name` is
/// lowered to; `None` when components can't import it.
pub fn signature(interface_name: &str, func: &str) -> Option<Signature> {
    let i = interface(interface_name)?;
    if let Some(r) = func.strip_prefix(DROP) {
        let known = i.defs.iter().any(|(n, d)| n == r && matches!(d, Def::Resource));
        return known.then(|| Signature { params: vec![ValType::I32], results: vec![] });
    }
    let f = i.func(func)?;
    let mut params: Vec<ValType> = f.params.iter().flat_map(|(_, t)| i.flat(t)).collect();
    if params.len() > MAX_FLAT_PARAMS {
        params = vec![ValType::I32];
    }
    let mut results = f.result.as_ref().map(|t| i.flat(t)).unwrap_or_default();
    if results.len() > MAX_FLAT_RESULTS {
        // The result is stored where the last parameter points.
        params.push(ValType::I32);
        results.clear();
    }
    Some(Signature { params, results })
}

/// Whether the host allocates memory for the result of `func`.
pub fn allocates(interface_name: &str, func: &str) -> bool {
    let Some(i) = interface(interface_name) else { return false };
    i.func(func).and_then(|f| f.result.as_ref()).is_some_and(|t| i.in_memory(t))
}

// ---- encoding ----------------------------------------------------------------

/// Imports the interfaces that have the requested functions, with just
/// those functions and the types they need. Lower them with `lower` once
/// the memory exists.
pub struct Imports {
    /// The component's instance of each imported interface.
    instances: HashMap<&'static str, u32>,
    /// The component's type for a resource or other named type, by
    /// interface and name.
    types: HashMap<(&'static str, String), u32>,
}

impl Imports {
    pub fn new(c: &mut Component, requests: &[Request]) -> Self {
        let mut funcs: BTreeMap<&str, BTreeSet<&str>> = BTreeMap::new();
        // The types needed of each interface, and those other interfaces
        // (or `resource.drop`) refer to.
        let mut types: HashMap<&str, BTreeSet<String>> = HashMap::new();
        let mut shared: HashMap<&str, BTreeSet<String>> = HashMap::new();
        for r in requests {
            match r.func.strip_prefix(DROP) {
                Some(t) => {
                    types.entry(&r.interface).or_default().insert(t.into());
                    shared.entry(&r.interface).or_default().insert(t.into());
                }
                None => {
                    funcs.entry(&r.interface).or_default().insert(&r.func);
                }
            }
        }
        // Interfaces come after those they use, so going backwards every
        // use of an interface is known by the time it is reached.
        for i in interfaces().iter().rev() {
            let mut todo: Vec<String> = types.remove(i.name.as_str()).unwrap_or_default().into_iter().collect();
            for f in funcs.get(i.name.as_str()).into_iter().flatten() {
                let f = i.func(f).expect("a function of wasi.wit");
                f.params.iter().map(|p| &p.1).chain(&f.result).for_each(|t| Interface::names(t, &mut todo));
            }
            let mut needed = BTreeSet::new();
            while let Some(n) = todo.pop() {
                if !needed.insert(n.clone()) {
                    continue;
                }
                match i.def(&n) {
                    Def::Resource | Def::Enum(_) => {}
                    Def::Alias(t) => Interface::names(t, &mut todo),
                    Def::Record(fs) => fs.iter().for_each(|(_, t)| Interface::names(t, &mut todo)),
                    Def::Variant(cs) => {
                        cs.iter().filter_map(|c| c.1.as_ref()).for_each(|t| Interface::names(t, &mut todo))
                    }
                    Def::Use(from) => {
                        types.entry(from).or_default().insert(n.clone());
                        shared.entry(from).or_default().insert(n);
                    }
                }
            }
            if !needed.is_empty() {
                types.insert(&i.name, needed);
            }
        }
        let mut imports = Imports { instances: HashMap::new(), types: HashMap::new() };
        for i in interfaces() {
            let (fs, ts) = (funcs.get(i.name.as_str()), types.get(i.name.as_str()));
            if fs.is_none() && ts.is_none() {
                continue;
            }
            let mut e = InstanceType {
                interface: i,
                body: Vec::new(),
                decls: 0,
                types: 0,
                named: HashMap::new(),
                anonymous: HashMap::new(),
            };
            for (n, d) in i.defs.iter().filter(|(n, _)| ts.is_some_and(|ts| ts.contains(n))) {
                e.define(n, d, &imports.types);
            }
            for f in fs.into_iter().flatten() {
                e.func(f);
            }
            let mut t = vec![0x42];
            uleb(&mut t, e.decls);
            t.extend(e.body);
            let ty = c.types(1, t);
            let instance = c.import(&i.name, ty);
            imports.instances.insert(&i.name, instance);
            for n in shared.get(i.name.as_str()).into_iter().flatten() {
                let ty = c.alias_type(instance, n);
                imports.types.insert((&i.name, n.clone()), ty);
            }
        }
        imports
    }

    /// Lowers the requested functions, with the component's core memory 0;
    /// returns the index of each one's core function.
    pub fn lower(&self, c: &mut Component, requests: &[Request]) -> Vec<u32> {
        let mut s = Vec::new();
        for r in requests {
            let i = interface(&r.interface).expect("an interface of wasi.wit");
            if let Some(t) = r.func.strip_prefix(DROP) {
                s.push(0x03); // resource.drop
                uleb(&mut s, self.types[&(i.name.as_str(), t.to_string())] as u64);
                continue;
            }
            let func = c.alias_func(self.instances[i.name.as_str()], &r.func);
            s.extend([0x01, 0x00]);
            uleb(&mut s, func as u64);
            let f = i.func(&r.func).expect("a function of wasi.wit");
            let sig = signature(&r.interface, &r.func).expect("a function of wasi.wit");
            // The memory holds lists, strings, and results too wide for a
            // core result.
            let wide = f.result.as_ref().is_some_and(|t| i.flat(t).len() > MAX_FLAT_RESULTS);
            let memory = wide || f.params.iter().any(|(_, t)| i.in_memory(t)) || sig.params.len() > MAX_FLAT_PARAMS;
            if allocates(&r.interface, &r.func) {
                s.extend([0x02, 0x03, 0x00, 0x04]); // (memory 0) (realloc f)
                uleb(&mut s, r.realloc as u64);
            } else if memory {
                s.extend([0x01, 0x03, 0x00]); // (memory 0)
            } else {
                s.push(0x00);
            }
        }
        let first = c.canon_core(requests.len() as u32, s);
        (0..requests.len() as u32).map(|k| first + k).collect()
    }
}

/// An instance type being encoded.
struct InstanceType {
    interface: &'static Interface,
    body: Vec<u8>,
    decls: u64,
    types: u32,
    /// The exported type of each name.
    named: HashMap<String, u32>,
    anonymous: HashMap<Ty, u32>,
}

impl InstanceType {
    /// Adds a type and returns its index.
    fn add(&mut self, def: &[u8]) -> u32 {
        self.body.push(0x01);
        self.body.extend_from_slice(def);
        self.decls += 1;
        self.types += 1;
        self.types - 1
    }

    /// `(export "n" (type ...))`: a new type equal to `eq`, or a resource.
    fn export_type(&mut self, n: &str, eq: Option<u32>) {
        self.body.extend([0x04, 0x00]);
        name(&mut self.body, n);
        self.body.push(0x03);
        match eq {
            Some(i) => {
                self.body.push(0x00);
                uleb(&mut self.body, i as u64);
            }
            None => self.body.push(0x01),
        }
        self.decls += 1;
        self.named.insert(n.into(), self.types);
        self.types += 1;
    }

    fn define(&mut self, n: &str, d: &'static Def, outer: &HashMap<(&'static str, String), u32>) {
        let mut def = Vec::new();
        match d {
            Def::Resource => return self.export_type(n, None),
            // Written out where it is used.
            Def::Alias(_) => return,
            Def::Use(from) => {
                // (alias outer 1 (type i))
                self.body.extend([0x02, 0x03, 0x02, 0x01]);
                uleb(&mut self.body, outer[&(from.as_str(), n.to_string())] as u64);
                self.decls += 1;
                self.types += 1;
                return self.export_type(n, Some(self.types - 1));
            }
            Def::Record(fields) => {
                def.push(0x72);
                uleb(&mut def, fields.len() as u64);
                for (f, t) in fields {
                    name(&mut def, f);
                    self.valtype(&mut def, t);
                }
            }
            Def::Variant(cases) => {
                def.push(0x71);
                uleb(&mut def, cases.len() as u64);
                for (c, t) in cases {
                    name(&mut def, c);
                    self.optional(&mut def, t.as_ref());
                    def.push(0x00); // no `refines`
                }
            }
            Def::Enum(cases) => {
                def.push(0x6d);
                uleb(&mut def, cases.len() as u64);
                for c in cases {
                    name(&mut def, c);
                }
            }
        }
        let i = self.add(&def);
        self.export_type(n, Some(i));
    }

    fn func(&mut self, n: &str) {
        let f = self.interface.func(n).expect("a function of wasi.wit");
        let mut def = vec![0x40];
        uleb(&mut def, f.params.len() as u64);
        for (p, t) in &f.params {
            name(&mut def, p);
            self.valtype(&mut def, t);
        }
        match &f.result {
            Some(t) => {
                def.push(0x00);
                self.valtype(&mut def, t);
            }
            None => def.extend([0x01, 0x00]),
        }
        let i = self.add(&def);
        self.body.extend([0x04, 0x00]);
        name(&mut self.body, n);
        self.body.push(0x01);
        uleb(&mut self.body, i as u64);
        self.decls += 1;
    }

    fn optional(&mut self, out: &mut Vec<u8>, t: Option<&'static Ty>) {
        match t {
            Some(t) => {
                out.push(0x01);
                self.valtype(out, t);
            }
            None => out.push(0x00),
        }
    }

    /// Writes a reference to `t` to `out`, after adding the types it
    /// needs. Resources are owned unless borrowed.
    fn valtype(&mut self, out: &mut Vec<u8>, t: &'static Ty) {
        if let Ty::Prim(p) = t {
            return out.push(*p);
        }
        if let Ty::Named(n) = t {
            match self.interface.def(n) {
                Def::Alias(t) => return self.valtype(out, t),
                d if !is_resource(d, n) => return uleb(out, self.named[n] as u64),
                _ => {}
            }
        }
        let i = match self.anonymous.get(t) {
            Some(i) => *i,
            None => {
                let mut def = Vec::new();
                match t {
                    Ty::Named(n) => {
                        def.push(0x69);
                        uleb(&mut def, self.named[n] as u64);
                    }
                    Ty::Borrow(n) => {
                        def.push(0x68);
                        uleb(&mut def, self.named[n] as u64);
                    }
                    Ty::List(e) => {
                        def.push(0x70);
                        self.valtype(&mut def, e);
                    }
                    Ty::Option(e) => {
                        def.push(0x6b);
                        self.valtype(&mut def, e);
                    }
                    Ty::Result(a, b) => {
                        def.push(0x6a);
                        self.optional(&mut def, a.as_deref());
                        self.optional(&mut def, b.as_deref());
                    }
                    Ty::Tuple(ts) => {
                        def.push(0x6f);
                        uleb(&mut def, ts.len() as u64);
                        for t in ts {
                            self.valtype(&mut def, t);
                        }
                    }
                    Ty::Prim(_) => unreachable!(),
                }
                let i = self.add(&def);
                self.anonymous.insert(t.clone(), i);
                i
            }
        };
        uleb(out, i as u64);
    }
}

/// Whether the type named `n`, defined by `d`, is a resource (perhaps of
/// another interface).
fn is_resource(d: &Def, n: &str) -> bool {
    match d {
        Def::Resource => true,
        Def::Use(from) => is_resource(interface(from).expect("an interface of wasi.wit").def(n), n),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ValType::*;

    #[test]
    fn signatures() {
        let sig = |i: &str, f: &str| signature(i, f).map(|s| (s.params, s.results));
        let streams = "wasi:io/streams@0.2.0";
        assert_eq!(sig(streams, "[method]input-stream.read"), Some((vec![I32, I64, I32], vec![])));
        assert_eq!(sig(streams, "[method]output-stream.subscribe"), Some((vec![I32], vec![I32])));
        assert_eq!(sig(streams, "[resource-drop]input-stream"), Some((vec![I32], vec![])));
        assert_eq!(sig("wasi:io/poll@0.2.0", "poll"), Some((vec![I32, I32, I32], vec![])));
        assert_eq!(sig("wasi:cli/exit@0.2.0", "exit"), Some((vec![I32], vec![])));
        assert_eq!(sig("wasi:clocks/monotonic-clock@0.2.0", "now"), Some((vec![], vec![I64])));
        assert_eq!(sig(streams, "[resource-drop]stream-error"), None);
        assert_eq!(sig(streams, "nope"), None);
        assert_eq!(sig("wasi:nope/nope@0.2.0", "poll"), None);
    }

    #[test]
    fn allocation() {
        assert!(allocates("wasi:cli/environment@0.2.0", "get-arguments"));
        assert!(allocates("wasi:cli/environment@0.2.0", "initial-cwd"));
        assert!(!allocates("wasi:io/streams@0.2.0", "[method]output-stream.write"));
    }
}
