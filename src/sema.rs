//! Semantic analysis: name resolution and type checking.
//!
//! On success the AST is annotated in place: every expression gets a type,
//! every variable gets a unique name (so shadowing is trivial for backends),
//! implicit `self` member accesses are made explicit, and every call is
//! resolved to a [`CallTarget`].

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::operators;
use crate::parser::{FAILABLE, GETTER, LAZY, NO_VALUE, STATIC_SETTER};
use crate::places;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

mod access;
mod accumulators;
mod any_collections;
mod assoc;
mod builtin_extensions;
mod callable;
mod casts;
mod codable;
mod collection_values;
mod concurrency;
mod constraints;
mod debugging;
pub(crate) mod definite;
mod dynamic_members;
mod dynamic_self;
mod effects;
mod exclusivity;
mod existentials;
pub(crate) mod extras;
mod forwarding;
mod function_values;
mod generic_bases;
mod generic_defaults;
mod generic_rules;
mod hashing;
pub mod holds;
mod implicit_unwrap;
mod initializers;
mod inout_capture;
pub(crate) mod interpolation;
mod key_paths;
mod library_members;
mod literals;
pub mod magic;
mod members;
mod memory_layout;
mod metatypes;
mod method_values;
mod mirrors;
pub(crate) mod more;
mod moves;
mod nested;
mod opaque;
mod opening;
mod operator_calls;
mod ordering;
mod overloads;
mod own_functions;
mod parallel;
mod pattern_operators;
mod pointer_arguments;
mod protocol_statics;
mod protocols;
mod redeclared;
mod regex_types;
mod same_types;
mod slots;
mod spans;
mod standins;
mod static_choice;
pub mod stdlib;
mod subscripts;
mod substring;
mod super_bounds;
mod super_subscripts;
mod superclasses;
mod throwing;
mod throwing_guards;
mod type_refs;
mod unbound;
mod unneeded;
mod witnesses;
mod write_back;
pub(crate) use codable::NAMES as CODABLE;
pub(crate) use concurrency::ASYNC_SEQUENCES;
pub use existentials::{Req, Witness};
pub(crate) use nested::generic_name;
pub(crate) use protocols::COLLECTIONS;
pub(crate) use standins::replaced;
pub use throwing::witness_throws;

#[derive(Clone, Debug)]
pub struct FuncSig {
    pub name: String,
    pub labels: Vec<Option<String>>,
    pub params: Vec<Type>,
    pub ret: Type,
    /// For members of a type: the type and whether `self` is mutable.
    pub owner: Option<(StructId, bool)>,
    pub kind: FuncKind,
    /// Where its declaration names it (nowhere for a requirement).
    pub decl: Span,
    /// Unique symbol name used by backends.
    pub symbol: String,
    /// Default argument values, one entry per parameter.
    pub defaults: Vec<Option<Expr>>,
    /// Which parameters are `inout`.
    pub inouts: Vec<bool>,
    /// Which parameters are `@escaping` closures.
    pub escaping: Vec<bool>,
    /// The variables of enclosing functions that a local function uses. Its
    /// callers pass them along, in front of the arguments.
    pub captures: Vec<Capture>,
    /// How the arguments of a call are passed.
    pub passing: Vec<Passing>,
    /// `rethrows`: a call throws only when a function argument throws.
    pub rethrows: bool,
    /// Which parameters the callee owns (`consuming` parameters of
    /// noncopyable type): the caller hands over its reference.
    pub owned: Vec<bool>,
    /// A `consuming` method: the callee owns `self`.
    pub consuming_self: bool,
    /// For a throwing function: the type of error it throws (`any Error`
    /// for plain `throws`).
    pub throws: Option<Type>,
    /// `@_extern(c)`: the C function's symbol name.
    pub extern_c: Option<String>,
    pub is_async: bool,
    /// An initializer with a `self.init(...)`, which leaves the
    /// stored properties' defaults to that other initializer.
    pub delegates: bool,
}

impl FuncSig {
    /// Whether a call passes its arguments as they are written.
    fn passes_as_written(&self) -> bool {
        self.passing.iter().all(|p| p.is_as_written())
    }

    /// The parameters' types in the type of the function as a value.
    fn param_types(&self) -> Vec<Type> {
        self.params.iter().zip(&self.inouts).map(|(t, inout)| if *inout { Type::in_out(*t) } else { *t }).collect()
    }

    /// The type of the function as a value.
    fn value_type(&self) -> Type {
        Type::func_effects(self.param_types(), self.ret, self.throws.is_some(), self.is_async).with_error(self.throws)
    }

    pub fn display(&self) -> String {
        match library_members::member_of(&self.name) {
            _ if is_named(&self.name, FAILABLE) => format!("init({})", labels_str(&self.labels)),
            _ if self.name == interpolation::INTERPOLATE => {
                format!("appendInterpolation({})", labels_str(self.labels.get(1..).unwrap_or_default()))
            }
            // Without the receiver.
            Some("init") | None => format!("{}({})", self.name, labels_str(&self.labels)),
            Some(m) => format!("{m}({})", labels_str(self.labels.get(1..).unwrap_or_default())),
        }
    }

    /// `f(_: Int, to: String)`: with the parameter types, to tell overloads apart.
    pub fn display_typed(&self) -> String {
        let params: Vec<String> = self
            .labels
            .iter()
            .zip(&self.params)
            .map(|(l, t)| format!("{}: {t}", l.as_deref().unwrap_or("_")))
            .collect();
        format!("{}({})", self.name, params.join(", "))
    }
}

fn labels_str(labels: &[Option<String>]) -> String {
    labels.iter().map(|l| format!("{}:", l.as_deref().unwrap_or("_"))).collect()
}

#[derive(Clone, Debug)]
pub struct FieldInfo {
    pub name: String,
    pub ty: Type,
    pub mutable: bool,
    pub has_default: bool,
    pub ownership: Ownership,
    /// `weak var x: (any P)?`: that type. The property holds a function that
    /// gives the object while there is one.
    pub weak_any: Option<Type>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum RawValue {
    Int(i64),
    Str(String),
}

#[derive(Clone, Debug)]
pub struct CaseInfo {
    pub name: String,
    pub payload: Vec<(Option<String>, Type)>,
    /// The default values of the payload.
    pub defaults: Vec<Option<Expr>>,
    pub raw: Option<RawValue>,
    /// For an `indirect` case: the payload is stored out of line, as a
    /// one-element array of this type (the payload type, or a tuple of
    /// them), which the back ends unwrap.
    pub boxed: Option<Type>,
}

impl CaseInfo {
    /// Adds the default values that `args` leave out. Whether the arguments
    /// are then those of the case.
    fn fill(&self, args: &mut Vec<Arg>) -> bool {
        let mut all = Vec::new();
        let mut given = args.iter().peekable();
        for ((label, _), default) in self.payload.iter().zip(&self.defaults) {
            match (given.next_if(|a| a.label == *label), default) {
                (Some(a), _) => all.push(a.clone()),
                (None, Some(d)) => all.push(Arg { label: label.clone(), value: d.clone() }),
                (None, None) => return false,
            }
        }
        if given.next().is_some() {
            return false;
        }
        *args = all;
        true
    }

    /// Whether its text has parentheses around the payload: a tuple alone
    /// has its own.
    pub(crate) fn has_parens(&self) -> bool {
        !matches!(self.payload.as_slice(), [] | [(None, Type::Tuple(_) | Type::Void)])
    }

    /// The payload as stored: the box, or the payload's types.
    pub fn stored(&self) -> Vec<Type> {
        match self.boxed {
            Some(b) => vec![b],
            None => self.payload.iter().map(|p| p.1).collect(),
        }
    }

    /// The type of the box's element.
    pub fn box_elem(&self) -> Option<Type> {
        self.boxed.and_then(Type::array_elem)
    }
}

/// A nominal type: a struct (with fields) or an enum (with cases).
#[derive(Clone, Debug)]
pub struct StructInfo {
    pub name: String,
    pub is_enum: bool,
    pub is_class: bool,
    /// `struct S: ~Copyable`. Represented like a class (a counted object,
    /// so that it can have a `deinit`), but with value-type rules: it is
    /// never copied, only moved.
    pub noncopyable: bool,
    pub is_actor: bool,
    pub fields: Vec<FieldInfo>,
    pub cases: Vec<CaseInfo>,
    pub raw_type: Option<Type>,
    /// For a subclass: its direct superclass.
    pub superclass: Option<StructId>,
    /// Inherited stored properties come first in `fields`; the class's own
    /// start at this index.
    pub own_start: usize,
    /// For an instance of a generic type: the template's name and the type
    /// arguments.
    pub type_args: Option<(String, Vec<Type>)>,
    /// The built-in type whose extensions' members this holds (see
    /// `builtin_extensions`).
    pub builtin: Option<Type>,
}

impl StructInfo {
    /// The type of `self` in the members of this type, `id`.
    pub fn self_type(&self, id: StructId) -> Type {
        if let Some(t) = self.builtin {
            t
        } else if self.is_enum {
            Type::Enum(id)
        } else if self.is_class {
            Type::Class(id)
        } else {
            Type::Struct(id)
        }
    }

    pub fn field(&self, name: &str) -> Option<(usize, &FieldInfo)> {
        self.fields.iter().enumerate().find(|(_, f)| f.name == name)
    }

    pub fn case(&self, name: &str) -> Option<(usize, &CaseInfo)> {
        self.cases.iter().enumerate().find(|(_, c)| c.name == name)
    }

    /// Enums without associated values get `==` automatically.
    pub fn is_simple_enum(&self) -> bool {
        self.is_enum && self.cases.iter().all(|c| c.payload.is_empty())
    }
}

/// How `print` gets a `CustomStringConvertible` value's text.
#[derive(Clone, Debug)]
pub enum Description {
    /// A stored `description` property.
    Field,
    /// A computed `description` property: its getter's symbol.
    Getter(String),
}

/// How a library value shows inside another one, where Swift prints its
/// `debugDescription`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Nested {
    /// As anywhere else.
    Plain,
    /// In quotes, as a string.
    Quoted,
    /// As the argument of this name: `Set([1])`.
    Named(&'static str),
    /// As the qualified name of this type: `Swift.Int`.
    Type(Type),
}

/// The symbols of a type's `==` and `<` functions, if it has them.
pub type OperatorSymbols = (Option<String>, Option<String>);

/// Checked program plus the information backends need.
pub struct Checked {
    pub program: Program,
    /// All functions and methods, by symbol.
    pub funcs: HashMap<String, FuncSig>,
    pub structs: Vec<StructInfo>,
    /// Structs ordered so that each comes after the structs it contains.
    pub struct_order: Vec<StructId>,
    /// Global variables (top-level `let`/`var`), by unique name.
    pub globals: Vec<(String, Type)>,
    /// Dynamic dispatch: for each class method symbol that some subclass
    /// overrides, the subclasses whose implementation differs and that
    /// implementation's symbol.
    pub overrides: HashMap<String, Vec<(StructId, String)>>,
    /// Local variables that closures capture by reference: they live in a
    /// heap box shared with the closures.
    pub boxed: HashSet<String>,
    /// For user types that are `Equatable` or `Comparable`: the symbols of
    /// their `==` and `<` functions (used by collections).
    pub operators: HashMap<StructId, OperatorSymbols>,
    /// Structs usable as dictionary keys.
    pub hashable: HashSet<StructId>,
    /// The functions that hash the values of types the backends do not hash
    /// themselves.
    pub hashers: Vec<(Type, String)>,
    /// `CustomStringConvertible` types: how to get their description.
    pub descriptions: HashMap<StructId, Description>,
    /// The same for `CustomDebugStringConvertible` and `debugDescription`.
    pub debug_descriptions: HashMap<StructId, Description>,
    /// Unique names of `inout` parameters (pointers to the caller's storage).
    pub inout_vars: HashSet<String>,
    /// Variables some `consume` moves out of (`self` for a consuming
    /// method's receiver).
    pub moved: HashSet<String>,
    /// Requirements of each `any P` type, in witness table order.
    pub existentials: HashMap<TyId, Vec<Req>>,
    /// Witness tables: how each concrete type satisfies an `any P` type.
    pub witnesses: HashMap<(StructId, TyId), Vec<Witness>>,
    /// `@_expose(wasm)` functions.
    pub wasm_exports: Vec<crate::ir::Export>,
    /// `@_cdecl` functions: (C name, symbol).
    pub c_exports: Vec<(String, String)>,
    /// With `record_types(true)`: the types of names and members in user
    /// code, and of declared variables (for editor hovers).
    pub types: Vec<NamedType>,
    /// The symbol of the library's `__tsCoEntry`, which a task's coroutine
    /// runs, when the program starts tasks on their own stacks.
    pub co_entry: Option<String>,
    /// Whether the program may run tasks on several threads, so that native
    /// code counts references atomically and keeps the runtime's state per
    /// thread. The interpreter and Wasm have one thread and clear it.
    pub parallel: bool,
    /// Whether the program checks some accesses to variables for overlaps
    /// while it runs (`ExprKind::Access`).
    pub tracks_access: bool,
    /// The names of the types that the library declares.
    pub library_types: HashSet<String>,
}

/// What a program says that ends because the `deinit` of an object of `class`
/// left a reference to it.
pub(crate) fn escaped_deinit(class: &str) -> String {
    format!("Object of class {class} deallocated with non-zero retain count")
}

impl Checked {
    /// The deinitializers that run when an object of class `id` goes away,
    /// from the class up to its root superclass.
    pub(crate) fn deinits(&self, id: StructId) -> Vec<&FuncSig> {
        let up = std::iter::successors(Some(id), |c| self.structs[c.0 as usize].superclass);
        let own = |c| self.funcs.values().find(|f| f.kind == FuncKind::Deinit && f.owner.is_some_and(|o| o.0 == c));
        up.filter_map(own).collect()
    }

    /// Where the text of a value of type `id` comes from, inside another
    /// value if `nested`: the name of the property, how to get it, and how it
    /// shows. `None` if the value shows its members.
    pub(crate) fn shown(&self, id: StructId, nested: bool) -> Option<(&'static str, &Description, Nested)> {
        let plain = self.descriptions.get(&id).map(|d| ("description", d));
        let debug = self.debug_descriptions.get(&id).map(|d| ("debugDescription", d));
        let (name, d) = if nested { debug.or(plain) } else { plain.or(debug) }?;
        let how = if nested && name == "description" { self.nested_description(id) } else { Nested::Plain };
        Some((name, d, how))
    }

    /// How the description of `id` shows inside another value.
    pub(crate) fn nested_description(&self, id: StructId) -> Nested {
        let Some(Description::Getter(sym)) = self.descriptions.get(&id) else { return Nested::Plain };
        if !self.funcs.get(sym).is_some_and(|f| stdlib::is_library(f.decl)) {
            return Nested::Plain;
        }
        let StructInfo { name, type_args, .. } = &self.structs[id.0 as usize];
        match name.split('<').next().unwrap_or(name) {
            "Set" => Nested::Named("Set"),
            "ArraySlice" => Nested::Named("ArraySlice"),
            "Range" => Nested::Named("Range"),
            "ClosedRange" => Nested::Named("ClosedRange"),
            "Unicode.Scalar" => Nested::Quoted,
            metatypes::METATYPE => type_args.as_ref().map_or(Nested::Plain, |(_, args)| Nested::Type(args[0])),
            _ => Nested::Plain,
        }
    }

    /// The declared type `t` is, or what holds the members that extensions
    /// add to the built-in type `t`.
    pub(crate) fn member_owner(&self, t: Type) -> Option<StructId> {
        match t {
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => Some(id),
            _ => self.structs.iter().position(|s| s.builtin == Some(t)).map(|i| StructId(i as u32)),
        }
    }

    /// The module that declares the type `name`, in a program with
    /// dependencies.
    pub(crate) fn module_of(&self, name: &str) -> Option<&str> {
        let end = name.find(['.', '<']).unwrap_or(name.len());
        self.program.decl_modules.get(&name[..end]).map(String::as_str)
    }

    /// The program with all tasks on one thread, for the interpreter and
    /// Wasm.
    pub fn one_thread(mut self) -> Checked {
        self.parallel = false;
        self
    }
}

/// The type of something that user code names.
#[derive(Clone, Debug)]
pub struct NamedType {
    /// The name, or expression that ends in it.
    pub span: Span,
    pub name: String,
    pub ty: String,
    /// The type whose member the code is in.
    pub owner: Option<StructId>,
}

impl NamedType {
    fn new(span: Span, name: &str, ty: Type, owner: Option<StructId>) -> NamedType {
        let plain = |s: &str| crate::modules::plain(s).into_owned();
        NamedType { span, name: plain(name), ty: plain(&ty.to_string()), owner }
    }
}

thread_local! {
    static RECORD_TYPES: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Makes `check` record the types of user expressions (`Checked::types`).
pub fn record_types(on: bool) {
    RECORD_TYPES.with(|r| r.set(on));
}

/// A global function: its name, argument labels and parameter types
/// (functions can be overloaded by parameter type).
type FuncKey = (String, Vec<Option<String>>, Vec<Type>);
/// A generic function's name and labels plus its type arguments.
/// A function's argument labels and default argument values.
/// A candidate's argument labels, default arguments and ways to pass
/// arguments.
type Overload = (Vec<Option<String>>, Vec<Option<Expr>>, Vec<Passing>);
type InstanceKey = (String, Vec<Option<String>>, Vec<Type>);
/// A generic instance's function or method, its type arguments and its owner.
type PendingBody = (FuncDecl, HashMap<String, Type>, Option<(StructId, bool)>);
/// For each generic type instance: the template's name and the type arguments.
#[derive(Default)]
struct InstanceArgs {
    of: HashMap<StructId, (String, Vec<Type>)>,
    /// Of every class that has one.
    superclasses: HashMap<StructId, StructId>,
}

impl std::ops::Deref for InstanceArgs {
    type Target = HashMap<StructId, (String, Vec<Type>)>;

    fn deref(&self) -> &Self::Target {
        &self.of
    }
}

impl InstanceArgs {
    /// Whether `t` is a subclass of the class `of`.
    fn inherits(&self, t: Type, of: Type) -> bool {
        let (Type::Class(t), Type::Class(of)) = (t, of) else { return false };
        std::iter::successors(Some(t), |c| self.superclasses.get(c).copied()).any(|c| c == of)
    }
}

type MethodKey = (StructId, String, Vec<Option<String>>);

/// A generic method, with the generic parameters of its type's instance.
type GenericMethod = (FuncDecl, HashMap<String, Type>);

pub fn check(program: Program) -> Result<Checked> {
    check_with(program, false)
}

/// Wraps sequence `e` in `__tsCollect(e)`, an array of its elements.
fn collect_sequence(e: &mut Expr) {
    let span = e.span;
    let seq = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
    let callee = Callee::Name("__tsCollect".into(), span);
    let args = vec![Arg { label: None, value: seq }];
    *e = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
}

/// Replaces each `Checked(x)` in `e` (outside closures) with `x`.
fn strip_checked(e: &mut Expr) {
    if let ExprKind::Checked(inner) = &mut e.kind {
        let inner = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
        *e = inner;
        return;
    }
    moves::for_each_child(e, &mut |c| strip_checked(c));
}

/// The value that `b` ends in, if it is a `t`, where a `return` was
/// likely forgotten.
fn last_value(b: &Block, t: Type) -> Option<Span> {
    match &b.stmts.last()?.kind {
        StmtKind::Expr(e) if e.ty == t => Some(e.span),
        _ => None,
    }
}

/// The associated types of collections, which built-in types have, too.
/// How the message ends for a generic type that holds ever bigger instances
/// of itself.
const TOO_DEEP: &str = "is nested too deeply";
/// How many instances of a generic type the signatures of its own methods
/// make from one, each bigger than the last.
const MAX_GROWTH: usize = 3;
/// How many instances inside twelve or more others a program may have, or
/// inside eight if the type's own members make them.
/// (`extension P { func f() -> any P { c ? A<Self, X>() : A<Self, Y>() } }`
/// makes twice as many at each level.)
const MAX_DEEP: usize = 500;
const COLLECTION_TYPES: [&str; 5] = ["Element", "Iterator", "Index", "SubSequence", "Indices"];

/// Whether checking `e` twice is harmless: no closures, no assignments.
fn plain_expr(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Bool(_)
        | ExprKind::Name(_)
        | ExprKind::SelfRef
        | ExprKind::Checked(_) => true,
        ExprKind::Str(parts) => parts.iter().all(|p| matches!(p, InterpPart::Lit(_))),
        ExprKind::Member(b, _, _)
        | ExprKind::Paren(b)
        | ExprKind::Unary(_, b)
        | ExprKind::ForceUnwrap(b)
        | ExprKind::BindOptional(b) => plain_expr(b),
        ExprKind::Binary(_, a, b) | ExprKind::Subscript(a, b) | ExprKind::Coalesce(a, b) => {
            plain_expr(a) && plain_expr(b)
        }
        ExprKind::Ternary(c, a, b) => plain_expr(c) && plain_expr(a) && plain_expr(b),
        ExprKind::ArrayLit(elems) => elems.iter().all(plain_expr),
        ExprKind::Tuple(elems) => elems.iter().all(|(_, x)| plain_expr(x)),
        ExprKind::DictLit(pairs) => pairs.iter().all(|(k, v)| plain_expr(k) && plain_expr(v)),
        ExprKind::Call { callee: Callee::Name(n, _), .. } if n == crate::parser::KEY_PATH => true,
        ExprKind::Call { callee, args, .. } => {
            let callee_ok = match callee {
                Callee::Name(..) | Callee::ImplicitMember(..) | Callee::Type(_) => true,
                Callee::Method(r, _, _) => plain_expr(r),
                Callee::Value(_) => false,
            };
            callee_ok && args.iter().all(|a| plain_expr(&a.value))
        }
        _ => false,
    }
}

/// Whether the method `name` of a `t` is a library function that takes the
/// receiver, or one of the characters', and doesn't change it.
fn has_text_method(t: Type, name: &str) -> bool {
    match t {
        Type::String => {
            (SEQUENCE_METHODS.contains(&name) && name != "joined")
                || matches!(name, "uppercased" | "lowercased" | "dropFirst" | "dropLast" | "prefix" | "suffix")
                || matches!(name, "starts" | "index" | "distance" | "firstIndex" | "lastIndex" | "replacing" | "split")
                || matches!(name, "trimmingCharacters" | "replacingOccurrences" | "components")
        }
        Type::Character => matches!(name, "uppercased" | "lowercased"),
        _ => {
            t.optional_inner().is_some() && matches!(name, "map" | "flatMap")
                || t.dict_types().is_some() && SEQUENCE_METHODS.contains(&name)
        }
    }
}

/// The array methods a `Sequence` gets by collecting its elements.
const SEQUENCE_METHODS: &[&str] = &[
    "map",
    "filter",
    "reduce",
    "forEach",
    "reversed",
    "sorted",
    "compactMap",
    "flatMap",
    "enumerated",
    "contains",
    "allSatisfy",
    "first",
    "last",
    "min",
    "max",
    "joined",
    "shuffled",
];

/// What the library's functions for arrays do for other sequences, too.
const ARRAY_SEQUENCE_METHODS: &[&str] = &[
    "elementsEqual",
    "starts",
    "lexicographicallyPrecedes",
    "split",
    "prefix",
    "suffix",
    "dropFirst",
    "dropLast",
    "drop",
];

impl Checker {
    /// The `@_cdecl` functions, checked to have a C signature.
    fn c_exports(&self, program: &Program) -> Result<Vec<(String, String)>> {
        let mut out: Vec<(String, String)> = Vec::new();
        for e in &program.cdecls {
            let decls: Vec<&FuncDecl> = program
                .items
                .iter()
                .filter_map(|i| match i {
                    Item::Func(f) if f.name == e.func => Some(f),
                    _ => None,
                })
                .collect();
            if decls.len() > 1 {
                return Err(Diagnostic::error(
                    e.span,
                    format!("'@_cdecl' cannot export overloaded function '{}'", e.func),
                ));
            }
            const PLAIN: &str = "'@_cdecl' functions cannot be generic, throw, be async or take 'inout' parameters";
            // Generic ones aren't functions yet.
            let Some(f) = decls.first() else { return Err(Diagnostic::error(e.span, PLAIN)) };
            let Some(sig) = self.all_sigs.get(&f.symbol) else { continue };
            if !f.generics.is_empty() || sig.throws.is_some() || sig.is_async || sig.inouts.iter().any(|i| *i) {
                return Err(Diagnostic::error(e.span, PLAIN));
            }
            let c_type = |t: Type| is_c_scalar(t) || t.pointer_info().is_some() || self.is_c_struct(t);
            if let Some(t) = sig.params.iter().chain([&sig.ret]).find(|t| !c_type(**t) && **t != Type::Void) {
                return Err(Diagnostic::error(
                    e.span,
                    format!("'@_cdecl' function type '{t}' cannot be represented in C"),
                )
                .with_note("C functions take integers, floating-point numbers, Bool, pointers and structs of those"));
            }
            if out.iter().any(|(n, _)| *n == e.name) {
                return Err(Diagnostic::error(e.span, format!("two '@_cdecl' functions are named '{}'", e.name)));
            }
            out.push((e.name.clone(), f.symbol.clone()));
        }
        Ok(out)
    }

    /// A struct C can have too: its stored properties are C scalars,
    /// pointers or such structs.
    pub fn is_c_struct(&self, t: Type) -> bool {
        let Type::Struct(id) = t else { return false };
        let info = &self.structs[id.0 as usize];
        !info.is_enum
            && !info.is_class
            && info.fields.iter().all(|f| f.ownership == Ownership::Strong && self.is_c_field(f.ty))
    }

    /// Whether a C struct may hold a `t`.
    fn is_c_field(&self, t: Type) -> bool {
        is_c_scalar(t)
            || t.pointer_info().is_some()
            // `UnsafeMutablePointer<T>?`: a pointer that may be NULL.
            || t.optional_inner().is_some_and(|p| p.pointer_info().is_some())
            // A C array (`int32_t v[4]`), as Swift imports it: a tuple.
            || t.tuple_elems().is_some_and(|es| !es.is_empty() && es.iter().all(|(_, e)| self.is_c_field(*e)))
            || self.is_c_struct(t)
    }
}

/// The Levenshtein distance between two names.
fn edit_distance(a: &str, b: &str) -> usize {
    let b: Vec<char> = b.chars().collect();
    let mut row: Vec<usize> = (0..=b.len()).collect();
    for (i, ca) in a.chars().enumerate() {
        let mut prev = row[0];
        row[0] = i + 1;
        for (j, &cb) in b.iter().enumerate() {
            let cur = row[j + 1];
            row[j + 1] = (prev + usize::from(ca != cb)).min(row[j] + 1).min(cur + 1);
            prev = cur;
        }
    }
    row[b.len()]
}

impl Diagnostic {
    /// The note (and, with the constant's `let` keyword, the fix-it) for an
    /// error about changing a constant.
    fn let_to_var(self, let_keyword: Option<&Span>) -> Diagnostic {
        let d = self.with_note("change 'let' to 'var' to make it mutable");
        match let_keyword {
            Some(&k) => d.with_fix("Change 'let' to 'var'", k, "let", "var"),
            None => d,
        }
    }
}

/// A type C has too: integers, floating point and `Bool`.
pub fn is_c_scalar(t: Type) -> bool {
    t.is_numeric() || t == Type::Bool
}

/// Whether C can call a function of type `t` through a pointer: it takes
/// and returns C scalars and raw pointers (optional or not), which every
/// backend passes as C does, and neither throws nor is async.
pub fn is_c_callback(t: Type) -> bool {
    let Some((params, ret)) = t.func_parts() else { return false };
    let raw = |t: Type| t.pointer_info().is_some_and(|(p, _)| p == Type::Void);
    let ok = |t: Type| is_c_scalar(t) || raw(t) || t.optional_inner().is_some_and(raw);
    !t.func_throws() && !t.func_is_async() && params.iter().all(|p| ok(*p)) && (ret == Type::Void || ok(ret))
}

/// C functions taking or returning nullable raw pointers
/// (`UnsafeMutableRawPointer?`, `OpaquePointer?`): each is renamed
/// `__c_<name>` with plain pointer types, and the returned Swift wrappers
/// turn `nil` into C's null pointer and back.
fn nullable_externs(program: &mut Program) -> String {
    fn raw_optional(t: &TypeRef) -> bool {
        matches!(&t.kind, TypeRefKind::Optional(i, _)
            if matches!(&i.kind, TypeRefKind::Name(n)
                if matches!(n.as_str(), "UnsafeMutableRawPointer" | "UnsafeRawPointer" | "OpaquePointer"))
            || typed_optional(t).is_some())
    }
    /// `UnsafeMutablePointer<T>?`: whether it is mutable, and `T`.
    fn typed_optional(t: &TypeRef) -> Option<(bool, &TypeRef)> {
        let TypeRefKind::Optional(i, _) = &t.kind else { return None };
        match &i.kind {
            TypeRefKind::Generic(n, args)
                if args.len() == 1 && (n == "UnsafeMutablePointer" || n == "UnsafePointer") =>
            {
                Some((n == "UnsafeMutablePointer", &args[0]))
            }
            _ => None,
        }
    }
    fn unwrapped(t: &TypeRef) -> TypeRef {
        match &t.kind {
            TypeRefKind::Optional(i, _) if raw_optional(t) => (**i).clone(),
            _ => t.clone(),
        }
    }
    let mut out = String::new();
    for item in &mut program.items {
        let Item::Func(f) = item else { continue };
        if f.extern_c.is_none()
            || !(f.params.iter().any(|p| raw_optional(&p.ty)) || f.ret.as_ref().is_some_and(raw_optional))
        {
            continue;
        }
        let Some(params) = f
            .params
            .iter()
            .enumerate()
            .map(|(i, p)| Some(format!("{} a{i}: {}", p.label.as_deref().unwrap_or("_"), type_refs::type_text(&p.ty)?)))
            .collect::<Option<Vec<String>>>()
        else {
            continue;
        };
        let Some(args) = f
            .params
            .iter()
            .enumerate()
            .map(|(i, p)| {
                if let Some((mutable, t)) = typed_optional(&p.ty) {
                    let null = format!("__tsRawFromBits(0).assumingMemoryBound(to: {}.self)", type_refs::type_text(t)?);
                    Some(if mutable { format!("a{i} ?? {null}") } else { format!("a{i} ?? UnsafePointer({null})") })
                } else if raw_optional(&p.ty) {
                    Some(format!("a{i} ?? __tsRawFromBits(0)"))
                } else {
                    Some(format!("a{i}"))
                }
            })
            .collect::<Option<Vec<String>>>()
        else {
            continue;
        };
        // (What can't be written is no type of C either, which gives an error.)
        if f.ret.as_ref().is_some_and(|r| type_refs::type_text(r).is_none()) {
            for p in &mut f.params {
                p.ty = unwrapped(&p.ty);
            }
            continue;
        }
        let call = format!("__c_{}({})", f.name, args.join(", "));
        let (ret, body) = match &f.ret {
            Some(r) if raw_optional(r) => (
                format!(" -> {}", type_refs::type_text(r).unwrap_or_default()),
                format!(
                    "let p = {call}\n    if Int(bitPattern: {}) == 0 {{\n        return nil\n    }}\n    return p",
                    if typed_optional(r).is_some() { "UnsafeRawPointer(p)" } else { "p" }
                ),
            ),
            Some(r) => (format!(" -> {}", type_refs::type_text(r).unwrap_or_default()), format!("return {call}")),
            None => (String::new(), call),
        };
        out.push_str(&format!("func {}({}){ret} {{\n    {body}\n}}\n\n", f.name, params.join(", ")));
        f.name = format!("__c_{}", f.name);
        for p in &mut f.params {
            p.ty = unwrapped(&p.ty);
        }
        f.ret = f.ret.as_ref().map(unwrapped);
    }
    out
}

/// Type-checks a program; `intrinsics` enables the low-level built-ins the
/// runtime library is written with (`_tsLoad8`, `_tsStore64`, ...).
pub fn check_with(program: Program, intrinsics: bool) -> Result<Checked> {
    let names = program.unavailable.clone();
    let again = (!intrinsics && !program.collections).then(|| program.clone());
    let (known, composites) = (STRUCT_NAMES.with(|n| n.borrow().clone()), composites().len());
    let mut r = check_twice(program, intrinsics);
    if let Some(mut program) = again
        && r.as_ref().is_err_and(|d| is_of_collection(&d.message))
    {
        STRUCT_NAMES.with(|n| *n.borrow_mut() = known);
        COMPOSITES.with(|c| c.borrow_mut().truncate(composites));
        program.collections = true;
        r = check_twice(program, intrinsics);
    }
    r.map_err(|d| crate::unavailable::explain(d, &names))
}

/// Whether a dictionary lacks a member that the library's `Collection` gives
/// it, which is only read for programs that need it.
fn is_of_collection(message: &str) -> bool {
    let Some((t, member)) = message.split_once("' has no member '") else { return false };
    let members = ["startIndex", "endIndex", "index", "indices", "firstIndex", "distance", "formIndex", "remove"];
    t.starts_with("value of type '[") && members.iter().any(|m| member.strip_suffix('\'') == Some(m))
}

fn check_twice(program: Program, intrinsics: bool) -> Result<Checked> {
    let again = (!intrinsics).then(|| program.clone());
    let spare = (!intrinsics && static_choice::possible(&program)).then(|| program.clone());
    let mut copies = Vec::new();
    static_choice::start_opened();
    let mut checked =
        superclasses::check(program, intrinsics, None, &mut copies)?.expect("only the second pass has no result");
    if let Some(mut program) = again
        && nested::inherit_generics(&mut program, false).is_ok()
        && let Some(uses) = standins::add(&mut program)
    {
        // The second pass numbers its types anew.
        let names = STRUCT_NAMES.with(|n| n.borrow().clone());
        let composites = composites().len();
        let r = superclasses::check(program, intrinsics, Some(uses), &mut copies);
        let r = r.map(|_| ()).or_else(standins::unless_gap);
        STRUCT_NAMES.with(|n| n.borrow_mut().clone_from(&names));
        COMPOSITES.with(|c| c.borrow_mut().truncate(composites));
        r?;
        if let Some(spare) = spare
            && let Some(settled) = static_choice::settled(spare, &mut checked)
        {
            match superclasses::check(settled, intrinsics, None, &mut copies) {
                Ok(new) => checked = new.expect("only the second pass has no result"),
                // (A stand-in promised too much.)
                Err(_) => {
                    STRUCT_NAMES.with(|n| *n.borrow_mut() = names);
                    COMPOSITES.with(|c| c.borrow_mut().truncate(composites));
                }
            }
        }
    }
    Ok(checked)
}

/// The Swift source of the library that every program is checked with.
pub fn library_source() -> String {
    stdlib::sources()
}

/// Checks `program`. With `standins`, it passed before and only the uses of
/// its generic declarations are checked, without a result.
fn check_program(
    mut program: Program,
    intrinsics: bool,
    standins: Option<standins::Uses>,
    needed: &[superclasses::Needed],
) -> Result<Option<Checked>> {
    parallel::add_actor_locks(&mut program);
    generic_defaults::split(&mut program);
    let access = access::Access::new(&mut program);
    if !intrinsics {
        redeclared::check(&program, &access)?;
        dynamic_self::check_types(&program.items)?;
        witnesses::adopt_comparisons(&mut program);
    }
    let mut cx = Checker {
        deep_instances: 0,
        access,
        pointer_functions: Default::default(),
        names: HashMap::new(),
        intrinsics,
        foundation: false,
        funcs: HashMap::new(),
        methods: HashMap::new(),
        structs: Vec::new(),
        struct_ids: HashMap::new(),
        scopes: vec![HashMap::new()],
        earlier_clauses: HashSet::new(),
        counter: 0,
        matched: None,
        deferred: HashSet::new(),
        implicit: implicit_unwrap::Implicit::default(),
        write_back: write_back::WriteBack::default(),
        any_setter: false,
        function_subscripts: false,
        getter_methods: false,
        callable_types: false,
        dynamic_members: dynamic_members::any(&program.items),
        class_bounds: super_bounds::any(&program.items),
        path_takers: key_paths::takers(&program.items),
        observed: HashSet::new(),
        direct: Direct::No,
        let_keywords: HashMap::new(),
        ret_ty: None,
        opaque: HashMap::new(),
        existentials: HashMap::new(),
        existentials_pending: HashSet::new(),
        witnesses: HashMap::new(),
        opened_calls: HashMap::new(),
        opened_subscripts: HashMap::new(),
        local_names: HashSet::new(),
        opened_reqs: HashMap::new(),
        widened: HashSet::new(),
        collection_casts: Vec::new(),
        type_decls: HashMap::new(),
        inout_vars: HashSet::new(),
        closure_inouts: HashSet::new(),
        nc_mutating: HashSet::new(),
        class_changers: HashSet::new(),
        throw_ctx: vec![ThrowCtx::TopLevel],
        caught: Vec::new(),
        late_conformances: Vec::new(),
        try_depth: 0,
        assoc_bindings: HashMap::new(),
        assoc_inferring: HashSet::new(),
        sig_owner: None,
        placeholders: HashMap::new(),
        open_args: false,
        opaque_pending: Vec::new(),
        opaque_open: Vec::new(),
        constrained: HashMap::new(),
        opaque_members: HashMap::new(),
        filling: false,
        around: Vec::new(),
        infer_ret: None,
        infer_shape: None,
        self_ctx: None,
        static_ctx: None,
        in_init: false,
        delegates: false,
        unset_at: HashMap::new(),
        unset: None,
        in_defer: false,
        enclosing: None,
        closures: Vec::new(),
        boxed: Boxed::default(),
        statics: HashMap::new(),
        aliases: HashMap::new(),
        generic_aliases: HashMap::new(),
        assoc_names: program
            .items
            .iter()
            .filter_map(|i| if let Item::Protocol(p) = i { Some(&p.assoc) } else { None })
            .flat_map(|a| a.iter().map(|a| a.name.clone()))
            .chain(program.items.iter().filter_map(|i| match i {
                Item::TypeAlias { name, .. } => {
                    let (owner, alias) = name.rsplit_once('.')?;
                    let of_protocol = |i: &Item| matches!(i, Item::Protocol(p) if p.name == owner);
                    program.items.iter().any(of_protocol).then(|| alias.to_string())
                }
                _ => None,
            }))
            .collect(),
        protocol_aliases: HashMap::new(),
        user_classes: HashSet::new(),
        class_types: metatypes::ClassTypes::default(),
        opt_depth: 0,
        declared_span: None,
        globals: Vec::new(),
        all_sigs: HashMap::new(),
        rethrowing: false,
        shown_by_program: interpolation::shows_values(&program.items),
        with_defaults: names_with_defaults(&program.items),
        generic_funcs: HashMap::new(),
        protocol_statics: HashMap::new(),
        hash_wanted: Default::default(),
        hash_seen: HashSet::new(),
        hashers: Vec::new(),
        generic_methods: HashMap::new(),
        generic_overloads: HashMap::new(),
        nil_returns: false,
        skip_nil_returns: false,
        types: Vec::new(),
        library_instances: HashSet::new(),
        record: RECORD_TYPES.with(|r| r.get()),
        optional_result: false,
        capture_aliases: Vec::new(),
        capture_want: None,
        nonescaping_arg: false,
        told_arguments: None,
        inout_copies_next: HashSet::new(),
        inout_copies: HashSet::new(),
        real_self: false,
        method_overloads: HashMap::new(),
        module_overloads: std::mem::take(&mut program.overloads),
        decl_modules: program.decl_modules.clone(),
        operator_names: HashSet::new(),
        type_params: HashMap::new(),
        instances: HashMap::new(),
        pending: Vec::new(),
        unneeded: Default::default(),
        generic_types: HashMap::new(),
        has_nested: false,
        type_instances: HashMap::new(),
        broken_instances: HashMap::new(),
        instance_params: HashMap::new(),
        copies: Vec::new(),
        copy_params: HashMap::new(),
        conditional_copyable: HashMap::new(),
        instance_items: Vec::new(),
        struct_spans: Vec::new(),
        ready: false,
        instance_args: InstanceArgs::default(),
        has_metatypes: false,
        mirrors: HashMap::new(),
        type_ids: Vec::new(),
        protocols: HashMap::new(),
        conformances: HashMap::new(),
        declared_conforms: HashMap::new(),
        type_places: HashMap::new(),
        coded: codable::Coded::new(),
        own_init: HashSet::new(),
        resumed: None,
        member_names: method_values::member_names(&program),
        says_as_any: program.says_as_any,
        has_any: program.any.is_some(),
        alone: None,
        user_types: HashSet::new(),
        synthesized_eq: HashSet::new(),
        synthesized_hash: HashSet::new(),
        pointer_structs: Vec::new(),
        stored: HashMap::new(),
        co_entry: None,
        await_depth: 0,
        async_ctx: vec![true],
        assign_target: false,
        whole_target: None,
        task_closures: HashSet::new(),
        user_task: false,
        proto_ext_members: HashMap::new(),
        conditions: HashMap::new(),
        requirement_types: Vec::new(),
        default_of: HashMap::new(),
        unmet: HashMap::new(),
        payload_enums: HashSet::new(),
        extended_builtins: HashSet::new(),
        extended_generics: HashMap::new(),
        forwarded: HashSet::new(),
        user_span: Span::default(),
        unchecked_sendable: program.unchecked_sendable.iter().map(|(n, _)| n.clone()).collect(),
        sendable_names: program.sendable_names.iter().cloned().collect(),
        final_classes: program.final_classes.iter().map(|(n, _)| n.clone()).collect(),
        nonisolated_spans: program.nonisolated.iter().copied().collect(),
        main_actor_spans: program.main_actor.iter().copied().collect(),
        nonisolated: HashSet::new(),
        required_spans: program.required_inits.iter().copied().collect(),
        convenience_spans: program.convenience_inits.iter().copied().collect(),
        required_inits: HashSet::new(),
        final_members: program.final_members.iter().copied().collect(),
        class_members: program.class_members.iter().copied().collect(),
        overrides_class_members: false,
        copied: dynamic_self::Copied::default(),
        current: None,
        function: None,
        call_at: None,
        places: program.places.clone(),
        given_inits: HashSet::new(),
        async_let_spans: program.async_lets.iter().copied().collect(),
        global_async_lets: Vec::new(),
        in_factory: false,
        direct_init: false,
        opens_init: false,
        dynamic_init: false,
        branch_vars: program.branch_vars.iter().copied().collect(),
        local_types: program.local_types.clone(),
        branch_types: HashMap::new(),
        never_names: HashSet::new(),
        lock_params: HashSet::new(),
        locked_values: HashSet::new(),
        nonisolated_ctx: false,
    };
    if !program.items.iter().any(|i| matches!(i, Item::Protocol(p) if p.name == "Error")) {
        // `Error` is an ordinary protocol without requirements.
        program.items.insert(
            0,
            Item::Protocol(ProtocolDecl {
                name: "Error".into(),
                name_span: Span::default(),
                parents: Vec::new(),
                funcs: Vec::new(),
                props: Vec::new(),
                assoc: Vec::new(),
                primary: Vec::new(),
                wheres: Vec::new(),
            }),
        );
    }
    cx.user_task = program.items.iter().any(|i| match i {
        Item::Struct(s) => s.name == "Task",
        Item::Enum(e) => e.name == "Task",
        _ => false,
    });
    if !cx.intrinsics {
        spans::check_types(&program)?;
    }
    let mut codable = false;
    if !cx.intrinsics {
        codable = stdlib::uses_codable(&program);
        cx.foundation = program.imports.iter().any(|m| m == "Foundation");
        stdlib::add_prelude(&mut program, cx.foundation);
        cx.path_takers = key_paths::takers(&program.items);
    }
    if !cx.user_task && !cx.intrinsics {
        let own = stdlib::own_names(&program);
        stdlib::add_library(&mut program, &own, concurrency::PRELUDE);
        if program.task_locals {
            stdlib::add_library(&mut program, &own, concurrency::TASK_LOCALS);
        }
        if program.async_sequences {
            stdlib::add_library(&mut program, &own, concurrency::PIPES);
        }
    }
    cx.unchecked_sendable.extend(program.unchecked_sendable.iter().map(|(n, _)| n.clone()));
    if !cx.intrinsics {
        let wrappers = nullable_externs(&mut program);
        if !wrappers.is_empty() {
            let own = stdlib::own_names(&program);
            stdlib::add_library(&mut program, &own, &wrappers);
        }
    }
    cx.pointer_functions = pointer_arguments::PointerFunctions::of(&program.items);
    cx.stored = slots::stored(&program.items);
    if codable {
        cx.coded = codable::synthesize(&mut program, &cx.access)?;
        cx.required_spans = program.required_inits.iter().copied().collect();
    }
    ordering::synthesize(&mut program);
    nested::inherit_generics(&mut program, true)?;
    cx.find_protocol_statics(&mut program);
    cx.find_library_operators(&program);
    cx.resolve_extensions(&mut program)?;
    initializers::add_flags(&mut program);
    access::declarations(&program, &cx)?;
    generic_rules::check(&program, &cx)?;

    // Generic types are templates, instantiated per list of type arguments.
    let mut kept = Vec::new();
    for item in std::mem::take(&mut program.items) {
        let (name, span, generic) = match &item {
            Item::Struct(s) => (s.name.clone(), s.name_span, !s.generics.is_empty()),
            Item::Enum(e) => (e.name.clone(), e.name_span, !e.generics.is_empty()),
            _ => {
                kept.push(item);
                continue;
            }
        };
        if !generic {
            kept.push(item);
            continue;
        }
        if cx.extended_builtins.contains(&name) {
            cx.extended_generics.insert(name, item);
            continue;
        }
        if cx.generic_types.contains_key(&name) || is_builtin(&name) || is_builtin_type(&name) {
            return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
        }
        cx.generic_types.insert(name, item);
    }
    for item in &kept {
        if let Item::TypeAlias { name, ty, .. } = item
            && let Some((owner, member)) = name.rsplit_once('.')
            && (cx.generic_types.contains_key(owner) || cx.extended_generics.contains_key(owner))
        {
            cx.generic_aliases.entry(owner.to_string()).or_default().push((member.to_string(), ty.clone()));
        }
    }
    let declared_items = kept.len();
    cx.add_copies(needed, &mut kept)?;
    program.items = kept;

    // Pass 1a: nominal type names.
    for item in &program.items {
        let (name, span, is_enum, is_class, noncopyable, is_actor) = match item {
            Item::Struct(s) => (&s.name, s.name_span, false, s.is_class || s.noncopyable, s.noncopyable, s.is_actor),
            Item::Enum(e) => (&e.name, e.name_span, true, false, e.noncopyable, false),
            _ => continue,
        };
        if cx.struct_ids.contains_key(name)
            || cx.generic_types.contains_key(name)
            || ((is_builtin(name) || is_builtin_type(name)) && !cx.extended_builtins.contains(name))
        {
            return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
        }
        let id = StructId(cx.structs.len() as u32);
        cx.struct_spans.push(span);
        cx.struct_ids.insert(name.clone(), id);
        cx.structs.push(StructInfo {
            name: name.clone(),
            is_enum,
            is_class,
            noncopyable,
            is_actor,
            fields: Vec::new(),
            cases: Vec::new(),
            raw_type: None,
            superclass: None,
            own_start: 0,
            type_args: None,
            builtin: builtin_extensions::extendable(name),
        });
        if matches!(item, Item::Enum(e) if e.cases.iter().any(|c| !c.payload.is_empty())) {
            cx.payload_enums.insert(id);
        }
        // Constraints ask for these while signatures are resolved.
        let name = name.clone();
        if !cx.copies.iter().any(|c| c.name == name) {
            cx.register_conformances(id, &name)?;
        }
    }
    STRUCT_NAMES.with(|n| *n.borrow_mut() = cx.structs.iter().map(|s| s.name.clone()).collect());
    cx.has_nested = cx.structs.iter().map(|s| &s.name).chain(cx.generic_types.keys()).any(|name| name.contains('.'));

    // Pass 1a': type aliases. One can name others that come later.
    // The copies of generic classes come before aliases that may use them.
    let mut waiting: Vec<&Item> = program.items.iter().collect();
    let mut unbound: Vec<usize> = (0..cx.copies.len()).collect();
    if !unbound.is_empty() {
        let generic = |i: &&Item| matches!(i, Item::TypeAlias { ty, .. } if superclasses::uses_generics(ty));
        let (last, first) = waiting.into_iter().partition(generic);
        waiting = first;
        waiting.extend::<Vec<_>>(last);
    }
    let first_generic =
        waiting.iter().position(|i| matches!(i, Item::TypeAlias { ty, .. } if superclasses::uses_generics(ty)));
    let mut copies_at = first_generic.unwrap_or(waiting.len());
    while !waiting.is_empty() || !unbound.is_empty() {
        let mut error = None;
        let mut again = Vec::new();
        let count = waiting.len() + unbound.len();
        for (i, item) in waiting.iter().map(Some).chain([None]).enumerate() {
            if i == copies_at || item.is_none() {
                let mut left = Vec::new();
                for k in std::mem::take(&mut unbound) {
                    if let Err(e) = cx.bind_copy(k) {
                        error.get_or_insert(e);
                        left.push(k);
                    }
                }
                unbound = left;
            }
            let Some(item) = item else { break };
            let Item::TypeAlias { name, name_span, ty, .. } = item else { continue };
            if cx.struct_ids.contains_key(name) || cx.aliases.contains_key(name) || is_builtin_type(name) {
                return Err(Diagnostic::error(*name_span, format!("invalid redeclaration of '{name}'")));
            }
            if (name.rsplit_once('.'))
                .is_some_and(|(o, _)| cx.generic_types.contains_key(o) || cx.extended_generics.contains_key(o))
            {
                continue;
            }
            // (`typealias Link = Box<Self>?`)
            cx.sig_owner = name.rsplit_once('.').and_then(|(o, _)| cx.struct_ids.get(o).copied());
            cx.sig_owner = cx.sig_owner.filter(|id| !cx.struct_info(*id).is_class);
            let t = cx.resolve_type(ty);
            cx.sig_owner = None;
            match t {
                Ok(t) => {
                    cx.aliases.insert(name.clone(), t);
                }
                Err(e) => {
                    error.get_or_insert(e);
                    again.push(*item);
                }
            }
        }
        copies_at = 0;
        if let Some(e) = error.filter(|_| again.len() + unbound.len() == count) {
            return Err(e);
        }
        waiting = again;
    }
    cx.check_requirement_types()?;
    if !cx.intrinsics && standins.is_none() {
        let templates: Vec<Item> = cx.generic_types.values().cloned().collect();
        cx.check_same_types(&program.items[..declared_items])?;
        cx.check_same_types_in(&templates)?;
    }

    // Pass 1a'': superclasses, and the classes in parent-first order.
    let mut item_of: HashMap<StructId, usize> = HashMap::new();
    for (i, item) in program.items.iter().enumerate() {
        match item {
            Item::Struct(s) => item_of.insert(cx.struct_ids[&s.name], i),
            Item::Enum(e) => item_of.insert(cx.struct_ids[&e.name], i),
            _ => None,
        };
    }
    for item in &program.items {
        if let Item::Struct(s) = item
            && let Some((sup, sspan)) = &s.superclass
        {
            let id = cx.struct_ids[&s.name];
            let named = cx.superclass_named(s, &item_of)?;
            if named.is_none() && !s.superclass_args.is_empty() {
                continue;
            }
            let pid = match named.as_ref().or_else(|| cx.struct_ids.get(sup)) {
                Some(&pid) if s.is_actor && cx.struct_info(pid).is_class => {
                    return Err(Diagnostic::error(*sspan, "actor types do not support inheritance"));
                }
                Some(&pid) if cx.struct_info(pid).is_class && !cx.struct_info(pid).noncopyable => pid,
                Some(_) => {
                    return Err(Diagnostic::error(*sspan, format!("inheritance from non-class type '{sup}'"))
                        .with_note("structs and enums cannot be inherited from"));
                }
                None if is_builtin_type(sup) || cx.aliases.contains_key(sup) => {
                    return Err(Diagnostic::error(*sspan, format!("inheritance from non-class type '{sup}'")));
                }
                None => return Err(Diagnostic::error(*sspan, format!("cannot find type '{sup}' in scope"))),
            };
            let template = cx.struct_info(pid).type_args.as_ref().map_or(sup, |(n, _)| n);
            cx.access.check_superclass(s, template, *sspan)?;
            if cx.final_classes.contains(template) {
                let message = format!("inheritance from a final class '{template}'");
                return Err(Diagnostic::error(s.name_span, message));
            }
            cx.structs[id.0 as usize].superclass = Some(pid);
            cx.instance_args.superclasses.insert(id, pid);
        }
    }
    superclasses::all_there()?;
    let mut class_order: Vec<(usize, StructId)> = Vec::new();
    for i in 0..cx.structs.len() {
        // An instance of a generic class, made for a type alias, comes later.
        if !cx.structs[i].is_class || !item_of.contains_key(&StructId(i as u32)) {
            continue;
        }
        let mut depth = 0;
        let mut c = cx.structs[i].superclass;
        while let Some(p) = c {
            depth += 1;
            if p.0 as usize == i || depth > cx.structs.len() {
                let Item::Struct(s) = &program.items[item_of[&StructId(i as u32)]] else { unreachable!() };
                return Err(Diagnostic::error(s.name_span, format!("'{}' inherits from itself", s.name)));
            }
            c = cx.structs[p.0 as usize].superclass;
        }
        class_order.push((depth, StructId(i as u32)));
    }
    class_order.sort_by_key(|(d, id)| (*d, id.0));
    let class_order: Vec<StructId> = class_order.into_iter().map(|(_, id)| id).collect();

    // Field types may name associated types that a property says, such as
    // the `ID` of a type with an `id`.
    for item in &program.items {
        let (name, at, methods, fields) = match item {
            Item::Struct(s) => (&s.name, s.name_span, &s.methods, &s.fields[..]),
            Item::Enum(e) => (&e.name, e.name_span, &e.methods, &[][..]),
            _ => continue,
        };
        if !stdlib::is_library(at) && cx.declared_conforms.contains_key(name.as_str()) {
            let decls = assoc::TypeDecls { methods: methods.clone(), fields: fields.to_vec(), params: HashMap::new() };
            cx.type_decls.insert(cx.struct_ids[name.as_str()], decls);
        }
    }

    // Pass 1b: annotated field types.
    for item in &mut program.items {
        if let Item::Struct(s) = item {
            let id = cx.struct_ids[&s.name];
            cx.struct_fields(id, s)?;
        }
    }

    // Pass 1b'': a class without an initializer gets `init()` if every
    // stored property has a default value; a subclass instead inherits its
    // superclass's initializers.
    for &id in &class_order {
        let Item::Struct(s) = &program.items[item_of[&id]] else { unreachable!() };
        let parent_inits = cx.struct_info(id).superclass.map(|pid| {
            let Item::Struct(p) = &program.items[item_of[&pid]] else { unreachable!() };
            let inits = p.methods.iter().filter(|m| m.kind == FuncKind::Init && !cx.is_convenience(m.name_span));
            cx.access.usable_inits(s, p, inits.cloned().collect())
        });
        for (f, level) in parent_inits.iter().flatten() {
            cx.access.add_implicit_init(s, param_labels(f), *level);
        }
        let parent_inits = parent_inits.map(|all| all.into_iter().map(|(f, _)| f).collect());
        // An inherited `init?` comes with the function for its calls.
        let factories: Vec<FuncDecl> = match cx.struct_info(id).superclass.map(|pid| &program.items[item_of[&pid]]) {
            Some(Item::Struct(p)) => p.methods.iter().filter(|m| is_named(&m.name, FAILABLE)).cloned().collect(),
            _ => Vec::new(),
        };
        let own: Vec<_> = s.methods.iter().filter(|m| m.kind == FuncKind::Init).map(param_labels).collect();
        let designated = s.methods.iter().any(|m| m.kind == FuncKind::Init && !cx.is_convenience(m.name_span));
        let convenience = cx.inherited_convenience(&program.items, item_of[&id], &item_of, designated);
        let Item::Struct(s) = &mut program.items[item_of[&id]] else { unreachable!() };
        if !designated {
            synthesize_class_inits(s, parent_inits)?;
        }
        s.methods.extend(convenience);
        let inherited: Vec<_> = s.methods.iter().filter(|m| m.kind == FuncKind::Init).map(param_labels).collect();
        s.methods.extend(factories.into_iter().filter(|f| {
            let labels = param_labels(f);
            inherited.contains(&labels) && !own.contains(&labels)
        }));
        let parent = cx.struct_info(id).superclass.map(|pid| item_of[&pid]);
        cx.required_initializers(&program.items, item_of[&id], parent)?;
    }

    // Pass 1b''': members that depend on the class of the object.
    cx.class_members = program.class_members.iter().copied().collect();
    cx.overrides_class_members = dynamic_self::overrides_class_members(&program.items);
    for &id in &class_order {
        cx.copy_dynamic(id, &mut program.items, &item_of);
    }

    // Pass 1b': enum cases and raw values.
    for item in &mut program.items {
        if let Item::Enum(e) = item {
            let id = cx.struct_ids[&e.name];
            cx.enum_cases(id, e)?;
        }
    }

    // Pass 1c': generic functions are templates: they leave the program and
    // come back as one instance per set of type arguments.
    // Their signatures may name associated types that other members say, also
    // those of iterators.
    for item in &program.items {
        let (name, methods, fields) = match item {
            Item::Struct(s) => (&s.name, &s.methods, &s.fields[..]),
            Item::Enum(e) => (&e.name, &e.methods, &[][..]),
            _ => continue,
        };
        let iterates = |m: &FuncDecl| m.params.is_empty() && (m.name == "next" || m.name == "makeIterator");
        if methods.iter().any(|m| !m.generics.is_empty() || iterates(m)) {
            let (methods, fields) = (methods.clone(), fields.to_vec());
            let decls = assoc::TypeDecls { methods, fields, params: HashMap::new() };
            cx.type_decls.insert(cx.struct_ids[name.as_str()], decls);
        }
    }
    let mut kept = Vec::new();
    for item in std::mem::take(&mut program.items) {
        match item {
            Item::Func(f) if !f.generics.is_empty() || library_members::is_member(&f) => cx.declare_generic(f)?,
            Item::Struct(mut s) => {
                let id = cx.struct_ids[&s.name];
                cx.constrained_members(id, &mut s.methods, &s.fields, &s.name)?;
                cx.take_generic_methods(id, &mut s.methods, &HashMap::new())?;
                kept.push(Item::Struct(s));
            }
            Item::Enum(mut e) => {
                let id = cx.struct_ids[&e.name];
                cx.constrained_members(id, &mut e.methods, &[], &e.name)?;
                cx.take_generic_methods(id, &mut e.methods, &HashMap::new())?;
                kept.push(Item::Enum(e));
            }
            other => kept.push(other),
        }
    }
    program.items = kept;
    item_of.clear();
    for (i, item) in program.items.iter().enumerate() {
        if let Item::Struct(StructDecl { name, .. }) | Item::Enum(EnumDecl { name, .. }) = item {
            item_of.insert(cx.struct_ids[name.as_str()], i);
        }
    }

    for item in &program.items {
        let (name, methods, fields) = match item {
            Item::Struct(s) => (&s.name, &s.methods, s.fields.clone()),
            Item::Enum(e) => (&e.name, &e.methods, Vec::new()),
            _ => continue,
        };
        let decls = assoc::TypeDecls { methods: methods.clone(), fields, params: HashMap::new() };
        cx.type_decls.insert(cx.struct_ids[name.as_str()], decls);
    }

    // Pass 1c: function and method signatures.
    let mut declared: Vec<(MethodKey, bool, Span, FuncKind, String)> = Vec::new();
    let mut asking: Vec<(StructId, &mut Vec<FuncDecl>)> = Vec::new();
    for item in &mut program.items {
        match item {
            Item::Func(f) => {
                let mut sig = cx.signature(f, None)?;
                let key = (sig.name.clone(), sig.labels.clone(), sig.params.clone());
                // An overload by parameter type gets a symbol of its own.
                let same = cx.funcs.values().filter(|s| s.name == key.0 && s.labels == key.1).count();
                if same > 0 {
                    sig.symbol = format!("{}__o{same}", sig.symbol);
                }
                // Another result: found by its name all the same.
                let mut key = key;
                if cx
                    .funcs
                    .values()
                    .any(|s| (&s.name, &s.labels, &s.params) == (&key.0, &key.1, &key.2) && s.ret != sig.ret)
                {
                    key.0 = format!("{}{}r{same}", key.0, crate::modules::MARK);
                }
                if cx
                    .funcs
                    .values()
                    .any(|s| (&s.name, &s.labels, &s.params, s.ret) == (&sig.name, &sig.labels, &sig.params, sig.ret))
                {
                    return Err(redeclared::redeclaration(&sig.name, Some(&sig.labels), f.name_span));
                }
                if is_builtin(&sig.name) || is_builtin_type(&sig.name) || cx.struct_ids.contains_key(&sig.name) {
                    return Err(Diagnostic::error(
                        f.name_span,
                        format!("'{}' is already declared and cannot be redeclared as a function", sig.name),
                    ));
                }
                f.symbol = sig.symbol.clone();
                cx.all_sigs.insert(sig.symbol.clone(), sig.clone());
                cx.funcs.insert(key, sig);
            }
            Item::Struct(StructDecl { name, methods, .. }) | Item::Enum(EnumDecl { name, methods, .. }) => {
                let id = cx.struct_ids[&*name];
                if methods.iter().any(asks_the_sequence) {
                    asking.push((id, methods));
                    continue;
                }
                cx.method_sigs(id, methods, &mut declared)?;
            }
            Item::Stmt(_) | Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }

    // (These look at the methods of the iterator.)
    for (id, methods) in asking {
        cx.method_sigs(id, methods, &mut declared)?;
    }

    access::redeclared(&cx)?;
    cx.never_names = cx.all_sigs.values().filter(|s| is_never(s.ret)).map(|s| s.name.clone()).collect();

    // Pass 1c'': inheritance. Each subclass checks its overrides against
    // its superclass, then inherits the members it does not override.
    for &id in &class_order {
        let pid = cx.struct_info(id).superclass;
        cx.check_generic_overrides(id)?;
        for (key, is_override, span, kind, name) in declared.iter().filter(|d| d.0.0 == id) {
            if *kind == FuncKind::Deinit {
                continue;
            }
            // Each class has its own function for an `init?`.
            if is_named(name, FAILABLE) || cx.is_copied(id, *span) {
                continue;
            }
            let all = cx.members(key);
            let own = all.iter().find(|s| s.decl == *span).unwrap_or(&all[0]);
            let parents = pid.map(|p| cx.members(&(p, key.1.clone(), key.2.clone()))).unwrap_or_default();
            // (Others are overloads.)
            let parent = match cx.counterpart(own, parents) {
                None if *is_override || *kind == FuncKind::Init => {
                    parents.iter().find(|p| p.params == own.params).or(parents.first())
                }
                found => found,
            };
            let what = match kind {
                FuncKind::Init => "initializer",
                FuncKind::Getter | FuncKind::Setter => "property",
                _ => "method",
            };
            let overloaded = |id: Option<StructId>| {
                id.is_some_and(|id| cx.method_overloads.contains_key(&(id, key.1.clone(), key.2.clone())))
            };
            if parent.is_some() && *kind == FuncKind::Init && (overloaded(pid) || overloaded(Some(id))) {
                let text = "overriding an initializer that is overloaded by parameter type is not supported yet";
                return Err(Diagnostic::error(*span, text));
            }
            // A member of another module's class that this one cannot see is
            // not there to override.
            let open = parent.map(|p| cx.access.can_override(p.decl, *span));
            let parent = parent.filter(|_| !*is_override || open != Some(None) || *kind == FuncKind::Init);
            match parent {
                Some(_) if *is_override && *kind != FuncKind::Init && open == Some(Some(false)) => {
                    let what = if what == "method" { "instance method" } else { what };
                    return Err(Diagnostic::error(
                        *span,
                        format!("overriding non-open {what} outside of its defining module"),
                    )
                    .with_note(format!("declare '{name}' as 'open' in the superclass to allow it")));
                }
                Some(p)
                    if matches!(kind, FuncKind::Static | FuncKind::StaticGetter)
                        && !cx.class_members.contains(&p.decl.start) =>
                {
                    return Err(Diagnostic::error(*span, format!("cannot override static {what} '{name}'")));
                }
                // Overriding a `required` initializer is said with `required`.
                Some(p)
                    if !is_override
                        && cx.required_spans.contains(&span.start)
                        && cx.required_inits.contains(&(p.decl.start, p.labels.clone())) => {}
                // Those marked `convenience` are replaced, not overridden.
                Some(p) if *kind == FuncKind::Init && cx.is_convenience(p.decl) => {
                    if *is_override {
                        let text = "initializer does not override a designated initializer from its superclass";
                        return Err(Diagnostic::error(*span, text));
                    }
                }
                Some(_) if !is_override => {
                    return Err(Diagnostic::error(*span, "overriding declaration requires an 'override' keyword"));
                }
                Some(psig) => {
                    let sig = own;
                    if *kind == FuncKind::Init
                        && cx.is_failable(id, &sig.labels)
                        && pid.is_some_and(|p| !cx.is_failable(p, &sig.labels))
                    {
                        let text = format!(
                            "failable initializer '{}' cannot override a non-failable initializer",
                            sig.display()
                        );
                        return Err(Diagnostic::error(*span, text));
                    }
                    let narrower = matches!((sig.ret, psig.ret), (Type::Class(a), Type::Class(b)) if cx.is_subclass(a, b))
                        && (*kind != FuncKind::Getter || !cx.has_setter(id, name));
                    if *kind != FuncKind::Init && (sig.params != psig.params || sig.ret != psig.ret && !narrower) {
                        let d = if what == "property" {
                            Diagnostic::error(
                                *span,
                                format!(
                                    "property '{name}' with type '{}' cannot override a property with type '{}'",
                                    sig.ret, psig.ret
                                ),
                            )
                        } else {
                            Diagnostic::error(*span, "method does not override any method from its superclass")
                                .with_note(format!("the superclass declares '{}' with different types", psig.display()))
                        };
                        return Err(d);
                    }
                    if *kind != FuncKind::Init {
                        let mismatch = if sig.throws.is_some() && psig.throws.is_none() {
                            Some("cannot override non-throwing instance method with throwing instance method")
                        } else if sig.is_async && !psig.is_async {
                            Some("cannot override non-async instance method with async instance method")
                        } else if sig.escaping != psig.escaping || sig.inouts != psig.inouts {
                            Some("method does not override any method from its superclass")
                        } else {
                            None
                        };
                        if let Some(m) = mismatch.filter(|_| what == "method") {
                            return Err(Diagnostic::error(*span, m));
                        }
                        if *kind == FuncKind::Getter
                            && !is_named(name, "subscript")
                            && pid.is_some_and(|p| cx.has_setter(p, name))
                            && !declared.iter().any(|d| d.0.0 == id && d.3 == FuncKind::Setter && d.4 == *name)
                        {
                            let text = format!("cannot override mutable property with read-only property '{name}'");
                            return Err(Diagnostic::error(*span, text));
                        }
                        if cx.copied.returns_self.contains(&psig.decl.start)
                            && !cx.copied.returns_self.contains(&span.start)
                            && cx.is_open_class(id)
                        {
                            let text = "cannot override a Self return type with a non-Self return type";
                            return Err(Diagnostic::error(*span, text));
                        }
                        let what = if what == "method" { "instance method" } else { what };
                        if cx.final_members.contains(&psig.decl.start) {
                            return Err(Diagnostic::error(*span, format!("{what} overrides a 'final' {what}")));
                        }
                        cx.access.check_override(what, psig.decl, *span)?;
                    }
                }
                None if *is_override => {
                    let msg = match kind {
                        FuncKind::Init => "initializer does not override a designated initializer from its superclass",
                        FuncKind::Getter | FuncKind::Setter => {
                            "property does not override any property from its superclass"
                        }
                        _ => "method does not override any method from its superclass",
                    };
                    return Err(Diagnostic::error(*span, msg));
                }
                None => {}
            }
        }
        if let Some(pid) = pid {
            let inherited: Vec<MethodKey> = cx
                .methods
                .iter()
                .filter(|((sid, k, _), _)| *sid == pid && !is_named(k, "init") && k != "~deinit")
                .filter(|(_, sig)| !is_named(&sig.name, FAILABLE))
                .map(|(key, _)| key.clone())
                .collect();
            for (_, k, l) in inherited {
                let key = (id, k.clone(), l.clone());
                let mut all = cx.members(&key).to_vec();
                let own = all.len();
                for sig in cx.members(&(pid, k, l)) {
                    if cx.counterpart(sig, &all[..own]).is_none() {
                        all.push(sig.clone());
                    }
                }
                if own == 0 {
                    cx.methods.insert(key.clone(), all[0].clone());
                }
                if all.len() > 1 {
                    cx.method_overloads.insert(key, all);
                }
            }
        }
    }
    // Methods that some subclass overrides are called through a dispatch
    // function that switches on the object's class.
    let mut overrides: HashMap<String, Vec<(StructId, String)>> = HashMap::new();
    for &id in &class_order {
        let mut anc = cx.struct_info(id).superclass;
        while let Some(pid) = anc {
            let keys = cx.methods.keys().filter(|k| k.0 == pid);
            for (key, psig) in keys.flat_map(|k| cx.members(k).iter().map(move |s| (k, s))) {
                if !matches!(psig.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter) {
                    continue;
                }
                let all = cx.members(&(id, key.1.clone(), key.2.clone()));
                let Some(own) = cx.counterpart(psig, all) else { continue };
                let entry = overrides.entry(psig.symbol.clone()).or_default();
                if own.symbol != psig.symbol && !entry.iter().any(|(c, _)| *c == id) {
                    entry.push((id, own.symbol.clone()));
                }
            }
            anc = cx.struct_info(pid).superclass;
        }
    }
    overrides.retain(|_, v| !v.is_empty());
    for v in overrides.values_mut() {
        v.sort_by_key(|(id, _)| id.0);
    }

    // Pass 1c': static stored properties (globals scoped to their type),
    // and 1d: field default values (and inferred field types). Each may
    // need the other's types (`static let a = F(live: true)` where
    // `var live = false`; `var f = S.shared`), so a value that fails to
    // check is tried again once others have been checked.
    enum Job {
        Static(usize, usize),
        Field(usize, usize),
    }
    let mut jobs = Vec::new();
    for (i, item) in program.items.iter().enumerate() {
        let statics = match item {
            Item::Struct(s) => &s.statics,
            Item::Enum(e) => &e.statics,
            _ => continue,
        };
        for (j, st) in statics.iter().enumerate() {
            if statics[..j].iter().any(|p| p.name == st.name) {
                return Err(Diagnostic::error(st.name_span, format!("invalid redeclaration of '{}'", st.name)));
            }
            jobs.push(Job::Static(i, j));
        }
    }
    for (i, item) in program.items.iter().enumerate() {
        if let Item::Struct(s) = item {
            jobs.extend(
                s.fields.iter().enumerate().filter(|(_, f)| f.default.is_some()).map(|(j, _)| Job::Field(i, j)),
            );
        }
    }
    loop {
        let count = jobs.len();
        let mut left = Vec::new();
        for job in jobs {
            let r = match job {
                Job::Static(i, j) => {
                    let (name, st) = match &mut program.items[i] {
                        Item::Struct(s) => (&s.name, &mut s.statics[j]),
                        Item::Enum(e) => (&e.name, &mut e.statics[j]),
                        _ => unreachable!(),
                    };
                    let id = cx.struct_ids[name];
                    let saved = st.init.clone();
                    let r = cx.static_decl(id, st);
                    if r.is_err() {
                        st.init = saved;
                    }
                    r
                }
                Job::Field(i, j) => {
                    let Item::Struct(s) = &mut program.items[i] else { unreachable!() };
                    let id = cx.struct_ids[&s.name];
                    let f = &mut s.fields[j];
                    let saved = f.default.clone();
                    let r = cx.field_default(id, j, f);
                    if r.is_err() {
                        f.default = saved;
                    }
                    r
                }
            };
            if let Err(e) = r {
                left.push((job, e));
            }
        }
        if left.is_empty() {
            break;
        }
        // No progress: the first value's error is the answer.
        if left.len() == count {
            return Err(left.swap_remove(0).1);
        }
        jobs = left.into_iter().map(|(j, _)| j).collect();
    }

    // Pass 1e: a subclass's stored properties follow its superclass's, so a
    // subclass object starts with the layout of its superclass.
    for &id in &class_order {
        let Some(pid) = cx.struct_info(id).superclass else { continue };
        let inherited = cx.struct_info(pid).fields.clone();
        let Item::Struct(s) = &program.items[item_of[&id]] else { unreachable!() };
        for f in &s.fields {
            let getter = (pid, member_key(FuncKind::Getter, &f.name), Vec::new());
            if inherited.iter().any(|p| p.name == f.name) || cx.methods.contains_key(&getter) {
                return Err(Diagnostic::error(f.span, format!("cannot override with a stored property '{}'", f.name)));
            }
        }
        // (Those that the parser found to be overridden have accessors.)
        let accessed = |n: &str| {
            let mut from = Some(pid);
            std::iter::from_fn(|| {
                let id = from?;
                from = cx.struct_info(id).superclass;
                Some(id)
            })
            .any(|id| cx.observed.contains(&(id, n.to_string())))
        };
        for m in &s.methods {
            if matches!(m.kind, FuncKind::Getter | FuncKind::Setter)
                && inherited.iter().any(|p| p.name == m.name)
                && !accessed(&m.name)
            {
                return Err(Diagnostic::error(
                    m.name_span,
                    format!("overriding the stored property '{}' is not supported", m.name),
                ));
            }
        }
        let own = std::mem::take(&mut cx.structs[id.0 as usize].fields);
        let info = &mut cx.structs[id.0 as usize];
        info.own_start = inherited.len();
        info.fields = inherited;
        info.fields.extend(own);
    }
    for item in &program.items {
        let (name, span) = match item {
            Item::Struct(s) => (&s.name, s.name_span),
            Item::Enum(e) => (&e.name, e.name_span),
            _ => continue,
        };
        cx.check_conformances(cx.struct_ids[name], name, span)?;
    }
    cx.ready = true;
    cx.finish_instances()?;

    // Opaque result types (`-> some P`) come from the functions' bodies,
    // which may use globals: they are inferred as soon as they can be.
    for item in &program.items {
        match item {
            Item::Func(f) if opaque::is_opaque(f) => cx.opaque_pending.push(opaque::Work::new(f, None)),
            Item::Struct(StructDecl { name, methods, .. }) | Item::Enum(EnumDecl { name, methods, .. }) => {
                let id = cx.struct_ids[name];
                for m in methods.iter().filter(|m| opaque::is_opaque(m)) {
                    cx.opaque_pending.push(opaque::Work::new(m, Some((id, m.mutating))));
                }
            }
            _ => {}
        }
    }
    let mut globals_seen = usize::MAX;

    // Pass 2: top-level statements (their variables are globals).
    let mut afters = Vec::new();
    for (i, item) in program.items.iter_mut().enumerate() {
        if let Item::Stmt(s) = item {
            if !cx.opaque_pending.is_empty() && cx.scopes[0].len() != globals_seen {
                globals_seen = cx.scopes[0].len();
                cx.infer_opaque(false)?;
            }
            let wait = cx.async_let(s)?;
            cx.stmt(s)?;
            let mut after = std::mem::take(&mut cx.write_back.after);
            let mut next = 0;
            while next < after.len() {
                cx.stmt(&mut after[next])?;
                next += 1;
                let more = std::mem::take(&mut cx.write_back.after);
                after.splice(next..next, more);
            }
            afters.push((i, after));
            if let Some(mut wait) = wait {
                cx.stmt(&mut wait)?;
                cx.global_async_lets.push(wait);
            }
        }
    }
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            cx.settle_branch_var(Some(s))?;
        }
    }
    for (i, after) in afters.into_iter().rev() {
        program.items.splice(i + 1..i + 1, after.into_iter().map(Item::Stmt));
    }
    let waits = std::mem::take(&mut cx.global_async_lets);
    program.items.extend(waits.into_iter().rev().map(Item::Stmt));
    cx.infer_opaque(true)?;
    while let Some((id, name, span)) = cx.late_conformances.pop() {
        cx.check_conformances(id, &name, span)?;
    }

    if let Some(uses) = standins {
        let mut items = Vec::new();
        static_choice::start();
        let settled = uses.settled();
        cx.check_standins(uses, &mut items)?;
        for item in program.items {
            if let Item::Struct(StructDecl { name, methods, .. }) = item
                && name.contains(crate::modules::MARK)
                && let Some((_, m)) = name.split_once(crate::modules::MARK)
                && m.starts_with(standins::STAND_IN)
            {
                let id = cx.struct_ids[&*name];
                for mut m in methods {
                    let owner = Some((id, m.mutating));
                    let r = cx.func_body(&mut m, owner);
                    if r.is_ok() {
                        if settled.contains(&(name.clone(), m.name_span.start)) {
                            static_choice::note(&mut m, &cx.all_sigs);
                        }
                        items.push(Item::Func(m));
                    }
                    cx.tolerate(r)?;
                }
            }
        }
        cx.check_standins(Default::default(), &mut items)?;
        program = Program { items, ..Default::default() };
        definite::check(&program, &cx.all_sigs)?;
        return Ok(None);
    }

    // Pass 3: function and method bodies, which may refer to any global.
    for item in &mut program.items {
        match item {
            Item::Func(f) => cx.func_body(f, None)?,
            Item::Struct(StructDecl { name, methods, .. }) | Item::Enum(EnumDecl { name, methods, .. }) => {
                let id = cx.struct_ids[&*name];
                for m in methods {
                    cx.func_body(m, Some((id, m.mutating)))?;
                }
            }
            Item::Stmt(_) | Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => {}
        }
    }

    // Pass 4: bodies of generic instances (which may instantiate more).
    // Methods of generic type instances go back into their type.
    let mut checked_methods: HashMap<StructId, Vec<FuncDecl>> = HashMap::new();
    for item in &mut program.items {
        cx.unneeded.look_at_item(item);
    }
    loop {
        cx.make_hashers()?;
        cx.finish_instances()?;
        let Some((mut f, params, owner)) = cx.pending.pop() else {
            match cx.queue_used() || cx.fill_witnesses()? {
                true => continue,
                false => break,
            }
        };
        cx.type_params = params;
        cx.func_body(&mut f, owner)?;
        cx.type_params.clear();
        cx.unneeded.look_at(&mut f.body);
        match owner {
            Some((id, _)) => checked_methods.entry(id).or_default().push(f),
            None => program.items.push(Item::Func(f)),
        }
    }
    program.items.extend(std::mem::take(&mut cx.boxed.hoisted).into_iter().map(|f| Item::Func(Rc::unwrap_or_clone(f))));
    // Instances of generic methods of non-generic types.
    for item in &mut program.items {
        let (name, methods) = match item {
            Item::Struct(s) => (&s.name, &mut s.methods),
            Item::Enum(e) => (&e.name, &mut e.methods),
            _ => continue,
        };
        if let Some(id) = cx.struct_ids.get(name.as_str())
            && let Some(ms) = checked_methods.remove(id)
        {
            methods.extend(ms);
        }
    }
    for inst in std::mem::take(&mut cx.instance_items) {
        let mut item = inst.item;
        let methods = checked_methods.remove(&inst.id).unwrap_or_default();
        match &mut item {
            Item::Struct(s) => s.methods = methods,
            Item::Enum(e) => e.methods = methods,
            _ => unreachable!(),
        }
        program.items.push(item);
    }
    let struct_order = cx.struct_order()?;
    let mut operators = HashMap::new();
    let mut hashable = HashSet::new();
    for i in 0..cx.structs.len() {
        let id = StructId(i as u32);
        let t = cx.nominal_type(id);
        if cx.struct_info(id).builtin.is_some() {
            continue;
        }
        // (Enums without payloads are compared as numbers.)
        let compares = !cx.struct_info(id).is_simple_enum() && cx.conforms_to(t, "Equatable");
        let eq = compares.then(|| cx.operator_func("==", t)).flatten().map(|s| s.symbol);
        let lt = cx.conforms_to(t, "Comparable").then(|| cx.operator_func("<", t)).flatten().map(|s| s.symbol);
        if eq.is_some() || lt.is_some() {
            operators.insert(id, (eq, lt));
        }
        if matches!(t, Type::Struct(_)) && cx.conforms_to(t, "Hashable") {
            hashable.insert(id);
        }
    }
    let mut descriptions = HashMap::new();
    let mut debug_descriptions = HashMap::new();
    for i in 0..cx.structs.len() {
        let id = StructId(i as u32);
        if cx.struct_info(id).builtin.is_some() {
            continue;
        }
        let t = cx.nominal_type(id);
        if cx.conforms_to(t, "CustomStringConvertible")
            && let Some(d) = cx.description_of(id, "description")
        {
            descriptions.insert(id, d);
        }
        if cx.conforms_to(t, "CustomDebugStringConvertible")
            && let Some(d) = cx.description_of(id, "debugDescription")
        {
            debug_descriptions.insert(id, d);
        }
    }

    cx.widen_tables()?;
    cx.check_collection_casts()?;
    // Also keeps Swift's evaluation order of assignments.
    {
        let any = cx.error_type(Span::default())?;
        access::check(&program, &cx)?;
        definite::check(&program, &cx.all_sigs)?;
        let hidden = throwing::normalize(&mut program, &cx.all_sigs, &cx.existentials, any)?;
        cx.globals.extend(hidden);
    }
    let moved = moves::check(&mut program, &cx.structs, &cx.all_sigs, &cx.existentials)?;
    {
        let scan = exclusivity::Scan::new(&mut program, &cx);
        exclusivity::check_closures(&mut program, &scan)?;
        exclusivity::check_escapes(&mut program, &cx)?;
        spans::check(&mut program, &scan)?;
    }
    for (t, span) in std::mem::take(&mut cx.pointer_structs) {
        if !cx.is_c_struct(t) {
            return Err(Diagnostic::error(
                span,
                format!(
                    "pointers to '{t}' are not supported yet (only to integers, floating point, Bool, pointers \
                     and structs of those)"
                ),
            ));
        }
    }
    let implicit: Vec<String> = operators
        .values()
        .flat_map(|(eq, lt)| eq.iter().chain(lt))
        .chain(descriptions.values().chain(debug_descriptions.values()).filter_map(|d| match d {
            Description::Getter(s) => Some(s),
            Description::Field => None,
        }))
        .cloned()
        .collect();
    let parallel = parallel::mark_tasks(&mut program, &cx, &overrides, &implicit);
    if parallel {
        parallel::lock_actors(&mut program, &mut cx);
    }
    let of_library = |(n, p): (&String, &Span)| stdlib::is_library(*p).then(|| n.clone());
    let library_types = cx.type_places.iter().filter_map(of_library).collect();
    let mut tracks_access = false;
    if !cx.intrinsics {
        let (tracks, variables) = exclusivity::track(&mut program, &cx, &overrides, &implicit);
        tracks_access = tracks;
        cx.globals.extend(variables.into_iter().map(|v| (v, Type::Int)));
    }
    let wasm_exports = wasm_exports(&program, &cx.all_sigs, &cx.structs)?;
    let c_exports = cx.c_exports(&program)?;
    // (The library's types are only checked when they are used.)
    let hashed: HashSet<Type> = cx.hashers.iter().map(|h| h.0).collect();
    let is_hashed =
        |id: &StructId| [Type::Struct(*id), Type::Enum(*id), Type::Class(*id)].iter().any(|t| hashed.contains(t));
    let hashable = hashable.into_iter().filter(|&id| cx.own_hash(id) == (false, false) || is_hashed(&id)).collect();
    Ok(Some(Checked {
        wasm_exports,
        c_exports,
        moved,
        program,
        funcs: cx.all_sigs,
        structs: cx.structs,
        struct_order,
        globals: cx.globals,
        overrides,
        boxed: cx.boxed.names,
        operators,
        hashable,
        hashers: cx.hashers,
        descriptions,
        debug_descriptions,
        existentials: cx.existentials,
        witnesses: cx.witnesses,
        inout_vars: cx.inout_vars,
        types: {
            // (The library's code makes instances that the program's does not.)
            let unused = cx.library_instances;
            cx.types.into_iter().filter(|t| t.owner.is_none_or(|id| !unused.contains(&id))).collect()
        },
        co_entry: cx.co_entry,
        parallel,
        tracks_access,
        library_types,
    }))
}

/// The builtin that `self = value` in a noncopyable struct becomes:
/// `__tsSwapContents(self, value)` exchanges the two objects' stored
/// properties; the value (now holding the old ones) is then destroyed.
pub const SWAP_CONTENTS: &str = "__tsSwapContents";

/// Resolves the `@_expose(wasm)` functions: each must be a single,
/// non-generic, non-throwing top-level function whose parameters and
/// result are integers, floating point or `Bool`.
fn wasm_exports(
    program: &Program,
    sigs: &HashMap<String, FuncSig>,
    structs: &[StructInfo],
) -> Result<Vec<crate::ir::Export>> {
    let mut out: Vec<crate::ir::Export> = Vec::new();
    // Only `_start` (or `wasi:cli/run`) runs top-level code, so an export
    // called on its own would see top-level variables uninitialized.
    if !program.exposes.is_empty() {
        let global = program.items.iter().find_map(|i| match i {
            Item::Stmt(Stmt { kind: StmtKind::VarDecl { name, name_span, .. }, .. })
                if !name.starts_with('$') && !stdlib::is_library(*name_span) =>
            {
                Some(*name_span)
            }
            _ => None,
        });
        if let Some(span) = global {
            return Err(Diagnostic::error(
                span,
                "a program with '@_expose(wasm)' functions cannot have top-level variables, which only '_start' initializes",
            )
            .with_note("a 'static' property or a global in another file is initialized lazily"));
        }
    }
    for e in &program.exposes {
        let decls: Vec<&FuncDecl> = program
            .items
            .iter()
            .filter_map(|i| match i {
                Item::Func(f) if f.name == e.func => Some(f),
                _ => None,
            })
            .collect();
        if decls.len() != 1 {
            return Err(Diagnostic::error(
                e.span,
                format!("'@_expose(wasm)' cannot export overloaded function '{}'", e.func),
            ));
        }
        let f = decls[0];
        let Some(sig) = sigs.get(&f.symbol) else { continue };
        if sig.throws.is_some() || sig.is_async || sig.inouts.iter().any(|i| *i) {
            return Err(Diagnostic::error(
                e.span,
                "'@_expose(wasm)' functions cannot throw, be async or take 'inout' parameters",
            ));
        }
        let number = |t: Type| t.int_info().is_some() || matches!(t, Type::Bool | Type::Float | Type::Double);
        let one = |t: Type| number(t) || t == Type::String;
        // Structs of numbers and `Bool`s are records.
        let record = |t: Type| match t {
            Type::Struct(id) => {
                let info = &structs[id.0 as usize];
                !info.fields.is_empty() && info.fields.len() <= 16 && info.fields.iter().all(|f| number(f.ty))
            }
            _ => false,
        };
        // Enums are enums, or variants when their cases carry a number or
        // a `Bool`.
        let plain_enum = |t: Type| match t {
            Type::Enum(id) => {
                let info = &structs[id.0 as usize];
                !info.cases.is_empty()
                    && !info.noncopyable
                    && info.cases.iter().all(|c| {
                        c.boxed.is_none() && (c.payload.is_empty() || c.payload.len() == 1 && number(c.payload[0].1))
                    })
            }
            _ => false,
        };
        let allowed =
            |t: Type| one(t) || record(t) || plain_enum(t) || t.array_elem().is_some_and(one) || t == Type::Void;
        if let Some(t) = sig.params.iter().chain([&sig.ret]).find(|t| !allowed(**t)) {
            return Err(Diagnostic::error(
                e.span,
                format!(
                    "'@_expose(wasm)' functions may only take and return integers, floating point, 'Bool', 'String', arrays of those, structs of numbers and 'Bool', and enums whose cases carry at most one number or 'Bool' for now, not '{t}'"
                ),
            ));
        }
        // The canonical ABI passes at most 16 values as parameters.
        let flat: usize = sig
            .params
            .iter()
            .map(|t| match t {
                Type::Struct(id) => structs[id.0 as usize].fields.len(),
                Type::String | Type::Array(_) => 2,
                Type::Enum(id) if structs[id.0 as usize].cases.iter().any(|c| !c.payload.is_empty()) => 2,
                _ => 1,
            })
            .sum();
        if flat > 16 {
            return Err(Diagnostic::error(
                e.span,
                "'@_expose(wasm)' functions may take at most 16 values (counting each field of a struct, and strings and arrays as 2)",
            ));
        }
        let mut records = Vec::new();
        for t in sig.params.iter().chain([&sig.ret]) {
            if let Type::Struct(id) | Type::Enum(id) = t
                && !records.iter().any(|(r, _, _)| r == t)
            {
                let info = &structs[id.0 as usize];
                // An enum's cases are listed with their payload's type, or
                // `Void`.
                let fields = match t {
                    Type::Enum(_) => info
                        .cases
                        .iter()
                        .map(|c| (c.name.clone(), c.payload.first().map_or(Type::Void, |p| p.1)))
                        .collect(),
                    _ => info.fields.iter().map(|f| (f.name.clone(), f.ty)).collect(),
                };
                records.push((*t, info.name.clone(), fields));
            }
        }
        if e.name == "_start" || e.name == "memory" || out.iter().any(|x| x.name == e.name) {
            return Err(Diagnostic::error(e.span, format!("duplicate Wasm export name '{}'", e.name)));
        }
        out.push(crate::ir::Export {
            func: f.symbol.clone(),
            name: e.name.clone(),
            params: e.params.clone(),
            types: sig.params.clone(),
            result: (sig.ret != Type::Void).then_some(sig.ret),
            strings: false,
            records,
        });
    }
    Ok(out)
}

/// A class without an initializer gets `init()` if every stored property
/// has a default value (one marked `convenience` doesn't count); a subclass instead inherits its superclass's
/// initializers (`parent_inits`: those it can call, which may be none).
fn synthesize_class_inits(s: &mut StructDecl, parent_inits: Option<Vec<FuncDecl>>) -> Result<()> {
    let own: Vec<_> = s.methods.iter().filter(|m| m.kind == FuncKind::Init).map(param_labels).collect();
    if let Some(f) = s.fields.iter().find(|f| f.default.is_none() && f.ownership != Ownership::Weak) {
        return Err(Diagnostic::error(s.name_span, format!("class '{}' has no initializers", s.name))
            .with_note(format!("stored property '{}' has no default value; add one or write an 'init'", f.name)));
    }
    let span = s.name_span;
    let synthesized = |name: &str, params: Vec<Param>, body: Block, is_override: bool| FuncDecl {
        body_end: None,
        is_override,
        consuming: false,
        throws: None,
        extern_c: None,
        is_async: false,
        mutating: false,
        kind: FuncKind::Init,
        symbol: String::new(),
        name: name.into(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params,
        ret: None,
        body,
        span,
    };
    let Some(parent_inits) = parent_inits else {
        if !own.iter().any(Vec::is_empty) {
            s.methods.push(synthesized("init", Vec::new(), Block::default(), false));
        }
        return Ok(());
    };
    for mut p in parent_inits.into_iter().filter(|p| !own.contains(&param_labels(p))) {
        for (i, q) in p.params.iter_mut().enumerate().filter(|(_, q)| q.variadic) {
            q.name = format!("$given{i}");
        }
        // `init(a: A, b: B) { super.init(a: a, b: b) }`
        let args = p
            .params
            .iter()
            .map(|q| {
                let mut value = ExprKind::Name(q.name.clone());
                if q.autoclosure {
                    let callee = Callee::Name(q.name.clone(), span);
                    value = ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved };
                }
                Arg { label: q.label.clone(), value: Expr::new(value, span) }
            })
            .collect();
        let call = ExprKind::Call {
            callee: Callee::Method(Box::new(Expr::new(ExprKind::Name("super".into()), span)), "init".into(), span),
            args,
            target: CallTarget::Unresolved,
        };
        let mut call = Expr::new(call, span);
        if p.is_async {
            call = Expr::new(ExprKind::Await(Box::new(call)), span);
        }
        if p.throws.is_some() {
            call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
        }
        let body = Block { stmts: vec![Stmt { kind: StmtKind::Expr(call), span }] };
        let (throws, generics, is_async) = (p.throws, p.generics, p.is_async);
        s.methods.push(FuncDecl { throws, generics, is_async, ..synthesized(&p.name, p.params, body, true) });
    }
    Ok(())
}

impl Checker {
    /// Notes which initializers of the class that `items[class]` declares
    /// its subclasses must have, too, and checks that it has those which
    /// its superclass (`items[parent]`) wants.
    fn required_initializers(&mut self, items: &[Item], class: usize, parent: Option<usize>) -> Result<()> {
        let Item::Struct(s) = &items[class] else { unreachable!() };
        let inits = || s.methods.iter().filter(|m| m.kind == FuncKind::Init);
        for m in inits().filter(|m| self.required_spans.contains(&m.name_span.start)) {
            self.required_inits.insert((m.name_span.start, param_labels(m)));
        }
        let Some(Item::Struct(p)) = parent.map(|p| &items[p]) else { return Ok(()) };
        for required in p.methods.iter().filter(|m| m.kind == FuncKind::Init) {
            let labels = param_labels(required);
            if !self.required_inits.contains(&(required.name_span.start, labels.clone())) {
                continue;
            }
            match inits().find(|m| param_labels(m) == labels) {
                Some(m) if m.name_span == s.name_span || self.required_spans.contains(&m.name_span.start) => {
                    self.required_inits.insert((m.name_span.start, labels));
                }
                Some(m) => {
                    return Err(Diagnostic::error(
                        m.name_span,
                        "'required' modifier must be present on all overrides of a required initializer",
                    ));
                }
                None => {
                    return Err(Diagnostic::error(
                        s.name_span,
                        format!(
                            "'required' initializer 'init({})' must be provided by subclass of '{}'",
                            labels_str(&labels),
                            p.name
                        ),
                    ));
                }
            }
        }
        Ok(())
    }
}

/// Whether the member called `name` is `plain` in the source: initializers
/// and subscripts too may have names of their own (see `members`).
fn is_named(name: &str, plain: &str) -> bool {
    name.strip_prefix(plain).is_some_and(|rest| rest.is_empty() || rest.starts_with(crate::modules::MARK))
}

/// Key under which a type member is stored in the method table.
fn member_key(kind: FuncKind, name: &str) -> String {
    match kind {
        FuncKind::Normal => name.to_string(),
        FuncKind::Static => format!("static {name}"),
        FuncKind::Init => name.to_string(),
        FuncKind::Getter => format!("get {name}"),
        FuncKind::StaticGetter => format!("sget {name}"),
        FuncKind::Setter => format!("set {name}"),
        FuncKind::Deinit => "~deinit".to_string(),
    }
}

fn calls_super_init(b: &Block) -> bool {
    walk_stmts(b, &mut |s| matches!(&s.kind, StmtKind::Expr(e) if initializers::is_init_call(e, "super")))
}

/// `{ $0 + $1 }` (or just `+`), whose operands have the same type.
fn combines(f: &Expr) -> bool {
    let ExprKind::Closure(c) = &f.kind else { return false };
    let [Stmt { kind: StmtKind::Expr(e), .. }] = c.body.stmts.as_slice() else { return false };
    let ExprKind::Binary(op, a, b) = &e.kind else { return false };
    let param = |e: &Expr, n: &str| matches!(&e.kind, ExprKind::Name(m) if m == n);
    matches!(op, BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem) && param(a, "$0") && param(b, "$1")
}

/// Whether `f` is `max` or `min`, or a closure that gives that of its two
/// parameters.
fn chooses(f: &Expr) -> bool {
    let named = |n: &str| matches!(n, "max" | "min");
    let c = match &f.kind {
        ExprKind::Name(n) => return named(n),
        ExprKind::Closure(c) => c,
        _ => return false,
    };
    let [Stmt { kind: StmtKind::Expr(e), .. }] = c.body.stmts.as_slice() else { return false };
    let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &e.kind else { return false };
    let param = |a: &Arg| matches!(&a.value.kind, ExprKind::Name(m) if m == "$0" || m == "$1");
    named(n) && args.len() == 2 && args.iter().all(param)
}

/// Whether both are the same variable or stored property.
fn same_place(a: &Expr, b: &Expr) -> bool {
    match (&a.kind, &b.kind) {
        (ExprKind::Name(a), ExprKind::Name(b)) => a == b,
        (ExprKind::SelfRef, ExprKind::SelfRef) => true,
        (ExprKind::Member(a, m, _), ExprKind::Member(b, n, _)) => m == n && same_place(a, b),
        _ => false,
    }
}

/// True if `pred` holds for any statement in `b`, recursively.
fn walk_stmts(b: &Block, pred: &mut dyn FnMut(&Stmt) -> bool) -> bool {
    b.stmts.iter().any(|s| {
        pred(s)
            || match &s.kind {
                StmtKind::If { then, els, .. } => {
                    walk_stmts(then, pred) || els.as_ref().is_some_and(|e| walk_stmts(e, pred))
                }
                StmtKind::Guard { els, .. } => walk_stmts(els, pred),
                StmtKind::While { body, .. }
                | StmtKind::RepeatWhile { body, .. }
                | StmtKind::ForRange { body, .. }
                | StmtKind::ForEach { body, .. } => walk_stmts(body, pred),
                StmtKind::Switch { cases, .. } => cases.iter().any(|c| walk_stmts(&c.body, pred)),
                StmtKind::Block(b) | StmtKind::Defer(b) => walk_stmts(b, pred),
                StmtKind::DoCatch { body, catches, .. } => {
                    walk_stmts(body, pred) || catches.iter().any(|c| walk_stmts(&c.body, pred))
                }
                StmtKind::Labeled { body, .. } => walk_stmts(&Block { stmts: vec![(**body).clone()] }, pred),
                _ => false,
            }
    })
}

const MISMATCHED_RESULTS: &str = "function declares an opaque return type, but the return statements in its body do not have matching underlying types";

/// Whether `name` is a function (or `Character`) that the checker itself
/// knows.
pub(crate) fn is_builtin(name: &str) -> bool {
    matches!(name, "print" | "abs" | "min" | "max" | "precondition" | "fatalError" | "Character")
}

/// Whether the checker itself knows `name`.
pub(crate) fn is_known_name(name: &str) -> bool {
    is_builtin(name) || is_builtin_type(name)
}

/// The library's top-level declarations: whether each is a function.
pub(crate) fn library_names() -> &'static HashMap<String, bool> {
    stdlib::library_names()
}

fn is_builtin_type(name: &str) -> bool {
    matches!(
        name,
        "Bool"
            | "String"
            | "Character"
            | "Void"
            | "Array"
            | "Optional"
            | "Dictionary"
            | "UnsafeMutablePointer"
            | "UnsafePointer"
            | "UnsafeMutableRawPointer"
            | "UnsafeRawPointer"
            | "OpaquePointer"
    ) || Type::numeric_by_name(name).is_some()
}

/// `p < q` and `p == q` for pointers that differ in `Mutable`, as a
/// comparison of their addresses, `p - q`, and `p + n` for raw ones.
fn pointer_order(op: BinOp, l: (&Expr, Type), r: (&Expr, Type), span: Span) -> Option<ExprKind> {
    let (to, _) = l.1.pointer_info()?;
    let side = |(e, t): (&Expr, Type), label: Option<&str>| Arg {
        label: label.map(String::from),
        value: opening::checked(e.clone(), t),
    };
    if r.1 == Type::Int && to == Type::Void && matches!(op, BinOp::Add | BinOp::Sub) {
        // `raw + n` and `raw - n`
        let mut by = side(r, Some("by"));
        if op == BinOp::Sub {
            let zero = Expr::new(ExprKind::Int(0), span);
            by.value = Expr::new(ExprKind::Binary(BinOp::Sub, Box::new(zero), Box::new(by.value)), span);
        }
        let callee = Callee::Method(Box::new(side(l, None).value), "advanced".into(), span);
        return Some(ExprKind::Call { callee, args: vec![by], target: CallTarget::Unresolved });
    }
    if r.1.pointer_info()?.0 != to {
        return None;
    }
    if op == BinOp::Sub {
        let gap = if to == Type::Void { "__tsRawGap" } else { "__tsPointerGap" };
        return Some(library_members::library_call(gap.into(), [side(l, None), side(r, None)].into(), span));
    }
    let compares = match op {
        BinOp::Lt | BinOp::Gt | BinOp::Le | BinOp::Ge => true,
        BinOp::Eq | BinOp::Ne => l.1 != r.1,
        _ => false,
    };
    let address = |x| {
        let kind = library_members::library_call("UInt".into(), [side(x, Some("bitPattern"))].into(), span);
        Box::new(Expr::new(kind, span))
    };
    compares.then(|| ExprKind::Binary(op, address(l), address(r)))
}

/// The `65` in `Unicode.Scalar(65)` as a `UInt8`, which always makes one.
fn small_scalar(args: &mut [Arg]) {
    if let [Arg { label: None, value }] = args
        && matches!(value.kind, ExprKind::Int(0..=255))
    {
        let at = value.span;
        let number = std::mem::replace(value, Expr::new(ExprKind::Nil, at));
        let number = vec![Arg { label: None, value: number }];
        *value = Expr::new(library_members::library_call("UInt8".into(), number, at), at);
    }
}

/// What happens to an error thrown at some point of the program.
#[derive(Clone, Copy, Debug)]
enum ThrowCtx {
    /// Top-level code: an uncaught error stops the program.
    TopLevel,
    /// A function body: errors of this type propagate (`None`: the function
    /// does not throw).
    Func(Option<Type>),
    /// The body of a `do` statement whose `catch` clauses are exhaustive
    /// (`true`) or not (the rest go further out). `do throws(E)` says what
    /// it may throw.
    Do(bool, Option<Type>),
}

#[derive(Clone, Debug)]
struct VarInfo {
    ty: Type,
    mutable: bool,
    unique: String,
}

enum Resolved {
    Var(VarInfo),
    /// A stored or computed property of `self`.
    SelfField,
    /// A static computed property of the current type.
    StaticGetter(StructId),
}

struct Checker {
    /// How many instances of generic types are inside many others.
    deep_instances: usize,
    access: access::Access,
    /// Members that share a name with one they cannot see.
    names: members::Names,
    funcs: HashMap<FuncKey, FuncSig>,
    methods: HashMap<MethodKey, FuncSig>,
    all_sigs: HashMap<String, FuncSig>,
    /// In a `rethrows` function, outside closures and `catch`: only what its
    /// parameters throw may leave it.
    rethrowing: bool,
    structs: Vec<StructInfo>,
    struct_ids: HashMap<String, StructId>,
    scopes: Vec<HashMap<String, VarInfo>>,
    /// The variables of the clauses before the one of a condition being
    /// checked, which may declare others of the same names.
    earlier_clauses: HashSet<String>,
    counter: usize,
    /// What `~=` is to decide of the pattern being checked, where it can
    /// (`pattern_operators.rs`).
    matched: Option<Vec<Expr>>,
    /// Unique names of `let` constants declared without a value (assigned
    /// later; `definite` checks they are assigned exactly once).
    deferred: HashSet<String>,
    implicit: implicit_unwrap::Implicit,
    write_back: write_back::WriteBack,
    /// Whether the program declares a setter.
    any_setter: bool,
    /// Whether some subscript is a function (see `subscripts`).
    function_subscripts: bool,
    /// Whether a property's getter is a method (effects.rs).
    getter_methods: bool,
    /// Whether a type has a method `callAsFunction` or `dynamicallyCall`
    /// (callable.rs).
    callable_types: bool,
    /// Whether a type may have members it finds out about.
    dynamic_members: bool,
    /// Whether a protocol asks for subclasses of a class.
    class_bounds: bool,
    /// The functions that take key paths (see `key_paths.rs`).
    path_takers: HashSet<String>,
    /// The stored properties with observers.
    observed: HashSet<(StructId, String)>,
    /// Which of them the function being checked uses without those.
    direct: Direct,
    /// The `let` keyword of each constant declared by a statement (by
    /// unique name), for the fix-it that makes it a `var`.
    let_keywords: HashMap<String, Span>,
    ret_ty: Option<Type>,
    inout_vars: HashSet<String>,
    /// Those of closures.
    closure_inouts: HashSet<String>,
    /// `mutating` methods of noncopyable structs. Their `self` is an object
    /// reference that backends never write back, so `FuncSig::owner` says
    /// non-mutating; the type checker still requires a mutable receiver.
    nc_mutating: HashSet<String>,
    /// The mutating methods that classes have from extensions of protocols.
    class_changers: HashSet<(StructId, String)>,
    /// Where errors thrown at this point go, innermost last.
    throw_ctx: Vec<ThrowCtx>,
    /// For each `do` around: the type of the errors thrown in it so far
    /// (`any Error` for different ones).
    caught: Vec<Option<Type>>,
    /// Types to check once the `some P` that their associated types are is
    /// known.
    late_conformances: Vec<(StructId, String, Span)>,
    /// Inside the operand of a `try`.
    try_depth: usize,
    /// The functions that take C's pointers.
    pointer_functions: pointer_arguments::PointerFunctions,
    /// Member declarations of nominal types (for associated types).
    type_decls: HashMap<StructId, assoc::TypeDecls>,
    /// Associated types bound by each conforming type.
    assoc_bindings: HashMap<(StructId, String), Type>,
    assoc_inferring: HashSet<(StructId, String)>,
    /// The type whose member signature is being resolved.
    sig_owner: Option<StructId>,
    /// While checking a generic signature with stand-in types: each
    /// parameter's protocols.
    placeholders: HashMap<String, Vec<String>>,
    /// Whether the type arguments resolved last name one of those.
    open_args: bool,
    /// Requirements of the `any P` types used so far.
    existentials: HashMap<TyId, Vec<Req>>,
    /// `any P` types whose requirements are being collected (a requirement
    /// may mention `any P` itself).
    existentials_pending: HashSet<TyId>,
    witnesses: HashMap<(StructId, TyId), Vec<Witness>>,
    /// The functions `__cN` for each `any P` type, by what they do.
    opened_calls: HashMap<(TyId, String), String>,
    /// Those of them that read a subscript, with its argument labels.
    opened_subscripts: HashMap<String, Vec<Option<String>>>,
    /// The names of all local functions so far.
    local_names: HashSet<String>,
    /// The requirements `__wN`, by their entries in the tables.
    opened_reqs: HashMap<(TyId, usize), opening::Opened>,
    /// Which `any P & Q` become which `any P`.
    widened: HashSet<(TyId, TyId)>,
    /// Where an `Any` is cast to a type of array or dictionary.
    collection_casts: Vec<(TyId, Type, Span)>,
    /// Underlying types of `some P` results, by function symbol.
    opaque: HashMap<String, Type>,
    /// Functions whose `some P` result type is not inferred yet.
    opaque_pending: Vec<opaque::Work>,
    /// The ones whose bodies are being looked at.
    opaque_open: Vec<String>,
    /// `P<Int>` in an `any P<Int>`, which is a protocol of that name here:
    /// `P` and what its associated types are.
    constrained: HashMap<String, (String, Vec<(String, Type)>)>,
    /// Those of the instances of generic types, by symbol. They are not
    /// looked at before a program uses them: each may make another instance.
    opaque_members: HashMap<String, opaque::Work>,
    /// Whether the members of a new instance of a generic type are being
    /// registered.
    filling: bool,
    /// The instances around the one whose members are being registered: the
    /// generic type and the name of each.
    around: Vec<(String, String)>,
    /// While inferring an opaque result type: the first return's type.
    infer_ret: Option<Option<(Type, Span)>>,
    /// How the result type is written that is inferred.
    infer_shape: Option<TypeRef>,
    /// Inside a method: its struct and whether it is `mutating`.
    self_ctx: Option<(StructId, bool)>,
    /// Nesting depth of optional chains (`a?.b`).
    opt_depth: usize,
    /// Inside a static method or static initializer: its type.
    static_ctx: Option<StructId>,
    /// Inside an `init`.
    in_init: bool,
    /// The initializer being checked calls another one (`self.init`).
    delegates: bool,
    /// Where an initializer may not use `self` yet, and whether the
    /// expression being checked may not.
    unset_at: initializers::UnsetAt,
    unset: Option<initializers::Unset>,
    /// Whether this is inside a `defer`.
    in_defer: bool,
    /// The initial value of the variable being declared, if it is
    /// `place.mutableSpan`: the span uses the place while it lasts, which
    /// `holds` can only tell for a variable.
    declared_span: Option<Span>,
    /// `self_ctx`, `static_ctx` and `nonisolated_ctx` where the local
    /// function to check next is declared.
    enclosing: Option<Enclosing>,
    /// `static let/var` members, by type and name.
    statics: HashMap<(StructId, String), VarInfo>,
    aliases: HashMap<String, Type>,
    /// Aliases declared in generic types, by the type's name.
    generic_aliases: HashMap<String, Vec<(String, TypeRef)>>,
    /// The names of all associated types.
    assoc_names: HashSet<String>,
    globals: Vec<(String, Type)>,
    /// Closures being checked, outermost first.
    closures: Vec<ClosureCtx>,
    boxed: Boxed,
    /// Generic functions by name; each call instantiates a copy for its
    /// concrete type arguments (monomorphization).
    generic_funcs: HashMap<String, Vec<FuncDecl>>,
    /// Hashable types to make hashers for, those that were, and the
    /// functions that hash their values (see hashing.rs).
    hash_wanted: std::cell::RefCell<Vec<Type>>,
    hash_seen: HashSet<Type>,
    hashers: Vec<(Type, String)>,
    /// Generic methods, with the generic parameters of their type's
    /// instance; each call instantiates a copy, like a generic function.
    generic_methods: HashMap<MethodKey, GenericMethod>,
    /// The functions with arguments that a call can leave out.
    with_defaults: HashSet<String>,
    /// An extension says how `\(x)` shows some values.
    shown_by_program: bool,
    /// Further ones with the same key.
    generic_overloads: HashMap<MethodKey, Vec<GenericMethod>>,
    /// The closure being checked infers an optional result (in `compactMap`).
    nil_returns: bool,
    /// Whether `return nil` before a value of a known type is no error yet.
    skip_nil_returns: bool,
    /// See `Checked::types`; filled only when `record`.
    types: Vec<NamedType>,
    /// With `record`: the instances of extended built-in types that only the
    /// library's code uses.
    library_instances: HashSet<StructId>,
    record: bool,
    /// Set for the closure argument of `compactMap`.
    optional_result: bool,
    /// For the next closure: names that stand for the value held by a
    /// box parameter (`[weak x]`, `[unowned x]`): (name, box, type).
    capture_aliases: Vec<(String, String, Type)>,
    /// What is known of the type of the closure inside the one made for a
    /// capture list, when that is not all.
    capture_want: Option<Type>,
    /// The next closure is an argument for a parameter that is not
    /// `@escaping`.
    nonescaping_arg: bool,
    /// For `Step { $0 * 2 }` as the argument for a `Step<Int, N>`: the type
    /// arguments that are known.
    told_arguments: Option<(String, Vec<Option<Type>>)>,
    /// Names of `inout` parameters whose local copy is declared next.
    inout_copies_next: HashSet<String>,
    /// The local copies of `inout` parameters that closures capture: like
    /// the parameters, only non-escaping closures may capture them.
    inout_copies: HashSet<String>,
    /// The `SelfRef` being checked is the method's own `self`.
    real_self: bool,
    /// Methods overloaded by parameter type: every signature under the key
    /// (`methods` holds the first).
    method_overloads: HashMap<MethodKey, Vec<FuncSig>>,
    /// `Program::overloads`.
    module_overloads: HashMap<String, Vec<(String, u8)>>,
    /// `Program::decl_modules`.
    decl_modules: HashMap<String, String>,
    /// The operators that the program has functions for.
    operator_names: HashSet<String>,
    /// While resolving types of a generic instance: its type arguments.
    type_params: HashMap<String, Type>,
    /// Instances made so far: (name, labels, type arguments) to symbol.
    instances: HashMap<InstanceKey, String>,
    /// Instances whose bodies are still to be checked.
    pending: Vec<PendingBody>,
    /// Members of built-in types that may not be needed.
    unneeded: unneeded::Unneeded,
    /// Generic structs, classes and enums by name.
    generic_types: HashMap<String, Item>,
    /// Whether the program declares nested types (`Outer.Inner`).
    has_nested: bool,
    /// Instances of generic types: (name, type arguments) to the instance.
    type_instances: HashMap<(String, Vec<Type>), StructId>,
    /// What names mean in the instances of generic types.
    instance_params: HashMap<StructId, HashMap<String, Type>>,
    /// Why an instance could not be made: the first to ask may have been a
    /// trial.
    broken_instances: HashMap<StructId, Diagnostic>,
    /// Generic noncopyable types that are `Copyable` when these generic
    /// parameters are (`extension Box: Copyable where T: Copyable {}`).
    conditional_copyable: HashMap<String, Vec<String>>,
    /// Declarations of generic type instances, in creation order.
    instance_items: Vec<InstanceItem>,
    /// Where each nominal type is declared.
    struct_spans: Vec<Span>,
    /// All declarations have been registered (pass 1 is done), so default
    /// values of new instances can be checked right away.
    ready: bool,
    instance_args: InstanceArgs,
    /// The copies of generic classes for inheritance.
    copies: Vec<superclasses::Copy>,
    /// The generic parameters in those.
    copy_params: HashMap<String, Type>,
    /// Whether the program has values of a type `T.Type`.
    has_metatypes: bool,
    /// The functions that give the mirrors of types.
    mirrors: HashMap<Type, String>,
    /// The types whose number `__tsTypeId()` gave.
    type_ids: Vec<Type>,
    /// Declared protocols by name.
    protocols: HashMap<String, ProtocolDecl>,
    /// Each type's protocols, inherited ones included.
    conformances: HashMap<StructId, Vec<String>>,
    /// The conformances each type declaration lists (by declaration name).
    declared_conforms: HashMap<String, Vec<(String, Span)>>,
    /// Where the types' declarations have their names.
    type_places: HashMap<String, Span>,
    /// What the members that `codable.rs` writes code.
    coded: codable::Coded,
    /// Types that declare an initializer in their own body.
    own_init: HashSet<String>,
    /// The continuation whose type is being looked for, and that type.
    resumed: Option<(String, Option<Type>)>,
    /// What the program's own methods are called.
    member_names: HashSet<String>,
    /// See `Program`.
    says_as_any: bool,
    /// Whether the program has values of any type.
    has_any: bool,
    /// Where the last collection literal that is no part of another value is.
    alone: Option<Span>,
    /// Names of all struct, class and enum declarations.
    user_classes: HashSet<String>,
    class_types: metatypes::ClassTypes,
    user_types: HashSet<String>,
    /// Whether the runtime library's memory intrinsics are available.
    intrinsics: bool,
    /// Whether the program imports Foundation.
    foundation: bool,
    /// Types whose `==` the compiler wrote.
    synthesized_eq: HashSet<String>,
    /// Enums whose `hash(into:)` is synthesized.
    synthesized_hash: HashSet<String>,
    /// Struct pointee types of pointer types, with where they were named:
    /// checked to have a C layout once every struct is resolved.
    pointer_structs: Vec<(Type, Span)>,
    /// See `slots`.
    stored: HashMap<String, slots::Stored>,
    /// See `Checked::co_entry`.
    co_entry: Option<String>,
    /// Inside how many `await` expressions.
    await_depth: usize,
    /// Whether each enclosing function or closure supports concurrency
    /// (top-level code does).
    async_ctx: Vec<bool>,
    /// While checking the target of an assignment.
    assign_target: bool,
    /// Where what is being assigned to is written.
    whole_target: Option<Span>,
    /// The spans of closures that are tasks' bodies.
    task_closures: HashSet<(usize, usize)>,
    /// The program declares its own `Task`.
    user_task: bool,
    /// The built-in types that the program extends, by name.
    extended_builtins: HashSet<String>,
    /// What holds the members that extensions add to the generic ones of
    /// those, before `instantiate_extended`.
    extended_generics: HashMap<String, Item>,
    /// Members of those that only stand for the built-in ones, by type,
    /// `member_key` and labels (see `forward_requirements`).
    forwarded: HashSet<(String, String, Vec<Option<String>>)>,
    /// The members that extensions of each protocol add.
    proto_ext_members: HashMap<String, Vec<FuncDecl>>,
    /// What a type's arguments must meet for it to conform to a protocol.
    conditions: HashMap<(String, String), Vec<Requirement>>,
    /// The types in `T == Type` requirements, with the names of the generic
    /// parameters there, to check.
    requirement_types: Vec<(Vec<String>, Vec<String>, TypeRef)>,
    /// The types that extensions of a protocol say `Self` is, by the
    /// protocol and a static member there (see `protocol_statics`).
    protocol_statics: HashMap<(String, String), Vec<TypeRef>>,
    /// `typealias` members of protocols and their extensions.
    protocol_aliases: HashMap<String, Vec<(String, TypeRef)>>,
    /// The protocols that the members copied from protocol extensions come
    /// from, by where their names are.
    default_of: HashMap<usize, String>,
    /// The members that instances lack, by the type's name.
    unmet: HashMap<String, Vec<constraints::Unmet>>,
    /// Enums with associated values (known before their cases are).
    payload_enums: HashSet<StructId>,
    /// The user expression being checked: where errors in library code
    /// it uses are reported.
    user_span: Span,
    /// Types declared `@unchecked Sendable`: not checked.
    unchecked_sendable: HashSet<String>,
    /// See `Program::sendable_names`.
    sendable_names: HashSet<String>,
    /// Classes declared `final`.
    final_classes: HashSet<String>,
    /// Where the names of `nonisolated` methods start.
    nonisolated_spans: HashSet<usize>,
    main_actor_spans: HashSet<usize>,
    /// Where the names of `async let` constants start.
    async_let_spans: HashSet<usize>,
    /// The names of functions and methods whose result is `Never`.
    never_names: HashSet<String>,
    /// Where the parameters of closures passed to `Mutex.withLock` start,
    /// and their unique names: they stand for the value in the mutex.
    lock_params: HashSet<usize>,
    locked_values: HashSet<String>,
    /// Whether the body being checked is that of a function that stands for
    /// the calls of an `init?`.
    in_factory: bool,
    /// The next call of an initializer is a `self.init(...)`: one of an
    /// `init?` throws instead of giving `nil`.
    direct_init: bool,
    /// Whether a generic initializer may get what an `any P` holds.
    opens_init: bool,
    /// The next initializer is called on `Self` of a class that may have
    /// subclasses.
    dynamic_init: bool,
    /// Statements that wait for the tasks of top-level `async let`s.
    global_async_lets: Vec<Stmt>,
    /// See `Program::local_types`.
    local_types: Vec<LocalType>,
    /// See `Program::branch_vars`.
    branch_vars: HashSet<usize>,
    /// The types that branches gave variables, by unique name.
    branch_types: HashMap<String, Type>,
    /// The symbols of `nonisolated` methods.
    nonisolated: HashSet<String>,
    /// Where the initializers are that every subclass has, too: those marked
    /// `required`, and those that protocols' extensions add.
    required_spans: HashSet<usize>,
    /// Where initializers marked `convenience` are named.
    convenience_spans: HashSet<usize>,
    /// Initializers in extensions of protocols, which every class that
    /// conforms gets, by where they are named.
    given_inits: HashSet<usize>,
    /// Those of classes, by where they are declared (if not written, where
    /// the class is named) and their labels.
    required_inits: HashSet<(usize, Vec<Option<String>>)>,
    /// See `Program::final_members`.
    final_members: HashSet<usize>,
    class_members: HashSet<usize>,
    overrides_class_members: bool,
    copied: dynamic_self::Copied,
    /// Where the function being checked is named.
    current: Option<usize>,
    /// What `#function` is.
    function: Option<String>,
    /// The call being checked, and where its arguments start.
    call_at: Option<(Span, usize)>,
    places: magic::Places,
    /// Checking a `nonisolated` method: its actor's state is outside.
    nonisolated_ctx: bool,
}

struct InstanceItem {
    id: StructId,
    item: Item,
    params: HashMap<String, Type>,
    /// Field defaults checked and methods queued.
    finished: bool,
}

type Enclosing = (Option<(StructId, bool)>, Option<StructId>, bool);

enum Direct {
    No,
    /// Of `self`, in an initializer or `deinit`.
    All,
    /// This one of `self`, in its accessors and observers.
    One(String),
}

/// What checking a body finds for the whole program. A check whose result is
/// not used puts back what there was before.
#[derive(Clone, Default)]
struct Boxed {
    /// The variables that closures capture and change.
    names: HashSet<String>,
    /// Local functions declared in closures, checked (see `stmt`).
    hoisted: Vec<Rc<FuncDecl>>,
}

struct ClosureCtx {
    /// Variables in scopes below this index are outside the closure.
    base: usize,
    captures: Vec<Capture>,
    /// Passed directly as an argument for a parameter that is not
    /// `@escaping`: the closure ends with the call.
    nonescaping: bool,
    /// A local function, which only its callers pass the variables to.
    function: bool,
}

impl Checker {
    fn resolve_type(&mut self, t: &TypeRef) -> Result<Type> {
        let name = match &t.kind {
            TypeRefKind::Name(n) => n,
            TypeRefKind::Optional(inner, forced) => {
                self.implicit.any |= *forced;
                return Ok(Type::optional(self.resolve_value_type(inner)?));
            }
            TypeRefKind::Array(elem) => return Ok(Type::array(self.resolve_value_type(elem)?)),
            TypeRefKind::Func(params, ret, throws, is_async, error) => {
                let mut ps = Vec::new();
                for p in params {
                    ps.push(self.resolve_value_type(p)?);
                }
                let error = error.as_ref().map(|e| self.thrown_type(e)).transpose()?;
                // (`throws(Never)` is a function that does not throw.)
                let throws = *throws && !error.is_some_and(is_never);
                return Ok(Type::func_effects(ps, self.resolve_type(ret)?, throws, *is_async).with_error(error));
            }
            TypeRefKind::Dict(k, v) => {
                let kt = self.resolve_value_type(k)?;
                if !self.is_hashable(kt) {
                    return Err(Diagnostic::error(
                        k.span,
                        format!("type '{kt}' does not conform to protocol 'Hashable'"),
                    )
                    .with_note("dictionary keys can be integers, 'Bool', 'String' or enums without payloads"));
                }
                return Ok(Type::dict(kt, self.resolve_value_type(v)?));
            }
            TypeRefKind::Tuple(elems) => {
                let mut out = Vec::new();
                for (l, et) in elems {
                    out.push((l.clone(), self.resolve_value_type(et)?));
                }
                return Ok(Type::tuple(out));
            }
            TypeRefKind::Generic(name, args) if name == INOUT => {
                return Ok(Type::in_out(self.resolve_value_type(&args[0])?));
            }
            TypeRefKind::Generic(name, args) => {
                let mut types = Vec::new();
                // `CheckedContinuation<Void, Never>` maps to a type of its own.
                let continuation = matches!(name.as_str(), "CheckedContinuation" | "UnsafeContinuation")
                    && !self.generic_types.contains_key(name.as_str());
                for (i, a) in args.iter().enumerate() {
                    types.push(if continuation && i == 0 {
                        self.resolve_type(a)?
                    } else {
                        self.resolve_value_type(a)?
                    });
                }
                if name == metatypes::METATYPE
                    && types[0].existential_protos().is_some()
                    && !matches!(&args[0].kind, TypeRefKind::Name(n) if self.param(n).is_some())
                {
                    return self.any_metatype(types[0], t.span);
                }
                if name == metatypes::METATYPE
                    && !matches!(&args[0].kind, TypeRefKind::Name(n) if self.param(n).is_some())
                    && let Some(any) = self.class_metatype(types[0], t.span)?
                {
                    return Ok(any);
                }
                let open = |n: &String| args.iter().any(|a| standins::mentions(a, n));
                self.open_args = self.placeholders.keys().any(open);
                let r = self.generic_type(name, types, t.span);
                self.open_args = false;
                return r;
            }
            TypeRefKind::Member(written, member) => {
                let outer = self.resolve_type(written)?;
                if outer == Type::Unknown {
                    return Ok(outer);
                }
                if let TypeRefKind::Generic(n, _) = &written.kind
                    && self.only_parameter(n, outer, member, t.span)
                {
                    let message = format!("'{member}' is not a member type of '{outer}'");
                    return Err(Diagnostic::error(t.span, message));
                }
                return self.member_type(outer, member, t.span);
            }
            TypeRefKind::Existential(protos, same) => return self.constrained_type(protos, same),
            TypeRefKind::Opaque(..) => {
                return Err(Diagnostic::error(
                    t.span,
                    "'some' types are only supported for function parameters and results",
                ));
            }
        };
        if let Some(t) = self.param(name) {
            return Ok(t);
        }
        // (`S.Item` of a generic parameter `S`, also with a type `S` around.)
        let of_param = name.split_once('.').is_some_and(|(first, _)| self.param(first).is_some());
        if let Some(t) = self.aliases.get(name).filter(|_| !of_param) {
            return Ok(*t);
        }
        // A stand-in for an associated type has a name like `T.Item`.
        if name.contains(crate::modules::MARK)
            && let Some(id) = self.struct_ids.get(name)
        {
            return Ok(self.nominal_type(*id));
        }
        if let Some(full) = self.nested_type_name(name).filter(|_| !of_param) {
            // The full name of a nested type (resolved directly: resolving
            // its dotted form again would look `Outer` up from inside
            // `Outer.Inner.Outer`, and so on forever).
            return match self.struct_ids.get(&full) {
                Some(id) => Ok(self.nominal_type(*id)),
                None => Err(Diagnostic::error(
                    t.span,
                    format!("reference to generic type '{full}' requires arguments in <...>"),
                )),
            };
        }
        if let Some((base, member)) = name.rsplit_once('.')
            && let Some(protos) = self.placeholders.get(base).cloned()
        {
            if member == "Magnitude" && self.protocol_closure(protos.clone()).iter().any(|p| assoc::has_magnitude(p)) {
                return Ok(Type::UInt);
            }
            if member == "Stride" && self.protocol_closure(protos.clone()).iter().any(|p| assoc::has_stride(p)) {
                return Ok(Type::Int);
            }
            // A generic parameter checked with a stand-in type: the member
            // must be an associated type of one of its protocols.
            let has = self.protocol_closure(protos).iter().any(|p| {
                p == constraints::ANY_MEMBER
                    || self.protocols.get(p).is_some_and(|d| d.assoc.iter().any(|a| a.name == member))
                    || (member == "Element" && matches!(p.as_str(), "Sequence" | "IteratorProtocol"))
                    || (member == "Iterator" && p == "Sequence")
            });
            if !has {
                return Err(Diagnostic::error(t.span, format!("'{member}' is not a member type of type '{base}'")));
            }
            return Ok(Type::Int);
        }
        if let Some((first, _)) = name.split_once('.')
            && self.placeholders.get(first).is_some_and(|p| p.iter().any(|p| p == constraints::ANY_MEMBER))
        {
            return Ok(Type::Int);
        }
        if let Some((base, member)) = name.rsplit_once('.') {
            let bt = self.resolve_type(&TypeRef { kind: TypeRefKind::Name(base.to_string()), span: t.span })?;
            // (`T.Iterator.Element`: the stand-ins say whether it is there.)
            if bt == Type::Int && base.split_once('.').is_some_and(|(first, _)| self.placeholders.contains_key(first)) {
                return Ok(Type::Int);
            }
            return self.member_type(bt, member, t.span);
        }
        if name == "Self" {
            // In a body, or in a member's signature (`func copy() -> Self`).
            if let Some(id) = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx) {
                return Ok(self.nominal_type(id));
            }
            return Err(Diagnostic::error(t.span, "'Self' is only available in a type"));
        }
        if let Some(t) = Type::numeric_by_name(name) {
            return Ok(t);
        }
        Ok(match name.as_str() {
            "Bool" => Type::Bool,
            "String" => Type::String,
            "Character" => Type::Character,
            "Void" => Type::Void,
            // Raw pointers are handles for C code: they can be stored,
            // compared and passed back to C, but not dereferenced.
            // `OpaquePointer` is the same type here.
            "UnsafeMutableRawPointer" | "OpaquePointer" => Type::pointer(Type::Void, true),
            "UnsafeRawPointer" => Type::pointer(Type::Void, false),
            // An associated type hides other types of its name.
            other
                if self.assoc_names.contains(other)
                    && let Some(id) = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx)
                    && let Some(at) = self.assoc_binding(id, other)? =>
            {
                at
            }
            "Any" => return self.existential_type(&[]),
            other => match self.struct_ids.get(other) {
                Some(id) => self.nominal_type(*id),
                None if self.protocols.contains_key(other) || protocols::BUILTIN_PROTOCOLS.contains(&other) => {
                    // A bare protocol name is the existential `any P`.
                    return self.existential_type(&[(other.to_string(), t.span)]);
                }
                None if self.generic_types.contains_key(other) => {
                    return Err(Diagnostic::error(
                        t.span,
                        format!("reference to generic type '{other}' requires arguments in <...>"),
                    ));
                }
                None => {
                    // Inside a type, its associated types and nested aliases.
                    if let Some(id) = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx)
                        && let Some(at) = self.assoc_binding(id, other)?
                    {
                        return Ok(at);
                    }
                    if let Some(id) = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx)
                        && COLLECTION_TYPES.contains(&other)
                        && let Ok(at) = self.member_type(self.nominal_type(id), other, t.span)
                    {
                        return Ok(at);
                    }
                    // (No type is made for the signature of a template.)
                    if COLLECTION_TYPES.contains(&other)
                        && !self.placeholders.is_empty()
                        && let Some(id) = self.sig_owner
                        && ["Sequence", "IteratorProtocol"].iter().any(|p| self.conforms_to(self.nominal_type(id), p))
                    {
                        return Ok(Type::Unknown);
                    }
                    if let Some(d) = self.unbound_member(t.span, other) {
                        return Err(d);
                    }
                    if other == crate::parser::PLACEHOLDER {
                        return Err(Diagnostic::error(t.span, "type placeholder not allowed here"));
                    }
                    return Err(Diagnostic::error(t.span, format!("cannot find type '{other}' in scope")));
                }
            },
        })
    }

    fn resolve_value_type(&mut self, t: &TypeRef) -> Result<Type> {
        Ok(self.resolve_type(t)?.as_value())
    }

    /// The type of `e`, checked before, as a value: a call that gives none
    /// has the value `()`.
    fn value_of(&mut self, e: &mut Expr, t: Type) -> Type {
        if t != Type::Void {
            return t;
        }
        match &mut e.kind {
            // `x?.f()` is a `()?`.
            ExprKind::OptionalEval(inner) => {
                let t = self.value_of(inner, Type::Void);
                e.ty = if t.optional_inner().is_some() { t } else { Type::optional(t) };
                return e.ty;
            }
            ExprKind::Paren(inner) | ExprKind::Try(TryKind::Plain, inner) | ExprKind::Await(inner) => {
                e.ty = self.value_of(inner, Type::Void);
                return e.ty;
            }
            ExprKind::Ternary(_, a, b) => {
                self.value_of(a, Type::Void);
                e.ty = self.value_of(b, Type::Void);
                return e.ty;
            }
            _ => {}
        }
        let span = e.span;
        let call = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        *e = Expr::new(ExprKind::Tuple(vec![(None, call)]), span);
        e.ty = Type::unit();
        e.ty
    }

    /// Checks `e`, whose value is used.
    fn value(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let t = self.expr(e, expected)?;
        Ok(self.value_of(e, t))
    }

    fn struct_info(&self, id: StructId) -> &StructInfo {
        &self.structs[id.0 as usize]
    }

    /// Whether `t` is a noncopyable struct.
    fn is_noncopyable(&self, t: Type) -> bool {
        match t {
            Type::Class(id) | Type::Enum(id) => self.struct_info(id).noncopyable,
            _ => t.optional_inner().is_some_and(|i| self.is_noncopyable(i)),
        }
    }

    fn nominal_type(&self, id: StructId) -> Type {
        self.struct_info(id).self_type(id)
    }

    /// A struct's or class's stored properties with their annotated types.
    fn struct_fields(&mut self, id: StructId, s: &mut StructDecl) -> Result<()> {
        let saved = self.sig_owner.replace(id);
        let r = self.struct_fields_inner(id, s);
        self.sig_owner = saved;
        r
    }

    fn struct_fields_inner(&mut self, id: StructId, s: &mut StructDecl) -> Result<()> {
        let mut fields: Vec<FieldInfo> = Vec::new();
        for f in &mut s.fields {
            if fields.iter().any(|x| x.name == f.name) {
                return Err(Diagnostic::error(f.span, format!("invalid redeclaration of '{}'", f.name)));
            }
            let ty = match &f.ty {
                // (See `field_default`.)
                Some(t) if f.default.is_some() && self.is_unbound(t) => Type::Unknown,
                Some(t) => self.resolve_value_type(t)?,
                // (A protocol may ask for it before the defaults are checked.)
                None => match f.default.as_ref().map(|d| &d.kind) {
                    Some(ExprKind::Int(_)) => Type::Int,
                    Some(ExprKind::Float(_)) => Type::Double,
                    Some(ExprKind::Bool(_)) => Type::Bool,
                    Some(ExprKind::Str(_)) => Type::String,
                    Some(ExprKind::Call { callee: Callee::Type(t), args, .. })
                        if args.is_empty() && matches!(t.kind, TypeRefKind::Array(_) | TypeRefKind::Dict(..)) =>
                    {
                        self.resolve_value_type(&t.clone())?
                    }
                    _ => Type::Unknown,
                },
            };
            self.implicit_field(id, &f.name, f.ty.as_ref());
            if s.methods.iter().any(|m| m.kind == FuncKind::Getter && m.name_span == f.name_span) {
                self.observed.insert((id, f.name.clone()));
            }
            // `var x: T?` starts out `nil`.
            if f.mutable && f.default.is_none() && ty.optional_inner().is_some() {
                f.default = Some(Expr::new(ExprKind::Nil, f.span));
            }
            let any = ty.optional_inner().filter(|t| f.ownership == Ownership::Weak && self.holds_objects(*t));
            let is_class = |t: Type| matches!(t, Type::Class(_));
            if any.is_some() {
                f.ownership = Ownership::Strong;
                fields.push(FieldInfo {
                    name: f.name.clone(),
                    ty: Type::optional(Type::func(vec![], ty)),
                    mutable: f.mutable,
                    has_default: f.default.is_some(),
                    ownership: Ownership::Strong,
                    weak_any: Some(ty),
                });
                continue;
            }
            match f.ownership {
                Ownership::Strong => {}
                // (`__WeakHolder<T>`, with a stand-in for `T`.)
                Ownership::Weak if stdlib::is_library(f.span) && !ty.optional_inner().is_some_and(is_class) => {
                    f.ownership = Ownership::Strong;
                }
                Ownership::Weak if ty.optional_inner().is_some_and(|t| matches!(t, Type::Class(_))) => {}
                Ownership::Unowned if matches!(ty, Type::Class(_)) => {}
                Ownership::Weak if matches!(ty, Type::Class(_)) => {
                    return Err(Diagnostic::error(
                        f.span,
                        format!("'weak' variable should have optional type '{ty}?'"),
                    ));
                }
                o => {
                    let word = if o == Ownership::Weak { "weak" } else { "unowned" };
                    return Err(Diagnostic::error(
                        f.span,
                        format!("'{word}' may only be applied to class types, not '{ty}'"),
                    ));
                }
            }
            fields.push(FieldInfo {
                name: f.name.clone(),
                ty,
                mutable: f.mutable,
                has_default: f.default.is_some(),
                ownership: f.ownership,
                weak_any: None,
            });
        }
        self.structs[id.0 as usize].fields = fields;
        Ok(())
    }

    /// Checks default values of stored properties, inferring unannotated types.
    /// Checks the default value of field `i` (and infers its type).
    fn field_default(&mut self, id: StructId, i: usize, f: &mut FieldDecl) -> Result<()> {
        let Some(d) = &mut f.default else { return Ok(()) };
        let mut want = self.structs[id.0 as usize].fields[i].ty;
        // (For the names of nested types.)
        let owner = self.sig_owner.replace(id);
        let function = self.function.replace(self.struct_info(id).name.clone());
        let t = self.outside_async(|cx| {
            if let Some(t) = &mut f.ty
                && want == Type::Unknown
            {
                cx.bind_unbound(t, d)?;
                want = cx.resolve_value_type(t)?;
            }
            cx.expr(d, (want != Type::Unknown).then_some(want))
        });
        self.sig_owner = owner;
        self.function = function;
        let mut t = self.value_of(d, t?);
        if want != Type::Unknown {
            self.convert(d, want)?;
            t = want;
        }
        if t == Type::Nil {
            return Err(Diagnostic::error(d.span, "'nil' requires a contextual type"));
        }
        self.structs[id.0 as usize].fields[i].ty = t;
        Ok(())
    }

    /// Registers the signatures of a type's methods.
    fn method_sigs(
        &mut self,
        id: StructId,
        methods: &mut Vec<FuncDecl>,
        declared: &mut Vec<(MethodKey, bool, Span, FuncKind, String)>,
    ) -> Result<()> {
        let mut i = 0;
        while i < methods.len() {
            let m = &mut methods[i];
            let mut sig = match self.signature(m, Some((id, m.mutating))) {
                // `func many() -> Parser<[Output]>` in `Parser<Output>`: each
                // instance has the method up to some depth.
                Err(d) if !self.around.is_empty() && d.message.contains(TOO_DEEP) => {
                    methods.remove(i);
                    continue;
                }
                sig => sig?,
            };
            i += 1;
            let key = (id, member_key(m.kind, &sig.name), sig.labels.clone());
            if let Some(first) = self.methods.get(&key) {
                // Methods and initializers (not properties) can be overloaded
                // by parameter type.
                let all = self.method_overloads.get(&key).cloned().unwrap_or_else(|| vec![first.clone()]);
                let subscript = is_named(&m.name, "subscript") && matches!(m.kind, FuncKind::Getter | FuncKind::Setter);
                // Two of a protocol's are the same in this type: the first.
                if self.default_of.contains_key(&m.name_span.start)
                    && all.iter().any(|s| s.params == sig.params && s.ret == sig.ret)
                    && all.iter().any(|s| s.decl != sig.decl)
                {
                    sig.symbol = format!("{}__o{}", sig.symbol, self.counter);
                    self.counter += 1;
                    m.symbol = sig.symbol.clone();
                    self.all_sigs.insert(sig.symbol.clone(), sig);
                    continue;
                }
                if !(matches!(m.kind, FuncKind::Normal | FuncKind::Static | FuncKind::Init) || subscript)
                    || all.iter().any(|s| s.params == sig.params && (subscript || s.ret == sig.ret))
                {
                    return Err(redeclared::redeclaration(&sig.name, Some(&sig.labels), m.name_span));
                }
                let init = m.kind == FuncKind::Init || is_named(&m.name, FAILABLE);
                if self.struct_info(id).is_class && !init {
                    declared.push((key.clone(), m.is_override, m.name_span, m.kind, m.name.clone()));
                }
                sig.symbol = format!("{}__o{}", sig.symbol, all.len());
                m.symbol = sig.symbol.clone();
                self.all_sigs.insert(sig.symbol.clone(), sig.clone());
                let mut all = all;
                all.push(sig);
                self.method_overloads.insert(key, all);
                continue;
            }
            let info = self.struct_info(id);
            if matches!(m.kind, FuncKind::Getter)
                && info.field(&m.name).is_some()
                && !self.observed.contains(&(id, m.name.clone()))
            {
                return Err(Diagnostic::error(m.name_span, format!("invalid redeclaration of '{}'", m.name)));
            }
            m.symbol = sig.symbol.clone();
            self.all_sigs.insert(sig.symbol.clone(), sig.clone());
            if self.struct_info(id).is_class {
                declared.push((key.clone(), m.is_override, m.name_span, m.kind, m.name.clone()));
            }
            self.methods.insert(key, sig);
        }
        Ok(())
    }

    fn enum_cases(&mut self, id: StructId, e: &EnumDecl) -> Result<()> {
        let saved = self.sig_owner.replace(id);
        let r = self.enum_cases_inner(id, e);
        self.sig_owner = saved;
        r
    }

    fn enum_cases_inner(&mut self, id: StructId, e: &EnumDecl) -> Result<()> {
        let raw_type = match &e.raw_type {
            None => None,
            Some(t) => match self.resolve_type(t)? {
                ty @ (Type::Int | Type::String) => Some(ty),
                other => {
                    return Err(Diagnostic::error(
                        t.span,
                        format!("'{other}' is not supported as a raw type; use 'Int' or 'String'"),
                    ));
                }
            },
        };
        let mut cases: Vec<CaseInfo> = Vec::new();
        let mut next_int = 0i64;
        for c in &e.cases {
            if cases.iter().any(|x| x.name == c.name) {
                // Exact repeats have been reported (see `redeclared`).
                return Err(Diagnostic::error(
                    c.span,
                    format!("overloading enum case '{}' by its labels is not supported yet", c.name),
                ));
            }
            let mut payload = Vec::new();
            for (label, t) in &c.payload {
                payload.push((label.clone(), self.resolve_value_type(t)?));
            }
            if raw_type.is_some() && !payload.is_empty() {
                return Err(Diagnostic::error(c.span, "enum with raw type cannot have cases with arguments"));
            }
            if raw_type.is_none() && c.raw.is_some() {
                return Err(Diagnostic::error(
                    c.span,
                    "enum case cannot have a raw value if the enum does not have a raw type",
                ));
            }
            let raw = match (raw_type, &c.raw) {
                (None, _) => None,
                (Some(Type::Int), None) => Some(RawValue::Int(next_int)),
                (Some(Type::Int), Some(Expr { kind: ExprKind::Int(v), .. })) => Some(RawValue::Int(*v as i64)),
                (Some(Type::String), None) => Some(RawValue::Str(c.name.clone())),
                (Some(Type::String), Some(Expr { kind: ExprKind::Str(parts), .. })) => match parts.as_slice() {
                    [InterpPart::Lit(s)] => Some(RawValue::Str(s.clone())),
                    _ => return Err(Diagnostic::error(c.span, "raw value for enum case must be a literal")),
                },
                _ => return Err(Diagnostic::error(c.span, "raw value for enum case must be a literal")),
            };
            if let Some(RawValue::Int(v)) = raw {
                next_int = v.wrapping_add(1);
            }
            if raw.is_some() && cases.iter().any(|x| x.raw == raw) {
                return Err(Diagnostic::error(c.span, "raw value for enum case is not unique"));
            }
            let boxed = match payload.as_slice() {
                _ if !c.indirect => None,
                [] => None,
                [(_, t)] => Some(Type::array(*t)),
                many => Some(Type::array(Type::tuple(many.iter().map(|p| (None, p.1)).collect()))),
            };
            cases.push(CaseInfo { name: c.name.clone(), payload, defaults: c.defaults.clone(), raw, boxed });
        }
        if cases.is_empty() && raw_type.is_some() {
            return Err(Diagnostic::error(e.name_span, "an enum with no cases cannot declare a raw type"));
        }
        let info = &mut self.structs[id.0 as usize];
        info.cases = cases;
        info.raw_type = raw_type;
        Ok(())
    }

    /// Topologically orders structs by containment, rejecting cycles.
    fn struct_order(&self) -> Result<Vec<StructId>> {
        fn visit(
            cx: &Checker,
            id: StructId,
            state: &mut [u8],
            order: &mut Vec<StructId>,
            spans: &[Span],
        ) -> Result<()> {
            match state[id.0 as usize] {
                2 => return Ok(()),
                1 => {
                    let info = cx.struct_info(id);
                    let msg = if info.is_enum {
                        format!("recursive enum '{}' is not marked 'indirect'", info.name)
                    } else {
                        format!("value type '{}' cannot have a stored property that recursively contains it", info.name)
                    };
                    return Err(Diagnostic::error(spans[id.0 as usize], msg));
                }
                _ => {}
            }
            state[id.0 as usize] = 1;
            let info = cx.struct_info(id);
            let contained = info.fields.iter().map(|f| f.ty).chain(info.cases.iter().flat_map(|c| c.stored()));
            let mut stack: Vec<Type> = contained.chain(info.builtin).collect();
            while let Some(t) = stack.pop() {
                match t {
                    Type::Struct(inner) | Type::Enum(inner) => visit(cx, inner, state, order, spans)?,
                    Type::Optional(_) => stack.push(t.optional_inner().unwrap()),
                    Type::Tuple(_) => stack.extend(t.tuple_elems().unwrap().into_iter().map(|e| e.1)),
                    _ => {}
                }
            }
            state[id.0 as usize] = 2;
            order.push(id);
            Ok(())
        }
        let mut state = vec![0u8; self.structs.len()]; // 0 new, 1 visiting, 2 done
        let mut order = Vec::new();
        let spans = &self.struct_spans;
        for i in 0..self.structs.len() {
            visit(self, StructId(i as u32), &mut state, &mut order, spans)?;
        }
        Ok(order)
    }

    fn signature(&mut self, f: &FuncDecl, owner: Option<(StructId, bool)>) -> Result<FuncSig> {
        let saved = std::mem::replace(&mut self.sig_owner, owner.map(|o| o.0));
        let r = self.signature_inner(f, owner);
        self.sig_owner = saved;
        let sig = r?;
        self.operator_decl(f, &sig, owner.map(|o| o.0))?;
        Ok(sig)
    }

    fn signature_inner(&mut self, f: &FuncDecl, owner: Option<(StructId, bool)>) -> Result<FuncSig> {
        // Class members never mutate `self` itself, only the object it refers to.
        if let Some((id, true)) = owner
            && self.struct_info(id).is_class
            && f.kind == FuncKind::Normal
        {
            self.class_changers.insert((id, f.name.clone()));
        }
        let owner = owner.map(|(id, m)| (id, m && !self.struct_info(id).is_class));
        let mut params = Vec::new();
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for p in &f.params {
            if seen.insert(&p.name, p.span).is_some() {
                return Err(Diagnostic::error(p.span, format!("invalid redeclaration of '{}'", p.name)));
            }
            params.push(self.resolve_value_type(&p.ty)?);
        }
        let labels: Vec<Option<String>> = f.params.iter().map(|p| p.label.clone()).collect();
        let mut symbol = match owner {
            Some((id, _)) => format!("{}.{}", self.struct_info(id).name, member_key(f.kind, &f.name).replace(' ', ".")),
            // `main` is the program's entry point on the tinyIR backends.
            None if f.name == "main" && labels.is_empty() => "main$".to_string(),
            None => f.name.replace(' ', "."),
        };
        for l in &labels {
            symbol.push_str("__");
            symbol.push_str(l.as_deref().unwrap_or("_"));
        }
        let ret = match (&f.ret, owner) {
            (_, Some((id, _))) if f.kind == FuncKind::Init => self.nominal_type(id),
            (Some(r), _) if opaque::is_opaque(f) => {
                for (p, pspan) in opaque::protocols(r) {
                    if !self.is_protocol_name(p) {
                        let msg = if self.struct_ids.contains_key(p) || is_builtin_type(p) {
                            "an 'opaque' type must specify only protocols".to_string()
                        } else {
                            format!("cannot find type '{p}' in scope")
                        };
                        return Err(Diagnostic::error(*pspan, msg));
                    }
                }
                self.opaque_result(f, owner, &symbol)?
            }
            (Some(t), _) => self.resolve_type(t)?.as_result(),
            (None, _) => Type::Void,
        };
        self.implicit_result(&symbol, f.ret.as_ref());
        self.any_setter |=
            f.kind == FuncKind::Setter || f.name.starts_with(STATIC_SETTER) || f.name == key_paths::PATH_SETTER;
        self.function_subscripts |= f.name == "subscript" && matches!(f.kind, FuncKind::Normal | FuncKind::Static);
        let label = f.params.first().and_then(|p| p.label.as_deref());
        self.getter_methods |= f.name.starts_with(GETTER) || label.is_some_and(|l| l.starts_with(GETTER));
        self.callable_types |= owner.is_some() && callable::makes_callable(&f.name);
        let defaults = f.params.iter().map(|p| p.default.clone()).collect();
        if let Some(p) = f.params.iter().find(|p| p.inout && p.default.is_some()) {
            return Err(Diagnostic::error(p.span, "cannot provide default value to inout parameter"));
        }
        let inouts: Vec<bool> = f.params.iter().map(|p| p.inout).collect();
        let mut owned = Vec::new();
        for (p, &t) in f.params.iter().zip(&params) {
            let nc = self.is_noncopyable(t);
            if nc
                && !p.inout
                && p.convention == ParamConvention::Default
                && !matches!(f.kind, FuncKind::Init | FuncKind::Setter)
            {
                return Err(Diagnostic::error(
                    p.ty.span,
                    format!("parameter of noncopyable type '{t}' must specify ownership"),
                )
                .with_note("add 'borrowing' for an immutable reference, or 'consuming' to take ownership"));
            }
            owned.push(
                nc && !p.inout
                    && (p.convention == ParamConvention::Consuming
                        || (p.convention == ParamConvention::Default && f.kind == FuncKind::Init)),
            );
        }
        let nc_owner = owner.is_some_and(|(id, _)| self.struct_info(id).noncopyable);
        let consuming_self = f.consuming && nc_owner;
        if f.mutating && nc_owner && f.kind != FuncKind::Init {
            self.nc_mutating.insert(symbol.clone());
        }
        if self.nonisolated_spans.contains(&f.name_span.start) {
            self.nonisolated.insert(symbol.clone());
        }
        let mut rethrows =
            matches!(&f.throws, Some(Some(t)) if matches!(&t.kind, TypeRefKind::Name(n) if n == "rethrows"));
        let throws = match &f.throws {
            None => None,
            Some(None) => Some(self.error_type(f.name_span)?),
            Some(Some(_)) if rethrows => {
                // In an extension of `AsyncSequence` it also says that the
                // sequence may throw.
                let sequence = owner.and_then(|(id, _)| self.sequence_throws(id));
                if !sig_params_throw(f) && sequence.is_none() {
                    return Err(Diagnostic::error(
                        f.name_span,
                        "'rethrows' function must take a throwing function argument",
                    ));
                }
                rethrows = sig_params_throw(f) && sequence != Some(true);
                if rethrows || sequence == Some(true) { Some(self.error_type(f.name_span)?) } else { None }
            }
            Some(Some(t)) if matches!(&t.kind, TypeRefKind::Name(n) if n == "Never") => None,
            // (`throws(Failure)` in a `Result<Int, Never>` is nothing.)
            Some(Some(t)) => Some(self.thrown_type(t)?).filter(|t| !is_never(*t)),
        };
        if throws.is_some() && !matches!(f.kind, FuncKind::Normal | FuncKind::Static | FuncKind::Init) {
            return Err(Diagnostic::error(f.name_span, "only functions, methods and initializers can throw yet"));
        }
        if f.extern_c.as_deref().and_then(wasm_import).is_some() {
            if !f.generics.is_empty() || throws.is_some() || f.is_async {
                return Err(Diagnostic::error(
                    f.name_span,
                    "an '@_extern(wasm)' function cannot be generic, throw or be async",
                ));
            }
            let ok = |t: Type| is_c_scalar(t) || t.pointer_info().is_some();
            for (i, p) in f.params.iter().enumerate() {
                if inouts[i] || !ok(params[i]) {
                    return Err(Diagnostic::error(
                        p.ty.span,
                        format!("'@_extern(wasm)' function parameter of type '{}' cannot be a Wasm value", params[i]),
                    )
                    .with_note("Wasm functions take integers, floating-point numbers, Bool and pointers"));
                }
            }
            if !ok(ret) && ret != Type::Void {
                let span = f.ret.as_ref().map_or(f.name_span, |r| r.span);
                return Err(Diagnostic::error(
                    span,
                    format!("'@_extern(wasm)' function result of type '{ret}' cannot be a Wasm value"),
                ));
            }
        } else if f.extern_c.is_some() {
            if !f.generics.is_empty() || throws.is_some() {
                return Err(Diagnostic::error(f.name_span, "an '@_extern(c)' function cannot be generic or throw"));
            }
            let c_type = |t: Type| is_c_scalar(t) || t.pointer_info().is_some() || self.is_c_struct(t);
            for (i, p) in f.params.iter().enumerate() {
                let (t, io) = (params[i], inouts[i]);
                if !io && t.func_parts().is_some() {
                    // A C function pointer (`@convention(c)`): C calls
                    // it with scalars and raw pointers.
                    if !is_c_callback(t) {
                        return Err(Diagnostic::error(
                            p.ty.span,
                            format!("C function pointer type '{t}' cannot be represented in C"),
                        )
                        .with_note(
                            "C callbacks take and return integers, floating-point numbers, Bool and raw pointers, and cannot throw or be async",
                        ));
                    }
                    continue;
                }
                if io || !c_type(t) {
                    return Err(Diagnostic::error(
                        p.ty.span,
                        format!("'@_extern(c)' function parameter of type '{t}' cannot be represented in C"),
                    )
                    .with_note(
                        "C functions take integers, floating-point numbers, Bool, pointers and structs of those",
                    ));
                }
            }
            if !c_type(ret) && ret != Type::Void {
                let span = f.ret.as_ref().map_or(f.name_span, |r| r.span);
                return Err(Diagnostic::error(
                    span,
                    format!("'@_extern(c)' function result of type '{ret}' cannot be represented in C"),
                ));
            }
        }
        Ok(FuncSig {
            extern_c: f.extern_c.clone(),
            delegates: self.delegates_in(f),
            is_async: f.is_async,
            throws,
            name: f.name.clone(),
            labels,
            params,
            ret,
            owner,
            kind: f.kind,
            decl: f.name_span,
            symbol,
            defaults,
            inouts,
            escaping: f.params.iter().map(|p| p.escaping).collect(),
            captures: Vec::new(),
            passing: f.params.iter().map(Param::passing).collect(),
            rethrows,
            owned,
            consuming_self,
        })
    }

    /// Checks a static stored property's initial value and registers it.
    fn static_decl(&mut self, id: StructId, st: &mut StaticDecl) -> Result<()> {
        self.static_ctx = Some(id);
        let told = match &mut st.ty {
            Some(t) => self.outside_async(|cx| cx.bind_unbound(t, &mut st.init)),
            None => Ok(()),
        };
        let annotated = told.and_then(|()| match &st.ty {
            Some(t) => self.resolve_value_type(t).map(Some),
            None => Ok(None),
        });
        let r = annotated.and_then(|a| self.outside_async(|cx| cx.expr(&mut st.init, a)).map(|t| (a, t)));
        self.static_ctx = None;
        let (annotated, t) = r?;
        let mut t = self.value_of(&mut st.init, t);
        if let Some(want) = annotated {
            self.convert(&mut st.init, want)?;
            t = want;
        }
        if t == Type::Nil {
            return Err(Diagnostic::error(st.init.span, "invalid initial value for a static property"));
        }
        let unique = format!("{}.{}", self.struct_info(id).name, st.name);
        st.unique = unique.clone();
        st.resolved = t;
        self.implicit_var(&unique, st.ty.as_ref());
        self.globals.push((unique.clone(), t));
        self.statics.insert((id, st.name.clone()), VarInfo { ty: t, mutable: st.mutable, unique });
        Ok(())
    }

    /// The variable in scope or function whose name is closest to `n`, if
    /// one is close enough to be a likely typo.
    fn similar_name(&self, n: &str) -> Option<String> {
        let vars = self.scopes.iter().flat_map(|s| s.keys().map(String::as_str));
        let funcs = self.funcs.keys().map(|(f, _, _)| f.as_str());
        let mut best: Option<(usize, &str)> = None;
        for cand in vars.chain(funcs) {
            if cand.starts_with('$') || cand.starts_with("__") || cand == n {
                continue;
            }
            let d = edit_distance(n, cand);
            if d <= (n.chars().count() / 3).max(1) && best.is_none_or(|(bd, b)| (d, cand) < (bd, b)) {
                best = Some((d, cand));
            }
        }
        best.map(|(_, c)| c.to_string())
    }

    /// Whether `base.field` is the stored property itself, though it has
    /// observers.
    fn is_direct(&self, id: StructId, base: &Expr, field: &str) -> bool {
        let here = match &self.direct {
            Direct::No => return false,
            Direct::All => true,
            Direct::One(name) => name == field,
        };
        here && matches!(base.kind, ExprKind::SelfRef)
            && self.closures.is_empty()
            && self.self_ctx.is_some_and(|c| c.0 == id)
            && self.observed.contains(&(id, field.to_string()))
    }

    fn has_setter(&self, id: StructId, name: &str) -> bool {
        self.methods.iter().any(|(k, s)| k.0 == id && s.kind == FuncKind::Setter && s.name == name)
    }

    fn declare(&mut self, name: &str, span: Span, ty: Type, mutable: bool) -> Result<String> {
        if self.record && !stdlib::is_library(span) && span != Span::default() {
            // An `async let` has the type of its value.
            let shown = match ty {
                Type::Class(id) if self.is_async_let(ty) => {
                    self.struct_info(id).type_args.as_ref().map_or(Type::Void, |(_, a)| a[0])
                }
                _ => ty,
            };
            let owner = self.self_ctx.map(|c| c.0).or(self.static_ctx);
            self.types.push(NamedType::new(span, name, shown, owner));
        }
        let locked = self.lock_params.contains(&span.start) && self.is_mutex(ty);
        let scope = self.scopes.last_mut().unwrap();
        if scope.get(name).is_some_and(|v| !self.earlier_clauses.contains(&v.unique)) {
            return Err(Diagnostic::error(span, format!("invalid redeclaration of '{name}'")));
        }
        self.counter += 1;
        let unique = format!("{name}_{}", self.counter);
        if locked {
            self.locked_values.insert(unique.clone());
        }
        scope.insert(name.to_string(), VarInfo { ty, mutable, unique: unique.clone() });
        if self.scopes.len() == 1 && self.ret_ty.is_none() {
            self.globals.push((unique.clone(), ty));
        }
        Ok(unique)
    }

    /// Swift lookup order: locals, then members of `self`, then globals.
    fn lookup(&self, name: &str) -> Option<Resolved> {
        if self.is_local_function(name) {
            return None;
        }
        self.lookup_near(name).or_else(|| self.lookup_global(name))
    }

    /// Local variables and members.
    fn lookup_near(&self, name: &str) -> Option<Resolved> {
        if let Some(v) = self.scopes[1..].iter().rev().find_map(|s| s.get(name)) {
            return Some(Resolved::Var(v.clone()));
        }
        if let Some((id, _)) = self.self_ctx {
            if self.struct_info(id).field(name).is_some() {
                return Some(Resolved::SelfField);
            }
            if self.methods.contains_key(&(id, member_key(FuncKind::Getter, name), vec![])) {
                return Some(Resolved::SelfField);
            }
            let hashes = name == "hashValue" && self.is_hashable(self.nominal_type(id));
            if hashes || self.is_builtin_property(id, name) {
                return Some(Resolved::SelfField);
            }
        }
        if let Some(id) = self.static_ctx {
            if let Some(v) = self.static_var(id, name) {
                return Some(Resolved::Var(v.clone()));
            }
            if self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, name), vec![])) {
                return Some(Resolved::StaticGetter(id));
            }
        }
        None
    }

    /// Reports a use in a local type of what is declared around it.
    fn check_outer(&self, name: &str, span: Span) -> Result<()> {
        if self.local_types.is_empty() || self.lookup_near(name).is_some() {
            return Ok(());
        }
        crate::local_types::check_use(&self.local_types, name, span)
    }

    fn lookup_global(&self, name: &str) -> Option<Resolved> {
        if let Some(v) = self.scopes[0].get(name) {
            return Some(Resolved::Var(v.clone()));
        }
        // Globals declared outside `main.swift`.
        let id = *self.struct_ids.get(FILE_GLOBALS)?;
        if self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, name), vec![])) {
            return Some(Resolved::StaticGetter(id));
        }
        self.statics.get(&(id, name.to_string())).map(|v| Resolved::Var(v.clone()))
    }

    /// The static stored property `name` of a type or of a class it inherits from.
    fn static_var(&self, id: StructId, name: &str) -> Option<&VarInfo> {
        let mut at = Some(id);
        while let Some(id) = at {
            if let Some(v) = self.statics.get(&(id, name.to_string())) {
                return Some(v);
            }
            at = self.struct_info(id).superclass;
        }
        None
    }

    /// The variable info for a static stored property's global symbol.
    fn static_by_unique(&self, unique: &str) -> Option<&VarInfo> {
        self.statics.values().find(|v| v.unique == unique)
    }

    /// A function declared inside a function body. It is visible in the
    /// rest of the enclosing scope (and to itself, for recursion).
    fn local_func(&mut self, f: &mut FuncDecl) -> Result<()> {
        if let Some(TypeRef { span, .. }) = f.ret.as_ref().and_then(opaque::first_opaque) {
            return Err(Diagnostic::error(*span, "opaque result types on local functions are not supported yet"));
        }
        let mut sig = self.signature(f, None)?;
        let key = local_func_key(&sig.name, &sig.labels);
        if self.scopes.last().unwrap().contains_key(&key) {
            return Err(redeclared::redeclaration(&sig.name, Some(&sig.labels), f.name_span));
        }
        self.counter += 1;
        sig.symbol = format!("{}_{}", sig.symbol, self.counter);
        f.symbol = sig.symbol.clone();
        self.all_sigs.insert(sig.symbol.clone(), sig.clone());
        let info = VarInfo { ty: Type::Void, mutable: false, unique: sig.symbol.clone() };
        self.scopes.last_mut().unwrap().insert(key, info);
        self.local_names.insert(sig.name.clone());

        // The body can use the variables of the enclosing functions. A
        // recursive function passes them on to itself, so its body is
        // checked again until all of them are known.
        let saved = (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth, self.nonisolated_ctx);
        let original = inout_capture::is_recursive(f).then(|| f.clone());
        let hoisted = self.boxed.hoisted.len();
        loop {
            (self.in_init, self.opt_depth) = (false, 0);
            self.enclosing = Some((self.self_ctx, self.static_ctx, self.nonisolated_ctx));
            let ctx = ClosureCtx { base: self.scopes.len(), captures: Vec::new(), nonescaping: true, function: true };
            self.closures.push(ctx);
            let scopes = self.scopes.len();
            let r = self.func_body(f, None);
            self.scopes.truncate(scopes);
            let captures = self.closures.pop().unwrap().captures;
            (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth, self.nonisolated_ctx) = saved;
            r?;
            let sig = self.all_sigs.get_mut(&f.symbol).expect("declared above");
            let known = std::mem::replace(&mut sig.captures, captures).len();
            match &original {
                Some(o) if known < sig.captures.len() => {
                    *f = o.clone();
                    self.boxed.hoisted.truncate(hoisted);
                }
                _ => return Ok(()),
            }
        }
    }

    /// A local function used as a value: a closure that calls it, and its
    /// type.
    fn local_func_value(&self, name: &str, span: Span, expected: Option<Type>) -> Option<Result<(Expr, Type)>> {
        let cands = self.local_funcs(name);
        if cands.is_empty() {
            return None;
        }
        let want = expected.map(|t| t.optional_inner().unwrap_or(t)).and_then(Type::func_parts);
        let sig = match (cands.as_slice(), want) {
            ([one], _) => *one,
            (_, Some((ps, r))) => *cands.iter().find(|s| s.param_types() == ps && s.ret == r)?,
            _ => return Some(Err(Diagnostic::error(span, format!("ambiguous use of '{name}'")))),
        };
        if sig.owned.contains(&true) {
            return Some(Err(Diagnostic::error(
                span,
                format!(
                    "functions with 'consuming' parameters of noncopyable types cannot be used as values yet ('{name}')"
                ),
            )));
        }
        let new = |kind| Expr::new(kind, span);
        let params: Vec<String> = (0..sig.params.len()).map(|i| format!("$arg{i}")).collect();
        let args = params.iter().zip(sig.labels.iter().zip(&sig.inouts)).map(|(p, (label, inout))| {
            let name = new(ExprKind::Name(p.clone()));
            let value = if *inout { new(ExprKind::InOut(Box::new(name))) } else { name };
            Arg { label: label.clone(), value }
        });
        let mut call = new(ExprKind::Call {
            callee: Callee::Name(name.to_string(), span),
            args: args.collect(),
            target: CallTarget::Unresolved,
        });
        if sig.is_async {
            call = new(ExprKind::Await(Box::new(call)));
        }
        if sig.throws.is_some() {
            call = new(ExprKind::Try(TryKind::Plain, Box::new(call)));
        }
        let closure = Closure {
            params: params.into_iter().map(|p| (p, None, span)).collect(),
            implicit_params: false,
            used_params: 0,
            ret: None,
            throws: sig.throws.is_some(),
            is_async: sig.is_async,
            trailing: false,
            delays: false,
            body: Block { stmts: vec![Stmt { kind: StmtKind::Expr(call), span }] },
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: sig.param_types(),
            ret_type: sig.ret,
            error: None,
        };
        let t = sig.value_type();
        Some(Ok((new(ExprKind::Closure(Box::new(closure))), t)))
    }

    /// Records a generic function template after checking what can be
    /// checked without type arguments.
    fn declare_generic(&mut self, f: FuncDecl) -> Result<()> {
        if is_builtin(&f.name) || is_builtin_type(&f.name) || self.struct_ids.contains_key(&f.name) {
            return Err(Diagnostic::error(
                f.name_span,
                format!("'{}' is already declared and cannot be redeclared as a function", f.name),
            ));
        }
        let mut placeholder = HashMap::new();
        for g in &f.generics {
            if placeholder.insert(g.name.clone(), Type::Int).is_some() {
                return Err(Diagnostic::error(g.span, format!("invalid redeclaration of '{}'", g.name)));
            }
            for (c, span) in &g.constraints {
                if !self.is_constraint(c) {
                    return Err(Diagnostic::error(*span, self.not_constraint(&g.name, c)));
                }
            }
        }
        // Check the signature's type names now, with stand-in type arguments.
        let saved = std::mem::replace(&mut self.type_params, placeholder);
        self.placeholders =
            f.generics.iter().map(|g| (g.name.clone(), g.constraints.iter().map(|c| c.0.clone()).collect())).collect();
        let r = self.signature(&f, None);
        self.placeholders.clear();
        self.type_params = saved;
        let sig = r?;
        noncopyable_generic_params(&f)?;
        let same = self
            .generic_funcs
            .get(&f.name)
            .is_some_and(|v| v.iter().any(|g| param_labels(g) == sig.labels && overloads::repeats(g, &f)));
        if same {
            return Err(redeclared::redeclaration(&sig.name, Some(&sig.labels), f.name_span));
        }
        self.generic_funcs.entry(f.name.clone()).or_default().push(f);
        Ok(())
    }

    /// Moves the generic methods of type `id` out of `methods` into
    /// `generic_methods`, after checking their signatures with stand-in
    /// type arguments. `outer` binds the type's own generic parameters.
    fn take_generic_methods(
        &mut self,
        id: StructId,
        methods: &mut Vec<FuncDecl>,
        outer: &HashMap<String, Type>,
    ) -> Result<()> {
        let (generic, plain): (Vec<FuncDecl>, Vec<FuncDecl>) =
            std::mem::take(methods).into_iter().partition(|m| !m.generics.is_empty());
        *methods = plain;
        for m in generic {
            let outer = &self.member_params(&m, outer);
            let mut params = outer.clone();
            for g in &m.generics {
                if outer.contains_key(&g.name) {
                    return Err(Diagnostic::error(
                        g.span,
                        format!("generic parameter '{}' shadows the type's generic parameter", g.name),
                    ));
                }
                if params.insert(g.name.clone(), Type::Int).is_some() {
                    return Err(Diagnostic::error(g.span, format!("invalid redeclaration of '{}'", g.name)));
                }
                for (c, span) in &g.constraints {
                    if !self.is_constraint(c) {
                        return Err(Diagnostic::error(*span, self.not_constraint(&g.name, c)));
                    }
                }
            }
            let saved = std::mem::replace(&mut self.type_params, params);
            self.placeholders = m
                .generics
                .iter()
                .map(|g| (g.name.clone(), g.constraints.iter().map(|c| c.0.clone()).collect()))
                .collect();
            let r = self.signature(&m, Some((id, m.mutating)));
            self.placeholders.clear();
            self.type_params = saved;
            let sig = r?;
            noncopyable_generic_params(&m)?;
            let key = (id, member_key(m.kind, &m.name), sig.labels.clone());
            if let Some((first, _)) = self.generic_methods.get(&key) {
                let more = self.generic_overloads.get(&key).into_iter().flatten().map(|m| &m.0);
                if [first].into_iter().chain(more).any(|g| overloads::repeats(g, &m)) {
                    return Err(redeclared::redeclaration(&sig.name, Some(&sig.labels), m.name_span));
                }
                self.generic_overloads.entry(key).or_default().push((m, outer.clone()));
                continue;
            }
            self.generic_methods.insert(key, (m, outer.clone()));
        }
        Ok(())
    }

    /// The type that declares the generic method `key`: `key.0` or, for a
    /// class, one that it inherits from. (Initializers are not inherited.)
    fn generic_owner(&self, key: &MethodKey) -> Option<StructId> {
        let mut id = key.0;
        while !self.generic_methods.contains_key(&(id, key.1.clone(), key.2.clone())) {
            if is_named(&key.1, "init") || key.1 == member_key(FuncKind::Static, FAILABLE) {
                return None;
            }
            id = self.struct_info(id).superclass?;
        }
        Some(id)
    }

    /// Whether a call with these arguments is one of the generic method
    /// `key`, since no other method of that name takes them.
    fn takes_generic(&mut self, key: &MethodKey, args: &[Arg], expected: Option<Type>, span: Span) -> bool {
        let all = self.generic_candidates(key);
        !all.is_empty()
            && !self.methods.get(key).cloned().is_some_and(|sig| {
                let sig = self.overload(key, sig, args, expected, span);
                sig.is_ok_and(|s| {
                    self.check_args(&mut args.to_vec(), &s).is_ok()
                        && !self.prefers_generic(&s, &all, args, expected, span)
                })
            })
    }

    /// The generic methods `key`: of the type that declares the first.
    fn generic_candidates(&self, key: &MethodKey) -> Vec<overloads::Candidate> {
        let Some(id) = self.generic_owner(key) else { return Vec::new() };
        let key = (id, key.1.clone(), key.2.clone());
        let more = self.generic_overloads.get(&key).into_iter().flatten();
        [&self.generic_methods[&key]]
            .into_iter()
            .chain(more)
            .map(|(decl, outer)| overloads::Candidate {
                decl: decl.clone(),
                owner: Some((id, decl.mutating)),
                outer: outer.clone(),
            })
            .collect()
    }

    /// Checks the generic methods of the class `id` against those that it
    /// inherits.
    fn check_generic_overrides(&self, id: StructId) -> Result<()> {
        let mut own: Vec<_> = self.generic_methods.iter().filter(|(k, _)| k.0 == id).collect();
        own.sort_by_key(|(_, (m, _))| m.name_span.start);
        for (key, (m, _)) in own.into_iter().filter(|(_, (m, _))| matches!(m.kind, FuncKind::Normal | FuncKind::Static))
        {
            let parent = self.struct_info(id).superclass;
            let same = parent.and_then(|p| self.generic_owner(&(p, key.1.clone(), key.2.clone())));
            let message = match (same, m.is_override) {
                _ if self.is_copied(id, m.name_span) => continue,
                (Some(p), true)
                    if !dynamic_self::same_constraints(
                        m,
                        &self.generic_methods[&(p, key.1.clone(), key.2.clone())].0,
                    ) =>
                {
                    "method does not override any method from its superclass"
                }
                (Some(_), true) => "overriding generic methods is not supported yet",
                (Some(_), false) => "overriding declaration requires an 'override' keyword",
                (None, true) => "method does not override any method from its superclass",
                (None, false) => continue,
            };
            return Err(Diagnostic::error(m.name_span, message));
        }
        Ok(())
    }

    /// The signature of the instance of generic method `key` for a call
    /// with `args`, if `key` names a generic method.
    fn generic_method_call(
        &mut self,
        key: &MethodKey,
        args: &[Arg],
        expected: Option<Type>,
        span: Span,
    ) -> Result<Option<FuncSig>> {
        let all = self.generic_candidates(key);
        if all.is_empty() {
            return Ok(None);
        }
        let symbol = self.generic_call(&all, args, expected, span)?;
        Ok(Some(self.all_sigs[&symbol].clone()))
    }

    /// The same for a call `T(args)` for the type `id`, unless another
    /// initializer takes the arguments.
    fn generic_init_call(
        &mut self,
        id: StructId,
        args: &[Arg],
        labels: &[Option<String>],
        expected: Option<Type>,
        span: Span,
    ) -> Result<Option<FuncSig>> {
        let key = (id, member_key(FuncKind::Init, "init"), labels.to_vec());
        if !self.takes_generic(&key, args, None, span) {
            return Ok(None);
        }
        self.generic_method_call(&key, args, expected, span)
    }

    /// Infers the type arguments of a call to generic function `decl` and
    /// returns the symbol of the matching instance, creating it if needed.
    fn instantiate(&mut self, decl: &FuncDecl, args: &[Arg], expected: Option<Type>, span: Span) -> Result<String> {
        self.instantiate_in(decl, None, &HashMap::new(), args, expected, span)
    }

    /// `instantiate` for a function or for a generic method of type `owner`
    /// (whose own generic parameters, for an instance of a generic type,
    /// are `outer`).
    fn instantiate_in(
        &mut self,
        decl: &FuncDecl,
        owner: Option<(StructId, bool)>,
        outer: &HashMap<String, Type>,
        args: &[Arg],
        expected: Option<Type>,
        span: Span,
    ) -> Result<String> {
        let names: Vec<String> = decl.generics.iter().map(|g| g.name.clone()).collect();
        let mut bound: HashMap<String, Type> = HashMap::new();
        let mut unknown: Option<Span> = None;
        // Plain arguments first, then key paths; closures then see the
        // parameter types those fixed, as in `map(xs) { $0 * 2 }`. What needs
        // its type from the others, such as `.some(1)`, is last.
        for turn in 0..4 {
            let closures = turn == 2;
            for (a, p) in args.iter().zip(&decl.params) {
                // `Int.init`, which the parameter types choose, too.
                let of_type = matches!(&p.ty.kind, TypeRefKind::Func(..))
                    && matches!(&a.value.kind, ExprKind::Member(base, ..) if self.may_name_type(base));
                // `apply(max, 1, 2)`: so do they for a generic function.
                let generic = matches!(&p.ty.kind, TypeRefKind::Func(..)) && self.is_generic_function(&a.value);
                let its_turn = match &a.value.kind {
                    ExprKind::Closure(_) => 2,
                    _ if of_type || generic => 2,
                    _ if is_implicit_member(&a.value) => 3,
                    // (`set(\.tags, to: [])`: the key path says it.)
                    _ if takes_type(&a.value) && key_paths::gives_value(&p.ty, args, &decl.params) => 3,
                    _ => key_paths::is_key_path(&a.value) as i32,
                };
                if its_turn != turn {
                    continue;
                }
                let saved_params = self.type_params.clone();
                self.type_params.extend(outer.iter().map(|(k, v)| (k.clone(), *v)));
                let new_owner = owner.map(|o| o.0).or(self.sig_owner);
                let saved_owner = std::mem::replace(&mut self.sig_owner, new_owner);
                let mut hint = self.partial_type(&p.ty, &names, &bound).filter(|t| closures || !has_unknown(*t));
                let open = |t: Option<Type>| {
                    t.and_then(Type::func_parts).is_some_and(|(ps, _)| ps.iter().any(|t| has_unknown(*t)))
                };
                // `let add: (Int) -> (Int) -> Int = curry(+)`: the result says it.
                if closures
                    && open(hint)
                    && let (Some(r), Some(want)) = (&decl.ret, expected)
                {
                    for want in [want, want.without_optionals()] {
                        let mut told = bound.clone();
                        if open(hint) && unify(r, want, &names, &mut told, span, &self.instance_args).is_ok() {
                            hint = self.partial_type(&p.ty, &names, &told).filter(|t| !open(Some(*t))).or(hint);
                        }
                    }
                }
                if of_type && open(hint) {
                    hint = None;
                }
                // `reduce(into: [:]) { $0[$1] = 1 }`: the closure says it.
                if closures
                    && let (Some(want), TypeRefKind::Func(takes, ..)) = (hint, &p.ty.kind)
                    && let Some(TypeRefKind::Generic(inout, of)) = takes.first().map(|t| &t.kind)
                    && inout == INOUT
                    && let TypeRefKind::Name(r) = &of[0].kind
                    && names.contains(r)
                    && !bound.contains_key(r)
                    && let Some((lit, _)) = args.iter().zip(&decl.params).find(|(a, p)| {
                        is_empty_literal(&a.value) && matches!(&p.ty.kind, TypeRefKind::Name(n) if n == r)
                    })
                {
                    self.type_params = saved_params.clone();
                    if let Some(t) = self.filled_literal(&lit.value, &a.value, want) {
                        bound.insert(r.clone(), t);
                        hint = self.partial_type(&p.ty, &names, &bound);
                    }
                }
                // `mapped(xs) { .some($0) }`: the result says it.
                if closures
                    && hint.is_some_and(has_unknown)
                    && gives_implicit_member(&a.value)
                    && let (Some(r), Some(want)) = (&decl.ret, expected)
                {
                    let mut told = bound.clone();
                    if unify(r, want.without_optionals(), &names, &mut told, span, &self.instance_args).is_ok() {
                        hint = self.partial_type(&p.ty, &names, &told);
                    }
                }
                // `\.name` for a `KeyPath<T, V>`: `T` may be known.
                let path = match &p.ty.kind {
                    TypeRefKind::Generic(k, of) if key_paths::is_key_path(&a.value) => {
                        let mut root = self.partial_type(&of[0], &names, &bound).filter(|t| !has_unknown(*t));
                        // `people.sorted(by: ascending(\.age))`: the result says it.
                        if let (None, Some(r), Some(want)) = (root, &decl.ret, expected) {
                            let mut told = bound.clone();
                            let want = want.without_optionals();
                            if unify(r, want, &names, &mut told, span, &self.instance_args).is_ok() {
                                root = self.partial_type(&of[0], &names, &told).filter(|t| !has_unknown(*t));
                            }
                        }
                        Some((k, root))
                    }
                    _ => None,
                };
                // `[]` for an `S: Sequence` with `S.Element == T`: a `[T]`.
                // And `0..<16` a range of `T`.
                let literal = matches!(a.value.kind, ExprKind::ArrayLit(_)) || is_literal_range(&a.value);
                if let (true, TypeRefKind::Name(n), None) = (literal, &p.ty.kind, hint)
                    && let Some(g) = decl.generics.iter().find(|g| g.name == *n)
                {
                    let element = g.assoc_reqs.iter().find_map(|r| match r {
                        AssocReq::Same(m, _, tr) if m == "Element" => Some(tr),
                        _ => None,
                    });
                    let element = element.and_then(|tr| self.partial_type(tr, &names, &bound));
                    let element = element.filter(|t| !has_unknown(*t));
                    hint = match literal_range(&a.value) {
                        None => element.map(Type::array),
                        Some(range) => match element.filter(|t| t.is_integer() && *t != Type::Int) {
                            Some(t) => Some(self.generic_type(range, vec![t], span)?),
                            None => None,
                        },
                    };
                }
                // An empty literal says nothing: the result might, or a
                // closure's parameters.
                let empty = says_nothing(&a.value);
                // (The bounds of `1...6` can be of any type of number.)
                let range = is_literal_range(&a.value);
                if (empty || range)
                    && hint.is_none()
                    && let (Some(r), Some(want)) = (&decl.ret, expected)
                {
                    let mut told = bound.clone();
                    if unify(r, want, &names, &mut told, span, &self.instance_args).is_ok() {
                        hint = self.partial_type(&p.ty, &names, &told).filter(|t| !has_unknown(*t));
                        if range {
                            hint = hint.filter(|t| {
                                let Type::Struct(id) = t else { return false };
                                let args = &self.struct_info(*id).type_args;
                                args.as_ref().is_some_and(|(_, of)| of.iter().all(|t| t.is_numeric()))
                            });
                        }
                    }
                }
                if hint.is_none() && (is_literal_expr(&a.value) || matches!(a.value.kind, ExprKind::Str(_))) {
                    let combined = self.combined_type(decl, args, p, &names, &bound);
                    self.type_params = saved_params.clone();
                    hint = self
                        .literal_hint(decl, args, &a.value, p, expected, &bound)
                        .or(combined.filter(|t| self.takes_literal(&a.value, *t)))
                        .filter(|t| !overloads::has_fraction(&a.value) || !t.is_integer());
                }
                let mut told = None;
                if let (None, TypeRefKind::Generic(n, of)) = (hint, &p.ty.kind)
                    && matches!(&a.value.kind, ExprKind::Call { callee: Callee::Name(c, _), .. } if c == n)
                {
                    let known = of.iter().map(|t| self.partial_type(t, &names, &bound).filter(|t| !has_unknown(*t)));
                    told = Some((n.clone(), known.collect()));
                }
                if empty && hint.is_none() {
                    unknown.get_or_insert(a.value.span);
                    self.sig_owner = saved_owner;
                    self.type_params = saved_params;
                    continue;
                }
                self.sig_owner = saved_owner;
                self.type_params = saved_params;
                let mut probe = match &a.value.kind {
                    ExprKind::InOut(inner) => (**inner).clone(),
                    _ => a.value.clone(),
                };
                // `show(.warning)`: of a type that an extension of `P` says.
                if turn == 3
                    && hint.is_none()
                    && let TypeRefKind::Name(n) = &p.ty.kind
                    && let Some(g) = decl.generics.iter().find(|g| g.name == *n)
                {
                    self.protocol_static(&mut probe, g.constraints.iter().map(|c| c.0.clone()));
                }
                let saved_boxed = self.boxed.clone();
                self.nonescaping_arg =
                    self.is_closure(&probe) && matches!(p.ty.kind, TypeRefKind::Func(..)) && !p.escaping;
                // `twice { $0 + 1 }`: the literals say it.
                if closures && open(hint) {
                    crate::closure_types::infer(&mut probe);
                } else if hint.is_none()
                    && p.variadic
                    && let ExprKind::ArrayLit(all) = &mut probe.kind
                {
                    all.iter_mut().for_each(crate::closure_types::infer);
                    // (Those that say nothing get their types from the others.)
                    let open = |x: &Expr| crate::closure_types::untyped(x).is_some();
                    if !all.iter().all(open) {
                        all.retain(|x| !open(x));
                    }
                }
                let called = hint.is_none() && expected.is_some() && matches!(probe.kind, ExprKind::Call { .. });
                let untouched = (closures || called).then(|| probe.clone());
                self.told_arguments = told;
                let mut t = match path {
                    Some((k, root)) => self.key_path_type(&probe, root, k),
                    None => self.expr(&mut probe, hint),
                };
                // `let all: [any P] = xs.map { S($0) }`: the result says what the closure gives.
                if let (Some(mut again), Some(r), Some(want)) = (untouched, &decl.ret, expected) {
                    if closures {
                        let given = t.as_ref().ok().copied();
                        if let Some(wanted) = self.wanted_closure(&p.ty, r, want, given, (&names, &bound), owner, outer)
                            && self.expr(&mut again, Some(wanted)).is_ok()
                        {
                            t = Ok(wanted);
                        }
                    } else if t.is_err() {
                        // `people.sorted(by: by(\.age, then: by(\.name)))`: the result says it.
                        let mut told = bound.clone();
                        if unify(r, want, &names, &mut told, span, &self.instance_args).is_ok()
                            && let Some(wanted) = self.partial_type(&p.ty, &names, &told).filter(|t| !has_unknown(*t))
                            && let Ok(found) = self.expr(&mut again, Some(wanted))
                        {
                            t = Ok(found);
                        }
                    }
                }
                self.nonescaping_arg = false;
                self.boxed = saved_boxed;
                let t = t?;
                unify(&p.ty, t, &names, &mut bound, a.value.span, &self.instance_args)?;
                self.unify_bounds(&p.ty, t, &names, &mut bound, a.value.span)?;
            }
            // `same(1, nil)`: `T` is an optional.
            for (a, p) in args.iter().zip(&decl.params) {
                let (ExprKind::Nil, TypeRefKind::Name(n)) = (&a.value.kind, &p.ty.kind) else { continue };
                let fits = |c: &str| matches!(c, "Equatable" | "Hashable" | "Sendable" | "Encodable" | "Decodable");
                if let Some(g) = decl.generics.iter().find(|g| g.name == *n)
                    && g.constraints.iter().all(|(c, _)| fits(c))
                    && let Some(&t) = bound.get(n)
                    && t.optional_inner().is_none()
                {
                    bound.insert(n.clone(), Type::optional(t));
                }
            }
            // `where S.Element == (K, V)` says what `K` and `V` are.
            for g in &decl.generics {
                // `where T == S.Element` says what `T` is.
                if !bound.contains_key(&g.name) {
                    for req in &g.assoc_reqs {
                        if let AssocReq::Same(m, _, tr) = req
                            && m.is_empty()
                            && let Some(t) = self.partial_type(tr, &names, &bound)
                            && !has_unknown(t)
                        {
                            bound.insert(g.name.clone(), t);
                            break;
                        }
                    }
                }
                let Some(&base) = bound.get(&g.name) else { continue };
                for req in &g.assoc_reqs {
                    if let AssocReq::Same(m, _, tr) | AssocReq::Inherits(m, _, tr) = req
                        && let Ok(t) = self.member_type(base, m, span)
                        && let Some(t) = self.told_type(req, t)
                    {
                        let mut told = bound.clone();
                        // A type that differs is reported with the other requirements.
                        if unify(tr, t, &names, &mut told, span, &self.instance_args).is_ok() {
                            bound = told;
                        }
                    }
                }
            }
        }
        if let (Some(r), Some(want)) = (&decl.ret, expected)
            && names.iter().any(|n| !bound.contains_key(n))
        {
            unify(r, want, &names, &mut bound, span, &self.instance_args)?;
        }
        // `run { 1 }` for a `() throws(E) -> T`: nothing throws.
        for g in &decl.generics {
            if !bound.contains_key(&g.name) && throws_param(decl, &g.name) {
                bound.insert(g.name.clone(), never_type());
            }
        }
        for g in &decl.generics {
            // The type that an `any P.Type` holds.
            if self.has_metatypes
                && let Some(&t) = bound.get(&g.name)
                && let Some(ps) = t.existential_protos()
                && let Some(i) = decl.params.iter().position(|p| metatypes::metatype_param(&p.ty) == Some(&g.name))
                && args.get(i).is_some_and(|a| self.names_held_type(&a.value))
            {
                let all = self.protocol_closure(ps);
                if g.constraints.iter().all(|(c, _)| all.contains(c))
                    && let Some(symbol) = self.opened_generic(decl, owner, outer, &bound, &g.name, span)?
                {
                    return Ok(symbol);
                }
            }
            let Some(&t) = bound.get(&g.name) else {
                if let Some(at) = unknown {
                    return Err(Diagnostic::error(at, "empty collection literal requires an explicit type"));
                }
                return Err(Diagnostic::error(span, format!("generic parameter '{}' could not be inferred", g.name)));
            };
            if !g.noncopyable && self.is_noncopyable(t) {
                return Err(Diagnostic::error(
                    span,
                    format!(
                        "noncopyable type '{t}' cannot be substituted for copyable generic parameter '{}' in '{}'",
                        g.name, decl.name
                    ),
                )
                .with_note(format!("declare it as '{}: ~Copyable'", g.name)));
            }
            for (c, _) in &g.constraints {
                // (`any Error` is an `Error` itself.)
                let error = c == "Error" && t == Type::any_error() && throws_param(decl, &g.name);
                if !error && !self.conforms_to(t, c) {
                    // The function gets what an `any P` holds, but not of `x as any P`.
                    let kept = args.iter().zip(&decl.params).any(|(a, p)| {
                        matches!(a.value.kind, ExprKind::Cast { kind: CastKind::As, .. })
                            && standins::mentions(&p.ty, &g.name)
                    });
                    if !kept
                        && t.existential_protos().is_some_and(|ps| self.protocol_closure(ps).contains(c))
                        && let Some(symbol) = self.opened_generic(decl, owner, outer, &bound, &g.name, span)?
                    {
                        return Ok(symbol);
                    }
                    let what = match (owner, decl.kind) {
                        (_, FuncKind::Init) => "initializer",
                        (None, _) => "global function",
                        (_, FuncKind::Static) => "static method",
                        _ => "instance method",
                    };
                    let name = match decl.kind {
                        FuncKind::Init => format!("init({})", labels_str(&param_labels(decl))),
                        _ => decl.name.clone(),
                    };
                    let must = if self.user_classes.contains(c) { "inherit from" } else { "conform to" };
                    return Err(Diagnostic::error(span, format!("{what} '{name}' requires that '{t}' {must} '{c}'")));
                }
            }
        }
        self.instance(decl, owner, outer, bound, span)
    }

    /// The type that a closure argument for the parameter type `takes` needs
    /// for a call that gives a `ret` to give a `want`, if its own type `has`
    /// (`None` for one that can't be checked alone) does not lead to that.
    #[allow(clippy::too_many_arguments)]
    fn wanted_closure(
        &mut self,
        takes: &TypeRef,
        ret: &TypeRef,
        want: Type,
        has: Option<Type>,
        (names, bound): (&[String], &HashMap<String, Type>),
        owner: Option<(StructId, bool)>,
        outer: &HashMap<String, Type>,
    ) -> Option<Type> {
        let TypeRefKind::Func(_, gives, ..) = &takes.kind else { return None };
        if !names.iter().any(|n| !bound.contains_key(n) && standins::mentions(gives, n) && standins::mentions(ret, n)) {
            return None;
        }
        let saved_params = self.type_params.clone();
        self.type_params.extend(outer.iter().map(|(k, v)| (k.clone(), *v)));
        let new_owner = owner.map(|o| o.0).or(self.sig_owner);
        let saved_owner = std::mem::replace(&mut self.sig_owner, new_owner);
        let span = takes.span;
        let mut found = None;
        let mut own = bound.clone();
        let led = has.is_some_and(|t| unify(takes, t, names, &mut own, span, &self.instance_args).is_ok());
        let gets = if led { self.partial_type(ret, names, &own) } else { None };
        if !gets.is_some_and(|t| has_unknown(t) || self.convertible(t, want)) {
            for want in [Some(want), Some(want.without_optionals()).filter(|t| *t != want)].into_iter().flatten() {
                let mut told = bound.clone();
                if unify(ret, want, names, &mut told, span, &self.instance_args).is_ok() {
                    found = self.partial_type(takes, names, &told).filter(|t| !has_unknown(*t) && Some(*t) != has);
                    if found.is_some() {
                        break;
                    }
                }
            }
        }
        (self.sig_owner, self.type_params) = (saved_owner, saved_params);
        found
    }

    /// Whether `e`, which is not checked yet, calls what does not return.
    fn never_returns(&self, e: &Expr) -> bool {
        let ExprKind::Call { callee: Callee::Name(n, _) | Callee::Method(_, n, _), .. } = &e.kind else { return false };
        n == "fatalError" && !self.funcs.keys().any(|k| k.0 == *n) || self.never_names.contains(n)
    }

    /// The symbol of the instance of `decl` (see `instantiate_in`) for the
    /// type arguments `bound`, which meet its constraints.
    fn instance(
        &mut self,
        decl: &FuncDecl,
        owner: Option<(StructId, bool)>,
        outer: &HashMap<String, Type>,
        bound: HashMap<String, Type>,
        span: Span,
    ) -> Result<String> {
        let types: Vec<Type> = decl.generics.iter().map(|g| bound[&g.name]).collect();
        // (A method's can name associated types of its owner.)
        let around = self.sig_owner;
        self.sig_owner = owner.map(|o| o.0).or(around);
        let met =
            self.check_assoc_reqs(&format!("global function '{}'", decl.name), &decl.generics, outer, &bound, span);
        self.sig_owner = around;
        met?;
        let labels = param_labels(decl);
        let name = match owner {
            Some((id, _)) => format!("{}.{}", self.struct_info(id).name, member_key(decl.kind, &decl.name)),
            None => decl.name.clone(),
        };
        // (Others can have the same name and labels.)
        let key = (format!("{name}@{}", decl.name_span.start), labels, types);
        if let Some(sym) = self.instances.get(&key) {
            return Ok(sym.clone());
        }
        if self.instances.len() >= 10_000 {
            return Err(Diagnostic::error(
                span,
                "too many generic instantiations (is a generic function recursive on ever larger types?)",
            ));
        }
        let mut inst = decl.clone();
        inst.generics.clear();
        let mut params = outer.clone();
        params.extend(bound);
        let saved = std::mem::replace(&mut self.type_params, params.clone());
        let r = self.signature(&inst, owner);
        self.type_params = saved;
        let mut sig = r?;
        self.counter += 1;
        sig.symbol = format!("{}__G{}", sig.symbol, self.counter);
        inst.symbol = sig.symbol.clone();
        self.all_sigs.insert(sig.symbol.clone(), sig.clone());
        self.instances.insert(key, sig.symbol.clone());
        self.pending.push((inst, params, owner));
        Ok(sig.symbol)
    }

    /// Whether `t` is, or stands for, a type of references.
    fn may_be_weak(&self, t: Type) -> bool {
        match t {
            Type::Class(_) | Type::Unknown => true,
            Type::Struct(id) | Type::Enum(id) => standins::is_stand_in(&self.struct_info(id).name),
            _ => self.holds_objects(t),
        }
    }

    /// The instance of generic type `name` for `types`, created on first use.
    fn generic_type(&mut self, name: &str, types: Vec<Type>, span: Span) -> Result<Type> {
        if name == metatypes::METATYPE {
            self.has_metatypes = true;
            // (`type(of:)` of each type that `Any` can hold gives one more.)
            if let [t] = types[..]
                && self.metatype_of(t).is_some_and(|inner| self.metatype_of(inner).is_some())
            {
                return Ok(t);
            }
        }
        // (Their results are `Void`.)
        let results = ["Task", "__ThrowingTask", "CheckedContinuation", "UnsafeContinuation"].contains(&name);
        let types: Vec<Type> = types.into_iter().map(|t| if results { t.as_result() } else { t.as_value() }).collect();
        match (name, types.as_slice()) {
            ("Array", [t]) => return Ok(Type::array(*t)),
            ("Optional", [t]) => return Ok(Type::optional(*t)),
            ("Dictionary", [k, v]) => return Ok(Type::dict(*k, *v)),
            // `Task<Success, Never>` and throwing `Task<Success, any Error>`.
            ("Task", [s, f]) if !self.user_task => {
                let never = matches!(f, Type::Enum(id) if self.structs[id.0 as usize].name == "Never");
                if *s == Type::Void {
                    let name = if never { "__VoidTask" } else { "__ThrowingVoidTask" };
                    return self.resolve_type(&TypeRef { kind: TypeRefKind::Name(name.into()), span });
                }
                let name = if never { "Task" } else { "__ThrowingTask" };
                return self.generic_type(name, vec![*s], span);
            }
            // `CheckedContinuation<T, Never>` and throwing
            // `CheckedContinuation<T, any Error>` (and the unsafe ones).
            ("CheckedContinuation" | "UnsafeContinuation", [t, f]) if !self.generic_types.contains_key(name) => {
                let never = matches!(f, Type::Enum(id) if self.structs[id.0 as usize].name == "Never");
                let n = match (never, *t == Type::Void) {
                    (true, true) => "__VoidContinuation",
                    (true, false) => "__Continuation",
                    (false, true) => "__VoidThrowingContinuation",
                    (false, false) => "__ThrowingContinuation",
                };
                if *t == Type::Void {
                    return self.resolve_type(&TypeRef { kind: TypeRefKind::Name(n.into()), span });
                }
                return self.generic_type(n, vec![*t], span);
            }
            // `ThrowingTaskGroup<ChildTaskResult, Failure>`.
            ("ThrowingTaskGroup", [s, _]) if matches!(self.generic_types.get(name), Some(Item::Struct(d)) if stdlib::is_library(d.name_span)) =>
            {
                return self.generic_type(name, vec![*s], span);
            }
            // `weak var x: Int?` in a struct.
            ("__Weakly" | "__Unownedly", [t]) if !self.may_be_weak(*t) => {
                let (word, some) = if name == "__Weakly" { ("weak", "?") } else { ("unowned", "") };
                let message = format!("'{word}' may only be applied to class types, not '{t}{some}'");
                return Err(Diagnostic::error(span, message));
            }
            ("UnsafeMutablePointer" | "UnsafePointer", [t]) => {
                if !self.has_c_layout(*t) && self.generic_types.contains_key("__Slots") {
                    let kind = if self.is_noncopyable(*t) { slots::OWNED } else { slots::slots_name(name) };
                    return self.generic_type(kind, vec![*t], span);
                }
                if matches!(t, Type::Struct(_)) {
                    self.pointer_structs.push((*t, span));
                } else if !is_c_scalar(*t) && t.pointer_info().is_none() && !has_unknown(*t) {
                    return Err(Diagnostic::error(
                        span,
                        format!(
                            "pointers to '{t}' are not supported yet (only to integers, floating point, Bool, \
                             pointers and structs of those)"
                        ),
                    ));
                }
                return Ok(Type::pointer(*t, name == "UnsafeMutablePointer"));
            }
            ("VolatileMappedRegister", [t])
                if t.int_info().is_none()
                    && !has_unknown(*t)
                    && matches!(self.generic_types.get(name), Some(Item::Struct(s)) if stdlib::is_library(s.name_span)) =>
            {
                return Err(Diagnostic::error(
                    span,
                    format!("volatile registers hold fixed-width integers, not '{t}'"),
                ));
            }
            _ => {}
        }
        // While inferring, a type argument may still be unknown.
        if types.iter().any(|t| has_unknown(*t)) && self.generic_types.contains_key(name) {
            return Ok(Type::Unknown);
        }
        let Some(item) = self.generic_types.get(name).cloned() else {
            if self.struct_ids.contains_key(name) || is_builtin_type(name) {
                return Err(Diagnostic::error(span, format!("cannot specialize non-generic type '{name}'")));
            }
            return Err(Diagnostic::error(span, format!("cannot find type '{name}' in scope")));
        };
        if let Some((outer, member)) = self.generic_parent(name) {
            let outer = self.generic_type(outer, types, span)?;
            return if outer == Type::Unknown { Ok(outer) } else { self.member_type(outer, member, span) };
        }
        let (generics, decl_span, is_enum, is_class, mut noncopyable) = match &item {
            Item::Struct(s) => (s.generics.clone(), s.name_span, false, s.is_class, s.noncopyable),
            Item::Enum(e) => (e.generics.clone(), e.name_span, true, false, e.noncopyable),
            _ => unreachable!(),
        };
        // Conditionally `Copyable`: copyable when the named parameters are.
        if noncopyable && let Some(params) = self.conditional_copyable.get(name) {
            noncopyable = generics.iter().zip(&types).any(|(g, &t)| params.contains(&g.name) && self.is_noncopyable(t));
        }
        // Noncopyable structs are represented as classes.
        let is_class = is_class || (noncopyable && !is_enum);
        if generics.len() != types.len() {
            let how = if types.len() > generics.len() { "many" } else { "few" };
            return Err(Diagnostic::error(
                span,
                format!(
                    "generic type '{name}' specialized with too {how} type parameters (got {}, but expected {})",
                    types.len(),
                    generics.len()
                ),
            ));
        }
        for (g, &t) in generics.iter().zip(&types) {
            if !g.noncopyable && self.is_noncopyable(t) {
                return Err(Diagnostic::error(
                    span,
                    format!(
                        "noncopyable type '{t}' cannot be substituted for copyable generic parameter '{}' in '{name}'",
                        g.name
                    ),
                )
                .with_note(format!("declare it as '{}: ~Copyable'", g.name)));
            }
            // (An `Int` may stand for a parameter that conforms, as in
            // `f<T: P>(_: G<T>)` and the library's `Slice<Self>`.)
            let stands =
                self.open_args || !self.placeholders.is_empty() && t == Type::Int && stdlib::is_library(g.span);
            for (c, _) in &g.constraints {
                if !stands && !self.conforms_to(t, c) {
                    let span = if stdlib::is_library(span) { self.user_span } else { span };
                    let message = if self.user_classes.contains(c) {
                        format!("'{name}' requires that '{t}' inherit from '{c}'")
                    } else if c == crate::value_generics::COUNT {
                        let parameter = if stdlib::is_library(g.span) { "count" } else { &g.name };
                        format!("cannot pass type '{t}' as a value for generic value '{parameter}'")
                    } else {
                        format!("type '{t}' does not conform to protocol '{c}'")
                    };

                    return Err(Diagnostic::error(span, message));
                }
            }
        }
        if self.placeholders.is_empty() && generics.iter().any(|g| !g.assoc_reqs.is_empty()) {
            let bound = generics.iter().map(|g| g.name.clone()).zip(types.iter().copied()).collect();
            self.check_assoc_reqs(&format!("'{name}'"), &generics, &HashMap::new(), &bound, span)?;
        }
        self.type_instance(name, types, item, is_class, noncopyable, None, (decl_span, span))
    }

    /// The instance of the generic type `name`, declared by `item`, for
    /// `types`. (`builtin`: it only holds the members that extensions add to
    /// this built-in type; the spans are those of the declaration and the
    /// use.)
    #[allow(clippy::too_many_arguments)]
    fn type_instance(
        &mut self,
        name: &str,
        types: Vec<Type>,
        item: Item,
        is_class: bool,
        noncopyable: bool,
        builtin: Option<Type>,
        (decl_span, span): (Span, Span),
    ) -> Result<Type> {
        // The type around it, which may need this one, comes first.
        let outer = match self.generic_around(name) {
            Some((outer, count)) => Some((outer, count, self.generic_type(outer, types[..count].to_vec(), span)?)),
            None => None,
        };
        let key = (name.to_string(), types.clone());
        if let Some(&id) = self.type_instances.get(&key) {
            return match self.broken_instances.get(&id) {
                Some(d) => Err(d.clone()),
                None => Ok(self.nominal_type(id)),
            };
        }
        // A generic template's signature, checked with stand-in type
        // arguments (`Int`): only its shape matters, so no instance is
        // made (`Result<Int, Int>` would not type-check).
        if !self.placeholders.is_empty() {
            return Ok(Type::Unknown);
        }
        let generics = match &item {
            Item::Struct(s) => s.generics.clone(),
            Item::Enum(e) => e.generics.clone(),
            _ => unreachable!(),
        };
        let inherits = matches!(&item, Item::Struct(s) if s.superclass.is_some());
        let written = |types: &[Type]| types.iter().map(|t| swift_type_name(*t)).collect::<Vec<_>>().join(", ");
        let mut inst_name = format!("{name}<{}>", written(&types));
        // In an instance of the type around it.
        let mut around = HashMap::new();
        if let Some((outer, count, t)) = outer {
            let (short, outer) = (&name[outer.len()..], t);
            let Some(id) = self.member_owner(outer) else { return Ok(outer) };
            around = self.instance_params.get(&id).cloned().unwrap_or_default();
            inst_name = format!("{}{short}<{}>", self.struct_info(id).name, written(&types[count..]));
        }
        // Generic types are specialized, so one that holds a bigger
        // instance of itself (`var next: Node<Node>?`) would never end.
        let mut same = self.around.iter().filter(|(t, _)| t == name).map(|(_, n)| n.len());
        let grows = same.clone().count() >= MAX_GROWTH && same.next_back().is_some_and(|n| n < inst_name.len());
        let nesting = inst_name.matches('<').count();
        let owner = self.self_ctx.map(|c| c.0).or(self.static_ctx);
        let own = owner.and_then(|o| self.instance_args.of.get(&o)).is_some_and(|(template, _)| template == name);
        self.deep_instances += usize::from(nesting > if own { 8 } else { 12 });
        if grows || nesting > 32 || self.deep_instances > MAX_DEEP {
            return Err(Diagnostic::error(span, format!("generic type '{name}' {TOO_DEEP}"))
                .with_note("a generic type cannot contain an instance of itself with a larger type argument"));
        }
        if inherits {
            return self.need_copy(name, &types, inst_name, span);
        }
        let root = nested::Instance { id: StructId(0), template: name.to_string(), name: inst_name, item };
        let mut made = vec![root];
        let mut next = 0;
        while next < made.len() {
            let nested::Instance { template, name, item, .. } = &made[next];
            let (template, name) = (template.clone(), name.clone());
            let (is_class, noncopyable, decl_span) = match item {
                _ if next == 0 => (is_class, noncopyable, decl_span),
                Item::Struct(s) => (s.is_class || s.noncopyable, s.noncopyable, s.name_span),
                Item::Enum(e) => (false, e.noncopyable, e.name_span),
                _ => unreachable!(),
            };
            let id = StructId(self.structs.len() as u32);
            self.structs.push(StructInfo {
                name: name.clone(),
                is_enum: matches!(item, Item::Enum(_)),
                is_class,
                noncopyable,
                is_actor: false,
                fields: Vec::new(),
                cases: Vec::new(),
                raw_type: None,
                superclass: None,
                own_start: 0,
                type_args: Some((template.clone(), types.clone())),
                builtin,
            });
            if matches!(item, Item::Enum(e) if e.cases.iter().any(|c| !c.payload.is_empty())) {
                self.payload_enums.insert(id);
            }
            self.struct_ids.insert(name.clone(), id);
            self.struct_spans.push(decl_span);
            STRUCT_NAMES.with(|n| n.borrow_mut().push(name.clone()));
            self.type_instances.insert((template.clone(), types.clone()), id);
            self.instance_args.of.insert(id, (template.clone(), types.clone()));
            made[next].id = id;
            for (nested, item) in self.nested_templates(&template) {
                let name = format!("{name}{}", &nested[template.len()..]);
                made.push(nested::Instance { id, template: nested, name, item });
            }
            next += 1;
        }

        let mut bound = around;
        bound.extend(generics.iter().map(|g| g.name.clone()).zip(types));
        let id = made[0].id;
        let saved = self.type_params.clone();
        self.note_derived(id);
        // `Self` means this type, whatever type uses it first.
        let around = (self.self_ctx.take(), self.static_ctx.take());
        let filling = std::mem::replace(&mut self.filling, true);
        self.around.push((name.to_string(), made[0].name.clone()));
        let r = self.fill_instances(made, bound);
        self.around.pop();
        self.filling = filling;
        self.type_params = saved;
        (self.self_ctx, self.static_ctx) = around;
        if let Err(d) = r {
            // Before every declaration is known, what is missing may still come.
            if self.ready {
                self.broken_instances.insert(id, d.clone());
            }
            return Err(d);
        }
        if self.ready {
            self.finish_instances()?;
        }
        Ok(self.nominal_type(id))
    }

    /// Registers the members of a new instance and of the types nested in
    /// it, with the type arguments `bound`.
    fn fill_instances(&mut self, made: Vec<nested::Instance>, bound: HashMap<String, Type>) -> Result<()> {
        // Inside its own declaration, the bare name means this instance.
        let mut params: Vec<HashMap<String, Type>> = Vec::new();
        for (i, m) in made.iter().enumerate() {
            let mut all = bound.clone();
            // The aliases of the types around it.
            let outer = made.iter().position(|o| m.template.rsplit_once('.').is_some_and(|(n, _)| n == o.template));
            if let Some(outer) = outer {
                all.extend(params[outer].clone());
            }
            all.extend(self.nested_names(&made, i));
            self.type_params = all;
            let own = (!self.struct_info(m.id).is_class).then_some(m.id);
            let saved = std::mem::replace(&mut self.sig_owner, own);
            let r = self.instance_aliases(&m.template, &m.name);
            self.sig_owner = saved;
            r?;
            params.push(self.type_params.clone());
            self.instance_params.insert(m.id, self.type_params.clone());
        }
        for (m, params) in made.iter().zip(&params) {
            self.type_params = params.clone();
            self.register_conformances(m.id, &m.template)?;
        }
        for (m, params) in made.into_iter().zip(params).rev() {
            self.type_params = params.clone();
            let item = self.instance_decls(m.id, m.item, &m.name)?;
            self.instance_items.push(InstanceItem { id: m.id, item, params, finished: false });
        }
        Ok(())
    }

    /// What the aliases declared in the generic type `name` mean in its
    /// instance `inst_name`, whose type arguments are in `type_params`.
    fn instance_aliases(&mut self, name: &str, inst_name: &str) -> Result<()> {
        let mut left = self.generic_aliases.get(name).cloned().unwrap_or_default();
        while !left.is_empty() {
            // One can mention a later one.
            let count = left.len();
            let mut first = None;
            left.retain(|(member, ty)| match self.resolve_type(ty) {
                Ok(t) => {
                    self.type_params.insert(member.clone(), t);
                    self.aliases.insert(format!("{inst_name}.{member}"), t);
                    false
                }
                Err(e) => {
                    first.get_or_insert(e);
                    true
                }
            });
            if left.len() == count {
                return Err(first.unwrap());
            }
        }
        Ok(())
    }

    /// Leaves out the members of a type whose requirements it does not meet.
    fn constrained_members(
        &mut self,
        id: StructId,
        methods: &mut Vec<FuncDecl>,
        fields: &[FieldDecl],
        owner: &str,
    ) -> Result<()> {
        if methods.iter().all(|m| m.requires.is_empty()) {
            return Ok(());
        }
        // (For its associated types.)
        let params = self.type_params.clone();
        self.type_decls.insert(id, assoc::TypeDecls { methods: methods.clone(), fields: fields.to_vec(), params });
        self.applicable(id, methods, owner)
    }

    /// Registers an instance's stored properties, cases and method signatures.
    fn instance_decls(&mut self, id: StructId, item: Item, inst_name: &str) -> Result<Item> {
        let template = match &item {
            Item::Struct(s) => s.name.clone(),
            Item::Enum(e) => e.name.clone(),
            _ => unreachable!(),
        };
        let template = template.as_str();
        let mut declared = Vec::new();
        Ok(match item {
            Item::Struct(mut s) => {
                if let Some(st) = s.statics.first() {
                    return Err(Diagnostic::error(
                        st.name_span,
                        "static stored properties not supported in generic types",
                    ));
                }
                s.name = inst_name.to_string();
                s.generics.clear();
                self.register_conformances(id, template)?;
                self.constrained_members(id, &mut s.methods, &s.fields, template)?;
                let decls = assoc::TypeDecls {
                    methods: s.methods.clone(),
                    fields: s.fields.clone(),
                    params: self.type_params.clone(),
                };
                self.type_decls.insert(id, decls);
                self.struct_fields(id, &mut s)?;
                if s.is_class {
                    if !s.methods.iter().any(|m| m.kind == FuncKind::Init && !self.is_convenience(m.name_span)) {
                        synthesize_class_inits(&mut s, None)?;
                    }
                    for m in s.methods.iter().filter(|m| self.required_spans.contains(&m.name_span.start)) {
                        self.required_inits.insert((m.name_span.start, param_labels(m)));
                    }
                }
                let params = self.type_params.clone();
                self.take_generic_methods(id, &mut s.methods, &params)?;
                self.method_sigs(id, &mut s.methods, &mut declared)?;
                self.note_opaque(id, &s.methods);
                self.check_conformances(id, template, s.name_span)?;
                Item::Struct(s)
            }
            Item::Enum(mut e) => {
                if let Some(st) = e.statics.first() {
                    return Err(Diagnostic::error(
                        st.name_span,
                        "static stored properties not supported in generic types",
                    ));
                }
                e.name = inst_name.to_string();
                e.generics.clear();
                self.register_conformances(id, template)?;
                self.constrained_members(id, &mut e.methods, &[], template)?;
                let decls = assoc::TypeDecls {
                    methods: e.methods.clone(),
                    fields: Vec::new(),
                    params: self.type_params.clone(),
                };
                self.type_decls.insert(id, decls);
                self.enum_cases(id, &e)?;
                let params = self.type_params.clone();
                self.take_generic_methods(id, &mut e.methods, &params)?;
                self.method_sigs(id, &mut e.methods, &mut declared)?;
                self.note_opaque(id, &e.methods);
                self.check_conformances(id, template, e.name_span)?;
                Item::Enum(e)
            }
            _ => unreachable!(),
        })
    }

    /// Checks field defaults of new generic instances and queues their
    /// method bodies. Runs with only globals in scope, since it may be
    /// reached from the middle of a function body.
    fn finish_instances(&mut self) -> Result<()> {
        if !self.ready || self.instance_items.iter().all(|i| i.finished) {
            return Ok(());
        }
        let outer = self.scopes.split_off(1);
        let saved = (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth);
        (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth) = (None, None, false, None, 0);
        let closures = std::mem::take(&mut self.closures);
        let saved_params = std::mem::take(&mut self.type_params);
        let r = (|| -> Result<()> {
            while let Some(i) = self.instance_items.iter().position(|i| !i.finished) {
                self.instance_items[i].finished = true;
                let id = self.instance_items[i].id;
                self.type_params = self.instance_items[i].params.clone();
                let mut item = std::mem::replace(
                    &mut self.instance_items[i].item,
                    Item::Stmt(Stmt { kind: StmtKind::Block(Block::default()), span: Span::default() }),
                );
                let r = match &mut item {
                    Item::Struct(s) => {
                        s.fields.iter_mut().enumerate().try_for_each(|(i, f)| self.field_default(id, i, f))
                    }
                    _ => Ok(()),
                };
                let methods = match &mut item {
                    Item::Struct(s) => std::mem::take(&mut s.methods),
                    Item::Enum(e) => std::mem::take(&mut e.methods),
                    _ => unreachable!(),
                };
                let params = self.instance_items[i].params.clone();
                for m in methods {
                    let owner = Some((id, m.mutating));
                    let params = self.member_params(&m, &params);
                    if let Some(work) = self.opaque_members.get_mut(&m.symbol) {
                        work.waiting = true;
                        continue;
                    }
                    if self.waits(id, &m, &params) {
                        continue;
                    }
                    self.pending.push((m, params, owner));
                }
                self.instance_items[i].item = item;
                r?;
                self.settle_members(id)?;
            }
            Ok(())
        })();
        self.type_params = saved_params;
        self.closures = closures;
        (self.self_ctx, self.static_ctx, self.in_init, self.ret_ty, self.opt_depth) = saved;
        self.scopes.extend(outer);
        r
    }

    /// The instance a call `Name(args)` of generic type `name` creates,
    /// with type arguments from the expected type or from the arguments.
    fn infer_generic_init(
        &mut self,
        name: &str,
        args: &[Arg],
        labels: &[Option<String>],
        expected: Option<Type>,
        span: Span,
    ) -> Result<Type> {
        let told = self.told_arguments.take().filter(|(n, _)| n == name);
        if let Some(t) = self.expected_instance(name, expected) {
            return Ok(t);
        }
        let builtin = !self.generic_types.contains_key(name);
        let item = if builtin { self.extended_generics[name].clone() } else { self.generic_types[name].clone() };
        let (generics, methods, fields, inherited) = match &item {
            Item::Struct(s) => (&s.generics, &s.methods, &s.fields[..], self.inherited_inits(s)),
            Item::Enum(e) => (&e.generics, &e.methods, &[][..], Vec::new()),
            _ => unreachable!("a generic type"),
        };
        let own = methods.iter().filter(|m| m.kind == FuncKind::Init);
        let mut inits: Vec<&FuncDecl> = own.chain(&inherited).collect();
        inits.sort_by_key(|f| !self.access.allows_member(f.name_span.start, span.start));
        let mut filled = args.to_vec();
        let init = inits.iter().find(|f| {
            filled = args.to_vec();
            let defaults: Vec<Option<Expr>> = f.params.iter().map(|p| p.default.clone()).collect();
            fill_defaults(&param_labels(f), &defaults, &param_passing(f), &mut filled)
        });
        let Some(first) = init else {
            let field = |l: &Option<String>| match l {
                Some(n) => fields.iter().find(|f| f.name == *n || f.name.strip_prefix(LAZY) == Some(n)),
                // A trailing closure.
                None => fields.iter().find(|f| {
                    let takes = f.ty.as_ref().is_some_and(|t| matches!(t.kind, TypeRefKind::Func(..)));
                    takes && !labels.iter().any(|l| l.as_ref() == Some(&f.name))
                }),
            };
            let params: Vec<_> = labels.iter().map(|l| field(l).and_then(|f| f.ty.clone())).collect();
            self.told_arguments = told;
            return self.infer_arguments(name, generics, &[], &params, &[], args, span);
        };
        let args = &filled[..];
        let same = inits.iter().filter(|f| param_labels(f) == param_labels(first));
        let mut made: Vec<Type> = Vec::new();
        let mut failed = None;
        for f in same {
            let params: Vec<_> = f.params.iter().map(|p| Some(p.ty.clone())).collect();
            self.told_arguments = told.clone();
            match self.infer_arguments(name, generics, &f.generics, &params, &f.requires, args, span) {
                Ok(t) if made.contains(&t) => {}
                Ok(t) => made.push(t),
                Err(d) => failed = failed.or(Some(d)),
            }
        }
        match made[..] {
            [] => Err(failed.unwrap()),
            [t] => Ok(t),
            _ => {
                Err(Diagnostic::error(span, format!("choosing between initializers of '{name}' is not supported here"))
                    .with_note(format!("write the type arguments, as in '{name}<Int>(...)'")))
            }
        }
    }

    /// The instance of the type `name`, with the type parameters `generics`,
    /// for which a member (with its own `more`) whose parameters have the
    /// types `param_types` takes `args`.
    #[allow(clippy::too_many_arguments)]
    fn infer_arguments(
        &mut self,
        name: &str,
        generics: &[GenericParam],
        more: &[GenericParam],
        param_types: &[Option<TypeRef>],
        requires: &[Requirement],
        args: &[Arg],
        span: Span,
    ) -> Result<Type> {
        let builtin = !self.generic_types.contains_key(name);
        let names: Vec<String> = generics.iter().chain(more).map(|g| g.name.clone()).collect();
        // `typealias Pair = (T, T)` in the type says what a `Pair` argument tells about `T`.
        let aliases = self.generic_aliases.get(name).cloned().unwrap_or_default();
        let mut bound = HashMap::new();
        if let Some((_, known)) = self.told_arguments.take().filter(|(n, _)| n == name) {
            bound.extend(generics.iter().zip(known).filter_map(|(g, t)| Some((g.name.clone(), t?))));
        }
        // (Inside the type around it, its parameters are known.)
        if let Some((outer, count)) = self.generic_around(name)
            && self.param(outer).is_some()
        {
            let known = generics[..count].iter().filter_map(|g| Some((g.name.clone(), self.param(&g.name)?)));
            bound.extend(known);
        }
        let mut unknown = None;
        // Closures come last: the others may say what they take.
        let is_closure = |a: &Arg| matches!(a.value.kind, ExprKind::Closure(_));
        // (And numbers before them: `Pair(1, 2.5)` and `Pair(x, 1)`.)
        let rank = |a: &Arg| match is_literal_expr(&a.value) {
            true if overloads::has_fraction(&a.value) => 1,
            true => 2,
            false if is_closure(a) => 3,
            false => 0,
        };
        let mut all: Vec<_> = args.iter().zip(param_types).collect();
        all.sort_by_key(|(a, _)| rank(a));
        let mut told = false;
        for (a, pt) in all {
            let Some(pt) = pt else { continue };
            if let (TypeRefKind::Name(n), 1 | 2) = (&pt.kind, rank(a))
                && let Some(t) = bound.get(n).filter(|_| names.contains(n))
                && self.takes_literal(&a.value, *t)
                && !(t.is_integer() && overloads::has_fraction(&a.value))
            {
                continue;
            }
            if is_closure(a) && !std::mem::replace(&mut told, true) {
                self.told_by_members(generics.iter().chain(more), &names, &mut bound, span);
            }
            // An empty literal says nothing; what the others say types it.
            if is_empty_literal(&a.value) {
                unknown.get_or_insert(a.value.span);
                continue;
            }
            let pt = &aliases.iter().fold(pt.clone(), |t, _| standins::replaced(&t, &aliases));
            // `.left` for an `align: Align` has nothing to tell.
            if is_implicit_member(&a.value) && !names.iter().any(|n| standins::mentions(pt, n)) {
                continue;
            }
            let mut probe = a.value.clone();
            let saved_boxed = self.boxed.clone();
            let hint = if is_closure(a) { self.partial_type(pt, &names, &bound) } else { None };
            if is_implicit_member(&probe)
                && let TypeRefKind::Name(n) = &pt.kind
                && let Some(g) = generics.iter().chain(more).find(|g| g.name == *n)
            {
                self.protocol_static(&mut probe, g.constraints.iter().map(|c| c.0.clone()));
                // `max(x, .pi)`: what `x` is says what this is.
                if is_implicit_member(&probe) {
                    continue;
                }
            }
            self.nonescaping_arg = hint.is_some();
            let t = match &pt.kind {
                // `Lens(\.name)` where `Lens<Person, A>` is wanted.
                TypeRefKind::Generic(k, of) if key_paths::is_key_path(&probe) && !key_paths::has_root(&probe) => {
                    let root = self.partial_type(&of[0], &names, &bound).filter(|t| !has_unknown(*t));
                    self.key_path_type(&probe, root, k)
                }
                _ => self.expr(&mut probe, hint),
            };
            self.nonescaping_arg = false;
            self.boxed = saved_boxed;
            let t = t?;
            unify(pt, t, &names, &mut bound, a.value.span, &self.instance_args)?;
            self.unify_bounds(pt, t, &names, &mut bound, a.value.span)?;
        }
        self.told_by_members(generics.iter().chain(more), &names, &mut bound, span);
        // `extension Stack where Element == Int { init(upTo: Int) ... }`
        for r in requires {
            if let (RequirementKind::Same(t), None) = (&r.kind, &r.member)
                && !bound.contains_key(&r.name)
            {
                let saved = std::mem::replace(&mut self.type_params, bound.clone());
                let t = self.resolve_type(t);
                self.type_params = saved;
                if let Ok(t) = t {
                    bound.insert(r.name.clone(), t);
                }
            }
        }
        let mut types = Vec::new();
        for g in generics {
            match bound.get(&g.name) {
                Some(&t) => types.push(t),
                // `Result { 1 }`: nothing throws.
                None if param_types.iter().flatten().any(|t| type_throws(t, &g.name)) => types.push(never_type()),
                None => {
                    if let Some(at) = unknown {
                        return Err(Diagnostic::error(at, "empty collection literal requires an explicit type"));
                    }
                    return Err(Diagnostic::error(
                        span,
                        format!("generic parameter '{}' could not be inferred", g.name),
                    )
                    .with_note(format!("write the type arguments, as in '{name}<Int>(...)'")));
                }
            }
        }
        if builtin {
            return Ok(builtin_extensions::with_arguments(name, &types));
        }
        self.generic_type(name, types, span)
    }

    /// `init<S: Sequence>(_ s: S) where S.Element == Element`: what the
    /// members of the known ones say about others.
    fn told_by_members<'a>(
        &mut self,
        generics: impl Iterator<Item = &'a GenericParam>,
        names: &[String],
        bound: &mut HashMap<String, Type>,
        span: Span,
    ) {
        for g in generics {
            let Some(&base) = bound.get(&g.name) else { continue };
            for req in &g.assoc_reqs {
                if let AssocReq::Same(m, at, written) | AssocReq::Inherits(m, at, written) = req
                    && let Ok(t) = self.member_type(base, m, *at)
                    && let Some(t) = self.told_type(req, t)
                {
                    // A type that differs is reported by the call.
                    let mut told = bound.clone();
                    if unify(written, t, names, &mut told, span, &self.instance_args).is_ok() {
                        *bound = told;
                    }
                }
            }
        }
    }

    /// The global functions that `name` stands for.
    fn funcs_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a FuncSig> {
        let set = self.module_overloads.get(name);
        self.funcs.values().filter(move |s| match set {
            Some(names) => names.iter().any(|(n, _)| *n == s.name),
            None => s.name == name,
        })
    }

    /// How far from the use of `name` the function `s`, which it may stand
    /// for, is declared.
    fn distance(&self, name: &str, s: &FuncSig) -> u8 {
        let set = self.module_overloads.get(name).into_iter().flatten();
        set.filter(|(n, _)| *n == s.name).map(|(_, d)| *d).next().unwrap_or(0)
    }

    /// The generic functions that `name` stands for.
    pub(super) fn generics_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a FuncDecl> {
        let set = self.module_overloads.get(name);
        let one = if set.is_none() { Some(name) } else { None };
        let names = set.into_iter().flatten().map(|(n, _)| n.as_str()).chain(one);
        names.filter_map(|n| self.generic_funcs.get(n)).flatten()
    }

    /// If no member `key` of type `id` takes exactly these argument labels
    /// but one does once its default arguments are filled in, fills them in.
    /// Where several do, it is the first that takes the arguments.
    fn fill_member_defaults(&mut self, id: StructId, key: &str, args: &mut Vec<Arg>, labels: &mut Vec<Option<String>>) {
        // One that this module cannot use counts only if no other does.
        let hidden = |s: &FuncSig| self.hidden_member(s, self.user_span.start).is_some();
        let exact = self.methods.get(&(id, key.to_string(), labels.clone())).filter(|s| s.passes_as_written());
        let exact = exact.filter(|s| takes_closure(s, args));
        let generics = self.generic_members(id, key);
        let as_written = |f: &FuncDecl| f.params.iter().all(|p| p.passing().is_as_written());
        let written =
            exact.is_some_and(|s| !hidden(s)) || generics.iter().any(|f| as_written(f) && param_labels(f) == *labels);
        if written && !self.leaves_out(key) {
            return;
        }
        let mut ways: Vec<Way> = Vec::new();
        if written {
            ways.push((key.to_string(), labels.clone(), args.clone()));
        }
        let mut cands: Vec<(&str, &FuncSig)> = self
            .methods
            .iter()
            .filter(|((s, k, _), _)| *s == id && (k == key || is_named(k, "init") && is_named(key, "init")))
            .map(|((_, k, _), s)| (k.as_str(), s))
            .collect();
        if exact.is_some() {
            cands.retain(|(_, s)| !hidden(s));
        }
        cands.retain(|(_, s)| takes_closure(s, args));
        // (With none, the first says what is wrong.)
        if cands.iter().any(|(_, s)| fits_closure(s, args)) {
            cands.retain(|(_, s)| fits_closure(s, args));
        }
        cands.sort_by(|(_, a), (_, b)| (hidden(a), &a.symbol).cmp(&(hidden(b), &b.symbol)));
        for (k, c) in cands {
            add_way(&mut ways, k, &c.labels, &c.defaults, &c.passing, args);
        }
        for f in generics {
            let defaults: Vec<_> = f.params.iter().map(|p| p.default.clone()).collect();
            add_way(&mut ways, key, &param_labels(f), &defaults, &param_passing(f), args);
        }
        self.take_way(ways, args, labels, |cx, (key, labels, args)| {
            let key = (id, key.clone(), labels.clone());
            let span = cx.user_span;
            if let Some(sig) = cx.methods.get(&key).cloned()
                && let Ok(sig) = cx.overload(&key, sig, args, None, span)
                && cx.check_args(&mut args.clone(), &sig).is_ok()
            {
                return true;
            }
            let all = cx.generic_candidates(&key);
            cx.one_takes(&all, args, span)
        });
    }

    /// Whether some function called `name`, which may be the key of a
    /// member, has arguments that a call can leave out.
    fn leaves_out(&self, name: &str) -> bool {
        let name = name.strip_prefix("static ").unwrap_or(name);
        self.with_defaults.contains(name.split(crate::modules::MARK).next().unwrap())
    }

    /// Whether one of the generic functions `all` takes `args`.
    fn one_takes(&mut self, all: &[overloads::Candidate], args: &[Arg], span: Span) -> bool {
        !all.is_empty()
            && self.generic_call(all, args, None, span).is_ok_and(|symbol| {
                let sig = self.all_sigs[&symbol].clone();
                self.check_args(&mut args.to_vec(), &sig).is_ok()
            })
    }

    /// Makes `args` and `labels` those of the first of `ways` that `takes`
    /// says is right, or of the first of all.
    fn take_way(
        &mut self,
        mut ways: Vec<Way>,
        args: &mut Vec<Arg>,
        labels: &mut Vec<Option<String>>,
        takes: impl Fn(&mut Self, &Way) -> bool,
    ) {
        if ways.is_empty() {
            return;
        }
        let k = if ways.len() == 1 { 0 } else { ways.iter().position(|w| takes(self, w)).unwrap_or(0) };
        (_, *labels, *args) = ways.swap_remove(k);
    }

    /// The generic methods called `key` that values of the type `id` have,
    /// in the order they are written; a superclass's last.
    fn generic_members(&self, id: StructId, key: &str) -> Vec<&FuncDecl> {
        let mut all = Vec::new();
        let mut from = Some(id);
        while let Some(t) = from.filter(|_| !self.generic_methods.is_empty()) {
            let of = |(k, _): &(&MethodKey, _)| k.0 == t && k.1 == key;
            let mut own: Vec<&FuncDecl> = self.all_generic_methods().filter(of).map(|(_, m)| &m.0).collect();
            own.sort_by_key(|m| m.name_span.start);
            all.extend(own);
            from = self.struct_info(t).superclass.filter(|_| !is_named(key, "init"));
        }
        all
    }

    /// Like `fill_member_defaults`, for global (and generic) functions.
    fn fill_func_defaults(&mut self, name: &str, args: &mut Vec<Arg>, labels: &mut Vec<Option<String>>) {
        let written =
            self.funcs_named(name).any(|s| s.labels == *labels && s.passes_as_written() && takes_closure(s, args))
                || self
                    .generics_named(name)
                    .any(|f| param_labels(f) == *labels && f.params.iter().all(|p| p.passing().is_as_written()));
        if written && !self.leaves_out(name) {
            return;
        }
        let mut ways: Vec<Way> = Vec::new();
        if written {
            ways.push((name.to_string(), labels.clone(), args.clone()));
        }
        let mut cands: Vec<Overload> = self
            .funcs_named(name)
            .filter(|s| takes_closure(s, args))
            .map(|s| (s.labels.clone(), s.defaults.clone(), s.passing.clone()))
            .collect();
        cands.sort_by(|a, b| a.0.cmp(&b.0));
        for f in self.generics_named(name) {
            cands.push((param_labels(f), f.params.iter().map(|p| p.default.clone()).collect(), param_passing(f)));
        }
        for (l, d, v) in cands {
            add_way(&mut ways, name, &l, &d, &v, args);
        }
        self.take_way(ways, args, labels, |cx, (name, labels, args)| {
            let sigs: Vec<FuncSig> = cx.funcs_named(name).filter(|s| s.labels == *labels).cloned().collect();
            if sigs.iter().any(|s| cx.check_args(&mut args.clone(), s).is_ok()) {
                return true;
            }
            let all: Vec<_> = cx
                .generics_named(name)
                .filter(|f| param_labels(f) == *labels)
                .map(|f| overloads::Candidate { decl: f.clone(), owner: None, outer: HashMap::new() })
                .collect();
            cx.one_takes(&all, args, cx.user_span)
        });
    }

    /// Like `fill_member_defaults`, for local functions.
    fn fill_local_defaults(&self, name: &str, args: &mut Vec<Arg>, labels: &mut Vec<Option<String>>) {
        let cands = self.local_funcs(name);
        if cands.iter().any(|s| s.labels == *labels && s.passes_as_written()) {
            return;
        }
        for s in cands {
            if fill_defaults(&s.labels, &s.defaults, &s.passing, args) {
                labels.clone_from(&s.labels);
                return;
            }
        }
    }

    /// Whether `name` is a local function, which hides the variables and
    /// members around it.
    fn is_local_function(&self, name: &str) -> bool {
        if !self.local_names.contains(name) {
            return false;
        }
        let prefix = format!("func {name}(");
        for scope in self.scopes[1..].iter().rev() {
            if scope.contains_key(name) {
                return false;
            }
            if scope.keys().any(|k| k.starts_with(&prefix)) {
                return true;
            }
        }
        false
    }

    /// The local functions called `name` in the innermost scope that has any.
    fn local_funcs(&self, name: &str) -> Vec<&FuncSig> {
        let prefix = format!("func {name}(");
        for scope in self.scopes[1..].iter().rev() {
            let mut found: Vec<&FuncSig> =
                scope.iter().filter(|(k, _)| k.starts_with(&prefix)).map(|(_, v)| &self.all_sigs[&v.unique]).collect();
            if !found.is_empty() {
                found.sort_by(|a, b| a.symbol.cmp(&b.symbol));
                return found;
            }
        }
        Vec::new()
    }

    /// Whether the value of `e` may change while something else is evaluated.
    fn varies(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(n) => match self.lookup(n) {
                Some(Resolved::Var(v)) => v.mutable,
                Some(_) => true,
                None => false,
            },
            ExprKind::Call { callee: Callee::Name(n, _), .. } if n == crate::parser::KEY_PATH => false,
            _ => definite::children(e).into_iter().any(|x| self.varies(x)),
        }
    }

    /// `f().x[g()] = h()` calls `f`, `g` and `h` in this order: where it
    /// matters, the variables that hold the parts of `target`, which it then
    /// names.
    fn settle_target(&mut self, target: &mut Expr, value_acts: bool) -> Option<Vec<Stmt>> {
        let mut parts = Vec::new();
        places::parts(target, &mut parts);
        let acting = parts.iter().filter(|(_, x)| places::acts(x)).count();
        let marked = |x: &Expr| matches!(x.kind, ExprKind::Try(..) | ExprKind::Await(_));
        if acting + usize::from(value_acts) < 2
            && !parts.iter().any(|(_, x)| marked(x))
            && !(value_acts && parts.iter().any(|(root, x)| !root && self.varies(x)))
        {
            return None;
        }
        let mut stmts = Vec::new();
        for (root, x) in parts {
            if !places::acts(x) && (root || !value_acts || !self.varies(x)) || self.wants_context(x) {
                continue;
            }
            if root {
                // (Else it cannot be assigned to.)
                let t = self.expr(&mut x.clone(), None).ok()?;
                if !matches!(t, Type::Class(_)) && t.pointer_info().is_none() {
                    return None;
                }
            }
            self.counter += 1;
            let name = format!("part {}", self.counter);
            let span = x.span;
            let init = Some(std::mem::replace(x, Expr::new(ExprKind::Name(name.clone()), span)));
            let kind =
                StmtKind::VarDecl { mutable: false, name, name_span: span, ty: None, init, resolved: Type::Unknown };
            stmts.push(Stmt { kind, span });
        }
        (!stmts.is_empty()).then_some(stmts)
    }

    /// The same for `f().x.append(g())` and `change(&f().x[g()], h())`.
    fn settle_call(&mut self, e: &mut Expr) -> Option<Vec<Stmt>> {
        let mut marks = Vec::new();
        let mut at = e;
        while !matches!(at.kind, ExprKind::Call { .. }) {
            at = match &mut at.kind {
                ExprKind::Try(TryKind::Plain, x) => {
                    marks.push(true);
                    x
                }
                ExprKind::Await(x) => {
                    marks.push(false);
                    x
                }
                ExprKind::OptionalEval(x) | ExprKind::Paren(x) => x,
                _ => return None,
            };
        }
        let ExprKind::Call { callee, args, .. } = &mut at.kind else { return None };
        let by_reference = |a: &Arg| matches!(a.value.kind, ExprKind::InOut(_));
        let (place, others) = match callee {
            Callee::Method(recv, ..) if places::is_path(recv) => {
                (&mut **recv, args.iter().any(|a| places::acts(&a.value)))
            }
            Callee::Name(..) | Callee::Method(..) => {
                let k = args.iter().position(by_reference)?;
                let others = args[k + 1..].iter().any(|a| places::acts(&a.value));
                if args[..k].iter().any(|a| places::acts(&a.value)) {
                    return None;
                }
                let ExprKind::InOut(place) = &mut args[k].value.kind else { unreachable!() };
                (&mut **place, others)
            }
            _ => return None,
        };
        // (What follows a `?` is only evaluated when there is something.)
        let mut stmts = self.settle_target(places::before_chain(place), others)?;
        for s in &mut stmts {
            let StmtKind::VarDecl { init: Some(x), .. } = &mut s.kind else { continue };
            for plain in marks.iter().rev() {
                let span = x.span;
                let inner = Box::new(std::mem::replace(x, Expr::new(ExprKind::Nil, span)));
                let kind = if *plain { ExprKind::Try(TryKind::Plain, inner) } else { ExprKind::Await(inner) };
                *x = Expr::new(kind, span);
            }
        }
        Some(stmts)
    }

    /// Whether `e` is `a[r]` with an array and a range that is a value.
    fn is_range_of_array(&mut self, e: &Expr) -> bool {
        let ExprKind::Subscript(base, index) = &e.kind else { return false };
        let mut inner = &**index;
        while let ExprKind::Paren(x) = &inner.kind {
            inner = x;
        }
        let may = match &inner.kind {
            ExprKind::Name(_) | ExprKind::Member(..) => true,
            ExprKind::Call { callee: Callee::Name(n, _), .. } => !n.starts_with(SLICE_INDEX),
            ExprKind::Call { .. } => true,
            _ => false,
        };
        may && plain_expr(base)
            && self.expr(&mut inner.clone(), None).is_ok_and(|t| self.conforms_to(t, "RangeExpression"))
            && self.expr(&mut (**base).clone(), None).is_ok_and(|t| t.array_elem().is_some())
    }

    /// Whether `e` is `x[i]` with a subscript that one of the program's own
    /// types declares, and an element that is a value.
    fn is_user_subscript(&mut self, e: &Expr) -> bool {
        let ExprKind::Subscript(base, index) = &e.kind else { return false };
        let plain = match &index.kind {
            ExprKind::Tuple(elems) => elems.iter().all(|(_, i)| plain_expr(i)),
            _ => plain_expr(index),
        };
        // (The setter's receiver is evaluated again.)
        if has_call(base) || !plain_expr(base) || !plain {
            return false;
        }
        let is_type = self.function_subscripts && self.type_name_expr(base).is_some();
        let base = self.expr(&mut (**base).clone(), None);
        if base.as_ref().is_ok_and(|t| self.extended(*t).is_some()) {
            let mut e = e.clone();
            return self.expr(&mut e, None).is_ok()
                && matches!(e.kind, ExprKind::Call { target: CallTarget::Method { .. }, .. });
        }
        let user = is_type || matches!(base, Ok(Type::Struct(_) | Type::Class(_)));
        user && self.expr(&mut e.clone(), None).is_ok_and(|t| !matches!(t, Type::Class(_)))
    }

    /// How far down the assignment target `e` the outermost such subscript
    /// is that `e` is a part of.
    fn subscript_depth(&mut self, e: &Expr) -> Option<usize> {
        let base = path_base(e)?;
        if self.is_user_subscript(base) { Some(1) } else { self.subscript_depth(base).map(|d| d + 1) }
    }

    /// Whether the assignment must go through a copy of an element: it
    /// changes a part of it, or would evaluate its index twice.
    fn changes_part_of_subscript(&mut self, target: &Expr, op: AssignOp, value: &Expr) -> bool {
        let mut at = Some(target);
        while at.is_some_and(|e| !matches!(e.kind, ExprKind::Subscript(..))) {
            at = at.and_then(path_base);
        }
        if at.is_none() {
            return false;
        }
        if let ExprKind::Subscript(_, index) = &target.kind
            && matches!(op, AssignOp::Compound(_))
            && has_call(index)
            && self.is_user_subscript(target)
        {
            return true;
        }
        if self.subscript_depth(target).is_none() {
            return false;
        }
        // The value is evaluated first, in a variable of its own type.
        !has_call(value) || {
            let want = self.expr(&mut target.clone(), None).ok();
            plain_expr(value) && want.is_some() && self.expr(&mut value.clone(), None).ok() == want
        }
    }

    /// Whether the checked place `e` is part of an object.
    fn shared_storage(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Member(b, ..) if matches!(b.ty, Type::Class(id) if !self.struct_info(id).noncopyable) => true,
            ExprKind::Member(b, ..) | ExprKind::Paren(b) | ExprKind::Subscript(b, _) | ExprKind::TupleField(b, _) => {
                self.shared_storage(b)
            }
            _ => false,
        }
    }

    /// `t` with the generic parameters bound so far substituted; unbound
    /// ones become `Unknown`.
    fn partial_type(&mut self, t: &TypeRef, names: &[String], bound: &HashMap<String, Type>) -> Option<Type> {
        let mut params = self.type_params.clone();
        for n in names {
            params.insert(n.clone(), bound.get(n).copied().unwrap_or(Type::Unknown));
        }
        let saved = std::mem::replace(&mut self.type_params, params);
        let r = self.resolve_type(t).ok();
        self.type_params = saved;
        r
    }

    /// Whether `e` is a closure, or a local function (which becomes one).
    fn is_closure(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Closure(_) => true,
            ExprKind::Name(n) => self.lookup(n).is_none() && !self.local_funcs(n).is_empty(),
            _ => false,
        }
    }

    /// The symbol of a local function `name(labels)` in scope, if any.
    fn local_func_symbol(&self, name: &str, labels: &[Option<String>]) -> Option<String> {
        let key = local_func_key(name, labels);
        self.scopes[1..].iter().rev().find_map(|s| s.get(&key)).map(|v| v.unique.clone())
    }

    fn func_body(&mut self, f: &mut FuncDecl, owner: Option<(StructId, bool)>) -> Result<()> {
        let r = self.own_func_body(f, owner);
        match owner {
            Some((id, _)) if r.is_err() && stdlib::is_library(f.name_span) => r.map_err(|d| self.not_codable(f, id, d)),
            _ => r,
        }
    }

    fn own_func_body(&mut self, f: &mut FuncDecl, owner: Option<(StructId, bool)>) -> Result<()> {
        let sig = self.signature(f, owner)?;
        if sig.extern_c.is_some() {
            return Ok(());
        }
        let saved = (std::mem::replace(&mut self.throw_ctx, vec![ThrowCtx::Func(sig.throws)]), self.try_depth);
        let rethrowing = sig.rethrows && !stdlib::is_library(f.name_span);
        let saved_rethrowing = std::mem::replace(&mut self.rethrowing, rethrowing);
        self.try_depth = 0;
        let saved_await = std::mem::replace(&mut self.await_depth, 0);
        self.async_ctx.push(sig.is_async);
        let direct = match f.kind {
            _ if owner.is_none() => Direct::No,
            FuncKind::Init | FuncKind::Deinit => Direct::All,
            FuncKind::Getter | FuncKind::Setter => Direct::One(f.name.clone()),
            _ => match f.name.strip_prefix("$willSet_").or(f.name.strip_prefix("$didSet_")) {
                Some(name) => Direct::One(name.to_string()),
                None => Direct::No,
            },
        };
        let direct = std::mem::replace(&mut self.direct, direct);
        let current = self.current.replace(f.name_span.start);
        let function = self.function.replace(magic::function_name(f));
        let r = self.func_body_inner(f, owner, sig);
        self.current = current;
        self.function = function;
        self.direct = direct;
        self.async_ctx.pop();
        self.await_depth = saved_await;
        (self.throw_ctx, self.try_depth) = saved;
        self.rethrowing = saved_rethrowing;
        r
    }

    fn func_body_inner(&mut self, f: &mut FuncDecl, owner: Option<(StructId, bool)>, sig: FuncSig) -> Result<()> {
        // A subclass initializer must call `super.init`; Swift calls a
        // superclass `init()` implicitly at the end, if that is its only one.
        let mut implicit = false;
        if let Some((id, _)) = owner
            && f.kind == FuncKind::Init
        {
            self.check_delegation(f, id)?;
        }
        if f.kind == FuncKind::Init
            && !self.is_convenience(f.name_span)
            && let Some(pid) = owner.and_then(|o| self.struct_info(o.0).superclass)
            && !calls_super_init(&f.body)
        {
            let mut inits = (self.methods.iter())
                .filter(|((id, k, _), s)| *id == pid && is_named(k, "init") && !self.is_convenience(s.decl));
            let found = inits.next().filter(|((_, _, labels), _)| labels.is_empty() && inits.next().is_none());
            let Some((_, parent)) = found else {
                return Err(Diagnostic::error(
                    f.name_span,
                    "'super.init' isn't called on all paths before returning from initializer",
                ));
            };
            if parent.is_async {
                return Err(Diagnostic::error(
                    f.name_span,
                    "missing call to superclass's initializer; 'super.init' is 'async' and requires an explicit call",
                ));
            }
            let throws = parent.throws.is_some();
            if throws && (sig.throws.is_none() || sig.rethrows) {
                return Err(Diagnostic::error(
                    f.name_span,
                    "missing call to superclass's initializer; 'super.init' is a throwing initializer and requires either an explicit call or that this initializer is also marked as 'throws'",
                ));
            }
            let span = Span::new(f.span.end.saturating_sub(1), f.span.end);
            let call = ExprKind::Call {
                callee: Callee::Method(Box::new(Expr::new(ExprKind::Name("super".into()), span)), "init".into(), span),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            };
            let mut call = Expr::new(call, span);
            if throws {
                call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
            }
            f.body.stmts.push(Stmt { kind: StmtKind::Expr(call), span });
            implicit = true;
        }
        self.in_factory = is_named(&f.name, FAILABLE);
        if f.kind == FuncKind::Init
            && let Some((id, _)) = owner
        {
            // (An inherited one has the place of the class.)
            let key = (id, member_key(FuncKind::Init, "init"), sig.labels.clone());
            let failable = self.is_failable_at(id, f.name_span)
                || sig.throws.is_some_and(|t| t.to_string() == NO_VALUE)
                || self.members(&key).len() == 1 && self.is_failable(id, &sig.labels);
            self.mark_failable(&mut f.body, id, failable)?;
        }
        let (missing, unset_at) = match owner {
            Some((id, _)) if f.kind == FuncKind::Init => self.follow_init(f, id, sig.throws.is_some(), implicit)?,
            _ => Default::default(),
        };
        self.scopes.push(HashMap::new());
        // Default values are checked here once; each call that uses one
        // gets its own copy.
        for (p, ty) in f.params.iter().zip(&sig.params) {
            if let Some(d) = &p.default {
                let mut d = d.clone();
                self.outside_async(|cx| cx.expr(&mut d, Some(*ty)))?;
                self.convert(&mut d, *ty)?;
            }
        }
        // `inout` parameters that closures use get a local copy (see
        // `inout_capture`).
        let copied: Vec<(String, Span)> = f
            .params
            .iter()
            .filter(|p| p.inout && inout_capture::captured_in_closure(&f.body, &p.name, &self.pointer_functions))
            .map(|p| (p.name.clone(), p.span))
            .collect();
        for (p, ty) in f.params.iter_mut().zip(&sig.params) {
            let source = p.name.clone();
            // `consuming` parameters are mutable, like `var`s.
            let mutable = p.inout || p.convention == ParamConvention::Consuming;
            p.name = self.declare(&p.name, p.span, *ty, mutable)?;
            self.implicit_var(&p.name, Some(&p.ty));
            if p.inout {
                self.inout_vars.insert(p.name.clone());
            }
            if copied.iter().any(|(n, _)| *n == source) {
                let info = VarInfo { ty: *ty, mutable: true, unique: p.name.clone() };
                self.scopes.last_mut().unwrap().insert(inout_capture::param_alias(&source), info);
            }
        }
        self.ret_ty = Some(if f.kind == FuncKind::Init { Type::Void } else { sig.ret });
        // A single-expression body returns its value implicitly.
        if sig.ret != Type::Void
            && f.kind != FuncKind::Init
            && f.body.stmts.len() == 1
            && let StmtKind::Expr(e) = &f.body.stmts[0].kind
            && !self.never_returns(e)
        {
            let st = f.body.stmts.pop().unwrap();
            let StmtKind::Expr(e) = st.kind else { unreachable!() };
            f.body.stmts.push(Stmt { kind: StmtKind::Return(Some(e)), span: st.span });
        }
        if sig.ret != Type::Void && f.kind != FuncKind::Init {
            return_branch_values(&mut f.body);
        }
        // `self` in a mutating method of a struct or enum, the same way.
        let mut copied = copied;
        if let Some((id, true)) = sig.owner
            && matches!(f.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter)
            && !self.struct_info(id).is_class
            && !self.struct_info(id).noncopyable
        {
            let mut members: HashSet<String> = self.struct_info(id).fields.iter().map(|fi| fi.name.clone()).collect();
            members.extend(self.methods.keys().filter(|k| k.0 == id).map(|k| {
                // (A computed property by its getter.)
                k.1.strip_prefix("get ").unwrap_or(&k.1).to_string()
            }));
            let written: Vec<String> = members.iter().map(|m| crate::modules::plain(m).into_owned()).collect();
            members.extend(written);
            if inout_capture::self_in_closure(&f.body, &members, &self.pointer_functions) {
                copied.insert(0, ("self".to_string(), f.name_span));
            }
        }
        for (name, span) in copied.into_iter().rev() {
            self.inout_copies_next.insert(name.clone());
            let stmts = inout_capture::copy_stmts(&name, span);
            f.body.stmts.splice(0..0, stmts);
        }
        let enclosing = self.enclosing.take();
        match f.kind {
            _ if enclosing.is_some() => {}
            FuncKind::Static | FuncKind::StaticGetter => self.static_ctx = owner.map(|o| o.0),
            // (A static method of a protocol, see `protocol_statics`.)
            FuncKind::Normal if owner.is_none() && self.type_params.contains_key("Self") => {
                self.static_ctx = self.member_owner(self.type_params["Self"]);
            }
            _ => {
                self.self_ctx = sig.owner.map(|(id, m)| {
                    let nc_init = sig.kind == FuncKind::Init && self.struct_info(id).noncopyable;
                    (id, m || nc_init || sig.consuming_self || self.nc_mutating.contains(&sig.symbol))
                })
            }
        }
        self.in_init = f.kind == FuncKind::Init;
        self.delegates = self.delegates_in(f);
        let outside = (std::mem::replace(&mut self.unset_at, unset_at), self.unset.take(), self.in_defer);
        self.in_defer = false;
        self.nonisolated_ctx = self.nonisolated.contains(&sig.symbol);
        if let Some(outer) = enclosing {
            (self.self_ctx, self.static_ctx, self.nonisolated_ctx) = outer;
        }
        // Parameters live in their own scope, so the body may shadow them
        // (`guard let x = x`).
        let r = self.block(&mut f.body);
        self.nonisolated_ctx = false;
        self.self_ctx = None;
        self.static_ctx = None;
        self.in_init = false;
        (self.unset_at, self.unset, self.in_defer) = outside;
        self.ret_ty = None;
        self.scopes.pop();
        r?;
        if f.kind == FuncKind::Init {
            let id = owner.unwrap().0;
            let info = self.struct_info(id);
            if info.builtin.is_some() && builtin_extensions::leaves_self_unset(&f.body) {
                return Err(Diagnostic::error(
                    f.name_span,
                    "'self.init' isn't called on all paths before returning from initializer",
                ));
            }
            if !missing.is_empty() {
                let mut d = Diagnostic::error(
                    f.name_span,
                    "return from initializer without initializing all stored properties",
                );
                for m in missing.iter().filter(|_| !info.is_enum) {
                    d = d.with_note(format!("'self.{m}' not initialized"));
                }
                if info.is_enum {
                    d = d.with_note("assign 'self' to a case");
                }
                return Err(d);
            }
        }
        // (`infer_result` reports an opaque result that nothing is returned for.)
        let gives = !matches!(sig.ret, Type::Void | Type::Unknown);
        if gives && f.kind != FuncKind::Init && !block_returns(&f.body) {
            let what = if owner.is_some() { "instance method" } else { "global function" };
            let end = f.body_end.unwrap_or(f.span.end);
            let at = last_value(&f.body, sig.ret).unwrap_or(Span::new(end.saturating_sub(1), end));
            return Err(Diagnostic::error(at, format!("missing return in {what} expected to return '{}'", sig.ret)));
        }
        Ok(())
    }

    /// Checks code that cannot wait, wherever it is: a `defer` body, and
    /// the initial values of properties and parameters.
    fn outside_async<T>(&mut self, f: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        self.async_ctx.push(false);
        let r = f(self);
        self.async_ctx.pop();
        r
    }

    fn block(&mut self, b: &mut Block) -> Result<()> {
        self.scopes.push(HashMap::new());
        let r = self.block_in_current_scope(b);
        self.scopes.pop();
        r
    }

    fn block_in_current_scope(&mut self, b: &mut Block) -> Result<()> {
        let mut i = 0;
        while let Some(s) = b.stmts.get_mut(i) {
            let wait = self.async_let(s)?;
            self.stmt(s)?;
            if i > 0 {
                self.settle_branch_var(b.stmts.get_mut(i - 1))?;
            }
            i += 1;
            let after = std::mem::take(&mut self.write_back.after);
            b.stmts.splice(i..i, after);
            if let Some(wait) = wait {
                let body = Block { stmts: vec![wait] };
                b.stmts.insert(i, Stmt { span: b.stmts[i - 1].span, kind: StmtKind::Defer(body) });
            }
        }
        Ok(())
    }

    /// The first `target = value` for `let target = if ...` gives the
    /// variable its type; the values of the others have the same one.
    fn branch_type(&mut self, target: &Expr, value: &Expr) -> Result<()> {
        let ExprKind::Name(n) = &target.kind else { return Ok(()) };
        let known = match self.scopes.iter().rev().find_map(|s| s.get(n)) {
            Some(v) if v.ty == Type::Unknown => None,
            Some(v) if self.branch_types.contains_key(&v.unique) => Some(v.ty),
            _ => return Ok(()),
        };
        if n.starts_with("$built") && known.is_some() {
            // (What a result builder gives. It need not say its type again.)
            return Ok(());
        }
        let saved = self.boxed.clone();
        let t = self.expr(&mut value.clone(), None)?.as_value();
        self.boxed = saved;
        if t == Type::Nil {
            return Err(Diagnostic::error(value.span, "'nil' requires a contextual type"));
        }
        if let Some(first) = known {
            if first == t {
                return Ok(());
            }
            let text = format!("branches have mismatching types '{first}' and '{t}'");
            return Err(Diagnostic::error(value.span, text));
        }
        let v = self.scopes.iter_mut().rev().find_map(|s| s.get_mut(n)).unwrap();
        v.ty = t;
        let unique = v.unique.clone();
        self.branch_types.insert(unique.clone(), t);
        self.globals.iter_mut().filter(|g| g.0 == unique).for_each(|g| g.1 = t);
        Ok(())
    }

    /// Notes the type that the branches of `s` gave the variable before it.
    fn settle_branch_var(&mut self, var: Option<&mut Stmt>) -> Result<()> {
        let Some(Stmt { kind: StmtKind::VarDecl { name, name_span, ty: None, init, resolved, .. }, .. }) = var else {
            return Ok(());
        };
        match (self.branch_types.get(name.as_str()), init) {
            (Some(&t), init) if *resolved == Type::Unknown => {
                *resolved = t;
                if let Some(list) = init {
                    self.expr(list, Some(t))?;
                }
            }
            (None, None) => {
                return Err(Diagnostic::error(*name_span, "a variable without any value is not supported"));
            }
            _ => {}
        }
        Ok(())
    }

    fn stmt(&mut self, s: &mut Stmt) -> Result<()> {
        // `try bank[1].name = "x"` covers getters on the way, too.
        let (tries, awaits) = match &s.kind {
            StmtKind::Assign { value, .. } => crate::places::covered(value),
            _ => (false, false),
        };
        self.try_depth += tries as usize;
        self.await_depth += awaits as usize;
        let r = self.stmt_marked(s);
        self.try_depth -= tries as usize;
        self.await_depth -= awaits as usize;
        r
    }

    fn stmt_marked(&mut self, s: &mut Stmt) -> Result<()> {
        if self.in_init
            && self.closures.is_empty()
            && matches!(s.kind, StmtKind::Expr(_) | StmtKind::Assign { .. })
            && inout_capture::has_closure(s, &self.pointer_functions)
            && self.lookup("self").is_none()
        {
            return self.stmt_of_init(s);
        }
        self.plain_stmt(s)
    }

    fn plain_stmt(&mut self, s: &mut Stmt) -> Result<()> {
        if self.unset_at.is_empty() {
            return self.write_back_stmt(s);
        }
        let outer = self.unset.clone();
        if let Some(unset) = self.unset_at.get(&s.span) {
            self.unset = unset.clone();
        }
        let r = self.write_back_stmt(s);
        self.unset = outer;
        r
    }

    fn checked_stmt(&mut self, s: &mut Stmt) -> Result<()> {
        throwing_guards::expand(s);
        // (A type of any kind that is written there makes it one of another.)
        if let StmtKind::VarDecl { ty: None, init: Some(e), .. }
        | StmtKind::Expr(e)
        | StmtKind::ForEach { seq: e, .. } = &s.kind
        {
            self.note_alone(e);
        }
        let stmt_start = s.span.start;
        if let StmtKind::Expr(e) = &mut s.kind
            && let Some(mut stmts) = self.settle_call(e)
        {
            stmts.push(Stmt { kind: std::mem::replace(&mut s.kind, StmtKind::Break(None)), span: s.span });
            s.kind = StmtKind::Block(Block { stmts });
            return self.stmt(s);
        }
        // The parts of a target come before the value.
        if let StmtKind::Assign { target, value, .. } = &mut s.kind
            && !matches!(target.kind, ExprKind::OptionalEval(_))
            && let Some(mut stmts) = self.settle_target(target, places::acts(value))
        {
            stmts.push(Stmt { kind: std::mem::replace(&mut s.kind, StmtKind::Break(None)), span: s.span });
            s.kind = StmtKind::Block(Block { stmts });
            return self.stmt(s);
        }
        match &mut s.kind {
            StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved } => {
                let of_self =
                    matches!(init, Some(e) if matches!(&e.kind, ExprKind::Name(n) if n == inout_capture::REAL_SELF));
                if let (Some(t), Some(i)) = (&mut *ty, &mut *init) {
                    self.bind_unbound(t, i)?;
                }
                let annotated = match ty {
                    Some(t) => Some(self.resolve_value_type(t)?),
                    None => None,
                };
                let branches = self.branch_vars.contains(&name_span.start);
                // (With a value it is the list that a loop adds to.)
                let list = matches!(init, Some(Expr { kind: ExprKind::ArrayLit(all), .. }) if all.is_empty());
                if (init.is_none() || list) && branches && annotated.is_none() {
                    // The first branch gives the type (see `Assign`).
                    *name = self.declare(name, *name_span, Type::Unknown, *mutable)?;
                    if !*mutable {
                        self.let_keywords.insert(name.clone(), Span::new(stmt_start, stmt_start + 3));
                        self.deferred.insert(name.clone());
                    }
                    return Ok(());
                }
                if init.is_none() {
                    let Some(t) = annotated else {
                        return Err(Diagnostic::error(*name_span, "type annotation missing in pattern"));
                    };
                    // `var x: T?` starts as `nil`.
                    if *mutable && t.optional_inner().is_some() {
                        *init = Some(Expr::new(ExprKind::Nil, *name_span));
                    } else {
                        *resolved = t;
                        *name = self.declare(name, *name_span, t, *mutable)?;
                        self.implicit_var(name, ty.as_ref());
                        if !*mutable {
                            self.let_keywords.insert(name.clone(), Span::new(stmt_start, stmt_start + 3));
                        }
                        if !*mutable {
                            self.deferred.insert(name.clone());
                        }
                        return Ok(());
                    }
                }
                let init = init.as_mut().unwrap();
                let spans = matches!(&init.kind, ExprKind::Member(_, f, _) if f == "mutableSpan");
                self.declared_span = spans.then_some(init.span);
                let mut actual = self.value(init, annotated)?;
                self.declared_span = None;
                if let Some(want) = annotated {
                    self.convert(init, want)?;
                    actual = want;
                }
                if actual == Type::Nil {
                    return Err(Diagnostic::error(init.span, "'nil' requires a contextual type"));
                }
                *resolved = actual;
                let copy = self.inout_copies_next.remove(name.as_str()) || of_self;
                *name = self.declare(name, *name_span, actual, *mutable)?;
                self.implicit_var(name, ty.as_ref());
                if !*mutable {
                    self.let_keywords.insert(name.clone(), Span::new(stmt_start, stmt_start + 3));
                }
                if copy {
                    self.inout_copies.insert(name.clone());
                }
            }
            StmtKind::Assign { target, op: AssignOp::Compound(op), value }
                if let Some(call) = self.change_moment(target, *op, value) =>
            {
                s.kind = StmtKind::Expr(call);
                return self.stmt(s);
            }
            StmtKind::Assign { target, op, value }
                if let Some(call) = self.set_computed_local(target, *op, value)? =>
            {
                s.kind = StmtKind::Expr(call);
                return self.stmt(s);
            }
            StmtKind::Assign { target, op, value } if let Some(call) = self.set_super(target, *op, value)? => {
                s.kind = StmtKind::Expr(call);
            }
            StmtKind::Assign { target, op: AssignOp::Compound(op), value }
                if let Some(call) = self.own_assignment(target, *op, value)? =>
            {
                self.check_effects(&call)?;
                s.kind = StmtKind::Expr(call);
            }
            // `(a, b) = (b, a)`: evaluate the value, then assign each element.
            StmtKind::Assign { target: Expr { kind: ExprKind::Tuple(elems), .. }, op: AssignOp::Assign, value } => {
                let span = s.span;
                self.counter += 1;
                let tmp = format!("tuple {}", self.counter);
                let value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
                let mut stmts = vec![Stmt {
                    kind: StmtKind::VarDecl {
                        mutable: false,
                        name: tmp.clone(),
                        name_span: span,
                        ty: None,
                        init: Some(value),
                        resolved: Type::Unknown,
                    },
                    span,
                }];
                for (i, (_, t)) in std::mem::take(elems).into_iter().enumerate() {
                    let field = Expr::new(
                        ExprKind::TupleField(Box::new(Expr::new(ExprKind::Name(tmp.clone()), span)), i),
                        span,
                    );
                    stmts.push(Stmt { kind: StmtKind::Assign { target: t, op: AssignOp::Assign, value: field }, span });
                }
                // The element assignments run in the enclosing scope; only
                // the temporary is new.
                s.kind = StmtKind::Block(Block { stmts });
                return self.stmt(s);
            }
            // `a?.b = v`: `if let t = a { t.b = v }`, writing a struct back
            // (`if var t = a { t.b = v; a = t }`).
            StmtKind::Assign { target: target @ Expr { kind: ExprKind::OptionalEval(_), .. }, op, value } => {
                let span = s.span;
                let ExprKind::OptionalEval(inner) = std::mem::replace(&mut target.kind, ExprKind::Nil) else {
                    unreachable!()
                };
                let mut target = *inner;
                self.counter += 1;
                let tmp = format!("chained {}", self.counter);
                let Some(base) = take_bound(&mut target, &tmp) else {
                    return Err(Diagnostic::error(
                        target.span,
                        "cannot assign to this expression: it is not a variable",
                    ));
                };
                if contains_bind(&target) {
                    let tspan = target.span;
                    target = Expr::new(ExprKind::OptionalEval(Box::new(target)), tspan);
                }
                let mut probe = base.clone();
                let saved_boxed = self.boxed.clone();
                // `a? = b` changes `a` itself, also when it holds an object.
                let whole = matches!(target.kind, ExprKind::Name(_));
                let is_class = !whole
                    && self
                        .expr(&mut probe, None)?
                        .optional_inner()
                        .is_some_and(|t| matches!(t, Type::Class(_)) || t.pointer_info().is_some());
                self.boxed = saved_boxed;
                if !is_class && !plain_expr(&base) {
                    return Err(Diagnostic::error(
                        base.span,
                        "assigning through '?' to part of this value is not supported yet",
                    )
                    .with_note("unwrap it into a variable with 'if var', change that, and assign it back"));
                }
                let value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
                let mut then = vec![Stmt { kind: StmtKind::Assign { target, op: *op, value }, span }];
                if !is_class {
                    let back = Expr::new(ExprKind::Name(tmp.clone()), span);
                    then.push(Stmt {
                        kind: StmtKind::Assign { target: base.clone(), op: AssignOp::Assign, value: back },
                        span,
                    });
                }
                let cond = Cond::Let { mutable: !is_class, name: tmp, name_span: span, value: base, ty: Type::Unknown };
                s.kind = StmtKind::If { conds: vec![cond], then: Block { stmts: then }, els: None };
                return self.stmt(s);
            }
            StmtKind::Assign { target, op, value }
                if forced_in_place(target).is_some_and(|inner| {
                    // A class reference needs no write-back: its properties
                    // change in place. Nor does storage.
                    let mut probe = inner.clone();
                    self.expr(&mut probe, None)
                        .is_ok_and(|t| t.optional_inner().is_some_and(|i| !matches!(i, Type::Class(_))))
                        && !is_storage(&probe)
                }) =>
            {
                // `s[k]!.x = v`, with a subscript of the program's own types,
                // changes a copy and writes it back:
                // `var t = s[k]!; t.x = v; s[k] = t`.
                let span = s.span;
                self.counter += 1;
                let tmp = format!("unwrapped {}", self.counter);
                let mut target = std::mem::replace(target, Expr::new(ExprKind::Nil, span));
                let inner = take_forced(&mut target, &tmp).expect("checked above");
                let value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
                let unwrapped = Expr::new(ExprKind::ForceUnwrap(Box::new(inner.clone())), inner.span);
                let stmts = vec![
                    Stmt {
                        kind: StmtKind::VarDecl {
                            mutable: true,
                            name: tmp.clone(),
                            name_span: span,
                            ty: None,
                            init: Some(unwrapped),
                            resolved: Type::Unknown,
                        },
                        span,
                    },
                    Stmt { kind: StmtKind::Assign { target, op: *op, value }, span },
                    Stmt {
                        kind: StmtKind::Assign {
                            target: inner,
                            op: AssignOp::Assign,
                            value: Expr::new(ExprKind::Name(tmp), span),
                        },
                        span,
                    },
                ];
                s.kind = StmtKind::Block(Block { stmts });
                return self.stmt(s);
            }
            // `a[r] = xs` on an array, where `r` is a range.
            StmtKind::Assign { target, op: AssignOp::Assign, value } if self.is_range_of_array(target) => {
                let at = target.span;
                let nothing = || Expr::new(ExprKind::Nil, at);
                let ExprKind::Subscript(base, index) = std::mem::replace(&mut target.kind, ExprKind::Nil) else {
                    unreachable!()
                };
                let args = vec![
                    Arg { label: None, value: *index },
                    Arg { label: Some("with".into()), value: std::mem::replace(value, nothing()) },
                ];
                let callee = Callee::Method(base, "replaceSubrange".into(), at);
                let call = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                s.kind = StmtKind::Expr(Expr::new(call, s.span));
                return self.stmt(s);
            }
            // `a[i..<j] = xs` on an array.
            StmtKind::Assign { target, op: AssignOp::Assign, value } if self.is_array_range(target) => {
                let ExprKind::Subscript(base, _) = &target.kind else { unreachable!() };
                let bounds = slice_bounds(target).unwrap();
                let (at, base) = (target.span, (**base).clone());
                let bound =
                    |label: &str| bounds.iter().find(|a| a.label.as_deref() == Some(label)).map(|a| a.value.clone());
                let number = |n: i128| Expr::new(ExprKind::Int(n), at);
                let end = bound("upTo").or_else(|| {
                    let last = Box::new(bound("through")?);
                    Some(Expr::new(ExprKind::Binary(BinOp::Add, last, Box::new(number(1))), at))
                });
                let name = if end.is_some() { "__tsReplace" } else { "__tsReplaceFrom" };
                let value = std::mem::replace(value, Expr::new(ExprKind::Nil, at));
                let place = Expr::new(ExprKind::InOut(Box::new(base)), at);
                let args = [Some(place), Some(bound("from").unwrap_or(number(0))), end, Some(value)];
                let args = args.into_iter().flatten().map(|value| Arg { label: None, value }).collect();
                s.kind = StmtKind::Expr(Expr::new(library_members::library_call(name.into(), args, at), s.span));
                return self.stmt(s);
            }
            StmtKind::Assign { target, op, value } if self.changes_part_of_subscript(target, *op, value) => {
                // `g[i].x = v` with a subscript of the program's own types
                // changes a copy and writes it back, like the case above.
                let span = s.span;
                let mut stmts = Vec::new();
                let mut hoist = |cx: &mut Self, e: &mut Expr, mutable: bool| {
                    cx.counter += 1;
                    let name = format!("element {}", cx.counter);
                    let init = Some(std::mem::replace(e, Expr::new(ExprKind::Name(name.clone()), e.span)));
                    let resolved = Type::Unknown;
                    let kind = StmtKind::VarDecl { mutable, name, name_span: span, ty: None, init, resolved };
                    stmts.push(Stmt { kind, span });
                };
                let mut target = std::mem::replace(target, Expr::new(ExprKind::Nil, span));
                let mut value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
                let depth = self.subscript_depth(&target);
                let element = path_part(&mut target, depth.unwrap_or(0));
                let ExprKind::Subscript(_, index) = &mut element.kind else { unreachable!("found above") };
                let indexes = match &mut index.kind {
                    ExprKind::Tuple(elems) => elems.iter_mut().map(|e| &mut e.1).collect(),
                    _ => vec![&mut **index],
                };
                for i in indexes {
                    if has_call(i) {
                        hoist(self, i, false);
                    }
                }
                let whole = element.clone();
                let mut write_back = None;
                if let Some(depth) = depth {
                    if has_call(&value) {
                        hoist(self, &mut value, false);
                    }
                    let element = path_part(&mut target, depth);
                    hoist(self, element, true);
                    let value = element.clone();
                    write_back =
                        Some(Stmt { kind: StmtKind::Assign { target: whole, op: AssignOp::Assign, value }, span });
                }
                stmts.push(Stmt { kind: StmtKind::Assign { target, op: *op, value }, span });
                stmts.extend(write_back);
                s.kind = StmtKind::Block(Block { stmts });
                return self.stmt(s);
            }
            // A branch of an `if` or `switch` expression without a value.
            StmtKind::Assign { value, .. } | StmtKind::Return(Some(value))
                if value.span == s.span && self.never_returns(value) =>
            {
                let e = std::mem::replace(value, Expr::new(ExprKind::Nil, s.span));
                s.kind = StmtKind::Expr(e);
                return self.stmt(s);
            }
            StmtKind::Assign { target, op, value } => {
                if value.span == s.span {
                    self.branch_type(target, value)?;
                }
                if matches!(op, AssignOp::Assign)
                    && let (ExprKind::Name(a), ExprKind::Name(b)) = (&target.kind, &value.kind)
                    && a == b
                    && !matches!(self.lookup(a), Some(Resolved::SelfField))
                {
                    return Err(Diagnostic::error(target.span.to(value.span), "assigning a variable to itself"));
                }
                self.rewrite_super_member(target);
                self.rewrite_dynamic_member(target);
                if let Some(set) = self.set_key_path(target, *op, value)? {
                    s.kind = set.kind;
                    return self.stmt(s).map_err(|mut d| {
                        if let Some(what) = d.message.strip_prefix("cannot pass immutable value: ") {
                            d.message = format!("cannot assign through subscript: {what}");
                        }
                        d
                    });
                }
                self.rewrite_place(target);
                if let Some(call) = self.set_function_subscript(target, *op, value)? {
                    s.kind = StmtKind::Expr(call);
                    return self.stmt(s);
                }
                let appends_to = matches!(op, AssignOp::Compound(BinOp::Add | BinOp::Sub)).then(|| target.clone());
                self.assign_target = true;
                let whole = self.whole_target.replace(target.span);
                let outer = self.unset.clone();
                if *op == AssignOp::Assign && self.may_set(target) {
                    self.unset = None;
                }
                let tt = self.expr(target, None);
                self.unset = outer;
                self.assign_target = false;
                self.whole_target = whole;
                let tt = tt?;
                if *op == AssignOp::Assign {
                    self.weak_value(target, value)?;
                }
                // `p += 1` moves a pointer.
                if let (AssignOp::Compound(bop), Some((to, mutable)), Some(p)) = (&op, tt.pointer_info(), &appends_to) {
                    let value = std::mem::replace(value, Expr::new(ExprKind::Nil, s.span));
                    let name = match (bop, mutable) {
                        (BinOp::Add, true) => "__tsForward",
                        (BinOp::Add, false) => "__tsForwardConst",
                        (_, true) => "__tsBack",
                        (_, false) => "__tsBackConst",
                    };
                    let name = if to == Type::Void { format!("{name}Raw") } else { name.to_string() };
                    let p = Expr::new(ExprKind::InOut(Box::new(p.clone())), target.span);
                    let args = [p, value].map(|value| Arg { label: None, value }).into();
                    s.kind = StmtKind::Expr(Expr::new(library_members::library_call(name, args, s.span), s.span));
                    return self.stmt(s);
                }
                // `text += "x"` on a `Substring`, `xs[1...] += [4]`.
                if matches!(op, AssignOp::Compound(BinOp::Add))
                    && (self.is_substring(tt) || self.is_slice(tt))
                    && let Some(text) = appends_to
                {
                    let value = std::mem::replace(value, Expr::new(ExprKind::Nil, s.span));
                    let args = vec![Arg { label: Some("contentsOf".into()), value }];
                    let callee = Callee::Method(Box::new(text), "append".into(), s.span);
                    let call = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                    s.kind = StmtKind::Expr(Expr::new(call, s.span));
                    return self.stmt(s);
                }
                if let ExprKind::Call { callee: Callee::Method(recv, name, at), target: CallTarget::Witness(_), .. } =
                    &target.kind
                    && self.sets_opened(recv.ty, name)
                {
                    let (recv, name, at) = ((**recv).clone(), name.clone(), *at);
                    let value = self.new_value(target, *op, value, tt)?;
                    let sig = self.opened_setter(recv.ty, &name, tt, at)?;
                    if sig.inouts[0] {
                        self.check_place(&recv, "assign to", false)?;
                    }
                    let call = self.opened_call(&sig, recv, vec![Arg { label: None, value }], s.span)?;
                    s.kind = StmtKind::Expr(call);
                    return Ok(());
                }
                if let Some((recv, mut args)) = self.opened_subscript(target) {
                    let value = self.new_value(target, *op, value, tt)?;
                    let sig = self.opened_subscript_setter(recv.ty, &args, tt, target.span)?;
                    if sig.inouts[0] {
                        self.check_place(&recv, "assign to", false)?;
                    }
                    args.push(Arg { label: None, value });
                    let call = self.opened_call(&sig, recv, args, s.span)?;
                    s.kind = StmtKind::Expr(call);
                    return Ok(());
                }
                if let ExprKind::Call { target: CallTarget::Func(sym) | CallTarget::Method { symbol: sym, .. }, .. } =
                    &target.kind
                    && let Some(sig) = self.all_sigs.get(sym).cloned()
                    && matches!(sig.kind, FuncKind::Getter | FuncKind::StaticGetter)
                {
                    let call = self.setter_call(target, &sig, *op, value, tt)?;
                    s.kind = StmtKind::Expr(call);
                    return Ok(());
                }
                if let ExprKind::Member(base, f, _) = &target.kind
                    && f == crate::parser::DISCARDED
                    && matches!(base.kind, ExprKind::SelfRef)
                {
                    let Some((me, true)) = self.self_ctx else {
                        return Err(Diagnostic::error(s.span, "'discard self' can only appear in a consuming method"));
                    };
                    if !self.in_init && !self.contents_only_bits(me) {
                        let name = &self.struct_info(me).name;
                        let message = format!(
                            "can only 'discard' type '{name}' if it contains trivially-destroyed stored properties at this time"
                        );
                        return Err(Diagnostic::error(s.span, message));
                    }
                }
                let tt = match op {
                    AssignOp::Compound(_) => self.unwrap_implicit(target).unwrap_or(tt),
                    AssignOp::Assign => tt,
                };
                self.check_assignable(target, "assign to")?;
                // `self = value` in a noncopyable type: the new value's
                // contents are swapped into `self`'s object, and the old
                // ones are destroyed with the new value's object.
                if matches!(target.kind, ExprKind::SelfRef) && self.is_noncopyable(tt) && matches!(tt, Type::Class(_)) {
                    if initializers::throws_out(value) {
                        // `let new = try value; self = new`: only then does
                        // it touch `self`.
                        let (span, name) = (s.span, "$new".to_string());
                        let new = Expr::new(ExprKind::Name(name.clone()), span);
                        let init = Some(std::mem::replace(value, new));
                        let new = StmtKind::VarDecl {
                            mutable: false,
                            name,
                            name_span: span,
                            ty: None,
                            init,
                            resolved: Type::Unknown,
                        };
                        let set = std::mem::replace(&mut s.kind, StmtKind::Return(None));
                        let stmts = vec![Stmt { kind: new, span }, Stmt { kind: set, span }];
                        s.kind = StmtKind::Block(Block { stmts });
                        return self.stmt(s);
                    }
                    self.expr(value, Some(tt))?;
                    self.convert(value, tt)?;
                    let mut v = value.clone();
                    if matches!(v.kind, ExprKind::Name(_)) {
                        let span = v.span;
                        v = Expr { kind: ExprKind::Consume(Box::new(v)), span, ty: tt };
                    }
                    let span = s.span;
                    let args = vec![Arg { label: None, value: target.clone() }, Arg { label: None, value: v }];
                    let call = Expr {
                        kind: ExprKind::Call {
                            callee: Callee::Name(SWAP_CONTENTS.into(), span),
                            args,
                            target: CallTarget::Builtin(SWAP_CONTENTS.into()),
                        },
                        span,
                        ty: Type::Void,
                    };
                    s.kind = StmtKind::Expr(call);
                    return Ok(());
                }
                if let AssignOp::Compound(bop) = op {
                    compound_ok(*bop, tt, target.span)?;
                    if is_shift(*bop) {
                        let vt = self.expr(value, None)?;
                        if !vt.is_integer() {
                            return Err(Diagnostic::error(
                                value.span,
                                format!("shift amount must be an integer, found '{vt}'"),
                            ));
                        }
                        return Ok(());
                    }
                    self.array_of_sequence(tt, value);
                }
                self.expr(value, Some(tt))?;
                if tt == Type::String && *op != AssignOp::Assign {
                    self.substring_text(value)?;
                }
                if *op == AssignOp::Assign && same_place(target, value) {
                    let what = if matches!(target.kind, ExprKind::Name(_)) { "variable" } else { "property" };
                    let span = target.span.to(value.span);
                    return Err(Diagnostic::error(span, format!("assigning a {what} to itself")));
                }
                self.convert(value, tt)?;
            }
            StmtKind::Expr(e) if matches!(e.kind, ExprKind::Closure(_)) => {
                return Err(Diagnostic::error(
                    Span::new(e.span.start, e.span.start + 1),
                    "closure expression is unused; use 'do { ... }' for a nested scope",
                ));
            }
            StmtKind::Expr(e) => {
                // `(print(x))` is `print(x)`: builtins like print are statements.
                while let ExprKind::Paren(inner) = &mut e.kind {
                    *e = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
                }
                // `self.init(...)` delegates to another initializer: `self = T(...)`.
                // (In a class, the other one is called with this object.)
                let own_class = |id: StructId| self.struct_info(id).is_class && !self.struct_info(id).noncopyable;
                let object = self.in_init && self.self_ctx.is_some_and(|(id, _)| own_class(id));
                // (With `try` and `await` around it.)
                let mut tried = None;
                let mut awaited = false;
                while !object && initializers::is_self_init_call(e) {
                    let inner = match &mut e.kind {
                        ExprKind::Try(kind, inner) => {
                            tried = Some(*kind);
                            inner
                        }
                        ExprKind::Await(inner) => {
                            awaited = true;
                            inner
                        }
                        _ => break,
                    };
                    *e = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
                }
                if let ExprKind::Call { callee: Callee::Method(recv, name, nspan), args, .. } = &mut e.kind
                    && name == "init"
                    && matches!(recv.kind, ExprKind::SelfRef)
                    && !object
                {
                    let Some((id, _)) = self.self_ctx.filter(|_| self.in_init) else {
                        return Err(Diagnostic::error(*nspan, "'self.init' can only be called inside an initializer"));
                    };
                    let info = self.struct_info(id);
                    let callee = if info.builtin.is_some() && info.type_args.is_some() {
                        Callee::Type(TypeRef { kind: TypeRefKind::Name("Self".into()), span: *nspan })
                    } else {
                        Callee::Name(info.name.clone(), *nspan)
                    };
                    let value = Expr::new(
                        ExprKind::Call { callee, args: std::mem::take(args), target: CallTarget::Unresolved },
                        e.span,
                    );
                    let value = if awaited { Expr::new(ExprKind::Await(Box::new(value)), e.span) } else { value };
                    let value = match tried {
                        Some(kind) => Expr::new(ExprKind::Try(kind, Box::new(value)), e.span),
                        None => value,
                    };
                    let target = Expr::new(ExprKind::SelfRef, recv.span);
                    s.kind = StmtKind::Assign { target, op: AssignOp::Assign, value };
                    self.direct_init = tried.is_some();
                    return self.stmt(s);
                }
                // A statement `try? f()` ignores the result and any error:
                // `do { try f() } catch {}` (`f` may return nothing).
                if let ExprKind::Try(TryKind::Optional, _) = &e.kind {
                    let span = e.span;
                    let ExprKind::Try(_, inner) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
                    let body = Block {
                        stmts: vec![Stmt {
                            kind: StmtKind::Expr(Expr::new(ExprKind::Try(TryKind::Plain, inner), span)),
                            span,
                        }],
                    };
                    let catch = CatchClause {
                        ty: None,
                        pattern: None,
                        guard: None,
                        body: Block { stmts: Vec::new() },
                        span,
                        cast: None,
                    };
                    s.kind = StmtKind::DoCatch { throws: None, body, catches: vec![catch], error_var: String::new() };
                    return self.stmt(s);
                }
                if self.expr(e, None)? == Type::Nil {
                    return Err(Diagnostic::error(e.span, "'nil' requires a contextual type"));
                }
            }
            StmtKind::If { conds, then, els } => {
                self.scopes.push(HashMap::new());
                let r = self.conds(conds).and_then(|_| self.block(then));
                self.scopes.pop();
                r?;
                if let Some(b) = els {
                    self.block(b)?;
                }
            }
            StmtKind::Guard { conds, els } => {
                // Bindings are visible after the guard, but not in its else block.
                self.scopes.push(HashMap::new());
                let r = self.conds(conds);
                let bound = self.scopes.pop().unwrap();
                r?;
                self.block(els)?;
                if !block_exits(els) {
                    return Err(Diagnostic::error(
                        s.span,
                        "'guard' body must not fall through, consider using a 'return' or 'break' to exit the scope",
                    ));
                }
                for (name, info) in bound {
                    if self.scopes.last().unwrap().contains_key(&name) {
                        return Err(Diagnostic::error(s.span, format!("invalid redeclaration of '{name}'")));
                    }
                    if self.scopes.len() == 1 && self.ret_ty.is_none() {
                        self.globals.push((info.unique.clone(), info.ty));
                    }
                    self.scopes.last_mut().unwrap().insert(name, info);
                }
            }
            StmtKind::TupleDecl { mutable, names, init, types } => {
                let t = self.expr(init, None)?;
                let Some(elems) = t.tuple_elems() else {
                    return Err(Diagnostic::error(
                        init.span,
                        format!("cannot destructure a value of type '{t}' as a tuple"),
                    ));
                };
                if elems.len() != names.len() {
                    return Err(Diagnostic::error(
                        s.span,
                        format!("tuple pattern has {} elements, but the value has {}", names.len(), elems.len()),
                    ));
                }
                *types = elems.iter().map(|e| e.1).collect();
                for (n, (_, ty)) in names.iter_mut().zip(elems) {
                    if let Some((name, span)) = n {
                        *name = self.declare(name, *span, ty, *mutable)?;
                    }
                }
            }
            StmtKind::While { conds, body } => {
                self.scopes.push(HashMap::new());
                let r = self.conds(conds).and_then(|_| self.block(body));
                self.scopes.pop();
                r?;
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body)?;
                let outer = self.unset.clone();
                if let Some(unset) = self.unset_at.get(&cond.span) {
                    self.unset = unset.clone();
                }
                self.cond(cond)?;
                self.unset = outer;
            }
            StmtKind::ForRange { var, var_span, lo, hi, inclusive, body } => {
                let bounds = (lo.clone(), hi.clone());
                // A literal bound takes its type from the other bound.
                let (lt, ht) = if is_literal_expr(lo) && !is_literal_expr(hi) {
                    let ht = self.expr(hi, None)?;
                    (self.expr(lo, Some(ht))?, ht)
                } else {
                    let lt = self.expr(lo, None)?;
                    (lt, self.expr(hi, Some(lt))?)
                };
                if lt == ht && self.counts(lt) {
                    // `for day in first...last`
                    let name = if *inclusive { "__tsClosedRange" } else { "__tsRange" };
                    let at = lo.span;
                    let args = [bounds.0, bounds.1].map(|value| Arg { label: None, value });
                    let seq = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name(name.into(), at),
                            args: args.into(),
                            target: CallTarget::Unresolved,
                        },
                        at,
                    );
                    let vars = vec![var.take().map(|v| (v, *var_span))];
                    let body = std::mem::replace(body, Block { stmts: Vec::new() });
                    s.kind = StmtKind::ForEach { vars, tuple: false, seq, body, elem: Type::Unknown };
                    return self.stmt(s);
                }
                for (e, t) in [(&*lo, lt), (&*hi, ht)] {
                    if !t.is_integer() {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("only integer ranges can be iterated for now; this bound has type '{t}'"),
                        ));
                    }
                }
                if lt != ht {
                    return Err(Diagnostic::error(
                        s.span,
                        format!("range bounds have different types '{lt}' and '{ht}'"),
                    ));
                }
                self.scopes.push(HashMap::new());
                if let Some(v) = var {
                    *v = self.declare(v, *var_span, lt, false)?;
                }
                let r = self.block(body);
                self.scopes.pop();
                r?;
            }
            StmtKind::Return(value) => {
                let Some(want) = self.ret_ty else {
                    return Err(Diagnostic::error(s.span, "return invalid outside of a func"));
                };
                // The first `return value` of a closure gives its result type.
                if want == Type::Unknown && !self.closures.is_empty() {
                    let Some(e) = value else {
                        return Err(Diagnostic::error(s.span, "non-void closure should return a value"));
                    };
                    let mut checked = e.clone();
                    let t = self.expr(&mut checked, None)?;
                    if t == Type::Nil {
                        if self.skip_nil_returns {
                            return Ok(());
                        }
                        return Err(Diagnostic::error(e.span, "'nil' requires a contextual type"));
                    }
                    if t == Type::Void {
                        self.ret_ty = Some(t);
                        return self.stmt(s);
                    }
                    *e = checked;
                    let t = if self.nil_returns && t.optional_inner().is_none() { Type::optional(t) } else { t };
                    self.convert(e, t)?;
                    self.ret_ty = Some(t);
                    return Ok(());
                }
                if want == Type::Unknown && self.closures.is_empty() && self.infer_ret.is_some() {
                    // Inferring an opaque result type: every return must
                    // produce the same underlying type.
                    let Some(e) = value else {
                        return Err(Diagnostic::error(s.span, "non-void function should return a value"));
                    };
                    let t = self.expr(e, None)?;
                    if is_fatal_call(e) {
                        return Ok(());
                    }
                    let t = self.infer_shape.as_ref().map_or(t, |r| opaque::shaped(r, t));
                    let found = self.infer_ret.as_mut().unwrap();
                    match found {
                        // (`return nil` says nothing of `(some P)?`.)
                        Some(_) if t == Type::Nil => {}
                        Some((Type::Nil, _)) | None => *found = Some((t, e.span)),
                        Some((first, _)) if *first == t => {}
                        Some((first, _)) => {
                            let first = *first;
                            return Err(Diagnostic::error(e.span, MISMATCHED_RESULTS).with_note(format!(
                                "return statement has underlying type '{t}', another has '{first}'"
                            )));
                        }
                    }
                    return Ok(());
                }
                match value {
                    None if want != Type::Void => {
                        return Err(Diagnostic::error(
                            s.span,
                            format!("non-void function should return a value of type '{want}'"),
                        ));
                    }
                    None => {}
                    Some(e) => {
                        let t = self.expr(e, Some(want))?;
                        if want == Type::Void && t.as_result() == Type::Void {
                            // `return f()` of a `Void` call is `f(); return`.
                            let e = value.take().unwrap();
                            let span = s.span;
                            let stmts = vec![
                                Stmt { kind: StmtKind::Expr(e), span },
                                Stmt { kind: StmtKind::Return(None), span },
                            ];
                            s.kind = StmtKind::Block(Block { stmts });
                            return Ok(());
                        }
                        if want == Type::Void {
                            return Err(Diagnostic::error(e.span, "unexpected non-void return value in void function"));
                        }
                        self.convert(e, want).map_err(|d| d.with_note("in return statement"))?;
                    }
                }
            }
            StmtKind::Switch { subject, cases } => self.switch(subject, cases, s.span)?,
            StmtKind::ForEach { .. } => self.for_each(s)?,
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
            StmtKind::Labeled { label, body } => {
                let each = matches!(body.kind, StmtKind::ForEach { .. });
                self.stmt(body)?;
                // A loop over a `Sequence` is a block around a `while` now:
                // the label goes on the loop.
                if each
                    && let StmtKind::Block(b) = &mut body.kind
                    && let Some(lp) = b.stmts.last_mut()
                {
                    let span = lp.span;
                    let inner = std::mem::replace(lp, Stmt { kind: StmtKind::Break(None), span });
                    lp.kind = StmtKind::Labeled { label: std::mem::take(label), body: Box::new(inner) };
                    *s = std::mem::replace(&mut **body, Stmt { kind: StmtKind::Break(None), span });
                }
            }
            StmtKind::LocalFunc(f) if !f.generics.is_empty() => {
                return Err(Diagnostic::error(f.generics[0].span, "generic local functions are not supported yet"));
            }
            StmtKind::LocalFunc(f) => {
                self.local_func(f)?;
                // The backends find local functions in function bodies, not
                // in closures: one declared in a closure becomes a global.
                if self.closures.last().is_some_and(|c| !c.function) {
                    self.boxed.hoisted.push(Rc::new((**f).clone()));
                }
            }
            StmtKind::Block(b) => self.block(b)?,
            StmtKind::Defer(b) => {
                // Errors cannot leave a `defer` body.
                self.throw_ctx.push(ThrowCtx::Func(None));
                let outer = std::mem::replace(&mut self.in_defer, true);
                let r = self.outside_async(|cx| cx.block(b));
                self.in_defer = outer;
                self.throw_ctx.pop();
                r?
            }
            StmtKind::Throw(e) => self.throw_stmt(e, s.span)?,
            StmtKind::DoCatch { throws, body, catches, error_var } => {
                self.do_catch(throws.as_ref(), body, catches, error_var, s.span)?
            }
        }
        Ok(())
    }

    fn for_each(&mut self, s: &mut Stmt) -> Result<()> {
        let StmtKind::ForEach { vars, tuple, seq, body, .. } = &mut s.kind else { unreachable!() };
        allow_slice(seq);
        // `for i in a.indices` iterates over `0..<a.count`.
        // (Other types' `indices` are sequences.)
        if let ExprKind::Member(base, field, _) = &mut seq.kind
            && field == "indices"
            && self.expr(&mut base.clone(), None).map_or(true, |t| t.array_elem().is_some())
        {
            self.expr(base, None)?;
            if *tuple {
                return Err(Diagnostic::error(s.span, "a range's elements are integers, not tuples"));
            }
            let span = seq.span;
            let base = std::mem::replace(base, Box::new(Expr::new(ExprKind::Nil, span)));
            let mut lo = Expr::new(ExprKind::Int(0), span);
            lo.ty = Type::Int;
            let mut hi = Expr::new(ExprKind::Member(base, "count".into(), span), span);
            hi.ty = Type::Int;
            let mut var = vars[0].clone();
            let mut body = std::mem::take(body);
            self.scopes.push(HashMap::new());
            let r = (|| {
                if let Some((v, vspan)) = &mut var {
                    *v = self.declare(v, *vspan, Type::Int, false)?;
                }
                self.block(&mut body)
            })();
            self.scopes.pop();
            r?;
            let var_span = var.as_ref().map_or(span, |v| v.1);
            s.kind = StmtKind::ForRange { var: var.map(|v| v.0), var_span, lo, hi, inclusive: false, body };
            return Ok(());
        }
        // A user type conforming to `Sequence`.
        let mut probe = seq.clone();
        let saved_boxed = self.boxed.clone();
        let pt = self.expr(&mut probe, None);
        self.boxed = saved_boxed;
        let pt = pt?;
        if let Type::Struct(id) | Type::Class(id) | Type::Enum(id) = pt {
            return self.sequence_loop(s, id);
        }
        if self.any_sequence(pt) {
            *seq = collected(std::mem::replace(seq, Expr::new(ExprKind::Nil, seq.span)));
            return self.for_each(s);
        }
        let StmtKind::ForEach { vars, tuple, seq, body, elem } = &mut s.kind else { unreachable!() };
        let st = self.expr(seq, None)?;
        let Some(et) = builtin_element(st) else {
            return Err(Diagnostic::error(seq.span, format!("for-in loop requires '{st}' to conform to 'Sequence'")));
        };
        *elem = et;
        let types = if *tuple {
            match et.tuple_elems() {
                Some(elems) if elems.len() == vars.len() => elems.into_iter().map(|e| e.1).collect(),
                _ => {
                    return Err(Diagnostic::error(
                        s.span,
                        format!("tuple pattern cannot match values of non-tuple type '{et}'"),
                    ));
                }
            }
        } else {
            vec![et]
        };
        self.scopes.push(HashMap::new());
        let r = (|| {
            for (v, t) in vars.iter_mut().zip(types) {
                if let Some((name, span)) = v {
                    *name = self.declare(name, *span, t, false)?;
                }
            }
            self.block(body)
        })();
        self.scopes.pop();
        r
    }

    fn var_by_unique(&self, unique: &str) -> &VarInfo {
        self.scopes
            .iter()
            .rev()
            .find_map(|s| s.values().find(|v| v.unique == unique))
            .or_else(|| self.static_by_unique(unique))
            .expect("resolved name")
    }

    /// Lowers an assignment to a computed property (`getter` is the already
    /// checked read of it) into a call of its setter.
    fn setter_call(&mut self, getter: &Expr, sig: &FuncSig, op: AssignOp, value: &mut Expr, ty: Type) -> Result<Expr> {
        let ExprKind::Call { callee: Callee::Method(recv, name, nspan), args: index, .. } = &getter.kind else {
            return self.static_setter_call(getter, sig, op, value, ty);
        };
        let (id, _) = sig.owner.unwrap();
        // A subscript's setter takes its index arguments first.
        let mut labels: Vec<Option<String>> = index.iter().map(|a| a.label.clone()).collect();
        labels.push(None);
        let key = (id, member_key(FuncKind::Setter, name), labels);
        // Subscripts can be overloaded by parameter type.
        let same = |s: &&FuncSig| s.params[..index.len()] == sig.params[..];
        let setter = match self.method_overloads.get(&key) {
            Some(all) => all.iter().find(same),
            None => self.methods.get(&key).filter(same),
        };
        let Some(setter) = setter.cloned() else {
            if is_named(name, "subscript") {
                return Err(Diagnostic::error(getter.span, "cannot assign through subscript: subscript is get-only"));
            }
            return Err(Diagnostic::error(
                *nspan,
                format!("cannot assign to property: '{name}' is a get-only property"),
            ));
        };
        if self.hidden_member(&setter, nspan.start).is_some() && self.hidden_member(sig, nspan.start).is_none() {
            return Err(access::setter_error(name, *nspan, "assign to"));
        }
        let in_place = setter.owner.unwrap().1;
        match (
            if in_place || self.nc_mutating.contains(&setter.symbol) {
                self.check_assignable(recv, "assign to")
            } else {
                Ok(())
            },
            &recv.kind,
        ) {
            (Ok(()), _) => {}
            (Err(_), ExprKind::SelfRef) => {
                return Err(Diagnostic::error(getter.span, "cannot assign to property: 'self' is immutable")
                    .with_note("mark method 'mutating' to make 'self' mutable"));
            }
            (Err(d), _) => return Err(d),
        }
        let mut args = index.clone();
        args.push(Arg { label: None, value: self.new_value(getter, op, value, ty)? });
        let mut call = Expr::new(
            ExprKind::Call {
                callee: Callee::Method(recv.clone(), name.clone(), *nspan),
                args,
                target: CallTarget::Method { symbol: setter.symbol.clone(), mutating: in_place },
            },
            getter.span,
        );
        call.ty = Type::Void;
        Ok(call)
    }

    /// The same for a static property or a global variable.
    fn static_setter_call(
        &mut self,
        getter: &Expr,
        sig: &FuncSig,
        op: AssignOp,
        value: &mut Expr,
        ty: Type,
    ) -> Result<Expr> {
        let owner = self.methods.iter().find(|(_, s)| s.symbol == sig.symbol).map(|(k, _)| k.0);
        let setter = format!("{STATIC_SETTER}{}", sig.name);
        let key = owner.map(|id| (id, member_key(FuncKind::Static, &setter), vec![None]));
        let Some(setter) = key.and_then(|k| self.methods.get(&k)).cloned() else {
            let global = owner.is_some_and(|id| self.struct_info(id).name == FILE_GLOBALS);
            let what = if global { "value" } else { "property" };
            let text = format!("cannot assign to {what}: '{}' is a get-only property", sig.name);
            return Err(Diagnostic::error(getter.span, text));
        };
        let args = vec![Arg { label: None, value: self.new_value(getter, op, value, ty)? }];
        let callee = Callee::Name(setter.name, getter.span);
        let mut call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Func(setter.symbol) }, getter.span);
        call.ty = Type::Void;
        Ok(call)
    }

    /// What `x = value` (or `x += value`) sets the computed property that
    /// `getter` reads to.
    fn new_value(&mut self, getter: &Expr, op: AssignOp, value: &mut Expr, ty: Type) -> Result<Expr> {
        if let AssignOp::Compound(bop) = op {
            compound_ok(bop, ty, getter.span)?;
        }
        let shift = matches!(op, AssignOp::Compound(b) if is_shift(b));
        let vt = self.expr(value, if shift { None } else { Some(ty) })?;
        if shift && !vt.is_integer() {
            return Err(Diagnostic::error(value.span, format!("shift amount must be an integer, found '{vt}'")));
        }
        if !shift {
            self.convert(value, ty)?;
        }
        let mut new_value = value.clone();
        if let AssignOp::Compound(bop) = op {
            new_value = Expr::new(ExprKind::Binary(bop, Box::new(getter.clone()), Box::new(new_value)), value.span);
            new_value.ty = ty;
        }
        Ok(new_value)
    }

    /// `x[i]` (or `g[a, b]`, `m[row: r]`) of a type with a subscript: a call
    /// of the subscript's getter. Assigning to it calls its setter.
    fn user_subscript(&mut self, e: &mut Expr, id: StructId) -> Result<Type> {
        let span = e.span;
        let ExprKind::Subscript(base, index) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
        let mut args: Vec<Arg> = match index.kind {
            ExprKind::Tuple(elems) => elems.into_iter().map(|(label, value)| Arg { label, value }).collect(),
            _ => vec![Arg { label: None, value: *index }],
        };
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let name = self.member_name(id, false, "subscript", Some(&labels), span.start);
        let name = name.unwrap_or_else(|| "subscript".to_string());
        let key = (id, member_key(FuncKind::Getter, &name), labels.clone());
        let Some(sig) = self.methods.get(&key).cloned() else {
            let shown: Vec<String> = labels.iter().map(|l| format!("{}:", l.as_deref().unwrap_or("_"))).collect();
            return Err(Diagnostic::error(
                span,
                format!(
                    "no subscript of '{}' accepts the argument labels '({})'",
                    self.nominal_type(id),
                    shown.join("")
                ),
            ));
        };
        let sig = self.overload(&key, sig, &args, None, span)?;
        self.check_args(&mut args, &sig)?;
        e.kind = ExprKind::Call {
            callee: Callee::Method(base, name, span),
            args,
            target: CallTarget::Method { symbol: sig.symbol.clone(), mutating: false },
        };
        e.ty = sig.ret;
        Ok(sig.ret)
    }

    /// Whether `base` is the `self` of an initializer that sets the
    /// properties itself.
    fn sets_constants(&self, base: &Expr) -> bool {
        self.in_init && !self.delegates && matches!(base.kind, ExprKind::SelfRef)
    }

    /// Checks that an already type-checked expression is a mutable place.
    /// `verb` completes "cannot <verb> value/property".
    fn check_assignable(&self, e: &Expr, verb: &str) -> Result<()> {
        self.check_place(e, verb, verb == "assign to")
    }

    /// `whole` when `e` gets a new value, not a change of the one it has: an
    /// initializer gives a constant its value that way.
    fn check_place(&self, e: &Expr, verb: &str, whole: bool) -> Result<()> {
        match &e.kind {
            // A weak or unowned capture, which reads its box.
            ExprKind::Member(base, field, _)
                if field == "value" && matches!(&base.kind, ExprKind::Name(u) if u.starts_with("$box_")) =>
            {
                let ExprKind::Name(u) = &base.kind else { unreachable!() };
                let name = &source_name(u)["$box_".len()..];
                Err(Diagnostic::error(e.span, format!("cannot {verb} value: '{name}' is a 'let' constant")))
            }
            ExprKind::Name(unique) => {
                if !self.var_by_unique(unique).mutable && !(whole && self.deferred.contains(unique)) {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("cannot {verb} value: '{}' is a 'let' constant", source_name(unique)),
                    )
                    .let_to_var(self.let_keywords.get(unique.as_str())));
                }
                self.check_static_setter(unique, e.span, verb)
            }
            ExprKind::SelfRef => match self.self_ctx {
                Some((_, true)) => Ok(()),
                _ => Err(Diagnostic::error(e.span, format!("cannot {verb} value: 'self' is immutable"))
                    .with_note("mark method 'mutating' to make 'self' mutable")),
            },
            // Memory a pointer points to is not part of the pointer's value.
            ExprKind::Member(base, _, _) | ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => {
                if base.ty.pointer_info().is_some_and(|(_, m)| m) {
                    Ok(())
                } else {
                    let msg = match &e.kind {
                        ExprKind::Subscript(..) => format!("cannot {verb} value: subscript is get-only"),
                        _ => format!("cannot {verb} property: 'pointee' is a get-only property"),
                    };
                    Err(Diagnostic::error(e.span, msg).with_note(format!(
                        "'{}' is read-only; use UnsafeMutablePointer to write through a pointer",
                        base.ty
                    )))
                }
            }
            ExprKind::Member(base, field, fspan)
                if matches!(base.ty, Type::Class(_)) && !self.is_noncopyable(base.ty) =>
            {
                // A class property can change through any reference to the object.
                let Type::Class(id) = base.ty else { unreachable!() };
                let (_, info) = self.struct_info(id).field(field).expect("checked member");
                if !info.mutable && !(whole && self.sets_constants(base) && self.is_own(field)) {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("cannot {verb} property: '{field}' is a 'let' constant"),
                    ));
                }
                self.check_setter(id, field, *fspan, verb)
            }
            ExprKind::Member(base, field, fspan) => {
                let (Type::Struct(id) | Type::Class(id)) = base.ty else {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("cannot {verb} property: '{field}' is a get-only property"),
                    ));
                };
                let (_, info) = self.struct_info(id).field(field).expect("checked member");
                if !info.mutable && !(whole && self.sets_constants(base) && self.is_own(field)) {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("cannot {verb} property: '{field}' is a 'let' constant"),
                    ));
                }
                self.check_setter(id, field, *fspan, verb)?;
                match (self.check_place(base, verb, false), &base.kind) {
                    (Ok(()), _) => Ok(()),
                    (Err(_), ExprKind::SelfRef) => {
                        Err(Diagnostic::error(e.span, format!("cannot {verb} property: 'self' is immutable"))
                            .with_note("mark method 'mutating' to make 'self' mutable"))
                    }
                    (Err(_), ExprKind::Name(u)) => Err(Diagnostic::error(
                        e.span,
                        format!("cannot {verb} property: '{}' is a 'let' constant", source_name(u)),
                    )
                    .let_to_var(self.let_keywords.get(u.as_str()))),
                    (Err(d), _) => Err(d),
                }
            }
            // `k` in `{ k, v in ... }`, given one tuple.
            ExprKind::TupleField(tuple, i) if matches!(&tuple.kind, ExprKind::Name(u) if u.starts_with("$tuple")) => {
                let ExprKind::Name(u) = &tuple.kind else { unreachable!() };
                let part = format!("$part:{i}:{}", source_name(u));
                let name = self.scopes.iter().flatten().find(|(_, v)| v.unique == part).map_or("", |(n, _)| n);
                Err(Diagnostic::error(e.span, format!("cannot {verb} value: '{name}' is a 'let' constant"))
                    .let_to_var(None))
            }
            ExprKind::Paren(inner)
            | ExprKind::TupleField(inner, _)
            | ExprKind::Checked(inner)
            | ExprKind::ForceUnwrap(inner)
            | ExprKind::BindOptional(inner) => self.check_place(inner, verb, whole),
            ExprKind::Subscript(base, _) | ExprKind::DictDefault(base, ..) => {
                match (self.check_place(base, verb, false), &base.kind) {
                    (Ok(()), _) => Ok(()),
                    (Err(_), ExprKind::Name(u)) if verb == "assign to" => Err(Diagnostic::error(
                        e.span,
                        format!("cannot assign through subscript: '{}' is a 'let' constant", source_name(u)),
                    )
                    .let_to_var(self.let_keywords.get(u.as_str()))),
                    (Err(d), _) => Err(d),
                }
            }
            ExprKind::Call { callee: Callee::Method(_, m, _), .. } if is_named(m, "subscript") => {
                self.changed_in_place(e);
                if !self.is_settable(e) {
                    let message = format!("cannot {verb} value: subscript is get-only");
                    return Err(Diagnostic::error(e.span, message));
                }
                Err(Diagnostic::error(e.span, "changing part of a subscript's value is not supported yet")
                    .with_note("read it into a variable, change that, and assign it back"))
            }
            ExprKind::Call { callee: Callee::Method(b, m, at), target: CallTarget::Witness(_), .. }
                if verb == "assign to" && matches!(b.ty, Type::Existential(_)) && e.span.end == at.end =>
            {
                Err(Diagnostic::error(*at, format!("cannot assign to property: '{m}' is a get-only property")))
            }
            _ => {
                self.changed_in_place(e);
                if let Some(what) = self.read_only_path(e) {
                    return Err(Diagnostic::error(e.span, format!("cannot {verb} value: {what}")));
                }
                Err(Diagnostic::error(e.span, format!("cannot {verb} this expression: it is not a variable")))
            }
        }
    }

    /// Converts an already type-checked expression to `want`, wrapping it in
    /// an optional (`T` to `T?`, `nil` to `T?`) where Swift does so implicitly.
    fn convert(&mut self, e: &mut Expr, want: Type) -> Result<()> {
        if e.ty == Type::Void && want != Type::Void {
            self.value_of(e, Type::Void);
        }
        let have = e.ty;
        if have == want {
            return Ok(());
        }
        // A subclass reference (or optional one) is usable as its superclass,
        // and a tuple as one with or without labels.
        if self.upcastable(have, want) || relabeled(have, want) {
            let span = e.span;
            let old = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
            *e = Expr::new(ExprKind::Upcast(Box::new(old)), span);
            e.ty = want;
            return Ok(());
        }
        if self.erasable(have, want) {
            return self.erase(e, want);
        }
        if let Some(name) = self.super_bound(have, want) {
            return self.as_super(e, name, want);
        }
        if self.plain_key_path(e, want)? {
            return Ok(());
        }
        // What an optional holds, as an `any P`.
        if let (Some(x), Some(any)) = (have.optional_inner(), want.optional_inner())
            && (self.erasable(x, any) || self.fitting_collection(x, any))
        {
            let span = e.span;
            let mut held = Expr::new(ExprKind::BindOptional(Box::new(e.clone())), span);
            held.ty = x;
            self.convert(&mut held, any)?;
            *e = Expr::new(ExprKind::OptionalEval(Box::new(held)), span);
            e.ty = want;
            return Ok(());
        }
        // A mutable pointer is usable as an immutable one.
        if only_reads(have, want) {
            return Ok(());
        }
        // A function that does not throw can be used where one may.
        if let (Some(hp), Some(wp)) = (have.func_parts(), want.func_parts())
            && hp == wp
        {
            if have.func_throws() && !want.func_throws() {
                return Err(Diagnostic::error(
                    e.span,
                    format!(
                        "invalid conversion from throwing function of type '{have}' to non-throwing function type '{want}'"
                    ),
                ));
            }
            if let Some(error) = want.func_error()
                && have.func_throws()
                && have.func_error() != Some(error)
            {
                let given = have.func_error().map_or("any Error".into(), |e| e.to_string());
                return Err(Diagnostic::error(
                    e.span,
                    format!("invalid conversion of thrown error type '{given}' to '{error}'"),
                ));
            }
            if have.func_is_async() && !want.func_is_async() {
                return Err(Diagnostic::error(
                    e.span,
                    format!(
                        "invalid conversion from 'async' function of type '{have}' to synchronous function type '{want}'"
                    ),
                ));
            }
            // Both are represented alike; `e` keeps its type, which tells a
            // `rethrows` call whether it throws.
            return Ok(());
        }
        if self.fitting_function(have, want) {
            return self.fit_function(e, want);
        }
        if self.fitting_tuple(have, want) {
            return self.fit_tuple(e, want);
        }
        if self.fitting_collection(have, want) {
            return self.fit_collection(e, want);
        }
        if let Some(inner) = want.optional_inner() {
            if have == Type::Nil {
                e.ty = want;
                return Ok(());
            }
            if have == inner
                || inner.optional_inner().is_some()
                || self.upcastable(have, inner)
                || self.erasable(have, inner)
                || (have.func_parts().is_some() && have.func_parts() == inner.func_parts())
                || only_reads(have, inner)
                || relabeled(have, inner)
                || self.fitting_function(have, inner)
                || self.fitting_tuple(have, inner)
                || self.fitting_collection(have, inner)
            {
                if have != inner {
                    self.convert(e, inner)?;
                }
                let span = e.span;
                let old = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
                *e = Expr::new(ExprKind::InjectOptional(Box::new(old)), span);
                e.ty = want;
                return Ok(());
            }
        }
        if self.unwrap_implicit(e).is_some() {
            return self.convert(e, want);
        }
        if have == Type::Nil {
            return Err(Diagnostic::error(
                e.span,
                format!("'nil' cannot initialize or be assigned to non-optional type '{want}'"),
            ));
        }
        if want.optional_inner().unwrap_or(want).existential_protos().is_some_and(|ps| ps.is_empty())
            && !matches!(have, Type::Unknown | Type::Struct(_) | Type::Enum(_))
        {
            let message = format!("values of type '{have}' as 'Any' are not supported yet");
            return Err(Diagnostic::error(e.span, message));
        }
        let mut d = mismatch(e.span, have, want);
        if have.optional_inner() == Some(want) {
            d = Diagnostic::error(
                e.span,
                format!("value of optional type '{have}' must be unwrapped to a value of type '{want}'"),
            )
            .with_note("use 'if let', 'guard let', '??' or '!' to unwrap it");
        }
        Err(d)
    }

    /// Notes that the value `e` is no part of another: a collection literal
    /// needs its type written there if that has `Any`.
    fn note_alone(&mut self, mut e: &Expr) {
        while let ExprKind::Paren(inner) | ExprKind::Try(_, inner) = &e.kind {
            e = inner;
        }
        if matches!(e.kind, ExprKind::ArrayLit(_) | ExprKind::DictLit(_)) {
            self.alone = Some(e.span);
        }
    }

    /// `d` about the values of a dictionary literal with the checked `keys`.
    fn in_dictionary(&self, mut d: Diagnostic, keys: &[Expr]) -> Diagnostic {
        if let Some(rest) = d.message.strip_prefix("heterogeneous collection literal could only be inferred to '[") {
            let key = keys.first().map_or(Type::Unknown, |k| k.ty);
            d.message = format!("heterogeneous collection literal could only be inferred to '[{key} : {rest}");
        }
        d
    }

    /// Makes `elems`, the checked elements of the literal at `span`, which
    /// have nothing else in common, values of `Any`, or of `Any?`.
    fn elements_as_any(&mut self, elems: &mut [Expr], types: &[Type], span: Span) -> Result<Type> {
        let mut any = TypeRef { kind: TypeRefKind::Name("Any".into()), span };
        let nil = types.iter().any(|t| *t == Type::Nil || t.optional_inner().is_some());
        if nil {
            any = TypeRef { kind: TypeRefKind::Optional(Box::new(any), false), span };
        }
        if self.alone == Some(span) || !self.has_any {
            let message = format!(
                "heterogeneous collection literal could only be inferred to '[{}]'; add explicit type annotation if this is intentional",
                if nil { "Any?" } else { "Any" }
            );
            return Err(Diagnostic::error(span, message));
        }
        let t = self.resolve_type(&any)?;
        for x in elems {
            self.convert(x, t)?;
        }
        Ok(t)
    }

    /// The element type of a non-empty array literal without context.
    fn unify_elements(&mut self, elems: &mut [Expr], span: Span) -> Result<Type> {
        // `.a` has the type of the others: `[E.b, .a]`.
        // (And `[]` that of the others: `[[1], []]`.)
        // (So have their parts: `[(1, E.b), (2, .a)]`.)
        if let Some(t) = self.tuples_with_nil(elems)? {
            return Ok(t);
        }
        let open = |x: &Expr| is_implicit_member(x) || is_empty_literal(x) || has_open_part(x);
        let own = elems.iter().any(|x| !open(x) && !matches!(x.kind, ExprKind::Nil));
        let mut types = Vec::new();
        let literal = |x: &Expr| {
            is_literal_expr(x) || is_str_lit(x) || matches!(x.kind, ExprKind::ArrayLit(_) | ExprKind::DictLit(_))
        };
        let mixed = elems.iter().any(literal) && !elems.iter().all(literal);
        let written = if mixed { elems.to_vec() } else { Vec::new() };
        for x in elems.iter_mut() {
            let later = own && open(x);
            types.push(if later { Type::Unknown } else { self.value(x, None)? });
        }
        // `[shelf, [1, 2]]` with a `shelf` that a literal can be.
        let named =
            |t: &Type| matches!(t.optional_inner().unwrap_or(*t), Type::Struct(_) | Type::Enum(_) | Type::Class(_));
        if let Some(i) = written.iter().zip(&types).position(|(x, t)| !literal(x) && named(t)) {
            let want = types[i];
            for (i, x) in written.into_iter().enumerate() {
                let mut made = x;
                if literal(&made) && !open(&made) && types[i] != want && self.expr(&mut made, Some(want)).is_ok() {
                    types[i] = made.ty;
                    elems[i] = made;
                }
            }
        }
        let first = types.iter().copied().find(|t| !matches!(t, Type::Nil | Type::Unknown));
        for (x, t) in elems.iter_mut().zip(&mut types).filter(|(_, t)| **t == Type::Unknown) {
            *t = self.value(x, first)?;
        }
        let Some(mut t) = types.iter().copied().find(|t| *t != Type::Nil) else {
            return Err(Diagnostic::error(span, "'nil' requires a contextual type"));
        };
        // Integer literals join a floating-point type, as in `[1, 2.5]`.
        if t == Type::Int
            && let Some(f) = types.iter().copied().find(|t| t.is_float())
        {
            t = f;
        }
        // Those in a literal, too, as in `[[1], [2.5]]`.
        for x in &types {
            t = joined_numbers(t, *x).unwrap_or(t);
        }
        // Objects of several classes are of the one that all inherit from.
        if let Type::Class(mut c) = t {
            let all: Option<Vec<StructId>> =
                types.iter().map(|t| if let Type::Class(c) = t { Some(*c) } else { None }).collect();
            while let Some(p) = self.struct_info(c).superclass
                && all.as_ref().is_some_and(|all| !all.iter().all(|x| self.is_subclass(*x, c)))
            {
                c = p;
            }
            if all.is_some_and(|all| all.iter().all(|x| self.is_subclass(*x, c))) {
                t = Type::Class(c);
            }
        }
        t = self.common_class_type(&types, span)?.unwrap_or(t);
        if t.optional_inner().is_none() && types.iter().any(|x| *x == Type::Nil || x.optional_inner() == Some(t)) {
            t = Type::optional(t);
        }
        let checked = elems.to_vec();
        let all = types.clone();
        for (x, have) in elems.iter_mut().zip(types) {
            if have != t && (is_literal_expr(x) || joined_numbers(have, t) == Some(t) && plain_expr(x)) {
                self.expr(x, Some(t))?;
            }
            if !self.convertible(x.ty, t) {
                elems.clone_from_slice(&checked);
                return self.elements_as_any(elems, &all, span);
            }
            self.convert(x, t)?;
        }
        Ok(t)
    }

    /// The type of the tuples `elems` where some have a `nil`:
    /// `[(1, nil), (2, "b")]`, or literals beside others. `None` if none has, or no other says of what
    /// type.
    fn tuples_with_nil(&mut self, elems: &mut [Expr]) -> Result<Option<Type>> {
        let mut nils = Vec::new();
        // The columns that have literals, and those that have others.
        let (mut literals, mut others) = (HashSet::new(), HashSet::new());
        for x in elems.iter() {
            let ExprKind::Tuple(parts) = &x.kind else { return Ok(None) };
            for (i, (_, value)) in parts.iter().enumerate() {
                if matches!(value.kind, ExprKind::Nil) {
                    nils.push(i);
                } else if is_literal_expr(value) || is_str_lit(value) {
                    literals.insert(i);
                } else if !is_implicit_member(value) && !is_empty_literal(value) {
                    others.insert(i);
                }
            }
        }
        if nils.is_empty() {
            // `[(x, "a"), (1, "b")]` with an `x` that a literal can be.
            if literals.is_disjoint(&others) {
                return Ok(None);
            }
            let mut joined = elems.to_vec();
            let Ok(Some(t)) = self.tuples_joined(&mut joined, &nils) else { return Ok(None) };
            elems.clone_from_slice(&joined);
            return Ok(Some(t));
        }
        self.tuples_joined(elems, &nils)
    }

    fn tuples_joined(&mut self, elems: &mut [Expr], nils: &[usize]) -> Result<Option<Type>> {
        // (And whether the type is that of a literal.)
        type Part = (Option<String>, Option<(Type, bool)>);
        let mut parts: Vec<Part> = Vec::new();
        for x in elems.iter() {
            let ExprKind::Tuple(of) = &x.kind else { unreachable!() };
            for (i, (label, value)) in of.iter().enumerate() {
                if parts.len() <= i {
                    parts.push((label.clone(), None));
                }
                let literal = is_literal_expr(value) || is_str_lit(value);
                let known = parts[i].1.is_some_and(|(t, by)| if literal { !by || t != Type::Int } else { !by });
                if known || is_implicit_member(value) || is_empty_literal(value) || matches!(value.kind, ExprKind::Nil)
                {
                    continue;
                }
                let t = self.value(&mut value.clone(), None)?;
                parts[i].1 = Some((t, literal));
            }
        }
        let mut all = Vec::new();
        for (i, (label, t)) in parts.into_iter().enumerate() {
            let Some((t, _)) = t else { return Ok(None) };
            let optional = nils.contains(&i) && t.optional_inner().is_none();
            all.push((label, if optional { Type::optional(t) } else { t }));
        }
        let t = Type::tuple(all);
        for x in elems {
            self.expr(x, Some(t))?;
            self.convert(x, t)?;
        }
        Ok(Some(t))
    }

    /// Notes the variables that a condition has declared since the counter
    /// was `before`: each clause has a scope of its own.
    fn after_clauses(&mut self, before: usize) {
        self.earlier_clauses.clear();
        if self.scopes.len() == 1 {
            return;
        }
        let new =
            |v: &&VarInfo| v.unique.rsplit('_').next().and_then(|n| n.parse().ok()).is_some_and(|n: usize| n > before);
        self.earlier_clauses.extend(self.scopes.last().unwrap().values().filter(new).map(|v| v.unique.clone()));
    }

    /// Checks a condition list, declaring `let` bindings in the current scope.
    fn conds(&mut self, conds: &mut Vec<Cond>) -> Result<()> {
        let before = self.counter;
        let mut k = 0;
        while k < conds.len() {
            k += 1;
            match &mut conds[k - 1] {
                Cond::Expr(e) => self.cond(e)?,
                Cond::Let { mutable, name, name_span, value, ty } => {
                    let t = self.value(value, None)?;
                    let Some(inner) = t.optional_inner() else {
                        return Err(Diagnostic::error(
                            value.span,
                            format!("initializer for conditional binding must have Optional type, not '{t}'"),
                        ));
                    };
                    *ty = inner;
                    self.after_clauses(before);
                    *name = self.declare(name, *name_span, inner, *mutable)?;
                }
                Cond::Case { pattern, value } => {
                    let mut t = self.value(value, None)?;
                    if casts::only_casts([&**pattern]) {
                        self.boxed_subject(value, &mut t)?;
                    }
                    self.after_clauses(before);
                    let matched = self.pattern_with_tests(pattern, t)?;
                    conds.splice(k..k, matched.into_iter().map(Cond::Expr));
                }
            }
        }
        Ok(())
    }

    fn cond(&mut self, e: &mut Expr) -> Result<()> {
        let t = self.unwrapped(e, Some(Type::Bool))?;
        if t != Type::Bool {
            return Err(Diagnostic::error(
                e.span,
                format!("type '{t}' cannot be used as a boolean; test for '!= 0' instead"),
            ));
        }
        Ok(())
    }

    /// Type-checks an expression. `expected` is a contextual type hint used
    /// to give integer literals the type `Double` where needed.
    fn expr(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        self.own_default_subscript(e);
        self.optional_member(e, expected)?;
        if !self.type_params.is_empty() {
            self.rewrite_member_type(e);
        }
        self.pointer_arguments(e);
        if expected.and_then(Type::array_elem).is_some() && more::steps_lazily(e) {
            // The `map` that gives an array is the one of all sequences.
            // (`elements` needs nothing of what is expected.)
            let steps = ExprKind::Member(Box::new(e.clone()), "elements".into(), e.span);
            let args = vec![Arg { label: None, value: Expr::new(steps, e.span) }];
            e.kind =
                ExprKind::Call { callee: Callee::Name("Array".into(), e.span), args, target: CallTarget::Unresolved };
        }
        let ExprKind::Call { callee, args, .. } = &e.kind else {
            if let ExprKind::Name(n) = &e.kind
                && let Some(literal) = self.magic(n, e.span)
            {
                e.kind = literal;
            }
            if let Some(closure) = self.spread_function(e, expected) {
                let written = std::mem::replace(e, closure);
                let t = self.expr_recorded(e, expected)?;
                self.record_type(&written, t);
                return Ok(t);
            }
            if !self.may_be_method(e, expected) {
                return self.expr_recorded(e, expected);
            }
            let written = e.clone();
            return self.expr_recorded(e, expected).or_else(|d| match self.method_value(&written, expected)? {
                Some(closure) => {
                    *e = closure;
                    let t = self.expr_recorded(e, expected)?;
                    self.record_type(&written, t);
                    Ok(t)
                }
                None => Err(d),
            });
        };
        let at = match callee {
            Callee::Name(_, at) | Callee::ImplicitMember(_, at) | Callee::Method(_, _, at) => at.end,
            Callee::Type(t) => t.span.end,
            Callee::Value(v) => v.span.end,
        };
        // A closure without parentheses before it.
        let at = args
            .first()
            .filter(|a| is_trailing_closure(a))
            .map(|a| a.value.span.start)
            .filter(|s| *s == at + 1)
            .unwrap_or(at);
        let before = self.call_at.replace((e.span, at));
        let t = self.expr_recorded(e, expected);
        self.call_at = before;
        t
    }

    fn expr_recorded(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let named = matches!(e.kind, ExprKind::Name(_) | ExprKind::Member(..) | ExprKind::ImplicitMember(..));
        let written = (self.record && named).then(|| e.clone());
        let t = self.expr_unrecorded(e, expected).map_err(|d| self.explain_unmet(d))?;
        let t = if t == Type::Unknown { self.settle_opaque(e)? } else { t };
        if let Some(e) = written {
            self.record_type(&e, t);
        }
        Ok(t)
    }

    /// Notes for editors that `e` is a `t`.
    fn record_type(&mut self, e: &Expr, t: Type) {
        if let ExprKind::Name(n) | ExprKind::Member(_, n, _) | ExprKind::ImplicitMember(n, _) = &e.kind
            && self.record
            && !stdlib::is_library(e.span)
            && e.span != Span::default()
        {
            let owner = self.self_ctx.map(|c| c.0).or(self.static_ctx);
            self.types.push(NamedType::new(e.span, n, t, owner));
        }
    }

    fn expr_unrecorded(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        if !stdlib::is_library(e.span) && e.span != Span::default() {
            self.user_span = e.span;
        }
        if let Some(t) = expected {
            if is_implicit_member(e) {
                self.conforming_static(e, t);
            }
            self.implicit_chain(e, t);
        }
        if self.has_nested {
            self.qualify_nested(e);
        }
        if let ExprKind::Name(n) = &mut e.kind
            && let Some(real) = self.implicit_member_name(n, None, e.span.start)
        {
            *n = real;
        }
        allow_slices(e);
        // `let u: Unicode.Scalar = "a"`: a one-scalar literal.
        if let ExprKind::Str(parts) = &e.kind
            && let [InterpPart::Lit(text)] = parts.as_slice()
            && let Some(Type::Struct(id)) = expected.map(|t| t.optional_inner().unwrap_or(t))
            && self.struct_info(id).name == "Unicode.Scalar"
        {
            let mut scalars = text.chars();
            let (Some(c), None) = (scalars.next(), scalars.next()) else {
                return Err(Diagnostic::error(e.span, "a 'Unicode.Scalar' literal must hold exactly one scalar"));
            };
            let span = e.span;
            e.kind = ExprKind::Call {
                callee: Callee::Name("Unicode.Scalar".into(), span),
                args: vec![Arg { label: Some("_value".into()), value: Expr::new(ExprKind::Int(c as u128 as _), span) }],
                target: CallTarget::Unresolved,
            };
        }
        // `[.a, .b]` for a type with a `__fromArrayLiteral` (option sets).
        if let ExprKind::ArrayLit(_) = &e.kind
            && let Some(Type::Struct(id)) = expected.map(|t| t.optional_inner().unwrap_or(t))
            && self.methods.keys().any(|(sid, n, _)| *sid == id && n.ends_with("__fromArrayLiteral"))
        {
            let span = e.span;
            let lit = std::mem::replace(&mut e.kind, ExprKind::Nil);
            let base = Expr::new(ExprKind::Name(self.struct_info(id).name.clone()), span);
            e.kind = ExprKind::Call {
                callee: Callee::Method(Box::new(base), "__fromArrayLiteral".into(), span),
                args: vec![Arg { label: None, value: Expr::new(lit, span) }],
                target: CallTarget::Unresolved,
            };
        }
        self.own_interpolation(e, expected);
        self.own_literal(e, expected)?;
        self.as_any_hashable(e, expected);
        let t = self.expr_inner(e, expected)?;
        self.check_effects(e)?;
        Ok(t)
    }

    fn expr_inner(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        if let Some(t) = self.note_resumed(e) {
            return Ok(t);
        }
        if let Some(t) = self.own_or_builtin(e, expected)? {
            return Ok(t);
        }
        self.rewrite_key_paths(e);
        if let Some(t) = self.key_path(e, expected)? {
            return Ok(t);
        }
        self.rewrite_metatype(e)?;
        self.rewrite_layout(e)?;
        if self.function_subscripts {
            self.static_subscript(e);
        }
        if !self.user_task {
            concurrency::make_stream(e)?;
        }
        self.name_type_exprs(e)?;
        self.rewrite_super_member(e);
        self.rewrite_dynamic_member(e);
        self.generic_base(e, expected)?;
        self.touch_default(e);
        self.rewrite_zip(e);
        self.rewrite_regex_tuple(e, expected)?;
        self.rewrite_regex_content(e)?;
        self.expect_throwing_task(e, expected);
        self.rewrite_task(e)?;
        self.rewrite_continuation(e, expected)?;
        self.rewrite_random(e);
        self.rewrite_hash(e);
        self.rewrite_debug(e);
        self.print_to(e);
        self.rewrite_getter(e);
        self.rewrite_callable(e)?;
        if matches!(&e.kind, ExprKind::Member(_, n, _) if n == "value" || n == "result") {
            self.throwing_task_value(e)?;
        }
        if let Some(t) = self.own_operation(e, expected)? {
            return Ok(t);
        }
        if self.is_super_subscript(e) {
            return self.super_subscript(e);
        }
        let ty = match &mut e.kind {
            ExprKind::Try(kind, x) => self.try_expr(*kind, x, expected)?,
            ExprKind::Await(x) => self.await_expr(x, expected)?,
            ExprKind::Consume(x) => {
                let t = self.expr(x, expected)?;
                let ok = match &x.kind {
                    ExprKind::Name(u) => {
                        !self.globals.iter().any(|(g, _)| g == u) && self.static_by_unique(u).is_none()
                    }
                    ExprKind::SelfRef => true,
                    _ => false,
                };
                if !ok {
                    return Err(Diagnostic::error(
                        e.span,
                        "'consume' can only be applied to a local variable or parameter",
                    ));
                }
                t
            }
            ExprKind::InOut(_) => {
                return Err(Diagnostic::error(e.span, "'&' may only be used to pass an argument to inout parameter"));
            }
            ExprKind::TypeExpr(_) => unreachable!("named by name_type_exprs"),
            ExprKind::Int(v) => {
                let t = match expected.map(|t| t.optional_inner().unwrap_or(t)) {
                    Some(t) if t.is_numeric() => t,
                    _ => Type::Int,
                };
                if let Some((lo, hi)) = t.int_range()
                    && (*v < lo || *v > hi)
                {
                    let msg = if *v < 0 && lo == 0 {
                        format!("negative integer '{v}' overflows when stored into unsigned type '{t}'")
                    } else {
                        format!("integer literal '{v}' overflows when stored into '{t}'")
                    };
                    return Err(Diagnostic::error(e.span, msg));
                }
                t
            }
            ExprKind::Float(_) => match expected.map(|t| t.optional_inner().unwrap_or(t)) {
                Some(Type::Float) => Type::Float,
                _ => Type::Double,
            },
            ExprKind::Bool(_) => Type::Bool,
            ExprKind::Str(parts)
                if expected.map(|t| t.optional_inner().unwrap_or(t)) == Some(Type::Character)
                    && parts.iter().all(|p| matches!(p, InterpPart::Lit(_))) =>
            {
                // A Character literal: exactly one grapheme cluster.
                let text: String =
                    parts.iter().map(|p| if let InterpPart::Lit(l) = p { l.as_str() } else { "" }).collect();
                if crate::unicode::graphemes(&text).len() != 1 {
                    return Err(Diagnostic::error(
                        e.span,
                        "cannot convert value of type 'String' to specified type 'Character'",
                    )
                    .with_note("a Character literal holds exactly one character"));
                }
                Type::Character
            }
            ExprKind::Str(parts) => {
                for p in parts {
                    if let InterpPart::Expr(x) = p {
                        self.value(x, None)?;
                    }
                }
                Type::String
            }
            // A mutating method's own `self`, shadowed by a local copy.
            ExprKind::Name(n) if n == opening::NOTHING => {
                e.kind = ExprKind::Nil;
                expected.expect("an 'any P' is expected")
            }
            ExprKind::Name(n) if n == inout_capture::REAL_SELF => {
                e.kind = ExprKind::SelfRef;
                self.real_self = true;
                return self.expr(e, expected);
            }
            ExprKind::Name(n) if let Err(d) = self.check_outer(n, e.span) => return Err(d),
            ExprKind::Name(n) => match self.lookup(n.strip_prefix(concurrency::TASK_OF).unwrap_or(n)) {
                Some(Resolved::Var(info))
                    if !n.starts_with(concurrency::TASK_OF)
                        && !stdlib::is_library(e.span)
                        && self.is_async_let(info.ty) =>
                {
                    // The value of an `async let`.
                    self.note_capture(n, &info, e.span)?;
                    let span = e.span;
                    let task = Expr { kind: ExprKind::Name(info.unique), span, ty: info.ty };
                    e.kind = ExprKind::Call {
                        callee: Callee::Method(
                            Box::new(Expr::new(ExprKind::Checked(Box::new(task)), span)),
                            "__value".into(),
                            span,
                        ),
                        args: Vec::new(),
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                Some(Resolved::Var(info)) if self.locked_values.contains(&info.unique) => {
                    // What `withLock` gives its closure: the value in the mutex.
                    self.note_capture(n, &info, e.span)?;
                    let span = e.span;
                    let mutex = Expr { kind: ExprKind::Name(info.unique), span, ty: info.ty };
                    let mutex = Expr::new(ExprKind::Checked(Box::new(mutex)), span);
                    e.kind = ExprKind::Member(Box::new(mutex), "__value".into(), span);
                    return self.expr(e, expected);
                }
                Some(Resolved::Var(info)) if info.unique.starts_with("$alias:") => {
                    // A weak or unowned capture: the value in its box.
                    let bx = info.unique["$alias:".len()..].to_string();
                    let span = e.span;
                    let base = Expr::new(ExprKind::Name(bx), span);
                    e.kind = ExprKind::Member(Box::new(base), "value".into(), span);
                    return self.expr(e, expected);
                }
                Some(Resolved::Var(info)) if info.unique.starts_with("$part:") => {
                    // `k` in `{ k, v in ... }`, given one tuple.
                    let (i, tuple) = info.unique["$part:".len()..].split_once(':').unwrap();
                    let span = e.span;
                    let base = Expr::new(ExprKind::Name(tuple.to_string()), span);
                    e.kind = ExprKind::TupleField(Box::new(base), i.parse().unwrap());
                    return self.expr(e, expected);
                }
                Some(Resolved::Var(info)) => {
                    self.note_capture(n, &info, e.span)?;
                    *n = info.unique;
                    info.ty
                }
                Some(Resolved::SelfField) => {
                    // Rewrite `x` to `self.x`.
                    let name = n.clone();
                    let span = e.span;
                    let base = Expr::new(ExprKind::SelfRef, span);
                    e.kind = ExprKind::Member(Box::new(base), name, span);
                    return self.expr(e, expected);
                }
                Some(Resolved::StaticGetter(id)) => {
                    let name = n.clone();
                    return Ok(self.static_getter_call(e, id, &name));
                }
                None => {
                    if let Some(closure) = self.local_func_value(n, e.span, expected) {
                        let nonescaping = self.nonescaping_arg;
                        let t;
                        (*e, t) = closure?;
                        self.nonescaping_arg = nonescaping;
                        return self.expr(e, Some(t));
                    }
                    // `rawValue` inside an enum with raw values means `self.rawValue`.
                    if n == "rawValue"
                        && let Some((id, _)) = self.self_ctx
                        && self.struct_info(id).raw_type.is_some()
                    {
                        let span = e.span;
                        let base = Expr::new(ExprKind::SelfRef, span);
                        e.kind = ExprKind::Member(Box::new(base), n.clone(), span);
                        return self.expr(e, expected);
                    }
                    // A function used as a value.
                    let want = expected.map(|t| t.optional_inner().unwrap_or(t)).and_then(Type::func_parts);
                    let cands: Vec<&FuncSig> = self.funcs_named(n).collect();
                    let pick = match (cands.as_slice(), want) {
                        ([one], want) => {
                            // (A generic one may be meant.)
                            let other = want.is_some_and(|(ps, _)| one.param_types() != ps)
                                && self.generic_funcs.contains_key(n);
                            (!other).then_some(*one)
                        }
                        // A module's own functions hide others.
                        (_, Some((ps, r))) => {
                            let same = cands.iter().copied().filter(|s| s.param_types() == ps && s.ret == r);
                            same.min_by_key(|s| self.distance(n, s))
                        }
                        _ => None,
                    };
                    if let Some(sig) = pick {
                        if sig.owned.contains(&true) {
                            return Err(Diagnostic::error(
                                e.span,
                                format!(
                                    "functions with 'consuming' parameters of noncopyable types cannot be used as values yet ('{n}')"
                                ),
                            ));
                        }
                        let t = sig.value_type();
                        e.kind = ExprKind::FuncRef(sig.symbol.clone());
                        e.ty = t;
                        return Ok(t);
                    }
                    if n == "fallthrough" {
                        return Err(Diagnostic::error(e.span, "'fallthrough' is only allowed inside a switch"));
                    }
                    let mut d = Diagnostic::error(e.span, format!("cannot find '{n}' in scope"));
                    if self.funcs_named(n).next().is_some() {
                        d = d.with_note(format!("'{n}' is a function; call it with '{n}(...)'"));
                    } else if self.struct_ids.contains_key(n.as_str()) {
                        d = d.with_note(format!("'{n}' is a type; create a value with '{n}(...)'"));
                    } else if let Some(near) = self.similar_name(n) {
                        d = d.with_note(format!("did you mean '{near}'?")).with_fix(
                            format!("Replace with '{near}'"),
                            e.span,
                            n,
                            near,
                        );
                    }
                    return Err(d);
                }
            },
            // `self` captured weakly, or bound by `guard let self = self`.
            ExprKind::SelfRef
                if !std::mem::take(&mut self.real_self) && self.scopes[1..].iter().any(|s| s.contains_key("self")) =>
            {
                e.kind = ExprKind::Name("self".into());
                return self.expr(e, expected);
            }
            ExprKind::SelfRef => match self.self_ctx {
                Some((id, mutating)) => {
                    self.check_self_set(None, e.span)?;
                    let t = self.nominal_type(id);
                    self.capture_self(t, mutating, e.span)?;
                    t
                }
                None if self.static_ctx.is_some() => {
                    let class = Expr::new(ExprKind::Name("Self".into()), e.span);
                    e.kind = ExprKind::Member(Box::new(class), "self".into(), e.span);
                    return self.expr(e, expected);
                }
                None => {
                    self.check_outer("self", e.span)?;
                    return Err(Diagnostic::error(
                        e.span,
                        "cannot find 'self' in scope; 'self' is only available in methods",
                    ));
                }
            },
            ExprKind::Member(base, name, at) if let Some(class) = self.static_super(base, name, *at)? => {
                base.kind = ExprKind::Name(class);
                return self.expr(e, expected);
            }
            ExprKind::Member(base, ..) if let Some(t) = self.magnitude_named(base) => {
                // `T.Magnitude.max`
                base.kind = ExprKind::Name(t.to_string());
                return self.expr(e, expected);
            }
            ExprKind::Member(base, field, fspan)
                if matches!(&base.kind, ExprKind::Name(n) if n == "super") && self.lookup("super").is_none() =>
            {
                let (id, pid) = self.super_ctx(base.span)?;
                self.check_self_set(Some(("property access", field)), *fspan)?;
                if let Some(real) = self.member_name(pid, false, field, None, fspan.start) {
                    *field = real;
                }
                let getter = (pid, member_key(FuncKind::Getter, field), vec![]);
                if self.struct_info(pid).field(field).is_some() && !self.methods.contains_key(&getter) {
                    // An inherited stored property is the same as `self.x`.
                    base.kind = ExprKind::SelfRef;
                    base.ty = Type::Class(id);
                    return self.expr(e, expected);
                }
                let Some(sig) = self.methods.get(&getter).cloned() else {
                    let sname = &self.struct_info(pid).name;
                    return Err(Diagnostic::error(*fspan, format!("value of type '{sname}' has no member '{field}'")));
                };
                let ExprKind::Member(mut base, name, nspan) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                    unreachable!()
                };
                base.kind = ExprKind::SelfRef;
                self.expr(&mut base, None)?;
                self.check_super_member(&name, sig.decl, nspan)?;
                e.kind = ExprKind::Call {
                    callee: Callee::Method(base, name, nspan),
                    args: vec![],
                    target: CallTarget::Super(sig.symbol.clone()),
                };
                e.ty = sig.ret;
                return Ok(sig.ret);
            }
            ExprKind::Member(base, field, fspan) => {
                // `Int.max`, `Double.pi`, ...
                if let ExprKind::Name(tn) = &base.kind
                    && self.lookup(tn).is_none()
                    && let Some(nt) = match self.param(tn) {
                        Some(t) => Some(t).filter(|t| t.is_numeric()),
                        None if tn == "Self" => self.own_number(),
                        None => Type::numeric_by_name(tn),
                    }
                    && !self.extension_static(nt, field, *fspan)
                {
                    let (field, fspan) = (field.clone(), *fspan);
                    let kind = match (field.as_str(), nt.int_range()) {
                        ("zero", Some(_)) => ExprKind::Int(0),
                        ("zero", None) => ExprKind::Float(0.0),
                        ("max", Some((_, hi))) => ExprKind::Int(hi),
                        ("min", Some((lo, _))) => ExprKind::Int(lo),
                        ("bitWidth", Some(_)) => ExprKind::Int(nt.int_info().unwrap().0 as i128),
                        ("pi", None) if nt == Type::Double => ExprKind::Float(std::f64::consts::PI),
                        // Swift rounds `.pi` toward zero.
                        ("pi", None) => ExprKind::Float(f32::from_bits(0x4049_0FDA) as f64),
                        ("infinity", None) => ExprKind::Float(f64::INFINITY),
                        ("greatestFiniteMagnitude", None) if nt == Type::Double => ExprKind::Float(f64::MAX),
                        ("greatestFiniteMagnitude", None) => ExprKind::Float(f32::MAX as f64),
                        ("nan" | "signalingNaN", None) => ExprKind::Float(f64::NAN),
                        ("ulpOfOne", None) if nt == Type::Double => ExprKind::Float(f64::EPSILON),
                        ("ulpOfOne", None) => ExprKind::Float(f32::EPSILON as f64),
                        ("leastNormalMagnitude", None) if nt == Type::Double => ExprKind::Float(f64::MIN_POSITIVE),
                        ("leastNormalMagnitude", None) => ExprKind::Float(f32::MIN_POSITIVE as f64),
                        ("leastNonzeroMagnitude", None) if nt == Type::Double => ExprKind::Float(5e-324),
                        ("leastNonzeroMagnitude", None) => ExprKind::Float(f32::from_bits(1) as f64),
                        _ => {
                            return Err(Diagnostic::error(fspan, format!("type '{nt}' has no member '{field}'")));
                        }
                    };
                    e.kind = kind;
                    e.ty = if field == "bitWidth" { Type::Int } else { nt };
                    return Ok(e.ty);
                }
                // `Type.staticMember` or `EnumType.case`
                if let Some(id) = self.type_name_expr(base) {
                    let (mut field, fspan) = (field.clone(), *fspan);
                    if let Some(real) = self.member_name(id, true, &field, None, fspan.start) {
                        field = real;
                    }
                    if let Some(v) = self.static_var(id, &field) {
                        e.kind = ExprKind::Name(v.unique.clone());
                        e.ty = v.ty;
                        return Ok(v.ty);
                    }
                    if self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, &field), vec![])) {
                        return Ok(self.static_getter_call(e, id, &field));
                    }
                    return self.enum_case_ref(e, id, &field, fspan);
                }
                // `s.utf8` and `s.unicodeScalars` are checked again as calls,
                // from the unchecked base.
                let unchecked = matches!(
                    field.as_str(),
                    "utf8"
                        | "unicodeScalars"
                        | "span"
                        | "mutableSpan"
                        | "bytes"
                        | "mutableBytes"
                        | "startIndex"
                        | "endIndex"
                        | "capitalized"
                        | "lazy"
                )
                .then(|| (**base).clone());
                let outer = self.unset.clone();
                if outer.is_some() && matches!(base.kind, ExprKind::SelfRef) {
                    self.check_self_set(Some(("property access", field)), *fspan)?;
                    self.unset = None;
                }
                let again = self.implicit.any.then(|| (**base).clone());
                let pointer = (field == "pointee").then(|| (**base).clone());
                let bt = self.expr(base, None);
                self.unset = outer;
                let bt = bt?;
                if let Some(pointer) = pointer
                    && self.is_owned_slots(bt)
                {
                    *e = slots::owned_place(pointer, Expr::new(ExprKind::Int(0), e.span), e.span);
                    return self.expr(e, expected);
                }
                if field == "lazy"
                    && self.generic_funcs.contains_key("__tsLazy")
                    && (builtin_element(bt).is_some()
                        || matches!(bt, Type::Struct(id) | Type::Class(id) | Type::Enum(id)
                            if self.sequence_iterator(id).is_some()
                                && !self.methods.contains_key(&(id, member_key(FuncKind::Getter, "lazy"), vec![]))
                                && !self.struct_info(id).fields.iter().any(|f| f.name == "lazy")))
                    && let Some(base) = unchecked
                {
                    let args = vec![Arg { label: None, value: base }];
                    let callee = Callee::Name("__tsLazy".into(), *fspan);
                    e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                    return self.expr(e, expected);
                }
                if let Some(base_again) = again
                    && self.unwrap_implicit(base).is_some()
                {
                    let span = base_again.span;
                    **base = Expr::new(ExprKind::ForceUnwrap(Box::new(base_again)), span);
                    return self.expr(e, expected);
                }
                if self.is_text_member(bt, field) {
                    self.substring_text(base)?;
                    let span = base.span;
                    let text = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                    **base = Expr::new(ExprKind::Checked(Box::new(text)), span);
                    base.ty = Type::String;
                    let t = self.expr(e, expected);
                    strip_checked(e);
                    return t;
                }
                if let Some(sig) = self.extension_getter(bt, field, *fspan)? {
                    let ExprKind::Member(base, _, nspan) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Method(base, sig.name.clone(), nspan),
                        args: vec![],
                        target: CallTarget::Method { symbol: sig.symbol.clone(), mutating: false },
                    };
                    e.ty = sig.ret;
                    return Ok(sig.ret);
                }
                if let Some(f) = self.library_getter(bt, field) {
                    let ExprKind::Member(base, _, nspan) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    let mut checked = Expr::new(ExprKind::Checked(base), nspan);
                    checked.ty = bt;
                    e.kind = library_members::library_call(f, vec![Arg { label: None, value: checked }], nspan);
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                // `x.description`: `String(x)`, or `String(describing: x)`. (`Int` and `Double` have
                // library functions.)
                if field == "description"
                    && !matches!(bt, Type::Int | Type::Double)
                    && (bt.is_numeric()
                        || matches!(bt, Type::Bool | Type::String | Type::Character | Type::Array(_) | Type::Dict(_)))
                {
                    let ExprKind::Member(base, _, nspan) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    if bt == Type::String {
                        *e = *base;
                        return Ok(bt);
                    }
                    let mut checked = Expr::new(ExprKind::Checked(base), nspan);
                    checked.ty = bt;
                    let label = matches!(bt, Type::Array(_) | Type::Dict(_)).then(|| "describing".to_string());
                    e.kind = ExprKind::Call {
                        callee: Callee::Name("String".into(), nspan),
                        args: vec![Arg { label, value: checked }],
                        target: CallTarget::Unresolved,
                    };
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                if field == "unicodeScalars"
                    && matches!(bt, Type::String | Type::Character)
                    && let Some(base) = unchecked.clone()
                {
                    // The scalars, as an array (Swift's view, copied).
                    let span = e.span;
                    let text = if bt == Type::Character {
                        Expr::new(
                            ExprKind::Call {
                                callee: Callee::Name("String".into(), span),
                                args: vec![Arg { label: None, value: base }],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        )
                    } else {
                        base
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Name("__tsUnicodeScalars".into(), span),
                        args: vec![Arg { label: None, value: text }],
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                if bt.array_elem().is_some()
                    && field == "span"
                    && let Some(base) = unchecked.clone()
                {
                    // A view of the elements (the array, shared).
                    let span = e.span;
                    e.kind = ExprKind::Call {
                        callee: Callee::Name("__tsSpan".into(), span),
                        args: vec![Arg { label: None, value: base }],
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                let inline = matches!(bt, Type::Struct(id) if self.struct_info(id).name.starts_with("InlineArray<"));
                if field == "mutableSpan" && (bt.array_elem().is_some() || inline) {
                    if self.shared_storage(base) && self.declared_span != Some(e.span) {
                        return Err(Diagnostic::error(
                            *fspan,
                            "a 'MutableSpan' of an object's property must be the initial value of a variable",
                        )
                        .with_note("declare one, as in 'var span = object.array.mutableSpan'"));
                    }
                    let span = e.span;
                    let Some(mut place) = unchecked.clone() else {
                        return Err(Diagnostic::error(*fspan, "cannot use mutating getter on immutable value"));
                    };
                    if inline {
                        place = Expr::new(ExprKind::Member(Box::new(place), "__items".into(), span), span);
                    }
                    e.kind = ExprKind::Call {
                        callee: Callee::Name(spans::MUTABLE_SPAN.into(), span),
                        args: vec![Arg { label: None, value: Expr::new(ExprKind::InOut(Box::new(place)), span) }],
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                if matches!(field.as_str(), "bytes" | "mutableBytes")
                    && let Some(elem) = self.span_element(bt)
                    && let Some(base) = unchecked.clone()
                {
                    let (field, fspan) = (field.clone(), *fspan);
                    self.span_bytes(e, base, elem, &field, fspan)?;
                    return self.expr(e, expected);
                }
                if let Some((pt, _)) = bt.pointer_info() {
                    if field != "pointee" || pt == Type::Void {
                        return Err(Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'")));
                    }
                    e.ty = pt;
                    return Ok(pt);
                }
                if let Some(elems) = bt.tuple_elems() {
                    let Some(i) = elems.iter().position(|(l, _)| l.as_deref() == Some(field.as_str())) else {
                        return Err(Diagnostic::error(
                            *fspan,
                            format!("value of tuple type '{bt}' has no member '{field}'"),
                        ));
                    };
                    let ExprKind::Member(base, ..) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    e.kind = ExprKind::TupleField(base, i);
                    e.ty = elems[i].1;
                    return Ok(e.ty);
                }
                if let Some((k, v)) = bt.dict_types() {
                    e.ty = match field.as_str() {
                        "count" => Type::Int,
                        "isEmpty" => Type::Bool,
                        "keys" => Type::array(k),
                        "values" => Type::array(v),
                        _ => {
                            return Err(Diagnostic::error(
                                *fspan,
                                format!("value of type '{bt}' has no member '{field}'"),
                            ));
                        }
                    };
                    return Ok(e.ty);
                }
                if let Some(elem) = bt.array_elem() {
                    e.ty = match field.as_str() {
                        "count" | "__capacity" => Type::Int,
                        "isEmpty" => Type::Bool,
                        "first" | "last" => Type::optional(elem),
                        _ => {
                            let mut d =
                                Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'"));
                            if ARRAY_METHODS.contains(&field.as_str()) {
                                d = d.with_note(format!("'{field}' is a method; call it with '{field}(...)'"));
                            }
                            return Err(d);
                        }
                    };
                    return Ok(e.ty);
                }
                if bt == Type::Character {
                    e.ty = match field.as_str() {
                        "isLetter" | "isNumber" | "isWhitespace" | "isUppercase" | "isLowercase" | "isPunctuation"
                        | "isASCII" | "isNewline" => Type::Bool,
                        "asciiValue" => Type::optional(Type::UInt8),
                        "wholeNumberValue" => Type::optional(Type::Int),
                        _ => {
                            return Err(Diagnostic::error(
                                *fspan,
                                format!("value of type 'Character' has no member '{field}'"),
                            ));
                        }
                    };
                    return Ok(e.ty);
                }
                if bt == Type::String
                    && field == "utf8"
                    && let Some(base) = unchecked
                {
                    // The bytes, as an array (Swift's view, copied).
                    let span = e.span;
                    e.kind = ExprKind::Call {
                        callee: Callee::Name("__tsUTF8".into(), span),
                        args: vec![Arg { label: None, value: base }],
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                if bt == Type::String
                    && (matches!(field.as_str(), "startIndex" | "endIndex")
                        || (field == "capitalized" && self.foundation))
                    && let Some(base) = unchecked
                {
                    let span = e.span;
                    let f = match field.as_str() {
                        "startIndex" => "__tsStrStartIndex",
                        "endIndex" => "__tsStrEndIndex",
                        _ => "__tsStrCapitalized",
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Name(f.into(), span),
                        args: vec![Arg { label: None, value: base }],
                        target: CallTarget::Unresolved,
                    };
                    return self.expr(e, expected);
                }
                if bt == Type::String {
                    e.ty = match field.as_str() {
                        "count" => Type::Int,
                        "isEmpty" => Type::Bool,
                        "first" | "last" => Type::optional(Type::Character),
                        _ => {
                            return Err(Diagnostic::error(
                                *fspan,
                                format!("value of type 'String' has no member '{field}'"),
                            ));
                        }
                    };
                    return Ok(e.ty);
                }
                if matches!(bt, Type::Existential(_)) {
                    let (field, at) = (field.clone(), *fspan);
                    self.note_member(bt, &field, None, at);
                    let Some((slot, r)) = self.existential_member(bt, &field)? else {
                        let Some(sig) = self.opened_member(bt, &field, None, (&[], None), at)? else {
                            return Err(self.no_existential_member(bt, &field, FuncKind::Getter, at));
                        };
                        let value = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, at));
                        *e = self.opened_call(&sig, value, vec![], e.span)?;
                        return Ok(e.ty);
                    };
                    let ExprKind::Member(base, name, nspan) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Method(base, name, nspan),
                        args: vec![],
                        target: CallTarget::Witness(slot),
                    };
                    e.ty = r.ret;
                    return Ok(r.ret);
                }
                if bt.optional_inner().is_some() {
                    return Err(Diagnostic::error(
                        *fspan,
                        format!("value of optional type '{bt}' must be unwrapped to refer to member '{field}'"),
                    )
                    .with_note("use '?.' to access the member only when the value is not nil"));
                }
                if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = bt
                    && let Some(real) = self.member_name(id, false, field, None, fspan.start)
                {
                    *field = real;
                }
                if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = bt
                    && !self.is_direct(id, base, field)
                    && let Some(sig) = self.methods.get(&(id, member_key(FuncKind::Getter, field), vec![])).cloned()
                {
                    // A computed property: call its getter.
                    let ExprKind::Member(base, name, nspan) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Method(base, name, nspan),
                        args: vec![],
                        target: CallTarget::Method { symbol: sig.symbol.clone(), mutating: false },
                    };
                    e.ty = sig.ret;
                    return Ok(sig.ret);
                }
                if let Type::Enum(id) = bt {
                    let info = self.struct_info(id);
                    if field == "rawValue"
                        && let Some(rt) = info.raw_type
                    {
                        let ExprKind::Member(base, ..) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                            unreachable!()
                        };
                        e.kind = ExprKind::RawValue(base);
                        e.ty = rt;
                        return Ok(rt);
                    }
                    return Err(Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'")));
                }
                // `x.leadingZeroBitCount`, ...: library functions of the
                // bits (as a `UInt64`) and the width.
                if let Some((bits, _)) = bt.int_info()
                    && let Some(f) = match field.as_str() {
                        "leadingZeroBitCount" => Some("__tsLeadingZeroBits"),
                        "trailingZeroBitCount" => Some("__tsTrailingZeroBits"),
                        "nonzeroBitCount" => Some("__tsNonzeroBits"),
                        "bitWidth" => Some("__tsBitWidth"),
                        _ => None,
                    }
                {
                    let ExprKind::Member(base, _, nspan) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    let mut checked = Expr::new(ExprKind::Checked(base), nspan);
                    checked.ty = bt;
                    let widened = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name("UInt64".into(), nspan),
                            args: vec![Arg { label: Some("truncatingIfNeeded".into()), value: checked }],
                            target: CallTarget::Unresolved,
                        },
                        nspan,
                    );
                    e.kind = ExprKind::Call {
                        callee: Callee::Name(f.into(), nspan),
                        args: vec![
                            Arg { label: None, value: widened },
                            Arg { label: None, value: Expr::new(ExprKind::Int(bits as _), nspan) },
                        ],
                        target: CallTarget::Unresolved,
                    };
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                // Number properties from the library (`x.isNaN`).
                let library = match (bt, field.as_str()) {
                    (Type::Double, "isNaN") => Some("__tsIsNaN"),
                    (Type::Double, "isInfinite") => Some("__tsIsInfinite"),
                    (Type::Double, "isFinite") => Some("__tsIsFinite"),
                    (Type::Double, "isZero") => Some("__tsIsZero"),
                    (Type::Double, "magnitude") => Some("__tsMagnitude"),
                    (Type::Double, "sign") => Some("__tsSign"),
                    (Type::Double, "bitPattern") => Some("__tsDoubleBitPattern"),
                    (Type::Double, "description") => Some("__tsDoubleDescription"),
                    (Type::Int, "description") => Some("__tsIntDescription"),
                    _ => None,
                };
                if let Some(f) = library
                    && let Some(sig) = self.funcs.get(&(f.to_string(), vec![None], vec![bt])).cloned()
                {
                    let ExprKind::Member(base, _, nspan) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    e.kind = ExprKind::Call {
                        callee: Callee::Name(f.into(), nspan),
                        args: vec![Arg { label: None, value: *base }],
                        target: CallTarget::Func(sig.symbol.clone()),
                    };
                    e.ty = sig.ret;
                    return Ok(sig.ret);
                }
                let (Type::Struct(id) | Type::Class(id)) = bt else {
                    return Err(Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'")));
                };
                if self.is_regex_match(id, field) {
                    // `match.year`: of its output.
                    let ExprKind::Member(base, name, at) = std::mem::replace(&mut e.kind, ExprKind::SelfRef) else {
                        unreachable!()
                    };
                    let mut checked = Expr::new(ExprKind::Checked(base), at);
                    checked.ty = bt;
                    let output = Expr::new(ExprKind::Member(Box::new(checked), "output".into(), at), at);
                    e.kind = ExprKind::Member(Box::new(output), name, at);
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                match self.struct_info(id).field(field) {
                    Some((_, f)) if f.weak_any.is_some() && self.whole_target != Some(e.span) => {
                        let t = f.ty;
                        return self.read_weak(e, t);
                    }
                    Some((_, f)) => f.ty,
                    None => {
                        let mut d = Diagnostic::error(*fspan, format!("value of type '{bt}' has no member '{field}'"));
                        if self.methods.keys().any(|(sid, n, _)| *sid == id && n == field) {
                            d = d.with_note(format!("'{field}' is a method; call it with '{field}(...)'"));
                        }
                        return Err(d);
                    }
                }
            }
            ExprKind::ImplicitMember(name, nspan) => {
                let (name, nspan) = (name.clone(), *nspan);
                // `.none` where an optional is expected is `nil`.
                if name == "none"
                    && let Some(want) = expected.filter(|t| t.optional_inner().is_some())
                {
                    e.kind = ExprKind::Nil;
                    e.ty = want;
                    return Ok(want);
                }
                let expected = expected.map(Type::without_optionals);
                // `.max` where a number is expected.
                if let Some(t) = expected.filter(|t| t.is_numeric()) {
                    let base = Expr::new(ExprKind::Name(t.to_string()), nspan);
                    e.kind = ExprKind::Member(Box::new(base), name, nspan);
                    return self.expr(e, expected);
                }
                if let Some(base) = self.implicit_static_base(expected, &name, nspan) {
                    e.kind = ExprKind::Member(Box::new(base), name, nspan);
                    return self.expr(e, expected);
                }
                let Some(Type::Enum(id)) = expected else {
                    return Err(Diagnostic::error(
                        nspan,
                        format!("cannot infer contextual base in reference to member '{name}'"),
                    ));
                };
                return self.enum_case_ref(e, id, &name, nspan);
            }
            ExprKind::EnumLit(id, _) => Type::Enum(*id),
            ExprKind::RawValue(_)
            | ExprKind::InjectOptional(_)
            | ExprKind::Upcast(_)
            | ExprKind::Erase(_)
            | ExprKind::FuncRef(_) => e.ty,
            ExprKind::Access(..) => unreachable!("set after type checking"),
            ExprKind::Checked(inner) => inner.ty,
            ExprKind::Closure(_) => return self.closure(e, expected),
            // `let shape: some Shape = Square()` (see the parser).
            ExprKind::Cast { value, ty: ty @ TypeRef { kind: TypeRefKind::Opaque(..), .. }, .. } => {
                let t = self.expr(value, None)?;
                self.check_opaque("some", ty, t, value.span)?;
                *e = std::mem::replace(&mut **value, Expr::new(ExprKind::Nil, e.span));
                return Ok(t);
            }
            ExprKind::Cast { value, kind, ty, target } => {
                if *kind == CastKind::As {
                    self.bind_unbound(ty, value)?;
                }
                let t = self.resolve_value_type(ty)?;
                let kind = *kind;
                if kind == CastKind::As {
                    if matches!(t, Type::Class(_)) && self.has_ns_errors() {
                        let from = self.expr(&mut value.clone(), None)?;
                        if self.becomes_ns_error(from, t) {
                            let value = std::mem::replace(&mut **value, Expr::new(ExprKind::Nil, e.span));
                            *e = casts::ns_error(value, e.span);
                            return self.expr(e, expected);
                        }
                    }
                    if let Some(made) = self.ns_string_cast(value, t, e.span)? {
                        *e = made;
                        return self.expr(e, expected);
                    }
                    // `x as T` only converts: literals, upcasts, optional wrapping.
                    self.expr(value, Some(t))?;
                    let vt = value.ty;
                    if self.convert(value, t).is_err() {
                        let mut d = Diagnostic::error(
                            e.span,
                            format!("cannot convert value of type '{vt}' to type '{t}' in coercion"),
                        );
                        if let (Type::Class(a), Type::Class(b)) = (vt.optional_inner().unwrap_or(vt), t)
                            && self.is_subclass(b, a)
                        {
                            d = d.with_note("use 'as!' to force a downcast, or 'as?' to try one");
                        }
                        return Err(d);
                    }
                    let ExprKind::Cast { value, .. } = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    *e = *value;
                    return Ok(e.ty);
                }
                let vt = self.expr(value, None)?;
                if let Some(made) = self.other_cast(value, (kind, ty, e.span), vt, t) {
                    *e = made;
                    return self.expr(e, expected);
                }
                if self.param("__X").is_none()
                    && let Some(made) = self.class_type_cast(value, vt, t, kind, e.span)?
                {
                    *e = made;
                    return self.expr(e, expected);
                }
                let from_any = vt.existential_protos().is_some_and(|ps| ps.is_empty());
                // (See any_patterns.rs.)
                let of_pattern = matches!(&value.kind, ExprKind::Name(n) if n.starts_with("$c_"));
                // (See `cast_elements` and `as_any`.)
                let of_element = matches!(&value.kind, ExprKind::Paren(_));
                if matches!(vt, Type::Existential(_))
                    && (self.param("__X").is_none() || of_element)
                    && (t.existential_protos().is_some()
                        || from_any
                            && (kind != CastKind::AsForced
                                || t.is_collection()
                                || of_pattern
                                || self.says_as_any && !stdlib::is_library(e.span)
                                || t.is_numeric() && self.has_json_numbers())
                            && t.optional_inner().is_none())
                {
                    if !matches!(t, Type::Existential(_)) {
                        self.check_related(vt, t, e.span)?;
                    }
                    return self.cast_between(e, vt, t, kind);
                }
                if matches!(vt, Type::Existential(_)) {
                    self.check_cast(vt, t, e.span)?;
                    *target = t;
                    e.ty = match kind {
                        CastKind::Is => Type::Bool,
                        CastKind::AsOptional => Type::optional(t),
                        _ => t,
                    };
                    return Ok(e.ty);
                }
                let (Type::Class(from), Type::Class(_)) = (vt.optional_inner().unwrap_or(vt), t) else {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("cannot cast from '{vt}' to '{t}': only class types can be cast for now"),
                    ));
                };
                let Type::Class(to) = t else { unreachable!() };
                if !self.is_subclass(from, to) && !self.is_subclass(to, from) {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("cast from '{vt}' to unrelated type '{t}' always fails"),
                    ));
                }
                *target = t;
                match kind {
                    CastKind::Is => Type::Bool,
                    CastKind::AsOptional => Type::optional(t),
                    _ => t,
                }
            }
            ExprKind::Nil => match expected {
                Some(t) if t.optional_inner().is_some() => t,
                _ => Type::Nil,
            },
            ExprKind::ForceUnwrap(inner) => {
                let t = self.expr(inner, expected.map(Type::optional))?;
                match t.optional_inner() {
                    Some(i) => i,
                    None => {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("cannot force unwrap value of non-optional type '{t}'"),
                        ));
                    }
                }
            }
            ExprKind::BindOptional(inner) => {
                if self.opt_depth == 0 {
                    return Err(Diagnostic::error(
                        e.span,
                        "'?' must be followed by a call, member lookup, or subscript",
                    ));
                }
                let t = self.expr(inner, None)?;
                match t.optional_inner() {
                    Some(i) => i,
                    None => {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("cannot use optional chaining on non-optional value of type '{t}'"),
                        ));
                    }
                }
            }
            ExprKind::OptionalEval(inner) => {
                self.opt_depth += 1;
                let r = self.expr(inner, None);
                self.opt_depth -= 1;
                let t = r?;
                match t {
                    Type::Void => Type::Void,
                    t if t.optional_inner().is_some() => t,
                    t => Type::optional(t),
                }
            }
            ExprKind::Coalesce(l, r) => {
                self.operator_try(l, r)?;
                let lt = self.value(l, expected.map(Type::optional))?;
                let Some(inner) = lt.optional_inner() else {
                    return Err(Diagnostic::error(
                        l.span,
                        format!("left side of nil coalescing operator '??' has non-optional type '{lt}'"),
                    ));
                };
                let rt = self.expr(r, Some(inner))?;
                if rt == lt {
                    lt
                } else {
                    self.convert(r, inner)?;
                    inner
                }
            }
            ExprKind::Ternary(c, a, b) => {
                self.cond(c)?;
                // A placeholder (`T?` while inferring `T`) says nothing.
                let expected = expected.filter(|t| !has_unknown(*t));
                // A literal or an implicit member (`big ? 1 : size`) is what the
                // other one is, unless both fit what is wanted.
                let (at, bt) = if takes_type(a) && (!takes_type(b) || is_empty_literal(a) && !is_empty_literal(b)) {
                    let bt = self.expr(b, expected)?;
                    let fits = expected.filter(|w| bt == Type::Nil || self.convertible(bt, *w));
                    (self.expr(a, fits.or(Some(bt)))?, bt)
                } else {
                    let at = self.expr(a, expected)?;
                    let fits = expected.filter(|w| !takes_type(b) || self.convertible(at, *w));
                    let bt = self.expr(b, fits.or(Some(at)))?;
                    // `big ? 1 : 2.5`
                    let whole = at == Type::Int && bt.is_float() && is_literal_expr(a);
                    (if whole { self.expr(a, Some(bt))? } else { at }, bt)
                };
                let want = expected.filter(|w| self.convertible(at, *w) && self.convertible(bt, *w));
                let t = match want {
                    Some(w) => w,
                    None if at == bt => at,
                    None if bt == Type::Nil && at != Type::Nil => {
                        at.optional_inner().map_or(Type::optional(at), |_| at)
                    }
                    None if at == Type::Nil && bt != Type::Nil => {
                        bt.optional_inner().map_or(Type::optional(bt), |_| bt)
                    }
                    None if self.convertible(bt, at) => at,
                    None if self.convertible(at, bt) => bt,
                    None => {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("result values in '? :' expression have mismatching types '{at}' and '{bt}'"),
                        ));
                    }
                };
                self.convert(a, t)?;
                self.convert(b, t)?;
                t
            }
            ExprKind::Tuple(elems) => {
                // Look through optionals: `(1, 2)` for a `(q: Int, r: Int)?`.
                let mut want = expected;
                while let Some(inner) = want.and_then(|t| t.optional_inner()) {
                    want = Some(inner);
                }
                let hints = want.and_then(|t| t.tuple_elems()).filter(|h| h.len() == elems.len());
                let mut types = Vec::new();
                for (i, (label, x)) in elems.iter_mut().enumerate() {
                    let hint = hints.as_ref().map(|h| h[i].1);
                    let mut t = self.value(x, hint)?;
                    if let Some(h) = hint
                        && self.convertible(t, h)
                    {
                        self.convert(x, h)?;
                        t = h;
                    }
                    if t == Type::Nil {
                        return Err(Diagnostic::error(x.span, format!("tuple element cannot have type '{t}'")));
                    }
                    let label = label.clone().or_else(|| hints.as_ref().and_then(|h| h[i].0.clone()));
                    types.push((label, t));
                }
                Type::tuple(types)
            }
            ExprKind::TupleField(base, i) => {
                let before = base.clone();
                let bt = self.unwrapped(base, None)?;
                if self.member_owner(bt).is_some_and(|id| self.is_regex_match(id, "0")) {
                    let at = base.span;
                    let output = Expr::new(ExprKind::Member(before, "output".into(), at), at);
                    // (`match.0` of one without groups is the output.)
                    let alone = *i == 0 && !bt.to_string().starts_with("Regex<(");
                    e.kind = if alone { output.kind } else { ExprKind::TupleField(Box::new(output), *i) };
                    return self.expr(e, expected);
                }
                let Some(elems) = bt.tuple_elems() else {
                    return Err(Diagnostic::error(e.span, format!("value of type '{bt}' has no member '{i}'")));
                };
                match elems.get(*i) {
                    Some((_, t)) => *t,
                    None => {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("value of tuple type '{bt}' has no member '{i}'"),
                        ));
                    }
                }
            }
            ExprKind::Paren(inner) => self.expr(inner, expected)?,
            ExprKind::Unary(op, inner) => {
                let op = *op;
                let t = self.unwrapped(inner, expected)?;
                let ok = match op {
                    UnOp::Neg => t.is_float() || t.int_info().is_some_and(|(_, signed)| signed),
                    UnOp::Not => t == Type::Bool,
                    UnOp::BitNot => t.is_integer(),
                };
                match ok {
                    true => t,
                    false => {
                        let sym = match op {
                            UnOp::Neg => "-",
                            UnOp::Not => "!",
                            UnOp::BitNot => "~",
                        };
                        return Err(Diagnostic::error(
                            e.span,
                            format!("unary operator '{sym}' cannot be applied to an operand of type '{t}'"),
                        ));
                    }
                }
            }
            ExprKind::Binary(op, l, r) => {
                let op = *op;
                if matches!(op, BinOp::And | BinOp::Or) {
                    self.operator_try(l, r)?;
                }
                if is_shift(op) {
                    // `x << n`: `n` may be any integer type; the result has the type of `x`.
                    let lt = self.unwrapped(l, expected.filter(|t| t.is_integer()))?;
                    let rt = self.unwrapped(r, None)?;
                    if !lt.is_integer() || !rt.is_integer() {
                        return Err(Diagnostic::error(
                            e.span,
                            format!(
                                "binary operator '{}' cannot be applied to operands of type '{lt}' and '{rt}'",
                                op.symbol()
                            ),
                        ));
                    }
                    e.ty = lt;
                    return Ok(lt);
                }
                let hint = match op {
                    BinOp::And | BinOp::Or => Some(Type::Bool),
                    BinOp::Eq
                    | BinOp::Ne
                    | BinOp::Lt
                    | BinOp::Le
                    | BinOp::Gt
                    | BinOp::Ge
                    | BinOp::Identical
                    | BinOp::NotIdentical => None,
                    // An optional context still wants a plain value from arithmetic.
                    _ => expected.map(|t| t.optional_inner().unwrap_or(t)),
                };
                if matches!(op, BinOp::Add | BinOp::Sub) {
                    self.clock_operand(l, r, hint);
                }
                // An implicit member (`.north`) or a literal takes its type from the other side.
                let (mut lt, mut rt) = if self.wants_context(l)
                    || !self.wants_context(r)
                        && ((gives_number(l) && !gives_number(r))
                            || (is_str_lit(l) && !is_str_lit(r))
                            || (is_bool_lit(l) && !is_bool_lit(r))
                            || (is_collection_lit(l) && !is_collection_lit(r)))
                {
                    let rt = self.operand_of(op, r, hint)?;
                    // `opt == 2`, `s.first == "a"`: the literal takes the
                    // optional's wrapped type, then becomes optional below.
                    let rbase = if gives_number(l) || is_str_lit(l) || is_bool_lit(l) {
                        rt.optional_inner().unwrap_or(rt)
                    } else {
                        rt
                    };
                    let plain = self.plain_operand(op, l, rbase, |t| (t, rbase));
                    let lhint = if plain.is_some() {
                        plain
                    } else if self.wants_context(l)
                        || rbase.is_numeric()
                        || is_collection_lit(l)
                        || ((rbase == Type::Character || self.is_scalar_type(rbase)) && is_str_lit(l))
                        || (op != BinOp::Add || !self.is_substring(rbase)) && self.literal_label(l, rbase).is_some()
                    {
                        Some(rt)
                    } else {
                        hint
                    };
                    (self.operand_of(op, l, lhint)?, rt)
                } else {
                    let lt = self.operand_of(op, l, hint)?;
                    let lbase = if gives_number(r) || is_str_lit(r) || is_bool_lit(r) {
                        lt.optional_inner().unwrap_or(lt)
                    } else {
                        lt
                    };
                    let plain = self.plain_operand(op, r, lbase, |t| (lbase, t));
                    let rhint = if plain.is_some() {
                        plain
                    } else if self.wants_context(r)
                        || (gives_number(r) && lbase.is_numeric())
                        || is_collection_lit(r)
                        || ((lbase == Type::Character || self.is_scalar_type(lbase)) && is_str_lit(r))
                        || (op != BinOp::Add || !self.is_substring(lbase)) && self.literal_label(r, lbase).is_some()
                    {
                        Some(lt)
                    } else {
                        hint
                    };
                    (lt, self.operand_of(op, r, rhint)?)
                };
                // An array and another sequence make an array.
                if op == BinOp::Add && lt.array_elem().is_some() != rt.array_elem().is_some() {
                    let other = if lt.array_elem().is_some() { rt } else { lt };
                    if !self.is_slice(other) && self.conforms_to(other, "Sequence") {
                        let (mut a, mut b) = ((**l).clone(), (**r).clone());
                        (a, b) = (opening::checked(a, lt), opening::checked(b, rt));
                        collect_sequence(if other == rt { &mut b } else { &mut a });
                        e.kind = ExprKind::Binary(op, Box::new(a), Box::new(b));
                        let t = self.expr(e, expected);
                        strip_checked(e);
                        return t;
                    }
                }
                // A key path and one that says less.
                if matches!(op, BinOp::Eq | BinOp::Ne) && lt != rt {
                    if self.plain_key_path(l, rt)? {
                        lt = rt;
                    } else if self.plain_key_path(r, lt)? {
                        rt = lt;
                    }
                }
                // `T.self == Int.self`
                if matches!(op, BinOp::Eq | BinOp::Ne)
                    && !matches!((&l.kind, &r.kind), (ExprKind::Nil, _) | (_, ExprKind::Nil))
                    && self.compares_types(lt, rt)
                {
                    let (mut a, mut b) = ((**l).clone(), (**r).clone());
                    (a, b) = (opening::checked(a, lt), opening::checked(b, rt));
                    let args = [a, b].map(|value| Arg { label: None, value }).into();
                    let same = Expr::new(library_members::library_call("__tsSameType".into(), args, e.span), e.span);
                    e.kind = match op {
                        BinOp::Eq => same.kind,
                        _ => ExprKind::Unary(UnOp::Not, Box::new(same)),
                    };
                    let t = self.expr(e, None);
                    strip_checked(e);
                    return t;
                }
                if matches!(op, BinOp::Eq | BinOp::Ne)
                    && let (Some(a), Some(b)) = (self.metatype_of(lt), self.metatype_of(rt))
                {
                    e.kind = ExprKind::Bool((a == b) == (op == BinOp::Eq));
                    e.ty = Type::Bool;
                    return Ok(Type::Bool);
                }
                if let Some(made) = pointer_order(op, (l, lt), (r, rt), e.span) {
                    e.kind = made;
                    let t = self.expr(e, expected);
                    strip_checked(e);
                    return t;
                }
                // Pointer arithmetic and identity.
                if lt.pointer_info().is_some() {
                    let t = match op {
                        BinOp::Add | BinOp::Sub if rt == Type::Int => lt,
                        BinOp::Eq | BinOp::Ne if rt == lt => Type::Bool,
                        _ => {
                            return Err(Diagnostic::error(
                                e.span,
                                format!(
                                    "binary operator '{}' cannot be applied to operands of type '{lt}' and '{rt}'",
                                    op.symbol()
                                ),
                            ));
                        }
                    };
                    e.ty = t;
                    return Ok(t);
                }
                // Integer literals adapt to a floating-point type on the other side.
                if lt == Type::Int && rt.is_float() && is_literal_expr(l) {
                    lt = self.expr(l, Some(rt))?;
                } else if rt == Type::Int && lt.is_float() && is_literal_expr(r) {
                    rt = self.expr(r, Some(lt))?;
                } else if rt == Type::Int && is_literal_expr(r) && self.is_date(lt) {
                    // `date + 60`
                    rt = self.expr(r, Some(Type::Double))?;
                }
                // `(2.5, 1) > (2, 0)`
                if let Some(t) = joined_numbers(lt, rt).filter(|t| lt != rt && t.tuple_elems().is_some()) {
                    if lt != t && !relabeled(lt, t) && plain_expr(l) {
                        lt = self.expr(l, Some(t))?;
                    }
                    if rt != t && !relabeled(rt, t) && plain_expr(r) {
                        rt = self.expr(r, Some(t))?;
                    }
                    if relabeled(rt, lt) {
                        self.convert(r, lt)?;
                        rt = lt;
                    }
                }
                // `opt == nil`, `opt == value`: convert the other side to the optional type.
                if lt != rt && matches!(op, BinOp::Eq | BinOp::Ne) {
                    if lt.optional_inner().is_some() && self.convertible(rt, lt) {
                        self.convert(r, lt)?;
                        rt = lt;
                    } else if rt.optional_inner().is_some() && self.convertible(lt, rt) {
                        self.convert(l, rt)?;
                        lt = rt;
                    }
                }
                // `a === b` compares references of related classes (or optionals).
                let anys = [lt, rt].iter().any(|t| self.holds_objects(t.optional_inner().unwrap_or(*t)));
                let objects = [lt, rt].iter().all(|t| {
                    let t = t.optional_inner().unwrap_or(*t);
                    matches!(t, Type::Class(_)) || self.holds_objects(t)
                });
                if matches!(op, BinOp::Identical | BinOp::NotIdentical) && anys && objects {
                    e.ty = Type::Bool;
                    return Ok(Type::Bool);
                }
                if lt != rt && matches!(op, BinOp::Identical | BinOp::NotIdentical) {
                    if self.convertible(rt, lt) {
                        self.convert(r, lt)?;
                        rt = lt;
                    } else if self.convertible(lt, rt) {
                        self.convert(l, rt)?;
                        lt = rt;
                    }
                }
                if lt == Type::Nil && rt == Type::Nil {
                    return Err(Diagnostic::error(e.span, "'nil' requires a contextual type"));
                }
                for t in [lt, rt] {
                    if !stdlib::is_library(e.span) {
                        self.instantiate_extended(t)?;
                    }
                }
                if op == BinOp::Add && expected.is_some_and(|t| t.array_elem().is_some()) {
                    self.slices_as_arrays(l, r)?;
                    (lt, rt) = (l.ty, r.ty);
                }
                let mut mixed = if lt != rt { self.user_operator(op, lt, rt) } else { None };
                if lt != rt && mixed.is_none() {
                    self.text_operands(op, l, r, expected)?;
                    (lt, rt) = (l.ty, r.ty);
                    mixed = if lt != rt { self.user_operator(op, lt, rt) } else { None };
                }
                if lt != rt && mixed.is_none() {
                    return Err(Diagnostic::error(
                        e.span,
                        format!(
                            "binary operator '{}' cannot be applied to operands of type '{lt}' and '{rt}'",
                            op.symbol()
                        ),
                    )
                    .with_note("tinyswift never converts numbers implicitly; use Int(x) or Double(x)"));
                }
                // An operator function on a user type: `a == b` calls `T.==(a, b)`.
                let simple_eq = matches!(lt, Type::Enum(id) if self.struct_info(id).is_simple_enum())
                    && matches!(op, BinOp::Eq | BinOp::Ne);
                if !simple_eq && let Some(oc) = mixed.or_else(|| self.user_operator(op, lt, rt)) {
                    let dummy = || Expr::new(ExprKind::Nil, e.span);
                    let (mut a, mut b) = (std::mem::replace(&mut **l, dummy()), std::mem::replace(&mut **r, dummy()));
                    // `a > b` is `b < a`, but `a` comes first.
                    if oc.swap && !(self.stays(&a) && self.stays(&b)) {
                        let name = if op == BinOp::Gt { "__tsAbove" } else { "__tsAtMost" };
                        let args = [(a, lt), (b, rt)].map(|(x, t)| Arg { label: None, value: opening::checked(x, t) });
                        e.kind = ExprKind::Call {
                            callee: Callee::Name(name.into(), e.span),
                            args: args.into(),
                            target: CallTarget::Unresolved,
                        };
                        return self.expr(e, expected);
                    }
                    if oc.swap {
                        std::mem::swap(&mut a, &mut b);
                    }
                    // An inherited one takes the superclass.
                    for (x, p) in [&mut a, &mut b].into_iter().zip(&oc.params) {
                        if self.upcastable(x.ty, *p) {
                            self.convert(x, *p)?;
                        }
                    }
                    let args = vec![Arg { label: None, value: a }, Arg { label: None, value: b }];
                    let call = ExprKind::Call {
                        callee: Callee::Name(oc.name, e.span),
                        args,
                        target: CallTarget::Func(oc.symbol),
                    };
                    if oc.negate {
                        let mut inner = Expr::new(call, e.span);
                        inner.ty = oc.ret;
                        e.kind = ExprKind::Unary(UnOp::Not, Box::new(inner));
                    } else {
                        e.kind = call;
                    }
                    e.ty = oc.ret;
                    return Ok(oc.ret);
                }
                if matches!(op, BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge | BinOp::Eq | BinOp::Ne)
                    && let (Some(a), Some(b)) = (lt.tuple_elems(), rt.tuple_elems())
                    && a.len() == b.len()
                    && (2..=6).contains(&a.len())
                {
                    let less = match op {
                        BinOp::Eq | BinOp::Ne => "equal",
                        BinOp::Lt | BinOp::Le => "less",
                        _ => "greater",
                    };
                    let equal = matches!(op, BinOp::Le | BinOp::Ge | BinOp::Eq);
                    let (a, b) = {
                        let dummy = || Box::new(Expr::new(ExprKind::Nil, e.span));
                        (*std::mem::replace(l, dummy()), *std::mem::replace(r, dummy()))
                    };
                    let mut args = Vec::new();
                    for (value, ty) in [(a, lt), (b, rt)] {
                        let at = value.span;
                        let mut value = Expr::new(ExprKind::Checked(Box::new(value)), at);
                        value.ty = ty;
                        args.push(Arg { label: None, value });
                    }
                    args.push(Arg { label: None, value: Expr::new(ExprKind::Bool(equal), e.span) });
                    let callee = Callee::Name(format!("__Tuple_{less}{}", lt.tuple_elems().unwrap().len()), e.span);
                    e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                    let t = self.expr(e, None)?;
                    strip_checked(e);
                    return Ok(t);
                }
                let ok = match op {
                    BinOp::Add => lt.is_numeric() || lt == Type::String || lt.array_elem().is_some(),
                    BinOp::Sub | BinOp::Mul | BinOp::Div => lt.is_numeric(),
                    BinOp::Eq | BinOp::Ne => {
                        self.is_equatable(lt) || (lt.optional_inner().is_some() && (is_nil_lit(l) || is_nil_lit(r)))
                    }
                    BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                        lt.is_numeric() || matches!(lt, Type::String | Type::Character)
                    }
                    BinOp::And | BinOp::Or => lt == Type::Bool,
                    BinOp::Identical | BinOp::NotIdentical => {
                        let t = lt.optional_inner().unwrap_or(lt);
                        matches!(t, Type::Class(_)) || self.holds_objects(t)
                    }
                    _ => lt.is_integer(),
                };
                if !ok {
                    let mut d = Diagnostic::error(
                        e.span,
                        format!("binary operator '{}' cannot be applied to two '{lt}' operands", op.symbol()),
                    );
                    if op == BinOp::Rem && lt.is_float() {
                        d = d.with_note(
                            "'%' is unavailable for Double; use truncatingRemainder(dividingBy:) (not yet supported)",
                        );
                    }
                    if matches!(lt, Type::Class(_)) && matches!(op, BinOp::Eq | BinOp::Ne) {
                        d = d.with_note(format!(
                            "use '{}=' to test whether two references point to the same object",
                            op.symbol()
                        ));
                    } else if matches!(lt, Type::Struct(_) | Type::Enum(_)) && matches!(op, BinOp::Eq | BinOp::Ne) {
                        d = d.with_note(format!(
                            "declare the conformance, as in 'struct {lt}: Equatable', to get a synthesized '=='"
                        ));
                    }
                    return Err(d);
                }
                match op {
                    BinOp::Eq
                    | BinOp::Ne
                    | BinOp::Lt
                    | BinOp::Le
                    | BinOp::Gt
                    | BinOp::Ge
                    | BinOp::And
                    | BinOp::Or
                    | BinOp::Identical
                    | BinOp::NotIdentical => Type::Bool,
                    _ => lt,
                }
            }
            ExprKind::ArrayLit(elems) => {
                let hint = expected.map(|t| t.optional_inner().unwrap_or(t)).and_then(Type::array_elem);
                let elem = match hint {
                    Some(h) => {
                        for x in elems.iter_mut() {
                            self.expr(x, Some(h))?;
                            self.convert(x, h)?;
                        }
                        h
                    }
                    None if elems.is_empty() => {
                        return Err(Diagnostic::error(e.span, "empty collection literal requires an explicit type"));
                    }
                    None => self.unify_elements(elems, e.span)?,
                };
                Type::array(elem)
            }
            ExprKind::DictDefault(base, key, dflt) => {
                let bt = self.unwrapped(base, None)?;
                let Some((k, v)) = bt.dict_types() else {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("value of type '{bt}' has no subscript with 'default:'"),
                    ));
                };
                self.expr(key, Some(k))?;
                self.convert(key, k)?;
                self.expr(dflt, Some(v))?;
                self.convert(dflt, v)?;
                v
            }
            ExprKind::DictLit(pairs) => {
                let hint = expected.map(|t| t.optional_inner().unwrap_or(t)).and_then(Type::dict_types);
                let (k, v) = match hint {
                    Some((k, v)) => {
                        for (kx, vx) in pairs.iter_mut() {
                            self.expr(kx, Some(k))?;
                            self.convert(kx, k)?;
                            self.expr(vx, Some(v))?;
                            self.convert(vx, v)?;
                        }
                        (k, v)
                    }
                    None if pairs.is_empty() => {
                        return Err(Diagnostic::error(e.span, "empty collection literal requires an explicit type"));
                    }
                    None => {
                        let (mut keys, mut values): (Vec<Expr>, Vec<Expr>) = std::mem::take(pairs).into_iter().unzip();
                        let r = self
                            .unify_elements(&mut keys, e.span)
                            .and_then(|k| Ok((k, self.unify_elements(&mut values, e.span)?)))
                            .map_err(|d| self.in_dictionary(d, &keys));
                        *pairs = keys.into_iter().zip(values).collect();
                        r?
                    }
                };
                if !self.is_hashable(k) {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("type '{k}' does not conform to protocol 'Hashable'"),
                    ));
                }
                Type::dict(k, v)
            }
            ExprKind::Subscript(_, index)
                if matches!(&index.kind, ExprKind::Call { callee: Callee::Name(n, _), .. }
                    if n.starts_with(SLICE_INDEX)) =>
            {
                return self.slice(e);
            }
            ExprKind::Subscript(base, index) => {
                let hint = self.keys_of_index(base, index);
                let pointer = self.generic_types.contains_key(slots::OWNED).then(|| (**base).clone());
                let bt = self.unwrapped(base, hint)?;
                if let Some(pointer) = pointer
                    && self.is_owned_slots(bt)
                {
                    *e = slots::owned_place(pointer, (**index).clone(), e.span);
                    return self.expr(e, expected);
                }
                if let Some(t) = self.extension_subscript(e)? {
                    return Ok(t);
                }
                if matches!(bt, Type::Existential(_)) {
                    return self.existential_subscript(e, bt);
                }
                let ExprKind::Subscript(_, index) = &mut e.kind else { unreachable!() };
                if let Some((pt, _)) = bt.pointer_info() {
                    if pt == Type::Void {
                        return Err(Diagnostic::error(
                            e.span,
                            format!("value of type '{bt}' has no subscripts (raw pointers can only be passed to C)"),
                        ));
                    }
                    self.expr(index, Some(Type::Int))?;
                    self.convert(index, Type::Int)?;
                    e.ty = pt;
                    return Ok(pt);
                }
                if !stdlib::is_library(e.span) {
                    self.instantiate_extended(bt)?;
                }
                if let Some(id) = self.member_owner(bt)
                    && let Some(t) = self.function_subscript(e, id, expected)?
                {
                    return Ok(t);
                }
                let ExprKind::Subscript(_, index) = &mut e.kind else { unreachable!() };
                if let Some((k, v)) = bt.dict_types() {
                    self.expr(index, Some(k))?;
                    self.convert(index, k)?;
                    e.ty = Type::optional(v);
                    return Ok(e.ty);
                }
                if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = bt
                    && self.methods.keys().any(|(sid, n, _)| *sid == id && is_named(n, "get subscript"))
                {
                    return self.user_subscript(e, id);
                }
                // `s[i]` with a `String.Index` or a range of them: a library
                // function.
                let part = if bt != Type::String {
                    None
                } else if let Ok(Type::Struct(id)) = self.expr(index, None) {
                    match self.struct_info(id).name.as_str() {
                        "__StringIndex" => Some("__tsStrCharAt"),
                        "Range<__StringIndex>" => Some("__tsStrInRange"),
                        "ClosedRange<__StringIndex>" => Some("__tsStrInClosedRange"),
                        _ => None,
                    }
                } else {
                    None
                };
                if let Some(part) = part {
                    let span = e.span;
                    let ExprKind::Subscript(base, index) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    let (bspan, ispan, ity) = (base.span, index.span, index.ty);
                    let mut b = Expr::new(ExprKind::Checked(base), bspan);
                    b.ty = Type::String;
                    let mut i = Expr::new(ExprKind::Checked(index), ispan);
                    i.ty = ity;
                    e.kind = ExprKind::Call {
                        callee: Callee::Name(part.into(), span),
                        args: vec![Arg { label: None, value: b }, Arg { label: None, value: i }],
                        target: CallTarget::Unresolved,
                    };
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                let Some(elem) = bt.array_elem() else {
                    let msg = if bt == Type::String {
                        "'subscript(_:)' is unavailable: cannot subscript String with an Int".to_string()
                    } else {
                        format!("value of type '{bt}' has no subscripts")
                    };
                    return Err(Diagnostic::error(e.span, msg));
                };
                let it = self.expr(index, Some(Type::Int))?;
                if self.conforms_to(it, "RangeExpression") {
                    // A range that is a value: `a[r]`.
                    let span = e.span;
                    let ExprKind::Subscript(base, index) = std::mem::replace(&mut e.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    let args = [(*base, bt), (*index, it)];
                    let args = args.map(|(x, t)| Arg { label: None, value: opening::checked(x, t) });
                    e.kind = library_members::library_call("__tsSliceBy".into(), args.into(), span);
                    return self.expr(e, expected);
                }
                if it != Type::Int {
                    return Err(Diagnostic::error(
                        index.span,
                        format!("cannot convert value of type '{it}' to expected argument type 'Int'"),
                    ));
                }
                elem
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. } if n == opening::AS_ANY => {
                let value = args.pop().expect("a value").value;
                return self.as_any(e, value);
            }
            ExprKind::Call { .. } => return self.call(e, expected),
        };
        e.ty = ty;
        Ok(ty)
    }

    /// `a[i..<j]`, `a[i...j]`, `a[i...]`, `a[..<j]`, `a[...j]` and `a[...]`.
    /// On an array it becomes a call of the library that makes an
    /// `ArraySlice`, or an array where the two cannot be told apart (see
    /// `allow_slices`).
    fn slice(&mut self, e: &mut Expr) -> Result<Type> {
        let span = e.span;
        let ExprKind::Subscript(base, _) = &e.kind else { unreachable!() };
        let plain = if plain_expr(base) { self.expr(&mut base.clone(), None).ok() } else { None };
        if matches!(plain, Some(Type::Array(_) | Type::Dict(_) | Type::Optional(_)))
            && let Some(t) = self.extension_slice(e)?
        {
            return Ok(t);
        }
        let ExprKind::Subscript(base, index) = &mut e.kind else { unreachable!() };
        let ExprKind::Call { callee: Callee::Name(marker, _), args, .. } = &mut index.kind else { unreachable!() };
        // `s[i..<j]`, `s[i...]`, ... with `String.Index` bounds: a `Substring`.
        if plain == Some(Type::String) {
            if args.is_empty() {
                let text = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                let args = vec![Arg { label: None, value: text }];
                e.kind = library_members::library_call("__tsStrSliceAll".into(), args, span);
                return self.expr(e, None);
            }
            if args
                .iter()
                .any(|a| plain_expr(&a.value) && self.expr(&mut a.value.clone(), None).is_ok_and(|t| t.is_integer()))
            {
                if let Some(t) = self.extension_slice(e)? {
                    return Ok(t);
                }
                return Err(Diagnostic::error(
                    span,
                    "'subscript(_:)' is unavailable: cannot subscript String with an integer range, use a String.Index range instead",
                ));
            }
            let mut bounds = std::mem::take(args);
            let labels: Vec<String> = bounds.iter().map(|a| a.label.clone().unwrap_or_default()).collect();
            let labels: Vec<&str> = labels.iter().map(String::as_str).collect();
            let (f, new_labels): (&str, &[Option<&str>]) = match labels.as_slice() {
                ["from"] => ("__tsStrSuffixFrom", &[Some("from")]),
                ["upTo"] => ("__tsStrPrefixUpTo", &[Some("upTo")]),
                ["through"] => ("__tsStrPrefixThrough", &[Some("through")]),
                [_, "through"] => ("__tsStrSliceThrough", &[None, None]),
                _ => ("__tsStrSliceIndex", &[None, None]),
            };
            for (a, l) in bounds.iter_mut().zip(new_labels) {
                a.label = l.map(str::to_string);
            }
            let base = std::mem::replace(base, Box::new(Expr::new(ExprKind::Nil, span)));
            bounds.insert(0, Arg { label: None, value: *base });
            e.kind =
                ExprKind::Call { callee: Callee::Name(f.into(), span), args: bounds, target: CallTarget::Unresolved };
            return self.expr(e, None);
        }
        // Only an `ArraySlice` will do.
        let shared = marker == SLICE_INDEX;
        let bt = self.expr(&mut base.clone(), None)?;
        let of_slice = matches!(bt, Type::Struct(id) if self.struct_info(id).name.starts_with("ArraySlice<"));
        if bt == Type::String {
            return Err(Diagnostic::error(
                span,
                "'subscript(_:)' is unavailable: cannot subscript String with an integer range, use a String.Index range instead",
            ));
        }
        if !of_slice && matches!(bt, Type::Struct(_) | Type::Enum(_) | Type::Class(_) | Type::Dict(_)) {
            self.type_slice(e, bt)?;
            return self.expr(e, None);
        }
        if bt.array_elem().is_none() && !of_slice {
            return Err(Diagnostic::error(span, format!("value of type '{bt}' has no subscripts")));
        }
        let mut bounds = std::mem::take(args);
        let labels: Vec<_> = bounds.iter().map(|a| a.label.clone().unwrap_or_default()).collect();
        let name = match labels.iter().map(String::as_str).collect::<Vec<_>>().as_slice() {
            ["from"] => "SliceFrom",
            [] if of_slice => "SliceAll",
            ["upTo"] if of_slice => "SliceUpTo",
            ["through"] if of_slice => "SliceUpThrough",
            [] => "SliceFrom",
            [_, "through"] | ["through"] => "SliceThrough",
            _ => "Slice",
        };
        let name = match (of_slice, shared) {
            (true, _) => format!("__tsSub{name}"),
            (_, true) => format!("__ts{name}"),
            _ => format!("__tsArray{name}"),
        };
        if !of_slice && labels.first().is_none_or(|l| l != "from") {
            bounds.insert(0, Arg { label: None, value: Expr::new(ExprKind::Int(0), index.span) });
        }
        let base = std::mem::replace(base, Box::new(Expr::new(ExprKind::Nil, span)));
        let mut call_args = vec![Arg { label: None, value: *base }];
        for mut b in bounds {
            b.label = None;
            call_args.push(b);
        }
        e.kind = ExprKind::Call { callee: Callee::Name(name, span), args: call_args, target: CallTarget::Unresolved };
        self.call(e, None)
    }

    /// `UnsafeMutablePointer<T>.allocate(capacity: n)` (also as
    /// `.allocate(capacity:)` with a pointer type expected),
    /// `UnsafePointer(p)` and `UnsafeMutablePointer(mutating: p)`.
    fn pointer_static_call(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let span = e.span;
        let ExprKind::Call { callee, args, target } = &mut e.kind else { unreachable!() };
        if let Callee::Method(recv, name, at) = callee
            && name == "allocate"
            && matches!(&recv.kind, ExprKind::Name(n) if n == "UnsafeMutableRawPointer")
        {
            *callee = Callee::Name("__tsRawAllocate".into(), *at);
            return self.call(e, expected).map(Some);
        }
        // `UnsafePointer<Int>(p)`
        if let Callee::Type(TypeRef { kind: TypeRefKind::Generic(n, _), .. }) = callee
            && matches!(n.as_str(), "UnsafeMutablePointer" | "UnsafePointer")
        {
            *callee = Callee::Name(n.clone(), span);
        }
        let (pt, name) = match callee {
            Callee::Method(recv, name, _) => {
                let ExprKind::TypeExpr(tr) = &recv.kind else { return Ok(None) };
                let TypeRefKind::Generic(n, _) = &tr.kind else { return Ok(None) };
                if !matches!(n.as_str(), "UnsafeMutablePointer" | "UnsafePointer") {
                    return Ok(None);
                }
                let t = self.resolve_value_type(&tr.clone())?;
                if self.slots_of(t).is_some() || self.is_owned_slots(t) {
                    recv.kind = ExprKind::Name(t.to_string());
                    return self.call(e, expected).map(Some);
                }
                (t, name.clone())
            }
            Callee::ImplicitMember(name, _) => match expected.map(|t| t.optional_inner().unwrap_or(t)) {
                Some(t @ Type::Pointer(_)) => (t, name.clone()),
                _ => return Ok(None),
            },
            // The null pointer for library wrappers of C functions.
            Callee::Name(n, _) if n == "__tsRawFromBits" && self.lookup(n).is_none() => {
                expect_args(n, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                *target = CallTarget::Builtin("Ptr.fromBits".into());
                return Ok(Some(Type::pointer(Type::Void, true)));
            }
            // `UnsafeRawPointer(raw)`, `UnsafeMutableRawPointer(mutating: raw)`,
            // `OpaquePointer(raw)`: raw pointers convert only to each other.
            Callee::Name(n, _)
                if matches!(n.as_str(), "UnsafeMutableRawPointer" | "UnsafeRawPointer" | "OpaquePointer")
                    && self.lookup(n).is_none() =>
            {
                let mutable = n != "UnsafeRawPointer";
                if args.len() != 1 {
                    return Err(Diagnostic::error(span, format!("'{n}' takes one pointer argument")));
                }
                // `UnsafeMutableRawPointer(bitPattern: address)`: nil for 0.
                if args[0].label.as_deref() == Some("bitPattern") && n != "OpaquePointer" {
                    let f = if mutable { "__tsRawFromBitsOpt" } else { "__tsConstRawFromBitsOpt" };
                    *callee = Callee::Name(f.into(), span);
                    args[0].label = None;
                    return self.call(e, expected).map(Some);
                }
                let given = args[0].value.clone();
                let at = self.expr(&mut args[0].value, None)?;
                if let Some(of) = self.slots_of(at)
                    && stdlib::is_library(span)
                {
                    let f = if of { "__tsMutableSlotsAddress" } else { "__tsSlotsAddress" };
                    *callee = Callee::Name(f.into(), span);
                    args[0] = Arg { label: None, value: given };
                    return self.call(e, expected).map(Some);
                }
                let from_mutable = match at.pointer_info() {
                    Some((Type::Void, m)) => m,
                    // A typed pointer's memory, as C sees it.
                    Some((_, m)) if n != "OpaquePointer" && (m || !mutable) => {
                        expect_args(n, args, &[None], span)?;
                        *target = CallTarget::Builtin("Ptr.toRaw".into());
                        return Ok(Some(Type::pointer(Type::Void, mutable)));
                    }
                    _ => {
                        return Err(Diagnostic::error(
                            args[0].value.span,
                            format!("cannot convert value of type '{at}' to '{n}'"),
                        ));
                    }
                };
                let label = if n == "UnsafeMutableRawPointer" && !from_mutable { Some("mutating") } else { None };
                expect_args(n, args, &[label], span)?;
                *target = CallTarget::Builtin("Ptr.cast".into());
                return Ok(Some(Type::pointer(Type::Void, mutable)));
            }
            Callee::Name(n, _) if matches!(n.as_str(), "UnsafeMutablePointer" | "UnsafePointer") => {
                let mutable = n == "UnsafeMutablePointer";
                let label = if mutable { Some("mutating") } else { None };
                expect_args(n, args, &[label], span)?;
                let given = args[0].value.clone();
                let at = self.expr(&mut args[0].value, None)?;
                if self.is_owned_slots(at) {
                    args[0].value = given;
                    *n = slots::OWNED.into();
                    return self.call(e, expected).map(Some);
                }
                if let Some(of) = self.slots_of(at) {
                    let label = if of && !mutable { Some(slots::OF.to_string()) } else { args[0].label.take() };
                    args[0] = Arg { label, value: given };
                    *n = slots::slots_name(n).into();
                    return self.call(e, expected).map(Some);
                }
                let Some((p, m)) = at.pointer_info() else {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("cannot convert value of type '{at}' to a pointer"),
                    ));
                };
                if mutable && m {
                    return Err(Diagnostic::error(span, "'UnsafeMutablePointer(mutating:)' takes an 'UnsafePointer'"));
                }
                *target = CallTarget::Builtin("Ptr.cast".into());
                return Ok(Some(Type::pointer(p, mutable)));
            }
            _ => return Ok(None),
        };
        let Some((elem, mutable)) = pt.pointer_info() else { unreachable!() };
        if name != "allocate" || !mutable {
            return Err(Diagnostic::error(span, format!("type '{pt}' has no member '{name}'")));
        }
        expect_args("allocate", args, &[Some("capacity")], span)?;
        self.expr(&mut args[0].value, Some(Type::Int))?;
        self.convert(&mut args[0].value, Type::Int)?;
        *target = CallTarget::Builtin("Ptr.allocate".into());
        let _ = elem;
        Ok(Some(pt))
    }

    /// Replaces `Stack<Int>` in `Stack<Int>.make()` with the instance's name.
    fn name_type_exprs(&mut self, e: &mut Expr) -> Result<()> {
        // `UnsafeMutablePointer<T>.allocate(...)` is a built-in call.
        if let ExprKind::Call { callee: Callee::Method(recv, m, _), .. } = &e.kind
            && matches!(&recv.kind, ExprKind::TypeExpr(TypeRef { kind: TypeRefKind::Generic(n, _), .. })
                if matches!(n.as_str(), "UnsafeMutablePointer" | "UnsafePointer")
                    && (m == "allocate" || !self.extended_builtins.contains(n)))
        {
            return Ok(());
        }
        let mut base = match &mut e.kind {
            ExprKind::Member(base, ..) | ExprKind::Call { callee: Callee::Method(base, ..), .. } => &mut **base,
            ExprKind::TypeExpr(_) => e,
            _ => return Ok(()),
        };
        // `T.make()`, where `T` is `Int?`.
        if let ExprKind::Name(n) = &base.kind
            && let Some(t) = self.param(n)
        {
            self.instantiate_extended(t)?;
        }
        // `Stack<Int>.Node.make()`
        while matches!(base.kind, ExprKind::Member(..)) {
            let ExprKind::Member(inner, ..) = &mut base.kind else { unreachable!() };
            base = inner;
        }
        if let ExprKind::TypeExpr(tr) = &base.kind {
            let t = self.resolve_value_type(&tr.clone())?;
            self.instantiate_extended(t)?;
            let Some(id) = self.member_owner(t) else {
                // `[Int].init(repeating: 0, count: 3)`
                let (made, at) = (tr.clone(), base.span);
                if let ExprKind::Call { callee, .. } = &mut e.kind
                    && matches!(callee, Callee::Method(b, m, _) if m == "init" && matches!(b.kind, ExprKind::TypeExpr(_)))
                {
                    *callee = Callee::Type(made);
                    return Ok(());
                }
                return Err(Diagnostic::error(at, format!("type '{t}' cannot be used as a value here")));
            };
            base.kind = ExprKind::Name(self.struct_info(id).name.clone());
            if self.has_nested {
                self.qualify_nested(e);
            }
        }
        Ok(())
    }

    /// `String(decoding: bytes, as: UTF8.self)` (of `[UInt8]`, or of
    /// Foundation's `Data`) and `Int(_:radix:)` become calls of the
    /// builtin and library functions that do them; whether it did.
    fn is_scalar_type(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if self.struct_info(id).name == "Unicode.Scalar")
    }

    /// `Unicode.Scalar(65)` where no optional can be.
    fn small_scalar_call(&self, arg: &mut Expr) {
        if let ExprKind::Call { callee, args, .. } = &mut arg.kind
            && match callee {
                Callee::Name(n, _) => (n == "Unicode.Scalar" || n == "UnicodeScalar") && self.lookup(n).is_none(),
                Callee::Method(base, m, _) => {
                    m == "Scalar" && matches!(&base.kind, ExprKind::Name(n) if n == "Unicode")
                }
                _ => false,
            }
        {
            small_scalar(args);
        }
    }

    /// `Character(scalar)`: the scalar's text (its `description`).
    fn scalar_text(&mut self, arg: &mut Expr) {
        if matches!(arg.kind, ExprKind::Str(_) | ExprKind::Closure(_)) {
            return;
        }
        self.small_scalar_call(arg);
        let is_scalar = matches!(self.expr(&mut arg.clone(), None),
            Ok(Type::Struct(id)) if self.struct_info(id).name == "Unicode.Scalar");
        if is_scalar {
            let span = arg.span;
            let inner = std::mem::replace(arg, Expr::new(ExprKind::Nil, span));
            *arg = Expr::new(ExprKind::Member(Box::new(inner), "description".into(), span), span);
        }
    }

    /// Whether it makes no difference when `e` (a checked expression) is
    /// evaluated: a literal, a variable, or something stored in one.
    fn stays(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Int(_) | ExprKind::Float(_) | ExprKind::Bool(_) | ExprKind::Name(_) | ExprKind::SelfRef => true,
            ExprKind::Paren(b) => self.stays(b),
            ExprKind::Member(b, f, _) => {
                let stored = |id| self.struct_info(id).fields.iter().any(|x| x.name == *f);
                matches!(b.ty, Type::Struct(id) | Type::Class(id) if stored(id)) && self.stays(b)
            }
            _ => false,
        }
    }

    fn bytes_call(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<bool> {
        let ExprKind::Call { callee: Callee::Name(n, nspan), args, target } = &mut e.kind else { return Ok(false) };
        let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
        // `Unicode.Scalar(v)`: failable except from a `UInt8` (prelude
        // overloads of `__tsScalar`).
        if (n == "Unicode.Scalar" || n == "UnicodeScalar") && labels == [None] && self.lookup(n).is_none() {
            *n = "__tsScalar".into();
            // `Character(Unicode.Scalar(65))`: where no optional can be, a
            // small number is a `UInt8`.
            if expected.is_some_and(|t| t.optional_inner().is_none() && !has_unknown(t)) {
                small_scalar(args);
            }
            *target = CallTarget::Unresolved;
            return Ok(true);
        }
        if n == "Int" && labels == [None, Some("radix")] && self.lookup("__tsParseInt").is_none() {
            *n = "__tsParseInt".into();
            args[1].label = None;
            *target = CallTarget::Unresolved;
            return Ok(true);
        }
        let valid = labels == [Some("validating"), Some("as")];
        if n != "String" || labels != [Some("decoding"), Some("as")] && !valid {
            return Ok(false);
        }
        let coding = match &args[1].value.kind {
            ExprKind::Member(b, m, _) if m == "self" => match &b.kind {
                ExprKind::Name(u) => u.strip_prefix("Unicode.").unwrap_or(u),
                // `Unicode.UTF8`
                ExprKind::Member(unicode, u, _) if matches!(&unicode.kind, ExprKind::Name(n) if n == "Unicode") => u,
                _ => "",
            },
            _ => "",
        };
        let wide = match coding {
            "UTF8" => None,
            "UTF16" => Some("__tsStringOfUTF16"),
            "UTF32" => Some("__tsStringOfUTF32"),
            _ => {
                let message = "only 'UTF8.self', 'UTF16.self' and 'UTF32.self' are supported here";
                return Err(Diagnostic::error(args[1].value.span, message));
            }
        };
        let (span, checked) = (*nspan, format!("__tsValid{coding}"));
        args.truncate(1);
        args[0].label = None;
        if valid {
            *n = checked;
            *target = CallTarget::Unresolved;
            return Ok(true);
        }
        if let Some(decode) = wide {
            *n = decode.into();
            *target = CallTarget::Unresolved;
            return Ok(true);
        }
        let bytes = Type::array(Type::UInt8);
        // Checked on a copy: the call checks the argument again.
        let t = self.expr(&mut args[0].value.clone(), Some(bytes))?;
        let func = match t {
            Type::Struct(id) if self.struct_info(id).name == "Data" => "__tsStringDecoding",
            _ if t == bytes => "__tsStringFromUTF8",
            Type::Struct(_) if self.conforms_to(t, "Sequence") => "__tsStringOfBytes",
            _ => {
                return Err(Diagnostic::error(
                    args[0].value.span,
                    format!("'String(decoding:as:)' needs '[UInt8]' bytes, not '{t}'"),
                ));
            }
        };
        if let ExprKind::Call { callee, target, .. } = &mut e.kind {
            *callee = Callee::Name(func.into(), span);
            *target = CallTarget::Unresolved;
        }
        Ok(true)
    }

    fn call(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        // `Int.init(x)` is `Int(x)`.
        if let ExprKind::Call { callee, .. } = &mut e.kind
            && let Callee::Method(recv, m, at) = callee
            && m == "init"
            && let ExprKind::Name(n) = &recv.kind
            && (Type::numeric_by_name(n).is_some() || matches!(n.as_str(), "Bool" | "String" | "Character"))
            && self.lookup(n).is_none()
        {
            *callee = Callee::Name(n.clone(), *at);
        }
        // `[Int].init(repeating: 0, count: 3)`
        if let ExprKind::Call { callee, .. } = &mut e.kind
            && let Callee::Method(recv, m, _) = callee
            && m == "init"
            && matches!(recv.kind, ExprKind::ArrayLit(_) | ExprKind::DictLit(_))
            && self.may_name_type(recv)
            && let Some(t) = self.named_type(recv)
        {
            *callee = Callee::Type(t);
        }
        // `T.Magnitude(...)`
        if let ExprKind::Call { callee, .. } = &mut e.kind
            && let Callee::Method(recv, name, at) = callee
            && let Some(t) = self.magnitude_of(recv, name)
        {
            *callee = Callee::Name(t.to_string(), *at);
        }
        // `T(...)` makes a value of the type that `T` stands for.
        if let ExprKind::Call { callee, args, .. } = &mut e.kind
            && let Callee::Name(n, nspan) = callee
            && n != "Self"
            && let Some(t) = self.param(n).or_else(|| self.own_associated(n, *nspan))
            && self.lookup(n).is_none()
        {
            match t {
                // Its protocol asks for an `init?`.
                Type::Struct(id) | Type::Class(id) | Type::Enum(id) if self.gives_failable(id, args) => {
                    let base = Expr::new(ExprKind::Name(self.struct_info(id).name.clone()), *nspan);
                    *callee = Callee::Method(Box::new(base), FAILABLE.into(), *nspan);
                }
                Type::Struct(id) | Type::Class(id) | Type::Enum(id) => *n = self.struct_info(id).name.clone(),
                t if t.is_numeric() || matches!(t, Type::String | Type::Bool | Type::Character) => *n = t.to_string(),
                // `T()` and `T(from: decoder)` of an array.
                _ if args.is_empty() || args.iter().any(|a| a.label.is_some()) => {
                    let ty = TypeRef { kind: TypeRefKind::Name(std::mem::take(n)), span: *nspan };
                    *callee = Callee::Type(ty);
                }
                _ => {}
            }
        }
        // `Int(x)` of an `Int128`.
        if let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind
            && !args.is_empty()
            && (n != "String" || args.len() > 1)
            && self.struct_ids.contains_key("UInt128")
            && let wide = format!("__tsWide_{n}")
            && self.funcs_named(&wide).next().is_some()
            && self.lookup(n).is_none()
            && let Ok(Type::Struct(id)) = self.expr(&mut args[0].value.clone(), None)
            && matches!(self.struct_info(id).name.as_str(), "Int128" | "UInt128")
        {
            *n = wide;
        }
        // `Dictionary(grouping: xs, by: f)`: the library's initializers.
        if let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind
            && (matches!(n.as_str(), "Array" | "Dictionary" | "String" | "Character" | "Bool")
                || Type::numeric_by_name(n).is_some())
            && self.lookup(n).is_none()
            && let Some(f) = self.library_init(n, args)
            && let Some(f) = self.number_init(f, args)
        {
            *n = f;
        }
        // `xs.filter { .. }.sorted()`: the library rewrites of a method call
        // may check its receiver more than once, which only plain receivers
        // allow; so a call receiver is checked first, once.
        if let ExprKind::Call { callee: Callee::Method(recv, _, _), .. } = &mut e.kind
            && matches!(recv.kind, ExprKind::Call { .. })
            && !plain_expr(recv)
        {
            self.expr(recv, None)?;
            let span = recv.span;
            let inner = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
            let ty = inner.ty;
            **recv = Expr::new(ExprKind::Checked(Box::new(inner)), span);
            recv.ty = ty;
            let r = self.call(e, expected);
            strip_checked(e);
            return r;
        }
        if let ExprKind::Call { callee: Callee::Name(n, _), target: CallTarget::Unresolved, .. } = &e.kind
            && operators::is_operator(n)
        {
            return self.custom_operator(e, expected);
        }
        if let Some(t) = self.extension_call(e, expected)? {
            return Ok(t);
        }
        if self.foundation {
            stdlib::foundation_call(e)?;
        }
        if self.bytes_call(e, expected)? {
            return self.call(e, expected);
        }
        // `String.Index(utf16Offset: 3, in: s)`
        if let ExprKind::Call { callee, .. } = &mut e.kind
            && let Callee::Method(base, m, at) = &*callee
            && m == "Index"
            && matches!(&base.kind, ExprKind::Name(n) if n == "String" && self.lookup(n).is_none())
        {
            *callee = Callee::Name("__StringIndex".into(), *at);
            return self.call(e, expected);
        }
        if let Some(t) = self.pointer_static_call(e, expected)? {
            e.ty = t;
            return Ok(t);
        }
        self.name_type_exprs(e)?;
        let span = e.span;
        let ExprKind::Call { callee, args, target } = &mut e.kind else { unreachable!() };
        let mut labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();

        let (name, name_span) = match callee {
            // `.some(x)` where an optional is expected wraps `x`.
            Callee::ImplicitMember(name, _)
                if name == "some"
                    && args.len() == 1
                    && args[0].label.is_none()
                    && expected.is_some_and(|t| t.optional_inner().is_some()) =>
            {
                let want = expected.unwrap();
                let inner = want.optional_inner().unwrap();
                let mut value = args.pop().unwrap().value;
                self.expr(&mut value, Some(inner))?;
                self.convert(&mut value, inner)?;
                *e = Expr::new(ExprKind::InjectOptional(Box::new(value)), span);
                e.ty = want;
                return Ok(want);
            }
            Callee::ImplicitMember(name, nspan) => {
                let expected = expected.map(Type::without_optionals);
                // `.random()` where a `Bool` is expected.
                if let Some(t) = expected
                    .filter(|_| matches!(name.as_str(), "random" | "init"))
                    .filter(|t| t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character))
                {
                    *callee = if name == "init" {
                        Callee::Name(t.to_string(), *nspan)
                    } else {
                        let base = Expr::new(ExprKind::Name(t.to_string()), *nspan);
                        Callee::Method(Box::new(base), name.clone(), *nspan)
                    };
                    return self.expr(e, expected);
                }
                // `.init(repeating: 0, count: 3)`
                if let Some(t) = expected.filter(|t| t.array_elem().is_some() || t.dict_types().is_some())
                    && name == "init"
                {
                    *callee = Callee::Type(self.written(t, *nspan));
                    return self.call(e, expected);
                }
                if let Some(base) = self.implicit_static_base(expected, name, *nspan) {
                    *callee = Callee::Method(Box::new(base), name.clone(), *nspan);
                    return self.call(e, expected);
                }
                let Some(Type::Enum(id)) = expected else {
                    return Err(Diagnostic::error(
                        *nspan,
                        format!("cannot infer contextual base in reference to member '{name}'"),
                    ));
                };
                let (name, nspan) = (name.clone(), *nspan);
                return self.enum_case_call(e, id, &name, nspan);
            }
            Callee::Method(recv, name, at) if let Some(class) = self.static_super(recv, name, *at)? => {
                recv.kind = ExprKind::Name(class);
                return self.expr(e, expected);
            }
            Callee::Method(recv, name, name_span) => {
                let own = (self.self_ctx.map(|(id, _)| id))
                    .filter(|_| self.in_init && name == "init" && matches!(recv.kind, ExprKind::SelfRef))
                    .filter(|&id| self.struct_info(id).is_class && !self.struct_info(id).noncopyable);
                if own.is_some()
                    || matches!(&recv.kind, ExprKind::Name(n) if n == "super") && self.lookup("super").is_none()
                {
                    let (name, nspan) = (name.clone(), *name_span);
                    let (id, pid) = match own {
                        Some(id) => (id, id),
                        None => self.super_ctx(recv.span)?,
                    };
                    let is_init = name == "init";
                    if !is_init {
                        self.check_self_set(Some(("method call", &name)), nspan)?;
                    }
                    if is_init && !self.in_init {
                        return Err(Diagnostic::error(
                            nspan,
                            "'super.init' cannot be called outside of an initializer",
                        ));
                    }
                    let name = match is_init {
                        true => self.init_name(pid, &labels, nspan.start),
                        false => self.member_name(pid, false, &name, Some(&labels), nspan.start).unwrap_or(name),
                    };
                    self.fill_member_defaults(pid, &name, args, &mut labels);
                    let generic = match is_init {
                        true => self.generic_init_call(pid, args, &labels, expected, span)?,
                        false if !self.takes_generic(&(pid, name.clone(), labels.clone()), args, expected, span) => {
                            None
                        }
                        false => {
                            self.generic_method_call(&(pid, name.clone(), labels.clone()), args, expected, span)?
                        }
                    };
                    let key = (pid, name.clone(), labels.clone());
                    let sig = match (generic, self.methods.get(&key).cloned()) {
                        (Some(sig), _) => sig,
                        (None, Some(sig)) => self.overload(&key, sig, args, expected, span)?,
                        (None, None) => return Err(self.no_method(pid, &name, &labels, nspan, span)),
                    };
                    if is_init && own.is_none() && self.is_convenience(sig.decl) {
                        let class = &self.struct_info(pid).name;
                        let text = format!("must call a designated initializer of the superclass '{class}'");
                        return Err(Diagnostic::error(recv.span, text));
                    }
                    if own.is_none() {
                        self.check_super_member(&name, sig.decl, nspan)?;
                    }
                    self.check_args(args, &sig)?;
                    let mut r = Expr::new(ExprKind::SelfRef, recv.span);
                    r.ty = Type::Class(id);
                    if !is_init {
                        self.expr(&mut r, None)?;
                    }
                    **recv = r;
                    *target = CallTarget::Super(sig.symbol.clone());
                    e.ty = if is_init { Type::Void } else { sig.ret };
                    return Ok(e.ty);
                }
                if let Some(id) = self.type_name_expr(recv) {
                    let (name, nspan) = (name.clone(), *name_span);
                    let name = self.member_name(id, true, &name, Some(&labels), nspan.start).unwrap_or(name);
                    self.fill_member_defaults(id, &member_key(FuncKind::Static, &name), args, &mut labels);
                    let key = (id, member_key(FuncKind::Static, &name), labels.clone());
                    if self.takes_generic(&key, args, expected, span)
                        && let Some(sig) = self.generic_method_call(&key, args, expected, span)?
                    {
                        self.check_args(args, &sig)?;
                        *target = CallTarget::Func(sig.symbol.clone());
                        e.ty = sig.ret;
                        return Ok(sig.ret);
                    }
                    if let Some(sig) = self.methods.get(&key).cloned() {
                        let sig = self.overload(&key, sig, args, expected, span)?;
                        self.check_args(args, &sig)?;
                        *target = CallTarget::Func(sig.symbol.clone());
                        e.ty = sig.ret;
                        return Ok(sig.ret);
                    }
                    if name == "init" {
                        self.dynamic_init =
                            matches!(&recv.kind, ExprKind::Name(n) if n == "Self") && self.is_open_class(id);
                        *callee = Callee::Name(self.struct_info(id).name.clone(), nspan);
                        return self.call(e, expected);
                    }
                    // `Outer<Int>.Inner(...)`, a generic type in there.
                    if let Some(inner) = self.generic_inside(id, &name) {
                        let around = self.instance_params.get(&id).cloned().unwrap_or_default();
                        let t = self
                            .within_names(&around, |c| c.infer_generic_init(&inner, args, &labels, expected, span))?;
                        *callee = Callee::Name(t.to_string(), nspan);
                        return self.call(e, expected);
                    }
                    // `S.make()`, a closure in a static property.
                    if self.static_var(id, &name).is_some()
                        || self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, &name), vec![]))
                    {
                        let base = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, nspan));
                        let property = Expr::new(ExprKind::Member(Box::new(base), name, nspan), nspan);
                        *callee = Callee::Value(Box::new(property));
                        return self.call(e, expected);
                    }
                    return self.enum_case_call(e, id, &name, nspan);
                }
                // `x.init()` on a value; only `self.init(...)` in an initializer delegates.
                if name == "init"
                    && !(matches!(recv.kind, ExprKind::SelfRef) && self.in_init)
                    && !self.names_held_type(recv)
                {
                    return Err(Diagnostic::error(
                        *name_span,
                        "'init' is a member of the type; use 'type(of: ...)' to initialize a new object of the same dynamic type",
                    ));
                }
                if matches!(recv.kind, ExprKind::SelfRef) && name != "init" {
                    self.check_self_set(Some(("method call", name)), *name_span)?;
                }
                // `x.take()` on an optional variable: the library's `__tsTake(&x)`.
                if name == "take"
                    && args.is_empty()
                    && plain_expr(recv)
                    && self.expr(&mut (**recv).clone(), None).ok().and_then(Type::optional_inner).is_some()
                {
                    let nspan = *name_span;
                    let r = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, nspan));
                    let arg = Arg { label: None, value: Expr::new(ExprKind::InOut(Box::new(r)), nspan) };
                    *callee = Callee::Name("__tsTake".into(), nspan);
                    *args = vec![arg];
                    return self.call(e, expected);
                }
                // `xs[2...].reverse()`: a function of the array changes that part.
                if matches!(name.as_str(), "sort" | "reverse" | "shuffle")
                    && slice_bounds(recv).is_some()
                    && let ExprKind::Subscript(base, _) = &recv.kind
                    && self.expr(&mut (**base).clone(), None).is_ok_and(|t| t.array_elem().is_some())
                {
                    let ExprKind::Subscript(base, index) = std::mem::replace(&mut recv.kind, ExprKind::Nil) else {
                        unreachable!()
                    };
                    let ExprKind::Call { args: bounds, .. } = index.kind else { unreachable!() };
                    **recv = *base;
                    *name = format!("__{name}Part");
                    args.splice(0..0, bounds);
                    return self.call(e, expected);
                }
                // `let some: [Character] = text.filter { ... }`: of its characters.
                if name == "filter"
                    && args.len() == 1
                    && expected.is_some_and(|t| t.without_optionals().array_elem().is_some())
                    && self.expr(&mut (**recv).clone(), None).is_ok_and(|t| self.filters_to_itself(t))
                {
                    let nspan = *name_span;
                    let value = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, nspan));
                    let args = vec![Arg { label: None, value }];
                    let callee = Callee::Name("Array".into(), nspan);
                    **recv = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, nspan);
                    return self.call(e, expected);
                }
                // `["a", "b"].contains(letter)`: what it looks for says what
                // these are.
                if matches!(name.as_str(), "contains" | "firstIndex" | "lastIndex")
                    && let ExprKind::ArrayLit(all) = &recv.kind
                    && let [only] = &args[..]
                    && !all.is_empty()
                    && all.iter().all(|e| is_literal_expr(e) || is_str_lit(e))
                    && !is_literal_expr(&only.value)
                    && !matches!(only.value.kind, ExprKind::Closure(_) | ExprKind::Str(_))
                    && let Ok(t) = self.expr(&mut only.value.clone(), None)
                    && !(t.is_integer() && all.iter().any(overloads::has_fraction))
                    && all.iter().all(|e| self.takes_literal(e, t))
                {
                    let mut all = (**recv).clone();
                    self.expr(&mut all, Some(Type::array(t)))?;
                    **recv = opening::checked(all, Type::array(t));
                }
                let substring_test = name == "contains"
                    && args.first().is_some_and(|a| a.label.is_none() && !matches!(a.value.kind, ExprKind::Closure(_)));
                // A sequence's other methods (`map`, `filter`, `reversed`,
                // ...) are an array's, on its elements.
                if (SEQUENCE_METHODS.contains(&name.as_str()) || ARRAY_SEQUENCE_METHODS.contains(&name.as_str()))
                    && self.is_sequence(recv, Some((name, args)))
                    && !(substring_test && self.expr(&mut (**recv).clone(), None).is_ok_and(|t| self.is_substring(t)))
                {
                    let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                    let closure = matches!(args.first(), Some(a) if self.is_closure(&a.value));
                    let stops = match (name.as_str(), labels.as_slice()) {
                        ("prefix", [None]) if !closure => Some("prefix"),
                        ("prefix", [Some("while") | None]) => Some("prefixWhile"),
                        ("dropFirst", [] | [None]) => Some("dropFirst"),
                        ("first", [Some("where") | None]) => Some("firstWhere"),
                        ("allSatisfy", [None]) => Some("allSatisfy"),
                        ("contains", [Some("where")]) => Some("containsWhere"),
                        ("contains", [None]) => Some(if closure { "containsWhere" } else { "contains" }),
                        _ => None,
                    };
                    let known = self.expr(&mut (**recv).clone(), None)?;
                    if let Some(f) = stops
                        && self.member_owner(known).is_some()
                    {
                        // It may go on forever.
                        let at = *name_span;
                        let value = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                        args.iter_mut().for_each(|a| a.label = None);
                        args.insert(0, Arg { label: None, value });
                        *callee = Callee::Name(format!("__Sequence_{f}"), at);
                        return self.call(e, expected);
                    }
                    collect_sequence(recv);
                }
                // A string's sequence methods are its characters' (`s.map`,
                // `s.enumerated()`, ...); `filter` gives a string back.
                if SEQUENCE_METHODS.contains(&name.as_str())
                    && !matches!(name.as_str(), "reversed" | "joined")
                    && !substring_test
                    && plain_expr(recv)
                    && self.expr(&mut (**recv).clone(), None).ok() == Some(Type::String)
                {
                    let span = recv.span;
                    let s = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    let arg = Arg { label: None, value: s };
                    **recv = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name("Array".into(), span),
                            args: vec![arg],
                            target: CallTarget::Unresolved,
                        },
                        span,
                    );
                    if name == "filter" {
                        let call = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
                        let arg = Arg { label: None, value: call };
                        *e = Expr::new(
                            ExprKind::Call {
                                callee: Callee::Name("String".into(), span),
                                args: vec![arg],
                                target: CallTarget::Unresolved,
                            },
                            span,
                        );
                    }
                    return self.call(e, expected);
                }
                if let Some(f) = self.throwing_array_method(recv, name, args) {
                    let span = e.span;
                    let mut recv = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    if matches!(f, "__tsRemoveAllWhere" | "__tsSortBy") {
                        let span = recv.span;
                        recv = Expr::new(ExprKind::InOut(Box::new(recv)), span);
                    }
                    let mut all = vec![Arg { label: None, value: recv }];
                    all.extend(std::mem::take(args).into_iter().map(|a| Arg { label: None, value: a.value }));
                    *e = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name(f.into(), span),
                            args: all,
                            target: CallTarget::Unresolved,
                        },
                        span,
                    );
                    return self.call(e, expected);
                }
                self.literal_bounds(recv, name, args);
                // A dictionary's sequence methods check the receiver again
                // (as a variable or property: cheap to keep a copy of).
                let unchecked_recv = (matches!(recv.kind, ExprKind::Name(_) | ExprKind::Member(..))
                    || plain_expr(recv))
                .then(|| (**recv).clone());
                let again = self.implicit.any.then(|| (**recv).clone());
                let rt = self.expr(recv, None)?;
                // `pair.call(1)`, a closure in a tuple.
                if rt.tuple_elems().is_some_and(|all| all.iter().any(|(l, _)| l.as_deref() == Some(name.as_str()))) {
                    let (name, nspan) = (name.clone(), *name_span);
                    let end = Span { end: nspan.end, ..recv.span };
                    let tuple = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, nspan));
                    let mut checked = Expr::new(ExprKind::Checked(Box::new(tuple)), nspan);
                    checked.ty = rt;
                    let element = ExprKind::Member(Box::new(checked), name, nspan);
                    *callee = Callee::Value(Box::new(Expr::new(element, end)));
                    return self.call(e, expected);
                }
                if let Some(recv_again) = again
                    && self.unwrap_implicit(recv).is_some()
                {
                    // The optional has these, too, and comes first.
                    let of_optional = match name.as_str() {
                        "map" => "__tsOptionalMap",
                        "flatMap" => "__tsOptionalFlatMap",
                        _ => "",
                    };
                    if !of_optional.is_empty() && matches!(args.as_slice(), [a] if a.label.is_none()) {
                        let all = vec![Arg { label: None, value: recv_again.clone() }, args[0].clone()];
                        let callee = Callee::Name(of_optional.into(), *name_span);
                        let call = ExprKind::Call { callee, args: all, target: CallTarget::Unresolved };
                        let mut call = Expr::new(call, span);
                        if let Ok(t) = self.expr(&mut call, expected) {
                            *e = call;
                            return Ok(t);
                        }
                    }
                    let span = recv_again.span;
                    **recv = Expr::new(ExprKind::ForceUnwrap(Box::new(recv_again)), span);
                    return self.call(e, expected);
                }
                if unchecked_recv.is_none() && has_text_method(rt, name) {
                    // Those that look at the receiver again get it checked.
                    let span = recv.span;
                    let value = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    **recv = Expr::new(ExprKind::Checked(Box::new(value)), span);
                    recv.ty = rt;
                    let t = self.call(e, expected);
                    strip_checked(e);
                    return t;
                }
                if let Some(new) = self.waiting_method(rt, name, args) {
                    *name = new.into();
                }
                if let Some(pipe) = self.async_pipe(rt, name, args) {
                    // (`async_sequences.swift` has the methods.)
                    let span = recv.span;
                    let value = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    let args = vec![Arg { label: None, value: Expr::new(ExprKind::Checked(Box::new(value)), span) }];
                    **recv = Expr::new(library_members::library_call(pipe.into(), args, span), span);
                    let t = self.call(e, expected);
                    strip_checked(e);
                    return t;
                }
                if self.is_text_member(rt, name) {
                    self.substring_text(recv)?;
                    let span = recv.span;
                    let text = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
                    let mut text = Expr::new(ExprKind::Checked(Box::new(text)), span);
                    text.ty = Type::String;
                    // The characters' members, from an array of them.
                    if SEQUENCE_METHODS.contains(&name.as_str()) && !substring_test && name != "reversed" {
                        let args = vec![Arg { label: None, value: text }];
                        text = Expr::new(library_members::library_call("Array".into(), args, span), span);
                    }
                    **recv = text;
                    let t = self.call(e, expected);
                    strip_checked(e);
                    return t;
                }
                // `rawSpan.unsafeLoad(fromByteOffset: i, as: T.self)` ...
                let load = self.raw_span_call(rt, name, *name_span, args)?;
                let expected = load.or(expected);
                if let Some(call) = self.library_method(rt, recv, unchecked_recv.as_ref(), name, args, *name_span) {
                    e.kind = call;
                    let r = self.expr(e, expected);
                    strip_checked(e);
                    return r;
                }
                if name == "withLock"
                    && self.is_mutex(rt)
                    && let Some(call) = self.with_lock(recv, args, *name_span)
                {
                    e.kind = call;
                    return self.call(e, expected);
                }
                // `opt.map { .. }`, `opt.flatMap { .. }`: library functions.
                if rt.optional_inner().is_some()
                    && matches!(name.as_str(), "map" | "flatMap")
                    && matches!(args.as_slice(), [a] if a.label.is_none())
                    && let Some(r) = unchecked_recv.clone()
                {
                    let f = if name == "map" { "__tsOptionalMap" } else { "__tsOptionalFlatMap" };
                    let (span, nspan) = (e.span, *name_span);
                    let mut all = vec![Arg { label: None, value: r }];
                    all.append(args);
                    *e = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name(f.into(), nspan),
                            args: all,
                            target: CallTarget::Unresolved,
                        },
                        span,
                    );
                    return self.expr(e, expected);
                }
                if matches!(rt, Type::Existential(_)) {
                    let (name, nspan) = (name.clone(), *name_span);
                    self.note_member(rt, &name, Some(&labels), nspan);
                    let mut all = self.existential_methods(rt, &name, &labels)?;
                    // (One beyond the table may suit better.)
                    if !all.is_empty()
                        && self.has_opened(rt, &name, &labels)
                        && !all.iter().any(|s| self.check_args(&mut args.clone(), s).is_ok())
                    {
                        all.clear();
                    }
                    if all.is_empty() {
                        let Some(sig) = self.opened_member(rt, &name, Some(&labels), (args, expected), nspan)? else {
                            if self.any_sequence(rt)
                                && (SEQUENCE_METHODS.contains(&&*name) || ARRAY_SEQUENCE_METHODS.contains(&&*name))
                                && let Some(r) = unchecked_recv
                            {
                                // Of its elements, as an array.
                                **recv = collected(r);
                                return self.expr(e, expected);
                            }
                            return Err(self.no_existential_member(rt, &name, FuncKind::Normal, nspan));
                        };
                        let value = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, nspan));
                        *e = self.opened_with(&sig, value, &name, &labels, std::mem::take(args), e.span)?;
                        return Ok(e.ty);
                    }
                    let sig = match all.len() {
                        1 => all.remove(0),
                        _ => self.pick_overload(&name, args, all, expected, span)?,
                    };
                    self.check_args(args, &sig)?;
                    // (Its symbol says where it is in the table.)
                    let slot: usize = sig.symbol.parse().unwrap();
                    if self.existential_reqs(rt)?[slot].implicit {
                        self.implicit_requirement(rt, slot);
                    }
                    *target = CallTarget::Witness(slot);
                    e.ty = sig.ret;
                    return Ok(sig.ret);
                }
                // `raw.assumingMemoryBound(to: T.self)`,
                // `raw.bindMemory(to: T.self, capacity: n)`: a typed pointer
                // to memory C handed over.
                if rt.pointer_info().is_some_and(|(p, _)| p == Type::Void)
                    && matches!(name.as_str(), "assumingMemoryBound" | "bindMemory")
                {
                    let (name, nspan) = (name.clone(), *name_span);
                    let mutable = rt.pointer_info().is_some_and(|(_, m)| m);
                    let want: &[Option<&str>] =
                        if name == "bindMemory" { &[Some("to"), Some("capacity")] } else { &[Some("to")] };
                    expect_args(&name, args, want, span)?;
                    let tr = type_refs::type_in_self(&args[0].value);
                    let Some(tr) = tr else {
                        return Err(Diagnostic::error(args[0].value.span, "expected a type, as in 'UInt8.self'"));
                    };
                    let t = self.resolve_type(&tr)?;
                    if !is_c_scalar(t) && t.pointer_info().is_none() && !self.is_c_struct(t) {
                        return Err(Diagnostic::error(
                            nspan,
                            format!(
                                "pointers to '{t}' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)"
                            ),
                        ));
                    }
                    if let Type::Struct(_) = t {
                        self.pointer_structs.push((t, nspan));
                    }
                    if let Some(c) = args.get_mut(1) {
                        self.expr(&mut c.value, Some(Type::Int))?;
                        self.convert(&mut c.value, Type::Int)?;
                    }
                    args.clear();
                    *target = CallTarget::Builtin("Ptr.fromRaw".into());
                    let ret = Type::pointer(t, mutable);
                    e.ty = ret;
                    return Ok(ret);
                }
                if let Some((pt, mutable)) = rt.pointer_info()
                    && pt != Type::Void
                {
                    let (name, nspan) = (name.clone(), *name_span);
                    let (want, params, ret): (&[Option<&str>], Vec<Type>, Type) = match name.as_str() {
                        "deallocate" => (&[], vec![], Type::Void),
                        "advanced" => (&[Some("by")], vec![Type::Int], rt),
                        "initialize" if mutable && args.len() == 2 => {
                            (&[Some("repeating"), Some("count")], vec![pt, Type::Int], Type::Void)
                        }
                        "initialize" if mutable => (&[Some("to")], vec![pt], Type::Void),
                        _ => {
                            return Err(Diagnostic::error(
                                nspan,
                                format!("value of type '{rt}' has no member '{name}'"),
                            ));
                        }
                    };
                    expect_args(&name, args, want, span)?;
                    for (a, t) in args.iter_mut().zip(params) {
                        self.expr(&mut a.value, Some(t))?;
                        self.convert(&mut a.value, t)?;
                    }
                    let op = if name == "initialize" && args.len() == 1 { "initializeTo" } else { name.as_str() };
                    *target = CallTarget::Builtin(format!("Ptr.{op}"));
                    e.ty = ret;
                    return Ok(ret);
                }
                if rt == Type::Character {
                    let (name, nspan) = (name.clone(), *name_span);
                    if !matches!(name.as_str(), "uppercased" | "lowercased") {
                        return Err(Diagnostic::error(
                            nspan,
                            format!("value of type 'Character' has no member '{name}'"),
                        ));
                    }
                    expect_args(&name, args, &[], span)?;
                    // (The built-in ones only know ASCII.)
                    if let Some(recv) = unchecked_recv.filter(|_| !stdlib::is_library(nspan)) {
                        let call = |f: &str, value, at| {
                            let args = vec![Arg { label: None, value }];
                            let callee = Callee::Name(f.to_string(), nspan);
                            Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, at)
                        };
                        let text = call("String", recv, span);
                        *e = call(&format!("__Text_{name}"), text, span);
                        return self.expr(e, expected);
                    }
                    *target = CallTarget::Builtin(format!("String.{name}"));
                    e.ty = Type::String;
                    return Ok(Type::String);
                }
                if rt == Type::String {
                    let (name, nspan) = (name.clone(), *name_span);
                    // Library functions taking the string first.
                    let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                    let library = match (name.as_str(), labels.as_slice()) {
                        // (The built-in ones only know ASCII.)
                        ("uppercased", []) if !stdlib::is_library(nspan) => Some("__Text_uppercased"),
                        ("lowercased", []) if !stdlib::is_library(nspan) => Some("__Text_lowercased"),
                        ("dropFirst", [] | [None]) => Some("__tsStrDropFirst"),
                        ("dropLast", [] | [None]) => Some("__tsStrDropLast"),
                        ("prefix", [None]) => Some("__tsStrPrefix"),
                        ("suffix", [None]) => Some("__tsStrSuffix"),
                        ("starts", [Some("with")]) => Some("__tsStrStarts"),
                        ("index", [Some("after")]) => Some("__tsStrIndexAfter"),
                        ("index", [Some("before")]) => Some("__tsStrIndexBefore"),
                        ("index", [None, Some("offsetBy")]) => Some("__tsStrIndexOffset"),
                        ("index", [None, Some("offsetBy"), Some("limitedBy")]) => Some("__tsStrIndexOffsetLimited"),
                        ("distance", [Some("from"), Some("to")]) => Some("__tsStrDistance"),
                        ("firstIndex", [Some("of")]) => Some("__tsStrFirstIndexOf"),
                        ("firstIndex", [Some("where")]) => Some("__tsStrFirstIndexWhere"),
                        ("firstIndex", [None]) if matches!(args[0].value.kind, ExprKind::Closure(_)) => {
                            args[0].label = Some("where".into());
                            Some("__tsStrFirstIndexWhere")
                        }
                        ("lastIndex", [Some("of")]) => Some("__tsStrLastIndexOf"),
                        ("prefix", [Some("upTo")]) => Some("__tsStrPrefixUpTo"),
                        ("prefix", [Some("through")]) => Some("__tsStrPrefixThrough"),
                        ("suffix", [Some("from")]) => Some("__tsStrSuffixFrom"),
                        ("replacing", [None, Some("with")]) => Some("__tsStrReplacing"),
                        ("trimmingCharacters", [Some("in")]) if self.foundation => Some("__tsStrTrimming"),
                        ("replacingOccurrences", [Some("of"), Some("with")]) if self.foundation => {
                            Some("__tsStrReplacingOccurrences")
                        }
                        ("components", [Some("separatedBy")])
                            if self.foundation && matches!(args[0].value.kind, ExprKind::ArrayLit(_)) =>
                        {
                            Some("__tsStrComponentsSet")
                        }
                        ("components", [Some("separatedBy")]) if self.foundation => Some("__tsStrComponents"),
                        ("split", [Some("separator"), ..]) => Some("__tsStrSplit"),
                        ("split", [.., Some("whereSeparator")]) => Some("__tsStrSplitWhere"),
                        ("split", [.., None])
                            if matches!(args.last().map(|a| &a.value.kind), Some(ExprKind::Closure(_))) =>
                        {
                            if let Some(a) = args.last_mut() {
                                a.label = Some("whereSeparator".into());
                            }
                            Some("__tsStrSplitWhere")
                        }
                        _ => None,
                    };
                    if let Some(f) = library
                        && let Some(recv) = unchecked_recv
                    {
                        let span = e.span;
                        let mut all = vec![Arg { label: None, value: recv }];
                        all.append(args);
                        *e = Expr::new(
                            ExprKind::Call {
                                callee: Callee::Name(f.into(), nspan),
                                args: all,
                                target: CallTarget::Unresolved,
                            },
                            span,
                        );
                        return self.expr(e, expected);
                    }
                    let chars = Type::array(Type::Character);
                    let (want, ret, arg): (&[Option<&str>], Type, Type) = match name.as_str() {
                        "hasPrefix" | "hasSuffix" => (&[None], Type::Bool, Type::String),
                        "uppercased" | "lowercased" => (&[], Type::String, Type::String),
                        "contains" => (&[None], Type::Bool, Type::String),
                        "append" => (&[None], Type::Void, Type::String),
                        "reversed" => (&[], chars, Type::String),
                        _ => {
                            return Err(Diagnostic::error(
                                nspan,
                                format!("value of type 'String' has no member '{name}'"),
                            ));
                        }
                    };
                    let want: &[Option<&str>] =
                        if name == "append" && args.len() == 1 && args[0].label.as_deref() == Some("contentsOf") {
                            &[Some("contentsOf")]
                        } else {
                            want
                        };
                    expect_args(&name, args, want, span)?;
                    if name == "append" {
                        self.check_assignable(recv, "use mutating member on immutable")?;
                    }
                    for a in args.iter_mut() {
                        // A Character argument is used as a one-character string.
                        self.expr(&mut a.value, Some(arg))?;
                        self.substring_text(&mut a.value)?;
                        let t = a.value.ty;
                        if t != Type::Character {
                            self.convert(&mut a.value, arg)?;
                        }
                    }
                    *target = CallTarget::Builtin(format!("String.{name}"));
                    e.ty = ret;
                    return Ok(ret);
                }
                if let Some((k, v)) = rt.dict_types() {
                    let (name, nspan) = (name.clone(), *name_span);
                    let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                    let (op, params, ret): (&str, Vec<Type>, Type) = match (name.as_str(), labels.as_slice()) {
                        ("removeValue", [Some("forKey")]) => ("removeValue", vec![k], Type::optional(v)),
                        ("updateValue", [None, Some("forKey")]) => ("updateValue", vec![v, k], Type::optional(v)),
                        ("removeAll", []) => ("removeAll", vec![], Type::Void),
                        // `d.mapValues { .. }`, `d.filter { .. }`: library functions.
                        ("mapValues" | "compactMapValues" | "filter", [None]) if unchecked_recv.is_some() => {
                            let span = e.span;
                            let f = match name.as_str() {
                                "mapValues" => "__tsDictMapValues",
                                "compactMapValues" => "__tsDictCompactMapValues",
                                _ => "__tsDictFilter",
                            };
                            let mut new_args = vec![Arg { label: None, value: unchecked_recv.unwrap() }];
                            new_args.append(args);
                            *e = Expr::new(
                                ExprKind::Call {
                                    callee: Callee::Name(f.into(), nspan),
                                    args: new_args,
                                    target: CallTarget::Unresolved,
                                },
                                span,
                            );
                            return self.expr(e, expected);
                        }
                        // Sequence methods: over the `(key:, value:)` pairs.
                        (
                            "sorted" | "map" | "compactMap" | "flatMap" | "forEach" | "contains" | "first" | "reduce"
                            | "min" | "max" | "allSatisfy",
                            _,
                        ) if !(name == "contains" && labels.is_empty()) && unchecked_recv.is_some() => {
                            let span = recv.span;
                            let unchecked_recv = unchecked_recv.unwrap();
                            **recv = Expr::new(
                                ExprKind::Call {
                                    callee: Callee::Name("__tsDictPairs".into(), span),
                                    args: vec![Arg { label: None, value: unchecked_recv }],
                                    target: CallTarget::Unresolved,
                                },
                                span,
                            );
                            return self.expr(e, expected);
                        }
                        _ => {
                            return Err(Diagnostic::error(
                                nspan,
                                format!("value of type '{rt}' has no member '{name}'"),
                            ));
                        }
                    };
                    self.check_assignable(recv, "use mutating member on immutable")?;
                    for (a, want) in args.iter_mut().zip(params) {
                        self.expr(&mut a.value, Some(want))?;
                        self.convert(&mut a.value, want)?;
                    }
                    *target = CallTarget::Builtin(format!("Dict.{op}"));
                    e.ty = ret;
                    return Ok(ret);
                }
                // `xs.removeFirst(k)`, `xs.removeLast(k)`: library functions
                // taking the array `inout`.
                if rt.array_elem().is_some()
                    && matches!(name.as_str(), "removeFirst" | "removeLast")
                    && matches!(args.as_slice(), [a] if a.label.is_none())
                    && let Some(r) = unchecked_recv.clone()
                {
                    let f = if name == "removeFirst" { "__tsArrayRemoveFirstN" } else { "__tsArrayRemoveLastN" };
                    let (rspan, nspan) = (r.span, *name_span);
                    let k = args.remove(0);
                    *args = vec![Arg { label: None, value: Expr::new(ExprKind::InOut(Box::new(r)), rspan) }, k];
                    *callee = Callee::Name(f.into(), nspan);
                    return self.expr(e, expected);
                }
                if rt.array_elem().is_some() {
                    let (name, nspan) = (name.clone(), *name_span);
                    let (op, ret) = self.array_method(recv, &name, nspan, args, span, rt, expected)?;
                    *target = CallTarget::Builtin(op);
                    e.ty = ret;
                    return Ok(ret);
                }
                if rt == Type::Bool
                    && name == "toggle"
                    && args.is_empty()
                    && let Some(r) = unchecked_recv.clone()
                {
                    self.check_assignable(recv, "use mutating member on immutable")?;
                    let rspan = r.span;
                    *args = vec![Arg { label: None, value: Expr::new(ExprKind::InOut(Box::new(r)), rspan) }];
                    *callee = Callee::Name("__tsToggle".into(), *name_span);
                    return self.expr(e, expected);
                }
                // Number methods from the library, taking the number first.
                let arg_labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                let library = match (rt, name.as_str(), arg_labels.as_slice()) {
                    (Type::Double, "rounded", []) => Some("__tsRounded"),
                    (Type::Double, "rounded", [None]) => Some("__tsRoundedBy"),
                    (Type::Double, "squareRoot", []) => Some("__tsSquareRoot"),
                    (Type::Double, "truncatingRemainder", [Some("dividingBy")]) => Some("__tsTruncatingRemainder"),
                    (Type::Int, "isMultiple", [Some("of")]) => Some("__tsIsMultiple"),
                    (Type::Int, "signum", []) => Some("__tsSignum"),
                    (Type::Int, "quotientAndRemainder", [Some("dividingBy")]) => Some("__tsQuotientAndRemainder"),
                    _ => None,
                };
                if let Some(f) = library {
                    let span = e.span;
                    let whole = unchecked_recv.is_some();
                    let recv = unchecked_recv.unwrap_or_else(|| {
                        opening::checked(std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span)), rt)
                    });
                    let nspan = *name_span;
                    let mut all = vec![Arg { label: None, value: recv }];
                    all.append(args);
                    *e = Expr::new(
                        ExprKind::Call {
                            callee: Callee::Name(f.into(), nspan),
                            args: all,
                            target: CallTarget::Unresolved,
                        },
                        span,
                    );
                    let t = self.expr(e, expected)?;
                    if !whole {
                        strip_checked(e);
                    }
                    return Ok(t);
                }
                let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = rt else {
                    if rt.optional_inner().is_some() {
                        return Err(Diagnostic::error(
                            *name_span,
                            format!("value of optional type '{rt}' must be unwrapped to refer to member '{name}'"),
                        ));
                    }
                    return Err(Diagnostic::error(*name_span, format!("value of type '{rt}' has no member '{name}'")));
                };
                return self.member_call(e, id, expected);
            }
            Callee::Value(f) => {
                if args.is_empty()
                    && let Some(t) = expected
                {
                    self.made_by_closure(f, t);
                }
                // `{ $0 * $0 }(3)`
                if let Some(names) = crate::closure_types::untyped(f)
                    && names.len() == args.len()
                {
                    let mut types = Vec::new();
                    for a in args.iter() {
                        let t = self.expr(&mut a.value.clone(), None)?;
                        types.push(self.written(t, a.value.span));
                    }
                    crate::closure_types::write(f, names, types);
                }
                // `{ ... }()` is gone after the call.
                self.nonescaping_arg = matches!(f.kind, ExprKind::Closure(_));
                let ft = self.unwrapped(f, None);
                self.nonescaping_arg = false;
                let ft = ft?;
                if ft.func_parts().is_none() {
                    return Err(Diagnostic::error(f.span, format!("cannot call value of non-function type '{ft}'")));
                }
                let r = self.closure_args(args, ft, span)?;
                *target = CallTarget::Closure;
                e.ty = r;
                return Ok(r);
            }
            Callee::Type(tr) => {
                if unbound::is_partly_given(tr) {
                    self.partly_given(e)?;
                    return self.expr(e, expected);
                }
                let t = self.resolve_value_type(tr)?;
                if let Type::Struct(id) | Type::Class(id) | Type::Enum(id) = t {
                    let n = self.struct_info(id).name.clone();
                    let sp = tr.span;
                    // `Set<Int>(1...3)`: `Set(1...3)`, of that type.
                    if self.set_element(t).is_some()
                        && let [only] = args.as_slice()
                        && only.label.is_none()
                        && !matches!(only.value.kind, ExprKind::ArrayLit(_))
                        && self.expr(&mut only.value.clone(), None).is_ok_and(|t| t.array_elem().is_none())
                    {
                        *callee = Callee::Name("Set".into(), sp);
                        let r = self.call(e, Some(t))?;
                        return if r == t { Ok(t) } else { Err(mismatch(span, r, t)) };
                    }
                    *callee = Callee::Name(n, sp);
                    return self.call(e, expected);
                }
                if let Some(id) = self.extension_init(t, args, tr.span)? {
                    *callee = Callee::Name(self.struct_info(id).name.clone(), tr.span);
                    return self.call(e, expected);
                }
                if let Some(f) = self.library_type_init(t, args)
                    && let Some(f) = self.number_init(f, args)
                {
                    *callee = Callee::Name(f, tr.span);
                    return self.call(e, Some(t));
                }
                if t.dict_types().is_some() {
                    if !args.is_empty() {
                        return Err(Diagnostic::error(span, format!("no '{t}' initializer matches this call"))
                            .with_note("dictionaries are created with '[:]' or '[K: V]()'"));
                    }
                    *target = CallTarget::Builtin("Dict.empty".into());
                    e.ty = t;
                    return Ok(t);
                }
                if is_known_name(&t.to_string()) {
                    *callee = Callee::Name(t.to_string(), tr.span);
                    return self.call(e, expected);
                }
                // `Optional<Int>(3)`
                if t.optional_inner().is_some() && matches!(&args[..], [a] if a.label.is_none()) {
                    *callee = Callee::Name("__tsOptional".into(), tr.span);
                    return self.call(e, Some(t));
                }
                // `Point(x: 1, y: 2)` of a tuple type.
                if t.tuple_elems().is_some_and(|all| all.len() == args.len() && args.len() > 1) {
                    let ty = tr.clone();
                    let all = std::mem::take(args).into_iter().map(|a| (a.label, a.value)).collect();
                    let value = Box::new(Expr::new(ExprKind::Tuple(all), span));
                    *e = Expr::new(ExprKind::Cast { value, kind: CastKind::As, ty, target: Type::Unknown }, span);
                    return self.expr(e, expected);
                }
                if t.array_elem().is_none() {
                    return Err(Diagnostic::error(tr.span, format!("type '{t}' has no initializers here")));
                }
                // `[Int](1...3)`: `Array(1...3)`, of that type.
                if let [Arg { label: None, .. }] = args.as_slice() {
                    let at = tr.span;
                    *callee = Callee::Name("Array".into(), at);
                    let r = self.call(e, Some(t))?;
                    return if r == t { Ok(t) } else { Err(mismatch(span, r, t)) };
                }
                let op = self.array_init(args, t, false, span)?;
                *target = CallTarget::Builtin(op);
                e.ty = t;
                return Ok(t);
            }
            Callee::Name(name, name_span) => (name.clone(), *name_span),
        };
        // `a..<b`: a range of what one of the bounds is, whichever isn't
        // written out.
        if name == "__tsRange" || name == "__tsClosedRange" {
            self.range_bounds(args, expected);
        }

        // `Set(1...5)`, `Set("abc")`: the set of a sequence's elements.
        if name == "Set"
            && self.lookup(&name).is_none()
            && matches!(self.generic_types.get("Set"), Some(Item::Struct(d)) if stdlib::is_library(d.name_span))
            && let [a] = args.as_mut_slice()
            && a.label.is_none()
            && !matches!(a.value.kind, ExprKind::ArrayLit(_))
            // Already wrapped (an error inside `Array(...)` must not wrap again).
            && !matches!(&a.value.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "Array")
            && !(plain_expr(&a.value)
                && self.expr(&mut a.value.clone(), None).ok().and_then(Type::array_elem).is_some())
        {
            let wanted = expected.and_then(|t| self.set_element(t.without_optionals()));
            self.range_of(wanted, &mut a.value);
            let span = a.value.span;
            let value = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, span));
            a.value = Expr::new(
                ExprKind::Call {
                    callee: Callee::Name("Array".into(), span),
                    args: vec![Arg { label: None, value }],
                    target: CallTarget::Unresolved,
                },
                span,
            );
            return self.call(e, expected);
        }
        // `max(a, b, c)`: `max(max(a, b), c)`.
        if matches!(name.as_str(), "max" | "min")
            && self.lookup(&name).is_none()
            && args.len() > 2
            && args.iter().all(|a| a.label.is_none())
        {
            let rest = args.split_off(2);
            let first = std::mem::take(args);
            let inner = Expr::new(
                ExprKind::Call {
                    callee: Callee::Name(name.clone(), name_span),
                    args: first,
                    target: CallTarget::Unresolved,
                },
                span,
            );
            args.push(Arg { label: None, value: inner });
            args.extend(rest);
            return self.call(e, expected);
        }
        // `Int(bitPattern: pointer)`: the address.
        if matches!(name.as_str(), "Int" | "UInt")
            && self.lookup(&name).is_none()
            && let [a] = args.as_mut_slice()
            && a.label.as_deref() == Some("bitPattern")
            && plain_expr(&a.value)
            && self.expr(&mut a.value.clone(), None).is_ok_and(|t| t.pointer_info().is_some())
        {
            self.expr(&mut a.value, None)?;
            *target = CallTarget::Builtin("Ptr.bits".into());
            let t = if name == "Int" { Type::Int } else { Type::UInt };
            e.ty = t;
            return Ok(t);
        }
        // `Double(bitPattern: u)`: a library function.
        if name == "Double"
            && self.lookup(&name).is_none()
            && matches!(args.as_slice(), [a] if a.label.as_deref() == Some("bitPattern"))
        {
            args[0].label = None;
            *callee = Callee::Name("__tsDoubleFromBitPattern".into(), name_span);
            return self.call(e, expected);
        }
        // `max(a, b)` of other `Comparable` values (strings, user types).
        if matches!(name.as_str(), "max" | "min")
            && self.lookup(&name).is_none()
            && args.len() == 2
            && args.iter().all(|a| a.label.is_none() && (plain_expr(&a.value) || is_implicit_member(&a.value)))
            && match args.iter().find(|a| !is_implicit_member(&a.value)) {
                Some(a) => self.expr(&mut a.value.clone(), None).ok(),
                None => expected,
            }
            .is_some_and(|t| !t.is_numeric() && t != Type::Nil)
        {
            if is_implicit_member(&args[0].value) && is_implicit_member(&args[1].value) {
                let mut first = args[0].value.clone();
                let t = self.expr(&mut first, expected.map(|t| t.optional_inner().unwrap_or(t)))?;
                let span = first.span;
                args[0].value = Expr::new(ExprKind::Checked(Box::new(first)), span);
                args[0].value.ty = t;
            }
            let f = if name == "max" { "__tsMaxComparable" } else { "__tsMinComparable" };
            *callee = Callee::Name(f.into(), name_span);
            return self.call(e, expected);
        }
        // `abs(x)` of a number type of the program.
        if name == "abs"
            && self.lookup(&name).is_none()
            && let [Arg { label: None, value }] = args.as_mut_slice()
            && plain_expr(value)
            && self
                .expr(&mut value.clone(), None)
                .is_ok_and(|t| !t.is_numeric() && self.conforms_to(t, "SignedNumeric"))
        {
            let value = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
            e.kind = ExprKind::Member(Box::new(value), "magnitude".into(), name_span);
            return self.expr(e, expected);
        }
        // `UInt8(clamping: x)`: the nearest representable value.
        if let Some(target) = Type::numeric_by_name(&name)
            && target.is_integer()
            && self.lookup(&name).is_none()
            && let [a] = args.as_mut_slice()
            && a.label.as_deref() == Some("clamping")
        {
            let st = self.expr(&mut a.value, None)?;
            let Some((_, signed)) = st.int_info() else {
                return Err(Diagnostic::error(
                    a.value.span,
                    format!("'{name}(clamping:)' requires an integer, found '{st}'"),
                ));
            };
            let (bits, tsigned) = target.int_info().unwrap();
            let vspan = a.value.span;
            let inner = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, vspan));
            let mut checked = Expr::new(ExprKind::Checked(Box::new(inner)), vspan);
            checked.ty = st;
            let int = |v: i128| Expr::new(ExprKind::Int(v as _), vspan);
            let call = |f: &str, args: Vec<Arg>| {
                Expr::new(
                    ExprKind::Call { callee: Callee::Name(f.into(), vspan), args, target: CallTarget::Unresolved },
                    vspan,
                )
            };
            let arg = |v: Expr| Arg { label: None, value: v };
            let widen = |t: &str, v: Expr| call(t, vec![Arg { label: Some("truncatingIfNeeded".into()), value: v }]);
            let max: i128 = if tsigned { (1i128 << (bits - 1)) - 1 } else { (1i128 << bits) - 1 };
            let clamped = if signed {
                let lo = if tsigned { -(1i128 << (bits - 1)) } else { 0 };
                let hi = max.min(i64::MAX as i128);
                call("__tsClampSigned", vec![arg(widen("Int", checked)), arg(int(lo)), arg(int(hi))])
            } else {
                call("__tsClampUnsigned", vec![arg(widen("UInt64", checked)), arg(int(max))])
            };
            a.label = Some("truncatingIfNeeded".into());
            a.value = clamped;
            let r = self.call(e, expected);
            strip_checked(e);
            return r;
        }
        // `String(n, radix: 16)`: a library function.
        if name == "String"
            && self.lookup(&name).is_none()
            && matches!(args.as_slice(), [a, b, ..] if a.label.is_none() && b.label.as_deref() == Some("radix"))
            && !self.own_radix(&args[0].value)
        {
            *callee = Callee::Name("__tsRadixString".into(), name_span);
            return self.call(e, expected);
        }
        // `Array(twice: 1)`, an extension's initializer.
        if let Some(t) = self.inferred_extension_init(&name, args, expected, name_span)?
            && let Some(id) = self.extended(t)
        {
            *callee = Callee::Name(self.struct_info(id).name.clone(), name_span);
            return self.call(e, expected);
        }
        // `Array("abc")` (the characters) or `Array(xs)` (a copy). The
        // library's generic code for sequences gets arrays, too.
        let collects = name == "__tsCollect"
            && matches!(args.as_slice(), [a] if plain_expr(&a.value)
                && self.expr(&mut a.value.clone(), None).is_ok_and(|t| builtin_element(t).is_some_and(|_| t.dict_types().is_none())));
        let name = if collects { "Array".to_string() } else { name };
        if name == "Array" && self.lookup(&name).is_none() && args.len() == 1 && args[0].label.is_none() {
            self.range_of(expected.and_then(|t| t.without_optionals().array_elem()), &mut args[0].value);
            if self.is_sequence(&args[0].value, None) {
                *callee = Callee::Name("__tsCollect".into(), name_span);
                return self.call(e, expected);
            }
            let t = self.expr(&mut args[0].value, expected)?;
            if matches!(t, Type::Struct(id) | Type::Enum(id) | Type::Class(id) if self.sequence_iterator(id).is_some())
                || self.any_sequence(t)
                || t.dict_types().is_some()
            {
                // (A call with a closure, which was not tried above.)
                let inner = std::mem::replace(&mut args[0].value, Expr::new(ExprKind::Nil, span));
                let mut checked = Expr::new(ExprKind::Checked(Box::new(inner)), span);
                checked.ty = t;
                args[0].value = checked;
                *callee = Callee::Name("__tsCollect".into(), name_span);
                return self.call(e, expected);
            }
            let r = match t {
                Type::String => Type::array(Type::Character),
                _ if t.array_elem().is_some() => t,
                _ => return Err(Diagnostic::error(args[0].value.span, format!("cannot make an array from '{t}'"))),
            };
            *target = CallTarget::Builtin("Array.from".into());
            e.ty = r;
            return Ok(r);
        }
        // `Array(repeating:count:)`, with the element type from context or the value.
        if name == "Array" && self.lookup(&name).is_none() {
            let hint = expected.map(|t| t.optional_inner().unwrap_or(t)).filter(|t| t.array_elem().is_some());
            // The value is checked only once: that renames its variables.
            let mut checked = false;
            let t = match (hint, args.first_mut()) {
                (Some(t), _) => t,
                (None, Some(a)) if a.label.as_deref() == Some("repeating") => {
                    let et = self.value(&mut a.value, None)?;
                    if et == Type::Nil {
                        return Err(Diagnostic::error(a.value.span, "'nil' requires a contextual type"));
                    }
                    checked = true;
                    Type::array(et)
                }
                _ => {
                    return Err(Diagnostic::error(name_span, "generic parameter 'Element' could not be inferred")
                        .with_note("write the element type, as in '[Int]()'"));
                }
            };
            let op = self.array_init(args, t, checked, span)?;
            *target = CallTarget::Builtin(op);
            e.ty = t;
            return Ok(t);
        }

        // `Self(...)` inside a type.
        let name = match self.self_ctx.map(|c| c.0).or(self.static_ctx) {
            Some(id) if name == "Self" && self.lookup(&name).is_none() => {
                let info = self.struct_info(id);
                if info.builtin.is_some() {
                    *callee = match info.type_args {
                        Some(_) => Callee::Type(TypeRef { kind: TypeRefKind::Name(name), span: name_span }),
                        None => Callee::Name(info.name.clone(), name_span),
                    };
                    return self.call(e, expected);
                }
                self.dynamic_init = self.is_open_class(id);
                self.struct_info(id).name.clone()
            }
            _ => name,
        };

        let name = self.implicit_member_name(&name, Some(&labels), name_span.start).unwrap_or(name);
        // One whose getter is a method, as in `log("x")` with a `log` that a
        // `mutating get` gives.
        if self.getter_methods && self.local_func_symbol(&name, &labels).is_none() {
            let mut value = Expr::new(ExprKind::Name(name.clone()), name_span);
            self.rewrite_getter(&mut value);
            if !matches!(value.kind, ExprKind::Name(_)) {
                *callee = Callee::Value(Box::new(value));
                return self.expr(e, expected);
            }
        }
        // A variable or property of function type.
        let fn_valued = match self.lookup(&name) {
            Some(Resolved::Var(v)) => v.ty.func_parts().is_some() || self.implicit_function(v.ty, None, &v.unique),
            Some(Resolved::SelfField) => {
                let id = self.self_ctx.unwrap().0;
                let field = self.struct_info(id).field(&name);
                field.is_some_and(|(_, f)| f.ty.func_parts().is_some() || self.implicit_function(f.ty, Some(id), &name))
            }
            _ => false,
        };
        if fn_valued {
            *callee = Callee::Value(Box::new(Expr::new(ExprKind::Name(name), name_span)));
            return self.call(e, expected);
        }

        // A local function shadows everything else.
        self.fill_local_defaults(&name, args, &mut labels);
        if let Some(symbol) = self.local_func_symbol(&name, &labels) {
            let sig = self.all_sigs[&symbol].clone();
            self.check_args(args, &sig)?;
            self.capture_for_call(&symbol, name_span)?;
            *target = CallTarget::Func(symbol);
            e.ty = sig.ret;
            return Ok(sig.ret);
        }

        // The built-in methods of an extended type, by themselves. (`max(a,
        // b)` stays the function.)
        let filters = name == "filter" && expected.is_some_and(|t| t.without_optionals().array_elem().is_some());
        if self.self_ctx.is_some_and(|(id, _)| {
            filters && self.filters_to_itself(Type::Struct(id))
                || self.is_builtin_method(id, &name)
                || self.is_sequence_method(id, &name, args)
                || self.is_library_method(id, &name)
        }) && !(matches!(name.as_str(), "min" | "max") && args.len() > 1)
        {
            *callee = Callee::Method(Box::new(Expr::new(ExprKind::SelfRef, name_span)), name, name_span);
            return self.call(e, expected);
        }

        // Unqualified static method inside a static context.
        if let Some(id) = self.static_ctx {
            self.fill_member_defaults(id, &member_key(FuncKind::Static, &name), args, &mut labels);
        }
        if let Some((id, _)) = self.self_ctx {
            self.fill_member_defaults(id, &name, args, &mut labels);
        }
        // Generic methods: `f(x)` is `self.f(x)` (or `T.f(x)` in a static
        // context), which instantiates them.
        let generic_self = match self.self_ctx {
            Some((id, _)) => self.takes_generic(&(id, name.clone(), labels.clone()), args, expected, span),
            None => false,
        };
        let generic_static = match self.static_ctx {
            Some(id) => {
                self.takes_generic(&(id, member_key(FuncKind::Static, &name), labels.clone()), args, expected, span)
            }
            None => false,
        };
        if generic_self || generic_static {
            let recv = match self.static_ctx.filter(|_| generic_static) {
                Some(id) => ExprKind::Name(self.struct_info(id).name.clone()),
                None => ExprKind::SelfRef,
            };
            *callee = Callee::Method(Box::new(Expr::new(recv, name_span)), name, name_span);
            return self.call(e, expected);
        }
        if let Some(id) = self.static_ctx
            && let Some(sig) = self.methods.get(&(id, member_key(FuncKind::Static, &name), labels.clone())).cloned()
        {
            let sig =
                self.overload(&(id, member_key(FuncKind::Static, &name), labels.clone()), sig, args, expected, span)?;
            self.check_args(args, &sig)?;
            *target = CallTarget::Func(sig.symbol.clone());
            e.ty = sig.ret;
            return Ok(sig.ret);
        }

        // Implicit `self.method(...)` inside a method.
        if let Some((id, in_mutating)) = self.self_ctx
            && let Some(sig) = self.methods.get(&(id, name.clone(), labels.clone())).cloned()
        {
            let sig = self.overload(&(id, name.clone(), labels.clone()), sig, args, expected, span)?;
            let mutating = sig.owner.unwrap().1;
            if (mutating || self.nc_mutating.contains(&sig.symbol)) && !in_mutating {
                return Err(Diagnostic::error(
                    name_span,
                    "cannot use mutating member on immutable value: 'self' is immutable",
                )
                .with_note("mark method 'mutating' to make 'self' mutable"));
            }
            self.check_args(args, &sig)?;
            self.check_self_set(Some(("method call", &name)), name_span)?;
            // Checked like an explicit `self` (a closure captures it).
            let mut recv = Expr::new(ExprKind::SelfRef, name_span);
            self.expr(&mut recv, None)?;
            if mutating || self.nc_mutating.contains(&sig.symbol) {
                receiver_overlap(&recv, args)?;
            }
            *callee = Callee::Method(Box::new(recv), name, name_span);
            *target = CallTarget::Method { symbol: sig.symbol.clone(), mutating };
            e.ty = sig.ret;
            return Ok(sig.ret);
        }

        // `Stack(items: [1])`: a generic type's arguments come from context
        // or from the initializer's arguments.
        let name = if self.generic_types.contains_key(&name) && self.lookup(&name).is_none() {
            let t = self.infer_generic_init(&name, args, &labels, expected, name_span)?;
            let id = match t {
                Type::Struct(id) | Type::Class(id) | Type::Enum(id) => id,
                _ => unreachable!(),
            };
            self.struct_info(id).name.clone()
        } else {
            name
        };

        // Memberwise initializer.
        if let Some(&id) = self.struct_ids.get(&name)
            && (self.struct_info(id).builtin.is_none() || self.is_extension_init(id, args, name_span))
        {
            let info = self.struct_info(id).clone();
            if info.is_enum
                && let Some(rt) = info.raw_type
                && args.len() == 1
                && args[0].label.as_deref() == Some("rawValue")
            {
                self.expr(&mut args[0].value, Some(rt))?;
                self.convert(&mut args[0].value, rt)?;
                *target = CallTarget::RawInit(id);
                e.ty = Type::optional(Type::Enum(id));
                return Ok(e.ty);
            }
            // Custom initializers replace the memberwise one.
            let inits: Vec<FuncSig> = self
                .methods
                .iter()
                .filter(|((sid, k, _), _)| *sid == id && is_named(k, "init"))
                .map(|(_, s)| s.clone())
                .collect();
            let base = info.type_args.as_ref().map_or(&info.name, |a| &a.0);
            let keeps_memberwise = !info.is_class && !self.own_init.contains(base);
            // `S(x: 1)` with a `lazy var x`.
            for (a, l) in args.iter_mut().zip(&mut labels).filter(|_| keeps_memberwise) {
                let hidden = l.as_ref().map(|n| format!("{LAZY}{n}"));
                if hidden.as_ref().is_some_and(|n| info.field(n).is_some()) {
                    a.label.clone_from(&hidden);
                    *l = hidden;
                }
            }
            let real = self.init_name(id, &labels, name_span.start);
            let direct = std::mem::take(&mut self.direct_init) || self.in_factory;
            // (`Box<T>` of such a type has a marked name too.)
            let stands_in = info.superclass.is_some() && info.type_args.is_none() && standins::is_stand_in(&info.name);
            let dynamic = (std::mem::take(&mut self.dynamic_init) || stands_in) && !self.in_factory;
            if !direct
                && self.calls_failable(id, args, &labels, &inits)
                && !self.picks_plain_init(id, args, &labels, expected, span)
            {
                if let Some(sig) = inits.iter().find(|s| dynamic && s.labels == labels) {
                    self.check_dynamic_init(id, sig, name_span)?;
                }
                let base = Expr::new(ExprKind::Name(info.name.clone()), name_span);
                *callee = Callee::Method(Box::new(base), FAILABLE.into(), name_span);
                return self.call(e, expected);
            }
            // `S()` is the initializer that a struct has by itself before
            // one whose arguments can all be left out.
            let plain = args.is_empty()
                && keeps_memberwise
                && !info.is_enum
                && info.fields.iter().all(|f| f.has_default || f.mutable && f.ty.optional_inner().is_some());
            if !plain {
                self.fill_member_defaults(id, &real, args, &mut labels);
            }
            self.opens_init = !dynamic && !direct;
            let generic = self.generic_init_call(id, args, &labels, expected, span);
            self.opens_init = false;
            if let Some(sig) = generic? {
                if dynamic {
                    self.check_dynamic_init(id, &sig, name_span)?;
                }
                self.check_args(args, &sig)?;
                *target = CallTarget::Func(sig.symbol.clone());
                e.ty = sig.ret;
                return Ok(e.ty);
            }
            let memberwise = keeps_memberwise
                && labels.iter().all(|l| info.fields.iter().any(|f| Some(f.name.as_str()) == l.as_deref()));
            if !memberwise
                && !inits.iter().any(|s| s.labels == labels)
                && let Some(d) = self.unmet_init(self.nominal_type(id), &labels, name_span)
            {
                return Err(d);
            }
            let has_own = !inits.is_empty() || self.own_init.contains(base);
            if has_own && !(keeps_memberwise && !inits.iter().any(|s| s.labels == labels)) {
                let Some(sig) = inits.iter().filter(|s| s.labels == labels).min_by_key(|s| s.name != real) else {
                    let mut d = Diagnostic::error(
                        span,
                        format!("no '{name}' initializer accepts the argument labels '({})'", labels_str(&labels)),
                    );
                    let mut cands: Vec<String> =
                        inits.iter().map(|s| format!("{name}({})", labels_str(&s.labels))).collect();
                    for f in self.generic_members(id, "init") {
                        cands.push(format!("{name}({})", labels_str(&param_labels(f))));
                    }
                    cands.sort();
                    cands.dedup();
                    for c in cands {
                        d = d.with_note(format!("found candidate '{c}'"));
                    }
                    return Err(d);
                };
                let sig = self.overload(&(id, sig.name.clone(), labels.clone()), sig.clone(), args, expected, span)?;
                if dynamic {
                    self.check_dynamic_init(id, &sig, name_span)?;
                }
                self.check_args(args, &sig)?;
                *target = CallTarget::Func(sig.symbol.clone());
                e.ty = sig.ret;
                return Ok(e.ty);
            }
            if info.is_class {
                return Err(Diagnostic::error(
                    name_span,
                    format!("'{name}' cannot be constructed because it has no accessible initializers"),
                )
                .with_note("its superclass has none that this class can use"));
            }
            if info.is_enum {
                return Err(Diagnostic::error(
                    name_span,
                    format!("'{name}' cannot be constructed because it has no accessible initializers"),
                )
                .with_note(format!("create a value with a case, like '{name}.someCase'")));
            }
            let mut mapping = Vec::new();
            let mut next = 0;
            for f in &info.fields {
                if !f.mutable && f.has_default {
                    mapping.push(None);
                    continue;
                }
                if next + 1 == args.len() && is_trailing_closure(&args[next]) && f.ty.func_parts().is_some() {
                    args[next].label = Some(f.name.clone());
                }
                if next < args.len() && args[next].label.as_deref() == Some(f.name.as_str()) {
                    self.expr(&mut args[next].value, Some(f.ty))?;
                    self.convert(&mut args[next].value, f.ty)?;
                    mapping.push(Some(next));
                    next += 1;
                } else if f.has_default {
                    mapping.push(None);
                } else {
                    let init_labels: Vec<Option<String>> = info
                        .fields
                        .iter()
                        .filter(|f| f.mutable || !f.has_default)
                        .map(|f| Some(f.name.clone()))
                        .collect();
                    let note = format!("the memberwise initializer is '{}({})'", info.name, labels_str(&init_labels));
                    let d = match args.get(next) {
                        Some(a) => Diagnostic::error(
                            a.value.span,
                            format!(
                                "incorrect argument label in call (have '{}:', expected '{}:')",
                                a.label.as_deref().unwrap_or("_"),
                                f.name
                            ),
                        ),
                        None => Diagnostic::error(span, format!("missing argument for parameter '{}' in call", f.name)),
                    };
                    return Err(d.with_note(note));
                }
            }
            if next < args.len() {
                return Err(Diagnostic::error(args[next].value.span, "extra argument in call"));
            }
            *target = CallTarget::Init(id, mapping);
            e.ty = Type::Struct(id);
            return Ok(e.ty);
        }

        self.check_outer(&name, name_span)?;
        if let Some(t) = self.builtin(&name, args, span, expected)? {
            *target = CallTarget::Builtin(name);
            e.ty = t;
            return Ok(t);
        }

        self.fill_func_defaults(&name, args, &mut labels);
        let mut cands: Vec<FuncSig> = self.funcs_named(&name).filter(|s| s.labels == labels).cloned().collect();
        let mut generic: Vec<overloads::Candidate> = self
            .generics_named(&name)
            .filter(|f| param_labels(f) == labels)
            .map(|f| overloads::Candidate { decl: f.clone(), owner: None, outer: HashMap::new() })
            .collect();
        if !cands.is_empty() && !generic.is_empty() {
            let plain = match cands.len() {
                1 => Ok(cands[0].clone()),
                _ => self.pick_overload(&name, args, cands.clone(), expected, span),
            };
            let fits = plain.is_ok_and(|s| {
                self.check_args(&mut args.to_vec(), &s).is_ok()
                    && !self.prefers_generic(&s, &generic, args, expected, name_span)
            });
            if fits {
                generic.clear();
            }
        }
        if !generic.is_empty() {
            let symbol = self.generic_call(&generic, args, expected, name_span)?;
            let sig = self.all_sigs[&symbol].clone();
            self.check_args(args, &sig)?;
            *target = CallTarget::Func(symbol);
            e.ty = sig.ret;
            return Ok(sig.ret);
        }
        let sig = match cands.len() {
            0 => None,
            1 => cands.pop(),
            _ => Some(self.pick_overload(&name, args, cands, expected, span)?),
        };
        let Some(sig) = sig else {
            // `make()`, where `static var make: () -> Int { ... }`.
            if let Some(Resolved::StaticGetter(_)) = self.lookup(&name) {
                *callee = Callee::Value(Box::new(Expr::new(ExprKind::Name(name), name_span)));
                return self.call(e, expected);
            }
            if let Some(Resolved::Var(v)) = self.lookup(&name) {
                return Err(Diagnostic::error(name_span, format!("cannot call value of non-function type '{}'", v.ty)));
            }
            let mut candidates: Vec<String> = self.funcs_named(&name).map(|s| s.display()).collect();
            candidates.sort();
            candidates.dedup();
            if candidates.is_empty() {
                let d = Diagnostic::error(name_span, format!("cannot find '{name}' in scope"));
                return Err(match self.similar_name(&name) {
                    Some(near) => d.with_note(format!("did you mean '{near}'?")).with_fix(
                        format!("Replace with '{near}'"),
                        name_span,
                        &name,
                        near,
                    ),
                    None => d,
                });
            }
            let mut d =
                Diagnostic::error(span, format!("no '{name}' accepts the argument labels '({})'", labels_str(&labels)));
            for c in candidates {
                d = d.with_note(format!("found candidate '{c}'"));
            }
            return Err(d);
        };
        self.check_args(args, &sig)?;
        *target = CallTarget::Func(sig.symbol.clone());
        e.ty = sig.ret;
        Ok(sig.ret)
    }

    /// Checks a call `x.f(...)` of a method (or of a stored property that
    /// holds a closure) of type `id`, which the receiver `x`, checked
    /// already, has.
    fn member_call(&mut self, e: &mut Expr, id: StructId, expected: Option<Type>) -> Result<Type> {
        let span = e.span;
        let ExprKind::Call { callee, args, target } = &mut e.kind else { unreachable!() };
        let Callee::Method(recv, name, name_span) = callee else { unreachable!() };
        let mut labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        if let Some(real) = self.member_name(id, false, name, Some(&labels), name_span.start) {
            *name = real;
        }
        self.fill_member_defaults(id, name, args, &mut labels);
        let key = (id, name.clone(), labels.clone());
        // A computed property that gives a closure.
        if !self.methods.contains_key(&key)
            && !self.is_direct(id, recv, name)
            && let Some(g) = self.methods.get(&(id, member_key(FuncKind::Getter, name), Vec::new()))
            && g.ret.func_parts().is_some()
        {
            let Callee::Method(recv, name, nspan) = std::mem::replace(callee, Callee::Name(String::new(), span)) else {
                unreachable!()
            };
            let mut checked = Expr::new(ExprKind::Checked(recv.clone()), recv.span);
            checked.ty = recv.ty;
            let recv = Box::new(checked);
            *callee = Callee::Value(Box::new(Expr::new(ExprKind::Member(recv, name, nspan), span)));
            return self.expr(e, expected);
        }
        // A stored property holding a closure: `obj.handler(x)`.
        if !self.methods.contains_key(&key)
            && let Some((_, f)) = self.struct_info(id).field(name)
            && (f.ty.func_parts().is_some() || self.implicit_function(f.ty, Some(id), name))
        {
            let ft = f.ty;
            let Callee::Method(recv, name, nspan) = std::mem::replace(callee, Callee::Name(String::new(), span)) else {
                unreachable!()
            };
            let mut m = Expr::new(ExprKind::Member(recv, name, nspan), span);
            m.ty = ft;
            let ft = self.unwrap_implicit(&mut m).unwrap_or(ft);
            *callee = Callee::Value(Box::new(m));
            let r = self.closure_args(args, ft, span)?;
            *target = CallTarget::Closure;
            e.ty = r;
            return Ok(r);
        }
        let plain = match self.takes_generic(&key, args, expected, span) {
            true => None,
            false => self.methods.get(&key).cloned(),
        };
        let sig = match plain {
            Some(sig) => self.overload(&key, sig, args, expected, span)?,
            None => match self.generic_method_call(&key, args, expected, span)? {
                Some(sig) => sig,
                None => return Err(self.no_method(id, name, &labels, *name_span, span)),
            },
        };
        let mutating = sig.owner.unwrap().1;
        if mutating || self.nc_mutating.contains(&sig.symbol) {
            self.check_assignable(recv, "use mutating member on immutable")?;
        }
        self.check_args(args, &sig)?;
        if mutating || self.nc_mutating.contains(&sig.symbol) {
            receiver_overlap(recv, args)?;
        }
        *target = CallTarget::Method { symbol: sig.symbol.clone(), mutating };
        e.ty = sig.ret;
        Ok(sig.ret)
    }

    /// Chooses among global functions with the same name and labels by the
    /// argument types. A candidate must accept the arguments; among those,
    /// the one whose parameters equal the most of the arguments' own types
    /// wins (so `f(1)` prefers `f(_: Int)` over `f(_: Double)`).
    /// The method under `key` with these parameter types (one of its
    /// overloads, if it has any).
    pub(crate) fn method_with_params(&self, key: &MethodKey, params: &[Type], ret: Type) -> Option<&FuncSig> {
        match self.method_overloads.get(key) {
            Some(all) => {
                let same = |s: &&FuncSig| s.params == params;
                all.iter().filter(same).find(|s| s.ret == ret).or_else(|| all.iter().find(same))
            }
            None => self.methods.get(key),
        }
    }

    /// All the methods under `key`, which differ in their types.
    fn members(&self, key: &MethodKey) -> &[FuncSig] {
        match self.method_overloads.get(key) {
            Some(all) => all,
            None => self.methods.get(key).map_or(&[], std::slice::from_ref),
        }
    }

    /// Which of `others`, the members of a superclass or subclass with the
    /// same name and labels, `sig` overrides or is overridden by.
    fn counterpart<'a>(&self, sig: &FuncSig, others: &'a [FuncSig]) -> Option<&'a FuncSig> {
        // (There is one property with a name.)
        if matches!(sig.kind, FuncKind::Getter | FuncKind::Setter | FuncKind::StaticGetter)
            && !is_named(&sig.name, "subscript")
        {
            return others.first();
        }
        let related = |a: Type, b: Type| matches!((a, b), (Type::Class(a), Type::Class(b)) if self.is_subclass(a, b) || self.is_subclass(b, a));
        let same = |s: &&FuncSig| s.params == sig.params;
        (others.iter().find(|s| s.symbol == sig.symbol || s.decl == sig.decl))
            .or_else(|| others.iter().filter(same).find(|s| s.ret == sig.ret))
            .or_else(|| others.iter().filter(same).find(|s| related(s.ret, sig.ret)))
    }

    /// A method's signature for these arguments, if it is overloaded.
    fn overload(
        &mut self,
        key: &MethodKey,
        sig: FuncSig,
        args: &[Arg],
        expected: Option<Type>,
        span: Span,
    ) -> Result<FuncSig> {
        match self.method_overloads.get(key).cloned() {
            Some(all) => self.pick_overload(&sig.name, args, all, expected, span),
            None => Ok(sig),
        }
    }

    fn pick_overload(
        &mut self,
        name: &str,
        args: &[Arg],
        mut cands: Vec<FuncSig>,
        expected: Option<Type>,
        span: Span,
    ) -> Result<FuncSig> {
        let hidden = |s: &FuncSig| self.hidden_member(s, span.start).is_some();
        if !cands.iter().all(hidden) {
            cands.retain(|s| !hidden(s));
        }
        cands.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        let natural = self.natural_types(args);
        let mut best: Vec<(usize, FuncSig)> = Vec::new();
        for c in cands.iter() {
            if self.check_args(&mut args.to_vec(), c).is_ok() {
                best.push((natural.iter().zip(&c.params).filter(|(n, p)| **n == Some(**p)).count(), c.clone()));
            }
        }
        // What is wrong in the closure of the only one it can be for.
        if best.is_empty() && has_trailing_closure(args) {
            let mut fits = cands.iter().filter(|s| takes_closure(s, args) && fits_closure(s, args));
            if let (Some(one), None) = (fits.next(), fits.next()) {
                self.check_args(&mut args.to_vec(), one)?;
            }
        }
        self.giving(&mut best, expected);
        let most = best.iter().map(|b| b.0).max();
        best.retain(|b| Some(b.0) == most);
        if best.iter().any(|(_, s)| Some(s.ret) == expected) {
            best.retain(|(_, s)| Some(s.ret) == expected);
        }
        // A module's own functions hide others with the same types.
        if best.len() > 1 && self.module_overloads.contains_key(name) {
            let nearest = best.iter().map(|(_, s)| self.distance(name, s)).min().unwrap();
            best.retain(|(_, s)| self.distance(name, s) == nearest);
        }
        let name = match name {
            _ if is_named(name, "init") || is_named(name, FAILABLE) => {
                format!("init({})", labels_str(&cands[0].labels))
            }
            _ => name.to_string(),
        };
        match best.len() {
            1 => Ok(best.pop().unwrap().1),
            n => {
                let msg = if n == 0 && name.starts_with("init(") {
                    "no exact matches in call to initializer".to_string()
                } else if n == 0 {
                    format!("no exact matches in call to '{name}'")
                } else {
                    format!("ambiguous use of '{name}'")
                };
                let mut d = Diagnostic::error(span, msg);
                let shown = if n == 0 { cands } else { best.into_iter().map(|b| b.1).collect() };
                for c in shown {
                    d = d.with_note(match self.decl_modules.get(&c.name) {
                        Some(m) if self.module_overloads.contains_key(&name) => {
                            format!("found candidate '{}' in module '{m}'", c.display_typed())
                        }
                        _ => format!("found candidate '{}'", c.display_typed()),
                    });
                }
                Err(d)
            }
        }
    }

    /// Checks the arguments of an array initializer; returns the builtin's
    /// name. `checked`: the repeated value has been checked already.
    fn array_init(&mut self, args: &mut [Arg], t: Type, checked: bool, span: Span) -> Result<String> {
        let elem = t.array_elem().unwrap();
        match args {
            [] => Ok("Array.empty".into()),
            [a, b] if a.label.as_deref() == Some("repeating") && b.label.as_deref() == Some("count") => {
                if !checked {
                    self.expr(&mut a.value, Some(elem))?;
                    self.convert(&mut a.value, elem)?;
                }
                self.expr(&mut b.value, Some(Type::Int))?;
                self.convert(&mut b.value, Type::Int)?;
                Ok("Array.repeating".into())
            }
            _ => Err(Diagnostic::error(span, format!("no '{t}' initializer matches this call"))
                .with_note("arrays are created with '[]', '[T]()' or '[T](repeating:count:)'")),
        }
    }

    /// Type-checks a call of a built-in array method; returns the builtin's
    /// name and the result type.
    #[allow(clippy::too_many_arguments)]
    fn array_method(
        &mut self,
        recv: &Expr,
        name: &str,
        nspan: Span,
        args: &mut [Arg],
        span: Span,
        at: Type,
        expected: Option<Type>,
    ) -> Result<(String, Type)> {
        if let Some(r) = self.array_closure_method(recv, name, args, at, expected)? {
            return Ok(r);
        }
        if name == "append"
            && let [Arg { label: Some(l), value }] = args
            && l == "contentsOf"
        {
            self.array_of_sequence(at, value);
        }
        let elem = at.array_elem().unwrap();
        let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
        let opt = Type::optional(elem);
        let int = Type::Int;
        // (builtin, parameter types, result, requirement)
        let (op, params, ret, needs): (&str, Vec<Type>, Type, &str) = match (name, labels.as_slice()) {
            ("append", [None]) => ("append", vec![elem], Type::Void, ""),
            ("append", [Some("contentsOf")]) => ("appendContentsOf", vec![at], Type::Void, ""),
            ("insert", [None, Some("at")]) => ("insert", vec![elem, int], Type::Void, ""),
            ("remove", [Some("at")]) => ("remove", vec![int], elem, ""),
            ("removeFirst", []) => ("removeFirst", vec![], elem, ""),
            ("removeLast", []) => ("removeLast", vec![], elem, ""),
            ("removeAll", []) => ("removeAll", vec![], Type::Void, ""),
            ("popLast", []) => ("popLast", vec![], opt, ""),
            ("swapAt", [None, None]) => ("swapAt", vec![int, int], Type::Void, ""),
            ("__reserve", [None]) => ("reserve", vec![int], Type::Void, ""),
            ("contains", [None]) => ("contains", vec![elem], Type::Bool, "Equatable"),
            ("firstIndex", [Some("of")]) => ("firstIndex", vec![elem], Type::optional(int), "Equatable"),
            ("reversed", []) => ("reversed", vec![], at, ""),
            ("sorted", []) => ("sorted", vec![], at, "Comparable"),
            ("sort", []) => ("sort", vec![], Type::Void, "Comparable"),
            ("min", []) => ("min", vec![], opt, "Comparable"),
            ("max", []) => ("max", vec![], opt, "Comparable"),
            ("joined", []) | ("joined", [Some("separator")]) if elem == Type::String => {
                ("joined", vec![Type::String], Type::String, "")
            }
            ("enumerated", []) => {
                let pair = Type::tuple(vec![(Some("offset".into()), int), (Some("element".into()), elem)]);
                ("enumerated", vec![], Type::array(pair), "")
            }
            (m, _) if ARRAY_METHODS.contains(&m) => {
                let have: String = labels.iter().map(|l| format!("{}:", l.unwrap_or("_"))).collect();
                return Err(Diagnostic::error(span, format!("no '{name}' accepts the argument labels '({have})'")));
            }
            _ => return Err(Diagnostic::error(nspan, format!("value of type '{at}' has no member '{name}'"))),
        };
        let ok = match needs {
            "Equatable" => self.is_equatable(elem),
            "Comparable" => self.is_comparable(elem),
            _ => true,
        };
        if !ok {
            return Err(Diagnostic::error(
                nspan,
                format!("referencing instance method '{name}' on 'Array' requires that '{elem}' conform to '{needs}'"),
            ));
        }
        let op = format!("Array.{op}");
        if is_mutating_array_op(&op) {
            self.check_assignable(recv, "use mutating member on immutable")?;
        }
        for (a, want) in args.iter_mut().zip(params) {
            self.expr(&mut a.value, Some(want))?;
            self.convert(&mut a.value, want)?;
        }
        Ok((op, ret))
    }

    /// Array methods that take a closure, such as `map` and `filter`.
    fn array_closure_method(
        &mut self,
        recv: &Expr,
        name: &str,
        args: &mut [Arg],
        at: Type,
        expected: Option<Type>,
    ) -> Result<Option<(String, Type)>> {
        let elem = at.array_elem().unwrap();
        let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
        // A trailing closure drops its label: `contains { ... }`.
        let closure_arg = args.last().is_some_and(|a| matches!(a.value.kind, ExprKind::Closure(_) | ExprKind::Name(_)));
        let pred = Type::func(vec![elem], Type::Bool);
        let (op, mut want) = match (name, labels.as_slice()) {
            ("map" | "compactMap", [None]) => {
                // `xs.map { .some($0) }`: the result says of what type.
                let told = expected.and_then(|t| t.without_optionals().array_elem());
                let told = told.filter(|t| !has_unknown(*t) && gives_implicit_member(&args[0].value));
                let told = told.map(|t| if name == "map" { t } else { Type::optional(t) });
                (name, Type::func(vec![elem], told.unwrap_or(Type::Unknown)))
            }
            ("filter", [None]) => ("filter", pred),
            ("forEach", [None]) => ("forEach", Type::func(vec![elem], Type::Void)),
            ("allSatisfy", [None]) => ("allSatisfy", pred),
            ("contains", [Some("where")]) => ("containsWhere", pred),
            ("contains", [None]) if closure_arg && matches!(args[0].value.kind, ExprKind::Closure(_)) => {
                ("containsWhere", pred)
            }
            ("first", [Some("where")] | [None]) => ("firstWhere", pred),
            ("firstIndex", [Some("where")] | [None]) => ("firstIndexWhere", pred),
            ("removeAll", [Some("where")] | [None]) => ("removeAllWhere", pred),
            ("sorted" | "sort", [Some("by")] | [None]) => {
                (if name == "sort" { "sortBy" } else { "sortedBy" }, Type::func(vec![elem, elem], Type::Bool))
            }
            ("reduce", [None, None]) => {
                // `[1.5, 2].reduce(0, +)`: a literal takes the element type
                // if the elements are added to it, or if it is an integer
                // and the function wants no `Int`.
                let float = matches!(elem, Type::Double | Type::Float);
                let whole = expected;
                let result = expected.map(|t| t.optional_inner().unwrap_or(t));
                let first = &args[0].value;
                // (`~0` and `1 << 3` are literals too.)
                let number = literal_leaf(first);
                let literal = match number.kind {
                    ExprKind::Int(_) => "ExpressibleByIntegerLiteral",
                    _ => "ExpressibleByFloatLiteral",
                };
                let expected = result.filter(|t| t.is_numeric() || self.conforms_to(*t, literal));
                let own = !elem.is_numeric()
                    && match number.kind {
                        ExprKind::Int(_) => self.conforms_to(elem, "ExpressibleByIntegerLiteral"),
                        ExprKind::Float(_) => self.conforms_to(elem, "ExpressibleByFloatLiteral"),
                        _ => is_implicit_member(first) || is_empty_literal(first),
                    };
                let hint = match number.kind {
                    ExprKind::Int(_) | ExprKind::Float(_) if expected.is_some() => expected,
                    // `[1, nil].reduce(nil) { $0 ?? $1 }`
                    ExprKind::Nil => whole.filter(|t| t.optional_inner().is_some()),
                    _ if is_implicit_member(first) && elem.optional_inner().is_some() && whole == Some(elem) => whole,
                    // `.zero`, `[]` or a literal of a type of the program.
                    _ if own && combines(&args[1].value) => Some(elem),
                    // `numbers.reduce(.max, min)`
                    _ if is_implicit_member(first) && result.is_none() && chooses(&args[1].value) => Some(elem),
                    _ if is_implicit_member(first) && result.is_none() => self.added_type(&args[1].value, elem),
                    _ if is_implicit_member(first) || is_empty_literal(first) => result,
                    ExprKind::Int(_) if elem.is_numeric() && combines(&args[1].value) => Some(elem),
                    ExprKind::Float(_) if float && combines(&args[1].value) => Some(elem),
                    ExprKind::Int(_) => self.reduced_type(&args[1].value, elem, Type::Int, literal),
                    ExprKind::Float(_) => self.reduced_type(&args[1].value, elem, Type::Double, literal),
                    _ => None,
                };
                // `xs.reduce(Length(0, unit: .meters), +)`: the result says it.
                let hint = match hint {
                    None if result.is_some() && matches!(args[0].value.kind, ExprKind::Call { .. }) => {
                        let boxed = self.boxed.clone();
                        let alone = self.expr(&mut args[0].value.clone(), None);
                        self.boxed = boxed;
                        result.filter(|_| alone.is_err())
                    }
                    hint => hint,
                };
                let rt = self.value(&mut args[0].value, hint)?;
                if rt == Type::Nil {
                    return Err(Diagnostic::error(args[0].value.span, "'nil' requires a contextual type"));
                }
                ("reduce", Type::func(vec![rt, elem], rt))
            }
            _ => return Ok(None),
        };
        let op = format!("Array.{op}");
        if is_mutating_array_op(&op) {
            self.check_assignable(recv, "use mutating member on immutable")?;
        }
        let f = &mut args.last_mut().unwrap().value;
        // A multi-statement closure's inferred result is optional here.
        self.optional_result = op == "Array.compactMap" && matches!(f.kind, ExprKind::Closure(_));
        self.nonescaping_arg = self.is_closure(f);
        let maps = matches!(op.as_str(), "Array.map" | "Array.compactMap");
        let untouched = if maps { Some((f.clone(), self.boxed.clone())) } else { None };
        let mut ft = self.expr(f, Some(want));
        self.optional_result = false;
        if let Some((mut again, boxed)) = untouched {
            // `let all: [any P] = xs.map { S($0) }`: the result says what the closure gives.
            let gives = ft.as_ref().ok().and_then(|t| Some(t.func_parts()?.1));
            let compact = op == "Array.compactMap";
            let item = if compact { gives.and_then(Type::optional_inner) } else { gives };
            let told = expected.and_then(|t| t.without_optionals().array_elem()).filter(|t| !has_unknown(*t));
            let told = told.filter(|t| item.is_none_or(|i| !self.convertible(Type::array(i), Type::array(*t))));
            // `compactMap { $0 }` of what is no optional.
            let told = told.or(gives.filter(|t| compact && item.is_none() && !has_unknown(*t)));
            if let Some(told) = told.filter(|t| gives.is_none_or(|g| g != *t || compact)) {
                let wanted = Type::func(vec![elem], if compact { Type::optional(told) } else { told });
                self.boxed = boxed;
                self.nonescaping_arg = self.is_closure(&again);
                if let Ok(t) = self.expr(&mut again, Some(wanted))
                    && self.convertible(t, wanted)
                {
                    (*f, want) = (again, wanted);
                    ft = Ok(t);
                }
            }
        }
        self.nonescaping_arg = false;
        let ft = ft?;
        let Some((_, fr)) = ft.func_parts() else {
            return Err(Diagnostic::error(
                f.span,
                format!("cannot convert value of type '{ft}' to expected argument type '{want}'"),
            ));
        };
        if want.func_parts().unwrap().1 != Type::Unknown {
            self.convert(f, want)?;
        }
        let ret = match op.as_str() {
            "Array.map" => Type::array(fr.as_value()),
            "Array.compactMap" => match fr.optional_inner() {
                Some(inner) => Type::array(inner),
                None => {
                    return Err(Diagnostic::error(
                        f.span,
                        format!("'compactMap' needs a closure that returns an optional, not '{fr}'"),
                    ));
                }
            },
            "Array.filter" | "Array.sortedBy" => at,
            "Array.forEach" | "Array.removeAllWhere" | "Array.sortBy" => Type::Void,
            "Array.allSatisfy" | "Array.containsWhere" => Type::Bool,
            "Array.firstWhere" => Type::optional(elem),
            "Array.firstIndexWhere" => Type::optional(Type::Int),
            _ => fr.as_value(), // reduce
        };
        Ok(Some((op, ret)))
    }

    /// Rewrites `e` into a call of the static computed property `name` of `id`.
    fn static_getter_call(&mut self, e: &mut Expr, id: StructId, name: &str) -> Type {
        let sig = self.methods[&(id, member_key(FuncKind::StaticGetter, name), vec![])].clone();
        e.kind = ExprKind::Call {
            callee: Callee::Name(name.to_string(), e.span),
            args: vec![],
            target: CallTarget::Func(sig.symbol.clone()),
        };
        e.ty = sig.ret;
        sig.ret
    }

    /// For an implicit member `.name` of a struct or class type (or of an
    /// enum without such a case), such as `.zero`: an expression naming the
    /// type, to look up a static member in.
    fn implicit_static_base(&mut self, expected: Option<Type>, name: &str, span: Span) -> Option<Expr> {
        self.instantiate_extended(expected?).ok()?;
        let id = self.member_owner(expected?)?;
        let info = self.struct_info(id);
        if info.cases.iter().any(|c| c.name == name) || self.struct_ids.get(&info.name) != Some(&id) {
            return None;
        }
        Some(Expr::new(ExprKind::Name(info.name.clone()), span))
    }

    /// `let x: T = { ... return y }()`: the closure gives a `T`, if it can.
    fn made_by_closure(&mut self, f: &mut Expr, t: Type) {
        let span = f.span;
        let ExprKind::Closure(c) = &mut f.kind else { return };
        if c.ret.is_some() || !c.params.is_empty() || matches!(t, Type::Void | Type::Unknown) {
            return;
        }
        c.ret = Some(self.written(t, span));
        if self.expr(&mut f.clone(), None).is_err()
            && let ExprKind::Closure(c) = &mut f.kind
        {
            c.ret = None;
        }
    }

    /// `let x: T = .start.next()`: the chain starts with a member of the type
    /// that it gives, `T.start`.
    fn implicit_chain(&self, e: &mut Expr, expected: Type) {
        let Some(head) = chain_start(e).filter(|(_, links)| *links > 0).map(|(head, _)| head) else { return };
        let t = expected.without_optionals();
        let name = match self.member_owner(t) {
            Some(id) if self.struct_ids.get(&self.struct_info(id).name) == Some(&id) => {
                self.struct_info(id).name.clone()
            }
            None if t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character) => t.to_string(),
            _ => return,
        };
        let base = |at: Span| Box::new(Expr::new(ExprKind::Name(name), at));
        match &mut head.kind {
            ExprKind::ImplicitMember(m, at) => {
                head.kind = ExprKind::Member(base(*at), std::mem::take(m), *at);
            }
            ExprKind::Call { callee, .. } => {
                let Callee::ImplicitMember(m, at) = callee else { return };
                *callee = Callee::Method(base(*at), std::mem::take(m), *at);
            }
            _ => {}
        }
    }

    /// The full name of the nested type `n` refers to here: `n` declared
    /// in the type whose code is being checked (`Outer.n`), or in a type
    /// enclosing it.
    fn nested_type_name(&self, n: &str) -> Option<String> {
        let id = self.sig_owner.or(self.self_ctx.map(|c| c.0)).or(self.static_ctx)?;
        let mut scope = self.struct_info(id).name.as_str();
        loop {
            let full = format!("{scope}.{n}");
            if self.struct_ids.contains_key(&full) || self.generic_types.contains_key(&full) {
                return Some(full);
            }
            if let Some(full) = self.struct_ids.get(scope).and_then(|id| self.generic_inside(*id, n)) {
                return Some(full);
            }
            if standins::is_stand_in(scope) {
                // (`S.SubSequence` of a parameter `S` is not in a type `S`.)
                return None;
            }
            scope = nested::name_around(scope)?;
        }
    }

    /// The full name of the type `n`, which can be that of a generic type
    /// inside itself.
    fn type_named_here(&self, n: &str) -> Option<String> {
        if self.lookup(n).is_some() {
            return None;
        }
        match self.param(n) {
            Some(Type::Struct(id) | Type::Class(id) | Type::Enum(id)) => Some(self.struct_info(id).name.clone()),
            _ => self.struct_ids.contains_key(n).then(|| n.to_string()),
        }
    }

    /// Spells out nested type names in `e`: `Inner` (inside `Outer`) and
    /// `Outer.Inner` both become the name `Outer.Inner`.
    fn qualify_nested(&self, e: &mut Expr) {
        match &mut e.kind {
            ExprKind::Name(n) => {
                if self.lookup(n).is_none()
                    && let Some(full) = self.nested_type_name(n)
                {
                    *n = full;
                }
            }
            ExprKind::Member(base, m, _) => {
                self.qualify_nested(base);
                if let ExprKind::Name(b) = &base.kind
                    && let Some(b) = self.type_named_here(b)
                {
                    let full = format!("{b}.{m}");
                    if self.struct_ids.contains_key(&full) || self.generic_types.contains_key(&full) {
                        e.kind = ExprKind::Name(full);
                    }
                }
            }
            ExprKind::Call { callee, .. } => match callee {
                Callee::Name(n, _) => {
                    if self.lookup(n).is_none()
                        && let Some(full) = self.nested_type_name(n)
                    {
                        *n = full;
                    }
                }
                Callee::Method(recv, m, span) => {
                    self.qualify_nested(recv);
                    if let ExprKind::Name(b) = &recv.kind
                        && let Some(b) = self.type_named_here(b)
                    {
                        let full = format!("{b}.{m}");
                        if self.struct_ids.contains_key(&full) || self.generic_types.contains_key(&full) {
                            *callee = Callee::Name(full, *span);
                        }
                    }
                }
                _ => {}
            },
            _ => {}
        }
    }

    /// The number type whose extension is being checked.
    fn own_number(&self) -> Option<Type> {
        let id = self.self_ctx.map(|c| c.0).or(self.static_ctx)?;
        Some(self.nominal_type(id)).filter(|t| t.is_numeric())
    }

    /// The type that `e`, written `T.Magnitude` or `T.Stride`, names.
    fn magnitude_named(&self, e: &Expr) -> Option<Type> {
        let ExprKind::Member(base, name, _) = &e.kind else { return None };
        self.magnitude_of(base, name)
    }

    /// The associated type `name` of the type around, as in `Element(count)`.
    fn own_associated(&mut self, name: &str, span: Span) -> Option<Type> {
        let known = COLLECTION_TYPES.contains(&name) || self.assoc_names.contains(name);
        if !known || self.self_ctx.is_none() && self.static_ctx.is_none() || self.struct_ids.contains_key(name) {
            return None;
        }
        let t = self.resolve_type(&TypeRef { kind: TypeRefKind::Name(name.to_string()), span }).ok()?;
        (!has_unknown(t)).then_some(t)
    }

    /// The type `base.name` when it is a number type's `Magnitude` or `Stride`.
    fn magnitude_of(&self, base: &Expr, name: &str) -> Option<Type> {
        let ExprKind::Name(n) = &base.kind else { return None };
        let member = match name {
            "Magnitude" => assoc::magnitude,
            "Stride" => assoc::stride,
            _ => return None,
        };
        if self.lookup(n).is_some() {
            return None;
        }
        let named = if n == "Self" { self.own_number() } else { self.param(n).or_else(|| Type::numeric_by_name(n)) };
        named.filter(|t| t.is_numeric()).map(member)
    }

    /// If `e` names a nominal type (and no variable shadows it), its id.
    fn type_name_expr(&self, e: &Expr) -> Option<StructId> {
        let ExprKind::Name(n) = &e.kind else { return None };
        if self.lookup(n).is_some() {
            return None;
        }
        if n == "Self" {
            return self.self_ctx.map(|c| c.0).or(self.static_ctx);
        }
        if let Some(t) = self.param(n) {
            return self.member_owner(t);
        }
        self.struct_ids.get(n).copied()
    }

    fn is_equatable(&self, t: Type) -> bool {
        match t {
            Type::Bool | Type::String | Type::Character | Type::Pointer(_) => true,
            t if t.is_numeric() => true,
            Type::Enum(_) | Type::Struct(_) | Type::Class(_) => self.conforms_to(t, "Equatable"),
            Type::Optional(_) => self.is_equatable(t.optional_inner().unwrap()),
            Type::Array(_) => self.is_equatable(t.array_elem().unwrap()),
            Type::Dict(_) => self.is_equatable(t.dict_types().unwrap().1),
            _ => false,
        }
    }

    /// Whether class `a` is `b` or inherits from it.
    fn is_subclass(&self, a: StructId, b: StructId) -> bool {
        let mut c = Some(a);
        while let Some(x) = c {
            if x == b {
                return true;
            }
            c = self.struct_info(x).superclass;
        }
        false
    }

    /// `B` to `A` or `B?` to `A?`, where class `B` inherits from `A`.
    fn upcastable(&self, have: Type, want: Type) -> bool {
        match (have, want) {
            (Type::Class(a), Type::Class(b)) => a != b && self.is_subclass(a, b),
            (Type::Optional(_), Type::Optional(_)) => {
                matches!((have.optional_inner(), want.optional_inner()),
                    (Some(Type::Class(a)), Some(Type::Class(b))) if a != b && self.is_subclass(a, b))
            }
            _ => false,
        }
    }

    /// Whether `convert` would accept a value of type `have` for `want`.
    fn convertible(&mut self, have: Type, want: Type) -> bool {
        let have = if want == Type::Void { have } else { have.as_value() };
        if have == want
            || self.upcastable(have, want)
            || self.erasable(have, want)
            || only_reads(have, want)
            || relabeled(have, want)
            || self.fitting_function(have, want)
            || self.fitting_tuple(have, want)
            || self.fitting_collection(have, want)
            || self.super_bound(have, want).is_some()
        {
            return true;
        }
        match want.optional_inner() {
            Some(inner) => {
                have == Type::Nil
                    || self.convertible(have, inner)
                    || have
                        .optional_inner()
                        .is_some_and(|x| self.erasable(x, inner) || self.fitting_collection(x, inner))
            }
            None => false,
        }
    }

    fn lookup_case(&self, id: StructId, name: &str, span: Span) -> Result<(usize, CaseInfo)> {
        let info = self.struct_info(id);
        if !info.is_enum {
            return Err(Diagnostic::error(span, format!("type '{}' has no member '{name}'", info.name)));
        }
        match info.case(name) {
            Some((i, c)) => Ok((i, c.clone())),
            None => Err(Diagnostic::error(span, format!("type '{}' has no member '{name}'", info.name))),
        }
    }

    /// `.case` / `Enum.case` without arguments.
    fn enum_case_ref(&mut self, e: &mut Expr, id: StructId, name: &str, span: Span) -> Result<Type> {
        let (idx, case) = self.lookup_case(id, name, span)?;
        if !case.payload.is_empty() {
            return Err(Diagnostic::error(
                span,
                format!("enum case '{name}' has associated values; construct it with '.{name}(...)'"),
            ));
        }
        e.kind = ExprKind::EnumLit(id, idx);
        e.ty = Type::Enum(id);
        Ok(e.ty)
    }

    /// `.case(args)` / `Enum.case(args)`.
    fn enum_case_call(&mut self, e: &mut Expr, id: StructId, name: &str, span: Span) -> Result<Type> {
        if let (interpolation::INTERPOLATE, ExprKind::Call { args, .. }) = (name, &e.kind) {
            let given: Vec<_> = args.iter().skip(1).map(|a| a.label.clone()).collect();
            let text = format!("no 'appendInterpolation' accepts the argument labels '({})'", labels_str(&given));
            return Err(Diagnostic::error(span, text));
        }
        let (idx, case) = self.lookup_case(id, name, span)?;
        let ExprKind::Call { args, target, .. } = &mut e.kind else { unreachable!() };
        let want: Vec<Option<String>> = case.payload.iter().map(|p| p.0.clone()).collect();
        let have: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        if case.payload.is_empty() {
            return Err(Diagnostic::error(span, format!("enum case '{name}' has no associated values")));
        }
        if want != have && !case.fill(args) {
            return Err(Diagnostic::error(
                e.span,
                format!(
                    "enum case '{name}' expects arguments '({})', got '({})'",
                    labels_str(&want),
                    labels_str(&have)
                ),
            ));
        }
        for (a, (_, t)) in args.iter_mut().zip(&case.payload) {
            self.expr(&mut a.value, Some(*t))?;
            self.convert(&mut a.value, *t)?;
        }
        *target = CallTarget::EnumCase(id, idx);
        e.ty = Type::Enum(id);
        Ok(e.ty)
    }

    fn switch(&mut self, subject: &mut Expr, cases: &mut Vec<SwitchCase>, span: Span) -> Result<()> {
        let mut st = self.value(subject, None)?;
        if casts::only_casts(cases.iter().flat_map(|c| &c.patterns)) {
            self.boxed_subject(subject, &mut st)?;
        }
        // `case .a(let x), .b(let x):` becomes one case per pattern, each with
        // its own copy of the body; every pattern must bind the same names,
        // with the same types. As in Swift, a `where` clause belongs to the
        // last pattern only.
        let mut group: Vec<Option<usize>> = Vec::new();
        let mut split = Vec::new();
        for (i, c) in std::mem::take(cases).into_iter().enumerate() {
            if c.patterns.len() < 2
                || (c.guard.is_none()
                    && !c.patterns.iter().any(|p| pattern_binds(p) || self.is_matched_by_operator(p, st)))
            {
                split.push(c);
                group.push(None);
                continue;
            }
            let first = bound_names(&c.patterns[0]);
            for p in &c.patterns[1..] {
                let names = bound_names(p);
                if let Some(n) = first.iter().find(|n| !names.contains(n)).or(names.iter().find(|n| !first.contains(n)))
                {
                    return Err(Diagnostic::error(p.span, format!("'{n}' must be bound in every pattern")));
                }
            }
            let n = c.patterns.len();
            for (k, p) in c.patterns.into_iter().enumerate() {
                let guard = if k + 1 == n { c.guard.clone() } else { None };
                split.push(SwitchCase { patterns: vec![p], guard, body: c.body.clone(), span: c.span });
                group.push(Some(i));
            }
        }
        *cases = split;
        let mut group_types: HashMap<usize, Vec<(String, Type)>> = HashMap::new();
        let mut seen_default = false;
        for (case, g) in cases.iter_mut().zip(group) {
            if seen_default {
                return Err(Diagnostic::error(
                    case.span,
                    "additional 'case' blocks cannot appear after the 'default' block of a 'switch'",
                ));
            }
            self.scopes.push(HashMap::new());
            let r = (|| -> Result<()> {
                for p in case.patterns.iter_mut() {
                    let matched = self.pattern_with_tests(p, st)?;
                    case.guard = matched.into_iter().chain(case.guard.take()).reduce(pattern_operators::and);
                }
                if let Some(g) = g {
                    let mut bound = Vec::new();
                    bound_types(&case.patterns[0], &mut bound);
                    bound.retain(|b| !pattern_operators::is_match_name(&b.0));
                    bound.sort_by(|a, b| a.0.cmp(&b.0));
                    if let Some(want) = group_types.get(&g) {
                        for ((_, t), (_, w)) in bound.iter().zip(want) {
                            if t != w {
                                return Err(Diagnostic::error(
                                    case.patterns[0].span,
                                    format!("pattern variable bound to type '{t}', expected type '{w}'"),
                                ));
                            }
                        }
                    } else {
                        group_types.insert(g, bound);
                    }
                }
                if let Some(g) = &mut case.guard {
                    self.cond(g)?;
                }
                self.block_in_current_scope(&mut case.body)
            })();
            self.scopes.pop();
            r?;
            if case.patterns.is_empty() {
                seen_default = true;
            }
        }
        if seen_default {
            return Ok(());
        }
        let pats: Vec<&Pattern> = cases.iter().filter(|c| c.guard.is_none()).flat_map(|c| c.patterns.iter()).collect();
        if self.covers(&pats, st) {
            return Ok(());
        }
        let mut d = Diagnostic::error(span, "switch must be exhaustive");
        match st {
            Type::Enum(id) => {
                for i in 0..self.struct_info(id).cases.len() {
                    if !self.case_covered(&pats, id, i) {
                        let name = &self.struct_info(id).cases[i].name;
                        d = d.with_note(format!("add missing case: '.{name}'"));
                    }
                }
            }
            Type::Bool => {
                for b in [false, true] {
                    if !pats
                        .iter()
                        .any(|p| matches!(p.kind, PatternKind::Expr(Expr { kind: ExprKind::Bool(x), .. }) if x == b))
                    {
                        d = d.with_note(format!("add missing case: '{b}'"));
                    }
                }
            }
            Type::Optional(_) => {
                if !pats.iter().any(|p| matches!(p.kind, PatternKind::OptionalNone)) {
                    d = d.with_note("add missing case: '.none'");
                }
                let subs: Vec<&Pattern> = pats.iter().filter_map(|p| optional_sub(p)).collect();
                if !self.covers(&subs, st.optional_inner().unwrap()) {
                    d = d.with_note("add missing case: '.some(_)'");
                }
            }
            _ => d = d.with_note("add a default clause"),
        }
        Err(d)
    }

    /// Whether the unguarded patterns `pats` together match every value of `ty`.
    fn covers(&self, pats: &[&Pattern], ty: Type) -> bool {
        self.rows_cover(&pats.iter().map(|p| vec![Some(*p)]).collect::<Vec<_>>(), &[ty])
    }

    /// Whether the rows of patterns (`None`: any value) match every list of
    /// values of `types`. The values of the first type are split by case (for
    /// `Bool`, enums and optionals), with what the case holds in its place.
    fn rows_cover(&self, rows: &[Vec<Option<&Pattern>>], types: &[Type]) -> bool {
        let (Some((&first, rest)), false) = (types.split_first(), rows.is_empty()) else {
            return !rows.is_empty();
        };
        if rows.iter().all(|r| r[0].is_none_or(irrefutable)) {
            return self.rows_cover(&rows.iter().map(|r| r[1..].to_vec()).collect::<Vec<_>>(), rest);
        }
        let keys: Vec<CaseKey> = match first {
            Type::Bool => vec![CaseKey::Bool(false), CaseKey::Bool(true)],
            Type::Enum(id) => (0..self.struct_info(id).cases.len()).map(CaseKey::Case).collect(),
            Type::Optional(_) => vec![CaseKey::None, CaseKey::Some],
            Type::Tuple(_) => vec![CaseKey::Tuple],
            _ => vec![CaseKey::Other],
        };
        keys.into_iter().all(|k| self.key_covered(rows, first, rest, k))
    }

    /// Whether `rows` match all lists whose first value has the case `key` of
    /// the type `first`.
    fn key_covered(&self, rows: &[Vec<Option<&Pattern>>], first: Type, rest: &[Type], key: CaseKey) -> bool {
        let mut types = match (key, first) {
            (CaseKey::Case(i), Type::Enum(id)) => self.struct_info(id).cases[i].payload.iter().map(|p| p.1).collect(),
            (CaseKey::Some, _) => vec![first.optional_inner().unwrap()],
            (CaseKey::Tuple, _) => first.tuple_elems().unwrap().into_iter().map(|e| e.1).collect(),
            _ => Vec::new(),
        };
        let mut inside = Vec::new();
        for r in rows {
            let mut parts = match r[0] {
                Some(p) if !irrefutable(p) => match parts_matched(p, key, types.len()) {
                    Some(parts) => parts,
                    None => continue,
                },
                _ => vec![None; types.len()],
            };
            parts.extend(&r[1..]);
            inside.push(parts);
        }
        types.extend(rest);
        self.rows_cover(&inside, &types)
    }

    /// Whether `pats` match every value of case `i` of enum `id`.
    fn case_covered(&self, pats: &[&Pattern], id: StructId, i: usize) -> bool {
        let rows: Vec<Vec<Option<&Pattern>>> = pats.iter().map(|p| vec![Some(*p)]).collect();
        self.key_covered(&rows, Type::Enum(id), &[], CaseKey::Case(i))
    }

    fn check_related(&mut self, from: Type, to: Type, span: Span) -> Result<()> {
        if self.erasable(to, from) {
            return Ok(());
        }
        Err(Diagnostic::error(span, format!("cast from '{from}' to unrelated type '{to}' always fails")))
    }

    /// Whether a value of type `from` can be inspected for being a `to`.
    fn check_cast(&mut self, from: Type, to: Type, span: Span) -> Result<()> {
        self.instantiate_extended(to)?;
        let ok = match (from, to) {
            // (In what `opened` makes, the type is known.)
            (Type::Existential(_), _) if self.param("__X") == Some(to) => true,
            (Type::Existential(_), Type::Existential(_) | Type::Optional(_)) => false,
            (Type::Existential(tid), _) if self.member_owner(to).is_some() => {
                self.check_related(from, to, span)?;
                // Inspecting the dynamic type of an `any P` value.
                if from.existential_protos().is_some_and(|ps| ps.is_empty()) {
                    self.collection_casts.push((tid, to, span));
                }
                true
            }
            (Type::Class(a), Type::Class(b)) if !self.is_subclass(a, b) && !self.is_subclass(b, a) => {
                let message = format!("cast from '{from}' to unrelated type '{to}' always fails");
                return Err(Diagnostic::error(span, message));
            }
            (Type::Class(_), Type::Class(_)) => true,
            _ => false,
        };
        match ok {
            true => Ok(()),
            false => Err(Diagnostic::error(
                span,
                format!("cannot cast from '{from}' to '{to}': only class types can be cast for now"),
            )),
        }
    }

    /// Whether `.name` is a static property of `t`, not a case.
    fn is_static_value(&self, t: Type, name: &str) -> bool {
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return false };
        !self.struct_info(id).cases.iter().any(|c| c.name == name)
            && (self.static_var(id, name).is_some()
                || self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, name), vec![])))
    }

    fn pattern(&mut self, p: &mut Pattern, ty: Type) -> Result<()> {
        match &mut p.kind {
            PatternKind::Wildcard => {}
            PatternKind::Bind { name, mutable, ty: bty } => {
                *bty = ty;
                *name = self.declare(name, p.span, ty, *mutable)?;
            }
            PatternKind::Expr(Expr { kind: ExprKind::Nil, .. }) if ty.optional_inner().is_some() => {
                p.kind = PatternKind::OptionalNone;
            }
            PatternKind::Expr(e) => {
                let inner = ty.optional_inner();
                if self.matches_by_operator(e, ty) {
                    p.kind = self.matched_by_operator(e.clone(), ty)?;
                    return Ok(());
                }
                let expected = inner.filter(|_| is_literal_expr(e)).unwrap_or(ty);
                let t = self.expr(e, Some(expected))?;
                if inner == Some(t) && self.is_equatable(t) {
                    // `case "a":` of a `String?`.
                    let kind = PatternKind::Expr(e.clone());
                    p.kind = PatternKind::OptionalSome(Box::new(Pattern { kind, span: p.span }));
                    return Ok(());
                }
                if t != ty {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("expression pattern of type '{t}' cannot match values of type '{ty}'"),
                    ));
                }
                if !self.is_equatable(t) {
                    return Err(Diagnostic::error(
                        e.span,
                        format!("cannot match values of type '{t}' with an expression pattern"),
                    ));
                }
            }
            PatternKind::Range { lo, hi, inclusive } if pattern_operators::is_scalar(ty) => {
                p.kind = self.matched_by_range(lo.clone(), hi.clone(), *inclusive, ty, p.span)?;
            }
            PatternKind::Range { lo, hi, .. } => {
                if !ty.has_range_patterns() {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("range patterns cannot match values of type '{ty}'"),
                    ));
                }
                for b in [lo, hi].into_iter().filter(|b| !b.is_no_bound()) {
                    let t = self.expr(b, Some(ty))?;
                    if t != ty {
                        return Err(mismatch(b.span, t, ty));
                    }
                }
            }
            PatternKind::OptionalSome(sub) => {
                let Some(inner) = ty.optional_inner() else {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("'?' pattern cannot match values of non-optional type '{ty}'"),
                    ));
                };
                self.pattern(sub, inner)?;
            }
            PatternKind::OptionalNone => {}
            // `case Tree<Int>.leaf(let x):` for a `Tree<Int>`
            PatternKind::Cast(sub, r, _)
                if matches!(sub.kind, PatternKind::EnumCase { .. })
                    && self.resolve_value_type(r).is_ok_and(|t| t == ty) =>
            {
                *p = (**sub).clone();
                return self.pattern(p, ty);
            }
            PatternKind::Cast(..) if ty.optional_inner().is_some() => {
                // A type matches what an optional holds.
                let inner = Pattern { kind: std::mem::replace(&mut p.kind, PatternKind::Wildcard), span: p.span };
                p.kind = PatternKind::OptionalSome(Box::new(inner));
                return self.pattern(p, ty);
            }
            PatternKind::Cast(sub, r, types) => {
                let t = self.resolve_value_type(r)?;
                self.check_cast(ty, t, r.span)?;
                *types = [ty, t];
                self.pattern(sub, t)?;
            }
            PatternKind::Tuple(elems) => {
                let Some(types) = ty.tuple_elems() else {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("tuple pattern cannot match values of non-tuple type '{ty}'"),
                    ));
                };
                if types.len() != elems.len() {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("tuple pattern has {} elements, but the value has {}", elems.len(), types.len()),
                    ));
                }
                for (sp, (_, t)) in elems.iter_mut().zip(types) {
                    self.pattern(sp, t)?;
                }
            }
            PatternKind::EnumCase { type_name, case, subpatterns, .. }
                if ty.optional_inner().is_some()
                    && type_name.as_deref().is_none_or(|n| n == "Optional")
                    && ((case == "some" && subpatterns.len() == 1 && subpatterns[0].0.is_none())
                        || (case == "none" && subpatterns.is_empty())) =>
            {
                p.kind = match subpatterns.pop() {
                    Some((_, sub)) => PatternKind::OptionalSome(Box::new(sub)),
                    None => PatternKind::OptionalNone,
                };
                return self.pattern(p, ty);
            }
            PatternKind::EnumCase { type_name, case, subpatterns, .. }
                if ty.optional_inner().is_some()
                    && type_name.as_deref().is_none_or(|n| n == "Optional")
                    && case == "some"
                    && subpatterns.is_empty() =>
            {
                p.kind = PatternKind::OptionalSome(Box::new(Pattern { kind: PatternKind::Wildcard, span: p.span }));
            }
            // `case .a:` for an optional enum.
            PatternKind::EnumCase { .. } if ty.optional_inner().is_some() => {
                p.kind = PatternKind::OptionalSome(Box::new(p.clone()));
                return self.pattern(p, ty);
            }
            PatternKind::EnumCase { type_name, case, subpatterns, .. }
                if subpatterns.is_empty()
                    && (self.is_static_value(ty, case)
                        // `case Limits.top:` for an `Int`
                        || type_name
                            .as_deref()
                            .and_then(|n| self.struct_ids.get(n))
                            .is_some_and(|&id| self.is_static_value(self.nominal_type(id), case))
                        // `case Int.max:`
                        || type_name.as_deref().is_some_and(|n| Type::numeric_by_name(n).is_some())) =>
            {
                p.kind = PatternKind::Expr(match type_name.take() {
                    Some(n) => {
                        let base = Expr::new(ExprKind::Name(n), p.span);
                        Expr::new(ExprKind::Member(Box::new(base), case.clone(), p.span), p.span)
                    }
                    None => Expr::new(ExprKind::ImplicitMember(case.clone(), p.span), p.span),
                });
                return self.pattern(p, ty);
            }
            // `case E.a:` for an `any Error`.
            PatternKind::EnumCase { type_name: Some(n), .. } if ty.existential_protos().is_some() => {
                let to = TypeRef { kind: TypeRefKind::Name(n.clone()), span: p.span };
                p.kind = PatternKind::Cast(Box::new(p.clone()), to, [Type::Unknown; 2]);
                return self.pattern(p, ty);
            }
            PatternKind::EnumCase { type_name, case, subpatterns, resolved } => {
                let Type::Enum(id) = ty else {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("enum case pattern cannot match values of non-enum type '{ty}'"),
                    ));
                };
                // (`Tree.leaf` for a `Tree<Int>`, too.)
                let template = |id| self.struct_info(id).type_args.as_ref().map(|(n, _)| n.clone());
                if let Some(tn) = type_name
                    && self.struct_ids.get(tn.as_str()) != Some(&id)
                    && template(id).as_deref() != Some(tn.as_str())
                {
                    return Err(Diagnostic::error(
                        p.span,
                        format!("pattern of type '{tn}' cannot match values of type '{ty}'"),
                    ));
                }
                let (idx, info) = self.lookup_case(id, case, p.span)?;
                if !subpatterns.is_empty() {
                    if subpatterns.len() != info.payload.len() {
                        return Err(Diagnostic::error(
                            p.span,
                            format!(
                                "enum case '{case}' has {} associated value(s), but the pattern has {}",
                                info.payload.len(),
                                subpatterns.len()
                            ),
                        ));
                    }
                    for ((label, sp), (want, t)) in subpatterns.iter_mut().zip(&info.payload) {
                        if label.is_some() && label != want {
                            return Err(Diagnostic::error(
                                sp.span,
                                format!("pattern label '{}:' does not match case label", label.as_deref().unwrap()),
                            ));
                        }
                        self.pattern(sp, *t)?;
                    }
                }
                *resolved = Some((id, idx));
            }
        }
        Ok(())
    }

    /// Records that the closures being checked capture variable `name`.
    fn note_capture(&mut self, name: &str, info: &VarInfo, span: Span) -> Result<()> {
        if self.closures.is_empty() {
            return Ok(());
        }
        let Some(idx) =
            (1..self.scopes.len()).rev().find(|&i| self.scopes[i].get(name).is_some_and(|v| v.unique == info.unique))
        else {
            return Ok(()); // a global
        };
        self.capture(name, info, idx, span)
    }

    /// Records that the closures being checked use the variable `info`,
    /// called `name` in scope `idx`.
    fn capture(&mut self, name: &str, info: &VarInfo, idx: usize, span: Span) -> Result<()> {
        if self.closure_inouts.contains(&info.unique) && self.closures.iter().any(|c| c.base > idx) {
            let message = format!("capturing the 'inout' parameter '{name}' of a closure is not supported yet");
            return Err(Diagnostic::error(span, message));
        }
        let inout = self.inout_vars.contains(&info.unique) || self.inout_copies.contains(&info.unique);
        if inout && self.closures.iter().any(|c| c.base > idx && !c.nonescaping) {
            if name == "self" {
                return Err(Diagnostic::error(span, inout_capture::CAPTURES_SELF)
                    .with_note("copy the values the closure needs into local constants first"));
            }
            return Err(Diagnostic::error(span, format!("escaping closure captures 'inout' parameter '{name}'"))
                .with_note("closures cannot capture 'inout' parameters yet; copy the value into a local first"));
        }
        for c in self.closures.iter_mut().filter(|c| c.base > idx) {
            if !c.captures.iter().any(|x| x.name == info.unique) {
                c.captures.push(Capture { name: info.unique.clone(), ty: info.ty, boxed: info.mutable });
            }
        }
        if info.mutable && self.closures.iter().any(|c| c.base > idx) {
            self.boxed.names.insert(info.unique.clone());
        }
        Ok(())
    }

    /// Records that the closures being checked use `self`, a `t`.
    fn capture_self(&mut self, t: Type, mutating: bool, span: Span) -> Result<()> {
        if self.closures.is_empty() {
            return Ok(());
        }
        if mutating {
            return Err(Diagnostic::error(span, inout_capture::CAPTURES_SELF)
                .with_note("copy the values the closure needs into local constants first"));
        }
        for c in &mut self.closures {
            if !c.captures.iter().any(|x| x.name == "self") {
                c.captures.push(Capture { name: "self".into(), ty: t, boxed: false });
            }
        }
        Ok(())
    }

    /// Records the captures of the closures being checked that a call of
    /// the local function `symbol` needs.
    fn capture_for_call(&mut self, symbol: &str, span: Span) -> Result<()> {
        if self.unset.is_some() && self.all_sigs[symbol].captures.iter().any(|c| c.name == "self") {
            let name = self.all_sigs[symbol].name.clone();
            self.check_self_set(Some(("method call", &name)), span)?;
        }
        if self.closures.is_empty() {
            return Ok(());
        }
        for cap in self.all_sigs[symbol].captures.clone() {
            if cap.name == "self" {
                self.capture_self(cap.ty, false, span)?;
                continue;
            }
            let found = (1..self.scopes.len()).rev().find_map(|i| {
                let (name, info) = self.scopes[i].iter().find(|(_, v)| v.unique == cap.name)?;
                Some((i, name.clone(), info.clone()))
            });
            if let Some((idx, name, info)) = found {
                self.capture(&name, &info, idx, span)?;
            }
        }
        Ok(())
    }

    /// Checks a closure. The argument of an `@autoclosure` parameter in a
    /// mutating method sees `self` as it is then, and cannot change it.
    fn closure(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let around = self.self_ctx;
        if self.nonescaping_arg
            && matches!(&e.kind, ExprKind::Closure(c) if c.delays)
            && let Some((id, true)) = around
            && !self.struct_info(id).noncopyable
        {
            self.self_ctx = Some((id, false));
        }
        let t = self.closure_value(e, expected);
        self.self_ctx = around;
        t
    }

    /// `{ (x: T) -> R in ... }`, typed from its annotations and context.
    fn closure_value(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let mut optional_result = std::mem::take(&mut self.optional_result);
        let aliases = std::mem::take(&mut self.capture_aliases);
        let expected = expected.or_else(|| self.capture_want.take());
        let nonescaping = std::mem::take(&mut self.nonescaping_arg);
        let span = e.span;
        let ExprKind::Closure(c) = &mut e.kind else { unreachable!() };
        if !c.capture_list.is_empty() {
            return self.capturing_closure(e, expected);
        }
        let want = expected.map(|t| t.optional_inner().unwrap_or(t)).and_then(Type::func_parts);
        negation(c, want.as_ref().map(|w| w.0.as_slice()));
        let count = if c.implicit_params { want.as_ref().map_or(0, |w| w.0.len()) } else { c.params.len() };
        // (`{ 1 }` for `(Void) -> Int`, as in `Result<Void, E>.map { 1 }`.)
        if c.implicit_params
            && c.used_params == 0
            && want.as_ref().is_some_and(|w| matches!(w.0.as_slice(), [t] if t.as_value() == Type::unit()))
        {
            c.used_params = 1;
        }
        if let Some((wp, _)) = &want
            && c.implicit_params
            && c.used_params == 0
            && !wp.is_empty()
        {
            let (n, s) = (wp.len(), if wp.len() == 1 { "" } else { "s" });
            return Err(Diagnostic::error(
                span,
                format!(
                    "contextual type for closure argument list expects {n} argument{s}, which cannot be implicitly ignored"
                ),
            ));
        }
        let count = if c.implicit_params && want.is_some() { c.used_params } else { count };
        // `pairs.map { k, v in ... }`: a closure given one tuple may name its
        // parts. They become `k` = `$tuple.0` and so on in its scope.
        let mut parts = Vec::new();
        if let Some((wp, _)) = &want
            && count > 1
            && let [tuple] = wp[..]
            && let Some(elems) = tuple.tuple_elems()
            && elems.len() == count
            && c.params.iter().all(|p| p.1.is_none())
        {
            for (i, (_, t)) in elems.iter().enumerate() {
                let (name, sp) = c.params.get(i).map_or((format!("${i}"), span), |p| (p.0.clone(), p.2));
                parts.push((name, sp, *t));
            }
            self.counter += 1;
            c.params = vec![(format!("$tuple{}", self.counter), None, span)];
            c.implicit_params = false;
        }
        let tuple = format!("$tuple{}", self.counter);
        let count = if parts.is_empty() { count } else { 1 };
        if let Some((wp, _)) = &want
            && wp.len() != count
        {
            return Err(Diagnostic::error(
                span,
                format!(
                    "contextual closure type '{}' expects {} argument{}, but {count} {} used in closure body",
                    expected.unwrap(),
                    wp.len(),
                    if wp.len() == 1 { "" } else { "s" },
                    if count == 1 { "was" } else { "were" }
                ),
            ));
        }
        let mut ptys = Vec::new();
        for i in 0..count {
            let t = match c.params.get(i).and_then(|p| p.1.as_ref()) {
                Some(tr) => self.resolve_value_type(tr)?,
                None => match &want {
                    Some((wp, _)) => wp[i],
                    None => {
                        let (n, sp) = c.params.get(i).map_or(("$0", span), |p| (p.0.as_str(), p.2));
                        return Err(Diagnostic::error(
                            sp,
                            format!("unable to infer type of a closure parameter '{n}' in the current context"),
                        )
                        .with_note("write its type, as in '{ (x: Int) in ... }'"));
                    }
                },
            };
            ptys.push(t);
        }
        let mut ret = match &c.ret {
            Some(tr) => Some(self.resolve_type(tr)?),
            None => want.as_ref().map(|w| w.1).filter(|t| *t != Type::Unknown),
        };
        // `T?` while inferring `T` (`compactMapValues`): an optional of
        // what the body gives.
        let infer_optional = c.ret.is_none() && ret.is_some_and(|t| t.optional_inner() == Some(Type::Unknown));
        if infer_optional {
            ret = None;
            optional_result = true;
        } else if c.ret.is_none() && ret.is_some_and(has_unknown) {
            // `[U]` while inferring `U` (`flatMap`): the body's type.
            ret = None;
        }

        // The body is checked like a function's, in a scope of its own.
        self.counter += 1;
        c.symbol = format!("closure_{}", self.counter);
        self.closures.push(ClosureCtx { base: self.scopes.len(), captures: Vec::new(), nonescaping, function: false });
        self.scopes.push(HashMap::new());
        let saved = (self.ret_ty, self.in_init, self.opt_depth);
        let saved_nil = self.nil_returns;
        let saved_skip = std::mem::take(&mut self.skip_nil_returns);
        // A closure throws if it says so or its body has a `try` or
        // `throw` that no `do`/`catch` handles.
        let throwing = c.throws || throwing::closure_throws(&c.body);
        c.throws = throwing;
        // `throws(E)`, as it says or as its contextual type does.
        let error = match &c.error {
            Some(e) => Some(self.thrown_type(&e.clone())?),
            None => expected.and_then(|t| t.optional_inner().unwrap_or(t).func_error()),
        };
        let throwing = throwing && !error.is_some_and(is_never);
        c.throws = throwing;
        let error = error.filter(|t| throwing && !has_unknown(*t));
        let thrown = if throwing { Some(error.map_or_else(|| self.error_type(span), Ok)?) } else { None };
        let saved_throws = (std::mem::replace(&mut self.throw_ctx, vec![ThrowCtx::Func(thrown)]), self.try_depth);
        let saved_rethrowing = std::mem::replace(&mut self.rethrowing, false);
        self.try_depth = 0;
        let saved_await = std::mem::replace(&mut self.await_depth, 0);
        // A closure is async if it says so, its contextual type is, or its
        // body awaits (outside nested closures). A task's body is an async
        // context, though the closure is run eagerly as a plain one.
        let task = self.task_closures.contains(&(e.span.start, e.span.end));
        let is_async = !task
            && (c.is_async
                || expected.map(|t| t.optional_inner().unwrap_or(t)).is_some_and(Type::func_is_async)
                || concurrency::closure_awaits(&c.body));
        c.is_async = is_async;
        self.async_ctx.push(task || is_async);
        let r = (|| -> Result<()> {
            for (i, &pty) in ptys.iter().enumerate() {
                let (name, sp) = match c.params.get(i) {
                    Some((n, _, sp)) => (n.clone(), *sp),
                    None => (format!("${i}"), span),
                };
                if name == "_" {
                    self.counter += 1;
                    c.params[i].0 = format!("_unused_{}", self.counter);
                    continue;
                }
                let held = pty.inout_type();
                let unique = self.declare(&name, sp, held.unwrap_or(pty), held.is_some())?;
                self.implicit_var(&unique, c.params.get(i).and_then(|p| p.1.as_ref()));
                if held.is_some() {
                    self.inout_vars.insert(unique.clone());
                    self.closure_inouts.insert(unique.clone());
                }
                match c.params.get_mut(i) {
                    Some(p) => p.0 = unique,
                    None => c.params.push((unique, None, sp)),
                }
            }
            for (i, (name, sp, ty)) in parts.into_iter().enumerate() {
                if name != "_" {
                    self.declare(&name, sp, ty, false)?;
                    self.scopes.last_mut().unwrap().get_mut(&name).unwrap().unique = format!("$part:{i}:{tuple}");
                }
            }
            for (name, bx, t) in aliases {
                let info = VarInfo { ty: t, mutable: false, unique: format!("$alias:{bx}") };
                self.scopes.last_mut().unwrap().insert(name, info);
            }
            let single = c.body.stmts.len() == 1
                && matches!(&c.body.stmts[0].kind, StmtKind::Expr(e) if ret.is_none() || !self.never_returns(e));
            if ret != Some(Type::Void) {
                return_branch_values(&mut c.body);
            }
            if ret.is_none() {
                // Infer the result from a single-expression body.
                ret = Some(match &c.body.stmts.first() {
                    Some(Stmt { kind: StmtKind::Expr(x), .. }) if single => {
                        let mut probe = x.clone();
                        let saved_boxed = self.boxed.clone();
                        let t = self.expr(&mut probe, None)?;
                        self.boxed = saved_boxed;
                        if t == Type::Nil {
                            return Err(Diagnostic::error(x.span, "'nil' requires a contextual type"));
                        }
                        if infer_optional && t.optional_inner().is_none() { Type::optional(t) } else { t }
                    }
                    // A body with `return value`: the first return's type
                    // (see `stmt`).
                    _ if walk_stmts(&c.body, &mut |s| matches!(s.kind, StmtKind::Return(Some(_)))) => {
                        // In `compactMap`, the first return's type made optional.
                        self.nil_returns = optional_result;
                        Type::Unknown
                    }
                    _ => Type::Void,
                });
            }
            let mut rt = ret.unwrap();
            if single && rt != Type::Void {
                let st = c.body.stmts.pop().unwrap();
                let StmtKind::Expr(x) = st.kind else { unreachable!() };
                c.body.stmts.push(Stmt { kind: StmtKind::Return(Some(x)), span: st.span });
            }
            self.ret_ty = Some(rt);
            (self.in_init, self.opt_depth) = (false, 0);
            // `guard more else { return nil }; return 1`: a later value says the type.
            if rt == Type::Unknown
                && self.nil_returns
                && walk_stmts(
                    &c.body,
                    &mut |s| matches!(&s.kind, StmtKind::Return(Some(e)) if matches!(e.kind, ExprKind::Nil)),
                )
            {
                let saved_boxed = self.boxed.clone();
                self.scopes.push(HashMap::new());
                self.skip_nil_returns = true;
                let checked = self.block_in_current_scope(&mut c.body.clone());
                self.skip_nil_returns = false;
                self.scopes.pop();
                self.boxed = saved_boxed;
                checked?;
                if let Some(t) = self.ret_ty.filter(|t| *t != Type::Unknown) {
                    (rt, ret) = (t, Some(t));
                }
            }
            // `var x = x` may hide a parameter.
            self.scopes.push(HashMap::new());
            let checked = self.block_in_current_scope(&mut c.body);
            self.scopes.pop();
            checked?;
            if rt == Type::Unknown {
                rt = self.ret_ty.unwrap();
                if rt == Type::Unknown {
                    return Err(Diagnostic::error(span, "'nil' requires a contextual type"));
                }
                ret = Some(rt);
            }
            if rt != Type::Void && !block_returns(&c.body) {
                let at = last_value(&c.body, rt).unwrap_or(Span::new(span.end.saturating_sub(1), span.end));
                return Err(Diagnostic::error(at, format!("missing return in closure expected to return '{rt}'")));
            }
            Ok(())
        })();
        (self.ret_ty, self.in_init, self.opt_depth) = saved;
        (self.nil_returns, self.skip_nil_returns) = (saved_nil, saved_skip);
        (self.throw_ctx, self.try_depth) = saved_throws;
        self.rethrowing = saved_rethrowing;
        self.async_ctx.pop();
        self.await_depth = saved_await;
        self.scopes.pop();
        let ctx = self.closures.pop().unwrap();
        r?;
        if !nonescaping && let Some(cap) = ctx.captures.iter().find(|cap| self.span_type(cap.ty).is_some()) {
            return Err(Diagnostic::error(
                span,
                format!("an escaping closure cannot capture the span '{}'", source_name(&cap.name)),
            )
            .with_note("a span may not outlive the value it views"));
        }
        c.captures = ctx.captures;
        c.param_types = ptys.clone();
        c.ret_type = ret.unwrap();
        let t = Type::func_effects(ptys, c.ret_type, throwing, is_async).with_error(error);
        e.ty = t;
        Ok(t)
    }

    /// `{ [x, y = e] ... in body }` becomes
    /// `{ x, y in { ... in body } }(x, e)`: the values are evaluated (and
    /// copied) when the closure is made.
    fn capturing_closure(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let span = e.span;
        let ExprKind::Closure(c) = &mut e.kind else { unreachable!() };
        let list = std::mem::take(&mut c.capture_list);
        let mut params = Vec::new();
        let mut args = Vec::new();
        let mut types = Vec::new();
        let mut aliases = Vec::new();
        for (name, mut value) in list {
            if let ExprKind::Call { callee: Callee::Name(marker, _), args: marked, .. } = &mut value.kind
                && (marker == "__tsWeakCapture" || marker == "__tsUnownedCapture")
            {
                let weak = marker == "__tsWeakCapture";
                let inner = marked.pop().unwrap().value;
                let vspan = inner.span;
                let bx = if weak { "__WeakBox" } else { "__UnownedBox" };
                let mut call = Expr::new(
                    ExprKind::Call {
                        callee: Callee::Name(bx.into(), vspan),
                        args: vec![Arg { label: None, value: inner }],
                        target: CallTarget::Unresolved,
                    },
                    vspan,
                );
                let t = self.expr(&mut call, None).map_err(|mut d| {
                    let suffix = "' does not conform to protocol 'AnyObject'";
                    if let Some(ty) = d.message.strip_prefix("type '").and_then(|m| m.strip_suffix(suffix)) {
                        let w = if weak { "weak" } else { "unowned" };
                        d.message =
                            format!("'{w}' may only be applied to class and class-bound protocol types, not '{ty}'");
                        d.span = vspan;
                    }
                    d
                })?;
                let held = match t {
                    Type::Class(id) => self.struct_info(id).fields[0].ty,
                    _ => unreachable!(),
                };
                let boxed = format!("$box_{name}");
                aliases.push((name, boxed.clone(), held));
                params.push((boxed, None, vspan));
                types.push(t);
                args.push(Arg { label: None, value: call });
                continue;
            }
            let t = self.value(&mut value, None)?;
            if t == Type::Nil {
                return Err(Diagnostic::error(value.span, "'nil' requires a contextual type"));
            }
            if matches!(value.kind, ExprKind::InOut(_)) {
                return Err(Diagnostic::error(
                    value.span,
                    "'&' may only be used to pass an argument to inout parameter",
                ));
            }
            params.push((name, None, value.span));
            types.push(t);
            args.push(Arg { label: None, value });
        }
        let inner = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let body = Block { stmts: vec![Stmt { kind: StmtKind::Expr(inner), span }] };
        let outer = Closure {
            params,
            implicit_params: false,
            used_params: 0,
            ret: None,
            throws: false,
            is_async: false,
            trailing: false,
            delays: false,
            body,
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Unknown,
            error: None,
        };
        let mut f = Expr::new(ExprKind::Closure(Box::new(outer)), span);
        self.capture_aliases = aliases;
        let inner_want = expected.map(|t| t.optional_inner().unwrap_or(t)).filter(|t| t.func_parts().is_some());
        self.capture_want = inner_want.filter(|t| has_unknown(*t));
        let made = self.closure(&mut f, Some(Type::func(types, inner_want.unwrap_or(Type::Unknown))));
        self.capture_want = None;
        let ft = made.map_err(|mut d| {
            // (No `return` of the program's.)
            d.notes.retain(|n| d.span != span || n != "in return statement");
            d
        })?;
        let r = ft.func_parts().unwrap().1;
        *e = Expr::new(ExprKind::Call { callee: Callee::Value(Box::new(f)), args, target: CallTarget::Closure }, span);
        e.ty = r;
        Ok(r)
    }

    /// Checks the arguments of a call to a closure of type `ft`.
    fn closure_args(&mut self, args: &mut [Arg], ft: Type, span: Span) -> Result<Type> {
        let (ps, r) = ft.func_parts().unwrap();
        if let Some(a) = args.iter().find(|a| a.label.is_some()) {
            return Err(Diagnostic::error(
                a.value.span,
                format!("extraneous argument label '{}:' in call", a.label.as_deref().unwrap()),
            )
            .with_note("closures are called without argument labels"));
        }
        if args.len() != ps.len() {
            let d = if args.len() > ps.len() {
                Diagnostic::error(args[ps.len()].value.span, "extra argument in call")
            } else {
                Diagnostic::error(span, format!("missing argument #{} in call", args.len() + 1))
            };
            return Err(d.with_note(format!("the closure has type '{ft}'")));
        }
        for (a, want) in args.iter_mut().zip(ps) {
            if let Some(t) = want.inout_type() {
                self.inout_arg(a, t, true)?;
                continue;
            }
            self.expr(&mut a.value, Some(want))?;
            self.convert(&mut a.value, want)?;
        }
        Ok(r)
    }

    /// Inside a subclass member: the class and its superclass, for `super`.
    /// The name of the class, if `e` is `self` or `super` in a static member
    /// (before the member `name`).
    fn static_super(&self, e: &Expr, name: &str, at: Span) -> Result<Option<String>> {
        let Some(id) = self.static_ctx.filter(|_| self.self_ctx.is_none()) else { return Ok(None) };
        if matches!(e.kind, ExprKind::SelfRef) && self.lookup("self").is_none() {
            return Ok(Some("Self".into()));
        }
        if !matches!(&e.kind, ExprKind::Name(n) if n == "super") || !self.struct_info(id).is_class {
            return Ok(None);
        }
        let Some(pid) = self.struct_info(self.written_in(id)).superclass else {
            return Err(Diagnostic::error(e.span, "'super' members cannot be referenced in a root class"));
        };
        for (_, sig) in self.methods.iter().filter(|(k, s)| k.0 == pid && s.name == name) {
            self.check_super_member(name, sig.decl, at)?;
        }
        Ok(Some(self.struct_info(pid).name.clone()))
    }

    /// `super.x = value` or `super.x += value` as a call of the setter, if
    /// `x` has one.
    fn set_super(&mut self, target: &Expr, op: AssignOp, value: &Expr) -> Result<Option<Expr>> {
        if self.is_super_subscript(target) {
            return self.set_super_subscript(target, op, value).map(Some);
        }
        let ExprKind::Member(base, field, at) = &target.kind else { return Ok(None) };
        if !matches!(&base.kind, ExprKind::Name(n) if n == "super")
            || self.lookup("super").is_some()
            || self.self_ctx.is_none()
        {
            return Ok(None);
        }
        let (_, pid) = self.super_ctx(base.span)?;
        let getter = (pid, member_key(FuncKind::Getter, field), vec![]);
        let Some(ty) = self.methods.get(&getter).map(|s| s.ret) else { return Ok(None) };
        let setter = self.methods.iter().find(|(k, s)| k.0 == pid && s.kind == FuncKind::Setter && s.name == *field);
        let Some(sig) = setter.map(|(_, s)| s.clone()) else {
            let text = format!("cannot assign to property: '{field}' is a get-only property");
            return Err(Diagnostic::error(*at, text));
        };
        self.check_self_set(Some(("property access", field)), *at)?;
        self.check_super_member(field, sig.decl, *at)?;
        let span = target.span.to(value.span);
        let mut value = match op {
            AssignOp::Assign => value.clone(),
            AssignOp::Compound(op) => {
                Expr::new(ExprKind::Binary(op, Box::new(target.clone()), Box::new(value.clone())), span)
            }
        };
        self.value(&mut value, Some(ty))?;
        self.convert(&mut value, ty)?;
        let mut this = Expr::new(ExprKind::SelfRef, base.span);
        self.expr(&mut this, None)?;
        let mut call = Expr::new(
            ExprKind::Call {
                callee: Callee::Method(Box::new(this), field.clone(), *at),
                args: vec![Arg { label: None, value }],
                target: CallTarget::Super(sig.symbol),
            },
            span,
        );
        call.ty = Type::Void;
        Ok(Some(call))
    }

    fn super_ctx(&self, span: Span) -> Result<(StructId, StructId)> {
        let Some((id, _)) = self.self_ctx.filter(|c| self.struct_info(c.0).is_class) else {
            return Err(Diagnostic::error(span, "'super' cannot be used outside of class members"));
        };
        match self.struct_info(self.written_in(id)).superclass {
            Some(pid) => Ok((id, pid)),
            None => Err(Diagnostic::error(span, "'super' members cannot be referenced in a root class")),
        }
    }

    fn no_method(
        &self,
        id: StructId,
        name: &str,
        labels: &[Option<String>],
        name_span: Span,
        span: Span,
    ) -> Diagnostic {
        let sname = &self.struct_info(id).name;
        let mut candidates: Vec<String> =
            self.methods.iter().filter(|((sid, n, _), _)| *sid == id && n == name).map(|(_, s)| s.display()).collect();
        candidates.sort();
        if candidates.is_empty() {
            let mut d = Diagnostic::error(name_span, format!("value of type '{sname}' has no member '{name}'"));
            if self.struct_info(id).field(name).is_some() {
                d = d.with_note(format!("'{name}' is a property, not a method"));
            }
            return d;
        }
        let mut d =
            Diagnostic::error(span, format!("no '{name}' accepts the argument labels '({})'", labels_str(labels)));
        for c in candidates {
            d = d.with_note(format!("found candidate '{c}'"));
        }
        d
    }

    /// Whether `recv` is an array (checked on a copy, so it must be one
    /// that is harmless to check twice).
    fn array_receiver(&mut self, recv: &Expr) -> bool {
        plain_expr(recv) && self.expr(&mut recv.clone(), None).ok().and_then(Type::array_elem).is_some()
    }

    /// `Int.random(in: a..<b)`, `Double.random(in: r)`, `Bool.random()`:
    /// library functions.
    fn rewrite_random(&mut self, e: &mut Expr) {
        let ExprKind::Call { callee: Callee::Method(recv, name, nspan), args, .. } = &mut e.kind else { return };
        // `xs.shuffle()`
        if name == "shuffle" && args.is_empty() && self.array_receiver(recv) {
            let recv = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, *nspan));
            let span = recv.span;
            let arg = Arg { label: None, value: Expr::new(ExprKind::InOut(Box::new(recv)), span) };
            e.kind = ExprKind::Call {
                callee: Callee::Name("__tsShuffle".into(), *nspan),
                args: vec![arg],
                target: CallTarget::Unresolved,
            };
            return;
        }
        let ExprKind::Name(t) = &recv.kind else { return };
        if name != "random" || self.lookup(t).is_some() {
            return;
        }
        let nspan = *nspan;
        let call = |f: &str, args: Vec<Arg>| ExprKind::Call {
            callee: Callee::Name(f.into(), nspan),
            args,
            target: CallTarget::Unresolved,
        };
        let of = self.param(t).or_else(|| Type::numeric_by_name(t)).or((t == "Bool").then_some(Type::Bool));
        let labels: Vec<_> = args.iter().map(|a| a.label.as_deref()).collect();
        let new = match (of, &labels[..]) {
            (Some(Type::Bool), [] | [Some("using")]) => call("__tsRandomBool", std::mem::take(args)),
            (Some(n), [Some("in")] | [Some("in"), Some("using")]) if n.is_numeric() => {
                let mut args = std::mem::take(args);
                args[0].label = None;
                if args.len() == 1
                    && matches!(n, Type::Int | Type::Double)
                    && let ExprKind::Call { callee: Callee::Name(r, _), args: bounds, .. } = &mut args[0].value.kind
                    && (r == "__tsRange" || r == "__tsClosedRange")
                    && bounds.len() == 2
                {
                    // A range written out: its bounds.
                    let closed = r == "__tsClosedRange";
                    let mut all = std::mem::take(bounds);
                    all.push(Arg { label: None, value: Expr::new(ExprKind::Bool(closed), nspan) });
                    call(if n == Type::Int { "__tsRandomInt" } else { "__tsRandomDouble" }, all)
                } else {
                    let f = match n {
                        Type::Int if args.len() == 1 => "__tsRandomIntIn",
                        Type::Double => "__tsRandomDoubleIn",
                        Type::Float => "__tsRandomFloatIn",
                        _ => "__tsRandomIn",
                    };
                    let ty = TypeRef { kind: TypeRefKind::Name(n.to_string()), span: nspan };
                    let value = Box::new(Expr::new(call(f, args), e.span));
                    ExprKind::Cast { value, kind: CastKind::As, ty, target: Type::Unknown }
                }
            }
            _ => return,
        };
        e.kind = new;
    }

    /// For an array method called with a closure that throws, such as
    /// `try xs.map { try f($0) }`: the library function that does the same
    /// and rethrows (see `stdlib.rs`).
    fn throwing_array_method(&mut self, recv: &Expr, name: &str, args: &[Arg]) -> Option<&'static str> {
        let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
        let f = match (name, labels.as_slice()) {
            ("randomElement", []) => return self.array_receiver(recv).then_some("__tsRandomElement"),
            ("shuffled", []) => return self.array_receiver(recv).then_some("__tsShuffled"),
            ("flatMap", [None]) => return self.array_receiver(recv).then_some("__tsFlatMap"),
            ("lastIndex", [Some("of")]) => return self.array_receiver(recv).then_some("__tsLastIndexOf"),
            ("lastIndex", [Some("where")] | [None]) => {
                return self.array_receiver(recv).then_some("__tsLastIndexWhere");
            }
            ("last", [Some("where")] | [None]) if args.len() == 1 => {
                return self.array_receiver(recv).then_some("__tsLastWhere");
            }
            // (These have no built-in version.)
            ("min", [Some("by")] | [None]) if args.len() == 1 => {
                return self.array_receiver(recv).then_some("__tsMinBy");
            }
            ("max", [Some("by")] | [None]) if args.len() == 1 => {
                return self.array_receiver(recv).then_some("__tsMaxBy");
            }
            ("map", [None]) => "__tsMap",
            ("compactMap", [None]) => "__tsCompactMap",
            ("filter", [None]) => "__tsFilter",
            ("forEach", [None]) => "__tsForEach",
            ("allSatisfy", [None]) => "__tsAllSatisfy",
            ("contains", [Some("where")] | [None]) => "__tsContainsWhere",
            ("first", [Some("where")] | [None]) => "__tsFirstWhere",
            ("reduce", [None, None]) => "__tsReduce",
            ("removeAll", [Some("where")] | [None]) => "__tsRemoveAllWhere",
            ("sort", [Some("by")] | [None]) => "__tsSortBy",
            ("sorted", [Some("by")] | [None]) => "__tsSortedBy",
            _ => return None,
        };
        let value = &args.last()?.value;
        let throws = match &value.kind {
            ExprKind::Closure(c) => c.throws || throwing::closure_throws(&c.body),
            _ => plain_expr(value) && self.expr(&mut value.clone(), None).is_ok_and(Type::func_throws),
        };
        if !throws {
            return None;
        }
        // The receiver must be an array; one that cannot be checked twice
        // is assumed to be.
        if plain_expr(recv) && self.expr(&mut recv.clone(), None).ok().and_then(Type::array_elem).is_none() {
            return None;
        }
        Some(f)
    }

    /// Whether `e` is a value of a user `Sequence` type (without a method
    /// named `method`), found by checking a copy of it when that is harmless.
    /// (`{ ... }` is not for the `contains(_:)` of a range or a set.)
    /// (For a call of `method` with `args`: that is not a method of its own.)
    fn is_sequence(&mut self, e: &Expr, method: Option<(&String, &[Arg])>) -> bool {
        if !plain_expr(e) {
            return false;
        }
        let mut probe = e.clone();
        let t = self.expr(&mut probe, None);
        let Ok(Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else {
            return t.is_ok_and(|t| self.any_sequence(t));
        };
        self.sequence_iterator(id).is_some() && method.is_none_or(|(m, args)| !self.has_method_for(id, m, args))
    }

    /// Whether `t` is an `any Collection<Int>` or the like.
    fn any_sequence(&self, t: Type) -> bool {
        t.existential_protos().is_some_and(|ps| self.protocol_closure(ps).iter().any(|p| p == "Sequence"))
            && self.bounds(t).contains_key("Element")
    }

    /// The type of a literal that `f` starts with, for `xs.reduce(0, f)`:
    /// `plain`, or another where `f` does not take and make that.
    fn reduced_type(&mut self, f: &Expr, elem: Type, plain: Type, literal: &str) -> Option<Type> {
        let mut all = vec![plain];
        all.extend(self.added_type(f, elem));
        all.extend(Some(elem).filter(|t| t.is_numeric()));
        all.extend([Type::Double, Type::Float]);
        for name in ["Decimal", "UInt", "UInt64", "Int64", "UInt32", "Int32", "UInt8"] {
            let of = Type::numeric_by_name(name).or_else(|| self.struct_ids.get(name).map(|&id| Type::Struct(id)));
            all.extend(of.filter(|t| t.is_numeric() || self.conforms_to(*t, literal)));
        }
        if plain == Type::Double {
            all.retain(|t| t.int_info().is_none());
        }
        all.into_iter().find(|&t| {
            if !(t == plain || t.is_numeric() || self.conforms_to(t, literal)) {
                return false;
            }
            let want = Type::func(vec![t, elem], t);
            let mut f = f.clone();
            self.expr(&mut f, Some(want)).is_ok() && self.convert(&mut f, want).is_ok()
        })
    }

    /// The type of `x` for the closure `{ $0 + x }`, the function of a
    /// `reduce` over `elem`s.
    fn added_type(&mut self, f: &Expr, elem: Type) -> Option<Type> {
        let mut f = f.clone();
        let ExprKind::Closure(c) = &mut f.kind else { return None };
        let [Stmt { kind: StmtKind::Expr(e) | StmtKind::Return(Some(e)), .. }] = c.body.stmts.as_mut_slice() else {
            return None;
        };
        let ExprKind::Binary(_, _, b) = &mut e.kind else { return None };
        *e = std::mem::replace(&mut **b, Expr::new(ExprKind::Nil, e.span));
        let want = Type::func(vec![Type::Int, elem], Type::Unknown);
        let made = self.expr(&mut f, Some(want)).ok()?.func_parts()?.1;
        (!has_unknown(made)).then_some(made)
    }

    /// Whether `filter` of a `t` gives a `t` where no array is wanted.
    fn filters_to_itself(&self, t: Type) -> bool {
        t == Type::String || t.dict_types().is_some() || self.is_substring(t) || t.to_string().starts_with("Set<")
    }

    /// Whether the sequence `id` gets the method `name` from an array.
    fn is_sequence_method(&self, id: StructId, name: &str, args: &[Arg]) -> bool {
        (SEQUENCE_METHODS.contains(&name) || ARRAY_SEQUENCE_METHODS.contains(&name))
            && self.sequence_iterator(id).is_some()
            && !self.has_method_for(id, name, args)
            || concurrency::PIPE_METHODS.contains(&name)
                && self.sequence_throws(id).is_some()
                && !self.names_method(id, name, false)
    }

    /// Whether `String(e, radix: n)` is an initializer of the program's own,
    /// for other values than integers.
    fn own_radix(&mut self, e: &Expr) -> bool {
        let Some(id) = self.member_owner(Type::String) else { return false };
        let radix =
            |k: &MethodKey| k.0 == id && k.1 == "init" && matches!(k.2.as_slice(), [None, Some(l)] if l == "radix");
        self.methods.keys().any(radix) && !self.expr(&mut e.clone(), None).is_ok_and(Type::is_integer)
    }

    /// Whether `id` has a method `name` of its own that the labels (and
    /// closures) in `args` fit.
    fn has_method_for(&self, id: StructId, name: &str, args: &[Arg]) -> bool {
        if !self.names_method(id, name, args.first().is_some_and(|a| self.is_closure(&a.value))) {
            return false;
        }
        // (A parameter's label, if it has a default value, and if it may
        // take a closure.)
        let fits = |params: Vec<(&Option<String>, bool, bool)>| {
            let mut left = args.iter().peekable();
            let all = params.into_iter().all(|(label, default, closure)| {
                let fits = left.next_if(|a| match self.is_closure(&a.value) {
                    true => closure && (a.label.is_none() || a.label == *label),
                    false => a.label == *label,
                });
                fits.is_some() || default
            });
            all && left.next().is_none()
        };
        let own = |k: &MethodKey| k.0 == id && k.1 == name;
        let plain = self.methods.iter().filter(|(k, _)| own(k)).any(|(_, m)| {
            let params = m.labels.iter().zip(&m.params).enumerate();
            fits(
                params
                    .map(|(i, (l, t))| {
                        let other = t.is_numeric() || matches!(t, Type::String | Type::Bool);
                        (
                            l,
                            m.defaults.get(i).is_some_and(Option::is_some),
                            !other && !t.to_string().contains("KeyPath<"),
                        )
                    })
                    .collect(),
            )
        });
        plain
            || self.generic_methods.iter().filter(|(k, _)| own(k)).any(|(_, (decl, _))| {
                let path = |t: &TypeRef| matches!(&t.kind, TypeRefKind::Generic(n, _) if n.ends_with("KeyPath"));
                fits(decl.params.iter().map(|p| (&p.label, p.default.is_some(), !path(&p.ty))).collect())
            })
    }

    /// Whether `id` has a method `name` of its own, which may take a closure.
    fn names_method(&self, id: StructId, name: &str, closure: bool) -> bool {
        let takes = |labels: &[Option<String>]| {
            !closure || name != "contains" || labels.first().is_some_and(|l| l.as_deref() == Some("where"))
        };
        let mut all = self.methods.keys().chain(self.generic_methods.keys());
        all.any(|k| k.0 == id && k.1 == name && takes(&k.2))
    }

    /// Whether `e` is `a[i..<j]` on an array.
    fn is_array_range(&mut self, e: &Expr) -> bool {
        let ExprKind::Subscript(base, _) = &e.kind else { return false };
        slice_bounds(e).is_some() && self.expr(&mut base.clone(), None).is_ok_and(|t| t.array_elem().is_some())
    }

    /// Whether `e` is a sequence of characters other than an array or a
    /// string.
    fn gives_characters(&mut self, e: &Expr) -> bool {
        if !self.is_sequence(e, None) {
            return false;
        }
        let Ok(t) = self.expr(&mut e.clone(), None) else { return false };
        self.member_type(t, "Element", e.span).is_ok_and(|t| t == Type::Character)
    }

    /// What a `Set` holds.
    fn set_element(&self, t: Type) -> Option<Type> {
        let Type::Struct(id) = t else { return None };
        let (name, args) = self.struct_info(id).type_args.as_ref()?;
        (name == "Set").then(|| args[0])
    }

    /// Where a range with literals as its bounds, like `0..<5`, is to give
    /// `element`s: they can be of any type of number.
    fn range_of(&mut self, element: Option<Type>, e: &mut Expr) {
        if let (Some(range), Some(element)) = (literal_range(e), element.filter(|t| t.is_integer()))
            && let Ok(of) = self.generic_type(range, vec![element], e.span)
        {
            let mut all = e.clone();
            if self.expr(&mut all, Some(of)).is_ok() {
                *e = opening::checked(all, of);
            }
        }
    }

    /// Where an array of type `t` takes the elements of `e`: another kind of
    /// sequence becomes an array.
    fn array_of_sequence(&mut self, t: Type, e: &mut Expr) {
        if t.array_elem().is_none() || matches!(e.kind, ExprKind::ArrayLit(_)) {
            return;
        }
        self.range_of(t.array_elem(), e);
        let saved_boxed = self.boxed.clone();
        let vt = self.expr(&mut e.clone(), Some(t));
        self.boxed = saved_boxed;
        if vt.is_ok_and(|v| v.array_elem().is_none() && self.conforms_to(v, "Sequence")) {
            collect_sequence(e);
        }
    }

    fn check_args(&mut self, args: &mut [Arg], sig: &FuncSig) -> Result<()> {
        // Two `inout` arguments may not overlap (Swift's exclusivity rule):
        // distinct stored properties are fine, array elements are not.
        let paths: Vec<(Vec<String>, Span)> = args
            .iter()
            .filter_map(|a| match &a.value.kind {
                ExprKind::InOut(inner) => Some((access_path(inner), a.value.span)),
                _ => None,
            })
            .collect();
        for (i, (p, _)) in paths.iter().enumerate() {
            for (q, span) in &paths[i + 1..] {
                let n = p.len().min(q.len());
                if n > 0 && p[..n] == q[..n] {
                    return Err(Diagnostic::error(*span, format!("overlapping accesses to '{}'", source_name(&p[0])))
                        .with_note("pass a copy, or use a single inout argument"));
                }
            }
        }
        for (i, (a, want)) in args.iter_mut().zip(&sig.params).enumerate() {
            let inout = sig.inouts.get(i).copied().unwrap_or(false);
            if inout || matches!(a.value.kind, ExprKind::InOut(_)) {
                self.inout_arg(a, *want, inout)?;
                continue;
            }
            self.nonescaping_arg = self.is_closure(&a.value)
                && want.func_parts().is_some()
                && !sig.escaping.get(i).copied().unwrap_or(true);
            let r = self.expr(&mut a.value, Some(*want));
            self.nonescaping_arg = false;
            r?;
            if *want == Type::String && stdlib::is_library(sig.decl) {
                self.substring_text(&mut a.value)?;
            }
            self.convert(&mut a.value, *want).map_err(|d| d.with_note(format!("in call to '{}'", sig.display())))?;
            if sig.extern_c.is_some() && want.func_parts().is_some() {
                self.c_callback_arg(&a.value, *want)?;
            }
        }
        Ok(())
    }

    /// A C function pointer argument: C calls it directly, so it must be a
    /// top-level function of exactly the parameter's type, or a closure
    /// that captures nothing (as in Swift).
    fn c_callback_arg(&self, arg: &Expr, want: Type) -> Result<()> {
        let mut x = arg;
        while let ExprKind::Paren(inner) = &x.kind {
            x = inner;
        }
        let ok = match &x.kind {
            ExprKind::FuncRef(sym) => self.all_sigs.get(sym).is_some_and(|s| {
                s.owner.is_none()
                    && s.extern_c.is_none()
                    && Type::func_effects(s.params.clone(), s.ret, s.throws.is_some(), s.is_async).with_error(s.throws)
                        == want
            }),
            ExprKind::Closure(c) if !c.captures.is_empty() => {
                return Err(Diagnostic::error(
                    arg.span,
                    "a C function pointer cannot be formed from a closure that captures context",
                ));
            }
            ExprKind::Closure(c) => !c.throws && !c.is_async,
            _ => false,
        };
        if ok {
            return Ok(());
        }
        Err(Diagnostic::error(
            arg.span,
            "a C function pointer can only be formed from a reference to a 'func' or a literal closure",
        )
        .with_note(format!("pass a function of type '{want}' declared at the top level")))
    }

    /// An argument for parameter type `want`: `&place` exactly when the
    /// parameter is `inout`.
    fn inout_arg(&mut self, a: &mut Arg, want: Type, inout: bool) -> Result<()> {
        let ExprKind::InOut(inner) = &mut a.value.kind else {
            return Err(Diagnostic::error(
                a.value.span,
                format!("passing value of type '{want}' to an inout parameter requires explicit '&'"),
            ));
        };
        let t = self.expr(inner, Some(want))?;
        if !inout {
            return Err(Diagnostic::error(a.value.span, format!("'&' used with non-inout argument of type '{t}'")));
        }
        let t = if t != want { self.unwrap_implicit(inner).unwrap_or(t) } else { t };
        if t != want {
            return Err(Diagnostic::error(
                inner.span,
                format!(
                    "inout argument could be set to a value with a type other than '{t}'; use a value declared as type '{want}' instead"
                ),
            ));
        }
        self.check_assignable(inner, "pass immutable")?;
        a.value.ty = t;
        Ok(())
    }

    /// Type-checks a call to a built-in; returns `None` if `name` isn't one.
    fn builtin(&mut self, name: &str, args: &mut [Arg], span: Span, expected: Option<Type>) -> Result<Option<Type>> {
        Ok(Some(match name {
            "print" => {
                for a in args.iter_mut() {
                    match a.label.as_deref() {
                        None => {
                            let t = self.value(&mut a.value, None)?;
                            if t == Type::Nil {
                                return Err(Diagnostic::error(
                                    a.value.span,
                                    "'nil' is not compatible with expected argument type 'Any'",
                                ));
                            }
                        }
                        Some("separator") | Some("terminator") => {
                            let t = self.expr(&mut a.value, Some(Type::String))?;
                            if t != Type::String {
                                return Err(mismatch(a.value.span, t, Type::String));
                            }
                        }
                        Some(l) => {
                            return Err(Diagnostic::error(
                                a.value.span,
                                format!("extraneous argument label '{l}:' in call"),
                            ));
                        }
                    }
                }
                Type::Void
            }
            _ if Type::numeric_by_name(name).is_some() => {
                let target = Type::numeric_by_name(name).unwrap();
                // `T(integerLiteral: 5)` in generic code.
                if let [only] = args
                    && (only.label.as_deref() == Some("integerLiteral")
                        || !target.is_integer() && only.label.as_deref() == Some("floatLiteral"))
                {
                    only.label = None;
                }
                let truncating = args.len() == 1 && args[0].label.as_deref() == Some("truncatingIfNeeded");
                if args.len() != 1 || (args[0].label.is_some() && !truncating) {
                    return Err(Diagnostic::error(span, format!("'{name}(_:)' takes exactly one unlabeled argument")));
                }
                if truncating && !target.is_integer() {
                    return Err(Diagnostic::error(
                        span,
                        format!("'{name}' has no initializer 'init(truncatingIfNeeded:)'"),
                    ));
                }
                // (`Double(xs.reduce(0, +))` says nothing about the sum.)
                let hint = (!truncating && !calls_method(&args[0].value)).then_some(target);
                let t = self.expr(&mut args[0].value, hint)?;
                if truncating && !t.is_integer() {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("'{name}(truncatingIfNeeded:)' requires an integer, found '{t}'"),
                    ));
                }
                if !truncating && self.is_substring(t) {
                    self.substring_text(&mut args[0].value)?;
                    return Ok(Some(Type::optional(target)));
                }
                if t == Type::String && !truncating {
                    // Parsing: `Int("42")` is an optional.
                    return Ok(Some(Type::optional(target)));
                }
                if !t.is_numeric() {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("no exact matches in call to initializer '{name}(_:)' for type '{t}'"),
                    ));
                }
                target
            }
            "String" => {
                match args {
                    [a] if a.label.is_none() || a.label.as_deref() == Some("describing") => {
                        if a.label.is_none() && self.gives_characters(&a.value) {
                            collect_sequence(&mut a.value);
                        }
                        if a.label.is_none() {
                            self.small_scalar_call(&mut a.value);
                        }
                        self.value(&mut a.value, None)?;
                        self.substring_text(&mut a.value)?;
                        let t = a.value.ty;
                        // `String(s.unicodeScalars.filter { ... })`: the text they make.
                        if a.label.is_none() && t.array_elem().is_some_and(|u| self.is_scalar_type(u)) {
                            let at = a.value.span;
                            let all = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, at));
                            let all = vec![Arg { label: None, value: opening::checked(all, t) }];
                            a.value = Expr::new(library_members::library_call("__tsTextOfScalars".into(), all, at), at);
                            self.expr(&mut a.value, None)?;
                            strip_checked(&mut a.value);
                            return Ok(Some(Type::String));
                        }
                        // A sequence of characters that only its type tells.
                        if a.label.is_none()
                            && matches!(t, Type::Struct(_))
                            && !self.conforms_to(t, "LosslessStringConvertible")
                            && !self.is_substring(t)
                            && self.conforms_to(t, "Sequence")
                            && self.member_type(t, "Element", a.value.span).is_ok_and(|t| t == Type::Character)
                        {
                            let at = a.value.span;
                            let all = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, at));
                            a.value = opening::checked(all, t);
                            collect_sequence(&mut a.value);
                            self.expr(&mut a.value, None)?;
                            strip_checked(&mut a.value);
                            return Ok(Some(Type::String));
                        }
                        if t == Type::Nil {
                            return Err(Diagnostic::error(
                                a.value.span,
                                format!("cannot convert a value of type '{t}' to 'String'"),
                            ));
                        }
                    }
                    [a, b] if a.label.as_deref() == Some("repeating") && b.label.as_deref() == Some("count") => {
                        self.expr(&mut a.value, Some(Type::String))?;
                        self.convert(&mut a.value, Type::String)?;
                        self.expr(&mut b.value, Some(Type::Int))?;
                        self.convert(&mut b.value, Type::Int)?;
                    }
                    _ => {
                        return Err(Diagnostic::error(
                            span,
                            "'String' initializers take one value, 'describing:', or 'repeating:count:'",
                        ));
                    }
                }
                Type::String
            }
            "Character" => {
                expect_args(name, args, &[None], span)?;
                self.scalar_text(&mut args[0].value);
                let t = self.expr(&mut args[0].value, Some(Type::Character))?;
                if !matches!(t, Type::Character | Type::String) {
                    return Err(mismatch(args[0].value.span, t, Type::Character));
                }
                Type::Character
            }
            "abs" => {
                expect_args(name, args, &[None], span)?;
                let expected = expected.map(|t| t.optional_inner().unwrap_or(t));
                let t = self.expr(&mut args[0].value, expected)?;
                if !(t.is_float() || t.int_info().is_some_and(|i| i.1)) {
                    return Err(Diagnostic::error(
                        args[0].value.span,
                        format!("'abs' requires a signed number, found '{t}'"),
                    ));
                }
                t
            }
            "min" | "max" => {
                expect_args(name, args, &[None, None], span)?;
                let (a, b) = args.split_at_mut(1);
                let expected = expected.map(|t| t.optional_inner().unwrap_or(t));
                // `max(x, .pi)`
                let (of_a, of_b) = (is_implicit_member(&a[0].value), is_implicit_member(&b[0].value));
                let (mut ta, mut tb) = if of_a && !of_b {
                    let tb = self.expr(&mut b[0].value, expected)?;
                    (self.expr(&mut a[0].value, Some(tb))?, tb)
                } else {
                    let ta = self.expr(&mut a[0].value, expected)?;
                    (ta, self.expr(&mut b[0].value, if of_b { Some(ta) } else { expected })?)
                };
                let (la, lb) = (is_literal_expr(&a[0].value), is_literal_expr(&b[0].value));
                if ta != tb && tb.is_numeric() && la && (!lb || (ta == Type::Int && tb.is_float())) {
                    ta = self.expr(&mut a[0].value, Some(tb))?;
                } else if ta != tb && ta.is_numeric() && lb && (!la || (tb == Type::Int && ta.is_float())) {
                    tb = self.expr(&mut b[0].value, Some(ta))?;
                }
                if ta != tb || !ta.is_numeric() {
                    return Err(Diagnostic::error(
                        span,
                        format!("'{name}' requires two numbers of the same type, found '{ta}' and '{tb}'"),
                    ));
                }
                ta
            }
            "_tsLoad8" | "_tsLoad32" | "_tsLoad64" if self.intrinsics => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                match name {
                    "_tsLoad8" => Type::UInt8,
                    "_tsLoad32" => Type::UInt32,
                    _ => Type::UInt64,
                }
            }
            "_tsStore8" | "_tsStore32" | "_tsStore64" | "_tsWrite" | "_tsTrapWrite" if self.intrinsics => {
                expect_args(name, args, &[None, None], span)?;
                let vt = match name {
                    "_tsStore8" => Type::UInt8,
                    "_tsStore32" => Type::UInt32,
                    "_tsStore64" => Type::UInt64,
                    _ => Type::Int,
                };
                let (a, b) = args.split_at_mut(1);
                self.expr(&mut a[0].value, Some(Type::Int))?;
                self.convert(&mut a[0].value, Type::Int)?;
                self.expr(&mut b[0].value, Some(vt))?;
                self.convert(&mut b[0].value, vt)?;
                Type::Void
            }
            // Changes an element of an array that is shared (`MutableSpan`).
            "__tsSetShared" => {
                expect_args(name, args, &[None, None, None], span)?;
                let t = self.expr(&mut args[0].value, None)?;
                let elem = t.array_elem().expect("array");
                self.expr(&mut args[1].value, Some(Type::Int))?;
                self.convert(&mut args[1].value, Type::Int)?;
                self.expr(&mut args[2].value, Some(elem))?;
                self.convert(&mut args[2].value, elem)?;
                Type::Void
            }
            // The same element read, both without a check of the index.
            "__tsGetShared" => {
                expect_args(name, args, &[None, None], span)?;
                let t = self.expr(&mut args[0].value, None)?;
                self.expr(&mut args[1].value, Some(Type::Int))?;
                self.convert(&mut args[1].value, Type::Int)?;
                t.array_elem().expect("array")
            }
            // The array of numbers or `Bool`s itself, for `__tsRawLoad` and
            // `__tsRawStore`: given the width of its elements, a byte offset
            // from its first one and a size, they read and write a scalar
            // (`RawSpan`).
            "__tsRawItems" => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, None)?;
                Type::array(Type::UInt8)
            }
            "__tsRawLoad" | "__tsRawStore" => {
                let store = name == "__tsRawStore";
                expect_args(name, args, &[None; 5][..4 + store as usize], span)?;
                self.expr(&mut args[0].value, None)?;
                for a in &mut args[1..4] {
                    self.expr(&mut a.value, Some(Type::Int))?;
                    self.convert(&mut a.value, Type::Int)?;
                }
                if store {
                    self.expr(&mut args[4].value, None)?;
                    Type::Void
                } else {
                    expected.unwrap_or(Type::Void)
                }
            }
            // Where an object is, for `ObjectIdentifier`.
            "__tsObjectBits" if stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, None)?;
                Type::Int
            }
            // Where an object is, that one more reference keeps, and the
            // object there with that reference (`Unmanaged`).
            "__tsKept" if stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, None)?;
                Type::Int
            }
            "__tsTaken" if stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                expected.unwrap_or(Type::Void)
            }
            // How many references there are to the object at an address.
            "__tsReferences" if stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                Type::Int
            }
            // Memory-mapped registers (`VOLATILE`): a fixed-width integer
            // at an address, read or written exactly once.
            "__tsVolatileLoad" | "__tsVolatileStore" => {
                let store = name == "__tsVolatileStore";
                expect_args(name, args, &[None, None][..1 + store as usize], span)?;
                let (a, rest) = args.split_at_mut(1);
                self.expr(&mut a[0].value, Some(Type::UInt))?;
                self.convert(&mut a[0].value, Type::UInt)?;
                let t = if store { self.expr(&mut rest[0].value, None)? } else { expected.unwrap_or(Type::Void) };
                if t.int_info().is_none() {
                    return Err(Diagnostic::error(
                        span,
                        format!("volatile registers hold fixed-width integers, not '{t}'"),
                    ));
                }
                if store { Type::Void } else { t }
            }
            // The standard library's access to the process (see `PRELUDE`).
            // Tasks on their own stacks (see `crate::coro`): start one, and
            // let the others run.
            "__tsCoSpawn" => {
                expect_args(name, args, &[None, None], span)?;
                let t = self.expr(&mut args[0].value, None)?;
                self.expr(&mut args[1].value, Some(Type::Bool))?;
                self.convert(&mut args[1].value, Type::Bool)?;
                let Some(entry) = self.funcs.get(&("__tsCoEntry".to_string(), vec![None], vec![t])) else {
                    return Err(Diagnostic::error(span, "'__tsCoSpawn' takes a '__Coroutine'"));
                };
                self.co_entry = Some(entry.symbol.clone());
                Type::Void
            }
            "__tsCoYield" | "__tsCoCurrent" => {
                expect_args(name, args, &[], span)?;
                Type::Int
            }
            // The running task's object: what `__tsCoCurrent` tells, unless 0.
            "__tsCoSelf" => {
                expect_args(name, args, &[], span)?;
                self.resolve_type(&TypeRef { kind: TypeRefKind::Name("__Coroutine".into()), span })?
            }
            "__tsCoParkFor" => {
                expect_args(name, args, &[None, None], span)?;
                self.expr(&mut args[0].value, None)?;
                self.expr(&mut args[1].value, Some(Type::Int))?;
                self.convert(&mut args[1].value, Type::Int)?;
                Type::Int
            }
            "__tsCoSleep" => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                Type::Int
            }
            // Waiting for a change to an object, and announcing one.
            "__tsCoLock" | "__tsCoUnlock" | "__tsCoPark" | "__tsCoWake" => {
                expect_args(name, args, &[None], span)?;
                let t = self.expr(&mut args[0].value, None)?;
                if !matches!(t, Type::Class(_)) {
                    return Err(Diagnostic::error(span, format!("'{name}' takes an object, not '{t}'")));
                }
                if name == "__tsCoPark" { Type::Int } else { Type::Void }
            }
            "__tsHash" => {
                expect_args(name, args, &[None], span)?;
                let t = self.expr(&mut args[0].value, None)?;
                self.is_hashable(t);
                Type::Int
            }
            "__tsMutexLock" | "__tsMutexUnlock" => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, None)?;
                Type::Void
            }
            "__tsRandomShared" => {
                expect_args(name, args, &[], span)?;
                Type::UInt64
            }
            "__tsArgCount" | "__tsWallNanos" | "__tsMonotonicNanos" => {
                expect_args(name, args, &[], span)?;
                Type::Int
            }
            "__tsArg" => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                Type::String
            }
            // `s` to standard output (1), with what was printed before, or to
            // standard error (2): whether it worked.
            "__tsWriteStream" => {
                expect_args(name, args, &[None, None], span)?;
                for (a, t) in args.iter_mut().zip([Type::Int, Type::String]) {
                    self.expr(&mut a.value, Some(t))?;
                    self.convert(&mut a.value, t)?;
                }
                Type::Bool
            }
            "__tsReadFile" | "__tsFileExists" | "__tsRemoveFile" | "__tsWriteFile" => {
                let n = if name == "__tsWriteFile" { 2 } else { 1 };
                expect_args(name, args, &[None, None][..n], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::String))?;
                    self.convert(&mut a.value, Type::String)?;
                }
                if name == "__tsReadFile" { Type::optional(Type::String) } else { Type::Bool }
            }
            // Strings as UTF-8 bytes (`s.utf8`, `String(decoding:as:)`).
            "__tsUTF8" => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::String))?;
                self.convert(&mut args[0].value, Type::String)?;
                Type::array(Type::UInt8)
            }
            // (The second one leaves bytes that are not UTF-8 as they are.)
            "__tsStringFromUTF8" | "__tsStringFromBytes" => {
                expect_args(name, args, &[None], span)?;
                let bytes = Type::array(Type::UInt8);
                self.expr(&mut args[0].value, Some(bytes))?;
                self.convert(&mut args[0].value, bytes)?;
                Type::String
            }
            "__tsReadLine" => {
                expect_args(name, args, &[None], span)?;
                self.cond(&mut args[0].value)?;
                Type::optional(Type::String)
            }
            "_tsRead" if self.intrinsics => {
                expect_args(name, args, &[None, None], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                    self.convert(&mut a.value, Type::Int)?;
                }
                Type::Int
            }
            "_tsFileOpen" | "_tsFileRead" | "_tsFileWrite" | "_tsFileClose" | "_tsFileRemove" if self.intrinsics => {
                let n = match name {
                    "_tsFileClose" => 1,
                    "_tsFileRemove" => 2,
                    _ => 3,
                };
                expect_args(name, args, &[None, None, None][..n], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                    self.convert(&mut a.value, Type::Int)?;
                }
                Type::Int
            }
            "_tsArgsSizes" if self.intrinsics => {
                expect_args(name, args, &[], span)?;
                Type::Int
            }
            "_tsArgsGet" if self.intrinsics => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                Type::Void
            }
            "_tsThread" | "_tsParallel" if self.intrinsics => {
                expect_args(name, args, &[], span)?;
                if name == "_tsThread" { Type::Int } else { Type::Bool }
            }
            // The address of the thread's chunk and a block size.
            "_tsHeapRefill" | "_tsHeapSpill" if self.intrinsics => {
                expect_args(name, args, &[None, None], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                }
                if name == "_tsHeapRefill" { Type::Int } else { Type::Void }
            }
            // The address of the thread's chunk, the block and its size.
            "_tsHeapFree" if self.intrinsics => {
                expect_args(name, args, &[None, None, None], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                }
                Type::Void
            }
            // A task's entry function (its address) and argument.
            "_tsCallTask" if self.intrinsics => {
                expect_args(name, args, &[None, None], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                }
                Type::Void
            }
            // A function (its address) that compares two items of an array
            // for the program's function and environment.
            "_tsCallLess" if self.intrinsics => {
                expect_args(name, args, &[None; 5], span)?;
                for a in args.iter_mut() {
                    self.expr(&mut a.value, Some(Type::Int))?;
                }
                Type::Bool
            }
            "_tsMemorySize" if self.intrinsics => {
                expect_args(name, args, &[], span)?;
                Type::Int
            }
            "_tsMemoryGrow" if self.intrinsics => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Int))?;
                self.convert(&mut args[0].value, Type::Int)?;
                Type::Int
            }
            "_tsDoubleFromBits" if self.intrinsics || stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::UInt64))?;
                self.convert(&mut args[0].value, Type::UInt64)?;
                Type::Double
            }
            "_tsStrMoveEnd" if stdlib::is_library(span) => {
                expect_args(name, args, &[None; 3], span)?;
                for (a, t) in args.iter_mut().zip([Type::String, Type::Int, Type::String]) {
                    self.expr(&mut a.value, Some(t))?;
                    self.convert(&mut a.value, t)?;
                }
                Type::Void
            }
            "_tsFindCharacter" if stdlib::is_library(span) => {
                expect_args(name, args, &[None; 3], span)?;
                for (a, t) in args.iter_mut().zip([Type::String, Type::Int, Type::Character]) {
                    self.expr(&mut a.value, Some(t))?;
                    self.convert(&mut a.value, t)?;
                }
                Type::Int
            }
            // Strings by byte offset, as functions of the runtime library.
            "_tsStrCount" | "_tsGraphemeEnd" | "_tsGraphemeStart" | "_tsScalarStart" | "_tsSubstring"
            | "_tsCharacterAt" | "_tsStrByteAt"
                if stdlib::is_library(span) =>
            {
                let offsets = match name {
                    "_tsStrCount" => 0,
                    "_tsSubstring" => 2,
                    _ => 1,
                };
                expect_args(name, args, &[None; 3][..1 + offsets], span)?;
                for (i, a) in args.iter_mut().enumerate() {
                    let t = if i == 0 { Type::String } else { Type::Int };
                    self.expr(&mut a.value, Some(t))?;
                    self.convert(&mut a.value, t)?;
                }
                match name {
                    "_tsSubstring" => Type::String,
                    "_tsCharacterAt" => Type::Character,
                    "_tsStrByteAt" => Type::UInt8,
                    _ => Type::Int,
                }
            }
            "_tsDoubleBits" if stdlib::is_library(span) => {
                expect_args(name, args, &[None], span)?;
                self.expr(&mut args[0].value, Some(Type::Double))?;
                self.convert(&mut args[0].value, Type::Double)?;
                Type::UInt64
            }
            "_tsDoubleBits" | "_tsFloatBits" if self.intrinsics => {
                expect_args(name, args, &[None], span)?;
                let ft = if name == "_tsDoubleBits" { Type::Double } else { Type::Float };
                self.expr(&mut args[0].value, Some(ft))?;
                self.convert(&mut args[0].value, ft)?;
                if ft == Type::Double { Type::UInt64 } else { Type::UInt32 }
            }
            "precondition" => {
                if args.is_empty() || args.len() > 2 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(span, "'precondition' takes a condition and an optional message"));
                }
                self.cond(&mut args[0].value)?;
                if args.len() == 2 {
                    let t = self.expr(&mut args[1].value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(args[1].value.span, t, Type::String));
                    }
                }
                Type::Void
            }
            "fatalError" => {
                if args.len() > 1 || args.iter().any(|a| a.label.is_some()) {
                    return Err(Diagnostic::error(span, "'fatalError' takes an optional message"));
                }
                if let Some(a) = args.first_mut() {
                    let t = self.expr(&mut a.value, Some(Type::String))?;
                    if t != Type::String {
                        return Err(mismatch(a.value.span, t, Type::String));
                    }
                }
                Type::Void
            }
            _ => return Ok(None),
        }))
    }
}

fn expect_args(name: &str, args: &[Arg], labels: &[Option<&str>], span: Span) -> Result<()> {
    if args.len() != labels.len() || args.iter().zip(labels).any(|(a, l)| a.label.as_deref() != *l) {
        let want: String = labels.iter().map(|l| format!("{}:", l.unwrap_or("_"))).collect();
        return Err(Diagnostic::error(span, format!("call does not match '{name}({want})'")));
    }
    Ok(())
}

/// The user-written name of a uniqued variable (`x_12` -> `x`).
fn source_name(unique: &str) -> &str {
    unique.rsplit_once('_').map(|(n, _)| n).unwrap_or(unique)
}

fn mismatch(span: Span, got: Type, want: Type) -> Diagnostic {
    Diagnostic::error(span, format!("cannot convert value of type '{got}' to specified type '{want}'"))
}

fn is_str_lit(e: &Expr) -> bool {
    matches!(&e.kind, ExprKind::Str(parts) if parts.iter().all(|p| matches!(p, InterpPart::Lit(_))))
}

/// A number in the literal expression `e`, one with a fraction if there is
/// one; `e` itself if it is another expression.
fn literal_leaf(e: &Expr) -> &Expr {
    fn leaf(e: &Expr) -> &Expr {
        match &e.kind {
            ExprKind::Paren(x) | ExprKind::Unary(_, x) => leaf(x),
            ExprKind::Binary(op, a, _) if is_shift(*op) => leaf(a),
            ExprKind::Binary(_, a, b) => match leaf(a) {
                a if matches!(a.kind, ExprKind::Float(_)) => a,
                _ => leaf(b),
            },
            _ => e,
        }
    }
    if is_literal_expr(e) { leaf(e) } else { e }
}

fn is_bool_lit(e: &Expr) -> bool {
    matches!(e.kind, ExprKind::Bool(_))
}

/// True for expressions built only from number literals, whose type comes from context.
fn is_literal_expr(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_) | ExprKind::Float(_) => true,
        ExprKind::Paren(i) | ExprKind::Unary(UnOp::Neg | UnOp::BitNot, i) => is_literal_expr(i),
        ExprKind::Binary(op, l, r) if !is_comparison(*op) => {
            is_literal_expr(l) && (is_shift(*op) || is_literal_expr(r))
        }
        _ => false,
    }
}

/// Whether `e` is a number whose type the context says: one that is written,
/// or the choice of one (`big ? 10 : 1`).
fn gives_number(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Paren(i) => gives_number(i),
        ExprKind::Ternary(_, a, b) => gives_number(a) && gives_number(b),
        _ => is_literal_expr(e),
    }
}

/// Whether what `e` is depends on where it stands: a literal or an implicit
/// member.
fn takes_type(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Paren(i) => takes_type(i),
        ExprKind::ArrayLit(_) | ExprKind::DictLit(_) => true,
        ExprKind::Ternary(_, a, b) => [a, b].iter().all(|x| matches!(x.kind, ExprKind::Nil) || takes_type(x)),
        _ => gives_number(e) || is_str_lit(e) || is_implicit_member(e),
    }
}

/// Whether `e` is, or works with, what a method gives for some arguments.
fn calls_method(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Paren(i) | ExprKind::Unary(_, i) => calls_method(i),
        ExprKind::Binary(_, l, r) => calls_method(l) || calls_method(r),
        ExprKind::Call { callee: Callee::Method(..), args, .. } => !args.is_empty(),
        // (Of `self`.)
        ExprKind::Call { callee: Callee::Name(n, _), args, .. } => n == "reduce" && args.len() == 2,
        _ => false,
    }
}

/// Whether `e` is a range with literals as its bounds.
fn is_literal_range(e: &Expr) -> bool {
    literal_range(e).is_some()
}

/// The type that it is of then.
fn literal_range(e: &Expr) -> Option<&'static str> {
    match &e.kind {
        ExprKind::Paren(i) => literal_range(i),
        ExprKind::Call { callee: Callee::Name(r, _), args, .. } if args.iter().all(|a| is_literal_expr(&a.value)) => {
            match r.as_str() {
                "__tsRange" => Some("Range"),
                "__tsClosedRange" => Some("ClosedRange"),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Whether `e` is a range with texts as its bounds: `"0"..."9"`.
fn is_text_range(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Paren(i) => is_text_range(i),
        ExprKind::Call { callee: Callee::Name(r, _), args, .. } => {
            (r == "__tsRange" || r == "__tsClosedRange")
                && args.iter().all(|a| matches!(&a.value.kind, ExprKind::Str(p) if p.len() == 1))
        }
        _ => false,
    }
}

/// Checks that `op=` applies to a target of type `t`.
fn compound_ok(op: BinOp, t: Type, span: Span) -> Result<()> {
    let ok = match op {
        BinOp::Add => t.is_numeric() || t == Type::String || t.array_elem().is_some(),
        BinOp::Sub | BinOp::Mul | BinOp::Div => t.is_numeric(),
        _ => t.is_integer(),
    };
    if ok {
        return Ok(());
    }
    Err(Diagnostic::error(span, format!("binary operator '{}=' cannot be applied to type '{t}'", op.symbol())))
}

/// A way to read a call: the name (or key) of what it calls, its labels and
/// all its arguments.
type Way = (String, Vec<Option<String>>, Vec<Arg>);

/// Adds what `args` are for a function with `labels`, if it takes them and
/// `ways` has none with these labels.
fn add_way(
    ways: &mut Vec<Way>,
    name: &str,
    labels: &[Option<String>],
    defaults: &[Option<Expr>],
    passing: &[Passing],
    args: &[Arg],
) {
    let mut args = args.to_vec();
    if ways.iter().all(|w| w.1 != labels) && fill_defaults(labels, defaults, passing, &mut args) {
        ways.push((name.to_string(), labels.to_vec(), args));
    }
}

/// The names of the functions in `items` that have arguments which a call
/// can leave out.
fn names_with_defaults(items: &[Item]) -> HashSet<String> {
    let mut out = HashSet::new();
    let mut add = |fs: &[FuncDecl]| {
        for f in fs {
            if f.params.iter().any(|p| p.default.is_some() || p.variadic) {
                out.insert(f.name.split(crate::modules::MARK).next().unwrap().to_string());
            }
        }
    };
    for i in items {
        match i {
            Item::Func(f) => add(std::slice::from_ref(f)),
            Item::Struct(s) => add(&s.methods),
            Item::Enum(e) => add(&e.methods),
            Item::Extension(e) => add(&e.methods),
            _ => {}
        }
    }
    out
}

/// Whether the parameters from `start` on all have a default value or an
/// argument with their label in `args`.
fn rest_given(labels: &[Option<String>], defaults: &[Option<Expr>], start: usize, args: &[Arg]) -> bool {
    (start..labels.len()).all(|j| defaults[j].is_some() || args.iter().any(|a| a.label == labels[j]))
}

/// Inserts default values for the parameters a call leaves out, if the
/// call's labels then match `labels`. Returns whether it did.
fn fill_defaults(
    labels: &[Option<String>],
    defaults: &[Option<Expr>],
    passing: &[Passing],
    args: &mut Vec<Arg>,
) -> bool {
    let mut plan = Vec::new();
    let mut next = 0;
    let mut packs: Vec<(usize, Vec<usize>)> = Vec::new();
    for (i, l) in labels.iter().enumerate() {
        if passing.get(i) == Some(&Passing::Pack) {
            // The argument with its label and the unlabeled ones after it
            // (none: an empty array).
            let mut taken = Vec::new();
            if next < args.len() && args[next].label == *l {
                taken.push(next);
                next += 1;
                while next < args.len() && args[next].label.is_none() && !is_trailing_closure(&args[next]) {
                    taken.push(next);
                    next += 1;
                }
            }
            packs.push((i, taken));
            plan.push(None);
        } else if defaults[i].is_some()
            && matches!(passing.get(i), Some(Passing::Data | Passing::Autoclosure))
            && args.get(next).is_some_and(is_trailing_closure)
        {
            // A closure is for one of the parameters after it.
            plan.push(None);
        } else if defaults[i].is_some()
            && args.get(next).is_some_and(is_trailing_closure)
            && !rest_given(labels, defaults, i + 1, &args[next + 1..])
        {
            // One of them needs it.
            plan.push(None);
        } else if next < args.len() && args[next].label == *l {
            plan.push(Some(next));
            next += 1;
        } else if next < args.len()
            && is_trailing_closure(&args[next])
            && rest_given(labels, defaults, i + 1, &args[next + 1..])
        {
            // `t.keep { ... }` for `keep(where:)`.
            args[next].label.clone_from(l);
            plan.push(Some(next));
            next += 1;
        } else if defaults[i].is_some() {
            plan.push(None);
        } else {
            return false;
        }
    }
    if next != args.len() {
        return false;
    }
    let mut old: Vec<Option<Arg>> = std::mem::take(args).into_iter().map(Some).collect();
    for (i, p) in plan.into_iter().enumerate() {
        if let Some((_, taken)) = packs.iter().find(|(j, _)| *j == i) {
            let mut elems: Vec<Expr> = taken.iter().map(|k| old[*k].take().unwrap().value).collect();
            if let [only] = &elems[..]
                && let Some(all) = literals::given_elements(only)
            {
                args.push(Arg { label: labels[i].clone(), value: all.clone() });
                continue;
            }
            // An inherited initializer passes on the array it got.
            if elems.len() == 1 && matches!(&elems[0].kind, ExprKind::Name(n) if n.starts_with("$given")) {
                args.push(Arg { label: labels[i].clone(), value: elems.pop().unwrap() });
                continue;
            }
            let span = match (elems.first(), elems.last()) {
                (Some(a), Some(b)) => a.span.to(b.span),
                _ => Span::default(),
            };
            args.push(Arg { label: labels[i].clone(), value: Expr::new(ExprKind::ArrayLit(elems), span) });
            continue;
        }
        args.push(match p {
            Some(k) => {
                let mut arg = old[k].take().unwrap();
                if passing.get(i) == Some(&Passing::Autoclosure) {
                    arg.value = Closure::delaying(arg.value);
                }
                arg
            }
            None => Arg { label: labels[i].clone(), value: defaults[i].clone().unwrap() },
        });
    }
    true
}

/// The type of the elements of a value of the built-in type `t`, if it is
/// a sequence.
fn builtin_element(t: Type) -> Option<Type> {
    if t == Type::String {
        // A string is iterated through an array of its characters.
        Type::array(Type::Character);
        return Some(Type::Character);
    }
    let pair = |(k, v)| Type::tuple(vec![(Some("key".into()), k), (Some("value".into()), v)]);
    t.array_elem().or(t.dict_types().map(pair))
}

/// Whether two tuple types differ only in labels that one of them leaves out.
fn relabeled(have: Type, want: Type) -> bool {
    let (Some(xs), Some(ys)) = (have.tuple_elems(), want.tuple_elems()) else { return false };
    have != want
        && !xs.is_empty()
        && xs.len() == ys.len()
        && xs.iter().zip(&ys).all(|(x, y)| x.1 == y.1 && (x.0 == y.0 || x.0.is_none() || y.0.is_none()))
}

/// Whether `have` is a mutable pointer, and `want` one that only reads the
/// same.
fn only_reads(have: Type, want: Type) -> bool {
    matches!((have.pointer_info(), want.pointer_info()), (Some((a, true)), Some((b, false))) if a == b)
}

fn param_passing(f: &FuncDecl) -> Vec<Passing> {
    f.params.iter().map(Param::passing).collect()
}

/// A parameter whose type is a `~Copyable` generic parameter must say
/// whether it borrows or consumes the value.
fn noncopyable_generic_params(f: &FuncDecl) -> Result<()> {
    for p in &f.params {
        let TypeRefKind::Name(n) = &p.ty.kind else { continue };
        if f.generics.iter().any(|g| g.noncopyable && g.name == *n)
            && !p.inout
            && p.convention == ParamConvention::Default
            && !matches!(f.kind, FuncKind::Init | FuncKind::Setter)
        {
            return Err(Diagnostic::error(
                p.ty.span,
                format!("parameter of noncopyable type '{n}' must specify ownership"),
            )
            .with_note("add 'borrowing' for an immutable reference, or 'consuming' to take ownership"));
        }
    }
    Ok(())
}

/// Whether a parameter of `s` can take the closure after a call with `args`,
/// if there is one: `f { ... }` is not `f(_: Int)`.
fn takes_closure(s: &FuncSig, args: &[Arg]) -> bool {
    !has_trailing_closure(args)
        || s.params.is_empty()
        || s.params.iter().any(|&t| {
            let t = t.optional_inner().unwrap_or(t);
            !(t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character) || t.array_elem().is_some())
        })
}

/// Whether `s` has a parameter for a function of as many arguments as the
/// trailing closure in `args` has, if there is one.
fn fits_closure(s: &FuncSig, args: &[Arg]) -> bool {
    let Some(Arg { value: Expr { kind: ExprKind::Closure(c), .. }, .. }) =
        args.last().filter(|a| is_trailing_closure(a))
    else {
        return true;
    };
    let count = if c.implicit_params { c.used_params } else { c.params.len() };
    s.params.iter().any(|&t| match t.optional_inner().unwrap_or(t).func_parts() {
        Some((params, _)) => params.len() == count || matches!(params[..], [Type::Tuple(_)]),
        None => false,
    })
}

fn has_trailing_closure(args: &[Arg]) -> bool {
    args.last().is_some_and(is_trailing_closure)
}

/// An unlabeled closure written after the call's parentheses.
fn is_trailing_closure(a: &Arg) -> bool {
    a.label.is_none() && matches!(&a.value.kind, ExprKind::Closure(c) if c.trailing)
}

fn param_labels(f: &FuncDecl) -> Vec<Option<String>> {
    f.params.iter().map(|p| p.label.clone()).collect()
}

/// A type as Swift spells it inside generic arguments: `Array<Int>`.
fn swift_type_name(t: Type) -> String {
    if let Some(e) = t.array_elem() {
        return format!("Array<{}>", swift_type_name(e));
    }
    if let Some(i) = t.optional_inner() {
        return format!("Optional<{}>", swift_type_name(i));
    }
    if let Some((k, v)) = t.dict_types() {
        return format!("Dictionary<{}, {}>", swift_type_name(k), swift_type_name(v));
    }
    t.to_string()
}

/// Whether `e` is a closure that gives a value like `.zero`, whose type only
/// the result of the call that takes the closure can say.
fn gives_implicit_member(e: &Expr) -> bool {
    fn open(e: &Expr) -> bool {
        match &e.kind {
            ExprKind::ArrayLit(all) => all.first().is_some_and(open),
            ExprKind::Paren(x) => open(x),
            ExprKind::Ternary(_, a, b) => open(a) && open(b),
            // `row.map { .some($0) }`
            ExprKind::Call { callee: Callee::Name(..) | Callee::Method(..), args, .. }
                if args.last().is_some_and(|a| gives_implicit_member(&a.value)) =>
            {
                true
            }
            _ => is_implicit_member(e),
        }
    }
    let ExprKind::Closure(c) = &e.kind else { return false };
    c.ret.is_none()
        && (matches!(c.body.stmts.as_slice(), [Stmt { kind: StmtKind::Expr(e), .. }] if open(e))
            || walk_stmts(&c.body, &mut |s| matches!(&s.kind, StmtKind::Return(Some(e)) if open(e))))
}

/// Whether `e` is an empty literal, or a tuple with one.
fn says_nothing(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Tuple(all) => all.iter().any(|(_, x)| says_nothing(x)),
        _ => is_empty_literal(e),
    }
}

/// Whether `e` is `[]` or `[:]`.
fn is_empty_literal(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::ArrayLit(elems) => elems.is_empty(),
        ExprKind::DictLit(pairs) => pairs.is_empty(),
        _ => false,
    }
}

/// Whether a part of the literal `e` is `.member`, or an empty literal.
fn has_open_part(e: &Expr) -> bool {
    let open = |x: &Expr| is_implicit_member(x) || is_empty_literal(x) || has_open_part(x);
    match &e.kind {
        ExprKind::Tuple(parts) => parts.iter().any(|(_, x)| open(x)),
        ExprKind::ArrayLit(elems) => {
            !elems.is_empty() && elems.iter().all(|x| open(x) || matches!(x.kind, ExprKind::Nil))
        }
        ExprKind::Paren(x) => open(x),
        _ => false,
    }
}

fn has_unknown(t: Type) -> bool {
    t.mentions(Type::Unknown)
}

/// Matches a parameter's written type against an argument's type, binding
/// the generic parameters it mentions.
fn unify(
    tr: &TypeRef,
    t: Type,
    names: &[String],
    bound: &mut HashMap<String, Type>,
    span: Span,
    inst: &InstanceArgs,
) -> Result<()> {
    match &tr.kind {
        TypeRefKind::Name(n) if names.contains(n) => {
            if t == Type::Nil || has_unknown(t) {
                return Ok(());
            }
            let t = t.as_value();
            match bound.get(n) {
                // (A value can be an optional.)
                Some(old) if old.optional_inner() == Some(t) => Ok(()),
                Some(&old) if t.optional_inner() == Some(old) => {
                    bound.insert(n.clone(), t);
                    Ok(())
                }
                Some(&old) if inst.inherits(t, old) => Ok(()),
                Some(&old) if inst.inherits(old, t) => {
                    bound.insert(n.clone(), t);
                    Ok(())
                }
                Some(&old) if old != t => Err(Diagnostic::error(
                    span,
                    format!("conflicting arguments to generic parameter '{n}' ('{old}' vs. '{t}')"),
                )),
                Some(_) => Ok(()),
                None => {
                    bound.insert(n.clone(), t);
                    Ok(())
                }
            }
        }
        TypeRefKind::Optional(inner, _) => match t.optional_inner() {
            Some(ti) => unify(inner, ti, names, bound, span, inst),
            None => unify(inner, t, names, bound, span, inst),
        },
        TypeRefKind::Array(el) => match t.array_elem() {
            Some(te) => unify(el, te, names, bound, span, inst),
            None => Ok(()),
        },
        TypeRefKind::Dict(k, v) => match t.dict_types() {
            Some((tk, tv)) => {
                unify(k, tk, names, bound, span, inst)?;
                unify(v, tv, names, bound, span, inst)
            }
            None => Ok(()),
        },
        TypeRefKind::Tuple(es) => match t.tuple_elems() {
            Some(ts) if ts.len() == es.len() => {
                es.iter().zip(ts).try_for_each(|((_, r), (_, t))| unify(r, t, names, bound, span, inst))
            }
            _ => Ok(()),
        },
        TypeRefKind::Func(ps, r, .., e) => match t.func_parts() {
            Some((tps, tr)) if tps.len() == ps.len() => {
                ps.iter().zip(tps).try_for_each(|(p, t)| unify(p, t, names, bound, span, inst))?;
                // (One that does not throw says nothing: any `E` will do.)
                if let Some(e) = e
                    && t.func_throws()
                {
                    let error = t.func_error().unwrap_or(Type::any_error());
                    unify(e, error, names, bound, span, inst)?;
                }
                unify(r, tr, names, bound, span, inst)
            }
            // `zip(a, b).map(add)`: one tuple for all parameters.
            Some((tps, tr)) if ps.len() == 1 && tps.len() > 1 && !has_unknown(t) => {
                let mut told = bound.clone();
                let tuple = Type::tuple(tps.iter().map(|t| (None, *t)).collect());
                if unify(&ps[0], tuple, names, &mut told, span, inst).is_ok() {
                    *bound = told;
                }
                if let Some(e) = e
                    && t.func_throws()
                {
                    unify(e, t.func_error().unwrap_or(Type::any_error()), names, bound, span, inst)?;
                }
                unify(r, tr, names, bound, span, inst)
            }
            _ => Ok(()),
        },
        TypeRefKind::Generic(n, args) if n == INOUT => match t.inout_type() {
            Some(t) => unify(&args[0], t, names, bound, span, inst),
            None => Ok(()),
        },
        TypeRefKind::Generic(n, args) if args.len() == 1 && (n == "UnsafePointer" || n == "UnsafeMutablePointer") => {
            match t.pointer_info() {
                Some((t, _)) => unify(&args[0], t, names, bound, span, inst),
                None => match t {
                    Type::Struct(id) => match inst.get(&id) {
                        Some((n, ts)) if n == "__MutableSlots" || n == "__Slots" || n == slots::OWNED => {
                            unify(&args[0], ts[0], names, bound, span, inst)
                        }
                        _ => Ok(()),
                    },
                    _ => Ok(()),
                },
            }
        }
        TypeRefKind::Generic(..) | TypeRefKind::Member(..) => match t {
            Type::Struct(id) | Type::Class(id) | Type::Enum(id) => match (inst.get(&id), nested::generic_name(tr)) {
                (Some((n, ts)), Some((name, args)))
                    if *n == name && ts.len() == args.len() || key_paths::is_kind_of(n, &name) =>
                {
                    args.iter().zip(ts.clone()).try_for_each(|(a, t)| unify(a, t, names, bound, span, inst))
                }
                _ => Ok(()),
            },
            _ => Ok(()),
        },
        _ => Ok(()),
    }
}

/// The elements of the sequence `value`, as an array.
fn collected(value: Expr) -> Expr {
    let (span, args) = (value.span, vec![Arg { label: None, value }]);
    let callee = Callee::Name("__tsCollect".into(), span);
    Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
}

fn local_func_key(name: &str, labels: &[Option<String>]) -> String {
    format!("func {name}({})", labels_str(labels))
}

fn is_shift(op: BinOp) -> bool {
    matches!(op, BinOp::Shl | BinOp::Shr | BinOp::MShl | BinOp::MShr)
}

fn is_comparison(op: BinOp) -> bool {
    matches!(
        op,
        BinOp::Eq
            | BinOp::Ne
            | BinOp::Lt
            | BinOp::Le
            | BinOp::Gt
            | BinOp::Ge
            | BinOp::And
            | BinOp::Or
            | BinOp::Identical
            | BinOp::NotIdentical
    )
}

/// The built-in array methods.
const ARRAY_METHODS: [&str; 17] = [
    "append",
    "insert",
    "remove",
    "removeFirst",
    "removeLast",
    "removeAll",
    "popLast",
    "swapAt",
    "contains",
    "firstIndex",
    "reversed",
    "sorted",
    "sort",
    "min",
    "max",
    "joined",
    "enumerated",
];

/// Array methods that change their receiver in place.
pub fn is_mutating_array_op(name: &str) -> bool {
    matches!(
        name,
        "Array.append"
            | "Array.appendContentsOf"
            | "Array.insert"
            | "Array.remove"
            | "Array.removeFirst"
            | "Array.removeLast"
            | "Array.removeAll"
            | "Array.popLast"
            | "Array.sort"
            | "Array.swapAt"
            | "Array.reserve"
            | "Array.sortBy"
            | "Array.removeAllWhere"
    )
}

pub fn is_nil_lit(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Nil => true,
        ExprKind::Paren(i) => is_nil_lit(i),
        _ => false,
    }
}

/// The type of literals of the types `a` and `b` where the integers in one
/// can become the floating-point numbers of the other: `(2.5, 1)` and
/// `(2, 0)`. `None` if they differ in more than that.
fn joined_numbers(a: Type, b: Type) -> Option<Type> {
    if a == b {
        return Some(a);
    }
    if a == Type::Int && b.is_float() {
        return Some(b);
    }
    if b == Type::Int && a.is_float() {
        return Some(a);
    }
    if let (Some(x), Some(y)) = (a.array_elem(), b.array_elem()) {
        return joined_numbers(x, y).map(Type::array);
    }
    if let (Some((k, x)), Some((l, y))) = (a.dict_types(), b.dict_types()) {
        return Some(Type::dict(joined_numbers(k, l)?, joined_numbers(x, y)?));
    }
    let (xs, ys) = (a.tuple_elems()?, b.tuple_elems()?);
    if xs.len() != ys.len() || xs.iter().zip(&ys).any(|(x, y)| x.0 != y.0 && x.0.is_some() && y.0.is_some()) {
        return None;
    }
    let join =
        |(x, y): ((Option<String>, Type), (Option<String>, Type))| Some((x.0.or(y.0), joined_numbers(x.1, y.1)?));
    let all: Option<Vec<_>> = xs.into_iter().zip(ys).map(join).collect();
    all.map(Type::tuple)
}

fn is_collection_lit(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::ArrayLit(_) | ExprKind::DictLit(_) => true,
        ExprKind::Paren(i) => is_collection_lit(i),
        _ => false,
    }
}

/// `-` as a function of one value: `{ $0 - $1 }`, as the parser takes it,
/// becomes `{ -$0 }` where one parameter is wanted.
fn negation(c: &mut Closure, want: Option<&[Type]>) {
    let Some([one]) = want else { return };
    if !c.implicit_params || c.used_params != 2 || one.tuple_elems().is_some() {
        return;
    }
    let [Stmt { kind: StmtKind::Expr(e), span }] = &mut c.body.stmts[..] else { return };
    // (A written closure has braces around its body.)
    if let ExprKind::Binary(BinOp::Sub, x, y) = &e.kind
        && x.span == *span
        && y.span == *span
    {
        e.kind = ExprKind::Unary(UnOp::Neg, x.clone());
        c.used_params = 1;
    }
}

/// Whether `e` is `.member`, a chain that starts with one (`.member.next()`) or
/// one in a calculation with numbers: `-.infinity`, `.pi / 2`.
fn is_implicit_member(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::ImplicitMember(..) | ExprKind::Call { callee: Callee::ImplicitMember(..), .. } => true,
        ExprKind::Paren(i)
        | ExprKind::Unary(UnOp::Neg, i)
        | ExprKind::Member(i, _, _)
        | ExprKind::Subscript(i, _)
        | ExprKind::ForceUnwrap(i)
        | ExprKind::BindOptional(i)
        | ExprKind::OptionalEval(i)
        | ExprKind::TupleField(i, _)
        | ExprKind::Call { callee: Callee::Method(i, _, _) | Callee::Value(i), .. } => is_implicit_member(i),
        // `.pi / 2`
        ExprKind::Binary(BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div, a, b) => {
            let (of_a, of_b) = (is_implicit_member(a), is_implicit_member(b));
            (of_a || of_b) && (of_a || gives_number(a)) && (of_b || gives_number(b))
        }
        _ => false,
    }
}

/// What the chain `e` (see `is_implicit_member`) starts with, and how many
/// links follow it.
fn chain_start(mut e: &mut Expr) -> Option<(&mut Expr, usize)> {
    let mut links = 0;
    loop {
        if matches!(e.kind, ExprKind::ImplicitMember(..) | ExprKind::Call { callee: Callee::ImplicitMember(..), .. }) {
            return Some((e, links));
        }
        links += 1;
        e = match &mut e.kind {
            ExprKind::Member(base, _, _)
            | ExprKind::Subscript(base, _)
            | ExprKind::ForceUnwrap(base)
            | ExprKind::BindOptional(base)
            | ExprKind::OptionalEval(base)
            | ExprKind::TupleField(base, _)
            | ExprKind::Call { callee: Callee::Method(base, _, _) | Callee::Value(base), .. } => base,
            _ => return None,
        };
    }
}

/// The pattern inside `.some(p)` (or `p?`).
fn optional_sub(p: &Pattern) -> Option<&Pattern> {
    match &p.kind {
        PatternKind::OptionalSome(sub) => Some(sub),
        _ => None,
    }
}

/// One way a value can be, for `rows_cover`.
#[derive(Clone, Copy)]
enum CaseKey {
    Bool(bool),
    Case(usize),
    None,
    Some,
    Tuple,
    /// A value of a type without cases.
    Other,
}

/// The patterns for the `n` parts of a value with the case `key` that `p`,
/// which can fail, matches. `None` if it matches no such value.
fn parts_matched(p: &Pattern, key: CaseKey, n: usize) -> Option<Vec<Option<&Pattern>>> {
    let all = || Some(vec![None; n]);
    match (&p.kind, key) {
        (PatternKind::Expr(Expr { kind: ExprKind::Bool(x), .. }), CaseKey::Bool(b)) if *x == b => all(),
        (PatternKind::EnumCase { resolved: Some((_, idx)), subpatterns, .. }, CaseKey::Case(i)) if *idx == i => {
            if subpatterns.len() == n {
                return Some(subpatterns.iter().map(|(_, sp)| Some(sp)).collect());
            }
            if subpatterns.iter().all(|(_, sp)| irrefutable(sp)) { all() } else { None }
        }
        (PatternKind::Expr(Expr { kind: ExprKind::EnumLit(_, idx), .. }), CaseKey::Case(i)) if *idx == i => all(),
        (PatternKind::OptionalNone, CaseKey::None) => all(),
        (PatternKind::OptionalSome(sub), CaseKey::Some) => Some(vec![Some(sub)]),
        (PatternKind::Tuple(elems), CaseKey::Tuple) if elems.len() == n => Some(elems.iter().map(Some).collect()),
        _ => None,
    }
}

fn irrefutable(p: &Pattern) -> bool {
    match &p.kind {
        PatternKind::Wildcard | PatternKind::Bind { .. } => true,
        PatternKind::Tuple(elems) => elems.iter().all(irrefutable),
        _ => false,
    }
}

/// The names a pattern binds, before the type checker uniques them.
fn bound_names(p: &Pattern) -> Vec<String> {
    match &p.kind {
        PatternKind::Bind { name, .. } => vec![name.clone()],
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().flat_map(|(_, sp)| bound_names(sp)).collect(),
        PatternKind::OptionalSome(sub) | PatternKind::Cast(sub, ..) => bound_names(sub),
        PatternKind::Tuple(elems) => elems.iter().flat_map(bound_names).collect(),
        _ => Vec::new(),
    }
}

/// The variables a pattern binds, by source name, with their types.
fn bound_types(p: &Pattern, out: &mut Vec<(String, Type)>) {
    match &p.kind {
        PatternKind::Bind { name, ty, .. } => out.push((source_name(name).to_string(), *ty)),
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().for_each(|(_, sp)| bound_types(sp, out)),
        PatternKind::OptionalSome(sub) | PatternKind::Cast(sub, ..) => bound_types(sub, out),
        PatternKind::Tuple(elems) => elems.iter().for_each(|sp| bound_types(sp, out)),
        _ => {}
    }
}

/// What the assignment target `e` is a part of.
fn path_base(e: &Expr) -> Option<&Expr> {
    match &e.kind {
        ExprKind::Member(b, ..) | ExprKind::TupleField(b, _) | ExprKind::Paren(b) | ExprKind::Subscript(b, _) => {
            Some(b)
        }
        _ => None,
    }
}

/// `path_base`, `depth` times.
fn path_part(e: &mut Expr, depth: usize) -> &mut Expr {
    if depth == 0 {
        return e;
    }
    match &mut e.kind {
        ExprKind::Member(b, ..) | ExprKind::TupleField(b, _) | ExprKind::Paren(b) | ExprKind::Subscript(b, _) => {
            path_part(b, depth - 1)
        }
        _ => unreachable!("the path is at least this long"),
    }
}

/// Whether evaluating the unchecked `e` may call a function.
fn has_call(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { callee: Callee::Name(n, _), .. } if n == crate::parser::KEY_PATH => false,
        ExprKind::Call { .. } | ExprKind::Closure(_) => true,
        _ => definite::children(e).into_iter().any(has_call),
    }
}

/// The operand of a force unwrap on the path of an assignment target
/// (`d[k]` in `d[k]!.x`), not looking into subscript indices.
fn forced_in_place(e: &Expr) -> Option<&Expr> {
    match &e.kind {
        ExprKind::ForceUnwrap(inner) => Some(inner),
        ExprKind::Member(base, ..) | ExprKind::TupleField(base, _) | ExprKind::Paren(base) => forced_in_place(base),
        ExprKind::Subscript(base, _) => forced_in_place(base),
        _ => None,
    }
}

/// Whether the type-checked `e` names storage, which can change in place,
/// and not what a getter or subscript of the program's own returned.
fn is_storage(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Name(_) | ExprKind::SelfRef => true,
        ExprKind::Member(base, ..) => matches!(base.ty, Type::Class(_)) || is_storage(base),
        ExprKind::Subscript(base, _)
        | ExprKind::DictDefault(base, ..)
        | ExprKind::TupleField(base, _)
        | ExprKind::Paren(base)
        | ExprKind::ForceUnwrap(base) => is_storage(base),
        _ => false,
    }
}

/// `x?` in the optional chain `x?.append(y)`, which decides whether `y` is
/// evaluated. A call finds the storage it changes after its arguments, so the back
/// ends test `x` separately first, if doing it twice is no difference.
pub fn bound_before_arguments(chain: &Expr) -> Option<&Expr> {
    // (`f(x?.append(y))`: the call as a value, see `value_of`.)
    if let ExprKind::Tuple(all) = &chain.kind
        && let [(None, call)] = all.as_slice()
    {
        return bound_before_arguments(call);
    }
    let ExprKind::Call { callee: Callee::Method(recv, ..), args, .. } = &chain.kind else { return None };
    if args.is_empty() {
        return None;
    }
    let mut e = &**recv;
    loop {
        match &e.kind {
            ExprKind::BindOptional(_) => return Some(e).filter(|e| !has_call(e)),
            ExprKind::Member(x, ..) | ExprKind::Subscript(x, _) => e = x,
            ExprKind::TupleField(x, _) | ExprKind::Paren(x) | ExprKind::ForceUnwrap(x) => e = x,
            _ => return None,
        }
    }
}

/// Replaces the force unwrap that `forced_in_place` finds with the variable
/// `tmp`, returning its operand.
fn take_forced(e: &mut Expr, tmp: &str) -> Option<Expr> {
    match &mut e.kind {
        ExprKind::ForceUnwrap(inner) => {
            let inner = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
            e.kind = ExprKind::Name(tmp.to_string());
            Some(inner)
        }
        ExprKind::Member(base, ..) | ExprKind::TupleField(base, _) | ExprKind::Paren(base) => take_forced(base, tmp),
        ExprKind::Subscript(base, _) => take_forced(base, tmp),
        _ => None,
    }
}

/// Replaces the outermost `x?` in an assignment target's chain with the
/// variable `tmp`, returning `x`.
fn take_bound(e: &mut Expr, tmp: &str) -> Option<Expr> {
    match &mut e.kind {
        // (The first one of `a?.b?.c`, whose value the others are part of.)
        ExprKind::BindOptional(inner) if contains_bind(inner) => take_bound(inner, tmp),
        ExprKind::BindOptional(inner) => {
            let inner = std::mem::replace(&mut **inner, Expr::new(ExprKind::Nil, e.span));
            e.kind = ExprKind::Name(tmp.to_string());
            Some(inner)
        }
        ExprKind::Member(base, ..) | ExprKind::TupleField(base, _) | ExprKind::Paren(base) => take_bound(base, tmp),
        ExprKind::Subscript(base, _) => take_bound(base, tmp),
        _ => None,
    }
}

fn contains_bind(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::BindOptional(_) => true,
        ExprKind::Member(base, ..) | ExprKind::TupleField(base, _) | ExprKind::Paren(base) => contains_bind(base),
        ExprKind::Subscript(base, _) => contains_bind(base),
        _ => false,
    }
}

/// Whether `f` is declared `rethrows` for the sequence that it is a method
/// of, not for a function that it takes.
fn asks_the_sequence(f: &FuncDecl) -> bool {
    let rethrows = matches!(&f.throws, Some(Some(t)) if matches!(&t.kind, TypeRefKind::Name(n) if n == "rethrows"));
    rethrows && !sig_params_throw(f)
}

/// Whether a parameter of `f` has a throwing function type.
fn sig_params_throw(f: &FuncDecl) -> bool {
    f.params.iter().any(|p| {
        let t = match &p.ty.kind {
            TypeRefKind::Optional(inner, _) => inner,
            _ => &p.ty,
        };
        matches!(t.kind, TypeRefKind::Func(_, _, true, ..))
    })
}

fn pattern_binds(p: &Pattern) -> bool {
    match &p.kind {
        PatternKind::Bind { .. } => true,
        PatternKind::EnumCase { subpatterns, .. } => subpatterns.iter().any(|(_, sp)| pattern_binds(sp)),
        PatternKind::OptionalSome(sub) | PatternKind::Cast(sub, ..) => pattern_binds(sub),
        PatternKind::Tuple(elems) => elems.iter().any(pattern_binds),
        _ => false,
    }
}

/// Whether the checked expression `e` calls what does not return.
pub(crate) fn is_fatal_call(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { target: CallTarget::Builtin(n), .. } => n == "fatalError",
        ExprKind::Call { .. } => is_never(e.ty),
        _ => false,
    }
}

/// Whether `t` is `Never`, the type without values.
fn is_never(t: Type) -> bool {
    matches!(t, Type::Enum(id) if STRUCT_NAMES.with(|n| n.borrow()[id.0 as usize] == "Never"))
}

/// The type `Never`.
fn never_type() -> Type {
    let at = STRUCT_NAMES.with(|n| n.borrow().iter().position(|n| n == "Never"));
    at.map_or(Type::Unknown, |i| Type::Enum(StructId(i as u32)))
}

/// Whether `f`, or a function that it takes, throws a `name`.
fn throws_param(f: &FuncDecl, name: &str) -> bool {
    if matches!(&f.throws, Some(Some(e)) if matches!(&e.kind, TypeRefKind::Name(n) if n == name)) {
        return true;
    }
    f.params.iter().any(|p| type_throws(&p.ty, name))
}

/// Whether `t` is a function type that throws what `name` stands for.
fn type_throws(t: &TypeRef, name: &str) -> bool {
    let t = match &t.kind {
        TypeRefKind::Optional(inner, _) => inner,
        _ => t,
    };
    matches!(&t.kind, TypeRefKind::Func(.., Some(e)) if matches!(&e.kind, TypeRefKind::Name(n) if n == name))
}

/// The variable and stored-property path an `inout` argument accesses;
/// a subscript ends the path (any two elements may overlap).
fn access_path(e: &Expr) -> Vec<String> {
    match &e.kind {
        ExprKind::Name(n) => vec![n.clone()],
        ExprKind::SelfRef => vec!["self".into()],
        ExprKind::Paren(i) => access_path(i),
        ExprKind::Member(b, f, _) => {
            let mut p = access_path(b);
            if !within_element(b) {
                p.push(f.clone());
            }
            p
        }
        ExprKind::Subscript(b, _) | ExprKind::DictDefault(b, _, _) => access_path(b),
        _ => vec![],
    }
}

/// Whether the place `e` is an element of a collection or part of one.
fn within_element(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Subscript(..) | ExprKind::DictDefault(..) => true,
        ExprKind::Paren(b) | ExprKind::Member(b, _, _) => within_element(b),
        _ => false,
    }
}

/// A mutating method accesses its receiver for the whole call, like an
/// `inout` argument: no `inout` argument may overlap it.
fn receiver_overlap(recv: &Expr, args: &[Arg]) -> Result<()> {
    let p = access_path(recv);
    for a in args {
        if let ExprKind::InOut(inner) = &a.value.kind {
            let q = access_path(inner);
            let n = p.len().min(q.len());
            if n > 0 && p[..n] == q[..n] {
                return Err(Diagnostic::error(
                    a.value.span,
                    format!("overlapping accesses to '{}'", source_name(&p[0])),
                )
                .with_note("a mutating method has exclusive access to its receiver"));
            }
        }
    }
    Ok(())
}

/// Conservative "all paths return" analysis.
pub fn block_returns(b: &Block) -> bool {
    b.stmts.iter().any(stmt_returns)
}

fn stmt_returns(s: &Stmt) -> bool {
    match &s.kind {
        StmtKind::Return(_) | StmtKind::Throw(_) => true,
        StmtKind::Expr(e) => is_fatal_call(e),
        StmtKind::DoCatch { body, catches, .. } => {
            block_returns(body) && catches.iter().all(|c| block_returns(&c.body))
        }
        StmtKind::If { then, els: Some(els), .. } => block_returns(then) && block_returns(els),
        StmtKind::Block(b) => block_returns(b),
        StmtKind::Switch { cases, .. } => cases.iter().all(|c| block_returns(&c.body)),
        StmtKind::While { conds, body }
            if matches!(conds.as_slice(), [Cond::Expr(Expr { kind: ExprKind::Bool(true), .. })]) =>
        {
            !breaks_out(body, None, true)
        }
        StmtKind::Labeled { label, body } => match &body.kind {
            StmtKind::While { conds, body: b }
                if matches!(conds.as_slice(), [Cond::Expr(Expr { kind: ExprKind::Bool(true), .. })]) =>
            {
                !breaks_out(b, Some(label), true)
            }
            StmtKind::Switch { .. } | StmtKind::If { .. } | StmtKind::Block(_) => {
                stmt_returns(body) && !breaks_out(&Block { stmts: vec![(**body).clone()] }, Some(label), false)
            }
            _ => false,
        },
        _ => false,
    }
}

/// True if control cannot fall off the end of the block (for `guard`).
fn block_exits(b: &Block) -> bool {
    b.stmts.iter().any(|s| match &s.kind {
        StmtKind::Break(_) | StmtKind::Continue(_) => true,
        StmtKind::Labeled { body, .. } => block_exits(&Block { stmts: vec![(**body).clone()] }),
        StmtKind::If { then, els: Some(els), .. } => block_exits(then) && block_exits(els),
        StmtKind::Block(b) => block_exits(b),
        _ => stmt_returns(s),
    })
}

/// True if `b` can break out of the enclosing statement: with an unlabeled
/// `break` (when `unlabeled` holds at this level) or a `break label`.
fn breaks_out(b: &Block, label: Option<&str>, unlabeled: bool) -> bool {
    b.stmts.iter().any(|s| match &s.kind {
        StmtKind::Break(None) => unlabeled,
        StmtKind::Break(Some(l)) => Some(l.as_str()) == label,
        StmtKind::If { then, els, .. } => {
            breaks_out(then, label, unlabeled) || els.as_ref().is_some_and(|e| breaks_out(e, label, unlabeled))
        }
        StmtKind::Guard { els, .. } => breaks_out(els, label, unlabeled),
        StmtKind::Block(b) => breaks_out(b, label, unlabeled),
        StmtKind::DoCatch { body, catches, .. } => {
            breaks_out(body, label, unlabeled) || catches.iter().any(|c| breaks_out(&c.body, label, unlabeled))
        }
        StmtKind::Labeled { body, .. } => breaks_out(&Block { stmts: vec![(**body).clone()] }, label, unlabeled),
        // Inside a nested loop or switch, an unlabeled `break` targets that statement.
        StmtKind::While { body, .. }
        | StmtKind::RepeatWhile { body, .. }
        | StmtKind::ForRange { body, .. }
        | StmtKind::ForEach { body, .. } => breaks_out(body, label, false),
        StmtKind::Switch { cases, .. } => cases.iter().any(|c| breaks_out(&c.body, label, false)),
        _ => false,
    })
}

/// The marker call the parser puts in `a[i..<j]`; `allow_slices` renames it
/// to `__tsSliceIndexOk` where a copy of the elements will do.
const SLICE_INDEX: &str = "__tsSliceIndex";

/// The bounds of `a[i..<j]`.
fn slice_bounds(e: &Expr) -> Option<&[Arg]> {
    let ExprKind::Subscript(_, index) = &e.kind else { return None };
    match &index.kind {
        ExprKind::Call { callee: Callee::Name(n, _), args, .. } if n.starts_with(SLICE_INDEX) => Some(args),
        _ => None,
    }
}

/// Marks the slices that `e` uses where an `ArraySlice` and a copy of its
/// elements behave the same: the argument of `Array(_:)` and `String(_:)`,
/// and the base of members whose results do not depend on indices.
fn allow_slices(e: &mut Expr) {
    let operand = match &mut e.kind {
        ExprKind::Member(base, m, _) if matches!(m.as_str(), "count" | "isEmpty" | "first" | "last") => base,
        ExprKind::Call { callee: Callee::Method(base, m, _), .. }
            if matches!(
                m.as_str(),
                "contains"
                    | "map"
                    | "reduce"
                    | "joined"
                    | "allSatisfy"
                    | "min"
                    | "max"
                    | "sorted"
                    | "forEach"
                    | "enumerated"
            ) =>
        {
            base
        }
        ExprKind::Call { callee: Callee::Name(n, _), args, .. }
            if (n == "Array" || n == "String") && args.len() == 1 && args[0].label.is_none() =>
        {
            &mut args[0].value
        }
        _ => return,
    };
    allow_slice(operand);
}

fn allow_slice(e: &mut Expr) {
    if let ExprKind::Subscript(_, index) = &mut e.kind
        && let ExprKind::Call { callee: Callee::Name(n, _), .. } = &mut index.kind
        && n == SLICE_INDEX
    {
        *n = format!("{SLICE_INDEX}Ok");
    }
}

/// The values of the branches of an `if` or `switch` that is all of a body
/// are what the body returns.
fn return_branch_values(body: &mut Block) {
    if let [s @ Stmt { kind: StmtKind::If { .. } | StmtKind::Switch { .. }, .. }] = body.stmts.as_mut_slice()
        && crate::parser::has_branch_values(s)
    {
        crate::parser::use_branch_values(s, &mut |e| StmtKind::Return(Some(e)));
    }
}
