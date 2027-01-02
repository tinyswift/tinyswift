//! Abstract syntax tree.

use crate::diag::Span;
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::fmt;

thread_local! {
    /// Struct names by id, so `Type` can stay `Copy` and still print nicely.
    pub static STRUCT_NAMES: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
    /// Interned structural types (optionals, tuples), indexed by `TyId`.
    pub static COMPOSITES: RefCell<Vec<Composite>> = const { RefCell::new(Vec::new()) };
}

/// Index into the interned structural types.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct TyId(pub u32);

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Composite {
    Optional(Type),
    Tuple(Vec<(Option<String>, Type)>),
    Array(Type),
    Dict(Type, Type),
    /// A function type: parameter types, result type, whether it
    /// `throws`, whether it is `async`, and the `E` of `throws(E)`.
    Func(Vec<Type>, Type, bool, bool, Option<Type>),
    /// `any P & Q`: the protocols, sorted.
    Existential(Vec<String>),
    /// `UnsafeMutablePointer<T>` (mutable) or `UnsafePointer<T>`.
    Pointer(Type, bool),
    /// `inout T`, for a parameter of a function type.
    InOut(Type),
}

fn intern(c: Composite) -> TyId {
    COMPOSITES.with(|all| {
        let mut all = all.borrow_mut();
        if let Some(i) = all.iter().position(|x| *x == c) {
            return TyId(i as u32);
        }
        all.push(c);
        TyId(all.len() as u32 - 1)
    })
}

/// All structural types interned so far.
pub fn composites() -> Vec<(TyId, Composite)> {
    COMPOSITES.with(|all| all.borrow().iter().cloned().enumerate().map(|(i, c)| (TyId(i as u32), c)).collect())
}

impl Type {
    pub fn optional(inner: Type) -> Type {
        Type::Optional(intern(Composite::Optional(inner)))
    }

    pub fn tuple(elems: Vec<(Option<String>, Type)>) -> Type {
        Type::Tuple(intern(Composite::Tuple(elems)))
    }

    /// The type `Void` of a value: an empty tuple. (`Type::Void` is that of
    /// what gives no value: a function's result.)
    pub fn unit() -> Type {
        Type::tuple(Vec::new())
    }

    pub fn as_value(self) -> Type {
        if self == Type::Void { Type::unit() } else { self }
    }

    pub fn as_result(self) -> Type {
        if self == Type::unit() { Type::Void } else { self }
    }

    pub fn array(elem: Type) -> Type {
        Type::Array(intern(Composite::Array(elem)))
    }

    /// For `[T]`, returns `T`.
    pub fn array_elem(self) -> Option<Type> {
        match self {
            Type::Array(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Array(t) => Some(*t),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }

    pub fn dict(key: Type, value: Type) -> Type {
        Type::Dict(intern(Composite::Dict(key, value)))
    }

    /// For `[K: V]`, returns `(K, V)`.
    pub fn dict_types(self) -> Option<(Type, Type)> {
        match self {
            Type::Dict(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Dict(k, v) => Some((*k, *v)),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }

    /// `any P & Q`.
    pub fn existential(mut protos: Vec<String>) -> Type {
        protos.sort();
        protos.dedup();
        Type::Existential(intern(Composite::Existential(protos)))
    }

    /// For `any P & Q`, returns its protocols.
    /// Whether this is an array or a dictionary.
    pub fn is_collection(self) -> bool {
        self.array_elem().is_some() || self.dict_types().is_some()
    }

    pub fn existential_protos(self) -> Option<Vec<String>> {
        match self {
            Type::Existential(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Existential(ps) => Some(ps.clone()),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }

    pub fn pointer(pointee: Type, mutable: bool) -> Type {
        Type::Pointer(intern(Composite::Pointer(pointee, mutable)))
    }

    /// `inout T`, which only parameters of function types are. A kind of
    /// pointer: C takes the variable's address, and tinyIR its value, which
    /// the function returns.
    pub fn in_out(t: Type) -> Type {
        Type::Pointer(intern(Composite::InOut(t)))
    }

    /// For `inout T`, returns `T`.
    pub fn inout_type(self) -> Option<Type> {
        match self {
            Type::Pointer(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::InOut(t) => Some(*t),
                _ => None,
            }),
            _ => None,
        }
    }

    /// For a pointer type: the pointee type and whether it is mutable.
    pub fn pointer_info(self) -> Option<(Type, bool)> {
        match self {
            Type::Pointer(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Pointer(t, m) => Some((*t, *m)),
                _ => None,
            }),
            _ => None,
        }
    }

    pub fn func(params: Vec<Type>, ret: Type) -> Type {
        Type::func_effects(params, ret, false, false)
    }

    /// A function type that may be `throws`.
    pub fn func_maybe_throwing(params: Vec<Type>, ret: Type, throws: bool) -> Type {
        Type::func_effects(params, ret, throws, false)
    }

    /// A function type that may be `throws` and `async`.
    pub fn func_effects(params: Vec<Type>, ret: Type, throws: bool, is_async: bool) -> Type {
        Type::Func(intern(Composite::Func(params, ret.as_result(), throws, is_async, None)))
    }

    /// `any Error`
    pub fn any_error() -> Type {
        Type::Existential(intern(Composite::Existential(vec!["Error".into()])))
    }

    /// This function type with errors of type `error` only. (All errors look
    /// alike at run time: an `any Error`.)
    pub fn with_error(self, error: Option<Type>) -> Type {
        let Some((params, ret)) = self.func_parts() else { return self };
        let error = error.filter(|t| self.func_throws() && *t != Type::any_error());
        Type::Func(intern(Composite::Func(params, ret, self.func_throws(), self.func_is_async(), error)))
    }

    /// The `E` of a `throws(E)` function type.
    pub fn func_error(self) -> Option<Type> {
        match self {
            Type::Func(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Func(.., error) => *error,
                _ => None,
            }),
            _ => None,
        }
    }

    /// Whether this is an `async` function type.
    pub fn func_is_async(self) -> bool {
        match self {
            Type::Func(id) => {
                COMPOSITES.with(|all| matches!(&all.borrow()[id.0 as usize], Composite::Func(_, _, _, true, _)))
            }
            _ => false,
        }
    }

    /// Whether this is a `throws` function type.
    pub fn func_throws(self) -> bool {
        match self {
            Type::Func(id) => {
                COMPOSITES.with(|all| matches!(&all.borrow()[id.0 as usize], Composite::Func(_, _, true, ..)))
            }
            _ => false,
        }
    }

    /// For a function type, returns its parameter and result types.
    /// Whether `t` is `self` or appears anywhere inside it.
    pub fn mentions(self, t: Type) -> bool {
        if self == t {
            return true;
        }
        if let Some(i) = self.optional_inner().or(self.array_elem()).or(self.inout_type()) {
            return i.mentions(t);
        }
        if let Some((to, _)) = self.pointer_info() {
            return to.mentions(t);
        }
        if let Some((k, v)) = self.dict_types() {
            return k.mentions(t) || v.mentions(t);
        }
        if let Some(es) = self.tuple_elems() {
            return es.iter().any(|(_, e)| e.mentions(t));
        }
        if let Some((ps, r)) = self.func_parts() {
            return ps.into_iter().any(|p| p.mentions(t))
                || r.mentions(t)
                || self.func_error().is_some_and(|e| e.mentions(t));
        }
        false
    }

    pub fn func_parts(self) -> Option<(Vec<Type>, Type)> {
        match self {
            Type::Func(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Func(p, r, ..) => Some((p.clone(), *r)),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }

    /// For `T?`, returns `T`.
    /// `T` for `T`, `T?`, `T??` ...
    pub fn without_optionals(self) -> Type {
        let mut t = self;
        while let Some(inner) = t.optional_inner() {
            t = inner;
        }
        t
    }

    pub fn optional_inner(self) -> Option<Type> {
        match self {
            Type::Optional(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Optional(t) => Some(*t),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }

    pub fn tuple_elems(self) -> Option<Vec<(Option<String>, Type)>> {
        match self {
            Type::Tuple(id) => COMPOSITES.with(|all| match &all.borrow()[id.0 as usize] {
                Composite::Tuple(e) => Some(e.clone()),
                _ => unreachable!(),
            }),
            _ => None,
        }
    }
}

/// Index into the program's struct table (`Checked::structs`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct StructId(pub u32);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Type {
    Int,
    Int8,
    Int16,
    Int32,
    Int64,
    UInt,
    UInt8,
    UInt16,
    UInt32,
    UInt64,
    Float,
    Double,
    Bool,
    String,
    /// One extended grapheme cluster, stored like a `String`.
    Character,
    Void,
    Struct(StructId),
    /// A class instance: a counted reference to a heap object.
    Class(StructId),
    /// Enums share the nominal-type table (and id space) with structs.
    Enum(StructId),
    Optional(TyId),
    Tuple(TyId),
    /// `[T]`: a copy-on-write array, stored as a counted reference.
    Array(TyId),
    /// `[K: V]`: a copy-on-write hash table, stored as a counted reference.
    Dict(TyId),
    /// `(A, B) -> R`: a closure, stored as a code pointer plus a counted
    /// reference to its captured variables.
    Func(TyId),
    /// `any P`: a value of any type conforming to the protocols, stored as a
    /// counted box plus a witness table.
    Existential(TyId),
    /// `UnsafeMutablePointer<T>` / `UnsafePointer<T>`: an address, not
    /// counted. Only scalar pointees (integers, floating point, `Bool`).
    Pointer(TyId),
    /// A counted reference to a heap object that has no Swift type, such as
    /// a closure's captured variables (only tinyIR uses it).
    Object,
    /// The type of `nil` before it meets a contextual optional type.
    Nil,
    /// Placeholder before type checking.
    Unknown,
}

/// The integer types, in a fixed order.
pub const INTEGER_TYPES: [Type; 10] = [
    Type::Int,
    Type::Int8,
    Type::Int16,
    Type::Int32,
    Type::Int64,
    Type::UInt,
    Type::UInt8,
    Type::UInt16,
    Type::UInt32,
    Type::UInt64,
];

impl Type {
    /// Bit width and signedness of an integer type.
    pub fn int_info(self) -> Option<(u32, bool)> {
        Some(match self {
            Type::Int | Type::Int64 => (64, true),
            Type::Int8 => (8, true),
            Type::Int16 => (16, true),
            Type::Int32 => (32, true),
            Type::UInt | Type::UInt64 => (64, false),
            Type::UInt8 => (8, false),
            Type::UInt16 => (16, false),
            Type::UInt32 => (32, false),
            _ => return None,
        })
    }

    pub fn is_integer(self) -> bool {
        self.int_info().is_some()
    }

    pub fn is_float(self) -> bool {
        matches!(self, Type::Float | Type::Double)
    }

    /// Whether range patterns match values of this type.
    pub fn has_range_patterns(self) -> bool {
        self.is_numeric() || matches!(self, Type::String | Type::Character)
    }

    pub fn is_numeric(self) -> bool {
        self.is_integer() || self.is_float()
    }

    /// The range of values of an integer type.
    pub fn int_range(self) -> Option<(i128, i128)> {
        let (bits, signed) = self.int_info()?;
        Some(if signed { (-(1i128 << (bits - 1)), (1i128 << (bits - 1)) - 1) } else { (0, (1i128 << bits) - 1) })
    }

    /// Looks up a builtin numeric type by name.
    pub fn numeric_by_name(name: &str) -> Option<Type> {
        INTEGER_TYPES.into_iter().chain([Type::Float, Type::Double]).find(|t| t.to_string() == name)
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            Type::Int => "Int",
            Type::Int8 => "Int8",
            Type::Int16 => "Int16",
            Type::Int32 => "Int32",
            Type::Int64 => "Int64",
            Type::UInt => "UInt",
            Type::UInt8 => "UInt8",
            Type::UInt16 => "UInt16",
            Type::UInt32 => "UInt32",
            Type::UInt64 => "UInt64",
            Type::Float => "Float",
            Type::Double => "Double",
            Type::Bool => "Bool",
            Type::String => "String",
            Type::Character => "Character",
            Type::Object => "Builtin.Object",
            Type::Void => "Void",
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => {
                return STRUCT_NAMES.with(|n| f.write_str(&n.borrow()[id.0 as usize]));
            }
            Type::Optional(_) => {
                let inner = self.optional_inner().unwrap();
                return match inner {
                    Type::Optional(_) => write!(f, "Optional<{inner}>"),
                    Type::Func(_) => write!(f, "({inner})?"),
                    _ => match format!("{inner}") {
                        t if t.starts_with("any ") => write!(f, "({t})?"),
                        t => write!(f, "{t}?"),
                    },
                };
            }
            Type::Array(_) => return write!(f, "[{}]", self.array_elem().unwrap()),
            Type::Existential(_) => {
                return match self.existential_protos().unwrap() {
                    ps if ps.is_empty() => write!(f, "Any"),
                    ps if ps == ["AnyObject"] => write!(f, "AnyObject"),
                    ps if ps == ["__AnyMetatype"] => write!(f, "Any.Type"),
                    ps => {
                        // (`P.Type` is a protocol: see `sema/metatypes.rs`.)
                        let of: Option<Vec<&str>> = ps.iter().map(|p| p.strip_suffix(".Type")).collect();
                        match of {
                            Some(of) if of.len() > 1 => write!(f, "any ({}).Type", of.join(" & ")),
                            _ => write!(f, "any {}", ps.join(" & ")),
                        }
                    }
                };
            }
            Type::Pointer(_) => {
                let Some((t, m)) = self.pointer_info() else {
                    return write!(f, "inout {}", self.inout_type().unwrap());
                };
                let m = if m { "Mutable" } else { "" };
                if t == Type::Void {
                    return write!(f, "Unsafe{m}RawPointer");
                }
                return write!(f, "Unsafe{m}Pointer<{t}>");
            }
            Type::Func(_) => {
                let (ps, r) = self.func_parts().unwrap();
                let ps: Vec<String> = ps.iter().map(|p| p.to_string()).collect();
                let r = if r == Type::Void { "()".to_string() } else { r.to_string() };
                let is_async = if self.func_is_async() { " async" } else { "" };
                let throws = match self.func_error() {
                    Some(e) => format!(" throws({e})"),
                    None if self.func_throws() => " throws".into(),
                    None => String::new(),
                };
                return write!(f, "({}){is_async}{throws} -> {r}", ps.join(", "));
            }
            Type::Dict(_) => {
                let (k, v) = self.dict_types().unwrap();
                return write!(f, "[{k}: {v}]");
            }
            Type::Tuple(_) => {
                let elems = self.tuple_elems().unwrap();
                f.write_str("(")?;
                for (i, (l, t)) in elems.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    if let Some(l) = l {
                        write!(f, "{l}: ")?;
                    }
                    write!(f, "{t}")?;
                }
                return f.write_str(")");
            }
            Type::Nil => "nil",
            Type::Unknown => "<unknown>",
        };
        f.write_str(s)
    }
}

#[derive(Clone, Debug)]
pub struct TypeRef {
    pub kind: TypeRefKind,
    pub span: Span,
}

/// `inout T` as a parameter of a function type is the generic type `inout<T>`
/// (no type can have that name).
pub const INOUT: &str = "inout";

#[derive(Clone, Debug)]
pub enum TypeRefKind {
    Name(String),
    /// `T?`, or `T!` if `true`.
    Optional(Box<TypeRef>, bool),
    Tuple(Vec<(Option<String>, TypeRef)>),
    Array(Box<TypeRef>),
    Dict(Box<TypeRef>, Box<TypeRef>),
    /// `(A, B) -> R`, `(A, B) throws -> R` (the first flag) or
    /// `(A, B) async -> R` (the second); the last is the `E` of `throws(E)`.
    Func(Vec<TypeRef>, Box<TypeRef>, bool, bool, Option<Box<TypeRef>>),
    /// `Stack<Int>`: a generic type with its arguments.
    Generic(String, Vec<TypeRef>),
    /// `Stack<Int>.Node`: a member type (`T.Item` is a name).
    Member(Box<TypeRef>, String),
    /// `some P & Q`: an opaque result type (in parameter position the
    /// parser turns it into a generic parameter).
    /// `P<Int>` says what an associated type is.
    Opaque(Vec<(String, Span)>, Vec<AssocReq>),
    /// `any P & Q`.
    /// (With what `any P<Int>` says of `P`'s associated types.)
    Existential(Vec<(String, Span)>, Vec<AssocReq>),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    Shr,
    /// Wrapping arithmetic: `&+`, `&-`, `&*`.
    WAdd,
    WSub,
    WMul,
    /// Masking shifts: `&<<`, `&>>`.
    MShl,
    MShr,
    /// `===` / `!==`: whether two class references point to the same object.
    Identical,
    NotIdentical,
}

impl BinOp {
    pub fn symbol(self) -> &'static str {
        match self {
            BinOp::Add => "+",
            BinOp::Sub => "-",
            BinOp::Mul => "*",
            BinOp::Div => "/",
            BinOp::Rem => "%",
            BinOp::Eq => "==",
            BinOp::Ne => "!=",
            BinOp::Lt => "<",
            BinOp::Le => "<=",
            BinOp::Gt => ">",
            BinOp::Ge => ">=",
            BinOp::And => "&&",
            BinOp::Or => "||",
            BinOp::BitAnd => "&",
            BinOp::BitOr => "|",
            BinOp::BitXor => "^",
            BinOp::Shl => "<<",
            BinOp::Shr => ">>",
            BinOp::WAdd => "&+",
            BinOp::WSub => "&-",
            BinOp::WMul => "&*",
            BinOp::MShl => "&<<",
            BinOp::MShr => "&>>",
            BinOp::Identical => "===",
            BinOp::NotIdentical => "!==",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnOp {
    Neg,
    Not,
    BitNot,
}

#[derive(Clone, Debug)]
pub enum InterpPart {
    Lit(String),
    Expr(Expr),
}

#[derive(Clone, Debug)]
pub struct Arg {
    pub label: Option<String>,
    pub value: Expr,
}

/// What a call resolves to; filled in by the type checker.
#[derive(Clone, Debug, PartialEq)]
pub enum CallTarget {
    Unresolved,
    Builtin(String),
    Func(String),
    /// Memberwise initializer. One entry per stored property: the index of
    /// the argument that sets it, or `None` to use its default value.
    Init(StructId, Vec<Option<usize>>),
    Method {
        symbol: String,
        mutating: bool,
    },
    /// Constructing an enum case with associated values.
    EnumCase(StructId, usize),
    /// `Enum(rawValue:)`, which returns an optional.
    RawInit(StructId),
    /// `super.method(...)` or `super.init(...)`: a direct call of the
    /// superclass implementation on `self`.
    Super(String),
    /// Calling a closure value (the callee is `Callee::Value`).
    Closure,
    /// A requirement called on an `any P` value: its witness table slot.
    Witness(usize),
}

#[derive(Clone, Debug)]
pub enum Callee {
    Name(String, Span),
    /// `.name(...)`, resolved from the contextual type.
    ImplicitMember(String, Span),
    Method(Box<Expr>, String, Span),
    /// A type used as an initializer, such as `[Int](repeating: 0, count: 3)`.
    Type(TypeRef),
    /// Any expression of function type, such as `f(1)(2)`.
    Value(Box<Expr>),
}

#[derive(Clone, Debug)]
pub enum ExprKind {
    Int(i128),
    Float(f64),
    Bool(bool),
    Str(Vec<InterpPart>),
    Name(String),
    Unary(UnOp, Box<Expr>),
    Binary(BinOp, Box<Expr>, Box<Expr>),
    Call {
        callee: Callee,
        args: Vec<Arg>,
        target: CallTarget,
    },
    Member(Box<Expr>, String, Span),
    /// `consume x`: ends the local binding `x`, moving its value out.
    Consume(Box<Expr>),
    /// `try x`, `try? x`, `try! x`. After type checking, a plain `try`
    /// wraps exactly one call of a throwing function, at the root of a
    /// statement (see `sema::throws`).
    Try(TryKind, Box<Expr>),
    /// `await x`: marks the async calls in `x`.
    Await(Box<Expr>),
    /// An expression the type checker has already checked (its `ty` is
    /// set); only exists while checking the call it is part of.
    Checked(Box<Expr>),
    /// `.name`, resolved from the contextual type.
    ImplicitMember(String, Span),
    /// An enum case without associated values (set by the type checker).
    EnumLit(StructId, usize),
    /// `x.rawValue` on an enum with raw values (set by the type checker).
    RawValue(Box<Expr>),
    SelfRef,
    Nil,
    /// `x!`
    ForceUnwrap(Box<Expr>),
    /// `x?` inside an optional chain; evaluates to the unwrapped value or
    /// exits the enclosing `OptionalEval`.
    BindOptional(Box<Expr>),
    /// The extent of an optional chain such as `a?.b.c`.
    OptionalEval(Box<Expr>),
    /// `a ?? b`
    Coalesce(Box<Expr>, Box<Expr>),
    /// `c ? a : b`
    Ternary(Box<Expr>, Box<Expr>, Box<Expr>),
    /// `(a, b)` or `(x: a, y: b)`
    Tuple(Vec<(Option<String>, Expr)>),
    /// `t.0` (the index is resolved from labels by the type checker).
    TupleField(Box<Expr>, usize),
    /// Wraps a value into an optional (inserted by the type checker).
    InjectOptional(Box<Expr>),
    Paren(Box<Expr>),
    /// `[a, b, c]`
    ArrayLit(Vec<Expr>),
    /// `base[index]`
    Subscript(Box<Expr>, Box<Expr>),
    /// `x is T`, `x as T`, `x as? T`, `x as! T`; `target` is filled in by
    /// the type checker.
    Cast {
        value: Box<Expr>,
        kind: CastKind,
        ty: TypeRef,
        target: Type,
    },
    /// A class reference (or optional one) viewed as a superclass type
    /// (inserted by the type checker).
    Upcast(Box<Expr>),
    /// A concrete value wrapped as an `any P` value (inserted by the type
    /// checker).
    Erase(Box<Expr>),
    /// `&x`: an argument for an `inout` parameter.
    InOut(Box<Expr>),
    /// `[k: v, ...]` (`[:]` when empty)
    DictLit(Vec<(Expr, Expr)>),
    /// `dict[key, default: value]`
    DictDefault(Box<Expr>, Box<Expr>, Box<Expr>),
    /// `{ (x: Int) -> Int in ... }`
    Closure(Box<Closure>),
    /// A named function used as a value (set by the type checker).
    FuncRef(String),
    /// Storage whose accesses the running program checks for overlaps (set
    /// by `sema::exclusivity`): a variable's name, or the object whose
    /// stored property is accessed.
    Access(Box<Expr>, Access),
    /// A specialized generic type used as a value, as in
    /// `Either<Int, String>.left(1)`; the type checker turns it into a name.
    TypeExpr(TypeRef),
}

/// What `ExprKind::Access` accesses, and how.
#[derive(Clone, Debug, PartialEq)]
pub struct Access {
    /// What to call the storage in messages.
    pub name: String,
    /// The index of the stored property accessed, for an object.
    pub field: Option<usize>,
    /// A number for a global variable, different from all others'.
    pub number: usize,
    pub write: bool,
    /// The access lasts for the call that this is an argument (or the
    /// receiver) of. Otherwise it is over at once.
    pub long: bool,
    /// The variable for an access that lasts until `__tsAccessDrop` is
    /// called with it (see `sema::holds`).
    pub hold: Option<String>,
}

/// A variable a closure captures.
#[derive(Clone, Debug, PartialEq)]
pub struct Capture {
    /// The variable's unique name, or `self`.
    pub name: String,
    pub ty: Type,
    /// Captured by reference through a shared heap box (a `var`); otherwise
    /// the closure holds its own copy.
    pub boxed: bool,
}

#[derive(Clone, Debug)]
pub struct Closure {
    /// Parameters; `None` types are inferred from context.
    pub params: Vec<(String, Option<TypeRef>, Span)>,
    /// No `in` header: parameters are `$0`, `$1`, ...
    pub implicit_params: bool,
    /// How many parameters its body uses, by the highest of `$0`, `$1`, ...
    pub used_params: usize,
    pub ret: Option<TypeRef>,
    /// Written `throws`, or (after type checking) a body that throws.
    pub throws: bool,
    /// The `E` of `{ () throws(E) in ... }`.
    pub error: Option<TypeRef>,
    /// Written `async`, or (after type checking) an async closure.
    pub is_async: bool,
    /// Written after the call's parentheses: `f(x) { ... }`. Such a
    /// closure may stand for a labeled last parameter.
    pub trailing: bool,
    /// The argument of an `@autoclosure` parameter.
    pub delays: bool,
    pub body: Block,
    /// Filled in by the type checker.
    pub symbol: String,
    /// `[x, y = e]`: values copied when the closure is made (the type
    /// checker turns these into parameters of an enclosing closure).
    pub capture_list: Vec<(String, Expr)>,
    pub captures: Vec<Capture>,
    pub param_types: Vec<Type>,
    pub ret_type: Type,
}

impl Closure {
    /// The closure that an `@autoclosure` parameter gets for `value`.
    pub fn delaying(value: Expr) -> Expr {
        let span = value.span;
        Expr::new(ExprKind::Closure(Box::new(Closure { delays: true, ..Closure::of(value) })), span)
    }

    /// `{ value }`.
    pub fn of(value: Expr) -> Closure {
        let span = value.span;
        Closure {
            params: Vec::new(),
            implicit_params: true,
            used_params: 0,
            ret: None,
            is_async: false,
            throws: false,
            trailing: false,
            delays: false,
            body: Block { stmts: vec![Stmt { kind: StmtKind::Expr(value), span }] },
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Unknown,
            error: None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TryKind {
    Plain,
    /// `try?`: `nil` on error.
    Optional,
    /// `try!`: traps on error.
    Forced,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CastKind {
    Is,
    As,
    AsOptional,
    AsForced,
}

#[derive(Clone, Debug)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
    /// Filled in by the type checker.
    pub ty: Type,
}

impl Expr {
    /// `self as t`.
    pub fn converted(self, t: TypeRef) -> Expr {
        let span = self.span;
        let kind = ExprKind::Cast { value: Box::new(self), kind: CastKind::As, ty: t, target: Type::Unknown };
        Expr::new(kind, span)
    }

    /// What stands for the missing bound of a one-sided range pattern.
    pub fn no_bound(at: usize) -> Expr {
        Expr::new(ExprKind::Nil, Span { start: at, end: at })
    }

    pub fn is_no_bound(&self) -> bool {
        matches!(self.kind, ExprKind::Nil) && self.span.start == self.span.end
    }

    pub fn new(kind: ExprKind, span: Span) -> Self {
        Expr { kind, span, ty: Type::Unknown }
    }

    /// `x` in `((x))`.
    pub fn without_parens(&self) -> &Expr {
        match &self.kind {
            ExprKind::Paren(x) => x.without_parens(),
            _ => self,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AssignOp {
    Assign,
    Compound(BinOp),
}

#[derive(Clone, Debug)]
pub enum StmtKind {
    VarDecl {
        mutable: bool,
        name: String,
        name_span: Span,
        ty: Option<TypeRef>,
        init: Option<Expr>,
        /// Filled in by the type checker.
        resolved: Type,
    },
    Assign {
        target: Expr,
        op: AssignOp,
        value: Expr,
    },
    Expr(Expr),
    If {
        conds: Vec<Cond>,
        then: Block,
        els: Option<Block>,
    },
    Guard {
        conds: Vec<Cond>,
        els: Block,
    },
    /// `let (a, b) = t`
    TupleDecl {
        mutable: bool,
        names: Vec<Option<(String, Span)>>,
        init: Expr,
        /// Element types, filled in by the type checker.
        types: Vec<Type>,
    },
    Switch {
        subject: Expr,
        cases: Vec<SwitchCase>,
    },
    RepeatWhile {
        body: Block,
        cond: Expr,
    },
    While {
        conds: Vec<Cond>,
        body: Block,
    },
    ForRange {
        var: Option<String>,
        var_span: Span,
        lo: Expr,
        hi: Expr,
        inclusive: bool,
        body: Block,
    },
    /// `for x in seq` or `for (a, b) in seq` over an array.
    ForEach {
        /// The bound names (`None` for `_`); more than one for a tuple pattern.
        vars: Vec<Option<(String, Span)>>,
        tuple: bool,
        seq: Expr,
        body: Block,
        /// Element type, filled in by the type checker.
        elem: Type,
    },
    Return(Option<Expr>),
    /// `break` / `continue`, optionally with a statement label.
    Break(Option<String>),
    Continue(Option<String>),
    Block(Block),
    /// `defer { ... }`: runs when the enclosing scope exits.
    Defer(Block),
    /// `throw value` (converted to `any Error` by the type checker).
    Throw(Expr),
    /// `do { ... } catch ... { ... }`.
    DoCatch {
        /// `do throws(E) { ... }`.
        throws: Option<TypeRef>,
        body: Block,
        catches: Vec<CatchClause>,
        /// The hidden variable holding the caught error (set by the type
        /// checker).
        error_var: String,
    },
    /// A function declared inside a function body.
    LocalFunc(Box<FuncDecl>),
    /// `label: while ...` (also `for`, `repeat`, `switch`, `if`, `do`).
    Labeled {
        label: String,
        body: Box<Stmt>,
    },
}

/// One element of a condition list: `if let x = y, x > 0 { ... }`.
#[derive(Clone, Debug)]
pub enum Cond {
    Expr(Expr),
    /// `let name = value` (or `let name` shorthand, where `value` is `name`).
    Let {
        mutable: bool,
        name: String,
        name_span: Span,
        value: Expr,
        ty: Type,
    },
    /// `case pattern = value`, binding the pattern's names.
    Case {
        pattern: Box<Pattern>,
        value: Expr,
    },
}

impl Cond {
    pub fn value(&self) -> &Expr {
        let (Cond::Expr(value) | Cond::Let { value, .. } | Cond::Case { value, .. }) = self;
        value
    }

    pub fn value_mut(&mut self) -> &mut Expr {
        let (Cond::Expr(value) | Cond::Let { value, .. } | Cond::Case { value, .. }) = self;
        value
    }
}

/// `catch pattern where guard { body }`.
#[derive(Clone, Debug)]
pub struct CatchClause {
    /// `catch E.case(...)` / `catch let e as E` / `catch is E`: the type the
    /// error must have.
    pub ty: Option<TypeRef>,
    /// Matched against the error (of type `ty`, or `any Error`); `None` for
    /// a bare `catch`, which binds `error`.
    pub pattern: Option<Pattern>,
    pub guard: Option<Expr>,
    pub body: Block,
    pub span: Span,
    /// Set by the type checker: `error as? ty`.
    pub cast: Option<Expr>,
}

#[derive(Clone, Debug)]
pub struct SwitchCase {
    /// Empty for `default:`.
    pub patterns: Vec<Pattern>,
    pub guard: Option<Expr>,
    pub body: Block,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub enum PatternKind {
    Wildcard,
    /// `let x` / `var x`. The name is uniqued by the type checker.
    Bind {
        name: String,
        mutable: bool,
        ty: Type,
    },
    /// An expression compared with `==`.
    Expr(Expr),
    Range {
        lo: Expr,
        hi: Expr,
        inclusive: bool,
    },
    /// `.case(sub, ...)` or `Type.case(...)`.
    EnumCase {
        type_name: Option<String>,
        case: String,
        subpatterns: Vec<(Option<String>, Pattern)>,
        /// Filled in by the type checker.
        resolved: Option<(StructId, usize)>,
    },
    /// `.some(p)` or `p?` on an optional (made from `EnumCase` by the type checker).
    OptionalSome(Box<Pattern>),
    /// `.none` or `nil` on an optional.
    OptionalNone,
    /// `(p, q)` on a tuple.
    Tuple(Vec<Pattern>),
    /// `p as T`, or `is T` with a wildcard: the value as a `T`. The type
    /// checker fills in the value's type and what it is cast to.
    Cast(Box<Pattern>, TypeRef, [Type; 2]),
}

#[derive(Clone, Debug)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

#[derive(Clone, Debug, Default)]
pub struct Block {
    pub stmts: Vec<Stmt>,
}

#[derive(Clone, Debug)]
pub struct Param {
    /// External argument label; `None` for `_`.
    pub label: Option<String>,
    pub name: String,
    pub ty: TypeRef,
    pub span: Span,
    /// `= value`: callers may leave the argument out.
    pub default: Option<Expr>,
    /// `inout T`: the argument is passed by reference (`&x`).
    pub inout: bool,
    /// `borrowing T` / `consuming T` (required for noncopyable types).
    pub convention: ParamConvention,
    /// `@escaping`: a closure argument may outlive the call.
    pub escaping: bool,
    /// `xs: Int...`: the arguments in its place are passed as an array
    /// (the parameter's type, `[Int]`).
    pub variadic: bool,
    /// `@autoclosure`: the argument is an expression that the function
    /// evaluates by calling the parameter.
    pub autoclosure: bool,
}

/// How a call's arguments become the argument of a parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Passing {
    /// One argument, as it is written.
    Value,
    /// The arguments of a variadic parameter: an array.
    Pack,
    /// The expression for an `@autoclosure` parameter: a closure.
    Autoclosure,
    /// Like `Value`, but no closure: the type is one without functions.
    Data,
}

impl Passing {
    pub fn is_as_written(self) -> bool {
        matches!(self, Passing::Value | Passing::Data)
    }
}

impl Expr {
    /// Whether a parameter with `self` as its default takes no function,
    /// whatever its type is.
    fn is_no_function(&self) -> bool {
        match &self.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Str(_)
            | ExprKind::ArrayLit(_)
            | ExprKind::DictLit(_)
            | ExprKind::ImplicitMember(..) => true,
            // `#function`
            ExprKind::Name(n) => n.starts_with('#'),
            ExprKind::Call { callee: Callee::ImplicitMember(..), .. } => true,
            ExprKind::Call { callee: Callee::Name(n, _), .. } => n.starts_with(char::is_uppercase),
            _ => false,
        }
    }
}

impl TypeRef {
    /// Whether the type is known to hold no function: a trailing closure
    /// belongs to another parameter.
    pub fn is_data(&self) -> bool {
        match &self.kind {
            TypeRefKind::Generic(n, _) => n != INOUT,
            TypeRefKind::Array(_) | TypeRefKind::Dict(..) | TypeRefKind::Tuple(_) => true,
            TypeRefKind::Optional(t, _) => t.is_data(),
            TypeRefKind::Name(n) => {
                let number = n.strip_prefix('U').unwrap_or(n).strip_prefix("Int");
                number.is_some_and(|bits| matches!(bits, "" | "8" | "16" | "32" | "64"))
                    || matches!(n.as_str(), "Bool" | "String" | "Character" | "Float" | "Double")
            }
            _ => false,
        }
    }
}

impl Param {
    pub fn passing(&self) -> Passing {
        match self {
            Param { variadic: true, .. } => Passing::Pack,
            Param { autoclosure: true, .. } => Passing::Autoclosure,
            Param { ty, .. } if ty.is_data() => Passing::Data,
            Param { default: Some(d), .. } if d.is_no_function() => Passing::Data,
            _ => Passing::Value,
        }
    }
}

/// How a parameter receives its argument.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ParamConvention {
    /// No modifier: borrowed, and only allowed for copyable types.
    Default,
    Borrowing,
    /// The callee takes ownership; the argument is consumed.
    Consuming,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FuncKind {
    Normal,
    /// `static func`
    Static,
    /// `init(...)`: a mutating method on a fresh value, returning it.
    Init,
    /// Getter of a computed property named `name`.
    Getter,
    /// Getter of a static computed property.
    StaticGetter,
    /// Setter of a computed property; its one parameter is the new value.
    Setter,
    /// `deinit { }` of a class.
    Deinit,
}

impl FuncDecl {
    /// Whether this is the memberwise initializer of a noncopyable struct,
    /// and `default` the value that it takes for a stored property if there
    /// is no argument: then the property does not start with it.
    pub fn takes_default(&self, default: &Expr) -> bool {
        self.kind == FuncKind::Init
            && default.span != Span::default()
            && self.params.iter().any(|p| p.default.as_ref().is_some_and(|d| d.span == default.span))
    }
}

#[derive(Clone, Debug)]
pub struct FuncDecl {
    /// Declared with `override`.
    pub is_override: bool,
    /// A `consuming func`: the method takes ownership of `self`.
    pub consuming: bool,
    /// `throws` (`Some(None)`) or `throws(E)` (`Some(Some(E))`).
    /// `@_extern(c, "name")`: a C function, declared without a body;
    /// the C symbol name. For `@_extern(wasm, ...)`, see `wasm_import`.
    pub extern_c: Option<String>,
    /// `async`: callers must `await` it.
    pub is_async: bool,
    pub throws: Option<Option<TypeRef>>,
    pub mutating: bool,
    pub kind: FuncKind,
    /// Unique symbol, filled in by the type checker.
    pub symbol: String,
    pub name: String,
    pub name_span: Span,
    /// `<T, U: Comparable>` plus any `where` requirements.
    pub generics: Vec<GenericParam>,
    /// What the type arguments of the type it belongs to must meet for the
    /// type to have this member: from `extension Box where T: P` or from
    /// the member's own `where`.
    pub requires: Vec<Requirement>,
    pub params: Vec<Param>,
    pub ret: Option<TypeRef>,
    pub body: Block,
    /// Where the body ends, if not where the declaration does: that of
    /// `get { ... }` in a property.
    pub body_end: Option<usize>,
    pub span: Span,
}

/// `T: P & Q`, `T == Int`, `T.Item: P` or `T.Item == Int` in the `where` of
/// an extension or a member.
#[derive(Clone, Debug)]
pub struct Requirement {
    pub name: String,
    pub span: Span,
    /// `Item`, or `Item.Element`
    pub member: Option<(String, Span)>,
    pub kind: RequirementKind,
}

impl Requirement {
    /// `T.Item`
    pub fn path(&self) -> String {
        match &self.member {
            Some((m, _)) => format!("{}.{m}", self.name),
            None => self.name.clone(),
        }
    }
}

#[derive(Clone, Debug)]
pub enum RequirementKind {
    Conforms(Vec<(String, Span)>),
    Same(TypeRef),
    /// `T: Base<Int>`, an instance of a generic class.
    Inherits(TypeRef),
}

/// A generic parameter and the protocols it must conform to.
#[derive(Clone, Debug)]
pub struct GenericParam {
    pub name: String,
    pub span: Span,
    pub constraints: Vec<(String, Span)>,
    /// `where` requirements on this parameter's associated types.
    pub assoc_reqs: Vec<AssocReq>,
    /// `T: ~Copyable`: may be bound to a noncopyable type.
    pub noncopyable: bool,
}

/// How a stored property holds a class reference.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Ownership {
    Strong,
    /// Does not keep the object alive; becomes `nil` when it is destroyed.
    Weak,
    /// Does not keep the object alive; must not outlive it.
    Unowned,
}

#[derive(Clone, Debug)]
pub struct FieldDecl {
    pub mutable: bool,
    pub ownership: Ownership,
    pub name: String,
    pub name_span: Span,
    pub ty: Option<TypeRef>,
    pub default: Option<Expr>,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct StructDecl {
    pub is_class: bool,
    /// `struct S: ~Copyable`: values are moved, never copied, and may have
    /// a `deinit`.
    pub noncopyable: bool,
    /// `actor A`: a class whose state only its own methods touch directly.
    pub is_actor: bool,
    /// `class B: A`
    pub superclass: Option<(String, Span)>,
    /// `Int` in `class B: A<Int>`
    pub superclass_args: Vec<TypeRef>,
    /// Protocols the type conforms to.
    pub conforms: Vec<(String, Span)>,
    pub name: String,
    pub name_span: Span,
    pub generics: Vec<GenericParam>,
    pub fields: Vec<FieldDecl>,
    pub methods: Vec<FuncDecl>,
    pub statics: Vec<StaticDecl>,
}

/// `static let` / `static var`: a global scoped to its type.
#[derive(Clone, Debug)]
pub struct StaticDecl {
    pub mutable: bool,
    pub name: String,
    pub name_span: Span,
    pub ty: Option<TypeRef>,
    pub init: Expr,
    /// Global symbol and type, filled in by the type checker.
    pub unique: String,
    pub resolved: Type,
}

#[derive(Clone, Debug)]
pub struct EnumCaseDecl {
    pub name: String,
    pub span: Span,
    pub payload: Vec<(Option<String>, TypeRef)>,
    /// The default values of the payload.
    pub defaults: Vec<Option<Expr>>,
    pub raw: Option<Expr>,
    /// `indirect case`, or any case of an `indirect enum`: the payload is
    /// stored out of line, so the enum can contain itself.
    pub indirect: bool,
}

#[derive(Clone, Debug)]
pub struct EnumDecl {
    pub name: String,
    pub name_span: Span,
    pub generics: Vec<GenericParam>,
    pub conforms: Vec<(String, Span)>,
    pub raw_type: Option<TypeRef>,
    /// `enum E: ~Copyable`: values are moved, never copied.
    pub noncopyable: bool,
    pub cases: Vec<EnumCaseDecl>,
    pub methods: Vec<FuncDecl>,
    pub statics: Vec<StaticDecl>,
}

/// The hidden enum whose static properties hold the global variables of a
/// module's files other than `main.swift` (Swift initializes those lazily),
/// and the computed global variables.
pub const FILE_GLOBALS: &str = "__tsGlobals";

impl EnumDecl {
    pub fn globals(name_span: Span, methods: Vec<FuncDecl>, statics: Vec<StaticDecl>) -> Self {
        EnumDecl {
            name: FILE_GLOBALS.into(),
            name_span,
            generics: Vec::new(),
            conforms: Vec::new(),
            raw_type: None,
            noncopyable: false,
            cases: Vec::new(),
            methods,
            statics,
        }
    }
}

/// `protocol P: Q { requirements }`
#[derive(Clone, Debug)]
pub struct ProtocolDecl {
    pub name: String,
    pub name_span: Span,
    /// Inherited protocols.
    pub parents: Vec<(String, Span)>,
    /// Method, static method and initializer requirements (empty bodies).
    pub funcs: Vec<FuncDecl>,
    pub props: Vec<PropReq>,
    /// `associatedtype Name: P & Q`
    pub assoc: Vec<AssocType>,
    /// `protocol P<Name>`: the associated types that `P<Int>` is about.
    pub primary: Vec<(String, Span)>,
    /// The `where` of the protocol and those of its associated types: about
    /// `Self` or an associated type (`Item`, `Self.Item`).
    pub wheres: Vec<Requirement>,
}

/// An associated type requirement of a protocol.
#[derive(Clone, Debug)]
pub struct AssocType {
    pub name: String,
    pub span: Span,
    pub constraints: Vec<(String, Span)>,
    /// `associatedtype Name = Int`
    pub default: Option<TypeRef>,
}

/// A `where` requirement on an associated type of a generic parameter:
/// `C.Item: Equatable` or `C.Item == Int`. The associated type can be one
/// of another (`Iterator.Element`), or the parameter itself (``).
#[derive(Clone, Debug)]
pub enum AssocReq {
    Conforms(String, Span, Vec<(String, Span)>),
    Same(String, Span, TypeRef),
    /// `T: Base<Int>`, an instance of a generic class.
    Inherits(String, Span, TypeRef),
}

impl AssocReq {
    /// The same as a requirement on `name`; `None` for `P & Q`.
    pub fn on(self, name: &str, span: Span) -> Option<Requirement> {
        let (path, at, kind) = match self {
            AssocReq::Conforms(..) => return None,
            AssocReq::Same(path, at, t) => (path, at, RequirementKind::Same(t)),
            AssocReq::Inherits(path, at, t) => (path, at, RequirementKind::Inherits(t)),
        };
        let member = (!path.is_empty()).then_some((path, at));
        Some(Requirement { name: name.into(), span, member, kind })
    }

    /// What this says about the associated types of the associated type `a`.
    pub fn within(&self, a: &str) -> Option<AssocReq> {
        let rest = |path: &str| Some(path.strip_prefix(a)?.strip_prefix('.')?.to_string());
        Some(match self {
            AssocReq::Conforms(path, at, ps) => AssocReq::Conforms(rest(path)?, *at, ps.clone()),
            AssocReq::Same(path, at, t) => AssocReq::Same(rest(path)?, *at, t.clone()),
            AssocReq::Inherits(path, at, t) if path == a => AssocReq::Inherits(String::new(), *at, t.clone()),
            AssocReq::Inherits(path, at, t) => AssocReq::Inherits(rest(path)?, *at, t.clone()),
        })
    }
}

/// `var name: T { get }` or `{ get set }` in a protocol.
#[derive(Clone, Debug)]
pub struct PropReq {
    pub name: String,
    pub name_span: Span,
    pub ty: TypeRef,
    pub settable: bool,
    /// `{ get nonmutating set }`
    pub sets_elsewhere: bool,
    pub is_static: bool,
}

/// `extension T: P { members }`
#[derive(Clone, Debug)]
pub struct ExtensionDecl {
    pub target: String,
    pub target_span: Span,
    pub conforms: Vec<(String, Span)>,
    /// `extension Box: Copyable where T: Copyable {}`: the generic
    /// parameters that must be copyable for the type to be.
    pub copyable_where: Option<Vec<(String, Span)>>,
    /// `where T: P`: what the type arguments must meet.
    pub requires: Vec<Requirement>,
    /// `extension Box<Int>`, `extension [Int]`: the type arguments, and
    /// where they are.
    pub arguments: Option<(Vec<TypeRef>, Span)>,
    pub fields: Vec<FieldDecl>,
    pub methods: Vec<FuncDecl>,
    pub statics: Vec<StaticDecl>,
}

#[derive(Clone, Debug)]
pub enum Item {
    Protocol(ProtocolDecl),
    Extension(ExtensionDecl),
    Enum(EnumDecl),
    TypeAlias {
        name: String,
        name_span: Span,
        ty: TypeRef,
        span: Span,
    },
    Func(FuncDecl),
    Struct(StructDecl),
    /// A top-level statement (Swift "script mode" / main.swift semantics).
    Stmt(Stmt),
}

/// Who may use a declaration, from the fewest to the most.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum AccessLevel {
    Private,
    FilePrivate,
    Internal,
    Package,
    Public,
    Open,
}

impl AccessLevel {
    pub fn word(self) -> &'static str {
        match self {
            AccessLevel::Private => "private",
            AccessLevel::FilePrivate => "fileprivate",
            AccessLevel::Internal => "internal",
            AccessLevel::Package => "package",
            AccessLevel::Public => "public",
            AccessLevel::Open => "open",
        }
    }

    pub fn by_word(word: &str) -> Option<AccessLevel> {
        use AccessLevel::*;
        [Private, FilePrivate, Internal, Package, Public, Open].into_iter().find(|l| l.word() == word)
    }
}

/// A declaration's access level, no higher than that of the type it is in.
#[derive(Clone, Copy, Debug)]
pub struct AccessMark {
    pub level: AccessLevel,
    /// The level of a variable's setter (`public private(set) var`).
    pub set: AccessLevel,
    /// Whether the declaration itself has a modifier.
    pub explicit: bool,
}

impl AccessMark {
    /// Whether the declaration (or its setter) is for a part of its module
    /// only.
    pub fn restricted(&self) -> bool {
        self.level.min(self.set) < AccessLevel::Internal
    }
}

impl Default for AccessMark {
    fn default() -> AccessMark {
        AccessMark { level: AccessLevel::Internal, set: AccessLevel::Internal, explicit: false }
    }
}

#[derive(Clone, Debug, Default)]
pub struct Program {
    pub items: Vec<Item>,
    /// The tests, in source order, and what they need to run.
    pub tests: Vec<TestDecl>,
    pub test_uses: crate::testing::Uses,
    /// The library modules imported (`Foundation`).
    pub imports: Vec<String>,
    /// The package's dependencies imported, and where.
    pub module_imports: Vec<(String, Span)>,
    /// The access levels of declarations, by where their keywords and their
    /// names start; what is not here is `internal`.
    pub access: HashMap<usize, AccessMark>,
    /// Where the bodies of types, protocols and extensions are, each with
    /// where its type's name starts (without access modifiers, none).
    pub bodies: Vec<(usize, Span)>,
    /// Where the program's files start, and their modules (without a name
    /// if there are no dependencies).
    pub file_modules: Vec<(usize, String)>,
    /// Where the variables are that hold the wrappers of others.
    pub wrapped: HashSet<usize>,
    /// Whether it has an `as Any`: what an `Any` holds may be an optional.
    pub says_as_any: bool,
    /// Where `@main` is written.
    pub mains: Vec<Span>,
    /// For `#line` and the like.
    pub places: crate::sema::magic::Places,
    /// Names that stand for functions of several modules (or of a module
    /// and the library), which are overloads of each other: the functions'
    /// names, and how near they are (of two that fit a call equally well,
    /// the nearer one hides the other). Set by `modules::resolve`.
    pub overloads: HashMap<String, Vec<(String, u8)>>,
    /// The modules of the top-level declarations of a program with
    /// dependencies.
    pub decl_modules: HashMap<String, String>,
    /// `@_expose(wasm, "name") func f(...)`: functions the Wasm module
    /// (and component) exports.
    pub exposes: Vec<Expose>,
    /// `@_cdecl("name") func f(...)`: functions exported to C under `name`.
    pub cdecls: Vec<Expose>,
    /// The expressions marked `unsafe` (Swift 6.2's strict memory safety).
    pub unsafe_spans: Vec<Span>,
    /// The names of the functions and initializers declared `@unsafe`.
    pub unsafe_decls: Vec<Span>,
    /// Whether it names `Codable`, `Encodable` or `Decodable`.
    pub codable: bool,
    /// Whether it names `Collection` or a protocol that refines it.
    pub collections: bool,
    /// What `@available(*, unavailable)` declared.
    pub unavailable: crate::unavailable::Names,
    /// Whether it needs the library's `more.swift`, `more_collections.swift` and
    /// `buffers.swift`.
    pub more: bool,
    pub more_collections: bool,
    pub buffers: bool,
    /// Whether it needs Foundation's `dates.swift` and `decimals.swift`, when
    /// it imports Foundation.
    pub dates: bool,
    pub decimals: bool,
    /// Whether it needs Foundation's `urls.swift`.
    pub urls: bool,
    /// Whether it needs `mirror.swift`.
    pub mirrors: bool,
    /// Whether it needs `key_paths.swift`.
    pub key_paths: bool,
    /// The parts of the library it needs that `sema/extras.rs` names.
    pub extras: Vec<&'static str>,
    /// What the `#if`s of the library see.
    pub conditions: crate::conditional::Conditions,
    /// It names something of Dispatch, or a thread or lock of Foundation.
    pub dispatch: bool,
    pub threads: bool,
    /// Whether it needs `regex.swift`.
    pub regex: bool,
    /// Whether it needs `regex_builder.swift`.
    pub regex_builder: bool,
    /// Whether it needs `async_sequences.swift`.
    pub async_sequences: bool,
    /// Whether it needs `task_locals.swift`.
    pub task_locals: bool,
    /// The properties and cases with `@Sendable` functions in their types
    /// (see `token_rules::sendable_names`).
    pub sendable_names: Vec<String>,
    /// How long the library's sources in it are, which follow each other.
    pub library_len: usize,
    /// The types declared (or extended) `@unchecked Sendable`.
    pub unchecked_sendable: Vec<(String, Span)>,
    /// The classes declared `final`.
    pub final_classes: Vec<(String, Span)>,
    /// Where the names of the methods declared `nonisolated` start.
    pub nonisolated: Vec<usize>,
    /// Where the initializers marked `required` are.
    pub required_inits: Vec<usize>,
    /// Where methods and properties marked `final` are named.
    pub final_members: Vec<usize>,
    /// The same for those marked `class`.
    pub class_members: Vec<usize>,
    /// Where initializers marked `convenience` are named.
    pub convenience_inits: Vec<usize>,
    /// Where the names of the constants declared `async let` start.
    pub async_lets: Vec<usize>,
    /// Where the names of the variables start whose value an `if` or
    /// `switch` gives, in the statement after them.
    pub branch_vars: Vec<usize>,
    /// What is marked `@MainActor`: where the names of functions and types,
    /// and closures, start.
    pub main_actor: Vec<usize>,
    /// Whether anything else is marked `@MainActor`.
    pub main_actor_elsewhere: bool,
    /// The types declared inside functions.
    pub local_types: Vec<LocalType>,
    /// The first `Any`.
    pub any: Option<Span>,
}

/// A type declared inside a function (see `local_types`).
#[derive(Clone, Debug)]
pub struct LocalType {
    /// `struct`, `enum`, ...
    pub kind: &'static str,
    /// From its name to the end of its body.
    pub body: Span,
    /// The variables and functions that are local around it, and which are
    /// functions.
    pub names: Vec<(String, bool)>,
}

/// A top-level function exported from Wasm under `name`.
#[derive(Clone, Debug)]
pub struct Expose {
    pub func: String,
    pub name: String,
    /// The parameters' names as written.
    pub params: Vec<String>,
    pub span: Span,
}

/// The function `func()` that runs a test (see `testing`), whose name is at
/// `span`.
#[derive(Clone, Debug)]
pub struct TestDecl {
    pub func: String,
    /// It is `async`.
    pub waits: bool,
    pub span: Span,
}

/// What a WebAssembly import's `extern_c` starts with.
pub const WASM_IMPORT: &str = "wasm:";

/// The module and name of the WebAssembly import that `symbol`, an
/// `extern_c` name, stands for: `wasm:module#name` (which no C symbol
/// looks like), perhaps followed by a `#mask` of its pointers.
pub fn wasm_import(symbol: &str) -> Option<(&str, &str)> {
    let (module, name) = symbol.strip_prefix(WASM_IMPORT)?.split_once('#')?;
    Some((module, name.split('#').next().unwrap_or(name)))
}
