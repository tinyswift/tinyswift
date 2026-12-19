//! Abstract syntax tree.

use crate::diag::Span;
use std::cell::RefCell;
use std::fmt;

thread_local! {
    /// Struct names by id, so `Type` can stay `Copy` and still print nicely.
    pub static STRUCT_NAMES: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
}

/// Index into the program's struct table (`Checked::structs`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct StructId(pub u32);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Type {
    Int,
    Double,
    Bool,
    String,
    Void,
    Struct(StructId),
    /// Enums share the nominal-type table (and id space) with structs.
    Enum(StructId),
    /// Placeholder before type checking.
    Unknown,
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            Type::Int => "Int",
            Type::Double => "Double",
            Type::Bool => "Bool",
            Type::String => "String",
            Type::Void => "Void",
            Type::Struct(id) | Type::Enum(id) => return STRUCT_NAMES.with(|n| f.write_str(&n.borrow()[id.0 as usize])),
            Type::Unknown => "<unknown>",
        };
        f.write_str(s)
    }
}

#[derive(Clone, Debug)]
pub struct TypeRef {
    pub name: String,
    pub span: Span,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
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
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnOp {
    Neg,
    Not,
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
}

#[derive(Clone, Debug)]
pub enum Callee {
    Name(String, Span),
    /// `.name(...)`, resolved from the contextual type.
    ImplicitMember(String, Span),
    Method(Box<Expr>, String, Span),
}

#[derive(Clone, Debug)]
pub enum ExprKind {
    Int(i64),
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
    /// `.name`, resolved from the contextual type.
    ImplicitMember(String, Span),
    /// An enum case without associated values (set by the type checker).
    EnumLit(StructId, usize),
    /// `x.rawValue` on an enum with raw values (set by the type checker).
    RawValue(Box<Expr>),
    SelfRef,
    Paren(Box<Expr>),
}

#[derive(Clone, Debug)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
    /// Filled in by the type checker.
    pub ty: Type,
}

impl Expr {
    pub fn new(kind: ExprKind, span: Span) -> Self {
        Expr { kind, span, ty: Type::Unknown }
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
        cond: Expr,
        then: Block,
        els: Option<Block>,
    },
    Guard {
        cond: Expr,
        els: Block,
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
        cond: Expr,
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
    Return(Option<Expr>),
    Break,
    Continue,
    Block(Block),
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
}

#[derive(Clone, Debug)]
pub struct FuncDecl {
    pub mutating: bool,
    /// Unique symbol, filled in by the type checker.
    pub symbol: String,
    pub name: String,
    pub name_span: Span,
    pub params: Vec<Param>,
    pub ret: Option<TypeRef>,
    pub body: Block,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct FieldDecl {
    pub mutable: bool,
    pub name: String,
    pub ty: Option<TypeRef>,
    pub default: Option<Expr>,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct StructDecl {
    pub name: String,
    pub name_span: Span,
    pub fields: Vec<FieldDecl>,
    pub methods: Vec<FuncDecl>,
}

#[derive(Clone, Debug)]
pub struct EnumCaseDecl {
    pub name: String,
    pub span: Span,
    pub payload: Vec<(Option<String>, TypeRef)>,
    pub raw: Option<Expr>,
}

#[derive(Clone, Debug)]
pub struct EnumDecl {
    pub name: String,
    pub name_span: Span,
    pub raw_type: Option<TypeRef>,
    pub cases: Vec<EnumCaseDecl>,
    pub methods: Vec<FuncDecl>,
}

#[derive(Clone, Debug)]
pub enum Item {
    Enum(EnumDecl),
    Func(FuncDecl),
    Struct(StructDecl),
    /// A top-level statement (Swift "script mode" / main.swift semantics).
    Stmt(Stmt),
}

#[derive(Clone, Debug, Default)]
pub struct Program {
    pub items: Vec<Item>,
}
