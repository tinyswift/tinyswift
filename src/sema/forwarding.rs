//! Built-in types that meet the requirements of a program's protocols by
//! themselves, as in `extension Double: Ring {}` where `Ring` asks for `*`.
//!
//! What the built-in type has is declared as a member of its extension that
//! only calls it, for witness tables and `check_requirements`. Calls in the
//! program use the built-in member (see `forwarded`).

use super::builtin_extensions::{extendable, generic_parts, has_method, has_property};
use super::*;

const NUMBER_OPERATORS: [BinOp; 4] = [BinOp::Add, BinOp::Sub, BinOp::Mul, BinOp::Div];
const INTEGER_OPERATORS: [BinOp; 9] = [
    BinOp::Rem,
    BinOp::BitAnd,
    BinOp::BitOr,
    BinOp::BitXor,
    BinOp::WAdd,
    BinOp::WSub,
    BinOp::WMul,
    BinOp::Shl,
    BinOp::Shr,
];
const COMPARISONS: [BinOp; 6] = [BinOp::Eq, BinOp::Ne, BinOp::Lt, BinOp::Le, BinOp::Gt, BinOp::Ge];
const FLOAT_STATICS: [&str; 7] =
    ["pi", "infinity", "nan", "greatestFiniteMagnitude", "ulpOfOne", "leastNormalMagnitude", "leastNonzeroMagnitude"];

/// The operator `name` between two values of the built-in type `t`.
fn operator(t: Type, name: &str) -> Option<BinOp> {
    let find = |all: &[BinOp]| all.iter().copied().find(|op| op.symbol() == name);
    let number = t.is_numeric();
    let compares = number || matches!(t, Type::String | Type::Character);
    find(&NUMBER_OPERATORS)
        .filter(|op| number || *op == BinOp::Add && (t == Type::String || t.array_elem().is_some()))
        .or_else(|| find(&INTEGER_OPERATORS).filter(|_| t.int_info().is_some()))
        .or_else(|| find(&COMPARISONS).filter(|_| compares))
}

fn has_static(t: Type, name: &str) -> bool {
    match t.int_info() {
        _ if !t.is_numeric() => false,
        _ if name == "zero" => true,
        Some(_) => matches!(name, "max" | "min" | "bitWidth"),
        None => FLOAT_STATICS.contains(&name),
    }
}

/// What `T()` makes.
fn empty(t: Type) -> Option<ExprKind> {
    Some(match t {
        Type::String => ExprKind::Str(Vec::new()),
        Type::Bool => ExprKind::Bool(false),
        _ if t.array_elem().is_some() => ExprKind::ArrayLit(Vec::new()),
        _ if t.dict_types().is_some() => ExprKind::DictLit(Vec::new()),
        _ if t.int_info().is_some() => ExprKind::Int(0),
        _ if t.is_numeric() => ExprKind::Float(0.0),
        _ => return None,
    })
}

fn is_self(p: &Param) -> bool {
    matches!(&p.ty.kind, TypeRefKind::Name(n) if n == "Self")
}

/// `t` with an array's name for its elements in place of `name`, which a
/// protocol has for them.
fn of_elements(t: &mut TypeRef, names: &[&str]) {
    match &mut t.kind {
        TypeRefKind::Name(n) if names.contains(&n.as_str()) => *n = "Element".into(),
        TypeRefKind::Optional(t, _) | TypeRefKind::Array(t) => of_elements(t, names),
        _ => {}
    }
}

impl Checker {
    /// Declares the built-in members of `ty` that the requirements of the
    /// protocols `all` ask for.
    pub(super) fn forward_requirements(&mut self, ty: &str, methods: &mut Vec<FuncDecl>, all: &[String], span: Span) {
        // (Which properties and methods there are does not depend on the
        // type arguments.)
        let int = Type::Int;
        let t = match ty {
            "Array" => Type::array(int),
            "Dictionary" => Type::dict(int, int),
            "Optional" => Type::optional(int),
            _ => extendable(ty).expect("a built-in type"),
        };
        let mut new = Vec::new();
        for p in all {
            if p == "CustomStringConvertible" && has_property(t, "description", self.foundation) {
                let string = TypeRef { kind: TypeRefKind::Name("String".into()), span };
                let me = Expr::new(ExprKind::SelfRef, span);
                let text = Expr::new(ExprKind::Member(Box::new(me), "description".into(), span), span);
                new.push(forwarder(FuncKind::Getter, "description", Vec::new(), Some(string), returns(text), span));
            }
            let Some(d) = self.protocols.get(p) else { continue };
            // (The library knows which built-in types conform to its own.)
            let own = !self.is_library_protocol(p);
            for r in d.props.iter().filter(|r| !r.settable) {
                let base = match r.is_static {
                    true if own && has_static(t, &r.name) => ExprKind::Name(ty.to_string()),
                    false if has_property(t, &r.name, self.foundation) => ExprKind::SelfRef,
                    _ => continue,
                };
                let base = Box::new(Expr::new(base, span));
                let value = Expr::new(ExprKind::Member(base, r.name.clone(), span), span);
                let kind = if r.is_static { FuncKind::StaticGetter } else { FuncKind::Getter };
                new.push(forwarder(kind, &r.name, Vec::new(), Some(r.ty.clone()), returns(value), span));
            }
            new.extend(
                d.funcs
                    .iter()
                    .filter(|r| own || r.kind == FuncKind::Normal)
                    .filter_map(|r| self.forwarded_function(t, ty, r, span)),
            );
            if t.array_elem().is_some() {
                let names: Vec<&str> = d.assoc.iter().map(|a| a.name.as_str()).filter(|n| *n != "Index").collect();
                for f in &mut new {
                    f.params.iter_mut().for_each(|p| of_elements(&mut p.ty, &names));
                    f.ret.iter_mut().for_each(|t| of_elements(t, &names));
                }
            }
        }
        for f in new {
            let same = |m: &FuncDecl| m.kind == f.kind && m.name == f.name && param_labels(m) == param_labels(&f);
            if !methods.iter().any(same) {
                self.forwarded.insert((ty.to_string(), member_key(f.kind, &f.name), param_labels(&f)));
                methods.push(f);
            }
        }
    }

    /// Whether the member with this key only stands for a built-in one.
    pub(super) fn is_forwarded(&self, key: &MethodKey) -> bool {
        if self.forwarded.is_empty() {
            return false;
        }
        let info = self.struct_info(key.0);
        let name = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
        self.forwarded.contains(&(name.clone(), key.1.clone(), key.2.clone()))
    }

    /// The member for the requirement `r`, if the built-in type `t`, called
    /// `ty`, has it.
    fn forwarded_function(&self, t: Type, ty: &str, r: &FuncDecl, span: Span) -> Option<FuncDecl> {
        if !r.generics.is_empty() || r.params.iter().any(|p| p.variadic) {
            return None;
        }
        let new = |kind| Expr::new(kind, span);
        let me = || Box::new(new(ExprKind::SelfRef));
        let name = |p: &Param| new(ExprKind::Name(p.name.clone()));
        let assign = |target, op, value| Stmt { kind: StmtKind::Assign { target, op, value }, span };
        let plain = !r.params.iter().any(|p| p.inout);
        let body = match (r.kind, r.params.as_slice()) {
            // `static func += (a: inout Self, b: Self)`
            (FuncKind::Static, [a, b]) if a.inout && !b.inout && is_self(a) && is_self(b) => {
                let op = operator(t, r.name.strip_suffix('=')?).filter(|op| !COMPARISONS.contains(op))?;
                assign(name(a), AssignOp::Compound(op), name(b))
            }
            _ if !plain => return None,
            (FuncKind::Static, [a, b]) if is_self(a) && is_self(b) => {
                let op = operator(t, &r.name)?;
                returns(new(ExprKind::Binary(op, Box::new(name(a)), Box::new(name(b)))))
            }
            (FuncKind::Static, [a]) if r.name == "prefix -" && is_self(a) && t.is_numeric() => {
                returns(new(ExprKind::Unary(UnOp::Neg, Box::new(name(a)))))
            }
            (FuncKind::Init, []) => assign(*me(), AssignOp::Assign, new(empty(t)?)),
            // `init(_ value: Int)`
            (FuncKind::Init, [p]) if p.label.is_none() && (t.is_numeric() || t == Type::String) => {
                let TypeRefKind::Name(n) = &p.ty.kind else { return None };
                Type::numeric_by_name(n)?;
                let args = vec![Arg { label: None, value: name(p) }];
                let callee = Callee::Name(ty.to_string(), span);
                let made = new(ExprKind::Call { callee, args, target: CallTarget::Unresolved });
                assign(*me(), AssignOp::Assign, made)
            }
            (FuncKind::Getter, [p]) if p.label.is_none() && generic_parts(t).is_some() => {
                returns(new(ExprKind::Subscript(me(), Box::new(name(p)))))
            }
            (FuncKind::Setter, [p, value]) if p.label.is_none() && generic_parts(t).is_some() => {
                assign(new(ExprKind::Subscript(me(), Box::new(name(p)))), AssignOp::Assign, name(value))
            }
            (FuncKind::Normal, _) if has_method(t, &r.name, self.foundation) => {
                let args = r.params.iter().map(|p| Arg { label: p.label.clone(), value: name(p) }).collect();
                let callee = Callee::Method(me(), r.name.clone(), span);
                let call = new(ExprKind::Call { callee, args, target: CallTarget::Unresolved });
                if r.ret.is_some() { returns(call) } else { Stmt { kind: StmtKind::Expr(call), span } }
            }
            _ => return None,
        };
        let mut made = forwarder(r.kind, &r.name, r.params.clone(), r.ret.clone(), body, span);
        made.mutating = r.mutating;
        Some(made)
    }
}

fn returns(value: Expr) -> Stmt {
    let span = value.span;
    Stmt { kind: StmtKind::Return(Some(value)), span }
}

/// A member that does `body`.
fn forwarder(kind: FuncKind, name: &str, params: Vec<Param>, ret: Option<TypeRef>, body: Stmt, span: Span) -> FuncDecl {
    FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        throws: None,
        extern_c: None,
        is_async: false,
        mutating: false,
        kind,
        symbol: String::new(),
        name: name.to_string(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params,
        ret,
        body: Block { stmts: vec![body] },
        span,
    }
}
