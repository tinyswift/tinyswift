//! Extensions of built-in types: `extension Int { ... }`.
//!
//! The members belong to a `StructInfo` of the type's name that has no
//! fields and says which type it stands for (`builtin`), so that they are
//! declared, looked up and compiled like those of the program's own types;
//! `self` in them has the built-in type. What the type can do by itself
//! stays with the checker: an extension's member is preferred to a built-in
//! one if it accepts the arguments.

use super::*;

/// `String`'s own properties.
const STRING_PROPERTIES: &[&str] =
    &["count", "isEmpty", "first", "last", "utf8", "unicodeScalars", "startIndex", "endIndex"];

/// `String`'s own methods, besides those of sequences.
const STRING_METHODS: &[&str] = &[
    "hasPrefix",
    "hasSuffix",
    "uppercased",
    "lowercased",
    "contains",
    "append",
    "reversed",
    "split",
    "dropFirst",
    "dropLast",
    "prefix",
    "suffix",
    "starts",
    "index",
    "distance",
    "firstIndex",
    "lastIndex",
    "replacing",
];

/// Those that Foundation adds.
const FOUNDATION_METHODS: &[&str] = &["trimmingCharacters", "replacingOccurrences", "components", "write"];

const CHARACTER_PROPERTIES: &[&str] = &[
    "isLetter",
    "isNumber",
    "isWhitespace",
    "isUppercase",
    "isLowercase",
    "isPunctuation",
    "isASCII",
    "isNewline",
    "asciiValue",
    "wholeNumberValue",
    "unicodeScalars",
];

const INTEGER_PROPERTIES: &[&str] = &["leadingZeroBitCount", "trailingZeroBitCount", "nonzeroBitCount", "bitWidth"];

const DOUBLE_PROPERTIES: &[&str] = &["isNaN", "isInfinite", "isFinite", "isZero", "magnitude", "sign", "bitPattern"];

/// The built-in type called `name`, if it can be extended.
pub(super) fn extendable(name: &str) -> Option<Type> {
    match name {
        "String" => Some(Type::String),
        "Character" => Some(Type::Character),
        "Bool" => Some(Type::Bool),
        _ => Type::numeric_by_name(name),
    }
}

/// Whether the built-in type `t` has a property `name` by itself.
fn has_property(t: Type, name: &str, foundation: bool) -> bool {
    match t {
        _ if name == "description" => true,
        Type::String => STRING_PROPERTIES.contains(&name) || (name == "capitalized" && foundation),
        Type::Character => CHARACTER_PROPERTIES.contains(&name),
        Type::Double => DOUBLE_PROPERTIES.contains(&name),
        _ => t.int_info().is_some() && INTEGER_PROPERTIES.contains(&name),
    }
}

/// Whether the built-in type `t` has a method `name` by itself.
fn has_method(t: Type, name: &str, foundation: bool) -> bool {
    match t {
        Type::String => {
            STRING_METHODS.contains(&name)
                || SEQUENCE_METHODS.contains(&name) && name != "joined"
                || (foundation && FOUNDATION_METHODS.contains(&name))
        }
        Type::Character => matches!(name, "uppercased" | "lowercased"),
        Type::Bool => name == "toggle",
        Type::Double => matches!(name, "rounded" | "squareRoot" | "truncatingRemainder"),
        Type::Int => matches!(name, "isMultiple" | "signum" | "quotientAndRemainder"),
        _ => false,
    }
}

/// Whether the built-in type called `name` conforms to `p` by itself.
pub(super) fn conforms_already(name: &str, p: &str) -> bool {
    match p {
        "Equatable" | "Hashable" | "CustomStringConvertible" | "Sendable" => true,
        "Codable" | "Encodable" | "Decodable" => name != "Character",
        "Comparable" => name != "Bool",
        "Sequence" => name == "String",
        _ => false,
    }
}

/// What the members in the first extension of a built-in type, `ext`, are
/// added to.
pub(super) fn stand_in(ext: &ExtensionDecl) -> StructDecl {
    StructDecl {
        is_class: false,
        noncopyable: false,
        is_actor: false,
        superclass: None,
        conforms: Vec::new(),
        name: ext.target.clone(),
        name_span: ext.target_span,
        generics: Vec::new(),
        fields: Vec::new(),
        methods: Vec::new(),
        statics: Vec::new(),
    }
}

impl Checker {
    /// What holds the members that extensions add to the built-in type `t`.
    pub(super) fn extended(&self, t: Type) -> Option<StructId> {
        if self.extended_builtins.is_empty() {
            return None;
        }
        let name = match t {
            Type::String => "String".to_string(),
            Type::Character => "Character".to_string(),
            Type::Bool => "Bool".to_string(),
            _ if t.is_numeric() => t.to_string(),
            _ => return None,
        };
        self.struct_ids.get(&name).copied()
    }

    /// The declared type `t` is, or what holds its extensions' members.
    pub(super) fn member_owner(&self, t: Type) -> Option<StructId> {
        match t {
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => Some(id),
            _ => self.extended(t),
        }
    }

    /// Whether the extended built-in type `t` conforms to `p` because an
    /// extension says so.
    pub(super) fn extension_conforms(&self, t: Type, p: &str) -> bool {
        self.extended(t).is_some_and(|id| self.conformances.get(&id).is_some_and(|ps| ps.iter().any(|q| q == p)))
    }

    /// Whether `id` stands for a built-in type with a property `name`.
    pub(super) fn is_builtin_property(&self, id: StructId, name: &str) -> bool {
        self.struct_info(id).builtin.is_some_and(|t| has_property(t, name, self.foundation))
    }

    /// Whether `id` stands for a built-in type with a method `name`.
    pub(super) fn is_builtin_method(&self, id: StructId, name: &str) -> bool {
        self.struct_info(id).builtin.is_some_and(|t| has_method(t, name, self.foundation))
    }

    /// Declares the built-in members of `ty` that the requirements of the
    /// protocols `all` ask for, for witness tables and `check_requirements`.
    /// Calls use the built-in ones (see `forwarded`).
    pub(super) fn forward_requirements(&mut self, ty: &str, methods: &mut Vec<FuncDecl>, all: &[String], span: Span) {
        let Some(t) = extendable(ty) else { return };
        let mut new = Vec::new();
        let me = || Expr::new(ExprKind::SelfRef, span);
        for p in all {
            if p == "CustomStringConvertible" {
                let string = TypeRef { kind: TypeRefKind::Name("String".into()), span };
                let text = Expr::new(ExprKind::Member(Box::new(me()), "description".into(), span), span);
                new.push(forwarder(FuncKind::Getter, "description", Vec::new(), Some(string), text, span));
            }
            let Some(d) = self.protocols.get(p) else { continue };
            for r in d.props.iter().filter(|r| !r.is_static && !r.settable && has_property(t, &r.name, self.foundation))
            {
                let value = Expr::new(ExprKind::Member(Box::new(me()), r.name.clone(), span), span);
                new.push(forwarder(FuncKind::Getter, &r.name, Vec::new(), Some(r.ty.clone()), value, span));
            }
            for r in &d.funcs {
                let simple = r.kind == FuncKind::Normal
                    && r.generics.is_empty()
                    && !r.mutating
                    && !r.params.iter().any(|p| p.inout || p.variadic);
                if !simple || !has_method(t, &r.name, self.foundation) {
                    continue;
                }
                let args = r
                    .params
                    .iter()
                    .map(|p| Arg { label: p.label.clone(), value: Expr::new(ExprKind::Name(p.name.clone()), span) })
                    .collect();
                let callee = Callee::Method(Box::new(me()), r.name.clone(), span);
                let call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
                new.push(forwarder(FuncKind::Normal, &r.name, r.params.clone(), r.ret.clone(), call, span));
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

    /// The signature of an extension's member with this key, if there is
    /// one that code at `at` can mean. The library only knows the built-in
    /// members.
    fn extension_member(&self, key: &MethodKey, at: Span) -> Option<&FuncSig> {
        let name = &self.struct_info(key.0).name;
        if stdlib::is_library(at) || self.forwarded.contains(&(name.clone(), key.1.clone(), key.2.clone())) {
            return None;
        }
        self.methods.get(key)
    }

    /// The getter of the property `field` that an extension adds to `t`.
    pub(super) fn extension_getter(&self, t: Type, field: &str, at: Span) -> Option<FuncSig> {
        let id = self.extended(t)?;
        let real = self.member_name(id, false, field, None, at.start);
        let field = real.as_deref().unwrap_or(field);
        self.extension_member(&(id, member_key(FuncKind::Getter, field), vec![]), at).cloned()
    }

    /// Whether an extension declares the static property `name` of the
    /// built-in type `t`.
    pub(super) fn extension_static(&self, t: Type, name: &str, at: Span) -> bool {
        self.extended(t).is_some_and(|id| {
            !stdlib::is_library(at)
                && (self.statics.contains_key(&(id, name.to_string()))
                    || self.methods.contains_key(&(id, member_key(FuncKind::StaticGetter, name), vec![])))
        })
    }

    /// Checks `x.f(...)` where an extension of `x`'s built-in type declares
    /// a method `f` for these arguments. Otherwise the receiver may have
    /// been checked (`ExprKind::Checked`), but nothing else has changed.
    pub(super) fn extension_call(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let ExprKind::Call { callee: Callee::Method(recv, name, name_span), args, .. } = &mut e.kind else {
            return Ok(None);
        };
        let named = |id: StructId, (t, k, _): &MethodKey| *t == id && is_named(k, name);
        let named =
            |c: &Checker, id| c.methods.keys().any(|k| named(id, k)) || c.generic_methods.keys().any(|k| named(id, k));
        let mut types = self.extended_builtins.iter().filter_map(|n| self.struct_ids.get(n));
        if stdlib::is_library(*name_span)
            || !types.any(|&id| named(self, id))
            || self.type_name_expr(recv).is_some()
            || matches!(&recv.kind, ExprKind::Name(n) if n == "super")
        {
            return Ok(None);
        }
        let t = if plain_expr(recv) {
            let Ok(t) = self.expr(&mut (**recv).clone(), None) else { return Ok(None) };
            t
        } else {
            let t = self.expr(recv, None)?;
            let span = recv.span;
            let inner = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, span));
            **recv = Expr::new(ExprKind::Checked(Box::new(inner)), span);
            recv.ty = t;
            t
        };
        let Some(id) = self.extended(t).filter(|&id| named(self, id)) else { return Ok(None) };
        let mut trial = args.clone();
        let mut labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let real = self.member_name(id, false, name, Some(&labels), name_span.start).unwrap_or_else(|| name.clone());
        self.fill_member_defaults(id, &real, &mut trial, &mut labels);
        let key = (id, real, labels);
        let sig = self.extension_member(&key, *name_span).cloned();
        if self.is_builtin_method(id, name) {
            let fits = match sig {
                Some(sig) => {
                    let all = self.method_overloads.get(&key).cloned().unwrap_or_else(|| vec![sig]);
                    all.iter().any(|s| self.check_args(&mut trial.clone(), s).is_ok())
                }
                None => self.generic_methods.contains_key(&key),
            };
            if !fits {
                return Ok(None);
            }
        }
        self.expr(recv, None)?;
        self.member_call(e, id, expected).map(Some)
    }

    /// Checks `s[i]` with a subscript that an extension of `s`'s built-in
    /// type declares, if one accepts the index. `s` is checked already.
    pub(super) fn extension_subscript(&mut self, e: &mut Expr) -> Option<Type> {
        let ExprKind::Subscript(base, _) = &e.kind else { return None };
        let id = self.extended(base.ty)?;
        if stdlib::is_library(e.span) || !self.methods.keys().any(|k| k.0 == id && is_named(&k.1, "get subscript")) {
            return None;
        }
        let mut trial = e.clone();
        let t = self.user_subscript(&mut trial, id).ok()?;
        *e = trial;
        Some(t)
    }

    /// Whether `T(...)` of the extended built-in type `id` means an
    /// extension's initializer.
    pub(super) fn is_extension_init(&mut self, id: StructId, args: &[Arg], at: Span) -> bool {
        if stdlib::is_library(at) {
            return false;
        }
        let mut args = args.to_vec();
        let mut labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let name = self.init_name(id, &labels, at.start);
        self.fill_member_defaults(id, &name, &mut args, &mut labels);
        let Some(sig) = self.methods.get(&(id, name, labels.clone())).cloned() else { return false };
        // `Int(x)` is a built-in initializer, too.
        labels != [None] || self.check_args(&mut args, &sig).is_ok()
    }
}

/// A member that is `value`.
fn forwarder(
    kind: FuncKind,
    name: &str,
    params: Vec<Param>,
    ret: Option<TypeRef>,
    value: Expr,
    span: Span,
) -> FuncDecl {
    let value = if ret.is_some() { StmtKind::Return(Some(value)) } else { StmtKind::Expr(value) };
    FuncDecl {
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
        params,
        ret,
        body: Block { stmts: vec![Stmt { kind: value, span }] },
        span,
    }
}

/// How control can leave a block with `self` not given a value yet.
#[derive(Default)]
struct Unset {
    falls: bool,
    returns: bool,
}

/// Whether the body of an extension's initializer can end without giving
/// `self` a value (`self.init(...)` has become an assignment).
pub(super) fn leaves_self_unset(body: &Block) -> bool {
    let end = unset_after(body);
    end.falls || end.returns
}

fn unset_after(b: &Block) -> Unset {
    let mut returns = false;
    for s in &b.stmts {
        let end = unset_after_stmt(s);
        returns |= end.returns;
        if !end.falls {
            return Unset { falls: false, returns };
        }
    }
    Unset { falls: true, returns }
}

fn unset_after_stmt(s: &Stmt) -> Unset {
    let any = |blocks: Vec<&Block>| {
        blocks
            .into_iter()
            .map(unset_after)
            .fold(Unset::default(), |a, b| Unset { falls: a.falls || b.falls, returns: a.returns || b.returns })
    };
    match &s.kind {
        StmtKind::Assign { target: Expr { kind: ExprKind::SelfRef, .. }, op: AssignOp::Assign, .. } => Unset::default(),
        StmtKind::Return(_) => Unset { falls: false, returns: true },
        StmtKind::If { then, els: Some(els), .. } => any(vec![then, els]),
        StmtKind::If { then: b, els: None, .. }
        | StmtKind::Guard { els: b, .. }
        | StmtKind::While { body: b, .. }
        | StmtKind::ForRange { body: b, .. }
        | StmtKind::ForEach { body: b, .. } => Unset { falls: !stmt_returns(s), returns: any(vec![b]).returns },
        StmtKind::Block(b) | StmtKind::RepeatWhile { body: b, .. } => any(vec![b]),
        StmtKind::Switch { cases, .. } => any(cases.iter().map(|c| &c.body).collect()),
        StmtKind::DoCatch { body, catches, .. } => {
            any(std::iter::once(body).chain(catches.iter().map(|c| &c.body)).collect())
        }
        StmtKind::Labeled { body, .. } => unset_after_stmt(body),
        _ => Unset { falls: !stmt_returns(s), returns: false },
    }
}
