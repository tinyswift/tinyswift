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

/// What a tuple or a function in an `Any` is an instance of, with its type
/// as the argument.
pub(super) const OTHER: &str = "__Value";

/// The generic parameters of the built-in type called `name`, if it is
/// generic and can be extended.
fn parameters(name: &str) -> &'static [&'static str] {
    match name {
        "Array" => &["Element"],
        "Optional" => &["Wrapped"],
        "Dictionary" => &["Key", "Value"],
        OTHER => &["Value"],
        _ => &[],
    }
}

pub(super) fn is_extendable(name: &str) -> bool {
    name != OTHER && (extendable(name).is_some() || !parameters(name).is_empty())
}

/// Rejects what extensions of generic built-in types cannot contain.
pub(super) fn check_members(ext: &ExtensionDecl) -> Result<()> {
    if parameters(&ext.target).is_empty() {
        return Ok(());
    }
    match ext.statics.first() {
        Some(s) => Err(Diagnostic::error(s.name_span, "static stored properties not supported in generic types")),
        None => Ok(()),
    }
}

/// The name and type arguments of a generic built-in type.
pub(super) fn generic_parts(t: Type) -> Option<(&'static str, Vec<Type>)> {
    if let Some(e) = t.array_elem() {
        Some(("Array", vec![e]))
    } else if let Some(w) = t.optional_inner() {
        Some(("Optional", vec![w]))
    } else if matches!(t, Type::Tuple(_) | Type::Func(_)) {
        Some((OTHER, vec![t]))
    } else {
        t.dict_types().map(|(k, v)| ("Dictionary", vec![k, v]))
    }
}

/// The generic built-in type called `name` with these type arguments.
pub(super) fn with_arguments(name: &str, types: &[Type]) -> Type {
    match name {
        "Array" => Type::array(types[0]),
        "Optional" => Type::optional(types[0]),
        OTHER => types[0],
        _ => Type::dict(types[0], types[1]),
    }
}

/// Whether the built-in type `t` has a member `name` by itself.
pub(super) fn has_member(t: Type, name: &str, foundation: bool) -> bool {
    has_property(t, name, foundation) || has_method(t, name, foundation)
}

/// Whether the built-in type `t` has a property `name` by itself.
fn has_property(t: Type, name: &str, foundation: bool) -> bool {
    match t {
        Type::Array(_) => matches!(name, "count" | "isEmpty" | "first" | "last" | "span" | "description"),
        Type::Dict(_) => matches!(name, "count" | "isEmpty" | "keys" | "values" | "description"),
        Type::Optional(_) => false,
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
        Type::Array(_) => {
            ARRAY_METHODS.contains(&name)
                || SEQUENCE_METHODS.contains(&name)
                || matches!(name, "last" | "lastIndex" | "randomElement" | "shuffle")
        }
        Type::Dict(_) => matches!(
            name,
            "removeValue"
                | "updateValue"
                | "removeAll"
                | "mapValues"
                | "compactMapValues"
                | "filter"
                | "sorted"
                | "map"
                | "compactMap"
                | "flatMap"
                | "forEach"
                | "contains"
                | "first"
                | "reduce"
                | "min"
                | "max"
                | "allSatisfy"
        ),
        Type::Optional(_) => matches!(name, "map" | "flatMap" | "take"),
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
        _ if name == OTHER => false,
        "Equatable" | "Hashable" | "Sendable" => true,
        "CustomStringConvertible" => name != "Optional",
        "Comparable" => name != "Bool" && parameters(name).is_empty(),
        "Sequence" => matches!(name, "String" | "Array" | "Dictionary"),
        "Collection" | "BidirectionalCollection" | "RangeReplaceableCollection" => matches!(name, "String" | "Array"),
        "RandomAccessCollection" | "MutableCollection" => name == "Array",
        "StringProtocol" => name == "String",
        "ExpressibleByIntegerLiteral" => Type::numeric_by_name(name).is_some(),
        "ExpressibleByFloatLiteral" => matches!(name, "Float" | "Double"),
        _ if constraints::NUMBER_PROTOCOLS.contains(&p) => {
            Type::numeric_by_name(name).is_some_and(|t| constraints::is_number(t, p))
        }
        _ => false,
    }
}

/// When the built-in type called `name`, which can conform to `p`, does.
pub(super) fn own_condition(name: &str, p: &str, span: Span) -> Vec<Requirement> {
    let about = match (name, p) {
        (_, "Sequence" | "CustomStringConvertible") => None,
        _ if protocols::COLLECTIONS.contains(&p) => None,
        ("Dictionary", _) => Some("Value"),
        _ => parameters(name).first().copied(),
    };
    let requirement = |n: &str| {
        let kind = RequirementKind::Conforms(vec![(p.to_string(), span)]);
        Requirement { name: n.to_string(), span, member: None, kind }
    };
    about.map(requirement).into_iter().collect()
}

/// The built-in types whose values can become an `Any`.
pub(super) const IN_ANY: [&str; 19] = [
    "Int",
    "Int8",
    "Int16",
    "Int32",
    "Int64",
    "UInt",
    "UInt8",
    "UInt16",
    "UInt32",
    "UInt64",
    "Float",
    "Double",
    "Bool",
    "String",
    "Character",
    "Array",
    "Dictionary",
    "Optional",
    OTHER,
];

/// What the members in the first extension of a built-in type, `ext`, are
/// added to.
pub(super) fn stand_in(ext: &ExtensionDecl) -> StructDecl {
    let mut span = ext.target_span;
    if ext.arguments.as_ref().is_some_and(|(_, all)| *all == span) {
        // `[` in `extension [Int]`
        span.end = span.start + 1;
    }
    without_members(&ext.target, span)
}

/// The same for the built-in type `target`, which `Any` at `span` needs.
pub(super) fn without_members(target: &str, span: Span) -> StructDecl {
    let parameter = |name: &&str| GenericParam {
        name: name.to_string(),
        span,
        constraints: if *name == "Key" { vec![("Hashable".into(), span)] } else { Vec::new() },
        assoc_reqs: Vec::new(),
        noncopyable: false,
    };
    StructDecl {
        is_class: false,
        noncopyable: false,
        is_actor: false,
        superclass: None,
        superclass_args: Vec::new(),
        conforms: Vec::new(),
        name: target.to_string(),
        name_span: span,
        generics: parameters(target).iter().map(parameter).collect(),
        fields: Vec::new(),
        methods: Vec::new(),
        statics: Vec::new(),
    }
}

impl Checker {
    /// What holds the members that extensions add to the built-in type `t`.
    /// For a generic one, only `instantiate_extended` makes that.
    pub(super) fn extended(&self, t: Type) -> Option<StructId> {
        if self.extended_builtins.is_empty() {
            return None;
        }
        let name = match t {
            Type::String => "String".to_string(),
            Type::Character => "Character".to_string(),
            Type::Bool => "Bool".to_string(),
            _ if t.is_numeric() => t.to_string(),
            _ => {
                let (name, types) = generic_parts(t)?;
                return self.type_instances.get(&(name.to_string(), types)).copied();
            }
        };
        self.struct_ids.get(&name).copied()
    }

    /// Makes what `extended` finds for a generic built-in type `t`, if the
    /// program extends that.
    pub(super) fn instantiate_extended(&mut self, t: Type) -> Result<()> {
        if self.extended_builtins.is_empty() || !self.placeholders.is_empty() || has_unknown(t) {
            return Ok(());
        }
        let Some((name, types)) = generic_parts(t) else { return Ok(()) };
        if self.extended_builtins.contains(name) {
            let Some(item) = self.extended_generics.get(name).cloned() else { return Ok(()) };
            let known = self.extended(t).is_some();
            let Item::Struct(s) = &item else { unreachable!() };
            let span = s.name_span;
            match self.type_instance(name, types, item, false, false, Some(t), (span, span)) {
                // `func chunked() -> [[Element]]` works with arrays of its
                // arrays, and so on: those at some depth go without it.
                Err(d) if d.message.contains(TOO_DEEP) => return Ok(()),
                r => r?,
            };
            if self.record {
                // (An instance's own members use it, too.)
                let owner = self.self_ctx.map(|c| c.0).or(self.static_ctx);
                let by_library = self.current.is_some_and(|at| stdlib::is_library(Span::new(at, at)))
                    || owner.is_some_and(|x| self.library_instances.contains(&x));
                let id = self.extended(t);
                match (by_library, known) {
                    (true, false) => self.library_instances.extend(id),
                    (false, _) => self.library_instances.retain(|x| Some(*x) != id),
                    _ => {}
                }
            }
        }
        Ok(())
    }

    /// Whether the members of `t` are what the parameter `g` of a method of
    /// `id` says: `where C.Element == Element`.
    fn has_members(&mut self, id: StructId, t: Type, g: &GenericParam) -> bool {
        g.assoc_reqs.iter().all(|r| {
            let AssocReq::Same(m, at, want) = r else { return true };
            let Ok(have) = self.member_type(t, m, *at) else { return true };
            let params = self.instance_params.get(&id).cloned().unwrap_or_default();
            let saved = std::mem::replace(&mut self.type_params, params);
            let want = self.resolve_type(want);
            self.type_params = saved;
            want.is_ok_and(|want| has_unknown(want) || want == have)
        })
    }

    /// `.unit` where an optional is wanted, if an extension of `Optional` has
    /// it: `Optional<Int>.unit`, not `Int.unit`.
    pub(super) fn optional_member(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<()> {
        let name = match &e.kind {
            ExprKind::ImplicitMember(m, _) | ExprKind::Call { callee: Callee::ImplicitMember(m, _), .. } => m.clone(),
            _ => return Ok(()),
        };
        let Some(t) = expected.filter(|t| t.optional_inner().is_some()) else { return Ok(()) };
        if !self.extended_builtins.contains("Optional") {
            return Ok(());
        }
        self.instantiate_extended(t)?;
        let Some(id) = self.member_owner(t) else { return Ok(()) };
        let keys = [FuncKind::Static, FuncKind::StaticGetter].map(|k| member_key(k, &name));
        if !self.methods.keys().any(|(i, k, _)| *i == id && keys.iter().any(|x| is_named(k, x))) {
            return Ok(());
        }
        let ty = |at| {
            let of = self.written(t.optional_inner().unwrap(), at);
            Expr::new(ExprKind::TypeExpr(standins::generic("Optional", vec![of], at)), at)
        };
        match &mut e.kind {
            ExprKind::ImplicitMember(_, at) => {
                e.kind = ExprKind::Member(Box::new(ty(*at)), name, *at);
            }
            ExprKind::Call { callee, .. } => {
                let Callee::ImplicitMember(_, at) = *callee else { unreachable!() };
                *callee = Callee::Method(Box::new(ty(at)), name, at);
            }
            _ => unreachable!(),
        }
        Ok(())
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
        if let Some((name, types)) = generic_parts(t) {
            let Some(declared) = self.declared_conforms.get(name) else { return false };
            let args: Vec<(&str, Type)> = parameters(name).iter().copied().zip(types).collect();
            return declared.iter().any(|(q, _)| {
                self.protocol_closure([q.clone()]).iter().any(|x| x == p)
                    && self
                        .conditions
                        .get(&(name.to_string(), q.clone()))
                        .is_none_or(|all| all.iter().all(|r| self.holds(r, &args)))
            });
        }
        self.extended(t).is_some_and(|id| self.conformances.get(&id).is_some_and(|ps| ps.iter().any(|q| q == p)))
    }

    /// Whether `id` stands for a built-in type with a property `name`.
    pub(super) fn is_builtin_property(&self, id: StructId, name: &str) -> bool {
        let builtin = self.struct_info(id).builtin;
        builtin.is_some_and(|t| has_property(t, name, self.foundation) || self.library_getter(t, name).is_some())
    }

    /// Whether `id` stands for a built-in type with a method `name`.
    pub(super) fn is_builtin_method(&self, id: StructId, name: &str) -> bool {
        self.struct_info(id).builtin.is_some_and(|t| has_method(t, name, self.foundation))
    }

    /// Declares the built-in members of `ty` that the requirements of the
    /// protocols `all` ask for, for witness tables and `check_requirements`.
    /// Calls use the built-in ones (see `forwarded`).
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
        let me = || Expr::new(ExprKind::SelfRef, span);
        for p in all {
            if p == "CustomStringConvertible" && has_property(t, "description", self.foundation) {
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
    /// members and those that itself adds (to a dictionary).
    fn extension_member(&self, key: &MethodKey, at: Span) -> Option<&FuncSig> {
        let info = self.struct_info(key.0);
        let name = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
        let coding = key.1 == "encode";
        if self.forwarded.contains(&(name.clone(), key.1.clone(), key.2.clone())) {
            return None;
        }
        let known = |sig: &&FuncSig| !stdlib::is_library(at) || coding || stdlib::is_library(sig.decl);
        self.methods.get(key).filter(known)
    }

    /// The getter of the property `field` that an extension adds to `t`.
    pub(super) fn extension_getter(&mut self, t: Type, field: &str, at: Span) -> Result<Option<FuncSig>> {
        // (`regex_builder.swift` makes regular expressions of text.)
        let of_regex = matches!(field, "regex" | "__part");
        if stdlib::is_library(at) && t.dict_types().is_none() && !of_regex {
            return Ok(None);
        }
        self.instantiate_extended(t)?;
        Ok(self.declared_getter(t, field, at))
    }

    fn declared_getter(&self, t: Type, field: &str, at: Span) -> Option<FuncSig> {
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
        let declares = |i: &Item| matches!(i, Item::Struct(s) if s.methods.iter().any(|m| m.name == *name));
        let mut types = self.extended_builtins.iter().filter_map(|n| self.struct_ids.get(n));
        let of_index = matches!(name.as_str(), "index" | "distance") && stdlib::is_library(*name_span);
        if library_means_builtin(args, *name_span) && name != "write" && !of_index
            || !(types.any(|&id| named(self, id)) || self.extended_generics.values().any(declares))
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
        self.instantiate_extended(t)?;
        let Some(id) = self.extended(t).filter(|&id| named(self, id)) else { return Ok(None) };
        let mut trial = args.clone();
        let mut labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let real = self.member_name(id, false, name, Some(&labels), name_span.start).unwrap_or_else(|| name.clone());
        self.fill_member_defaults(id, &real, &mut trial, &mut labels);
        let key = (id, real, labels);
        let sig = self.extension_member(&key, *name_span).cloned();
        if of_index && sig.is_none() {
            return Ok(None);
        }
        if self.is_builtin_method(id, name) || self.is_library_method(id, name) {
            let declared = match sig {
                Some(sig) => {
                    let all = self.method_overloads.get(&key).cloned().unwrap_or_else(|| vec![sig]);
                    all.iter().any(|s| self.check_args(&mut trial.clone(), s).is_ok())
                }
                None => false,
            };
            let fits = declared
                || self.generic_candidates(&key).iter().any(|c| {
                    let f = &c.decl;
                    // (A regular expression, not a text.)
                    let component = |n: &String| {
                        f.generics.iter().any(|g| g.name == *n && g.constraints.iter().any(|c| c.0 == "RegexComponent"))
                    };
                    let named = |p: &Param| match &p.ty.kind {
                        TypeRefKind::Generic(n, _) => n == "Regex",
                        TypeRefKind::Name(n) => component(n),
                        _ => false,
                    };
                    if let Some((_, a)) = f.params.iter().zip(&trial).find(|(p, _)| named(p)) {
                        let Ok(t) = self.expr(&mut a.value.clone(), None) else { return false };
                        return t.to_string().starts_with("Regex<")
                            || matches!(t, Type::Struct(_))
                                && !self.is_substring(t)
                                && self.conforms_to(t, "RegexComponent");
                    }
                    let closure = |a: &Arg| matches!(a.value.kind, ExprKind::Closure(_));
                    // (`split(separator: 0)` is for no `C: Collection`.)
                    let other = f.params.iter().zip(&trial).any(|(p, a)| {
                        let TypeRefKind::Name(n) = &p.ty.kind else { return false };
                        let Some(g) = f.generics.iter().find(|g| g.name == *n) else { return false };
                        // (`split { $0 == 0 }` neither.)
                        !g.constraints.is_empty() && closure(a)
                            || !g.constraints.is_empty()
                                && !is_implicit_member(&a.value)
                                && self.expr(&mut a.value.clone(), None).is_ok_and(|t| {
                                    !has_unknown(t)
                                        && (!g.constraints.iter().all(|c| self.conforms_to(t, &c.0))
                                            || !self.has_members(id, t, g))
                                })
                    });
                    !other && !f.params.iter().zip(&trial).any(|(p, a)| closure(a) && p.ty.is_data())
                });
            if !fits {
                return Ok(None);
            }
        }
        self.expr(recv, None)?;
        self.member_call(e, id, expected).map(Some)
    }

    /// Checks `s[i]` with a subscript that an extension of `s`'s built-in
    /// type declares, if one accepts the index. `s` is checked already.
    pub(super) fn extension_subscript(&mut self, e: &mut Expr) -> Result<Option<Type>> {
        let ExprKind::Subscript(base, index) = &e.kind else { return Ok(None) };
        let t = base.ty;
        if stdlib::is_library(e.span) {
            // Only `d[i]` for an index of a dictionary, or a range of them.
            let index = t.dict_types().and_then(|_| self.expr(&mut (**index).clone(), None).ok());
            let Some(Type::Struct(id)) = index else { return Ok(None) };
            if !self.struct_info(id).name.contains("__DictionaryIndex<") {
                return Ok(None);
            }
        }
        self.instantiate_extended(t)?;
        let Some(id) = self.extended(t) else { return Ok(None) };
        if !self.methods.keys().any(|k| k.0 == id && is_named(&k.1, "get subscript")) {
            return Ok(None);
        }
        let mut trial = e.clone();
        let Ok(t) = self.user_subscript(&mut trial, id) else { return Ok(None) };
        *e = trial;
        Ok(Some(t))
    }

    /// Checks `s[a..<b]` with a `subscript(r: Range<Int>)` that an extension
    /// declares.
    pub(super) fn extension_slice(&mut self, e: &mut Expr) -> Result<Option<Type>> {
        let ExprKind::Subscript(base, index) = &e.kind else { return Ok(None) };
        let ExprKind::Call { args, .. } = &index.kind else { return Ok(None) };
        let range = match args.as_slice() {
            [_, Arg { label: Some(l), .. }] if l == "upTo" => "__tsRange",
            [_, Arg { label: Some(l), .. }] if l == "through" => "__tsClosedRange",
            _ => return Ok(None),
        };
        let args = args.iter().map(|a| Arg { label: None, value: a.value.clone() }).collect();
        let call =
            ExprKind::Call { callee: Callee::Name(range.into(), index.span), args, target: CallTarget::Unresolved };
        let mut base = base.clone();
        self.expr(&mut base, None)?;
        let kind = ExprKind::Subscript(base, Box::new(Expr::new(call, index.span)));
        let mut subscript = Expr::new(kind, e.span);
        let t = self.extension_subscript(&mut subscript)?;
        if t.is_some() {
            *e = subscript;
        }
        Ok(t)
    }

    /// What holds the extension's initializer that `T(...)` means, if one
    /// does. (`t`: a generic built-in type.)
    pub(super) fn extension_init(&mut self, t: Type, args: &[Arg], at: Span) -> Result<Option<StructId>> {
        self.instantiate_extended(t)?;
        let Some(id) = self.extended(t) else { return Ok(None) };
        if self.is_extension_init(id, args, at) {
            return Ok(Some(id));
        }
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        match self.unmet_init(t, &labels, at).filter(|_| labels != [None]) {
            Some(d) if !stdlib::is_library(at) => Err(d),
            _ => Ok(None),
        }
    }

    /// The type that `Array(...)` makes with an extension's initializer, if
    /// one has these labels.
    pub(super) fn inferred_extension_init(
        &mut self,
        name: &str,
        args: &[Arg],
        expected: Option<Type>,
        at: Span,
    ) -> Result<Option<Type>> {
        let Some(Item::Struct(s)) = self.extended_generics.get(name) else { return Ok(None) };
        let fits = |f: &FuncDecl| {
            let defaults: Vec<Option<Expr>> = f.params.iter().map(|p| p.default.clone()).collect();
            f.kind == FuncKind::Init
                && fill_defaults(&param_labels(f), &defaults, &param_passing(f), &mut args.to_vec())
        };
        if library_means_builtin(args, at) || !s.methods.iter().any(fits) || self.lookup(name).is_some() {
            return Ok(None);
        }
        // `Array(xs)` is a built-in initializer.
        if let ("Array", [a]) = (name, args)
            && a.label.is_none()
            && (self.is_sequence(&a.value, None, false)
                || self.expr(&mut a.value.clone(), None).is_ok_and(|t| t == Type::String || t.array_elem().is_some()))
        {
            return Ok(None);
        }
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let t = self.infer_generic_init(name, args, &labels, expected, at)?;
        Ok(self.extension_init(t, args, at)?.map(|_| t))
    }

    /// Whether `T(...)` of the extended built-in type `id` means an
    /// extension's initializer.
    pub(super) fn is_extension_init(&mut self, id: StructId, args: &[Arg], at: Span) -> bool {
        if library_means_builtin(args, at) {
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

/// Whether a member of a built-in type that is called at `at` with `args` is
/// a built-in one, as it is in the library, but for `T(from: decoder)` and
/// `x.encode(to: encoder)` (and `s.write(text)`, which is no built-in one).
fn library_means_builtin(args: &[Arg], at: Span) -> bool {
    stdlib::is_library(at) && !matches!(args, [Arg { label: Some(l), .. }] if l == "from" || l == "to")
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
