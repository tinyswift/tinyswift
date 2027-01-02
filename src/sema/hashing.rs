//! `Hashable`: `hash(into:)`, `hashValue` and the functions that hash the
//! values of types with a `hash(into:)` of their own.
//!
//! The backends hash the built-in types and structs whose conformance is
//! synthesized. Enums with associated values get a synthesized
//! `hash(into:)`. For a type that has one, and for optionals, arrays and
//! dictionaries, `Checked::hashers` names a function of `literals.swift`.

use super::*;

const HASH: &str = "hash";

/// Whether `m` is a method `hash(into:)` or a property `hashValue`.
pub(super) fn is_hash(m: &FuncDecl) -> bool {
    m.kind == FuncKind::Normal && m.name == HASH && m.params.len() == 1 && m.params[0].label.as_deref() == Some("into")
        || m.kind == FuncKind::Getter && m.name == "hashValue"
}

/// `hash(into:)` of an enum: the case's number, then its values.
pub(super) fn synthesized_hash(cases: &[EnumCaseDecl], span: Span) -> FuncDecl {
    let name = |n: &str| Expr::new(ExprKind::Name(n.to_string()), span);
    let combine = |value: Expr| Stmt {
        kind: StmtKind::Expr(Expr::new(
            ExprKind::Call {
                callee: Callee::Method(Box::new(name("hasher")), "combine".into(), span),
                args: vec![Arg { label: None, value }],
                target: CallTarget::Unresolved,
            },
            span,
        )),
        span,
    };
    let cases = cases.iter().enumerate().map(|(i, c)| {
        let names: Vec<String> = (0..c.payload.len()).map(|k| format!("v{k}")).collect();
        let bind = |n: &String| {
            let kind = PatternKind::Bind { name: n.clone(), mutable: false, ty: Type::Unknown };
            (None, Pattern { kind, span })
        };
        let kind = PatternKind::EnumCase {
            type_name: None,
            case: c.name.clone(),
            subpatterns: names.iter().map(bind).collect(),
            resolved: None,
        };
        let mut stmts = vec![combine(Expr::new(ExprKind::Int(i as i128), span))];
        stmts.extend(names.iter().map(|n| combine(name(n))));
        SwitchCase { patterns: vec![Pattern { kind, span }], guard: None, body: Block { stmts }, span }
    });
    let subject = Expr::new(ExprKind::SelfRef, span);
    let body = vec![Stmt { kind: StmtKind::Switch { subject, cases: cases.collect() }, span }];
    let ty = TypeRef { kind: TypeRefKind::Name("Hasher".into()), span };
    FuncDecl {
        body_end: None,
        is_override: false,
        consuming: false,
        throws: None,
        extern_c: None,
        is_async: false,
        mutating: false,
        kind: FuncKind::Normal,
        symbol: String::new(),
        name: HASH.into(),
        name_span: span,
        generics: Vec::new(),
        requires: Vec::new(),
        params: vec![Param {
            label: Some("into".into()),
            name: "hasher".into(),
            ty,
            span,
            default: None,
            inout: true,
            convention: ParamConvention::Default,
            escaping: false,
            variadic: false,
            autoclosure: false,
        }],
        ret: None,
        body: Block { stmts: body },
        span,
    }
}

impl Checker {
    /// Types usable as dictionary keys. The hashers of those that need one
    /// are made later (see `make_hashers`).
    pub(super) fn is_hashable(&self, t: Type) -> bool {
        let ok = match t {
            Type::Bool | Type::String | Type::Character | Type::Pointer(_) => true,
            Type::Enum(_) | Type::Struct(_) | Type::Class(_) => self.conforms_to(t, "Hashable"),
            _ if t.is_numeric() => true,
            _ => match (t.optional_inner().or(t.array_elem()), t.dict_types()) {
                (Some(x), _) => self.is_hashable(x),
                (None, Some((_, v))) => self.is_hashable(v),
                _ => false,
            },
        };
        if ok && !t.is_numeric() && !matches!(t, Type::Bool | Type::String | Type::Character | Type::Pointer(_)) {
            self.hash_wanted.borrow_mut().push(t);
        }
        ok
    }

    /// Whether type `id` or a superclass says how to hash its values:
    /// with `hash(into:)`, or else with `hashValue`.
    pub(super) fn own_hash(&self, id: StructId) -> (bool, bool) {
        let mut c = Some(id);
        let (mut into, mut value) = (false, false);
        while let Some(x) = c {
            into |= self.methods.contains_key(&(x, HASH.to_string(), vec![Some("into".to_string())]));
            value |= self.methods.contains_key(&(x, member_key(FuncKind::Getter, "hashValue"), vec![]))
                || self.struct_info(x).field("hashValue").is_some();
            c = self.struct_info(x).superclass;
        }
        (into, value)
    }

    /// Makes the functions that hash the keys seen so far.
    pub(super) fn make_hashers(&mut self) -> Result<()> {
        loop {
            let next = self.hash_wanted.borrow_mut().pop();
            let Some(t) = next else { return Ok(()) };
            if !self.hash_seen.insert(t) {
                continue;
            }
            let (name, args) = match t {
                Type::Struct(id) | Type::Enum(id) | Type::Class(id) => {
                    if self.own_hash(id) == (false, false) {
                        let fields: Vec<Type> = self.struct_info(id).fields.iter().map(|f| f.ty).collect();
                        fields.into_iter().for_each(|f| {
                            self.is_hashable(f);
                        });
                        continue;
                    }
                    ("__tsHashed", vec![t])
                }
                _ => match (t.optional_inner(), t.array_elem(), t.dict_types()) {
                    (Some(x), _, _) => ("__tsHashedOptional", vec![x]),
                    (_, Some(x), _) => ("__tsHashedArray", vec![x]),
                    (_, _, Some((k, v))) => ("__tsHashedDictionary", vec![k, v]),
                    _ => continue,
                },
            };
            let Some(decl) = self.generic_funcs.get(name).and_then(|ds| ds.first()).cloned() else { continue };
            let bound = decl.generics.iter().map(|g| g.name.clone()).zip(args).collect();
            let symbol = self.instance(&decl, None, &HashMap::new(), bound, decl.name_span)?;
            self.hashers.push((t, symbol));
        }
    }

    /// `x.hash(into: &h)` where `x` has no such method becomes
    /// `h.__combine(x)`, and `x.hashValue` becomes `__tsHashValue(x)`.
    pub(super) fn rewrite_hash(&mut self, e: &mut Expr) {
        let span = e.span;
        let (recv, into) = match &e.kind {
            ExprKind::Member(recv, n, _) if n == "hashValue" => (recv, false),
            ExprKind::Call { callee: Callee::Method(recv, n, _), args, .. }
                if n == HASH
                    && args.len() == 1
                    && args[0].label.as_deref() == Some("into")
                    && matches!(args[0].value.kind, ExprKind::InOut(_)) =>
            {
                (recv, true)
            }
            _ => return,
        };
        if matches!(&recv.kind, ExprKind::Name(n) if n == "super") {
            return;
        }
        let Ok(t) = self.expr(&mut recv.clone(), None) else { return };
        let own = match t {
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => self.own_hash(id),
            _ => (false, false),
        };
        if (if into { own.0 } else { own.1 }) || !self.is_hashable(t) {
            return;
        }
        let kind = std::mem::replace(&mut e.kind, ExprKind::Nil);
        let (callee, value) = match kind {
            ExprKind::Member(recv, _, at) => (Callee::Name("__tsHashValue".into(), at), *recv),
            ExprKind::Call { callee: Callee::Method(recv, _, at), mut args, .. } => {
                let ExprKind::InOut(hasher) = args.remove(0).value.kind else { unreachable!() };
                let value = if own.1 { Expr::new(ExprKind::Member(recv, "hashValue".into(), at), span) } else { *recv };
                (Callee::Method(hasher, "__combine".into(), at), value)
            }
            _ => unreachable!(),
        };
        e.kind = ExprKind::Call { callee, args: vec![Arg { label: None, value }], target: CallTarget::Unresolved };
    }
}
