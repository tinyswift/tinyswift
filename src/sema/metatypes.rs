//! Types as values: `Int.self`, `type(of: x)` and parameters of the type
//! `T.Type`.
//!
//! `T.Type` is the library's empty struct `__Metatype<T>`: generic code is
//! compiled once for each type, so the type's name says it all, and
//! `t.make()` for a `t: T.Type` is `T.make()`.
//!
//! `P.Type` for a protocol `P` is `any` of a protocol named `P.Type`, to
//! which `__Metatype<T>` conforms if `T` conforms to `P`. Its members are
//! called as others that the witness table lacks (`opening.rs`). The type of
//! an object of a class with subclasses is an error unless it becomes one.

use super::opening::{Doing, checked};
use super::*;

/// See `type_held`.
const TYPE_OF: &str = "__typeOf";

/// The library's struct for the values of the type `T.Type`.
pub(crate) const METATYPE: &str = "__Metatype";

/// The library's protocol whose `any` is `Any.Type`.
const ANY_METATYPE: &str = "__AnyMetatype";

/// The program's classes, by name: what `C.Type` needs to know of a class `C`
/// that has subclasses, whose types are values of it, too.
#[derive(Default)]
pub(super) struct ClassTypes {
    pub superclasses: HashMap<String, String>,
    /// Those of the types themselves.
    pub members: HashMap<String, Vec<FuncDecl>>,
}

/// `T` for the type `T.Type`.
pub(super) fn metatype_param(t: &TypeRef) -> Option<&String> {
    match &t.kind {
        TypeRefKind::Generic(name, of) if name == METATYPE => match &of[0].kind {
            TypeRefKind::Name(n) => Some(n),
            _ => None,
        },
        _ => None,
    }
}

impl Checker {
    /// `X` if `t` is `X.Type`.
    pub(super) fn metatype_of(&self, t: Type) -> Option<Type> {
        let Type::Struct(id) = t else { return None };
        match self.instance_args.get(&id) {
            Some((name, args)) if name == METATYPE => args.first().copied(),
            _ => None,
        }
    }

    /// The type of the values of `P.Type`, for the protocols of the `any P`
    /// type `any`: `any` of the protocol named `P.Type`, to which the
    /// `T.Type` of each `T: P` conforms.
    pub(super) fn any_metatype(&mut self, any: Type, span: Span) -> Result<Type> {
        self.has_metatypes = true;
        let mut names = Vec::new();
        for p in any.existential_protos().unwrap() {
            names.push((self.metatype_protocol(&p, span), span));
        }
        if names.is_empty() {
            names.push((ANY_METATYPE.into(), span));
        }
        self.existential_type(&names)
    }

    /// The type of the values of `C.Type` for the class `t`, if it has
    /// subclasses: `any` of the protocol named `C.Type`, as if `C` were a
    /// protocol to which it and its subclasses conform.
    pub(super) fn class_metatype(&mut self, t: Type, span: Span) -> Result<Option<Type>> {
        let Type::Class(id) = t else { return Ok(None) };
        let name = self.struct_info(id).name.clone();
        if !self.class_types.superclasses.values().any(|up| *up == name) {
            return Ok(None);
        }
        self.has_metatypes = true;
        let of = self.metatype_protocol(&name, span);
        self.existential_type(&[(of, span)]).map(Some)
    }

    /// The type of `[Animal.self, Dog.self]`'s elements: `C.Type` for the
    /// class that all inherit from, if `types` are types of several classes.
    pub(super) fn common_class_type(&mut self, types: &[Type], span: Span) -> Result<Option<Type>> {
        let all: Option<Vec<StructId>> = types
            .iter()
            .map(|t| if let Some(Type::Class(c)) = self.metatype_of(*t) { Some(c) } else { None })
            .collect();
        let Some(all) = all.filter(|all| all.iter().any(|c| *c != all[0])) else { return Ok(None) };
        let mut common = Some(all[0]);
        while let Some(c) = common {
            if all.iter().all(|x| self.is_subclass(*x, c)) {
                return self.class_metatype(Type::Class(c), span);
            }
            common = self.struct_info(c).superclass;
        }
        Ok(None)
    }

    /// The class `C` if `any` is what `C.Type` holds the types of.
    pub(super) fn class_held(&self, any: Type) -> Option<Type> {
        let [name] = &any.existential_protos()?[..] else { return None };
        self.user_classes.contains(name).then(|| self.nominal_type(self.struct_ids[name.as_str()]))
    }

    /// The members named `name` of the type of the class `class`, with those
    /// of its superclasses.
    pub(super) fn class_type_members(&self, class: &str, name: &str) -> Vec<FuncDecl> {
        let mut found: Vec<FuncDecl> = Vec::new();
        let mut at = Some(class.to_string());
        while let Some(c) = at {
            for f in self.class_types.members.get(&c).into_iter().flatten().filter(|f| is_named(&f.name, name)) {
                let required = f.kind != FuncKind::Init || self.required_spans.contains(&f.name_span.start);
                let same = |g: &FuncDecl| g.kind == f.kind && overloads::alike(g, f);
                if required && !found.iter().any(same) {
                    found.push(f.clone());
                }
            }
            at = self.class_types.superclasses.get(&c).cloned();
        }
        found
    }

    /// The stored property `name` of the type of the class `class`.
    pub(super) fn class_type_property(&self, class: &str, name: &str, span: Span) -> Option<PropReq> {
        let mut at = Some(class.to_string());
        while let Some(c) = at {
            if let Some(v) = self.statics.get(&(*self.struct_ids.get(c.as_str())?, name.to_string())) {
                let ty = self.written(v.ty, span);
                return Some(PropReq {
                    name: name.into(),
                    name_span: span,
                    ty,
                    settable: false,
                    sets_elsewhere: false,
                    is_static: true,
                });
            }
            at = self.class_types.superclasses.get(&c).cloned();
        }
        None
    }

    fn metatype_protocol(&mut self, p: &str, span: Span) -> String {
        let name = format!("{p}.Type");
        if self.protocols.contains_key(&name) {
            return name;
        }
        let mut parents = vec![(ANY_METATYPE.to_string(), span)];
        for (q, _) in self.protocols.get(p).map(|d| d.parents.clone()).unwrap_or_default() {
            parents.push((self.metatype_protocol(&q, span), span));
        }
        let decl = ProtocolDecl {
            name: name.clone(),
            name_span: span,
            parents,
            funcs: Vec::new(),
            props: Vec::new(),
            assoc: Vec::new(),
            primary: Vec::new(),
            wheres: Vec::new(),
        };
        self.protocols.insert(name.clone(), decl);
        name
    }

    /// The `any P` whose types the values of `any` are, if that is an
    /// `any P.Type`.
    pub(super) fn any_of_metatype(&self, any: Type) -> Option<Type> {
        let of: Option<Vec<String>> =
            any.existential_protos()?.iter().map(|p| p.strip_suffix(".Type").map(str::to_string)).collect();
        of.filter(|of| !of.is_empty()).map(Type::existential)
    }

    /// The `any P` whose types the values of `t` are.
    pub(super) fn held_by_metatype(&self, t: Type) -> Option<Type> {
        match t.existential_protos()? {
            ps if ps == [ANY_METATYPE] => Some(Type::existential(vec![])),
            _ => self.any_of_metatype(t),
        }
    }

    /// Whether `e` is an `any P.Type`.
    pub(super) fn names_held_type(&mut self, e: &Expr) -> bool {
        self.has_metatypes && self.expr(&mut e.clone(), None).is_ok_and(|t| self.held_by_metatype(t).is_some())
    }

    /// Whether `a == b` compares types that only the running program knows.
    pub(super) fn compares_types(&self, a: Type, b: Type) -> bool {
        let known = |t: Type| self.metatype_of(t.optional_inner().unwrap_or(t)).is_some();
        let held = |t: Type| {
            let ps = t.optional_inner().unwrap_or(t).existential_protos().unwrap_or_default();
            self.protocol_closure(ps).iter().any(|p| p == ANY_METATYPE)
        };
        let optional = a.optional_inner().is_some() || b.optional_inner().is_some();
        (known(a) || held(a)) && (known(b) || held(b)) && (optional || held(a) || held(b))
    }

    /// `__typeOf(c)` in the function that `type(of:)` of an `any P` calls:
    /// the type of `c`, which may be an object of a subclass.
    fn type_held(&mut self, value: Expr, span: Span) -> Result<Expr> {
        let mut value = value;
        let t = self.expr(&mut value, None)?;
        let subclasses = self.subclasses(t);
        let ret = match self.param("__R") {
            Some(ret) => ret,
            None => self.any_metatype(Type::existential(vec![]), span)?,
        };
        let mut made = self.type_as(t, ret, span)?;
        for s in subclasses {
            let test = self.is_object_of(&value, t, s, span)?;
            let this = self.type_as(s, ret, span)?;
            made = Expr::new(ExprKind::Ternary(Box::new(test), Box::new(this), Box::new(made)), span);
        }
        Ok(made)
    }

    /// Whether the checked `value` is an object of the class `s`, checked.
    fn is_object_of(&mut self, value: &Expr, t: Type, s: Type, span: Span) -> Result<Expr> {
        let target = TypeRef { kind: TypeRefKind::Name("__X".into()), span };
        let value = Box::new(checked(value.clone(), t));
        let test = ExprKind::Cast { value, kind: CastKind::Is, ty: target, target: s };
        self.within_names(&HashMap::from([("__X".to_string(), s)]), |c| {
            let mut test = Expr::new(test, span);
            c.expr(&mut test, None).map(|t| checked(test, t))
        })
    }

    /// The subclasses of the class `t`, those with the most superclasses
    /// last.
    pub(super) fn subclasses(&self, t: Type) -> Vec<Type> {
        if let Type::Class(id) = t {
            let all = (0..self.structs.len() as u32).map(StructId);
            let depth = |mut s: StructId| {
                let mut n = 0;
                while let Some(up) = self.struct_info(s).superclass {
                    (s, n) = (up, n + 1);
                }
                n
            };
            let mut found: Vec<_> =
                all.filter(|s| *s != id && self.is_subclass(*s, id)).map(|s| (depth(s), s)).collect();
            found.sort_by_key(|(n, s)| (*n, s.0));
            return found.into_iter().map(|(_, s)| self.nominal_type(s)).collect();
        }
        Vec::new()
    }

    /// `type(of: x).make()` where `x` may be an object of a subclass:
    /// `x is C ? C.make() : B.make()`.
    fn member_of_class(&mut self, e: &mut Expr) -> Result<bool> {
        fn names_object(e: &Expr) -> bool {
            match &e.kind {
                ExprKind::Name(_) | ExprKind::SelfRef => true,
                ExprKind::Member(b, _, _) | ExprKind::Paren(b) => names_object(b),
                _ => false,
            }
        }
        fn base_of(e: &mut Expr) -> Option<(&mut Expr, &String)> {
            match &mut e.kind {
                ExprKind::Member(b, m, _) => Some((b, m)),
                ExprKind::Call { callee: Callee::Method(b, m, _), .. } => Some((b, m)),
                _ => None,
            }
        }
        let span = e.span;
        let Some((base, member)) = base_of(e) else { return Ok(false) };
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &base.kind else { return Ok(false) };
        let [Arg { label: Some(l), value }] = &args[..] else { return Ok(false) };
        if n != "type"
            || l != "of"
            || self.lookup(n).is_some()
            || self.funcs_named(n).next().is_some()
            || !names_object(value)
        {
            return Ok(false);
        }
        let (mut value, member) = (value.clone(), member.clone());
        let t = self.expr(&mut value, None)?;
        let mut subclasses = self.subclasses(t);
        if subclasses.is_empty() {
            return Ok(false);
        }
        // What is stored belongs to one class.
        let mut from = self.member_owner(t);
        while let Some(id) = from {
            if self.statics.contains_key(&(id, member.clone())) {
                subclasses.clear();
            }
            from = self.struct_info(id).superclass;
        }
        let of = |c: &Self, s: Type| {
            let mut one = e.clone();
            let (base, _) = base_of(&mut one).expect("it has one");
            let id = c.member_owner(s).expect("a class");
            *base = Expr::new(ExprKind::Name(c.struct_info(id).name.clone()), base.span);
            one
        };
        let mut made = of(self, t);
        for s in subclasses {
            let test = self.is_object_of(&value, t, s, span)?;
            let this = of(self, s);
            made = Expr::new(ExprKind::Ternary(Box::new(test), Box::new(this), Box::new(made)), span);
        }
        *e = made;
        Ok(true)
    }

    /// `value is C.Type`, for the class whose type is `t` and its subclasses:
    /// each has a `C.Type` of its own here.
    pub(super) fn class_type_cast(
        &mut self,
        value: &Expr,
        vt: Type,
        t: Type,
        kind: CastKind,
        span: Span,
    ) -> Result<Option<Expr>> {
        let Some(class @ Type::Class(id)) = self.metatype_of(t) else { return Ok(None) };
        let all = (0..self.structs.len() as u32).map(StructId);
        let classes: Vec<_> = all.filter(|s| *s != id && self.is_subclass(*s, id)).collect();
        if classes.is_empty() || vt.existential_protos().is_none() {
            return Ok(None);
        }
        if kind != CastKind::Is {
            let message = format!("casting to '{t}' is not supported yet, as '{class}' has subclasses");
            return Err(Diagnostic::error(span, message));
        }
        let value = checked(value.clone(), vt);
        let mut made = Expr::new(ExprKind::Bool(false), span);
        for id in [id].into_iter().chain(classes) {
            let meta = self.generic_type(METATYPE, vec![self.nominal_type(id)], span)?;
            let other = Expr::new(library_members::library_call(meta.to_string(), vec![], span), span);
            let args = [value.clone(), other].map(|value| Arg { label: None, value }).into();
            let same = Expr::new(library_members::library_call("__tsSameType".into(), args, span), span);
            made = Expr::new(ExprKind::Binary(BinOp::Or, Box::new(made), Box::new(same)), span);
        }
        Ok(Some(made))
    }

    /// `T.self` as an `any P.Type`, checked.
    fn type_as(&mut self, t: Type, any: Type, span: Span) -> Result<Expr> {
        let meta = self.generic_type(METATYPE, vec![t], span)?;
        let mut e = Expr::new(library_members::library_call(meta.to_string(), vec![], span), span);
        self.expr(&mut e, Some(any))?;
        self.convert(&mut e, any)?;
        Ok(checked(e, any))
    }

    /// Whether `e`, which is no variable, may be the name of a type.
    pub(super) fn may_name_type(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(n) => {
                self.lookup(n).is_none()
                    && (self.param(n).is_some() || n == "Self" || n.starts_with(|c: char| c.is_uppercase() || c == '_'))
            }
            ExprKind::Member(b, m, _) => m.starts_with(|c: char| c.is_uppercase()) && self.may_name_type(b),
            ExprKind::ArrayLit(elems) => elems.len() == 1 && self.may_name_type(&elems[0]),
            ExprKind::DictLit(pairs) => {
                pairs.len() == 1 && self.may_name_type(&pairs[0].0) && self.may_name_type(&pairs[0].1)
            }
            ExprKind::Tuple(elems) => !elems.is_empty() && elems.iter().all(|(_, x)| self.may_name_type(x)),
            ExprKind::Paren(x) | ExprKind::BindOptional(x) => self.may_name_type(x),
            ExprKind::TypeExpr(_) => true,
            _ => false,
        }
    }

    /// Makes the `Int?` that the chain `e` starts with a type. Whether the
    /// chain has another `?`, if so.
    fn optional_base(&self, e: &mut Expr) -> Option<bool> {
        if matches!(e.kind, ExprKind::BindOptional(_)) && self.may_name_type(e) {
            e.kind = ExprKind::TypeExpr(self.named_type(e)?);
            return Some(false);
        }
        match &mut e.kind {
            ExprKind::BindOptional(x) => self.optional_base(x).map(|_| true),
            ExprKind::Member(x, ..)
            | ExprKind::TupleField(x, _)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::Subscript(x, _)
            | ExprKind::Call { callee: Callee::Method(x, ..), .. } => self.optional_base(x),
            _ => None,
        }
    }

    /// The type that `e` names.
    pub(super) fn named_type(&self, e: &Expr) -> Option<TypeRef> {
        type_refs::named_type(e)
    }

    /// Whether `e` is a type that starts with a type parameter: `C.Element`.
    fn is_member_type(&self, e: &Expr) -> bool {
        let ExprKind::Member(base, m, _) = &e.kind else { return false };
        m.starts_with(|c: char| c.is_uppercase()) && self.starts_with_parameter(base)
    }

    fn starts_with_parameter(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(n) => self.param(n).is_some() && self.lookup(n).is_none(),
            _ => self.is_member_type(e),
        }
    }

    /// What `C.Element` is, in `C.Element.zero` and `C.Element(3)`.
    pub(super) fn rewrite_member_type(&mut self, e: &mut Expr) {
        let span = e.span;
        let ty = |me: &mut Self, x: &Expr| {
            let named = me.named_type(x)?;
            let t = me.resolve_value_type(&named).ok()?;
            Some(me.written(t, x.span))
        };
        match &mut e.kind {
            ExprKind::Member(base, ..) | ExprKind::Call { callee: Callee::Method(base, ..), .. }
                if self.is_member_type(base) =>
            {
                let Some(t) = ty(self, base) else { return };
                base.kind = match &t.kind {
                    TypeRefKind::Name(n) => ExprKind::Name(n.clone()),
                    _ => ExprKind::TypeExpr(t),
                };
            }
            ExprKind::Call { callee, .. } => {
                let Callee::Method(base, m, at) = callee else { return };
                if !m.starts_with(|c: char| c.is_uppercase()) || !self.starts_with_parameter(base) {
                    return;
                }
                let at = *at;
                let whole = Expr::new(ExprKind::Member(base.clone(), m.clone(), at), span);
                let Some(t) = ty(self, &whole) else { return };
                *callee = match &t.kind {
                    TypeRefKind::Name(n) => Callee::Name(n.clone(), at),
                    _ => Callee::Type(t),
                };
            }
            _ => {}
        }
    }

    /// Makes `X.self`, `type(of: x)` and members of `T.Type` values what
    /// they stand for.
    pub(super) fn rewrite_metatype(&mut self, e: &mut Expr) -> Result<()> {
        let span = e.span;
        // `Int?.self`
        if let ExprKind::OptionalEval(x) = &e.kind
            && matches!(&x.kind, ExprKind::Member(b, m, _)
                if m == "self" && matches!(b.kind, ExprKind::BindOptional(_)) && self.may_name_type(b))
        {
            let ExprKind::OptionalEval(x) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
            *e = *x;
        }
        // `Int?.parse("7")`
        if let ExprKind::OptionalEval(x) = &mut e.kind
            && let Some(rest) = self.optional_base(x)
            && !rest
        {
            let ExprKind::OptionalEval(x) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
            *e = *x;
        }
        if self.member_of_class(e)? || self.mirror(e)? {
            return Ok(());
        }
        match &mut e.kind {
            ExprKind::Member(base, m, _) if m == "self" => {
                if self.may_name_type(base)
                    && let Some(tr) = self.named_type(base)
                {
                    let nominal = match &base.kind {
                        ExprKind::Name(n) if !self.param(n).is_some() => self.struct_ids.get(n).copied(),
                        _ => None,
                    };
                    if let Some(id) = nominal {
                        let meta = self.generic_type(METATYPE, vec![self.nominal_type(id)], span)?;
                        e.kind = library_members::library_call(meta.to_string(), vec![], span);
                        return Ok(());
                    }
                    let t = match (self.resolve_value_type(&tr), &base.kind) {
                        (Ok(t), _) => t,
                        (Err(d), ExprKind::Name(n)) if self.param(n).is_some() => return Err(d),
                        (Err(d), ExprKind::Name(n)) if d.message.starts_with("cannot find type") => {
                            return Err(Diagnostic::error(base.span, format!("cannot find '{n}' in scope")));
                        }
                        (Err(d), _) => return Err(d),
                    };
                    // (Other members have copies in the subclasses.)
                    if self.in_init
                        && matches!(&base.kind, ExprKind::Name(n) if n == "Self")
                        && !self.subclasses(t).is_empty()
                    {
                        let args = vec![Arg { label: None, value: Expr::new(ExprKind::SelfRef, span) }];
                        e.kind = library_members::library_call("__tsClassType".into(), args, span);
                        return Ok(());
                    }
                    let meta = self.generic_type(METATYPE, vec![t], span)?;
                    e.kind = library_members::library_call(meta.to_string(), vec![], span);
                    return Ok(());
                }
                // A property named `self`.
                if self.structs.iter().any(|s| s.field("self").is_some()) {
                    return Ok(());
                }
                // `x.self` is `x`.
                let base = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                *e = Expr::new(ExprKind::Paren(Box::new(base)), span);
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. }
                if n == "type"
                    && matches!(&args[..], [Arg { label: Some(l), .. }] if l == "of")
                    && self.lookup(n).is_none()
                    && self.funcs_named(n).next().is_none() =>
            {
                let mut value = args.pop().unwrap().value;
                let t = self.expr(&mut value, None)?;
                if t.existential_protos().is_some() {
                    let doing = Doing {
                        params: vec![(t, false)],
                        me: 0,
                        ret: self.any_metatype(t, span)?,
                        throws: None,
                        is_async: false,
                        body: format!("{TYPE_OF}(__c)"),
                        callee: String::new(),
                        owner: None,
                    };
                    let sig = self.opened(TYPE_OF.into(), doing, span)?;
                    let ret = sig.ret;
                    *e = checked(self.opened_call(&sig, value, vec![], span)?, ret);
                    return Ok(());
                }
                if !self.subclasses(t).is_empty() {
                    let args = vec![Arg { label: None, value: checked(value, t) }];
                    e.kind = library_members::library_call("__tsClassType".into(), args, span);
                    if self.class_metatype(t, span)?.is_some() {
                        let of = TypeRefKind::Generic(METATYPE.into(), vec![self.written(t, span)]);
                        let value = Box::new(e.clone());
                        let ty = TypeRef { kind: of, span };
                        e.kind = ExprKind::Cast { value, kind: CastKind::AsForced, ty, target: Type::Unknown };
                    }
                    return Ok(());
                }
                let meta = self.generic_type(METATYPE, vec![t], span)?;
                // (The type of such a type is taken to be itself.)
                if meta == t {
                    *e = checked(value, t);
                    return Ok(());
                }
                let mut value = Expr::new(ExprKind::Checked(Box::new(value)), span);
                value.ty = t;
                let args = vec![Arg { label: Some("of".into()), value }];
                e.kind = library_members::library_call(meta.to_string(), args, span);
            }
            ExprKind::Call { callee: Callee::Name(n, _), args, .. } if n == TYPE_OF => {
                let value = args.pop().unwrap().value;
                *e = self.type_held(value, span)?;
            }
            ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "__tsTypeName" => {
                if let Some(t) = self.param("T") {
                    e.kind = ExprKind::Str(vec![InterpPart::Lit(self.printed_name(t))]);
                }
            }
            ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "__tsTypeId" => {
                if let Some(t) = self.param("T") {
                    let id = self.type_ids.iter().position(|x| *x == t).unwrap_or(self.type_ids.len());
                    if id == self.type_ids.len() {
                        self.type_ids.push(t);
                    }
                    e.kind = ExprKind::Int(id as i128 + 1);
                }
            }
            ExprKind::Member(base, ..)
            | ExprKind::Subscript(base, _)
            | ExprKind::Call { callee: Callee::Method(base, ..), .. } => {
                // `[Int].make()`
                if matches!(base.kind, ExprKind::ArrayLit(_) | ExprKind::DictLit(_))
                    && self.may_name_type(base)
                    && let Some(tr) = self.named_type(base)
                {
                    base.kind = ExprKind::TypeExpr(tr);
                    return Ok(());
                }
                let named = matches!(&base.kind, ExprKind::Member(_, m, _) if m == "self")
                    || matches!(&base.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n == "type");
                if !(self.has_metatypes || named) || !plain_expr(base) || matches!(base.kind, ExprKind::Checked(_)) {
                    return Ok(());
                }
                if matches!(&base.kind, ExprKind::Name(n) if self.lookup(n).is_none()) {
                    return Ok(());
                }
                // (`self` in a static method, which may be a subclass, is `Self`.)
                if matches!(base.kind, ExprKind::SelfRef) && self.self_ctx.is_none() {
                    return Ok(());
                }
                let Ok(bt) = self.expr(&mut (**base).clone(), None) else { return Ok(()) };
                let Some(t) = self.metatype_of(bt) else { return Ok(()) };
                self.instantiate_extended(t)?;
                let name = match self.member_owner(t) {
                    Some(id) if self.struct_info(id).builtin.is_none() => self.struct_info(id).name.clone(),
                    _ if t.is_numeric() || matches!(t, Type::Bool | Type::String | Type::Character) => t.to_string(),
                    Some(id) => self.struct_info(id).name.clone(),
                    None => return Err(Diagnostic::error(span, format!("members of '{bt}' are not supported yet"))),
                };
                **base = Expr::new(ExprKind::Name(name), base.span);
            }
            _ => {}
        }
        Ok(())
    }

    /// The name of `t` as Swift prints it: `Array<Int>`, and `Inner` for
    /// `Outer.Inner`.
    fn printed_name(&self, t: Type) -> String {
        let name = |t: Type| self.printed_name(t);
        let list = |ts: &[Type]| ts.iter().map(|t| name(*t)).collect::<Vec<_>>().join(", ");
        match t {
            Type::Void => "()".into(),
            Type::Array(_) => format!("Array<{}>", name(t.array_elem().unwrap())),
            Type::Optional(_) => format!("Optional<{}>", name(t.optional_inner().unwrap())),
            Type::Dict(_) => {
                let (k, v) = t.dict_types().unwrap();
                format!("Dictionary<{}, {}>", name(k), name(v))
            }
            Type::Tuple(_) => {
                let elems = t.tuple_elems().unwrap().into_iter();
                let elems = elems.map(|(l, t)| match l {
                    Some(l) => format!("{l}: {}", name(t)),
                    None => name(t),
                });
                format!("({})", elems.collect::<Vec<_>>().join(", "))
            }
            Type::Struct(id) | Type::Enum(id) | Type::Class(id) => match self.instance_args.get(&id) {
                Some((n, args)) if n == METATYPE => format!("{}.Type", name(args[0])),
                Some((n, args)) => {
                    // (Not those of the types around it.)
                    let around = n.rsplit_once('.').map_or(0, |(o, _)| self.parameter_count(o));
                    let short = crate::codegen_c::unqualified(n);
                    match &args[around.min(args.len())..] {
                        [] => short.into_owned(),
                        own => format!("{short}<{}>", list(own)),
                    }
                }
                None => crate::codegen_c::unqualified(&self.struct_info(id).name).into_owned(),
            },
            _ => t.to_string(),
        }
    }
}
