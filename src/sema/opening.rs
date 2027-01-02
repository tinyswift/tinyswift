//! What an `any P` value does with the value it holds, beyond the calls that
//! every value of the type answers alike (`existentials.rs`): `p.move()` that
//! changes it, `p.count = 1`, requirements that give a `Self` or an
//! associated type, and generic functions that take it as their `T: P`.
//!
//! Each is a function `__cN(p, ...)` that asks `p` for a function that does
//! it for the type of the value it holds, and calls that:
//!
//! ```swift
//! func __wN<X>(_ x: X) -> (inout any P, Int) -> R {
//!     return { (b: inout any P, a0: Int) in
//!         var c = b as! X
//!         b = nothing
//!         defer { b = c }
//!         return c.move(by: a0)
//!     }
//! }
//! func __cN(_ p: inout any P, _ a0: Int) -> R { return p.__wN()(&p, a0) }
//! ```
//!
//! `__wN` is one more requirement of `P`, which `fill_witnesses` meets once
//! all types whose values become an `any P` are known.

use super::existentials::same_shape;
use super::*;
use crate::lexer::Tok;

/// The variable that holds the `any P` in such a function.
const HELD: &str = "__held";

/// The `any P` that holds nothing, which is in `HELD` while its value is
/// changed: so nothing else holds the value, and changing it copies nothing.
pub(super) const NOTHING: &str = "__nothing";

/// `p.__weakly`: a function that gives the object `p` while there is one.
const WEAKLY: &str = "__weakly";

/// See `as_any`.
pub(super) const AS_ANY: &str = "__asAny";

/// A requirement `__wN`.
#[derive(Clone)]
pub(super) struct Opened {
    decl: FuncDecl,
    /// The types that it names.
    names: HashMap<String, Type>,
}

/// What to do with the value in an `any P`.
pub(super) struct Doing {
    /// The parameters: the first is the `any P`, unless `me` is another.
    pub params: Vec<(Type, bool)>,
    /// Which of them is the `any P`.
    pub me: usize,
    pub ret: Type,
    pub throws: Option<Type>,
    pub is_async: bool,
    /// The expression (or an assignment), in which `__c` is the value and
    /// `__a1` the parameter with that index.
    pub body: String,
    /// The function that `__callee` in `body` calls.
    pub callee: String,
    /// The type whose method or static method (`false`) `__cN` is to be. A
    /// method's `self` is the first parameter.
    pub owner: Option<((StructId, bool), bool)>,
}

/// Whether `r` is a requirement `__wN`.
pub(super) fn is_opened(r: &Req) -> bool {
    r.name.starts_with("__w")
}

/// Starts what `parsed` takes for the hidden name of a `lazy` property.
pub(super) const LAZY_NAME: &str = "__lazy_name_";

/// `src` as declarations with every token at `span`, and `callee` for the
/// name `__callee`.
pub(super) fn parsed(src: &str, callee: &str, span: Span) -> Vec<FuncDecl> {
    let mut tokens = crate::lexer::lex(src).expect("generated code lexes");
    for t in &mut tokens {
        t.span = span;
        let Tok::Ident(n) = &t.tok else { continue };
        if n == "__callee" {
            t.tok = Tok::Ident(callee.to_string());
        } else if let Some(name) = n.strip_prefix(LAZY_NAME) {
            t.tok = Tok::Ident(format!("{LAZY}{name}"));
        }
    }
    let program = crate::parser::parse(tokens).expect("generated code parses");
    let funcs = program.items.into_iter().map(|i| match i {
        Item::Func(f) => f,
        _ => unreachable!(),
    });
    funcs.collect()
}

/// The arguments `(a: __a1, __a2)` for `params`, from the parameter `first`.
pub(super) fn arguments_text(labels: &[Option<String>], inouts: &[bool], first: usize) -> String {
    let args = labels.iter().enumerate().map(|(i, l)| {
        let label = l.as_ref().map(|l| format!("{l}: ")).unwrap_or_default();
        format!("{label}{}__a{}", if inouts[i] { "&" } else { "" }, first + i)
    });
    args.collect::<Vec<_>>().join(", ")
}

impl Checker {
    /// Whether the values of the `any P` type `t` are objects.
    pub(super) fn holds_objects(&self, t: Type) -> bool {
        let Some(ps) = t.existential_protos() else { return false };
        self.protocol_closure(ps).iter().any(|p| p == "AnyObject" || self.user_classes.contains(p))
    }

    fn any_has(&self, any: Type, p: &str) -> bool {
        any.existential_protos().is_some_and(|ps| self.protocol_closure(ps).iter().any(|q| q == p))
    }

    /// The function `__cN` that does `doing`, which `key` names among those
    /// of the `any P` type.
    pub(super) fn opened(&mut self, key: String, doing: Doing, span: Span) -> Result<FuncSig> {
        let any = doing.params[doing.me].0;
        let Type::Existential(tid) = any else { unreachable!() };
        if let Some(s) = self.opened_calls.get(&(tid, key.clone())) {
            return Ok(self.all_sigs[s].clone());
        }
        self.existential_reqs(any)?;
        let n = self.opened_calls.len();
        let changes = doing.params[doing.me].1;
        let mut names = HashMap::from([("__R".to_string(), doing.ret)]);
        if let Some(t) = doing.ret.optional_inner() {
            names.insert("__T".into(), t);
        }
        if let Some(((id, _), _)) = doing.owner {
            names.insert("__S".into(), self.struct_info(id).self_type(id));
        }
        let (mut types, mut closure, mut own, mut args) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
        for (i, (t, inout)) in doing.params.iter().enumerate() {
            names.insert(format!("__A{i}"), *t);
            let name = if i == doing.me { HELD.to_string() } else { format!("__a{i}") };
            let written = format!("{}__A{i}", if *inout { "inout " } else { "" });
            closure.push(format!("{name}: {written}"));
            let is_self = i == 0 && matches!(doing.owner, Some((_, true)));
            if !is_self {
                own.push(format!("_ {name}: {written}"));
            }
            args.push(format!("{}{}", if *inout { "&" } else { "" }, if is_self { "self" } else { &name }));
            types.push(written);
        }
        let mut effects = String::new();
        let mut before = String::from(if doing.ret == Type::Void { "" } else { "return " });
        let result = if doing.ret == Type::Void { "" } else { "-> __R " };
        if doing.is_async {
            effects.push_str("async ");
        }
        if doing.throws.is_some() {
            effects.push_str("throws ");
            before.push_str("try ");
        }
        if doing.is_async {
            before.push_str("await ");
        }
        let take = match changes {
            true => format!("var __c = {HELD} as! __X\n{HELD} = {NOTHING}\ndefer {{\n{HELD} = __c\n}}"),
            false => format!("let __c = {HELD} as! __X"),
        };
        let (types, closure, own, args) = (types.join(", "), closure.join(", "), own.join(", "), args.join(", "));
        let body = &doing.body;
        let src = format!(
            "func __w{n}<__X>(_ __x: __X) -> ({types}) {effects}-> {} {{
return {{ ({closure}) {effects}{result}in
{take}
{before}{body}
}}
}}
func __c{n}({own}) {effects}{result}{{
{before}{HELD}.__w{n}()({args})
}}
",
            if doing.ret == Type::Void { "Void" } else { "__R" }
        );
        let [witness, mut call] = <[FuncDecl; 2]>::try_from(parsed(&src, &doing.callee, span)).expect("two functions");
        let ret = self.within_names(&names, |c| c.resolve_type(witness.ret.as_ref().unwrap()))?;
        let owner = doing.owner.map(|(o, method)| {
            call.kind = if method { FuncKind::Normal } else { FuncKind::Static };
            call.mutating = method && doing.params[0].1;
            o
        });
        let sig = self.instance(&call, owner, &names, HashMap::new(), span)?;
        self.opened_calls.insert((tid, key), sig.clone());
        let slot = self.existentials[&tid].len();
        self.existentials.get_mut(&tid).unwrap().push(Req {
            name: witness.name.clone(),
            kind: FuncKind::Normal,
            labels: vec![],
            params: vec![],
            ret,
            mutating: false,
            implicit: false,
            throws: None,
        });
        self.opened_reqs.insert((tid, slot), Opened { decl: witness, names });
        Ok(self.all_sigs[&sig].clone())
    }

    pub(super) fn within_names<T>(&mut self, names: &HashMap<String, Type>, f: impl FnOnce(&mut Self) -> T) -> T {
        let mut inner = self.type_params.clone();
        inner.extend(names.iter().map(|(k, v)| (k.clone(), *v)));
        let saved = std::mem::replace(&mut self.type_params, inner);
        let r = f(self);
        self.type_params = saved;
        r
    }

    /// Meets the requirements `__wN` for the types whose values became an
    /// `any P` so far. Whether that made any function.
    pub(super) fn fill_witnesses(&mut self) -> Result<bool> {
        let mut some = false;
        loop {
            self.widen_tables()?;
            let mut open: Vec<(StructId, TyId)> = self
                .witnesses
                .iter()
                .filter(|((_, tid), table)| table.len() < self.existentials[tid].len())
                .map(|(k, _)| *k)
                .collect();
            if open.is_empty() {
                return Ok(some);
            }
            open.sort_by_key(|(id, tid)| (id.0, tid.0));
            for (id, tid) in open {
                let slot = self.witnesses[&(id, tid)].len();
                let Opened { decl, names } = self.opened_reqs[&(tid, slot)].clone();
                let bound = HashMap::from([("__X".to_string(), self.struct_info(id).self_type(id))]);
                let symbol = self.instance(&decl, None, &names, bound, decl.name_span)?;
                self.witnesses.get_mut(&(id, tid)).unwrap().push(Witness::Method(symbol));
                some = true;
            }
        }
    }

    /// `t`, a type in the declaration of a member of the protocols of `any`,
    /// as `any` gives it: `Self` is `any` and an associated type the `any Q`
    /// of what it conforms to. `None` for one of another type made of those.
    fn covariant(&mut self, t: &TypeRef, any: Type) -> Option<Type> {
        match &t.kind {
            TypeRefKind::Name(n) if n == "Self" => return Some(self.class_held(any).unwrap_or(any)),
            TypeRefKind::Name(n) => {
                if let Some(q) = self.assoc_bound(n, any) {
                    return Some(q);
                }
            }
            TypeRefKind::Member(base, n) if matches!(&base.kind, TypeRefKind::Name(s) if s == "Self") => {
                return self.assoc_bound(n, any);
            }
            TypeRefKind::Optional(inner, _) => return Some(Type::optional(self.covariant(inner, any)?)),
            TypeRefKind::Opaque(protos, same) => {
                let any = TypeRef { kind: TypeRefKind::Existential(protos.clone(), same.clone()), span: t.span };
                return self.resolve_type(&any).ok();
            }
            _ => {}
        }
        if self.of_self(t, any) {
            return None;
        }
        let bounds = self.bounds(any);
        self.within_names(&bounds, |c| c.resolve_type(t)).ok()
    }

    /// Whether the type `t` in a member of the protocols of `any` has `Self`
    /// or an associated type in it.
    pub(super) fn of_self(&self, t: &TypeRef, any: Type) -> bool {
        let mut names = HashSet::from(["Self".to_string()]);
        let bounds = self.bounds(any);
        for p in self.protocol_closure(any.existential_protos().unwrap_or_default()) {
            names.extend(self.protocols.get(&p).iter().flat_map(|d| d.assoc.iter().map(|a| a.name.clone())));
        }
        names.retain(|n| !bounds.contains_key(n));
        fn has(t: &TypeRef, names: &HashSet<String>) -> bool {
            match &t.kind {
                TypeRefKind::Name(n) => names.contains(n),
                TypeRefKind::Optional(i, _) | TypeRefKind::Array(i) | TypeRefKind::Member(i, _) => has(i, names),
                TypeRefKind::Dict(k, v) => has(k, names) || has(v, names),
                TypeRefKind::Tuple(es) => es.iter().any(|(_, t)| has(t, names)),
                TypeRefKind::Func(ps, r, .., e) => {
                    ps.iter().any(|p| has(p, names)) || has(r, names) || e.as_ref().is_some_and(|e| has(e, names))
                }
                TypeRefKind::Generic(_, args) => args.iter().any(|a| has(a, names)),
                // (Another type for each `Self`.)
                TypeRefKind::Opaque(..) => true,
                TypeRefKind::Existential(_, same) => constraints::same_types(same).any(|t| has(t, names)),
            }
        }
        has(t, &names)
    }

    /// The `any Q` that the associated type `name` of `any` is known to be.
    fn assoc_bound(&mut self, name: &str, any: Type) -> Option<Type> {
        if let Some(t) = self.bounds(any).get(name) {
            return Some(*t);
        }
        let mut found = false;
        let mut all: Vec<(String, Span)> = Vec::new();
        for p in self.protocol_closure(any.existential_protos()?) {
            let Some(d) = self.protocols.get(&p) else { continue };
            for a in d.assoc.iter().filter(|a| a.name == name) {
                found = true;
                all.extend(a.constraints.iter().cloned());
            }
        }
        all.retain(|(p, _)| p != "Sendable");
        if !found {
            return None;
        }
        self.existential_type(&all).ok()
    }

    /// The members named `name` that the protocols of `any` require or have
    /// from an extension.
    fn protocol_members(&self, any: Type, name: &str) -> Vec<FuncDecl> {
        let ps = self.protocol_closure(any.existential_protos().unwrap_or_default());
        let required = ps.iter().filter_map(|p| self.protocols.get(p)).flat_map(|d| d.funcs.iter());
        let added = ps.iter().filter_map(|p| self.proto_ext_members.get(p)).flatten();
        let mut all: Vec<FuncDecl> = required.chain(added).filter(|f| is_named(&f.name, name)).cloned().collect();
        all.extend(ps.iter().flat_map(|p| self.class_type_members(p, name)));
        let bounds = self.written_bounds(any);
        if !bounds.is_empty() {
            for f in &mut all {
                for t in f.params.iter_mut().map(|p| &mut p.ty).chain(&mut f.ret) {
                    *t = standins::replaced(t, &bounds);
                }
            }
        }
        all
    }

    /// The property `name` that the protocols of `any` require.
    fn required_property(&self, any: Type, name: &str, of_type: bool) -> Option<PropReq> {
        let ps = self.protocol_closure(any.existential_protos()?);
        let all = ps.iter().filter_map(|p| self.protocols.get(p)).flat_map(|d| d.props.iter());
        let mut all = all.filter(|p| p.name == name && p.is_static == of_type);
        let Some(first) = all.next() else {
            let of_class = |p: &String| self.class_type_property(p, name, Span::default());
            return ps.iter().filter(|_| of_type).find_map(of_class);
        };
        let mut p = all.find(|p| p.settable).unwrap_or(first).clone();
        p.ty = standins::replaced(&p.ty, &self.written_bounds(any));
        Some(p)
    }

    /// `bounds`, as they are written.
    fn written_bounds(&self, any: Type) -> Vec<(String, TypeRef)> {
        let bounds = self.bounds(any).into_iter();
        bounds.map(|(n, t)| (n, self.written(t, Span::default()))).collect()
    }

    /// The error for a member that needs to know what an `any P` holds.
    fn unusable(&self, any: Type, name: &str, span: Span) -> Diagnostic {
        Diagnostic::error(
            span,
            format!(
                "member '{name}' cannot be used on value of type '{any}'; consider using a generic constraint instead"
            ),
        )
    }

    /// `p.name(...)`, `p[...]` (`name` is `subscript`) or `p.name` for what
    /// has no entry of its own in the witness table: the function to call
    /// with `p` and the arguments. `None` if there is no such member.
    pub(super) fn opened_member(
        &mut self,
        any: Type,
        name: &str,
        labels: Option<&[Option<String>]>,
        call: (&[Arg], Option<Type>),
        span: Span,
    ) -> Result<Option<FuncSig>> {
        let objects = self.holds_objects(any);
        // The members of the types that an `any P.Type` holds are static.
        let held = any;
        let of = self.any_of_metatype(any);
        let (any, of_type) = (of.unwrap_or(any), of.is_some());
        if name == WEAKLY {
            let doing = Doing {
                params: vec![(any, false)],
                me: 0,
                ret: Type::func(vec![], Type::optional(any)),
                throws: None,
                is_async: false,
                body: "{ [weak __c] in __c }".into(),
                callee: String::new(),
                owner: None,
            };
            return self.opened(WEAKLY.into(), doing, span).map(Some);
        }
        let getter = if of_type { FuncKind::StaticGetter } else { FuncKind::Getter };
        let Some(labels) = labels else {
            let ty = match self.required_property(any, name, of_type) {
                Some(p) => p.ty,
                None if name == "hashValue" && !of_type && self.any_has(any, "Hashable") => {
                    TypeRef { kind: TypeRefKind::Name("Int".into()), span }
                }
                None => match self.protocol_members(any, name).into_iter().find(|f| f.kind == getter) {
                    Some(f) if f.requires.is_empty() => f.ret.unwrap(),
                    _ => return Ok(None),
                },
            };
            let Some(ret) = self.covariant(&ty, any) else { return Err(self.unusable(any, name, span)) };
            let doing = Doing {
                params: vec![(held, false)],
                me: 0,
                ret,
                throws: None,
                is_async: false,
                body: "__c.__callee".into(),
                callee: name.to_string(),
                owner: None,
            };
            return self.opened(format!("get {name}"), doing, span).map(Some);
        };
        let subscript = name == "subscript";
        let kind = match name {
            "subscript" => getter,
            "init" if of_type => FuncKind::Init,
            _ if of_type => FuncKind::Static,
            _ => FuncKind::Normal,
        };
        let mut all = self.protocol_members(any, name);
        all.retain(|f| f.kind == kind && f.requires.is_empty() && param_labels(f) == labels);
        let f = match all.len() {
            // `init?`
            0 if kind == FuncKind::Init => {
                return self.opened_member(held, crate::parser::FAILABLE, Some(labels), call, span);
            }
            0 => return Ok(None),
            1 => all.remove(0),
            _ => self.meant_member(all, any, name, call, span)?,
        };
        // A generic one is another function for each types it is called with.
        let mut instance = None;
        if !f.generics.is_empty() {
            let own = |t: &TypeRef| self.of_self(t, any);
            if f.params.iter().any(|p| own(&p.ty)) || f.ret.as_ref().is_some_and(own) {
                return Err(self.unusable(any, name, span));
            }
            let mut alone = f.clone();
            alone.mutating = false;
            alone.body = standins::trap(f.span);
            let symbol = self.instantiate_in(&alone, None, &HashMap::new(), call.0, call.1, span)?;
            instance = Some(self.all_sigs[&symbol].clone());
        }
        let mut params = vec![(held, f.mutating && !objects && !of_type)];
        for (i, p) in f.params.iter().enumerate() {
            if self.of_self(&p.ty, any) || p.variadic {
                return Err(self.unusable(any, name, span));
            }
            let t = match &instance {
                Some(s) => s.params[i],
                None => self.resolve_value_type(&p.ty)?,
            };
            params.push((t, p.inout));
        }
        let ret = match &f.ret {
            _ if kind == FuncKind::Init => self.class_held(any).unwrap_or(any),
            Some(_) if let Some(s) = &instance => s.ret,
            Some(t) => self.covariant(t, any).ok_or_else(|| self.unusable(any, name, span))?,
            None => Type::Void,
        };
        let throws = match &f.throws {
            Some(Some(t)) if self.of_self(t, any) => Some(self.error_type(span)?),
            Some(Some(t)) => Some(self.resolve_type(t)?),
            Some(None) => Some(self.error_type(span)?),
            None => None,
        };
        let inouts: Vec<bool> = f.params.iter().map(|p| p.inout).collect();
        let args = arguments_text(labels, &inouts, 1);
        let body = if subscript { format!("__c[{args}]") } else { format!("__c.__callee({args})") };
        let types: Vec<String> = params[1..].iter().map(|p| p.0.to_string()).collect();
        let changing = if params[0].1 { " mutating" } else { "" };
        let key = format!("{name}({}){changing}({}) -> {ret}", labels_str(labels), types.join(", "));
        let doing =
            Doing { params, me: 0, ret, throws, is_async: f.is_async, body, callee: name.to_string(), owner: None };
        self.opened(key, doing, span).map(Some)
    }

    /// Which of the members `all` of an `any P`, which have the same labels,
    /// a call means.
    fn meant_member(
        &mut self,
        all: Vec<FuncDecl>,
        any: Type,
        name: &str,
        (args, expected): (&[Arg], Option<Type>),
        span: Span,
    ) -> Result<FuncDecl> {
        let mut sigs: Vec<FuncSig> = Vec::new();
        for (i, f) in all.iter().enumerate().filter(|(_, f)| f.generics.is_empty()) {
            if f.params.iter().any(|p| self.of_self(&p.ty, any)) || f.ret.as_ref().is_some_and(|r| self.of_self(r, any))
            {
                continue;
            }
            let mut sig = self.signature(f, None)?;
            sig.symbol = format!("{i:04}");
            // (An extension may give what is required.)
            if !sigs.iter().any(|s| s.params == sig.params && s.ret == sig.ret) {
                sigs.push(sig);
            }
        }
        let picked = match sigs.len() {
            0 => None,
            1 => Some(self.check_args(&mut args.to_vec(), &sigs[0]).map(|_| sigs.remove(0))),
            _ => Some(self.pick_overload(name, args, sigs, expected, span)),
        };
        if let Some(Ok(s)) = &picked {
            let i: usize = s.symbol.parse().unwrap();
            return Ok(all[i].clone());
        }
        for f in all.iter().filter(|f| !f.generics.is_empty()) {
            let mut alone = f.clone();
            alone.mutating = false;
            alone.body = standins::trap(f.span);
            let made = self.instantiate_in(&alone, None, &HashMap::new(), args, expected, span);
            let Ok(symbol) = made else { continue };
            let sig = self.all_sigs[&symbol].clone();
            if self.check_args(&mut args.to_vec(), &sig).is_ok() {
                return Ok(f.clone());
            }
        }
        match picked {
            Some(Err(d)) => Err(d),
            _ => Ok(all[0].clone()),
        }
    }

    /// Whether an `any P` has a method `name` beyond those in its table.
    pub(super) fn has_opened(&self, any: Type, name: &str, labels: &[Option<String>]) -> bool {
        self.protocol_members(any, name)
            .iter()
            .any(|f| f.kind == FuncKind::Normal && param_labels(f) == labels && (f.mutating || !f.generics.is_empty()))
    }

    /// Whether the property `name` of `any` can be set.
    pub(super) fn sets_opened(&self, any: Type, name: &str) -> bool {
        match self.required_property(any, name, false) {
            Some(p) => p.settable && !self.of_self(&p.ty, any),
            None => self.added_setter(any, name).is_some(),
        }
    }

    /// The setter of the property `name` that an extension of a protocol of
    /// `any` adds.
    fn added_setter(&self, any: Type, name: &str) -> Option<FuncDecl> {
        let mut all = self.protocol_members(any, name).into_iter();
        let set = all.find(|f| f.kind == FuncKind::Setter && f.requires.is_empty());
        set.filter(|f| !f.params.iter().any(|p| self.of_self(&p.ty, any)))
    }

    /// The setter that a protocol of `any` requires for the subscript with
    /// these argument labels.
    fn required_subscript_setter(&self, any: Type, labels: &[Option<String>]) -> Option<FuncDecl> {
        let all = self.protocol_members(any, "subscript").into_iter();
        let mut fits = all.filter(|f| f.kind == FuncKind::Setter && param_labels(f).split_last().unwrap().1 == labels);
        fits.next().filter(|f| !f.params.iter().any(|p| self.of_self(&p.ty, any) || p.variadic))
    }

    /// The `any P` and the arguments of the checked `e`, if it is a use of
    /// a subscript of one that can be set.
    pub(super) fn opened_subscript(&self, e: &Expr) -> Option<(Expr, Vec<Arg>)> {
        let ExprKind::Call { args, target: CallTarget::Func(symbol), .. } = &e.kind else { return None };
        let labels = self.opened_subscripts.get(symbol)?;
        let any = args[0].value.clone();
        self.required_subscript_setter(any.ty, labels)?;
        let index = args[1..].iter().zip(labels).map(|(a, l)| Arg { label: l.clone(), value: a.value.clone() });
        Some((any, index.collect()))
    }

    /// The function that sets the subscript of `any` called with the checked
    /// `args`, which is a `t`.
    pub(super) fn opened_subscript_setter(&mut self, any: Type, args: &[Arg], t: Type, span: Span) -> Result<FuncSig> {
        let labels: Vec<_> = args.iter().map(|a| a.label.clone()).collect();
        let f = self.required_subscript_setter(any, &labels).expect("a setter");
        let mut params = vec![(any, f.mutating && !self.holds_objects(any))];
        let mut index = Vec::new();
        for (i, (p, label)) in f.params.iter().zip(&labels).enumerate() {
            params.push((self.resolve_value_type(&p.ty)?, false));
            let label = label.as_ref().map_or(String::new(), |l| format!("{l}: "));
            index.push(format!("{label}__a{}", i + 1));
        }
        params.push((t, false));
        let key = format!("set [{}] {:?}", index.join(", "), params);
        let doing = Doing {
            body: format!("__c[{}] = __a{}", index.join(", "), params.len() - 1),
            params,
            me: 0,
            ret: Type::Void,
            throws: None,
            is_async: false,
            callee: String::new(),
            owner: None,
        };
        self.opened(key, doing, span)
    }

    /// The function that sets the property `name` of `any`, which is a `t`.
    pub(super) fn opened_setter(&mut self, any: Type, name: &str, t: Type, span: Span) -> Result<FuncSig> {
        let elsewhere = match self.required_property(any, name, false) {
            Some(p) => p.sets_elsewhere,
            None => self.added_setter(any, name).is_some_and(|f| !f.mutating),
        };
        let doing = Doing {
            params: vec![(any, !elsewhere && !self.holds_objects(any)), (t, false)],
            me: 0,
            ret: Type::Void,
            throws: None,
            is_async: false,
            body: "__c.__callee = __a1".into(),
            callee: name.to_string(),
            owner: None,
        };
        self.opened(format!("set {name}"), doing, span)
    }

    /// The call of `sig`, a function that `opened` made, with `any` and
    /// `args`, all checked.
    pub(super) fn opened_call(&self, sig: &FuncSig, any: Expr, mut args: Vec<Arg>, span: Span) -> Result<Expr> {
        let value = match sig.inouts[0] {
            true => {
                self.check_assignable(&any, "use mutating member on immutable")?;
                let (t, at) = (any.ty, any.span);
                let mut value = Expr::new(ExprKind::InOut(Box::new(any)), at);
                value.ty = t;
                value
            }
            false => any,
        };
        args.insert(0, Arg { label: None, value });
        args.iter_mut().for_each(|a| a.label = None);
        let callee = Callee::Name(sig.name.clone(), span);
        let mut call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Func(sig.symbol.clone()) }, span);
        call.ty = sig.ret;
        Ok(call)
    }

    /// `opened_call` with the arguments `args` of the member `name`, which
    /// are not checked yet.
    pub(super) fn opened_with(
        &mut self,
        sig: &FuncSig,
        any: Expr,
        name: &str,
        labels: &[Option<String>],
        mut args: Vec<Arg>,
        span: Span,
    ) -> Result<Expr> {
        let mut rest = sig.clone();
        rest.params.remove(0);
        rest.inouts.remove(0);
        rest.escaping.remove(0);
        rest.passing.remove(0);
        rest.defaults.remove(0);
        rest.owned.remove(0);
        rest.labels = labels.to_vec();
        rest.name = name.to_string();
        self.check_args(&mut args, &rest)?;
        self.opened_call(sig, any, args, span)
    }

    /// `p[i]`, of which the base is checked.
    pub(super) fn existential_subscript(&mut self, e: &mut Expr, any: Type) -> Result<Type> {
        let span = e.span;
        let ExprKind::Subscript(base, index) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
        let args: Vec<Arg> = match index.kind {
            ExprKind::Tuple(elems) => elems.into_iter().map(|(label, value)| Arg { label, value }).collect(),
            _ => vec![Arg { label: None, value: *index }],
        };
        let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
        let Some(sig) = self.opened_member(any, "subscript", Some(&labels), (&args, None), span)? else {
            return Err(Diagnostic::error(span, format!("value of type '{any}' has no subscripts")));
        };
        *e = self.opened_with(&sig, *base, "subscript", &labels, args, span)?;
        self.opened_subscripts.insert(sig.symbol, labels);
        Ok(e.ty)
    }

    /// The instance of the generic function `decl` that takes, as its type
    /// parameter `open`, what the `any P` holds to which `bound` binds that:
    /// the symbol of a function that takes the `any P`. `None` if Swift
    /// would not open it either, or this can't yet.
    pub(super) fn opened_generic(
        &mut self,
        decl: &FuncDecl,
        owner: Option<(StructId, bool)>,
        outer: &HashMap<String, Type>,
        bound: &HashMap<String, Type>,
        open: &str,
        span: Span,
    ) -> Result<Option<String>> {
        let any = bound[open];
        let of_type = decl.params.iter().any(|p| metatypes::metatype_param(&p.ty).is_some_and(|n| n == open));
        let is_open = |t: &TypeRef| matches!(&t.kind, TypeRefKind::Name(n) if n == open);
        let takes = |t: &TypeRef| match metatypes::metatype_param(t) {
            Some(n) if of_type => n == open,
            _ => is_open(t),
        };
        let holds = |t: &TypeRef| standins::mentions(t, open);
        let named: Vec<usize> =
            (0..decl.params.len()).filter(|i| takes(&decl.params[*i].ty) || holds(&decl.params[*i].ty)).collect();
        let [at] = named[..] else { return Ok(None) };
        if !takes(&decl.params[at].ty)
            || decl.params.iter().any(|p| p.variadic || p.autoclosure)
            || (decl.kind == FuncKind::Init && !self.opens_init)
            || !matches!(decl.kind, FuncKind::Normal | FuncKind::Static | FuncKind::Init)
        {
            return Ok(None);
        }
        let mut names = outer.clone();
        names.extend(bound.iter().map(|(k, v)| (k.clone(), *v)));
        if let Some((id, _)) = owner {
            // (An instance of a subclass may be asked for.)
            let of_self = decl.ret.as_ref().is_some_and(|t| standins::mentions(t, "Self"));
            if of_self && self.struct_info(id).is_class && decl.name != FAILABLE {
                return Ok(None);
            }
            names.insert("Self".into(), self.struct_info(id).self_type(id));
        }
        // (`[S.Element]` of an `any Collection<Int>` is an `[Int]`.)
        let known: Vec<(String, TypeRef)> =
            self.written_bounds(any).into_iter().map(|(a, t)| (format!("{open}.{a}"), t)).collect();
        let result = decl.ret.as_ref().map(|t| standins::replaced(t, &known));
        let ret = match &result {
            None if decl.kind == FuncKind::Init => {
                let id = owner.expect("an initializer has a type").0;
                self.struct_info(id).self_type(id)
            }
            None => Type::Void,
            Some(t) => match &t.kind {
                TypeRefKind::Name(n) if n == open => any,
                TypeRefKind::Optional(t, _) if is_open(t) => Type::optional(any),
                TypeRefKind::Member(t, m) if is_open(t) => match self.assoc_bound(m, any) {
                    Some(t) => t,
                    None => return Ok(None),
                },
                _ if holds(t) => return Ok(None),
                _ => self.within_names(&names, |c| c.resolve_type(t))?,
            },
        };
        let throws = match &decl.throws {
            None => None,
            Some(None) => Some(self.error_type(span)?),
            Some(Some(t)) => Some(self.within_names(&names, |c| c.resolve_type(t))?),
        };
        let mut params = Vec::new();
        let method = owner.is_some() && decl.kind == FuncKind::Normal;
        if let Some((id, _)) = owner.filter(|_| method) {
            params.push((self.struct_info(id).self_type(id), decl.mutating && !self.struct_info(id).is_class));
        }
        let first = params.len();
        for (i, p) in decl.params.iter().enumerate() {
            let t = match of_type && i == at {
                true => self.any_metatype(any, span)?,
                false => self.within_names(&names, |c| c.resolve_value_type(&p.ty))?,
            };
            params.push((t, p.inout));
        }
        let args = decl.params.iter().enumerate().map(|(i, p)| {
            let label = p.label.as_ref().map(|l| format!("{l}: ")).unwrap_or_default();
            let value = if i == at { "__c".to_string() } else { format!("__a{}", first + i) };
            format!("{label}{}{value}", if p.inout { "&" } else { "" })
        });
        let args = args.collect::<Vec<_>>().join(", ");
        let called = match owner {
            _ if decl.kind == FuncKind::Init => "__S",
            Some(_) if method => "__a0.__callee",
            Some(_) => "__S.__callee",
            None => "__callee",
        };
        let mut types: Vec<String> = bound.iter().map(|(k, t)| format!("{k}: {t}")).collect();
        types.sort();
        let of = owner.map(|(id, _)| self.struct_info(id).name.clone()).unwrap_or_default();
        let labels = param_labels(decl);
        let key = format!("{of} {:?} {}({}) {}", decl.kind, decl.name, labels_str(&labels), types.join(", "));
        let doing = Doing {
            params,
            me: first + at,
            ret,
            throws,
            is_async: decl.is_async,
            body: format!("{called}({args})"),
            callee: decl.name.clone(),
            owner: owner.map(|o| (o, method)),
        };
        let mut sig = self.opened(key, doing, span)?;
        (sig.labels, sig.name) = (labels, decl.name.clone());
        let symbol = sig.symbol.clone();
        self.all_sigs.insert(symbol.clone(), sig);
        Ok(Some(symbol))
    }

    /// `p as? any Q` (or `is`, `as!`), of which the value is checked.
    pub(super) fn cast_between(&mut self, e: &mut Expr, any: Type, want: Type, kind: CastKind) -> Result<Type> {
        let span = e.span;
        let ExprKind::Cast { value, .. } = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
        let some = Type::optional(want);
        let doing = Doing {
            params: vec![(any, false)],
            me: 0,
            ret: some,
            throws: None,
            is_async: false,
            body: format!("{AS_ANY}(__c)"),
            callee: String::new(),
            owner: None,
        };
        let sig = self.opened(format!("as {want}"), doing, span)?;
        let found = checked(self.opened_call(&sig, *value, vec![], span)?, some);
        let kind = match kind {
            CastKind::Is => ExprKind::Binary(BinOp::Ne, Box::new(found), Box::new(Expr::new(ExprKind::Nil, span))),
            CastKind::AsOptional => found.kind,
            _ => ExprKind::ForceUnwrap(Box::new(found)),
        };
        *e = Expr::new(kind, span);
        let r = self.expr(e, None);
        strip_checked(e);
        r
    }

    /// `__asAny(c)` in what `cast_between` makes: the value `c`, whose type
    /// is known, as the `any Q` or `nil` that is the result.
    pub(super) fn as_any(&mut self, e: &mut Expr, value: Expr) -> Result<Type> {
        let (some, span) = (self.param("__R").expect("a result"), e.span);
        let any = some.optional_inner().expect("an optional result");
        let mut value = value;
        let t = self.expr(&mut value, None)?;
        *e = Expr::new(ExprKind::Nil, span);
        if let Some(made) = self.json_number_cast(&value, t, any, span) {
            *e = made;
            let r = self.expr(e, Some(some));
            strip_checked(e);
            return r;
        }
        if t == any || self.upcastable(t, any) || self.erasable(t, any) {
            *e = value;
            self.convert(e, some)?;
            return Ok(some);
        }
        if let (Type::Class(id), Type::Class(to)) = (t, any) {
            if self.is_subclass(to, id) {
                let ty = TypeRef { kind: TypeRefKind::Name("__T".into()), span };
                let value = Box::new(checked(value, t));
                *e = Expr::new(ExprKind::Cast { value, kind: CastKind::AsOptional, ty, target: any }, span);
                return self.expr(e, Some(some));
            }
        } else if let Type::Class(id) = t {
            // The subclasses that conform, but for those of another one.
            let count = self.structs.len() as u32;
            let conforming = |s: &StructId| self.is_subclass(*s, id) && self.erasable(self.nominal_type(*s), any);
            let all: Vec<StructId> = (0..count).map(StructId).filter(conforming).collect();
            let first = |s: &&StructId| !all.iter().any(|o| o != *s && self.is_subclass(**s, *o));
            let firsts: Vec<Type> = all.iter().filter(first).map(|s| self.nominal_type(*s)).collect();
            if !firsts.is_empty() {
                let cast = |value: Expr, kind: CastKind, ty: TypeRef| {
                    let value = Box::new(value);
                    Expr::new(ExprKind::Cast { value, kind, ty, target: Type::Unknown }, span)
                };
                let result = TypeRef { kind: TypeRefKind::Name("__R".into()), span };
                *e = cast(Expr::new(ExprKind::Nil, span), CastKind::As, result.clone());
                for s in firsts {
                    let value = || checked(value.clone(), t);
                    let is = cast(value(), CastKind::Is, self.written(s, span));
                    let held = cast(value(), CastKind::AsForced, self.written(s, span));
                    let held = cast(Expr::new(ExprKind::Paren(Box::new(held)), span), CastKind::As, result.clone());
                    let rest = Box::new(e.clone());
                    *e = Expr::new(ExprKind::Ternary(Box::new(is), Box::new(held), rest), span);
                }
                let r = self.expr(e, Some(some));
                strip_checked(e);
                return r;
            }
        }
        // What an optional holds.
        if t.optional_inner().is_some() {
            let value = Expr::new(ExprKind::BindOptional(Box::new(checked(value, t))), span);
            let args = vec![Arg { label: None, value }];
            let callee = Callee::Name(AS_ANY.into(), span);
            let call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
            *e = Expr::new(ExprKind::OptionalEval(Box::new(call)), span);
            return self.expr(e, Some(some));
        }
        // (Which is itself an `Any` in an `Any?`.)
        if matches!(t, Type::Existential(_)) {
            let ty = self.written(any, span);
            let value = Box::new(Expr::new(ExprKind::Paren(Box::new(checked(value, t))), span));
            *e = Expr::new(ExprKind::Cast { value, kind: CastKind::AsOptional, ty, target: any }, span);
            return self.expr(e, Some(some));
        }
        if same_shape(t, any) {
            // Another tuple with these elements, or a function that may throw.
            let mut same = checked(value.clone(), t);
            if let (Some(have), Some(want)) = (t.tuple_elems(), any.tuple_elems())
                && have.iter().zip(&want).all(|((_, a), (_, b))| a == b)
            {
                let elem = |(k, (label, _)): (usize, &(Option<String>, Type))| {
                    let part = ExprKind::TupleField(Box::new(checked(value.clone(), t)), k);
                    (label.clone(), Expr::new(part, span))
                };
                same = Expr::new(ExprKind::Tuple(want.iter().enumerate().map(elem).collect()), span);
            }
            if self.expr(&mut same, Some(any)).is_ok() && self.convert(&mut same, any).is_ok() {
                *e = same;
                self.convert(e, some)?;
                return Ok(some);
            }
        }
        if let Some(all) = self.cast_elements(&value, t, any) {
            *e = all;
            self.expr(e, Some(some))?;
            return self.convert(e, some).map(|()| some);
        }
        let alike = t.array_elem().is_some() == any.array_elem().is_some();
        if t.is_collection() && any.is_collection() && alike || same_shape(t, any) {
            let message = format!("casting to '{any}' is not supported yet when the value may be of type '{t}'");
            return Err(Diagnostic::error(span, message));
        }
        e.ty = some;
        Ok(some)
    }

    /// The elements of the array or dictionary `value`, a `t`, as those of a
    /// `want`; `nil` if one of them isn't.
    fn cast_elements(&mut self, value: &Expr, t: Type, want: Type) -> Option<Expr> {
        let span = value.span;
        let (name, parts) = match (t.array_elem(), want.array_elem(), t.dict_types(), want.dict_types()) {
            (Some(x), Some(y), ..) => ("__tsCastAll", vec![(x, y)]),
            (_, _, Some((k, v)), Some((l, w))) => ("__tsCastEntries", vec![(k, l), (v, w)]),
            _ => return None,
        };
        let mut args = vec![Arg { label: None, value: checked(value.clone(), t) }];
        for (x, y) in parts {
            let cast = |cx: &Self, value: Expr, kind: CastKind, to: Type| {
                let (value, ty) = (Box::new(value), cx.written(to, span));
                Expr::new(ExprKind::Cast { value, kind, ty, target: Type::Unknown }, span)
            };
            let one = Expr::new(ExprKind::Name("$0".into()), span);
            let value = if x == y || self.upcastable(x, y) || self.erasable(x, y) {
                cast(self, one, CastKind::As, y)
            } else {
                let any = cast(self, one, CastKind::As, Type::existential(Vec::new()));
                let any = Expr::new(ExprKind::Paren(Box::new(any)), span);
                cast(self, any, CastKind::AsOptional, y)
            };
            let mut closure = Closure::of(value);
            closure.used_params = 1;
            args.push(Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(closure)), span) });
        }
        let callee = Callee::Name(name.into(), span);
        Some(Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span))
    }

    /// `x.d`, checked, for a `weak var d: (any P)?`: calls the function of
    /// type `t` that it holds.
    pub(super) fn read_weak(&mut self, e: &mut Expr, t: Type) -> Result<Type> {
        let span = e.span;
        let held = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let some = Expr::new(ExprKind::BindOptional(Box::new(checked(held, t))), span);
        let callee = Callee::Value(Box::new(some));
        let call = ExprKind::Call { callee, args: vec![], target: CallTarget::Unresolved };
        *e = Expr::new(ExprKind::OptionalEval(Box::new(Expr::new(call, span))), span);
        let r = self.expr(e, None);
        strip_checked(e);
        r
    }

    /// Makes `value`, assigned to a `weak var d: (any P)?` if `target` is
    /// one, the function that it holds.
    pub(super) fn weak_value(&mut self, target: &Expr, value: &mut Expr) -> Result<()> {
        let ExprKind::Member(base, name, _) = &target.kind else { return Ok(()) };
        let (Type::Struct(id) | Type::Class(id)) = base.ty else { return Ok(()) };
        let Some(any) = self.struct_info(id).field(name).and_then(|f| f.1.weak_any) else { return Ok(()) };
        self.expr(value, Some(any))?;
        self.convert(value, any)?;
        if matches!(value.kind, ExprKind::Nil) {
            return Ok(());
        }
        let span = value.span;
        let given = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
        let some = Expr::new(ExprKind::BindOptional(Box::new(checked(given, any))), span);
        let member = Expr::new(ExprKind::Member(Box::new(some), WEAKLY.into(), span), span);
        *value = Expr::new(ExprKind::OptionalEval(Box::new(member)), span);
        Ok(())
    }
}

/// `e`, which is checked and a `t`, as part of what is not.
pub(super) fn checked(mut e: Expr, t: Type) -> Expr {
    let span = e.span;
    e.ty = t;
    let mut c = Expr::new(ExprKind::Checked(Box::new(e)), span);
    c.ty = t;
    c
}
