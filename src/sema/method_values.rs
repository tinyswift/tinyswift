//! Methods and initializers used as values: `P.init`, `p.add`, `P.add` and
//! `P.make` stand for closures that call them, as do built-in and generic
//! functions where a function type is expected. As
//! selfhost/methodvalues.swift.

use super::*;

/// What a function value calls.
enum Called {
    /// `Type(...)`, `Type.name(...)` or `name(...)`.
    Plain(Callee),
    /// The method of a value, worked out when the closure is made.
    Bound(Expr),
    /// The method of the first argument: `P.add(p)(1)`.
    Unbound(Type, String),
}

/// What the value needs to know of the function.
struct Meant {
    labels: Vec<Option<String>>,
    params: Vec<Type>,
    throws: bool,
    is_async: bool,
}

impl From<FuncSig> for Meant {
    fn from(s: FuncSig) -> Meant {
        let (throws, is_async) = (s.throws.is_some(), s.is_async);
        Meant { params: s.param_types(), labels: s.labels, throws, is_async }
    }
}

impl Checker {
    /// Whether `e`, which has been refused as something else, is worth a
    /// second look.
    pub(super) fn may_be_method(&self, e: &Expr, expected: Option<Type>) -> bool {
        if stdlib::is_library(e.span) {
            return false;
        }
        let wanted = expected.is_some_and(|t| t.without_optionals().func_parts().is_some());
        match &e.kind {
            ExprKind::Member(_, name, _) | ExprKind::Name(name) if name.ends_with(')') => true,
            ExprKind::Member(_, name, _) => name == "init" || wanted || self.member_names.contains(name),
            ExprKind::Name(name) => {
                self.lookup(name).is_none()
                    && (wanted
                        || (self.self_ctx.is_some() || self.static_ctx.is_some()) && self.member_names.contains(name))
            }
            _ => false,
        }
    }

    /// `zip(a, b).map(add)`: the closure that gives the parts of one tuple to
    /// a function with several parameters.
    pub(super) fn spread_function(&mut self, e: &Expr, expected: Option<Type>) -> Option<Expr> {
        let want = expected?.without_optionals().func_parts()?;
        let ExprKind::Name(name) = &e.kind else { return None };
        let count = elements(&want.0).filter(|n| *n > 1)?;
        let mut found: Vec<FuncSig> = Vec::new();
        if self.lookup(name).is_none() {
            found.extend(self.funcs_named(name).filter(|s| s.params.len() == count && s.passes_as_written()).cloned());
            if found.len() > 1 {
                found.retain(|s| fits(&s.param_types(), &want.0));
            }
        }
        let meant = match found.pop() {
            Some(sig) => sig.into(),
            None => {
                let t = self.expr_recorded(&mut e.clone(), None).ok()?;
                let params = t.func_parts()?.0;
                if params.len() != count {
                    return None;
                }
                Meant { labels: vec![None; count], params, throws: t.func_throws(), is_async: t.func_is_async() }
            }
        };
        self.calling(Called::Plain(Callee::Name(name.clone(), e.span)), Some(meant), &Some(want), e.span)
    }

    /// The closure that the method or function named by `e` stands for.
    pub(super) fn method_value(&mut self, e: &Expr, expected: Option<Type>) -> Result<Option<Expr>> {
        let want = expected.and_then(|t| t.without_optionals().func_parts());
        let span = e.span;
        match &e.kind {
            ExprKind::Member(base, written, at) => {
                let (name, labels) = parts(written);
                // `Box.init` of a `Box<T>`: the arguments say what `T` is.
                if name == "init"
                    && let ExprKind::Name(n) = &base.kind
                    && let Some(meant) = self.generic_initializer(n, &labels, &want)
                {
                    let callee = Callee::Name(n.clone(), base.span);
                    return Ok(self.calling(Called::Plain(callee), Some(meant), &want, span));
                }
                if self.may_name_type(base) {
                    let Some(t) = self.named_type(base) else { return Ok(None) };
                    let Ok(t) = self.resolve_value_type(&t) else { return Ok(None) };
                    if name == "init" {
                        let sig = self.initializer(t, &labels, &want, *at)?.or_else(|| as_written(labels, &want));
                        // (What is made with labels goes by the name.)
                        let simple = t.is_numeric() || matches!(t, Type::String | Type::Character | Type::Bool);
                        let callee = if simple {
                            Callee::Name(t.to_string(), base.span)
                        } else {
                            Callee::Type(self.written(t, base.span))
                        };
                        return Ok(self.calling(Called::Plain(callee), sig, &want, span));
                    }
                    let make = |kind| Callee::Method(Box::new(kind), name.clone(), *at);
                    if let Some(sig) = self.choose(t, FuncKind::Static, &name, &labels, &want, *at)? {
                        return Ok(self.calling(Called::Plain(make((**base).clone())), Some(sig), &want, span));
                    }
                    if let Some(meant) = self.case_meant(t, &name, &labels) {
                        return Ok(self.calling(Called::Plain(make((**base).clone())), Some(meant), &want, span));
                    }
                    // `P.add`: a function of the `P` that gives one of the rest.
                    let want = want.and_then(|(_, r)| r.func_parts());
                    let Some(sig) = self.choose(t, FuncKind::Normal, &name, &labels, &want, *at)? else {
                        return Ok(None);
                    };
                    return Ok(self.calling(Called::Unbound(t, name.clone()), Some(sig), &want, span));
                }
                let Ok(t) = self.expr(&mut (**base).clone(), None) else { return Ok(None) };
                let sig = self.choose(t, FuncKind::Normal, &name, &labels, &want, *at)?;
                if sig.is_none() && (matches!(t, Type::Struct(_) | Type::Class(_) | Type::Enum(_)) || want.is_none()) {
                    return Ok(None);
                }
                let sig = sig.or_else(|| as_written(labels, &want));
                let mut bound = Expr::new(ExprKind::Member(base.clone(), name.clone(), *at), span);
                bound.ty = t;
                Ok(self.calling(Called::Bound(bound), sig, &want, span))
            }
            ExprKind::Name(written) => {
                let (name, labels) = parts(written);
                // The methods of `self` first.
                let here = self.self_ctx.map(|c| (c.0, FuncKind::Normal));
                let here = here.or(self.static_ctx.map(|id| (id, FuncKind::Static)));
                if let Some((id, kind)) = here {
                    let t = self.self_type_of(id);
                    if let Some(sig) = self.choose(t, kind, &name, &labels, &want, span)? {
                        let base = match kind {
                            FuncKind::Static => Expr::new(ExprKind::Name("Self".into()), span),
                            _ => Expr::new(ExprKind::SelfRef, span),
                        };
                        let called = match kind {
                            FuncKind::Static => Called::Plain(Callee::Method(Box::new(base), name.clone(), span)),
                            _ => {
                                let mut e = Expr::new(ExprKind::Member(Box::new(base), name.clone(), span), span);
                                e.ty = t;
                                Called::Bound(e)
                            }
                        };
                        return Ok(self.calling(called, Some(sig), &want, span));
                    }
                }
                if let Some(labels) = &labels {
                    let mut all: Vec<FuncSig> =
                        self.funcs_named(&name).filter(|s| s.labels == *labels).cloned().collect();
                    if all.len() == 1 && all[0].passes_as_written() {
                        let callee = Callee::Name(name, span);
                        return Ok(self.calling(Called::Plain(callee), all.pop().map(Meant::from), &want, span));
                    }
                }
                let Some((ps, _)) = &want else { return Ok(None) };
                // `zip(a, b).map(max)`: one tuple for all parameters.
                let parts = if let [t] = ps.as_slice() { t.tuple_elems() } else { None };
                let parts: Vec<Type> = parts.into_iter().flatten().map(|e| e.1).collect();
                let count = |f: &FuncDecl| f.params.len() == ps.len() || f.params.len() == parts.len();
                let named = |f: &&FuncDecl| count(f) && labels.as_ref().is_none_or(|l| param_labels(f) == *l);
                let generic = self.generic_funcs.get(&name).into_iter().flatten().find(|f| named(f)).map(param_labels);
                if generic.is_none() && !is_builtin(&name) {
                    return Ok(None);
                }
                let two = matches!(name.as_str(), "max" | "min") && parts.len() == 2;
                let labels = generic.or(two.then(|| vec![None; 2]));
                let meant = labels.map(|labels| {
                    let params = if labels.len() == ps.len() { ps.clone() } else { parts };
                    Meant { labels, params, throws: false, is_async: false }
                });
                Ok(self.calling(Called::Plain(Callee::Name(name, span)), meant, &want, span))
            }
            _ => Ok(None),
        }
    }

    /// Whether `e` names a generic function, or one that the checker knows.
    pub(super) fn is_generic_function(&self, e: &Expr) -> bool {
        let ExprKind::Name(written) = &e.kind else { return false };
        let (name, _) = parts(written);
        self.lookup(&name).is_none()
            && self.funcs_named(&name).next().is_none()
            && (is_builtin(&name) || self.generics_named(&name).next().is_some())
    }

    fn self_type_of(&self, id: StructId) -> Type {
        self.struct_info(id).builtin.unwrap_or_else(|| self.nominal_type(id))
    }

    /// The case `name` of the enum `t`, which makes a value of its payload.
    fn case_meant(&self, t: Type, name: &str, labels: &Option<Vec<Option<String>>>) -> Option<Meant> {
        let Type::Enum(id) = t else { return None };
        let case = self.struct_info(id).cases.iter().find(|c| c.name == name && !c.payload.is_empty())?;
        let (own, params): (Vec<_>, _) = case.payload.iter().cloned().unzip();
        let meant = Meant { labels: own, params, throws: false, is_async: false };
        labels.as_ref().is_none_or(|l| *l == meant.labels).then_some(meant)
    }

    /// The method `name` of `t` that is meant.
    fn choose(
        &self,
        t: Type,
        kind: FuncKind,
        name: &str,
        labels: &Option<Vec<Option<String>>>,
        want: &Option<(Vec<Type>, Type)>,
        at: Span,
    ) -> Result<Option<Meant>> {
        let mut found: Vec<FuncSig> = Vec::new();
        let mut owner = self.member_owner(t);
        while let Some(id) = owner {
            let own = self.methods.iter().filter(|(k, s)| k.0 == id && s.kind == kind && is_named(&s.name, name));
            for (key, sig) in own {
                for s in self.method_overloads.get(key).map_or(std::slice::from_ref(sig), |all| all) {
                    // (Overridden ones of a superclass come later.)
                    if !found.iter().any(|f| f.labels == s.labels && f.params == s.params) {
                        found.push(s.clone());
                    }
                }
            }
            owner = self.struct_info(id).superclass.filter(|_| kind != FuncKind::Init);
        }
        if let Some(labels) = labels {
            found.retain(|s| s.labels == *labels);
        }
        if let Some((ps, r)) = want {
            if found.len() > 1 {
                found.retain(|s| fits(&s.param_types(), ps));
            }
            if found.len() > 1 && !has_unknown(*r) {
                found.retain(|s| s.ret == *r);
            }
        }
        if found.len() > 1 {
            return Err(Diagnostic::error(at, format!("ambiguous use of '{name}'")));
        }
        let Some(sig) = found.pop() else { return self.generic_method_meant(t, kind, name, labels, want, at) };
        if kind == FuncKind::Normal
            && sig.owner.is_some_and(|o| o.1)
            && !self.struct_info(sig.owner.unwrap().0).is_class
        {
            return Err(Diagnostic::error(at, "cannot reference 'mutating' method as function value"));
        }
        if !sig.passes_as_written() {
            let message =
                format!("using '{name}' as a value is not supported yet, for its default or variadic arguments");
            return Err(Diagnostic::error(at, message));
        }
        Ok(Some(sig.into()))
    }

    /// The generic method `name` of `t` that is meant for the parameters that
    /// are wanted.
    fn generic_method_meant(
        &self,
        t: Type,
        kind: FuncKind,
        name: &str,
        labels: &Option<Vec<Option<String>>>,
        want: &Option<(Vec<Type>, Type)>,
        at: Span,
    ) -> Result<Option<Meant>> {
        let Some((ps, _)) = want else { return Ok(None) };
        let parts = if let [t] = ps.as_slice() { t.tuple_elems() } else { None };
        let parts: Vec<Type> = parts.into_iter().flatten().map(|e| e.1).collect();
        let mut owner = self.member_owner(t);
        while let Some(id) = owner {
            let info = self.struct_info(id);
            for types in [ps, &parts] {
                let key = member_key(kind, name);
                let own = self.all_generic_methods().filter(|(k, _)| k.0 == id && k.1 == key).map(|(_, m)| &m.0);
                let mut own = own.filter(|f| {
                    f.kind == kind
                        && f.params.len() == types.len()
                        && !f.params.is_empty()
                        && labels.as_ref().is_none_or(|l| param_labels(f) == *l)
                });
                let Some(f) = own.next() else { continue };
                if own.next().is_some() {
                    return Err(Diagnostic::error(at, format!("ambiguous use of '{name}'")));
                }
                if f.mutating && !info.is_class {
                    return Err(Diagnostic::error(at, "cannot reference 'mutating' method as function value"));
                }
                let (throws, is_async) = (f.throws.is_some(), f.is_async);
                return Ok(Some(Meant { labels: param_labels(f), params: types.clone(), throws, is_async }));
            }
            owner = info.superclass;
        }
        Ok(None)
    }

    /// The initializer of `t` that `T.init` means, if its parameters are
    /// known: a built-in type's are not.
    fn initializer(
        &self,
        t: Type,
        labels: &Option<Vec<Option<String>>>,
        want: &Option<(Vec<Type>, Type)>,
        at: Span,
    ) -> Result<Option<Meant>> {
        let Some(id) = self.member_owner(t).filter(|id| self.struct_info(*id).builtin.is_none()) else {
            return Ok(None);
        };
        let info = self.struct_info(id);
        let base = info.type_args.as_ref().map_or(&info.name, |a| &a.0);
        let fields: Vec<_> = info.fields.iter().map(|f| f.ty).collect();
        let memberwise = !info.is_class
            && !info.is_enum
            && !self.own_init.contains(base)
            && want.as_ref().is_none_or(|(ps, _)| fits(&fields, ps))
            && labels.as_ref().is_none_or(|l| l.iter().flatten().eq(info.fields.iter().map(|f| &f.name)));
        if memberwise {
            let labels = info.fields.iter().map(|f| Some(f.name.clone())).collect();
            return Ok(Some(Meant { labels, params: fields, throws: false, is_async: false }));
        }
        let mut chosen = self.choose(t, FuncKind::Init, "init", labels, want, at)?;
        // (An `init?` itself throws where it returns `nil`.)
        if let Some(m) = &mut chosen
            && let Some(f) = self.failable(id).find(|f| f.labels == m.labels)
        {
            m.throws = f.throws.is_some();
        }
        Ok(chosen)
    }

    /// The initializer that `n.init` means for the parameters that are
    /// wanted, if `n` is a generic type.
    fn generic_initializer(
        &self,
        n: &str,
        labels: &Option<Vec<Option<String>>>,
        want: &Option<(Vec<Type>, Type)>,
    ) -> Option<Meant> {
        let ps = &want.as_ref()?.0;
        let parts = if let [t] = ps.as_slice() { t.tuple_elems() } else { None };
        let parts: Vec<Type> = parts.into_iter().flatten().map(|e| e.1).collect();
        let meant = |labels: Vec<Option<String>>, params: &[Type]| {
            Some(Meant { labels, params: params.to_vec(), throws: false, is_async: false })
        };
        let Some(item) = self.generic_types.get(n) else {
            let library = matches!(n, "Array" | "Set") && ps.len() == 1 && labels.is_none();
            return if library { meant(vec![None], ps) } else { None };
        };
        let (methods, fields) = match item {
            Item::Struct(s) if s.is_class => (&s.methods, None),
            Item::Struct(s) => (&s.methods, Some(&s.fields)),
            Item::Enum(e) => (&e.methods, None),
            _ => return None,
        };
        let mut all: Vec<Vec<Option<String>>> =
            methods.iter().filter(|m| m.kind == FuncKind::Init).map(param_labels).collect();
        if let Some(fields) = fields
            && all.is_empty()
        {
            all.push(fields.iter().map(|f| Some(f.name.clone())).collect());
        }
        all.retain(|l| labels.as_ref().is_none_or(|w| w == l));
        for types in [ps, &parts] {
            if let Some(l) = all.iter().find(|l| !l.is_empty() && l.len() == types.len()) {
                return meant(l.clone(), types);
            }
        }
        None
    }

    /// `{ $a, $b in called($a, label: $b) }`.
    fn calling(
        &self,
        called: Called,
        meant: Option<Meant>,
        want: &Option<(Vec<Type>, Type)>,
        span: Span,
    ) -> Option<Expr> {
        let new = |kind| Expr::new(kind, span);
        let Meant { labels, params: types, throws, is_async } = match (meant, want) {
            (Some(m), _) => m,
            (None, Some((ps, _))) => {
                Meant { labels: vec![None; ps.len()], params: ps.clone(), throws: false, is_async: false }
            }
            _ => return None,
        };
        // `zip(a, b).map(P.init)`: one tuple for all parameters.
        let spread = want.as_ref().is_some_and(|(ps, _)| elements(ps).is_some_and(|e| e == types.len()));
        let mut params = Vec::new();
        let mut args = Vec::new();
        for (i, t) in types.iter().enumerate() {
            let name = format!("$arg{i}");
            let value = new(ExprKind::Name(name.clone()));
            let value = if t.inout_type().is_some() { new(ExprKind::InOut(Box::new(value))) } else { value };
            if spread {
                let value = new(ExprKind::TupleField(Box::new(new(ExprKind::Name("$arg0".into()))), i));
                args.push(Arg { label: labels[i].clone(), value });
                continue;
            }
            args.push(Arg { label: labels[i].clone(), value });
            let ty = if has_unknown(*t) { None } else { Some(self.written(*t, span)) };
            params.push((name, ty, span));
        }
        if let Some((ps, _)) = want
            && spread
        {
            let ty = if has_unknown(ps[0]) { None } else { Some(self.written(ps[0], span)) };
            params.push(("$arg0".into(), ty, span));
        }
        let mut capture_list = Vec::new();
        let mut receiver = None;
        let callee = match called {
            Called::Plain(callee) => callee,
            Called::Bound(member) => {
                let ExprKind::Member(base, name, at) = member.kind else { unreachable!() };
                capture_list.push(("$base".to_string(), *base));
                Callee::Method(Box::new(new(ExprKind::Name("$base".into()))), name, at)
            }
            Called::Unbound(t, name) => {
                receiver = Some(self.written(t, span));
                Callee::Method(Box::new(new(ExprKind::Name("$base".into()))), name, span)
            }
        };
        let mut call = new(ExprKind::Call { callee, args, target: CallTarget::Unresolved });
        if is_async {
            call = new(ExprKind::Await(Box::new(call)));
        }
        if throws {
            call = new(ExprKind::Try(TryKind::Plain, Box::new(call)));
        }
        let mut closure =
            Closure { params, capture_list, throws, is_async, implicit_params: false, ..Closure::of(call) };
        if let Some(t) = receiver {
            let inner = new(ExprKind::Closure(Box::new(closure)));
            closure =
                Closure { params: vec![("$base".into(), Some(t), span)], implicit_params: false, ..Closure::of(inner) };
        }
        Some(new(ExprKind::Closure(Box::new(closure))))
    }
}

/// `String.init(cString:)`, whose declaration the library doesn't have: a
/// function with these labels that takes what is wanted.
fn as_written(labels: Option<Vec<Option<String>>>, want: &Option<(Vec<Type>, Type)>) -> Option<Meant> {
    let (labels, (params, _)) = (labels?, want.as_ref()?);
    (labels.len() == params.len()).then(|| Meant { labels, params: params.clone(), throws: false, is_async: false })
}

/// How many elements the only one of `ps` has, if it is a tuple.
fn elements(ps: &[Type]) -> Option<usize> {
    match ps {
        [t] => t.tuple_elems().map(|e| e.len()),
        _ => None,
    }
}

/// Whether a function with the parameters `own` can be given values of the
/// types `ps`, or a tuple of them.
fn fits(own: &[Type], ps: &[Type]) -> bool {
    let tuple = if ps.len() == 1 && own.len() > 1 { ps[0].tuple_elems() } else { None };
    own == ps || tuple.is_some_and(|e| e.iter().map(|x| x.1).eq(own.iter().copied()))
}

/// `f(x:_:)`: the name and the labels.
fn parts(written: &str) -> (String, Option<Vec<Option<String>>>) {
    match written.strip_suffix(')').and_then(|w| w.split_once('(')) {
        Some((name, labels)) => {
            let labels = labels.split_terminator(':').map(|l| (l != "_").then(|| l.to_string()));
            (name.to_string(), Some(labels.collect()))
        }
        None => (written.to_string(), None),
    }
}

/// What `member_names` has if a type of the program has a subscript with
/// `default:`.
pub(super) const OWN_DEFAULT: &str = "subscript(_:default:)";

/// What the methods and enum cases of `program` are called.
pub(super) fn member_names(program: &Program) -> HashSet<String> {
    let mut out = HashSet::new();
    for item in &program.items {
        let methods = match item {
            Item::Struct(s) => &s.methods,
            Item::Enum(e) => {
                out.extend(e.cases.iter().filter(|c| !c.payload.is_empty()).map(|c| c.name.clone()));
                &e.methods
            }
            Item::Extension(e) => &e.methods,
            _ => continue,
        };
        let own = methods.iter().filter(|m| matches!(m.kind, FuncKind::Normal | FuncKind::Static));
        out.extend(own.map(|m| m.name.clone()));
        // `subscript(k: K, default d: V) -> V`: not only dictionaries have it.
        if methods.iter().any(|m| m.params.iter().any(|p| p.label.as_deref() == Some("default"))) {
            out.insert(OWN_DEFAULT.into());
        }
    }
    out
}
