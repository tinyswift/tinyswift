//! Key paths: `\Person.name` and `\.name`.
//!
//! The parser makes one a call of `__tsKeyPath` with the closure that reads
//! what it leads to: `{ $0.name }`. That closure is what a function
//! parameter gets. As a value it is a struct of the library, `KeyPath`,
//! `WritableKeyPath` or `ReferenceWritableKeyPath`, which holds that closure
//! and, if what it leads to can be set, one that does.

use super::opening::checked;
use super::subscripts::call_of;
use super::*;
use crate::parser::KEY_PATH;

const READ: &str = "KeyPath";
const WRITE: &str = "WritableKeyPath";
const REFERENCE: &str = "ReferenceWritableKeyPath";
/// One that does not say what it leads to, and one that says nothing.
const PARTIAL: &str = "PartialKeyPath";
const ANY: &str = "AnyKeyPath";
/// The method of a key path that sets what it leads to.
pub(super) const PATH_SETTER: &str = "__write";

fn read_only(path: &Expr) -> String {
    match &path.kind {
        ExprKind::Name(n) => format!("'{}' is a read-only key path", source_name(n)),
        _ => "key path is read-only".into(),
    }
}

/// Whether a key path of the type `have` is one of the type `want` too.
pub(super) fn is_kind_of(have: &str, want: &str) -> bool {
    matches!((have, want), (WRITE | REFERENCE, READ) | (REFERENCE, WRITE) | (READ | WRITE | REFERENCE, PARTIAL))
}

fn is_family(name: &str) -> bool {
    [READ, WRITE, REFERENCE, PARTIAL].contains(&name)
}

/// The names of the functions and cases of `items` that take key paths (that
/// of the type, for an initializer, and `init` for a `.init(...)`).
pub(super) fn takers(items: &[Item]) -> HashSet<String> {
    fn is_path(t: &TypeRef) -> bool {
        match &t.kind {
            TypeRefKind::Generic(n, _) => is_family(n),
            TypeRefKind::Name(n) => n == ANY,
            TypeRefKind::Array(t) => is_path(t),
            TypeRefKind::Optional(t, _) => is_path(t),
            _ => false,
        }
    }
    let mut names = HashSet::new();
    let mut add = |f: &FuncDecl, owner: &str| {
        if f.params.iter().any(|p| is_path(&p.ty)) {
            if f.kind == FuncKind::Init || f.name == crate::parser::FAILABLE {
                names.extend([owner.to_string(), "init".into()]);
            }
            names.insert(f.name.clone());
        }
    };
    for item in items {
        match item {
            Item::Func(f) => add(f, ""),
            Item::Struct(s) => s.methods.iter().for_each(|f| add(f, &s.name)),
            Item::Enum(e) => e.methods.iter().for_each(|f| add(f, &e.name)),
            Item::Extension(x) => x.methods.iter().for_each(|f| add(f, &x.target)),
            Item::Protocol(p) => p.funcs.iter().for_each(|f| add(f, &p.name)),
            _ => {}
        }
    }
    for item in items {
        if let Item::Struct(s) = item
            && s.fields.iter().any(|f| f.ty.as_ref().is_some_and(is_path))
        {
            names.extend([s.name.clone(), "init".into()]);
        }
        if let Item::Enum(e) = item {
            let cases = e.cases.iter().filter(|c| c.payload.iter().any(|(_, t)| is_path(t)));
            names.extend(cases.map(|c| c.name.clone()));
        }
    }
    names
}

/// The closure of the key path that `e` is.
fn literal(e: &Expr) -> Option<&Closure> {
    match &e.kind {
        ExprKind::Call { callee: Callee::Name(n, _), args, .. } if n == KEY_PATH => match &args[0].value.kind {
            ExprKind::Closure(c) => Some(c),
            _ => None,
        },
        ExprKind::Paren(x) => literal(x),
        _ => None,
    }
}

pub(super) fn is_key_path(e: &Expr) -> bool {
    literal(e).is_some()
}

/// Whether one of the arguments `args` is a key path to a value of type `t`,
/// a generic parameter.
pub(super) fn gives_value(t: &TypeRef, args: &[Arg], params: &[Param]) -> bool {
    let TypeRefKind::Name(n) = &t.kind else { return false };
    args.iter().zip(params).any(|(a, p)| match &p.ty.kind {
        TypeRefKind::Generic(_, of) if is_key_path(&a.value) => {
            matches!(of.last().map(|v| &v.kind), Some(TypeRefKind::Name(v)) if v == n)
        }
        _ => false,
    })
}

/// Whether the key path `e` says what it starts from: `\Person.name`.
pub(super) fn has_root(e: &Expr) -> bool {
    literal(e).is_some_and(|c| matches!(&c.params[..], [(_, Some(_), _)]))
}

/// `k` in `x[keyPath: k]`.
fn path_index(index: &Expr) -> Option<&Expr> {
    match &index.kind {
        ExprKind::Tuple(all) => match &all[..] {
            [(Some(l), k)] if l == "keyPath" => Some(k),
            _ => None,
        },
        _ => None,
    }
}

/// `base.a.b` for the key path `c`, which is `\.a.b`.
fn applied(c: &Closure, base: &Expr) -> Expr {
    let StmtKind::Expr(body) = &c.body.stmts[0].kind else { unreachable!("made by the parser") };
    let mut e = body.clone();
    fn put(e: &mut Expr, base: &Expr, held: &[(String, Expr)]) {
        let index = |i: &mut Expr| {
            if let ExprKind::Name(n) = &i.kind
                && let Some((_, value)) = held.iter().find(|(h, _)| h == n)
            {
                *i = value.clone();
            }
        };
        match &mut e.kind {
            ExprKind::Subscript(x, i) => {
                match &mut i.kind {
                    ExprKind::Tuple(all) => all.iter_mut().for_each(|(_, i)| index(i)),
                    _ => index(i),
                }
                put(x, base, held)
            }
            ExprKind::DictDefault(x, i, default) => {
                index(i);
                index(default);
                put(x, base, held)
            }
            ExprKind::Member(x, ..)
            | ExprKind::TupleField(x, _)
            | ExprKind::ForceUnwrap(x)
            | ExprKind::BindOptional(x)
            | ExprKind::OptionalEval(x) => put(x, base, held),
            _ => *e = base.clone(),
        }
    }
    put(&mut e, base, &c.capture_list);
    e
}

/// `.a[1].b` for the key path `c`: with the values of its indices.
fn path_text(c: &Closure, span: Span) -> Expr {
    let StmtKind::Expr(body) = &c.body.stmts[0].kind else { unreachable!("made by the parser") };
    fn add(e: &Expr, held: &[(String, Expr)], parts: &mut Vec<InterpPart>) {
        let lit = |parts: &mut Vec<InterpPart>, s: &str| match parts.last_mut() {
            Some(InterpPart::Lit(before)) => before.push_str(s),
            _ => parts.push(InterpPart::Lit(s.into())),
        };
        let index = |parts: &mut Vec<InterpPart>, i: &Expr| match &i.kind {
            ExprKind::Name(n) => match held.iter().find(|(h, _)| h == n) {
                // (`.first` alone says no type.)
                Some((_, Expr { kind: ExprKind::ImplicitMember(m, ..), .. })) => lit(parts, &format!(".{m}")),
                Some((_, value)) => parts.push(InterpPart::Expr(value.clone())),
                None => {}
            },
            _ => parts.push(InterpPart::Expr(i.clone())),
        };
        match &e.kind {
            ExprKind::Subscript(x, i) => {
                add(x, held, parts);
                lit(parts, "[");
                match &i.kind {
                    ExprKind::Tuple(all) => {
                        for (l, i) in all {
                            lit(parts, &format!("{}: ", l.as_deref().unwrap_or("_")));
                            index(parts, i);
                            lit(parts, ", ");
                        }
                    }
                    _ => index(parts, i),
                }
                lit(parts, "]");
            }
            ExprKind::DictDefault(x, i, default) => {
                add(x, held, parts);
                lit(parts, "[");
                index(parts, i);
                lit(parts, ", default: ");
                index(parts, default);
                lit(parts, "]");
            }
            ExprKind::Member(x, m, _) => {
                add(x, held, parts);
                lit(parts, &format!(".{}", source_name(m)));
            }
            ExprKind::TupleField(x, k) => {
                add(x, held, parts);
                lit(parts, &format!(".{k}"));
            }
            ExprKind::ForceUnwrap(x) => {
                add(x, held, parts);
                lit(parts, "!");
            }
            ExprKind::BindOptional(x) => {
                add(x, held, parts);
                lit(parts, "?");
            }
            ExprKind::OptionalEval(x) => add(x, held, parts),
            _ => {}
        }
    }
    let mut parts = Vec::new();
    add(body, &c.capture_list, &mut parts);
    Expr::new(ExprKind::Str(parts), span)
}

impl Checker {
    /// Key paths among the arguments of the call `e` become closures, unless
    /// the function takes key paths; `x[keyPath: k]` becomes `k.__read(x)`.
    pub(super) fn rewrite_key_paths(&mut self, e: &mut Expr) {
        let span = e.span;
        match &mut e.kind {
            ExprKind::Call { callee, args, .. } => {
                let taken = match callee {
                    Callee::Name(n, _) if n == KEY_PATH => return,
                    Callee::Name(n, _) => self.path_takers.contains(n),
                    Callee::Method(t, n, _) if n == "init" => match &t.kind {
                        ExprKind::Name(t) => self.path_takers.contains(t),
                        _ => true,
                    },
                    Callee::Method(_, n, _) | Callee::ImplicitMember(n, _) => self.path_takers.contains(n),
                    _ => true,
                };
                for a in args.iter_mut().filter(|_| !taken) {
                    if let Some(c) = literal(&a.value).cloned() {
                        a.value.kind = ExprKind::Closure(Box::new(c));
                    }
                }
            }
            ExprKind::Subscript(base, index) => {
                let Some(k) = path_index(index).cloned() else { return };
                if let Some(c) = literal(&k).filter(|c| c.params.is_empty()) {
                    let whole = applied(c, base);
                    e.kind = ExprKind::Paren(Box::new(whole));
                    return;
                }
                let base = std::mem::replace(&mut **base, Expr::new(ExprKind::Nil, span));
                e.kind = call_of(k, "__read", vec![Arg { label: None, value: base }], span);
            }
            _ => {}
        }
    }

    /// `x[keyPath: k] op value` as a call.
    pub(super) fn set_key_path(&mut self, target: &Expr, op: AssignOp, value: &Expr) -> Result<Option<Stmt>> {
        let ExprKind::Subscript(base, index) = &target.kind else { return Ok(None) };
        let Some(k) = path_index(index) else { return Ok(None) };
        if let Some(c) = literal(k).filter(|c| c.params.is_empty()) {
            let kind = StmtKind::Assign { target: applied(c, base), op, value: value.clone() };
            return Ok(Some(Stmt { kind, span: target.span }));
        }
        let t = self.expr(&mut k.clone(), None)?;
        let value = match op {
            AssignOp::Assign => value.clone(),
            AssignOp::Compound(op) => {
                Expr::new(ExprKind::Binary(op, Box::new(target.clone()), Box::new(value.clone())), value.span)
            }
        };
        let name = self.family(t).map(|(n, _)| n).unwrap_or_default();
        let (setter, base) = match name.as_str() {
            REFERENCE => (PATH_SETTER, (**base).clone()),
            WRITE => (PATH_SETTER, Expr::new(ExprKind::InOut(base.clone()), base.span)),
            _ => {
                let what = read_only(k);
                return Err(Diagnostic::error(target.span, format!("cannot assign through subscript: {what}")));
            }
        };
        let args = vec![Arg { label: None, value: base }, Arg { label: None, value }];
        let call = Expr::new(call_of(k.clone(), setter, args, target.span), target.span);
        Ok(Some(Stmt { kind: StmtKind::Expr(call), span: target.span }))
    }

    /// Whether `sig` is what `x[keyPath: k]` calls, for a `k` that also
    /// writes.
    pub(super) fn reads_writable_path(&self, sig: &FuncSig) -> bool {
        sig.name == "__read"
            && sig
                .owner
                .is_some_and(|(id, _)| self.instance_args.get(&id).is_some_and(|(n, _)| n == WRITE || n == REFERENCE))
    }

    /// What is wrong with changing `e`, if it is `x[keyPath: k]` with a `k`
    /// that only reads.
    pub(super) fn read_only_path(&self, e: &Expr) -> Option<String> {
        let ExprKind::Call { callee: Callee::Method(k, name, _), .. } = &e.kind else { return None };
        (name == "__read" && self.family(k.ty).is_some_and(|(n, _)| n == READ)).then(|| read_only(k))
    }

    /// `KeyPath` and `[Root, Value]` if `t` is a key path. (Or
    /// `PartialKeyPath` and `[Root]`, or `AnyKeyPath`.)
    fn family(&self, t: Type) -> Option<(String, Vec<Type>)> {
        let Type::Struct(id) = t.optional_inner().unwrap_or(t) else { return None };
        if self.struct_info(id).name == ANY && self.type_places.get(ANY).is_none_or(|p| stdlib::is_library(*p)) {
            return Some((ANY.into(), Vec::new()));
        }
        self.instance_args.get(&id).filter(|(n, _)| is_family(n)).cloned()
    }

    /// The checked key path `e` as one of the type `want`, if it is a kind of
    /// that.
    pub(super) fn plain_key_path(&mut self, e: &mut Expr, want: Type) -> Result<bool> {
        let (Some((have, args)), Some((name, _))) = (self.family(e.ty), self.family(want)) else { return Ok(false) };
        if e.ty.optional_inner().is_some() || want.optional_inner().is_some() {
            return Ok(false);
        }
        let mut call = match name.as_str() {
            ANY | PARTIAL if have != name && have != ANY => self.erased_key_path(e.clone(), &have, &args, &name),
            _ if is_kind_of(&have, &name) => {
                let what = checked(e.clone(), e.ty);
                Expr::new(ExprKind::Member(Box::new(what), format!("__as{name}"), e.span), e.span)
            }
            _ => return Ok(false),
        };
        let t = self.expr(&mut call, None)?;
        strip_checked(&mut call);
        if t == want {
            *e = call;
        }
        Ok(t == want)
    }

    /// The checked key path `path`, a `have` with the types `args`, as a
    /// `PartialKeyPath` or `AnyKeyPath`.
    fn erased_key_path(&mut self, path: Expr, have: &str, args: &[Type], name: &str) -> Expr {
        let (span, ty) = (path.span, path.ty);
        let cast = |of: &str, kind, ty| {
            let value = Box::new(Expr::new(ExprKind::Name(of.into()), span));
            Expr::new(ExprKind::Cast { value, kind, ty, target: Type::Unknown }, span)
        };
        let any = TypeRef { kind: TypeRefKind::Name("Any".into()), span };
        let closure = |from: TypeRef, body: Expr| {
            let mut c = Closure::of(body);
            (c.params, c.implicit_params) = (vec![("$x".into(), Some(from), span)], false);
            Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(c)), span) }
        };
        let call = |name: &str, args| {
            let callee = Callee::Name(name.into(), span);
            Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span)
        };
        let held = || cast("$x", CastKind::As, any.clone());
        let root = self.written(args[0], span);
        let mut path = checked(path, ty);
        if have != PARTIAL {
            if have != READ {
                path = Expr::new(ExprKind::Member(Box::new(path), format!("__as{READ}"), span), span);
            }
            let value = self.written(args[1], span);
            let whole = TypeRef { kind: TypeRefKind::Generic(READ.into(), vec![root.clone(), value.clone()]), span };
            let args = vec![Arg { label: None, value: path }, closure(value, held()), closure(whole, held())];
            path = call("__tsPartialKeyPath", args);
        }
        if name == PARTIAL {
            return path;
        }
        let whole = TypeRef { kind: TypeRefKind::Generic(PARTIAL.into(), vec![root.clone()]), span };
        let from = closure(any.clone(), cast("$x", CastKind::AsOptional, root));
        call("__tsAnyKeyPath", vec![Arg { label: None, value: path }, from, closure(whole, held())])
    }

    /// The cast of the key path `value`, of the type `from`, to the key path
    /// type `to`.
    pub(super) fn cast_key_path(
        &mut self,
        value: &Expr,
        (kind, span): (CastKind, Span),
        from: Type,
        to: Type,
    ) -> Option<Expr> {
        let ((have, args), (name, wanted)) = (self.family(from)?, self.family(to)?);
        if name == ANY || to.optional_inner().is_some() || have == PARTIAL && name == PARTIAL {
            return None;
        }
        let member = |x: Expr, m: &str| Expr::new(ExprKind::Member(Box::new(x), m.into(), span), span);
        let ask = |x: Expr, ty: TypeRef| {
            Expr::new(
                ExprKind::Cast { value: Box::new(x), kind: CastKind::AsOptional, ty, target: Type::Unknown },
                span,
            )
        };
        let mut path = checked(value.clone(), from);
        let optional = from.optional_inner().is_some();
        if optional {
            path = Expr::new(ExprKind::BindOptional(Box::new(path)), span);
        }
        let wants: Vec<TypeRef> = wanted.iter().map(|t| self.written(*t, span)).collect();
        let mut asked = if name == PARTIAL {
            if have != ANY {
                return None;
            }
            ask(member(path, "__partial"), TypeRef { kind: TypeRefKind::Generic(PARTIAL.into(), wants), span })
        } else {
            if args == wanted && have != READ && name == READ {
                member(path, &format!("__as{READ}"))
            } else if args == wanted {
                if have != READ {
                    path = member(path, &format!("__as{READ}"));
                }
                if name == READ {
                    return None;
                }
                member(path, if name == WRITE { "__asWritable" } else { "__asReference" })
            } else {
                // (One that reads something else is never this.)
                if have == READ && name == READ {
                    return None;
                }
                let whole = TypeRef { kind: TypeRefKind::Generic(READ.into(), wants), span };
                let held = match have.as_str() {
                    PARTIAL | ANY => member(path, "__path"),
                    READ => path,
                    _ => member(path, &format!("__as{READ}")),
                };
                let mut asked = ask(held, whole);
                if name != READ {
                    asked = Expr::new(ExprKind::BindOptional(Box::new(asked)), span);
                    asked = member(asked, if name == WRITE { "__asWritable" } else { "__asReference" });
                    asked = Expr::new(ExprKind::OptionalEval(Box::new(asked)), span);
                }
                asked
            }
        };
        if optional {
            asked = Expr::new(ExprKind::OptionalEval(Box::new(asked)), span);
        }
        Some(match kind {
            CastKind::AsForced => Expr::new(ExprKind::ForceUnwrap(Box::new(asked)), span),
            CastKind::Is => {
                let nil = Expr::new(ExprKind::Nil, span);
                Expr::new(ExprKind::Binary(BinOp::Ne, Box::new(asked), Box::new(nil)), span)
            }
            _ => asked,
        })
    }

    /// The key path `e`: the closure if that is what is expected, or an
    /// object.
    pub(super) fn key_path(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let Some(c) = literal(e).cloned() else { return Ok(None) };
        let expected = expected.map(|t| t.optional_inner().unwrap_or(t));
        if expected.is_some_and(|t| t.func_parts().is_some()) {
            e.kind = ExprKind::Closure(Box::new(c));
            return self.expr(e, expected).map(Some);
        }
        let span = e.span;
        let family = expected.and_then(|t| self.family(t));
        let root = family.as_ref().and_then(|(_, args)| args.first().copied());
        let wanted = family.as_ref().map(|(n, _)| n.as_str());
        let (kind, root, natural, get) = self.path_parts(&c, root, wanted, span)?;
        let value = family.as_ref().and_then(|(_, args)| args.get(1).copied()).unwrap_or(natural);
        let name = if wanted == Some(READ) { READ } else { &kind };
        let made = self.generic_type(name, vec![root, value], span)?;
        let Type::Struct(id) = made else { unreachable!("a library struct") };
        let label = |l: &str, value| Arg { label: Some(l.into()), value };
        let nil = || Expr::new(ExprKind::Nil, span);
        let mut args = vec![label("__get", get), label("__id", path_text(&c, span))];
        match name {
            WRITE => {
                args.push(label("__set", self.path_setter(&c, root, value, true, span)));
                args.push(label("__ref", nil()));
            }
            REFERENCE => args.push(label("__set", self.path_setter(&c, root, value, false, span))),
            _ => {
                let setter = |of: &str| match kind == of && value == natural {
                    true => self.path_setter(&c, root, value, of == WRITE, span),
                    false => nil(),
                };
                args.push(label("__set", setter(WRITE)));
                args.push(label("__ref", setter(REFERENCE)));
            }
        }
        let callee = Callee::Name(self.struct_info(id).name.clone(), span);
        e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
        let t = self.expr(e, None)?;
        e.ty = t;
        if let (Some(PARTIAL | ANY), Some(want)) = (wanted, expected) {
            self.plain_key_path(e, want)?;
        }
        Ok(Some(e.ty))
    }

    /// The type of the key path `e` with the root `root`, unless it is
    /// written in it, as a `family`.
    pub(super) fn key_path_type(&mut self, e: &Expr, root: Option<Type>, family: &str) -> Result<Type> {
        let c = literal(e).expect("a key path").clone();
        let (_, root, value, _) = self.path_parts(&c, root, Some(family), e.span)?;
        let args = if family == PARTIAL { vec![root] } else { vec![root, value] };
        self.generic_type(family, args, e.span)
    }

    /// The class of the key path `c` (`family` if that says more than that it
    /// is a key path), its root and value
    /// types and the closure that reads the value.
    fn path_parts(
        &mut self,
        c: &Closure,
        root: Option<Type>,
        family: Option<&str>,
        span: Span,
    ) -> Result<(String, Type, Type, Expr)> {
        let mut get = c.clone();
        let root = match (&c.params[..], root) {
            ([(_, Some(t), _)], _) => self.resolve_value_type(&t.clone())?,
            (_, Some(root)) => {
                get.params = vec![("$0".into(), Some(self.written(root, span)), span)];
                get.implicit_params = false;
                root
            }
            _ => {
                let message = "cannot infer key path type from context; consider explicitly specifying a root type";
                return Err(Diagnostic::error(span, message));
            }
        };
        let get = Expr::new(ExprKind::Closure(Box::new(get)), span);
        let mut probe = get.clone();
        let saved = self.boxed.clone();
        let t = self.expr(&mut probe, None);
        self.boxed = saved;
        let value = t?.func_parts().expect("a closure").1;
        if let Some(name @ (WRITE | REFERENCE)) = family {
            return Ok((name.to_string(), root, value, get));
        }
        let mut name = READ;
        for (kind, inout) in [(REFERENCE, false), (WRITE, true)] {
            let mut set = self.path_setter(c, root, value, inout, span);
            let saved = self.boxed.clone();
            let settable = self.expr(&mut set, None).is_ok();
            self.boxed = saved;
            if settable {
                name = kind;
                break;
            }
        }
        Ok((name.to_string(), root, value, get))
    }

    /// `{ (root: Root, value: Value) in root.a.b = value }`, or with an
    /// `inout Root`.
    fn path_setter(&self, c: &Closure, root: Type, value: Type, inout: bool, span: Span) -> Expr {
        let mut set = c.clone();
        let StmtKind::Expr(target) = set.body.stmts.remove(0).kind else { unreachable!("made by the parser") };
        let name = c.params.first().map_or("$0", |p| p.0.as_str()).to_string();
        let value = self.written(value, span);
        let mut root = self.written(root, span);
        if inout {
            root = TypeRef { kind: TypeRefKind::Generic(INOUT.into(), vec![root]), span };
        }
        set.params = vec![(name, Some(root), span), ("$value".into(), Some(value), span)];
        set.implicit_params = false;
        let new = Expr::new(ExprKind::Name("$value".into()), span);
        set.body.stmts = vec![Stmt { kind: StmtKind::Assign { target, op: AssignOp::Assign, value: new }, span }];
        Expr::new(ExprKind::Closure(Box::new(set)), span)
    }
}
