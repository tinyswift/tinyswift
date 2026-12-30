//! Key paths: `\Person.name` and `\.name`.
//!
//! The parser makes one a call of `__tsKeyPath` with the closure that reads
//! what it leads to: `{ $0.name }`. That closure is what a function
//! parameter gets. As a value it is a struct of the library, `KeyPath`,
//! `WritableKeyPath` or `ReferenceWritableKeyPath`, which holds that closure
//! and, if what it leads to can be set, one that does.

use super::subscripts::call_of;
use super::*;
use crate::parser::KEY_PATH;

const READ: &str = "KeyPath";
const WRITE: &str = "WritableKeyPath";
const REFERENCE: &str = "ReferenceWritableKeyPath";

/// Whether a key path of the type `have` is one of the type `want` too.
pub(super) fn is_kind_of(have: &str, want: &str) -> bool {
    matches!((have, want), (WRITE | REFERENCE, READ) | (REFERENCE, WRITE))
}

fn is_family(name: &str) -> bool {
    [READ, WRITE, REFERENCE].contains(&name)
}

/// The names of the functions of `items` that take key paths (that of the
/// type, for an initializer).
pub(super) fn takers(items: &[Item]) -> HashSet<String> {
    fn is_path(t: &TypeRef) -> bool {
        match &t.kind {
            TypeRefKind::Generic(n, _) => is_family(n),
            TypeRefKind::Optional(t, _) => is_path(t),
            _ => false,
        }
    }
    let mut names = HashSet::new();
    let mut add = |f: &FuncDecl, owner: &str| {
        if f.params.iter().any(|p| is_path(&p.ty)) {
            names.insert(if f.kind == FuncKind::Init { owner.to_string() } else { f.name.clone() });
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
            names.insert(s.name.clone());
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
            REFERENCE => ("__write", (**base).clone()),
            WRITE => ("__write", Expr::new(ExprKind::InOut(base.clone()), base.span)),
            _ => {
                let what = match &k.kind {
                    ExprKind::Name(n) => format!("'{}' is a read-only key path", source_name(n)),
                    _ => "key path is read-only".into(),
                };
                return Err(Diagnostic::error(target.span, format!("cannot assign through subscript: {what}")));
            }
        };
        let args = vec![Arg { label: None, value: base }, Arg { label: None, value }];
        let call = Expr::new(call_of(k.clone(), setter, args, target.span), target.span);
        Ok(Some(Stmt { kind: StmtKind::Expr(call), span: target.span }))
    }

    /// `KeyPath` and `[Root, Value]` if `t` is a key path.
    fn family(&self, t: Type) -> Option<(String, Vec<Type>)> {
        let Type::Struct(id) = t.optional_inner().unwrap_or(t) else { return None };
        self.instance_args.get(&id).filter(|(n, _)| is_family(n)).cloned()
    }

    /// The checked key path `e` as one of the type `want`, if it is a kind of
    /// that.
    pub(super) fn plain_key_path(&mut self, e: &mut Expr, want: Type) -> Result<bool> {
        let (Some((have, _)), Some((name, _))) = (self.family(e.ty), self.family(want)) else { return Ok(false) };
        if e.ty.optional_inner().is_some() || want.optional_inner().is_some() || !is_kind_of(&have, &name) {
            return Ok(false);
        }
        let span = e.span;
        let mut checked = Expr::new(ExprKind::Checked(Box::new(e.clone())), span);
        checked.ty = e.ty;
        let mut call = Expr::new(ExprKind::Member(Box::new(checked), format!("__as{name}"), span), span);
        let t = self.expr(&mut call, None)?;
        strip_checked(&mut call);
        if t == want {
            *e = call;
        }
        Ok(t == want)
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
        let family = expected.and_then(|t| self.family(t));
        let root = family.as_ref().map(|(_, args)| args[0]);
        let (name, root, value, get) = self.path_parts(&c, root, family.as_ref().map(|(n, _)| n.as_str()), e.span)?;
        let value = family.map_or(value, |(_, args)| args[1]);
        let made = self.generic_type(&name, vec![root, value], e.span)?;
        let Type::Struct(id) = made else { unreachable!("a library struct") };
        let mut args = vec![Arg { label: Some("__get".into()), value: get }];
        if name != READ {
            let set = self.path_setter(&c, root, value, name == WRITE, e.span);
            args.push(Arg { label: Some("__set".into()), value: set });
        }
        let callee = Callee::Name(self.struct_info(id).name.clone(), e.span);
        e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
        self.expr(e, None).map(Some)
    }

    /// The type of the key path `e` with the root `root`, unless it is
    /// written in it, as a `family`.
    pub(super) fn key_path_type(&mut self, e: &Expr, root: Option<Type>, family: &str) -> Result<Type> {
        let c = literal(e).expect("a key path").clone();
        let (name, root, value, _) = self.path_parts(&c, root, Some(family), e.span)?;
        self.generic_type(&name, vec![root, value], e.span)
    }

    /// The class of the key path `c` (`family` if given), its root and value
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
        if let Some(name) = family {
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
