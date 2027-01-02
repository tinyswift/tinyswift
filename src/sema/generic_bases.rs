//! `Result.success(1)`: a generic type written without its type arguments,
//! which come from what is expected or from what the member is given.

use super::*;

impl Checker {
    /// Names the instance that `G` stands for in `G.member` and in
    /// `G.member(...)`.
    pub(super) fn generic_base(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<()> {
        let (base, member, args) = match &mut e.kind {
            ExprKind::Member(base, m, _) => (base, m, None),
            ExprKind::Call { callee: Callee::Method(base, m, _), args, .. } => (base, m, Some(args)),
            _ => return Ok(()),
        };
        let ExprKind::Name(name) = &base.kind else { return Ok(()) };
        if member == "self" || !self.generic_types.contains_key(name) {
            return Ok(());
        }
        // `Task.sleep` and the like are about no instance;
        // `AsyncStream.makeStream(of:)` says which.
        let outside = name == "Task" || member == "makeStream";
        if matches!(&self.generic_types[name], Item::Struct(s) if outside && stdlib::is_library(s.name_span)) {
            return Ok(());
        }
        // Inside the type itself its name is that of the instance.
        if self.lookup(name).is_some() || self.param(name).is_some() {
            return Ok(());
        }
        let (name, at) = (name.clone(), base.span);
        let t = match (self.expected_instance(&name, expected), args) {
            (Some(t), _) => t,
            (None, Some(args)) if member == "init" => {
                let labels: Vec<Option<String>> = args.iter().map(|a| a.label.clone()).collect();
                self.infer_generic_init(&name, args, &labels, None, at)?
            }
            (None, args) => {
                let args = args.map(|a| a.clone()).unwrap_or_default();
                self.infer_member_base(&name, member, &args, expected, at)?
            }
        };
        let (Type::Struct(id) | Type::Class(id) | Type::Enum(id)) = t else { return Ok(()) };
        base.kind = ExprKind::Name(self.struct_info(id).name.clone());
        Ok(())
    }

    /// `zip(xs, 1...)`, whose second sequence has no end, has a function of
    /// its own.
    pub(super) fn rewrite_zip(&mut self, e: &mut Expr) {
        if let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind
            && n == "zip"
            && let [_, second] = &args[..]
            && matches!(&second.value.kind, ExprKind::Call { callee: Callee::Name(r, _), .. } if r == "PartialRangeFrom")
            && self.lookup("zip").is_none()
        {
            *n = "__tsZipFrom".into();
        }
    }

    /// Gives the bounds `a` and `b` of `a..<b` one type where one is written
    /// out: that of the other, or of the range that is `expected`.
    pub(super) fn range_bounds(&mut self, args: &mut [Arg], expected: Option<Type>) {
        // (`"a"..."z"` can be of characters.)
        let text = args.iter().any(|a| is_str_lit(&a.value));
        let literal = |e: &Expr| if text { is_str_lit(e) } else { is_number(e) };
        if !args.iter().any(|a| literal(&a.value)) {
            return;
        }
        let wanted = ["Range", "ClosedRange"].iter().find_map(|n| {
            let Type::Struct(id) = self.expected_instance(n, expected)? else { return None };
            self.instance_args.get(&id).map(|(_, of)| of[0])
        });
        let known = args.iter().find(|a| !literal(&a.value) && plain_expr(&a.value));
        let bound = wanted.or_else(|| known.and_then(|a| self.expr(&mut a.value.clone(), None).ok()));
        let double = args.iter().any(|a| is_double(&a.value)).then_some(Type::Double);
        let Some(bound) =
            bound.or(double).filter(|t| if text { *t != Type::String } else { t.is_numeric() && *t != Type::Int })
        else {
            return;
        };
        for a in args.iter_mut().filter(|a| literal(&a.value)) {
            let span = a.value.span;
            let ty = self.written(bound, span);
            let value = Box::new(std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, span)));
            a.value = Expr::new(ExprKind::Cast { value, kind: CastKind::As, ty, target: Type::Unknown }, span);
        }
    }

    /// Whether what `e` means may depend on what is expected of it: `.a` and
    /// `Result.failure(.a)`, and `f()` for functions that differ in their
    /// results.
    pub(super) fn wants_context(&self, e: &Expr) -> bool {
        let base = match &e.kind {
            ExprKind::Call { callee: Callee::Name(n, _), args, .. } => {
                return n == crate::parser::KEY_PATH && !key_paths::has_root(e) || self.differ_in_results(n, args);
            }
            ExprKind::Paren(x) => return self.wants_context(x),
            ExprKind::Member(base, ..) | ExprKind::Call { callee: Callee::Method(base, ..), .. } => base,
            _ => return is_implicit_member(e),
        };
        is_implicit_member(base)
            || matches!(&base.kind, ExprKind::Name(n) if n != "Task" && self.generic_types.contains_key(n) && self.lookup(n).is_none())
    }

    /// The instance of the generic type `name` that `expected` is.
    pub(super) fn expected_instance(&self, name: &str, expected: Option<Type>) -> Option<Type> {
        expected.into_iter().chain(expected.and_then(Type::optional_inner)).find(|t| match *t {
            Type::Struct(id) | Type::Class(id) | Type::Enum(id) => {
                self.type_instances.iter().any(|((n, _), &i)| i == id && n == name)
            }
            _ => builtin_extensions::generic_parts(*t).is_some_and(|(n, _)| n == name),
        })
    }

    /// The instance of `name` whose static method or case `member` takes
    /// `args`.
    fn infer_member_base(
        &mut self,
        name: &str,
        member: &str,
        args: &[Arg],
        expected: Option<Type>,
        at: Span,
    ) -> Result<Type> {
        let (generics, methods, cases) = match self.generic_types[name].clone() {
            Item::Struct(s) => (s.generics, s.methods, Vec::new()),
            Item::Enum(e) => (e.generics, e.methods, e.cases),
            _ => unreachable!("a generic type"),
        };
        let mut failed = None;
        for c in cases.iter().filter(|c| c.name == member && c.payload.len() == args.len()) {
            let params: Vec<_> = c.payload.iter().map(|(_, t)| Some(t.clone())).collect();
            match self.infer_arguments(name, &generics, &[], &params, &[], args, at) {
                Ok(t) => return Ok(t),
                Err(d) => failed = failed.or(Some(d)),
            }
        }
        // Those that say more about what they take come first.
        let open = |f: &&FuncDecl| f.params.iter().filter(|p| !has_parts(&p.ty)).count();
        let mut named: Vec<_> = methods.iter().filter(|f| f.kind == FuncKind::Static && f.name == member).collect();
        named.sort_by_key(open);
        for f in named {
            let mut filled = args.to_vec();
            let defaults: Vec<Option<Expr>> = f.params.iter().map(|p| p.default.clone()).collect();
            if !fill_defaults(&param_labels(f), &defaults, &param_passing(f), &mut filled) {
                continue;
            }
            let params: Vec<_> = f.params.iter().map(|p| Some(p.ty.clone())).collect();
            match self.infer_arguments(name, &generics, &f.generics, &params, &f.requires, &filled, at) {
                Ok(t) => return Ok(t),
                Err(d) => failed = failed.or(Some(d)),
            }
            // `let xs: [Row<Int>] = Rows.none()`: what it gives says more.
            if let (Some(want), Some(ret)) = (expected.filter(|t| !has_unknown(*t)), &f.ret) {
                let mut made = Expr::new(ExprKind::Nil, at);
                made.ty = want;
                let value = Expr::new(ExprKind::Checked(Box::new(made)), at);
                let params: Vec<_> = std::iter::once(Some(ret.clone())).chain(params).collect();
                filled.insert(0, Arg { label: None, value });
                if let Ok(t) = self.infer_arguments(name, &generics, &f.generics, &params, &f.requires, &filled, at) {
                    return Ok(t);
                }
            }
        }
        Err(failed.unwrap_or_else(|| {
            let g = &generics[0].name;
            Diagnostic::error(at, format!("generic parameter '{g}' could not be inferred"))
                .with_note(format!("write the type arguments, as in '{name}<Int>.{member}'"))
        }))
    }
}

/// Whether `t` is made of other types, as `[T]` is.
fn has_parts(t: &TypeRef) -> bool {
    matches!(
        t.kind,
        TypeRefKind::Array(_)
            | TypeRefKind::Dict(..)
            | TypeRefKind::Generic(..)
            | TypeRefKind::Tuple(_)
            | TypeRefKind::Func(..)
    )
}

/// Whether `e` is a number that is written out with a fraction.
fn is_double(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Float(_) => true,
        ExprKind::Paren(x) | ExprKind::Unary(_, x) => is_double(x),
        _ => false,
    }
}

/// Whether `e` is a number that is written out.
fn is_number(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_) | ExprKind::Float(_) => true,
        ExprKind::Paren(x) | ExprKind::Unary(_, x) => is_number(x),
        _ => false,
    }
}
