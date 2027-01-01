//! `let x: Box = .init(1)`, `let xs: Array = [1, 2]`: a type written without
//! its type arguments, which come from the value.

use super::*;
use crate::parser::PLACEHOLDER;

/// What the missing type argument `k` is called.
fn unknown(k: usize) -> String {
    format!("$T{k}")
}

fn is_open(t: &TypeRef) -> bool {
    matches!(&t.kind, TypeRefKind::Name(n) if n == PLACEHOLDER)
}

/// Whether `t`, which a call makes, has `_` for some of its type arguments.
pub(super) fn is_partly_given(t: &TypeRef) -> bool {
    match &t.kind {
        TypeRefKind::Generic(_, args) => args.iter().any(is_open),
        TypeRefKind::Dict(k, v) => is_open(k) || is_open(v),
        _ => false,
    }
}

/// A type with every missing type argument as an unknown of its own.
#[derive(Default)]
struct Opened {
    names: Vec<String>,
    /// The generic parameters that these are.
    parameters: Vec<String>,
}

impl Checker {
    /// The names of the generic parameters of `name`, if that is a generic
    /// type which needs its type arguments here.
    fn unbound_parameters(&self, name: &str) -> Option<Vec<String>> {
        // Inside the type itself its name is that of the instance.
        if self.param(name).is_some() || self.aliases.contains_key(name) || self.struct_ids.contains_key(name) {
            return None;
        }
        if let Some(Item::Struct(StructDecl { generics, .. }) | Item::Enum(EnumDecl { generics, .. })) =
            self.generic_types.get(name)
        {
            // (`InlineArray` and the like have their own names.)
            return self.nested_type_name(name).is_none().then(|| generics.iter().map(|g| g.name.clone()).collect());
        }
        let names: &[&str] = match name {
            "Array" => &["Element"],
            "Optional" => &["Wrapped"],
            "Dictionary" => &["Key", "Value"],
            _ => return None,
        };
        Some(names.iter().map(|n| n.to_string()).collect())
    }

    fn open(&self, t: &TypeRef, out: &mut Opened) -> TypeRef {
        let kind = match &t.kind {
            TypeRefKind::Name(n) if n == PLACEHOLDER => {
                let name = unknown(out.names.len());
                out.names.push(name.clone());
                out.parameters.push("_".into());
                return TypeRef { kind: TypeRefKind::Name(name), span: t.span };
            }
            TypeRefKind::Name(n) => {
                let Some(parameters) = self.unbound_parameters(n) else { return t.clone() };
                let args = parameters.into_iter().map(|p| {
                    let name = unknown(out.names.len());
                    out.names.push(name.clone());
                    out.parameters.push(p);
                    TypeRef { kind: TypeRefKind::Name(name), span: t.span }
                });
                return standins::generic(n, args.collect(), t.span);
            }
            TypeRefKind::Optional(a, forced) => TypeRefKind::Optional(Box::new(self.open(a, out)), *forced),
            TypeRefKind::Array(a) => TypeRefKind::Array(Box::new(self.open(a, out))),
            TypeRefKind::Dict(k, v) => TypeRefKind::Dict(Box::new(self.open(k, out)), Box::new(self.open(v, out))),
            TypeRefKind::Tuple(all) => {
                TypeRefKind::Tuple(all.iter().map(|(l, a)| (l.clone(), self.open(a, out))).collect())
            }
            TypeRefKind::Generic(n, args) => {
                TypeRefKind::Generic(n.clone(), args.iter().map(|a| self.open(a, out)).collect())
            }
            _ => return t.clone(),
        };
        TypeRef { kind, span: t.span }
    }

    /// `Pair<Int8, _>(a: 1, b: "x")` as `Pair(a: 1, b: "x")`, which finds the
    /// type arguments that are given in `told_arguments`. What is not of the
    /// program, `Dictionary<String, _>(...)`, is cast to the type.
    pub(super) fn partly_given(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Call { callee, .. } = &mut e.kind else { return Ok(()) };
        let Callee::Type(t) = &*callee else { return Ok(()) };
        let t = t.clone();
        let (name, args) = match &t.kind {
            TypeRefKind::Generic(n, args) => (n.clone(), args.clone()),
            TypeRefKind::Dict(k, v) => ("Dictionary".to_string(), vec![(**k).clone(), (**v).clone()]),
            _ => return Ok(()),
        };
        *callee = Callee::Name(name.clone(), t.span);
        if !self.generic_types.contains_key(&name) {
            let value = std::mem::replace(e, Expr::new(ExprKind::Nil, t.span));
            *e = value.converted(t);
            return Ok(());
        }
        let mut known = Vec::new();
        for a in &args {
            known.push(if is_open(a) { None } else { Some(self.resolve_value_type(a)?) });
        }
        self.told_arguments = Some((name, known));
        Ok(())
    }

    /// Whether `t` lacks type arguments.
    pub(super) fn is_unbound(&self, t: &TypeRef) -> bool {
        let mut found = Opened::default();
        self.open(t, &mut found);
        !found.names.is_empty()
    }

    /// Adds the type arguments that `t` lacks: those of the value `e`, whose
    /// `.member` becomes one of the type.
    pub(super) fn bind_unbound(&mut self, t: &mut TypeRef, e: &mut Expr) -> Result<()> {
        let mut unknowns = Opened::default();
        let opened = self.open(t, &mut unknowns);
        if unknowns.names.is_empty() {
            return Ok(());
        }
        let mut inner = &*t;
        while let TypeRefKind::Optional(x, _) = &inner.kind {
            inner = x;
        }
        if let TypeRefKind::Name(n) | TypeRefKind::Generic(n, _) = &inner.kind
            && !matches!(&inner.kind, TypeRefKind::Generic(_, args) if !args.iter().all(is_open))
        {
            // `.a(1)` is `G.a(1)`, and `[1, 2]` for a set `Set([1, 2])`.
            let base = || Box::new(Expr::new(ExprKind::Name(n.clone()), inner.span));
            match &mut e.kind {
                ExprKind::ImplicitMember(m, at) if self.generic_types.contains_key(n) => {
                    e.kind = ExprKind::Member(base(), std::mem::take(m), *at);
                }
                ExprKind::Call { callee, .. } if self.generic_types.contains_key(n) => {
                    if let Callee::ImplicitMember(m, at) = callee {
                        *callee = Callee::Method(base(), std::mem::take(m), *at);
                    }
                }
                ExprKind::ArrayLit(all) if n == "Set" && !all.is_empty() => {
                    let span = e.span;
                    let value = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
                    let callee = Callee::Name(n.clone(), inner.span);
                    let args = vec![Arg { label: None, value }];
                    *e = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
                }
                ExprKind::ArrayLit(all) if !all.is_empty() && self.generic_types.contains_key(n) => {
                    let given = std::mem::take(all).into_iter().map(|value| Arg { label: None, value });
                    let mut args: Vec<Arg> = given.collect();
                    args[0].label = Some("arrayLiteral".into());
                    let callee = Callee::Name(n.clone(), inner.span);
                    e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                }
                // `let ages: KeyValuePairs = ["Ann": 30]`
                ExprKind::DictLit(all)
                    if n != "Dictionary" && !all.is_empty() && self.generic_types.contains_key(n) =>
                {
                    let pair = |(k, v): (Expr, Expr)| {
                        let span = k.span;
                        let value = Expr::new(ExprKind::Tuple(vec![(None, k), (None, v)]), span);
                        Arg { label: None, value }
                    };
                    let mut args: Vec<Arg> = std::mem::take(all).into_iter().map(pair).collect();
                    args[0].label = Some("dictionaryLiteral".into());
                    let callee = Callee::Name(n.clone(), inner.span);
                    e.kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
                }
                _ => {}
            }
        }
        // `let x: Pair<Int8, _> = Pair(a: 1, b: "x")`
        if let (TypeRefKind::Generic(n, args), ExprKind::Call { callee, .. }) = (&inner.kind, &mut e.kind)
            && matches!(&*callee, Callee::Name(c, _) if c == n)
            && self.generic_types.contains_key(n)
            && args.iter().any(is_open)
            && !args.iter().all(is_open)
        {
            *callee = Callee::Type(inner.clone());
        }
        let boxed = self.boxed.clone();
        let mut found = self.value(&mut e.clone(), None)?;
        self.boxed = boxed;
        // `let b: Base = Derived()`
        let mut pattern = &opened;
        while let TypeRefKind::Optional(x, _) = &pattern.kind {
            pattern = x;
        }
        let is_optional = found.optional_inner().is_some();
        if let Some(t) = self.ancestor_like(found.optional_inner().unwrap_or(found), pattern) {
            found = if is_optional { Type::optional(t) } else { t };
        }
        let mut bound = HashMap::new();
        unify(&opened, found, &unknowns.names, &mut bound, e.span, &self.instance_args)?;
        let mut map = Vec::new();
        for (n, p) in unknowns.names.iter().zip(&unknowns.parameters) {
            let Some(t) = bound.get(n) else {
                return Err(Diagnostic::error(e.span, format!("generic parameter '{p}' could not be inferred")));
            };
            map.push((n.clone(), self.written(*t, inner.span)));
        }
        *t = standins::replaced(&opened, &map);
        Ok(())
    }
}
