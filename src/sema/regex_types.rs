//! The outputs of the regular expressions that RegexBuilder makes of parts
//! (`regex_builder.swift`). Swift has a declaration for each number of
//! captures; here `__RegexTypes<A, B>.Joined` and the like name the type
//! for all of them, and `__tsRegexTuple` makes a value of it.

use super::*;

/// What a part gives without its captures, and the types of those.
fn parts(output: Type) -> (Type, Vec<Type>) {
    match output.tuple_elems() {
        // (`Void` is the empty tuple.)
        Some(all) if all.len() > 1 => (all[0].1, all[1..].iter().map(|e| e.1).collect()),
        _ => (output, Vec::new()),
    }
}

/// The type of `whole` and these captures.
fn output(whole: Type, captures: Vec<Type>) -> Type {
    if captures.is_empty() {
        return whole;
    }
    Type::tuple([whole].into_iter().chain(captures).map(|t| (None, t)).collect())
}

impl Checker {
    /// The type `__RegexTypes<A, B>.member`.
    pub(super) fn regex_type(&mut self, base: Type, member: &str) -> Result<Option<Type>> {
        let Type::Struct(id) = base else { return Ok(None) };
        let (a, b) = match &self.struct_info(id).type_args {
            Some((name, args)) if name == "__RegexTypes" => (args[0], args[1]),
            _ => return Ok(None),
        };
        let maybe = |all: Vec<Type>| all.into_iter().map(Type::optional).collect::<Vec<_>>();
        let named = TypeRefKind::Name("Substring".into());
        let text = self.resolve_type(&TypeRef { kind: named, span: Span::default() })?;
        let ((whole, first), (_, second)) = (parts(a), parts(b));
        Ok(match member {
            "Joined" => Some(output(text, [first, second].concat())),
            "JoinedOptional" => Some(output(text, [first, maybe(second)].concat())),
            "Optionals" => Some(output(text, maybe(first))),
            "Captured" => Some(output(text, [vec![a], second].concat())),
            "Whole" => Some(whole),
            _ => None,
        })
    }

    /// `Capture { ... }`: checks what is in it, once, and makes `Capture(x)`
    /// of it. (Choosing between functions checks the arguments of each.)
    pub(super) fn rewrite_regex_content(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind else { return Ok(()) };
        let of_library = |f: &FuncDecl| f.name == *n && stdlib::is_library(f.name_span);
        if !crate::regex::CONTENT_TAKERS.contains(&n.as_str())
            || !self.generic_funcs.contains_key("__regexContent")
            || !self.generic_funcs.get(n).is_some_and(|all| all.iter().any(of_library))
        {
            return Ok(());
        }
        let content = |a: &&mut Arg| a.label.is_none() && matches!(a.value.kind, ExprKind::Closure(_));
        let Some(arg) = args.iter_mut().find(content) else { return Ok(()) };
        let span = arg.value.span;
        let new = |kind| Expr::new(kind, span);
        let closure = std::mem::replace(&mut arg.value, new(ExprKind::Nil));
        let mut call = new(ExprKind::Call {
            callee: Callee::Name("__regexContent".into(), span),
            args: vec![Arg { label: None, value: closure }],
            target: CallTarget::Unresolved,
        });
        let t = self.expr(&mut call, None)?;
        arg.value = new(ExprKind::Checked(Box::new(call)));
        arg.value.ty = t;
        Ok(())
    }

    /// `__tsRegexTuple(w, x, y)`: the tuple `(w, x!.1, y == nil ? nil :
    /// y!.1)`, where those that `expected` says may be missing can be.
    pub(super) fn rewrite_regex_tuple(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<()> {
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &e.kind else { return Ok(()) };
        if n != "__tsRegexTuple" {
            return Ok(());
        }
        let at = e.span;
        let new = |kind| Expr::new(kind, at);
        let wanted = expected.and_then(|t| t.tuple_elems()).unwrap_or_default();
        let mut out: Vec<Expr> = Vec::new();
        for (k, arg) in args.iter().enumerate() {
            if k == 0 && arg.label.is_none() || arg.label.as_deref() == Some("value") {
                out.push(arg.value.clone());
                continue;
            }
            let t = self.expr(&mut arg.value.clone(), None)?;
            let captures = parts(t.optional_inner().unwrap_or(t)).1.len();
            let forced = || new(ExprKind::ForceUnwrap(Box::new(arg.value.clone())));
            let field = |k: usize| new(ExprKind::TupleField(Box::new(forced()), k));
            if arg.label.is_some() {
                out.push(if captures == 0 { forced() } else { field(0) });
                continue;
            }
            for k in 1..=captures {
                let optional = wanted.get(out.len()).is_some_and(|t| t.1.optional_inner().is_some());
                if !optional {
                    out.push(field(k));
                    continue;
                }
                let nil = || Box::new(new(ExprKind::Nil));
                let missing = new(ExprKind::Binary(BinOp::Eq, Box::new(arg.value.clone()), nil()));
                out.push(new(ExprKind::Ternary(Box::new(missing), nil(), Box::new(field(k)))));
            }
        }
        *e = match out.len() {
            1 => out.pop().unwrap(),
            _ => new(ExprKind::Tuple(out.into_iter().map(|x| (None, x)).collect())),
        };
        Ok(())
    }
}
