//! Calls of operator functions: `a +++ b`, and `a + b` or `a += b` where the
//! program declares a function for it.
//!
//! An operator is looked for in every type and among the global functions,
//! and chosen by the operands' types.

use super::*;

/// How well an operator function suits the operands: how many of them have
/// exactly the types it takes, and whether it is written for these types.
type Score = (usize, bool);

/// An operand of an operator.
pub(super) struct Operand {
    /// Its type, unless that depends on the operator.
    ty: Option<Type>,
    /// The operand, checked already if it can be.
    value: Expr,
}

/// Whether Swift's own operator `name` takes `operands`: a number and a
/// literal that can be one of its type.
fn is_plain(name: &str, operands: &[Operand]) -> bool {
    let [a, b] = operands else { return false };
    let fits = |x: &Operand, n: &Operand| {
        let literal = |o: &Operand| is_literal_expr(&o.value);
        let t = x.ty.filter(|t| t.is_numeric() && !literal(x));
        literal(n) && t.is_some_and(|t| t.is_float() || n.ty.is_some_and(|n| !n.is_float()))
    };
    matches!(name, "+" | "-" | "*" | "/" | "%" | "<" | ">" | "<=" | ">=" | "==" | "!=") && (fits(a, b) || fits(b, a))
}

/// Whether `e` is a call with a closure, or a member of one.
fn has_closure(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { callee, args, .. } => {
            args.iter().any(|a| matches!(a.value.kind, ExprKind::Closure(_)))
                || matches!(callee, Callee::Method(base, ..) if has_closure(base))
        }
        ExprKind::Member(base, ..) => has_closure(base),
        _ => false,
    }
}

impl Checker {
    /// Whether the program has functions of its own for the operator `name`.
    pub(super) fn has_operator(&self, name: &str, span: Span) -> bool {
        self.operator_names.contains(name) && !stdlib::is_library(span)
    }

    /// Notes the generic operators of the library's protocols, which its types
    /// get only when they are used, and those of the program's generic types,
    /// whose first instance an operand may make.
    pub(super) fn find_library_operators(&mut self, program: &Program) {
        for item in &program.items {
            let of_generic = match item {
                Item::Struct(s) if !s.generics.is_empty() => Some(&s.methods),
                Item::Enum(e) if !e.generics.is_empty() => Some(&e.methods),
                _ => None,
            };
            let own = of_generic.into_iter().flatten().filter(|m| !stdlib::is_library(m.name_span));
            self.operator_names.extend(own.filter(|m| operators::is_operator(&m.name)).map(|m| m.name.clone()));
            let Item::Extension(x) = item else { continue };
            // (Vectors take numbers as they are written, too.)
            let all = x.target == "SIMD";
            let library =
                x.methods.iter().filter(|m| stdlib::is_library(m.name_span) && (all || !m.generics.is_empty()));
            let names = library.filter(|m| operators::is_operator(&m.name)).map(|m| m.name.clone());
            self.operator_names.extend(names);
        }
    }

    /// `String.init`, or a generic function: what it takes says which it is.
    fn is_open_function(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Member(base, name, _) => name == "init" && self.may_name_type(base),
            ExprKind::Name(n) => self.generic_funcs.contains_key(n) && self.lookup(n).is_none(),
            _ => false,
        }
    }

    /// `Step { $0 * 2 }` for a generic type: the operator may say what the
    /// closure takes.
    fn makes_open(&self, e: &Expr) -> bool {
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &e.kind else { return false };
        self.generic_types.contains_key(n) && args.iter().any(|a| matches!(a.value.kind, ExprKind::Closure(_)))
    }

    /// `Vector(repeating: 2.5)` for a generic type: the operator may say
    /// what the number is.
    fn makes_of_numbers(&self, e: &Expr) -> bool {
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &e.kind else { return false };
        self.generic_types.contains_key(n) && args.iter().any(|a| is_literal_expr(&a.value))
    }

    /// Checks an operand that doesn't depend on the operator, so that trying
    /// several functions checks it once.
    fn operand(&mut self, e: &Expr) -> Result<Operand> {
        let mut x = e;
        while let ExprKind::Paren(inner) = &x.kind {
            x = inner;
        }
        let depends = is_literal_expr(x)
            || is_str_lit(x)
            || is_collection_lit(x)
            || is_implicit_member(x)
            || key_paths::is_key_path(x)
            || matches!(x.kind, ExprKind::Closure(_) | ExprKind::Nil | ExprKind::InOut(_) | ExprKind::Tuple(_))
            || self.is_open_function(x)
            || self.makes_of_numbers(x);
        let mut checked = e.clone();
        let t = match self.expr(&mut checked, None) {
            Ok(t) => t,
            Err(_) if depends || self.makes_open(x) => return Ok(Operand { ty: None, value: e.clone() }),
            // `<|> text.map { .null }`: the other operand may say of what.
            Err(d) if d.message.starts_with("cannot infer contextual base") && has_closure(x) => {
                return Ok(Operand { ty: None, value: e.clone() });
            }
            // A name or a value that is wrong whatever the operator is.
            Err(d) => return Err(d),
        };
        if t == Type::Nil {
            return Ok(Operand { ty: None, value: e.clone() });
        }
        self.instantiate_extended(t)?;
        if depends {
            return Ok(Operand { ty: Some(t), value: e.clone() });
        }
        let mut value = Expr::new(ExprKind::Checked(Box::new(checked)), e.span);
        value.ty = t;
        Ok(Operand { ty: Some(t), value })
    }

    /// Makes `e`, a call of the operator `name`, a call of the function that
    /// suits its operands. `None` when the program has none that does.
    pub(super) fn operator_call(
        &mut self,
        e: &mut Expr,
        operands: &[Operand],
        expected: Option<Type>,
    ) -> Result<Option<Type>> {
        let span = e.span;
        let ExprKind::Call { callee: Callee::Name(name, name_span), args, target } = &mut e.kind else {
            return Ok(None);
        };
        let (name, at) = (name.clone(), *name_span);
        let key = member_key(FuncKind::Static, &name);
        let mut found: Vec<FuncSig> = Vec::new();
        for (method, sig) in &self.methods {
            if method.1 == key && !self.is_forwarded(method) {
                found.push(sig.clone());
            }
        }
        for ((_, k, _), sigs) in &self.method_overloads {
            if *k == key {
                found.extend(sigs.iter().cloned());
            }
        }
        found.extend(self.funcs_named(&name).cloned());
        found.retain(|s| s.params.len() == args.len());
        // Any value can become an `AnyHashable`, but no operator does that alone.
        let hides = |t: &Type| self.is_any_hashable(*t) && operands.iter().all(|o| o.ty != Some(*t));
        found.retain(|s| !s.params.iter().any(hides));
        found.sort_by(|a, b| a.symbol.cmp(&b.symbol));
        found.dedup_by(|a, b| a.symbol == b.symbol);
        let score = |sig: &FuncSig| operands.iter().zip(&sig.params).filter(|(o, p)| o.ty == Some(**p)).count();
        let mut best: Vec<(Score, FuncSig)> = Vec::new();
        let mut errors = Vec::new();
        let add = |s: Score, sig: FuncSig, best: &mut Vec<(Score, FuncSig)>| match best.first() {
            Some((b, _)) if *b > s => {}
            Some((b, _)) if *b == s => best.push((s, sig)),
            _ => *best = vec![(s, sig)],
        };
        // (`"a" + part` is a `String`, which the library's operators of
        // `Substring` and of collections are not to change.)
        let text = operands[0].ty.filter(|t| *t == Type::String);
        for sig in found {
            let mut given = arguments(args, operands, &sig.inouts, &sig.passing);
            match self.check_args(&mut given, &sig) {
                Ok(()) => {
                    if expected
                        .or(text.filter(|_| super::stdlib::is_library(sig.decl)))
                        .is_none_or(|t| self.convertible(sig.ret, t))
                    {
                        add((score(&sig), true), sig, &mut best);
                    } else {
                        errors.push((sig, None));
                    }
                }
                Err(d) => errors.push((sig, Some(d))),
            }
        }
        // The generic ones, for which their own types must fit exactly.
        let exact = best.first().is_some_and(|(s, _)| s.0 == args.len());
        if !exact {
            for sig in self.generic_operators(&name, &key, operands, args, expected, at) {
                let mut given = arguments(args, operands, &sig.inouts, &sig.passing);
                match self.check_args(&mut given, &sig) {
                    // (One of the library's leaves room for Swift's own.)
                    Ok(())
                        if super::stdlib::is_library(sig.decl)
                            && expected.or(text).is_some_and(|t| !self.convertible(sig.ret, t)) => {}
                    Ok(()) => add((score(&sig), false), sig, &mut best),
                    Err(d) => errors.push((sig, Some(d))),
                }
            }
        }
        if best.is_empty() && errors.len() == 1 && errors[0].1.is_none() && !super::stdlib::is_library(errors[0].0.decl)
        {
            // The only one gives another type, which is for the caller to say.
            // (One of the library's leaves room for Swift's own.)
            best.push(((0, true), errors.pop().unwrap().0));
        }
        // `x * 2` is a `Double` for such an `x`, also where the program can
        // multiply one by what a number may stand for, too.
        if expected.is_none() && best.first().is_some_and(|(s, _)| s.0 < args.len()) && is_plain(shown(&name), operands)
        {
            return Ok(None);
        }
        if best.len() > 1 {
            let mut d = Diagnostic::error(at, format!("ambiguous use of operator '{}'", shown(&name)));
            for (_, c) in &best {
                d = d.with_note(format!("found candidate '{}'", c.display_typed()));
            }
            return Err(d);
        }
        let Some((_, sig)) = best.pop() else {
            // One function that nearly fits says best what is wrong.
            if let [(_, Some(d))] = errors.as_slice()
                && is_custom(&name)
            {
                return Err(d.clone());
            }
            return Ok(None);
        };
        *args = arguments(args, operands, &sig.inouts, &sig.passing);
        self.check_args(args, &sig)?;
        for a in args.iter_mut() {
            strip_checked(&mut a.value);
        }
        *target = CallTarget::Func(sig.symbol.clone());
        e.ty = sig.ret;
        e.span = span;
        Ok(Some(sig.ret))
    }

    /// The instances of generic operator functions for these operands.
    fn generic_operators(
        &mut self,
        name: &str,
        key: &str,
        operands: &[Operand],
        args: &[Arg],
        expected: Option<Type>,
        at: Span,
    ) -> Vec<FuncSig> {
        let given = |f: &FuncDecl| {
            let passing: Vec<Passing> = f.params.iter().map(|p| p.passing()).collect();
            arguments(args, operands, &[], &passing)
        };
        let mut out = Vec::new();
        let global: Vec<FuncDecl> =
            self.generics_named(name).filter(|f| f.params.len() == args.len()).cloned().collect();
        for decl in global {
            if let Ok(symbol) = self.instantiate(&decl, &given(&decl), expected, at) {
                out.push(self.all_sigs[&symbol].clone());
            }
        }
        let mut owners: Vec<StructId> = operands.iter().filter_map(|o| self.member_owner(o.ty?)).collect();
        owners.dedup();
        for id in owners {
            let keys: Vec<MethodKey> = self
                .generic_methods
                .keys()
                .filter(|(i, k, l)| *i == id && k == key && l.len() == args.len())
                .cloned()
                .collect();
            for k in keys {
                let args = given(&self.generic_methods[&k].0);
                if let Ok(Some(sig)) = self.generic_method_call(&k, &args, expected, at) {
                    out.push(sig);
                }
            }
        }
        out
    }

    /// `pattern ~= value`, as Swift's library has it: whether a range
    /// contains the value, or both are equal.
    fn pattern_match(&mut self, e: &mut Expr, pattern: Option<Type>, expected: Option<Type>) -> Result<Type> {
        let span = e.span;
        let ExprKind::Call { args, .. } = &mut e.kind else { unreachable!() };
        let value = args.pop().unwrap().value;
        let pattern_value = args.pop().unwrap().value;
        let range = pattern.and_then(|t| self.member_owner(t)).is_some_and(|id| {
            let info = self.struct_info(id);
            info.type_args.as_ref().is_some_and(|(n, _)| n.ends_with("Range") || n.starts_with("PartialRange"))
        });
        e.kind = if range {
            let args = vec![Arg { label: None, value }];
            let callee = Callee::Method(Box::new(pattern_value), "contains".into(), span);
            ExprKind::Call { callee, args, target: CallTarget::Unresolved }
        } else {
            ExprKind::Binary(BinOp::Eq, Box::new(pattern_value), Box::new(value))
        };
        self.expr(e, expected)
    }

    /// `a +++ b`: a call whose callee is an operator that the program
    /// declares.
    pub(super) fn custom_operator(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let ExprKind::Call { callee: Callee::Name(name, _), args, .. } = &e.kind else { unreachable!() };
        let name = name.clone();
        let mut natural = Vec::new();
        for a in args {
            natural.push(self.operand(&a.value)?);
        }
        if let Some(t) = self.operator_call(e, &natural, expected)? {
            return Ok(t);
        }
        if shown(&name) == "~=" && natural.len() == 2 {
            return self.pattern_match(e, natural[0].ty, expected);
        }
        if !self.operator_names.contains(&name) {
            return Err(Diagnostic::error(e.span, format!("cannot find operator '{}' in scope", shown(&name))));
        }
        Err(self.no_operator(&name, &natural, e.span))
    }

    fn no_operator(&self, name: &str, natural: &[Operand], span: Span) -> Diagnostic {
        let types: Vec<String> = natural.iter().map(|o| o.ty.map_or("_".to_string(), |t| format!("'{t}'"))).collect();
        let text = match types.as_slice() {
            [t] => format!("unary operator '{}' cannot be applied to an operand of type {t}", shown(name)),
            _ => format!("binary operator '{name}' cannot be applied to operands of type {}", types.join(" and ")),
        };
        Diagnostic::error(span, text)
    }

    /// One of Swift's own operators, for which the program has functions.
    pub(super) fn own_operation(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        match &e.kind {
            ExprKind::Unary(op, _) if self.has_operator(unary_name(*op), e.span) => self.own_unary(e, expected),
            ExprKind::Binary(op, ..) if self.has_operator(op.symbol(), e.span) => self.own_binary(e, expected),
            _ => Ok(None),
        }
    }

    /// Whether both are instances of one generic type, but not the same.
    fn are_instances(&self, a: Type, b: Type) -> bool {
        let template = |t: Type| match t {
            Type::Struct(id) | Type::Class(id) | Type::Enum(id) => {
                self.struct_info(id).type_args.as_ref().map(|(n, _)| n.as_str())
            }
            _ => None,
        };
        a != b && template(a).is_some_and(|n| template(b) == Some(n))
    }

    /// The call `e` as one that gives a `t`, if it can.
    fn made_as(&mut self, e: &Expr, t: Type) -> Option<Expr> {
        let fits =
            matches!(e.kind, ExprKind::Call { .. }) && self.expr(&mut e.clone(), Some(t)).is_ok_and(|given| given == t);
        fits.then(|| e.clone().converted(self.written(t, e.span)))
    }

    /// `a op b` with one of Swift's own operators, for which the program has
    /// functions: a call of one if it suits, or else `None`.
    pub(super) fn own_binary(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let ExprKind::Binary(op, l, r) = &mut e.kind else { return Ok(None) };
        let op = *op;
        let mut lt = self.operand(l)?;
        let mut rt = self.operand(r)?;
        // `Matrix([[0.5]]) * Matrix([[4]])`: both are `Matrix<Double>`.
        if let (Some(a), Some(b)) = (lt.ty, rt.ty)
            && self.are_instances(a, b)
        {
            if let Some(x) = self.made_as(r, a) {
                (**r, rt) = (x.clone(), self.operand(&x)?);
            } else if let Some(x) = self.made_as(l, b) {
                (**l, lt) = (x.clone(), self.operand(&x)?);
            }
        }
        let logic = matches!(op, BinOp::And | BinOp::Or);
        // `1.0 / 3` is a `Double`, not a `Decimal`.
        if is_literal_expr(l) && is_literal_expr(r) && lt.ty != rt.ty && expected.is_none_or(Type::is_numeric) {
            return Ok(None);
        }
        if let (Some(a), Some(b)) = (lt.ty, rt.ty) {
            let own = |t: Type| self.member_owner(t).is_some_and(|id| self.struct_info(id).builtin.is_none());
            // Those of `Equatable` and `Comparable` types, and the like.
            if !logic && !is_shift(op) && self.user_operator(op, a, b).is_some() {
                return Ok(None);
            }
            // Swift's own operators on its own types, unless the program has
            // one for just these types.
            if a == b && !own(a) && self.operator_func(op.symbol(), a).is_none() {
                return Ok(None);
            }
        }
        let args = vec![Arg { label: None, value: (**l).clone() }, Arg { label: None, value: (**r).clone() }];
        self.own_operator(e, op.symbol().to_string(), args, &[lt, rt], expected)
    }

    /// The same for `-a`, `!a` and `~a`.
    pub(super) fn own_unary(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Option<Type>> {
        let ExprKind::Unary(op, inner) = &e.kind else { return Ok(None) };
        let name = unary_name(*op);
        // (`-(3)` for an `Expr` that literals can be is its operator.)
        let own =
            matches!(inner.kind, ExprKind::Paren(_)) && expected.is_some_and(|t| !t.without_optionals().is_numeric());
        if is_literal_expr(inner) && !own {
            return Ok(None);
        }
        let t = self.operand(inner)?;
        let args = vec![Arg { label: None, value: (**inner).clone() }];
        self.own_operator(e, name.to_string(), args, &[t], expected)
    }

    fn own_operator(
        &mut self,
        e: &mut Expr,
        name: String,
        args: Vec<Arg>,
        operands: &[Operand],
        expected: Option<Type>,
    ) -> Result<Option<Type>> {
        let kind = ExprKind::Call { callee: Callee::Name(name, e.span), args, target: CallTarget::Unresolved };
        let mut call = Expr::new(kind, e.span);
        let t = self.operator_call(&mut call, operands, expected)?;
        if t.is_some() {
            *e = call;
        }
        Ok(t)
    }

    /// `a += b` where the program has a function `+=` that suits.
    pub(super) fn own_assignment(&mut self, target: &Expr, op: BinOp, value: &Expr) -> Result<Option<Expr>> {
        let name = format!("{}=", op.symbol());
        if !self.has_operator(&name, target.span) || matches!(target.kind, ExprKind::OptionalEval(_)) {
            return Ok(None);
        }
        let Ok(t) = self.expr(&mut target.clone(), None) else { return Ok(None) };
        let operands = [Operand { ty: Some(t), value: target.clone() }, self.operand(value)?];
        let args = vec![Arg { label: None, value: target.clone() }, Arg { label: None, value: value.clone() }];
        let span = target.span.to(args[1].value.span);
        let mut e = Expr::new(ExprKind::Nil, span);
        Ok(self.own_operator(&mut e, name, args, &operands, None)?.map(|_| e))
    }

    /// The rules for where an operator function may be, and what it takes.
    pub(super) fn operator_decl(&mut self, f: &FuncDecl, sig: &FuncSig, owner: Option<StructId>) -> Result<()> {
        // (The library's generic ones are those of `RangeReplaceableCollection`,
        // and those that it gives a type of the program are of `Numeric`.
        // Times also take seconds and intervals, and measurements numbers.)
        if owner.is_some_and(|id| self.is_forwarded(&(id, member_key(f.kind, &f.name), param_labels(f)))) {
            return Ok(());
        }
        let library = stdlib::is_library(f.name_span);
        let given = library
            && owner.is_some_and(|id| {
                let name = self.struct_info(id).name.as_str();
                matches!(name, "DispatchTime" | "DispatchWallTime" | "Int128" | "UInt128")
                    || name.starts_with("Measurement<")
                    || self.conforms_to(self.nominal_type(id), "AdditiveArithmetic")
            });
        if !operators::is_operator(&f.name) || library && f.generics.is_empty() && !given {
            return Ok(());
        }
        self.operator_names.insert(f.name.clone());
        if library {
            return Ok(());
        }
        let name = shown(&f.name);
        let error = |m: String| Err(Diagnostic::error(f.name_span, m));
        let unary = name != f.name;
        if let Some(id) = owner {
            let own = self.nominal_type(id);
            if f.kind != FuncKind::Static {
                return error(format!("operator '{name}' declared in type '{own}' must be 'static'"));
            }
            let info = self.struct_info(id);
            // Any instance of a generic type will do.
            let base = |id: StructId| {
                let info = self.struct_info(id);
                info.type_args.as_ref().map_or(info.name.clone(), |(name, _)| name.clone())
            };
            let takes = sig.params.iter().any(|p| match p {
                Type::Class(p) if self.is_subclass(id, *p) => true,
                Type::Struct(p) | Type::Class(p) | Type::Enum(p) => base(*p) == base(id),
                _ => false,
            });
            if !takes && info.builtin.is_none() {
                return error(format!("member operator '{name}' must have at least one argument of type '{own}'"));
            }
        }
        match (unary, sig.params.len()) {
            (true, 1) | (false, 2) => Ok(()),
            (true, _) => {
                let word = f.name.split(' ').next().unwrap();
                error(format!("'{word}' requires a function with one argument"))
            }
            (false, 1) => error("unary operator implementation must have a 'prefix' or 'postfix' modifier".to_string()),
            _ => error("operators must have one or two arguments".to_string()),
        }
    }
}

pub(super) fn unary_name(op: UnOp) -> &'static str {
    match op {
        UnOp::Neg => "prefix -",
        UnOp::Not => "prefix !",
        UnOp::BitNot => "prefix ~",
    }
}

/// The operator as written, without `prefix` or `postfix`.
fn shown(name: &str) -> &str {
    name.rsplit(' ').next().unwrap()
}

/// Whether `name` is an operator that Swift doesn't have.
fn is_custom(name: &str) -> bool {
    !matches!(
        name,
        "+" | "-"
            | "*"
            | "/"
            | "%"
            | "=="
            | "!="
            | "<"
            | ">"
            | "<="
            | ">="
            | "&&"
            | "||"
            | "&"
            | "|"
            | "^"
            | "<<"
            | ">>"
            | "==="
            | "!=="
            | "prefix -"
            | "prefix !"
            | "prefix ~"
    ) && !name.ends_with('=')
}

/// The operands as the arguments of a function with these `inout`
/// parameters: an operator takes `x` where a function takes `&x`.
fn arguments(args: &[Arg], operands: &[Operand], inouts: &[bool], passing: &[Passing]) -> Vec<Arg> {
    let mut out = Vec::new();
    for (i, (a, o)) in args.iter().zip(operands).enumerate() {
        let value = match inouts.get(i) {
            Some(true) => Expr::new(ExprKind::InOut(Box::new(a.value.clone())), a.value.span),
            _ if passing.get(i) == Some(&Passing::Autoclosure) => Closure::delaying(a.value.clone()),
            _ => o.value.clone(),
        };
        out.push(Arg { label: None, value });
    }
    out
}
