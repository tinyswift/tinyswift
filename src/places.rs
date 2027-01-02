//! The parts of an assignment's target that are evaluated: what it starts
//! at, and indices. Swift evaluates them in the order they are written, and
//! before the value.

use crate::ast::{AssignOp, BinOp, Block, Callee, Cond, Expr, ExprKind, InterpPart, Stmt, StmtKind, TryKind, Type};

/// Whether `e` leads to a part of something, or is a variable.
pub fn is_path(e: &Expr) -> bool {
    matches!(
        e.kind,
        ExprKind::Name(_)
            | ExprKind::SelfRef
            | ExprKind::ImplicitMember(..)
            | ExprKind::Tuple(_)
            | ExprKind::Member(..)
            | ExprKind::TupleField(..)
            | ExprKind::Paren(_)
            | ExprKind::ForceUnwrap(_)
            | ExprKind::BindOptional(_)
            | ExprKind::OptionalEval(_)
            | ExprKind::DictDefault(..)
            | ExprKind::Subscript(..)
    )
}

/// The parts of the target `e` in order. The first may be what the path
/// starts at (`true`), if that is no variable; the others are indices.
pub fn parts<'a>(e: &'a mut Expr, out: &mut Vec<(bool, &'a mut Expr)>) {
    if !is_path(e) {
        out.push((true, e));
        return;
    }
    match &mut e.kind {
        ExprKind::Member(b, ..)
        | ExprKind::TupleField(b, _)
        | ExprKind::Paren(b)
        | ExprKind::ForceUnwrap(b)
        | ExprKind::BindOptional(b)
        | ExprKind::OptionalEval(b) => parts(b, out),
        ExprKind::DictDefault(b, k, _) => {
            parts(b, out);
            out.push((false, k));
        }
        ExprKind::Subscript(b, i) => {
            parts(b, out);
            if !matches!(&i.kind, ExprKind::Tuple(_)) && !is_slice(i) {
                out.push((false, i));
                return;
            }
            match &mut i.kind {
                ExprKind::Call { args, .. } => out.extend(args.iter_mut().map(|a| (false, &mut a.value))),
                ExprKind::Tuple(all) => out.extend(all.iter_mut().map(|(_, x)| (false, x))),
                _ => {}
            }
        }
        _ => {}
    }
}

/// The part of the path `e` that is evaluated in any case: in front of its
/// first `?`.
pub fn before_chain(e: &mut Expr) -> &mut Expr {
    fn chained(e: &Expr) -> bool {
        match &e.kind {
            ExprKind::BindOptional(_) => true,
            ExprKind::Member(b, ..)
            | ExprKind::TupleField(b, _)
            | ExprKind::Paren(b)
            | ExprKind::ForceUnwrap(b)
            | ExprKind::OptionalEval(b)
            | ExprKind::Subscript(b, _)
            | ExprKind::DictDefault(b, ..) => chained(b),
            _ => false,
        }
    }
    let mut at = e;
    while chained(at) {
        at = match &mut at.kind {
            ExprKind::BindOptional(b)
            | ExprKind::Member(b, ..)
            | ExprKind::TupleField(b, _)
            | ExprKind::Paren(b)
            | ExprKind::ForceUnwrap(b)
            | ExprKind::OptionalEval(b)
            | ExprKind::Subscript(b, _)
            | ExprKind::DictDefault(b, ..) => b,
            _ => unreachable!("chained"),
        };
    }
    at
}

/// Whether the index `e` is a range that is written, such as `i..<j`.
fn is_slice(e: &Expr) -> bool {
    matches!(&e.kind, ExprKind::Call { callee: Callee::Name(n, _), .. } if n.starts_with("__tsSliceIndex"))
}

/// Whether evaluating `e` can do something: it calls more than conversions
/// of numbers.
pub fn acts(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { callee: Callee::Name(n, _), args, .. } if Type::numeric_by_name(n).is_some() => {
            args.iter().any(|a| acts(&a.value))
        }
        // (Only looking at a key path needs its context.)
        ExprKind::Call { callee: Callee::Name(n, _), .. } if n == crate::parser::KEY_PATH => false,
        ExprKind::Call { .. } => true,
        ExprKind::Closure(_) => false,
        _ => crate::sema::definite::children(e).into_iter().any(acts),
    }
}

/// `try a[f()] = g()`: what is in front covers the value, and the parts of
/// the target.
pub fn cover(target: &mut Expr, value: &mut Expr) {
    let mut marks = Vec::new();
    loop {
        match &mut target.kind {
            ExprKind::Try(TryKind::Plain, inner) => {
                marks.push(true);
                *target = std::mem::replace(inner, Expr::new(ExprKind::Nil, target.span));
            }
            ExprKind::Await(inner) => {
                marks.push(false);
                *target = std::mem::replace(inner, Expr::new(ExprKind::Nil, target.span));
            }
            _ => break,
        }
    }
    if marks.is_empty() {
        return;
    }
    let mark = |e: &mut Expr| {
        for plain in marks.iter().rev() {
            let inner = Box::new(std::mem::replace(e, Expr::new(ExprKind::Nil, e.span)));
            let span = inner.span;
            let kind = if *plain { ExprKind::Try(TryKind::Plain, inner) } else { ExprKind::Await(inner) };
            *e = Expr::new(kind, span);
        }
    };
    let mut all = Vec::new();
    parts(target, &mut all);
    all.into_iter().filter(|(_, x)| acts(x)).for_each(|(_, x)| mark(x));
    if let Some(ExprKind::DictDefault(_, _, other)) = default_in(target).map(|e| &mut e.kind)
        && acts(other)
    {
        mark(other);
    }
    mark(value);
}

/// Whether the value of an assignment says that a `try` and an `await` are in
/// front of the whole (see `cover`).
pub fn covered(value: &Expr) -> (bool, bool) {
    let (mut tries, mut awaits, mut at) = (false, false, value);
    loop {
        let inner = match &at.kind {
            ExprKind::Try(TryKind::Plain, inner) | ExprKind::Await(inner) if inner.span == at.span => inner,
            _ => return (tries, awaits),
        };
        tries |= matches!(at.kind, ExprKind::Try(..));
        awaits |= matches!(at.kind, ExprKind::Await(_));
        at = inner;
    }
}

/// The subscript with a default value on the path of the target `e`.
fn default_in(e: &mut Expr) -> Option<&mut Expr> {
    if matches!(e.kind, ExprKind::DictDefault(..)) {
        return Some(e);
    }
    match &mut e.kind {
        ExprKind::Member(b, ..)
        | ExprKind::TupleField(b, _)
        | ExprKind::Paren(b)
        | ExprKind::ForceUnwrap(b)
        | ExprKind::Subscript(b, _) => default_in(b),
        _ => None,
    }
}

/// Whether `e` makes a new value of a type, such as `Set<Int>()`.
fn makes_empty(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { callee, args, .. } => {
            args.is_empty()
                && match callee {
                    Callee::Name(n, _) => matches!(n.as_str(), "String" | "Set" | "Array" | "Dictionary"),
                    Callee::Type(_) => true,
                    _ => false,
                }
        }
        _ => false,
    }
}

fn is_call(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { .. } => true,
        ExprKind::Paren(x) | ExprKind::Try(_, x) | ExprKind::Await(x) => is_call(x),
        _ => false,
    }
}

/// The declaration of `name` with the value of `e`, which then is `name`.
fn hold(e: &mut Expr, name: String) -> Stmt {
    let span = e.span;
    let init = Some(std::mem::replace(e, Expr::new(ExprKind::Name(name.clone()), span)));
    let resolved = Type::Unknown;
    Stmt { kind: StmtKind::VarDecl { mutable: false, name, name_span: span, ty: None, init, resolved }, span }
}

/// `d[k, default: f()] += x` calls `f` only when it is needed:
/// `if d[k] == nil { d[k] = f() }; d[k]! += x`. The statements that are to
/// come first, if `target` is such a one, which then has no default.
pub fn without_default(target: &mut Expr, op: AssignOp, value: &mut Expr) -> Vec<Stmt> {
    if op == AssignOp::Assign
        && let ExprKind::DictDefault(base, key, other) = &mut target.kind
        && acts(other)
    {
        // A value takes its place.
        let nothing = || Expr::new(ExprKind::Nil, target.span);
        let (base, key) = (std::mem::replace(&mut **base, nothing()), std::mem::replace(&mut **key, nothing()));
        target.kind = ExprKind::Subscript(Box::new(base), Box::new(key));
        return Vec::new();
    }
    let Some(place) = default_in(target) else { return Vec::new() };
    let span = place.span;
    let ExprKind::DictDefault(base, key, other) = &mut place.kind else { unreachable!() };
    if !acts(other) || makes_empty(other) {
        return Vec::new();
    }
    let mut path = Vec::new();
    parts(base, &mut path);
    let mut out = Vec::new();
    for (_, x) in path {
        if acts(x) {
            let name = format!("part {} of default", out.len());
            out.push(hold(x, name));
        }
    }
    if acts(key) {
        let name = "key of default".to_string();
        out.push(hold(key, name));
    }
    // The value comes before the default.
    if acts(value) && is_call(value) {
        out.push(hold(value, "value of default".into()));
    }
    let element = Expr::new(ExprKind::Subscript(base.clone(), key.clone()), span);
    let nothing = Box::new(Expr::new(ExprKind::Nil, span));
    let missing = Expr::new(ExprKind::Binary(BinOp::Eq, Box::new(element.clone()), nothing), span);
    let other = std::mem::replace(&mut **other, Expr::new(ExprKind::Nil, span));
    let fill = StmtKind::Assign { target: element.clone(), op: AssignOp::Assign, value: other };
    let fill = Stmt { kind: fill, span };
    let conds = vec![Cond::Expr(missing)];
    out.push(Stmt { kind: StmtKind::If { conds, then: Block { stmts: vec![fill] }, els: None }, span });
    place.kind = ExprKind::ForceUnwrap(Box::new(element));
    out
}

/// Whether `e` is written out, so that nothing can change what it gives.
fn is_written(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Bool(_)
        | ExprKind::Nil
        | ExprKind::ImplicitMember(..)
        | ExprKind::Closure(_) => true,
        ExprKind::Str(parts) => parts.iter().all(|p| matches!(p, InterpPart::Lit(_))),
        ExprKind::Unary(_, x) | ExprKind::Paren(x) => is_written(x),
        ExprKind::ArrayLit(all) => all.iter().all(is_written),
        ExprKind::Tuple(all) => all.iter().all(|(l, x)| l.is_none() && is_written(x)),
        _ => false,
    }
}

/// The names in the places that `e` assigns to.
fn target_names<'a>(e: &'a Expr, names: &mut Vec<&'a str>) {
    match &e.kind {
        ExprKind::Name(n) => names.push(n),
        ExprKind::Member(base, n, _) => {
            names.push(n);
            target_names(base, names);
        }
        ExprKind::Subscript(base, _) | ExprKind::TupleField(base, _) => target_names(base, names),
        ExprKind::Tuple(all) => all.iter().for_each(|(_, x)| target_names(x, names)),
        _ => {}
    }
}

/// `.circle(r)`, which takes its type from the variable that it is for.
fn is_made(e: &Expr) -> bool {
    matches!(&e.kind, ExprKind::Call { callee: Callee::ImplicitMember(..), .. })
}

/// Gives what the call `e` of a case takes names of its own, `$part1_0` and so
/// on, unless it is the same after an assignment to one of `names`.
fn apart_arguments(e: &mut Expr, names: &[&str], part: &str, first: &mut Vec<(String, Expr)>) {
    fn stays(e: &Expr, names: &[&str]) -> bool {
        match &e.kind {
            ExprKind::Name(n) => !names.contains(&n.as_str()),
            ExprKind::Member(base, n, _) => !names.contains(&n.as_str()) && stays(base, names),
            ExprKind::SelfRef => true,
            _ => is_written(e),
        }
    }
    let ExprKind::Call { args, .. } = &mut e.kind else { return };
    for (i, a) in args.iter_mut().enumerate() {
        let name = format!("{part}_{i}");
        if is_made(&a.value) {
            apart_arguments(&mut a.value, names, &name, first);
        } else if !stays(&a.value, names) {
            let named = Expr::new(ExprKind::Name(name.clone()), a.value.span);
            first.push((name, std::mem::replace(&mut a.value, named)));
        }
    }
}

/// The statements that `(a, _, b) = (1, f(), x)` stands for, where a part of
/// the value takes its type from the variable that it is for, or a part is
/// not wanted: `let $part1 = f(); let $part2 = x; a = 1; b = $part2`.
pub fn apart(target: &Expr, value: &Expr) -> Option<Vec<Stmt>> {
    let ExprKind::Tuple(to) = &target.kind else { return None };
    let ignored = |e: &Expr| matches!(&e.kind, ExprKind::Name(n) if n == "_");
    if to.iter().any(|(l, _)| l.is_some()) {
        return None;
    }
    let from = match &value.kind {
        ExprKind::Tuple(all) if all.len() == to.len() && all.iter().all(|(l, _)| l.is_none()) => Some(all),
        _ => None,
    };
    let mut names = Vec::new();
    to.iter().for_each(|(_, t)| target_names(t, &mut names));
    let is_written = |v: &Expr| is_written(v) || is_made(v);
    let skips = to.iter().any(|(_, t)| ignored(t));
    if !skips && !from.is_some_and(|all| all.iter().any(|(_, v)| is_written(v))) {
        return None;
    }
    let part = |i: usize| format!("$part{i}");
    let stmt = |kind| Stmt { kind, span: target.span.to(value.span) };
    let mut first = Vec::new();
    let mut then = Vec::new();
    for (i, (_, t)) in to.iter().enumerate() {
        let mut written = from.map(|all| &all[i].1).filter(|v| is_written(v)).cloned();
        let mut held = Vec::new();
        match (from, &mut written) {
            (Some(all), None) => held.push((part(i), all[i].1.clone())),
            (_, Some(made)) => apart_arguments(made, &names, &part(i), &mut held),
            _ => {}
        }
        for (name, init) in held {
            first.push(stmt(StmtKind::VarDecl {
                mutable: false,
                name,
                name_span: init.span,
                ty: None,
                init: Some(init),
                resolved: Type::Unknown,
            }));
        }
        if !ignored(t) {
            let value = written.unwrap_or_else(|| Expr::new(ExprKind::Name(part(i)), value.span));
            then.push(stmt(match apart(t, &value) {
                Some(stmts) => StmtKind::Block(Block { stmts }),
                None => StmtKind::Assign { target: t.clone(), op: AssignOp::Assign, value },
            }));
        }
    }
    if from.is_none() {
        let names = to.iter().enumerate().map(|(i, (_, t))| (!ignored(t)).then(|| (part(i), t.span))).collect();
        first.push(stmt(StmtKind::TupleDecl { mutable: false, names, init: value.clone(), types: Vec::new() }));
    }
    first.extend(then);
    Some(first)
}
