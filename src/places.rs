//! The parts of an assignment's target that are evaluated: what it starts
//! at, and indices. Swift evaluates them in the order they are written, and
//! before the value.

use crate::ast::{AssignOp, BinOp, Block, Callee, Cond, Expr, ExprKind, Stmt, StmtKind, TryKind, Type};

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
