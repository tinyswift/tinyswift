//! `let double = { $0 * 2 }`: the literals that a closure's parameters meet
//! in its only expression say their types, where nothing else does.

use crate::ast::{BinOp, Expr, ExprKind, InterpPart, StmtKind, TypeRef, TypeRefKind};

/// What a tree of operators holds: its parameters, and whether it has other
/// values than those and literals.
#[derive(Default)]
struct Tree {
    params: Vec<usize>,
    literal: Option<&'static str>,
    other: bool,
}

/// What the parameters of the closure `e` are called, if it has some and none
/// of them has a type.
pub fn untyped(e: &Expr) -> Option<Vec<String>> {
    let ExprKind::Closure(c) = &e.kind else { return None };
    if c.implicit_params {
        return (c.used_params > 0).then(|| (0..c.used_params).map(|i| format!("${i}")).collect());
    }
    let open = !c.params.is_empty() && c.params.iter().all(|p| p.1.is_none());
    open.then(|| c.params.iter().map(|p| p.0.clone()).collect())
}

/// Writes the types of the parameters of `e`, a closure without any.
pub fn write(e: &mut Expr, names: Vec<String>, types: Vec<TypeRef>) {
    let span = e.span;
    let ExprKind::Closure(c) = &mut e.kind else { return };
    if c.implicit_params {
        c.implicit_params = false;
        c.params = names.into_iter().zip(types).map(|(n, t)| (n, Some(t), span)).collect();
    } else {
        for (p, t) in c.params.iter_mut().zip(types) {
            p.1 = Some(t);
        }
    }
}

/// Finds the types of the parameters of `e` in its literals.
pub fn infer(e: &mut Expr) {
    let Some(names) = untyped(e) else { return };
    let ExprKind::Closure(c) = &e.kind else { return };
    let mut types = vec![None; names.len()];
    let [s] = &c.body.stmts[..] else { return };
    match &s.kind {
        StmtKind::Expr(x) | StmtKind::Return(Some(x)) => visit(x, &names, &mut types),
        _ => return,
    }
    let Some(types) = types.into_iter().collect::<Option<Vec<&str>>>() else { return };
    let named = |t: &str| TypeRef { kind: TypeRefKind::Name(t.to_string()), span: e.span };
    let types = types.into_iter().map(named).collect();
    write(e, names, types);
}

/// Whether both sides of an operator have the same type.
fn joins(op: BinOp) -> bool {
    use BinOp::*;
    matches!(op, Add | Sub | Mul | Div | Rem | Eq | Ne | Lt | Le | Gt | Ge)
}

fn visit(e: &Expr, names: &[String], types: &mut [Option<&'static str>]) {
    match &e.kind {
        ExprKind::Binary(op, ..) if joins(*op) => {
            let mut tree = Tree::default();
            gather(e, names, types, &mut tree);
            if let (Some(t), false) = (tree.literal, tree.other) {
                for i in tree.params {
                    types[i] = types[i].or(Some(t));
                }
            }
        }
        ExprKind::Binary(_, a, b) | ExprKind::Coalesce(a, b) => {
            visit(a, names, types);
            visit(b, names, types);
        }
        ExprKind::Unary(_, a) | ExprKind::Paren(a) => visit(a, names, types),
        ExprKind::Ternary(a, b, c) => {
            for x in [a, b, c] {
                visit(x, names, types);
            }
        }
        ExprKind::Str(parts) => {
            for p in parts {
                if let InterpPart::Expr(x) = p {
                    visit(x, names, types);
                }
            }
        }
        ExprKind::Call { args, .. } => {
            for a in args {
                visit(&a.value, names, types);
            }
        }
        ExprKind::Tuple(items) => {
            for (_, x) in items {
                visit(x, names, types);
            }
        }
        ExprKind::ArrayLit(items) => {
            for x in items {
                visit(x, names, types);
            }
        }
        _ => {}
    }
}

fn gather(e: &Expr, names: &[String], types: &mut [Option<&'static str>], tree: &mut Tree) {
    match &e.kind {
        ExprKind::Binary(op, a, b) if joins(*op) => {
            gather(a, names, types, tree);
            gather(b, names, types, tree);
        }
        ExprKind::Unary(_, a) | ExprKind::Paren(a) => gather(a, names, types, tree),
        ExprKind::Int(_) => tree.literal = tree.literal.or(Some("Int")),
        ExprKind::Float(_) => tree.literal = Some("Double"),
        ExprKind::Str(_) => {
            tree.literal = Some("String");
            visit(e, names, types);
        }
        ExprKind::Name(n) => match names.iter().position(|p| p == n) {
            Some(i) => tree.params.push(i),
            None => tree.other = true,
        },
        _ => {
            tree.other = true;
            visit(e, names, types);
        }
    }
}
