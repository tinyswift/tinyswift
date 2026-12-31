//! What an empty literal that a closure fills is a value of.
//!
//! In `words.reduce(into: [:]) { $0[$1, default: 0] += 1 }` nothing but the
//! closure says that `[:]` is a `[String: Int]`. The first statement that
//! puts something into the closure's first parameter does: a copy of the
//! closure that returns the key and the value there has their types.

use super::*;

impl Checker {
    /// The type of the empty literal `lit` that is passed for a parameter
    /// `R` next to `closure`, whose type is `takes`: `(inout R, E) -> Void`,
    /// where the `R` is not known.
    pub(super) fn filled_literal(&mut self, lit: &Expr, closure: &Expr, takes: Type) -> Option<Type> {
        let ExprKind::Closure(c) = &closure.kind else { return None };
        let (params, _) = takes.func_parts()?;
        if params.len() < 2 || params[1..].iter().any(|t| has_unknown(*t)) {
            return None;
        }
        let name = c.params.first().map_or("$0", |p| p.0.as_str());
        let dict = matches!(lit.kind, ExprKind::DictLit(_));
        let mut probe = c.clone();
        if !cut(&mut probe.body, name, dict) {
            return None;
        }
        probe.ret = None;
        let mut types = params.to_vec();
        types[0] = Type::Int;
        let mut probe = Expr::new(ExprKind::Closure(probe), closure.span);
        let saved_boxed = self.boxed.clone();
        self.nonescaping_arg = true;
        let t = self.expr(&mut probe, Some(Type::func(types, Type::Unknown)));
        self.nonescaping_arg = false;
        self.boxed = saved_boxed;
        let (_, ret) = t.ok()?.func_parts()?;
        if !dict {
            return ret.array_elem().is_some().then_some(ret);
        }
        let parts = ret.tuple_elems()?;
        let [(_, k), (_, v)] = parts.as_slice() else { return None };
        let v = v.array_elem()?;
        self.is_hashable(*k).then(|| Type::dict(*k, v))
    }
}

/// Ends `body` with the first statement that puts something into `name`,
/// which becomes a `return` of `(key, [value])` or `[element]`.
fn cut(body: &mut Block, name: &str, dict: bool) -> bool {
    for i in 0..body.stmts.len() {
        let span = body.stmts[i].span;
        if let Some(e) = told(&body.stmts[i], name, dict) {
            body.stmts[i].kind = StmtKind::Return(Some(e));
            body.stmts.truncate(i + 1);
            return true;
        }
        let inside = match &mut body.stmts[i].kind {
            StmtKind::If { then, els, .. } => {
                if cut(then, name, dict) {
                    *els = None;
                    true
                } else if els.as_mut().is_some_and(|b| cut(b, name, dict)) {
                    then.stmts.clear();
                    true
                } else {
                    false
                }
            }
            StmtKind::ForEach { body, .. } | StmtKind::ForRange { body, .. } | StmtKind::While { body, .. } => {
                cut(body, name, dict)
            }
            StmtKind::Block(b) => cut(b, name, dict),
            _ => false,
        };
        if inside {
            body.stmts.truncate(i + 1);
            let call = ExprKind::Call {
                callee: Callee::Name("fatalError".into(), span),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            };
            body.stmts.push(Stmt { kind: StmtKind::Expr(Expr::new(call, span)), ..body.stmts[i].clone() });
            return true;
        }
    }
    false
}

/// What the statement `s` puts into `name`.
fn told(s: &Stmt, name: &str, dict: bool) -> Option<Expr> {
    let is_name = |e: &Expr| matches!(&e.kind, ExprKind::Name(n) if n == name);
    let list = |all: Vec<Expr>| Expr::new(ExprKind::ArrayLit(all), s.span);
    let pair = |k: &Expr, v: Vec<Expr>| Expr::new(ExprKind::Tuple(vec![(None, k.clone()), (None, list(v))]), s.span);
    match &s.kind {
        // `$0[key] = value`
        StmtKind::Assign { target, op: AssignOp::Assign, value } if dict => match &target.kind {
            ExprKind::Subscript(base, k) if is_name(base) => Some(pair(k, vec![value.clone()])),
            ExprKind::DictDefault(base, k, d) if is_name(base) => Some(pair(k, defaulted(d, value.clone()))),
            _ => None,
        },
        // `$0[key, default: 0] += value`
        StmtKind::Assign { target, value, .. } if dict => match &target.kind {
            ExprKind::DictDefault(base, k, d) if is_name(base) => Some(pair(k, defaulted(d, value.clone()))),
            _ => None,
        },
        // `$0 += values`
        StmtKind::Assign { target, value, op } if is_name(target) && *op != AssignOp::Assign => Some(value.clone()),
        StmtKind::Expr(e) => {
            let ExprKind::Call { callee: Callee::Method(base, m, _), args, .. } = &e.kind else { return None };
            let added = match (m.as_str(), args.as_slice()) {
                ("append", [a]) if a.label.is_none() => list(vec![a.value.clone()]),
                ("append", [a]) if a.label.as_deref() == Some("contentsOf") => a.value.clone(),
                ("insert", [a, _]) if a.label.is_none() => list(vec![a.value.clone()]),
                _ => list(Vec::new()),
            };
            match &base.kind {
                // `$0[key, default: []].append(value)`
                ExprKind::DictDefault(base, k, d) if dict && is_name(base) => Some(pair(k, defaulted(d, added))),
                ExprKind::Name(n) if n == name && !dict && !is_empty_literal(&added) => Some(added),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The values that tell the type of a dictionary's: its default, and, if
/// that is a literal, `more`.
fn defaulted(d: &Expr, more: Expr) -> Vec<Expr> {
    let literal = is_literal_expr(d) || is_empty_literal(d) || is_str_lit(d);
    if literal && !is_empty_literal(&more) { vec![d.clone(), more] } else { vec![d.clone()] }
}
