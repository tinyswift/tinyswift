//! Default arguments that name a type parameter: `func make<T>(_ type:
//! T.Type = T.self) -> T`. A call that leaves such an argument out can't
//! write it itself, as it doesn't know a `T`. So the function gets another
//! version without the parameter, which passes the value on:
//! `func make<T>() -> T { make(T.self) }`.

use super::*;

/// Functions with more of these parameters keep them as they are.
const MOST: usize = 3;

/// Makes these versions of the functions of `program`.
pub(super) fn split(program: &mut Program) {
    let names = |all: &[GenericParam]| all.iter().map(|g| g.name.clone()).collect::<Vec<String>>();
    let mut types: HashMap<String, Vec<String>> = HashMap::new();
    for (n, all) in [
        ("Array", &["Element"][..]),
        ("Set", &["Element"]),
        ("Dictionary", &["Key", "Value"]),
        ("Optional", &["Wrapped"]),
    ] {
        types.insert(n.into(), all.iter().map(|n| n.to_string()).collect());
    }
    for item in &program.items {
        match item {
            Item::Struct(s) if !s.generics.is_empty() => types.insert(s.name.clone(), names(&s.generics)),
            Item::Enum(e) if !e.generics.is_empty() => types.insert(e.name.clone(), names(&e.generics)),
            _ => None,
        };
    }
    let mut made = Vec::new();
    for item in &mut program.items {
        let (methods, owner) = match item {
            Item::Func(f) => {
                made.extend(versions(f, &[]).into_iter().map(Item::Func));
                continue;
            }
            Item::Struct(s) => (&mut s.methods, &s.name),
            Item::Enum(e) => (&mut e.methods, &e.name),
            Item::Extension(e) => (&mut e.methods, &e.target),
            _ => continue,
        };
        let around = types.get(owner).map_or(&[][..], |a| a);
        let more: Vec<FuncDecl> = methods.iter_mut().flat_map(|m| versions(m, around)).collect();
        methods.extend(more);
    }
    program.items.extend(made);
}

/// The versions of `f`, whose own parameters lose the default values that
/// name one of its type parameters or of those `around` it.
fn versions(f: &mut FuncDecl, around: &[String]) -> Vec<FuncDecl> {
    let mut names = around.to_vec();
    names.extend(f.generics.iter().map(|g| g.name.clone()));
    let names_one = |p: &Param| p.default.as_ref().is_some_and(|d| names_type(d, &names));
    let found: Vec<usize> = (0..f.params.len()).filter(|i| names_one(&f.params[*i])).collect();
    if found.is_empty() || found.len() > MOST || f.is_override || f.params.iter().any(|p| p.variadic) {
        return Vec::new();
    }
    let values: Vec<Option<Expr>> = found.iter().map(|i| f.params[*i].default.take()).collect();
    (1..1usize << found.len())
        .map(|left_out| {
            let value = |i: usize| {
                let k = found.iter().position(|j| *j == i)?;
                if left_out & (1 << k) != 0 { values[k].clone() } else { None }
            };
            let mut g = f.clone();
            let span = f.name_span;
            let pass = |(i, p): (usize, &Param)| {
                let given = || {
                    let name = Expr::new(ExprKind::Name(p.name.clone()), span);
                    if p.inout { Expr::new(ExprKind::InOut(Box::new(name)), span) } else { name }
                };
                Arg { label: p.label.clone(), value: value(i).unwrap_or_else(given) }
            };
            let args = f.params.iter().enumerate().map(pass).collect();
            let is_init = f.kind == FuncKind::Init;
            let callee = if is_init {
                Callee::Method(Box::new(Expr::new(ExprKind::SelfRef, span)), "init".into(), span)
            } else {
                Callee::Name(f.name.clone(), span)
            };
            let mut call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, span);
            if f.is_async {
                call = Expr::new(ExprKind::Await(Box::new(call)), span);
            }
            if f.throws.is_some() {
                call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
            }
            g.body = Block { stmts: vec![Stmt { kind: StmtKind::Expr(call), span }] };
            let mut i = 0;
            g.params.retain(|_| {
                i += 1;
                value(i - 1).is_none()
            });
            g
        })
        // (`T` of `func size<T>(of: T.Type = T.self) -> Int` has to be told.)
        .filter(|g| {
            let types = standins::signature(g);
            g.generics.iter().all(|p| types.iter().any(|t| standins::mentions(t, &p.name)))
        })
        .collect()
}

/// Whether `e` names one of the types `names`.
fn names_type(e: &Expr, names: &[String]) -> bool {
    let within = |t: &TypeRef| names.iter().any(|n| standins::mentions(t, n));
    let here = match &e.kind {
        ExprKind::Name(n) => names.contains(n),
        ExprKind::TypeExpr(t) | ExprKind::Cast { ty: t, .. } => within(t),
        ExprKind::Call { callee: Callee::Name(n, _), .. } => names.contains(n),
        ExprKind::Call { callee: Callee::Type(t), .. } => within(t),
        _ => false,
    };
    here || definite::children(e).into_iter().any(|x| names_type(x, names))
}
