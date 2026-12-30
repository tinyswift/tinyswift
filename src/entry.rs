//! `@main`: the program calls the static method `main` of the type.

use crate::ast::*;
use crate::diag::{Diagnostic, Result};

/// Adds the call to `program`, if a type is marked.
pub fn add(program: &mut Program) -> Result<()> {
    let Some(&at) = program.mains.first() else { return Ok(()) };
    if let Some(&other) = program.mains.get(1) {
        return Err(Diagnostic::error(other, "'main' attribute can only apply to one type in a module"));
    }
    // The type that follows the attribute.
    let types = program.items.iter().filter_map(|i| match i {
        Item::Struct(s) => Some((&s.name, s.name_span, !s.generics.is_empty())),
        Item::Enum(e) => Some((&e.name, e.name_span, !e.generics.is_empty())),
        _ => None,
    });
    let marked = types.filter(|(_, s, _)| s.start > at.start).min_by_key(|(_, s, _)| s.start);
    let Some((name, span, generic)) = marked.map(|(n, s, g)| (n.clone(), s, g)) else {
        return Err(Diagnostic::error(at, "'@main' attribute cannot be applied to this declaration"));
    };
    if generic {
        return Err(Diagnostic::error(at, "generic 'main' types are not supported"));
    }
    if program.items.iter().any(|i| matches!(i, Item::Stmt(s) if !declares(s))) {
        let text = "'main' attribute cannot be used in a module that contains top-level code";
        return Err(Diagnostic::error(at, text));
    }
    let Some(main) = main_of(program, &name) else {
        let text = format!(
            "'{}' is annotated with '@main' and must provide a main static function of type () -> Void, () throws -> Void, () async -> Void, or () async throws -> Void",
            crate::modules::plain(&name)
        );
        return Err(Diagnostic::error(span, text));
    };
    let (throws, is_async) = (main.throws.is_some(), main.is_async);
    let receiver = Box::new(Expr::new(ExprKind::Name(name), span));
    let callee = Callee::Method(receiver, "main".into(), span);
    let mut call = Expr::new(ExprKind::Call { callee, args: Vec::new(), target: CallTarget::Unresolved }, span);
    if is_async {
        call = Expr::new(ExprKind::Await(Box::new(call)), span);
    }
    if throws {
        call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
    }
    program.items.push(Item::Stmt(Stmt { kind: StmtKind::Expr(call), span }));
    Ok(())
}

fn declares(s: &Stmt) -> bool {
    matches!(s.kind, StmtKind::VarDecl { .. } | StmtKind::TupleDecl { .. })
}

/// The `main()` of the type `name`: its own, or one that it gets from a
/// superclass or a protocol.
fn main_of<'a>(program: &'a Program, name: &str) -> Option<&'a FuncDecl> {
    let is_main = |f: &&FuncDecl| f.name == "main" && f.kind == FuncKind::Static && f.params.is_empty();
    let mut names = vec![name.to_string()];
    let mut next = 0;
    while next < names.len() {
        for item in &program.items {
            let (n, methods, above) = match item {
                Item::Struct(s) => (&s.name, &s.methods[..], [s.superclass.as_slice(), &s.conforms].concat()),
                Item::Enum(e) => (&e.name, &e.methods[..], e.conforms.clone()),
                Item::Extension(e) => (&e.target, &e.methods[..], e.conforms.clone()),
                Item::Protocol(p) => (&p.name, &[][..], p.parents.clone()),
                _ => continue,
            };
            if *n != names[next] {
                continue;
            }
            if let Some(f) = methods.iter().find(is_main) {
                return Some(f);
            }
            for (n, _) in above {
                if !names.contains(&n) {
                    names.push(n);
                }
            }
        }
        next += 1;
    }
    None
}
