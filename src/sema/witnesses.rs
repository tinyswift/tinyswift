//! `func == (a: S, b: S) -> Bool` outside of the type `S` meets what
//! `Equatable` asks of it, as an operator declared in `S` does. So global
//! comparisons of one type become static functions of that type, before
//! anything else is checked, and so do the operators that the program's own
//! protocols ask for. Those of a generic type, as in `func == <T>(a: G<T>,
//! b: G<T>)`, are called by one in an extension of it. As
//! selfhost/witnesses.swift.

use super::{standins, stdlib};
use crate::ast::{
    Arg, AssocReq, Block, CallTarget, Callee, Expr, ExprKind, ExtensionDecl, FuncDecl, FuncKind, GenericParam, Item,
    Program, Requirement, RequirementKind, Stmt, StmtKind, TypeRef, TypeRefKind,
};
use crate::operators;

/// The comparisons that protocols of the library ask for.
const COMPARISONS: [&str; 5] = ["==", "<", ">", "<=", ">="];

/// The type `f` compares, if it is such an operator.
fn compared(f: &FuncDecl) -> Option<&str> {
    if !COMPARISONS.contains(&f.name.as_str()) || !f.generics.is_empty() || f.is_async || f.throws.is_some() {
        return None;
    }
    let [a, b] = &f.params[..] else { return None };
    match (&a.ty.kind, &b.ty.kind) {
        (TypeRefKind::Name(x), TypeRefKind::Name(y)) if x == y && !a.inout && !b.inout => Some(x),
        _ => None,
    }
}

/// The type that gets the operator `f`, which a protocol of the program asks
/// for under its name.
fn asked<'a>(f: &'a FuncDecl, operators: &[String]) -> Option<&'a str> {
    if !operators.contains(&f.name) || !f.generics.is_empty() {
        return None;
    }
    f.params.iter().find_map(|p| if let TypeRefKind::Name(x) = &p.ty.kind { Some(x.as_str()) } else { None })
}

/// The operators that the protocols of the program ask for.
fn operators_asked(program: &Program) -> Vec<String> {
    let protocols = program.items.iter().filter_map(|i| match i {
        Item::Protocol(p) if !stdlib::is_library(p.name_span) => Some(p),
        _ => None,
    });
    let all =
        protocols.flat_map(|p| &p.funcs).filter(|f| f.kind == FuncKind::Static && operators::is_operator(&f.name));
    all.map(|f| f.name.clone()).collect()
}

/// The generic type whose values `f` takes with the parameters of `f` as its
/// type arguments, and their names in the order of its parameters.
fn generic_operand(f: &FuncDecl) -> Option<(&str, Vec<&str>)> {
    f.params.iter().find_map(|p| {
        let TypeRefKind::Generic(name, args) = &p.ty.kind else { return None };
        let mut names = Vec::new();
        for a in args {
            let TypeRefKind::Name(n) = &a.kind else { return None };
            if names.contains(&n.as_str()) || !f.generics.iter().any(|g| g.name == *n) {
                return None;
            }
            names.push(n.as_str());
        }
        (names.len() == f.generics.len()).then_some((name.as_str(), names))
    })
}

/// What the parameter `g` of a function asks for, as that of a type with the
/// name `name`.
fn requirements(g: &GenericParam, name: &str, map: &[(String, TypeRef)]) -> Vec<Requirement> {
    let new = |member, kind| Requirement { name: name.to_string(), span: g.span, member, kind };
    let mut out = Vec::new();
    if !g.constraints.is_empty() {
        out.push(new(None, RequirementKind::Conforms(g.constraints.clone())));
    }
    for r in &g.assoc_reqs {
        let member = |m: &str, at| (!m.is_empty()).then(|| (m.to_string(), at));
        out.push(match r {
            AssocReq::Conforms(m, at, all) => new(member(m, *at), RequirementKind::Conforms(all.clone())),
            AssocReq::Same(m, at, t) => new(member(m, *at), RequirementKind::Same(standins::replaced(t, map))),
            AssocReq::Inherits(m, at, t) => new(member(m, *at), RequirementKind::Inherits(standins::replaced(t, map))),
        });
    }
    out
}

/// The extension of the generic type `t` with an operator that calls `f`,
/// which gets the name `hidden`. The parameters of the type are `own`.
fn forwarding(f: &mut FuncDecl, t: &str, names: &[String], own: &[String], hidden: String) -> ExtensionDecl {
    let map: Vec<(String, TypeRef)> = names
        .iter()
        .zip(own)
        .map(|(n, o)| (n.clone(), TypeRef { kind: TypeRefKind::Name(o.clone()), span: f.name_span }))
        .collect();
    let mut method = f.clone();
    f.name = hidden;
    method.kind = FuncKind::Static;
    method.generics = Vec::new();
    let mut args = Vec::new();
    for p in &mut method.params {
        p.ty = standins::replaced(&p.ty, &map);
        let value = Expr::new(ExprKind::Name(p.name.clone()), p.span);
        let value = if p.inout { Expr::new(ExprKind::InOut(Box::new(value)), p.span) } else { value };
        args.push(Arg { label: p.label.clone(), value });
    }
    method.ret = method.ret.as_ref().map(|r| standins::replaced(r, &map));
    let callee = Callee::Name(f.name.clone(), f.name_span);
    let call = Expr::new(ExprKind::Call { callee, args, target: CallTarget::Unresolved }, f.name_span);
    let kind = if f.ret.is_some() { StmtKind::Return(Some(call)) } else { StmtKind::Expr(call) };
    method.body = Block { stmts: vec![Stmt { kind, span: f.name_span }] };
    let requires = f.generics.iter().flat_map(|g| {
        let k = names.iter().position(|n| *n == g.name).unwrap();
        requirements(g, &own[k], &map)
    });
    ExtensionDecl {
        target: t.to_string(),
        target_span: f.name_span,
        conforms: Vec::new(),
        copyable_where: None,
        requires: requires.collect(),
        arguments: None,
        fields: Vec::new(),
        methods: vec![method],
        statics: Vec::new(),
    }
}

/// Operators of generic types, which protocols ask for.
fn adopt_generic(items: &mut Vec<Item>, operators: &[String]) {
    let mut made = Vec::new();
    for k in 0..items.len() {
        let Item::Func(f) = &items[k] else { continue };
        let wanted = COMPARISONS.contains(&f.name.as_str()) || operators.contains(&f.name);
        if !wanted || f.generics.is_empty() || f.is_async || f.throws.is_some() || stdlib::is_library(f.name_span) {
            continue;
        }
        let Some((t, names)) = generic_operand(f) else { continue };
        let own = items.iter().find_map(|i| match i {
            Item::Struct(s) if s.name == t => Some(&s.generics),
            Item::Enum(e) if e.name == t => Some(&e.generics),
            _ => None,
        });
        let declared = items.iter().any(|i| match i {
            Item::Struct(s) => s.name == t && declares(&s.methods, &f.name),
            Item::Enum(e) => e.name == t && declares(&e.methods, &f.name),
            Item::Extension(x) => x.target == t && declares(&x.methods, &f.name),
            _ => false,
        });
        let Some(own) = own.filter(|o| o.len() == names.len() && !declared) else { continue };
        let own: Vec<String> = own.iter().map(|g| g.name.clone()).collect();
        let (t, names) = (t.to_string(), names.iter().map(|n| n.to_string()).collect::<Vec<_>>());
        let Item::Func(f) = &mut items[k] else { unreachable!() };
        let hidden = format!("__operator{}", f.name_span.start);
        made.push(Item::Extension(forwarding(f, &t, &names, &own, hidden)));
    }
    items.extend(made);
}

fn declares(methods: &[FuncDecl], operator: &str) -> bool {
    methods.iter().any(|m| m.name == operator)
}

pub(super) fn adopt_comparisons(program: &mut Program) {
    let operators = operators_asked(program);
    let items = &mut program.items;
    adopt_generic(items, &operators);
    let mut k = 0;
    while k < items.len() {
        let place = match &items[k] {
            Item::Func(f) => compared(f).or_else(|| asked(f, &operators)).and_then(|t| place_of(items, t, &f.name)),
            _ => None,
        };
        let Some(at) = place else {
            k += 1;
            continue;
        };
        let Item::Func(mut f) = items.remove(k) else { unreachable!() };
        f.kind = FuncKind::Static;
        match &mut items[at - usize::from(at > k)] {
            Item::Struct(s) => s.methods.push(f),
            Item::Enum(e) => e.methods.push(f),
            Item::Extension(x) => x.methods.push(f),
            _ => unreachable!(),
        }
    }
}

/// Which item declares the type `t` (or extends it, for a built-in type), if
/// the type has no such operator yet.
fn place_of(items: &[Item], t: &str, operator: &str) -> Option<usize> {
    let mut place = None;
    for (k, i) in items.iter().enumerate() {
        let methods = match i {
            Item::Struct(s) if s.name == t && s.generics.is_empty() => {
                place = Some(k);
                &s.methods
            }
            Item::Enum(e) if e.name == t && e.generics.is_empty() => {
                place = Some(k);
                &e.methods
            }
            Item::Extension(x) if x.target == t => {
                if !COMPARISONS.contains(&operator) && x.requires.is_empty() && x.arguments.is_none() {
                    place = place.or(Some(k));
                }
                &x.methods
            }
            _ => continue,
        };
        if declares(methods, operator) {
            return None;
        }
    }
    place
}
