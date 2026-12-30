//! `func == (a: S, b: S) -> Bool` outside of the type `S` meets what
//! `Equatable` asks of it, as an operator declared in `S` does. So global
//! comparisons of one type become static functions of that type, before
//! anything else is checked. As selfhost/witnesses.swift.

use crate::ast::{FuncDecl, FuncKind, Item, Program, TypeRefKind};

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

fn declares(methods: &[FuncDecl], operator: &str) -> bool {
    methods.iter().any(|m| m.name == operator)
}

pub(super) fn adopt_comparisons(program: &mut Program) {
    let items = &mut program.items;
    let mut k = 0;
    while k < items.len() {
        let place = match &items[k] {
            Item::Func(f) => compared(f).and_then(|t| place_of(items, t, &f.name)),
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
            _ => unreachable!(),
        }
    }
}

/// Which item declares the type `t`, if the type has no such operator yet.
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
            Item::Extension(x) if x.target == t => &x.methods,
            _ => continue,
        };
        if declares(methods, operator) {
            return None;
        }
    }
    place
}
