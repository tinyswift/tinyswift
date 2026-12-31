//! Types of the library that only the programs that name one get
//! (`more.swift`, `more_collections.swift`, `buffers.swift`): `AnyHashable`,
//! `KeyValuePairs`, `ContiguousArray`, `TextOutputStream`, which `print(to:)`
//! needs too, and buffer pointers.

use super::*;
use crate::lexer::{Tok, Token};

const ANY_HASHABLE: &str = "AnyHashable";
const NAMES: [&str; 13] = [
    ANY_HASHABLE,
    "TextOutputStream",
    "MemoryLayout",
    "Identifiable",
    "ObjectIdentifier",
    "AnyIterator",
    "AnySequence",
    "IteratorSequence",
    "UnfoldSequence",
    "UnfoldFirstSequence",
    "sequence",
    "numericCast",
    "withExtendedLifetime",
];
const COLLECTION_TYPES: [&str; 4] = ["KeyValuePairs", "ContiguousArray", "Repeated", "repeatElement"];

/// What gives or names a buffer pointer (`buffers.swift`).
const BUFFER_NAMES: [&str; 10] = [
    "UnsafeBufferPointer",
    "UnsafeMutableBufferPointer",
    "UnsafeRawBufferPointer",
    "UnsafeMutableRawBufferPointer",
    "withUnsafeBufferPointer",
    "withUnsafeMutableBufferPointer",
    "withUnsafeBytes",
    "withUnsafeMutableBytes",
    "withUnsafeTemporaryAllocation",
    "withContiguousStorageIfAvailable",
];

/// Whether `tokens` name one of the types, one of the collections, and
/// buffer pointers.
pub(crate) fn uses(tokens: &[Token]) -> (bool, bool, bool) {
    let named = |names: &[&str]| tokens.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if names.contains(&n.as_str())));
    let prints =
        |w: &[Token]| matches!(&w[0].tok, Tok::Ident(n) if n == "to") && w[1].tok == Tok::Colon && w[2].tok == Tok::Amp;
    (named(&NAMES) || tokens.windows(3).any(prints), named(&COLLECTION_TYPES), named(&BUFFER_NAMES))
}

impl Checker {
    /// `print(a, b, to: &stream)` as a call of the library's `__tsPrintTo`.
    pub(super) fn print_to(&self, e: &mut Expr) {
        let span = e.span;
        let ExprKind::Call { callee: Callee::Name(n, at), args, .. } = &mut e.kind else { return };
        if n != "print" || !self.generic_funcs.contains_key("__tsPrintTo") || self.declares("print") {
            return;
        }
        let Some(k) = args.iter().position(|a| a.label.as_deref() == Some("to")) else { return };
        let stream = args.remove(k).value;
        let mut items = Vec::new();
        let mut rest = Vec::new();
        for a in std::mem::take(args) {
            if a.label.is_some() {
                rest.push(a);
            } else {
                let at = a.value.span;
                items.push(Expr::new(ExprKind::Str(vec![InterpPart::Expr(a.value)]), at));
            }
        }
        *n = "__tsPrintTo".into();
        let _ = at;
        args.push(Arg { label: None, value: stream });
        args.push(Arg { label: None, value: Expr::new(ExprKind::ArrayLit(items), span) });
        args.extend(rest);
    }

    /// Whether the program has a function `name`.
    pub(super) fn declares(&self, name: &str) -> bool {
        self.funcs.keys().any(|k| k.0 == name) || self.generic_funcs.contains_key(name)
    }

    /// `let h: AnyHashable = x`: turns `e` into `AnyHashable(x)`.
    pub(super) fn as_any_hashable(&mut self, e: &mut Expr, expected: Option<Type>) {
        let Some(t) = expected.map(|t| t.optional_inner().unwrap_or(t)) else { return };
        let Type::Struct(id) = t else { return };
        if self.struct_info(id).name != ANY_HASHABLE
            || !self.type_places.get(ANY_HASHABLE).is_some_and(|p| stdlib::is_library(*p))
        {
            return;
        }
        if matches!(e.kind, ExprKind::Nil | ExprKind::ImplicitMember(..)) {
            return;
        }
        let Ok(have) = self.expr(&mut e.clone(), None) else { return };
        if have == t || have.optional_inner() == Some(t) || !self.is_hashable(have) {
            return;
        }
        let span = e.span;
        let value = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let args = vec![Arg { label: None, value }];
        e.kind =
            ExprKind::Call { callee: Callee::Name(ANY_HASHABLE.into(), span), args, target: CallTarget::Unresolved };
    }
}
