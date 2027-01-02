//! `any Sequence<Int>`, `any Collection` and their like: structs of the
//! library (`any_sequences.swift`, `any_collections.swift`) that keep the
//! sequence in closures. Without a type for the elements, these are `Any`.

use super::*;

/// The library's struct for `any p`.
fn name_for(p: &str) -> Option<&'static str> {
    Some(match p {
        "IteratorProtocol" => "__AnyElements",
        "Sequence" => "__AnySequence",
        "Collection" | "BidirectionalCollection" | "RandomAccessCollection" => "__AnyCollection",
        _ => return None,
    })
}

impl Checker {
    /// The type for `any P<...>`, if `P` is one of them.
    pub(super) fn any_of_sequence(&mut self, protos: &[(String, Span)], same: &[AssocReq]) -> Result<Option<Type>> {
        let [(p, span)] = protos else { return Ok(None) };
        let own = self.protocols.contains_key(p) && !self.is_library_protocol(p);
        let Some(name) = name_for(p).filter(|n| !own && self.generic_types.contains_key(*n)) else {
            return Ok(None);
        };
        let element = match same {
            [] => Type::existential(Vec::new()),
            [AssocReq::Same(a, _, t)] if a == "Element" => self.resolve_value_type(t)?,
            _ => return Ok(None),
        };
        self.generic_type(name, vec![element], *span).map(Some)
    }

    /// The elements of a `want` that holds what fits protocol `.1`.
    fn any_sequence_of(&self, want: Type) -> Option<(Type, &'static str)> {
        let Type::Struct(id) = want else { return None };
        let (name, args) = self.struct_info(id).type_args.as_ref()?;
        let p = match name.as_str() {
            "__AnyElements" => "IteratorProtocol",
            "__AnySequence" => "Sequence",
            "__AnyCollection" => "Collection",
            _ => return None,
        };
        Some((args[0], p))
    }

    /// Whether a `have` can be used as `want`, such an `any` type.
    pub(super) fn fits_any_sequence(&mut self, have: Type, want: Type) -> bool {
        let Some((of, p)) = self.any_sequence_of(want) else { return false };
        if have == want || have == Type::Unknown || !self.conforms_to(have, p) {
            return false;
        }
        let Ok(x) = self.member_type(have, "Element", Span::default()) else { return false };
        x == of || self.convertible(x, of)
    }

    /// Makes it of `e`, which is checked.
    pub(super) fn as_any_sequence(&mut self, e: &mut Expr, want: Type) -> Result<bool> {
        let Some((of, _)) = self.any_sequence_of(want) else { return Ok(false) };
        let (span, have) = (e.span, e.ty);
        let mut element = Closure::of(Expr::new(ExprKind::Name("$element".into()), span));
        element.implicit_params = false;
        element.ret = Some(self.written(of, span));
        element.params = vec![("$element".into(), None, span)];
        let arg = |label: &str, value| Arg { label: Some(label.into()), value };
        let args = vec![
            arg("__of", opening::checked(e.clone(), have)),
            arg("__as", Expr::new(ExprKind::Closure(Box::new(element)), span)),
        ];
        let Type::Struct(id) = want else { unreachable!("found above") };
        let name = self.struct_info(id).name.clone();
        let mut made = Expr::new(library_members::library_call(name, args, span), span);
        self.expr(&mut made, Some(want))?;
        *e = made;
        Ok(true)
    }
}
