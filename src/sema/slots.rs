//! Pointers to what C has no layout for: `UnsafeMutablePointer<String>`.
//! They are the library's `__MutableSlots<String>` and `__Slots<String>`
//! (`slots.swift`), a place in memory that an object keeps.

use super::*;

/// The stored properties of a struct.
pub(super) struct Stored {
    params: Vec<String>,
    fields: Vec<Option<TypeRef>>,
}

/// Every struct that isn't `~Copyable`, by name.
pub(super) fn stored(items: &[Item]) -> HashMap<String, Stored> {
    let mut out = HashMap::new();
    for item in items {
        let Item::Struct(s) = item else { continue };
        if s.is_class || s.noncopyable {
            continue;
        }
        let field = |f: &FieldDecl| match (&f.ty, &f.default) {
            _ if f.ownership != Ownership::Strong => None,
            (Some(t), _) => Some(t.clone()),
            (None, Some(d)) => literal_type(d),
            (None, None) => None,
        };
        let params = s.generics.iter().map(|g| g.name.clone()).collect();
        out.insert(s.name.clone(), Stored { params, fields: s.fields.iter().map(field).collect() });
    }
    out
}

/// The type of `1`, `-1.5`, `true` or `Point(...)`.
fn literal_type(e: &Expr) -> Option<TypeRef> {
    let name = match &e.kind {
        ExprKind::Int(_) => "Int",
        ExprKind::Float(_) => "Double",
        ExprKind::Bool(_) => "Bool",
        ExprKind::Unary(_, x) => return literal_type(x),
        ExprKind::Call { callee: Callee::Name(n, _), .. } => n,
        _ => return None,
    };
    Some(TypeRef { kind: TypeRefKind::Name(name.into()), span: e.span })
}

/// The label of a mutable pointer that an `__Slots` is made of.
pub(super) const OF: &str = "__of";

/// The pointer's name for `name`, `UnsafePointer` or `UnsafeMutablePointer`.
pub(super) fn slots_name(name: &str) -> &'static str {
    if name == "UnsafePointer" { "__Slots" } else { "__MutableSlots" }
}

/// The pointer to what can't be copied.
pub(super) const OWNED: &str = "__OwnedSlots";

/// The value that such a pointer points to, `index` places on.
pub(super) fn owned_place(pointer: Expr, index: Expr, span: Span) -> Expr {
    let slot = ExprKind::Call {
        callee: Callee::Method(Box::new(pointer), "__slot".into(), span),
        args: vec![Arg { label: None, value: index }],
        target: CallTarget::Unresolved,
    };
    let value = ExprKind::Member(Box::new(Expr::new(slot, span)), "value".into(), span);
    Expr::new(ExprKind::ForceUnwrap(Box::new(Expr::new(value, span))), span)
}

impl Checker {
    /// Whether pointers to `t` are C's. (The fields of a struct may not be
    /// known yet.)
    pub(super) fn has_c_layout(&self, t: Type) -> bool {
        self.c_layout(t, &mut Vec::new())
    }

    fn c_layout(&self, t: Type, around: &mut Vec<String>) -> bool {
        if is_c_scalar(t) || t.pointer_info().is_some() || has_unknown(t) {
            return true;
        }
        if let Some(of) = t.optional_inner() {
            return !around.is_empty() && of.pointer_info().is_some();
        }
        if let Some(es) = t.tuple_elems() {
            return !around.is_empty() && !es.is_empty() && es.iter().all(|(_, e)| self.c_layout(*e, around));
        }
        let Type::Struct(id) = t else { return false };
        let info = self.struct_info(id);
        if info.noncopyable {
            return true;
        }
        let (template, args) = match &info.type_args {
            Some((n, args)) => (n.as_str(), args.as_slice()),
            None => (info.name.as_str(), &[][..]),
        };
        // (One inside itself is behind a pointer.)
        if around.contains(&info.name) {
            return true;
        }
        let Some(stored) = self.stored.get(template) else { return self.is_c_struct(t) };
        around.push(info.name.clone());
        let bound: HashMap<&str, Type> = stored.params.iter().map(String::as_str).zip(args.iter().copied()).collect();
        let fits = stored.fields.iter().all(|f| f.as_ref().is_some_and(|f| self.c_field(f, template, &bound, around)));
        around.pop();
        fits
    }

    fn c_field(&self, t: &TypeRef, owner: &str, bound: &HashMap<&str, Type>, around: &mut Vec<String>) -> bool {
        match &t.kind {
            TypeRefKind::Name(n) => {
                if let Some(t) = bound.get(n.as_str()) {
                    return self.c_layout(*t, around);
                }
                if Type::numeric_by_name(n).is_some() || n == "Bool" {
                    return true;
                }
                if matches!(n.as_str(), "UnsafeRawPointer" | "UnsafeMutableRawPointer" | "OpaquePointer") {
                    return true;
                }
                if let Some(t) = self.aliases.get(n) {
                    return self.c_layout(*t, around);
                }
                // `Inner` in `Outer` is `Outer.Inner`.
                let mut outer = owner;
                loop {
                    if let Some(id) = self.struct_ids.get(&format!("{outer}.{n}")) {
                        return self.c_layout(self.nominal_type(*id), around);
                    }
                    let Some((rest, _)) = outer.rsplit_once('.') else { break };
                    outer = rest;
                }
                self.struct_ids.get(n).is_some_and(|id| self.c_layout(self.nominal_type(*id), around))
            }
            TypeRefKind::Generic(n, _) => matches!(n.as_str(), "UnsafePointer" | "UnsafeMutablePointer"),
            TypeRefKind::Optional(of, _) => match &of.kind {
                TypeRefKind::Generic(..) => self.c_field(of, owner, bound, around),
                TypeRefKind::Name(n) => n.ends_with("Pointer"),
                _ => false,
            },
            TypeRefKind::Tuple(of) => of.iter().all(|t| self.c_field(&t.1, owner, bound, around)),
            _ => false,
        }
    }

    /// Whether `t` is such a pointer: whether it is mutable.
    pub(super) fn slots_of(&self, t: Type) -> Option<bool> {
        let Type::Struct(id) = t else { return None };
        match self.struct_info(id).type_args.as_ref()?.0.as_str() {
            "__MutableSlots" => Some(true),
            "__Slots" => Some(false),
            _ => None,
        }
    }

    /// Whether `t` is a pointer to what can't be copied.
    pub(super) fn is_owned_slots(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if self.struct_info(id).type_args.as_ref().is_some_and(|(n, _)| n == OWNED))
    }

    /// What such a pointer is to.
    pub(super) fn slots_read(&self, t: Type) -> Option<Type> {
        self.slots_of(t)?;
        let Type::Struct(id) = t else { return None };
        self.struct_info(id).type_args.as_ref().map(|(_, of)| of[0])
    }
}
