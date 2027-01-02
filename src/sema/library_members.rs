//! Members of built-in types that the library has in Swift.
//!
//! `xs.prefix(2)` on an array is a call of the library's function
//! `__Array_prefix(xs, 2)`, `xs.indices` one of `__Array_get_indices(xs)`
//! and `Dictionary(grouping: xs, by: f)` one of
//! `__Dictionary_init(grouping: xs, by: f)`. A function whose first
//! parameter is `inout` changes its receiver. To add a member, write its
//! function in `stdlib.rs`: nothing else has to know about it, neither here
//! nor in the self-hosted compiler.

use super::*;

/// What choosing a library function needs to know of a parameter.
struct Slot {
    label: Option<String>,
    optional: bool,
    takes_closure: bool,
    inout: bool,
}

/// Whether `f` is such a function. Most programs use few of them, so each
/// is checked and compiled on its first use, like a generic one.
pub(super) fn is_member(f: &FuncDecl) -> bool {
    stdlib::is_library(f.span)
        && f.name.strip_prefix("__").is_some_and(|n| n.starts_with(|c: char| c.is_ascii_uppercase()))
}

/// The views of a string that need not be text.
const PARTS: [&str; 2] = ["__UTF8Part", "__UTF16View"];

impl Checker {
    fn library_slots(&self, function: &str) -> Vec<Vec<Slot>> {
        let generic = self.generic_funcs.get(function).into_iter().flatten().map(|f| {
            let slot = |p: &Param| Slot {
                label: p.label.clone(),
                optional: p.default.is_some(),
                takes_closure: matches!(p.ty.kind, TypeRefKind::Func(..)),
                inout: p.inout,
            };
            f.params.iter().map(slot).collect()
        });
        let plain = self.funcs.values().filter(|s| s.name == function).map(|s| {
            let slot = |i: usize| Slot {
                label: s.labels[i].clone(),
                optional: s.defaults[i].is_some(),
                takes_closure: s.params[i].func_parts().is_some(),
                inout: s.inouts[i],
            };
            (0..s.params.len()).map(slot).collect()
        });
        generic.chain(plain).collect()
    }

    /// Whether the library has `function` with the labels of `args` (after
    /// `skip` other arguments), and if so whether its first parameter is
    /// `inout`. A closure after the call gets its parameter's label.
    fn library_function(&self, function: &str, args: &mut [Arg], skip: usize) -> Option<bool> {
        for slots in self.library_slots(function) {
            let mut labels = Vec::new();
            for s in &slots[skip..] {
                let fits = args.get(labels.len()).is_some_and(|a| match a.value.kind {
                    ExprKind::Closure(_) => s.takes_closure && (a.label.is_none() || a.label == s.label),
                    _ => a.label == s.label,
                });
                if fits {
                    labels.push(s.label.clone());
                } else if !s.optional {
                    labels.clear();
                    break;
                }
            }
            if labels.len() == args.len() && slots[skip..].iter().filter(|s| !s.optional).count() <= args.len() {
                for (a, l) in args.iter_mut().zip(labels) {
                    a.label = l;
                }
                return Some(slots.first().is_some_and(|s| s.inout));
            }
        }
        None
    }

    /// What the library's functions for the members of `t` start with:
    /// its own, then those of all integer types.
    fn library_prefixes(&self, t: Type) -> Vec<String> {
        let own = match t {
            Type::String | Type::Character => t.to_string(),
            t if t.is_integer() => return vec![t.to_string(), "Integer".into()],
            t if t.is_numeric() => t.to_string(),
            t if t.array_elem().is_some() => "Array".into(),
            t if t.dict_types().is_some() => "Dictionary".into(),
            t if t.optional_inner().is_some() => "Optional".into(),
            t if let Some((to, mutable)) = t.pointer_info() => {
                let raw = if to == Type::Void { "Raw" } else { "" };
                let mut all = vec![format!("Unsafe{raw}Pointer")];
                if mutable {
                    all.insert(0, format!("UnsafeMutable{raw}Pointer"));
                }
                return all;
            }
            _ => return Vec::new(),
        };
        vec![own]
    }

    /// The library call for `recv.name(args)`, whose receiver has type `t`.
    /// `recv` is only taken if there is one.
    pub(super) fn library_method(
        &self,
        t: Type,
        recv: &mut Expr,
        unchecked: Option<&Expr>,
        name: &str,
        args: &mut Vec<Arg>,
        at: Span,
    ) -> Option<ExprKind> {
        if name == "joined" && t.array_elem().is_some_and(|e| self.is_substring(e)) {
            let mut e =
                Expr::new(ExprKind::Checked(Box::new(std::mem::replace(recv, Expr::new(ExprKind::Nil, at)))), at);
            e.ty = t;
            let mut all = vec![Arg { label: None, value: e }];
            all.append(args);
            return Some(library_call("__tsJoinedText".into(), all, at));
        }
        // An array of strings makes a string.
        if name == "joined" && t.array_elem() == Some(Type::String) {
            return None;
        }
        let (function, changes) = self.library_prefixes(t).iter().find_map(|p| {
            let function = format!("__{p}_{name}");
            self.library_function(&function, args, 1).map(|changes| (function, changes))
        })?;
        let span = recv.span;
        let mut first = match unchecked {
            Some(e) => e.clone(),
            None => {
                let inner = std::mem::replace(recv, Expr::new(ExprKind::Nil, span));
                let mut e = Expr::new(ExprKind::Checked(Box::new(inner)), span);
                e.ty = t;
                e
            }
        };
        if changes {
            first = Expr::new(ExprKind::InOut(Box::new(first)), span);
        }
        let mut all = vec![Arg { label: None, value: first }];
        all.append(args);
        Some(library_call(function, all, at))
    }

    /// Whether the library has a function for a member `name` of `t`.
    pub(super) fn library_has_member(&self, t: Type, name: &str) -> bool {
        self.library_prefixes(t).iter().any(|p| {
            [format!("__{p}_{name}"), format!("__{p}_get_{name}")]
                .iter()
                .any(|f| self.generic_funcs.contains_key(f) || self.funcs_named(f).next().is_some())
        })
    }

    /// Whether `id` stands for a built-in type to which the library gives a
    /// method `name`.
    pub(super) fn is_library_method(&self, id: StructId, name: &str) -> bool {
        let Some(t) = self.struct_info(id).builtin else { return false };
        self.library_prefixes(t).iter().any(|p| {
            let function = format!("__{p}_{name}");
            self.generic_funcs.contains_key(&function) || self.funcs_named(&function).next().is_some()
        })
    }

    /// The library function for the property `name` of a `t`.
    pub(super) fn library_getter(&self, t: Type, name: &str) -> Option<String> {
        self.library_prefixes(t)
            .iter()
            .map(|p| format!("__{p}_get_{name}"))
            .find(|f| self.library_function(f, &mut [], 1).is_some())
    }

    /// The library function for `type_name(args)`.
    pub(super) fn library_init(&self, type_name: &str, args: &mut [Arg]) -> Option<String> {
        let function = format!("__{type_name}_init");
        self.library_function(&function, args, 0).map(|_| function)
    }

    /// The function for an initializer that depends on what it is given:
    /// `Int(exactly: x)` with a fraction is `__Int_init_exact`, which takes
    /// a `Double`, and `Int(bitPattern: p)` with a pointer none of these.
    pub(super) fn number_init(&mut self, function: String, args: &mut Vec<Arg>) -> Option<String> {
        if let [Arg { label: None, value }] = &args[..]
            && function == "__String_init"
        {
            // Those of `string_views.swift`, which may give nil.
            let t = self.expr(&mut value.clone(), None);
            let part = |t| matches!(t, Type::Struct(id) if PARTS.contains(&self.struct_info(id).name.as_str()));
            return t.is_ok_and(part).then_some(function);
        }
        let [Arg { label: Some(l), value }] = &mut args[..] else { return Some(function) };
        if l != "exactly" && l != "bitPattern" {
            return Some(function);
        }
        let t = self.expr(&mut value.clone(), None);
        if l == "bitPattern" {
            return (!matches!(t, Ok(t) if !t.is_numeric())).then_some(function);
        }
        if !matches!(t, Ok(Type::Double | Type::Float)) {
            return Some(function);
        }
        let span = value.span;
        let number = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
        let double = library_call("Double".into(), vec![Arg { label: None, value: number }], span);
        *args = vec![Arg { label: None, value: Expr::new(double, span) }];
        Some(function + "_exact")
    }

    /// The same for an initializer of the type `t`, written out.
    pub(super) fn library_type_init(&self, t: Type, args: &mut [Arg]) -> Option<String> {
        self.library_init(self.library_prefixes(t).first()?, args)
    }
}

pub(super) fn library_call(function: String, args: Vec<Arg>, at: Span) -> ExprKind {
    ExprKind::Call { callee: Callee::Name(function, at), args, target: CallTarget::Unresolved }
}

/// The member that the library's `function` stands for, as programs write it.
pub(super) fn member_of(function: &str) -> Option<&str> {
    let (_, member) = function.strip_prefix("__")?.split_once('_')?;
    Some(member.strip_prefix("get_").unwrap_or(member)).filter(|m| !m.is_empty())
}
