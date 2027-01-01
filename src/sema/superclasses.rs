//! Classes that inherit from generic classes, and generic classes that
//! inherit. Those take part in inheritance as ordinary classes do, so for
//! `class D: Base<Int>` the generic class `Base` is copied to a class
//! `Base<Int>` of its own before anything is checked, in which `T` is
//! an alias of `Int`. Which copies a program needs is only known while it is
//! checked: when one is missing, the check starts again with it.

use super::*;
use crate::modules::MARK;
use std::cell::RefCell;

/// An instance that a program needs as a class of its own.
#[derive(Clone)]
pub(super) struct Needed {
    template: String,
    args: Vec<TypeRef>,
    /// `Base<Int>`
    name: String,
}

thread_local! {
    static NEEDED: RefCell<Vec<Needed>> = const { RefCell::new(Vec::new()) };
}

/// What stops a check that needs another copy.
const MISSING: &str = "a generic superclass is missing";

/// A copy of a generic class, or of a type nested in one.
pub(super) struct Copy {
    needed: Needed,
    /// The name of the declaration, and that of the copy.
    template: String,
    pub name: String,
    /// The names of the parameters there, and what they are here.
    params: Vec<(String, String)>,
    /// What the name of the generic class is here.
    own: (String, String),
}

/// `check_program`, with the copies in `needed`, to which it adds those that
/// it turns out to need.
pub(super) fn check(
    program: Program,
    intrinsics: bool,
    standins: Option<standins::Uses>,
    needed: &mut Vec<Needed>,
) -> Result<Option<Checked>> {
    let any_generic =
        program.items.iter().any(|i| matches!(i, Item::Struct(s) if s.is_class && !s.generics.is_empty()));
    let inherits = program.items.iter().any(|i| matches!(i, Item::Struct(s) if s.superclass.is_some()));
    if !any_generic || !inherits {
        return check_program(program, intrinsics, standins, &[]);
    }
    let names = STRUCT_NAMES.with(|n| n.borrow().clone());
    let composites = composites().len();
    loop {
        NEEDED.with(|n| n.borrow_mut().clear());
        let r = check_program(program.clone(), intrinsics, standins.clone(), needed);
        let new = NEEDED.with(|n| std::mem::take(&mut *n.borrow_mut()));
        let count = needed.len();
        for n in new {
            if !needed.iter().any(|m| m.name == n.name) {
                needed.push(n);
            }
        }
        if needed.len() == count {
            return r;
        }
        STRUCT_NAMES.with(|n| n.borrow_mut().clone_from(&names));
        COMPOSITES.with(|c| c.borrow_mut().truncate(composites));
    }
}

/// Stops the check if a copy is missing.
pub(super) fn all_there() -> Result<()> {
    match NEEDED.with(|n| n.borrow().is_empty()) {
        true => Ok(()),
        false => Err(Diagnostic::error(Span::default(), MISSING)),
    }
}

/// Whether `t` mentions an instance of a generic type.
pub(super) fn uses_generics(t: &TypeRef) -> bool {
    match &t.kind {
        TypeRefKind::Generic(..) => true,
        TypeRefKind::Optional(t, _) | TypeRefKind::Array(t) | TypeRefKind::Member(t, _) => uses_generics(t),
        TypeRefKind::Dict(k, v) => uses_generics(k) || uses_generics(v),
        TypeRefKind::Tuple(all) => all.iter().any(|(_, t)| uses_generics(t)),
        TypeRefKind::Func(ps, r, .., e) => ps.iter().chain([&**r]).chain(e.as_deref()).any(uses_generics),
        TypeRefKind::Existential(_, same) => constraints::same_types(same).any(uses_generics),
        TypeRefKind::Name(_) | TypeRefKind::Opaque(..) => false,
    }
}

impl Checker {
    /// The type for the parameter `name` in the class `copy`, if that is a
    /// copy of a generic one.
    pub(super) fn copied_param(&self, copy: &str, name: &str) -> Option<Type> {
        let c = self.copies.iter().find(|c| c.name == copy)?;
        let (_, here) = c.params.iter().find(|(n, _)| n == name)?;
        self.copy_params.get(here).copied()
    }

    /// What the generic parameter `name` stands for here.
    pub(super) fn param(&self, name: &str) -> Option<Type> {
        self.type_params.get(name).or_else(|| self.copy_params.get(name)).copied()
    }

    /// Adds the copies in `needed` to `items`, whose generic types have been
    /// taken out.
    pub(super) fn add_copies(&mut self, needed: &[Needed], items: &mut Vec<Item>) -> Result<()> {
        for (k, n) in needed.iter().enumerate() {
            let Some(Item::Struct(root)) = self.generic_types.get(&n.template) else { continue };
            let here = |name: &str| format!("{name}{MARK}g{k}");
            let own = (n.template.clone(), here(n.template.rsplit('.').next().unwrap()));
            let params: Vec<(String, String)> = root.generics.iter().map(|g| (g.name.clone(), here(&g.name))).collect();
            let mut map: HashMap<String, String> = params.iter().cloned().collect();
            map.insert(n.template.rsplit('.').next().unwrap().to_string(), own.1.clone());
            for (member, _) in self.generic_aliases.get(&n.template).into_iter().flatten() {
                map.insert(member.clone(), here(member));
            }
            let mut left = vec![(n.template.clone(), self.generic_types[&n.template].clone())];
            while let Some((template, mut item)) = left.pop() {
                left.extend(self.nested_templates(&template));
                let name = format!("{}{}", n.name, &template[n.template.len()..]);
                let statics = match &mut item {
                    Item::Struct(s) => {
                        s.name = name.clone();
                        s.generics.clear();
                        &s.statics
                    }
                    Item::Enum(e) => {
                        e.name = name.clone();
                        e.generics.clear();
                        &e.statics
                    }
                    _ => unreachable!(),
                };
                if let Some(st) = statics.first() {
                    let message = "static stored properties not supported in generic types";
                    return Err(Diagnostic::error(st.name_span, message));
                }
                crate::modules::rename(&mut item, &map);
                items.push(item);
                for set in [&mut self.own_init, &mut self.unchecked_sendable, &mut self.final_classes] {
                    if set.contains(&template) {
                        set.insert(name.clone());
                    }
                }
                if let Some(m) = self.decl_modules.get(&template).cloned() {
                    self.decl_modules.insert(name.clone(), m);
                }
                if let Some(mut all) = self.declared_conforms.get(&template).cloned() {
                    for (p, _) in &mut all {
                        if let Some(mut c) = self.conditions.get(&(template.clone(), p.clone())).cloned() {
                            crate::modules::rename_requirements(&mut c, &map);
                            self.conditions.insert((name.clone(), p.clone()), c);
                        }
                    }
                    self.declared_conforms.insert(name.clone(), all);
                }
                self.copies.push(Copy { needed: n.clone(), template, name, params: params.clone(), own: own.clone() });
            }
        }
        Ok(())
    }

    /// Says what the parameters of the copy `k` are, once their types are
    /// known.
    pub(super) fn bind_copy(&mut self, k: usize) -> Result<()> {
        let c = &self.copies[k];
        let id = self.struct_ids[&c.name];
        let (args, params, own) = (c.needed.args.clone(), c.params.clone(), c.own.clone());
        let (template, name, root) = (c.template.clone(), c.name.clone(), c.template == c.needed.template);
        let mut types = Vec::new();
        for a in &args {
            types.push(self.resolve_type(a)?);
        }
        self.type_instances.insert((template.clone(), types.clone()), id);
        self.instance_args.of.insert(id, (template.clone(), types.clone()));
        self.structs[id.0 as usize].type_args = Some((template.clone(), types.clone()));
        if root {
            for ((_, here), t) in params.into_iter().zip(&types) {
                self.copy_params.insert(here, *t);
            }
            self.copy_params.insert(own.1.clone(), self.nominal_type(id));
            let here = own.1.rsplit_once(MARK).map_or("", |(_, h)| h).to_string();
            let mut left = self.generic_aliases.get(&template).cloned().unwrap_or_default();
            let bound: HashMap<String, String> = (self.copies[k].params.iter().cloned())
                .chain([own])
                .chain(left.iter().map(|(m, _)| (m.clone(), format!("{m}{MARK}{here}"))))
                .collect();
            while !left.is_empty() {
                let count = left.len();
                let mut first = None;
                left.retain(|(member, ty)| {
                    let mut ty = ty.clone();
                    crate::modules::rename_type(&mut ty, &bound);
                    match self.resolve_type(&ty) {
                        Ok(t) => {
                            self.copy_params.insert(format!("{member}{MARK}{here}"), t);
                            self.aliases.insert(format!("{name}.{member}"), t);
                            false
                        }
                        Err(e) => {
                            first.get_or_insert(e);
                            true
                        }
                    }
                });
                if left.len() == count {
                    return Err(first.unwrap());
                }
            }
        }
        self.register_conformances(id, &name)
    }

    /// The superclass of `s` if it is an instance of a generic class or an
    /// alias. `items` has the classes that others can inherit from: a copy
    /// that is not there is asked for.
    pub(super) fn superclass_named(
        &mut self,
        s: &StructDecl,
        items: &HashMap<StructId, usize>,
    ) -> Result<Option<StructId>> {
        let Some((n, span)) = &s.superclass else { return Ok(None) };
        let kind = if !s.superclass_args.is_empty() {
            TypeRefKind::Generic(n.clone(), s.superclass_args.clone())
        } else if self.aliases.contains_key(n) || self.generic_types.contains_key(n) {
            TypeRefKind::Name(n.clone())
        } else {
            return Ok(None);
        };
        let t = match self.resolve_type(&TypeRef { kind, span: *span }) {
            // The others may be missing too.
            Err(e) if e.message == MISSING => return Ok(None),
            t => t?,
        };
        let Type::Class(id) = t else {
            return Err(Diagnostic::error(*span, format!("inheritance from non-class type '{t}'")));
        };
        if !items.contains_key(&id)
            && let Some((template, types)) = self.struct_info(id).type_args.clone()
        {
            let name = self.struct_info(id).name.clone();
            let _ = self.need_copy::<()>(&template, &types, name, *span);
        }
        Ok(Some(id))
    }

    /// The initializers that the generic class `s` inherits, in terms of its
    /// own parameters.
    pub(super) fn inherited_inits(&self, s: &StructDecl) -> Vec<FuncDecl> {
        let own = |s: &StructDecl| -> Vec<FuncDecl> {
            s.methods.iter().filter(|m| m.kind == FuncKind::Init).cloned().collect()
        };
        let Some((parent, _)) = &s.superclass else { return Vec::new() };
        let Some(Item::Struct(p)) = self.generic_types.get(parent) else { return Vec::new() };
        if own(s).iter().any(|m| !self.is_convenience(m.name_span)) || p.generics.len() != s.superclass_args.len() {
            return Vec::new();
        }
        let map: Vec<(String, TypeRef)> =
            p.generics.iter().map(|g| g.name.clone()).zip(s.superclass_args.iter().cloned()).collect();
        let mut all = own(p);
        all.extend(self.inherited_inits(p));
        for q in all.iter_mut().flat_map(|f| &mut f.params) {
            q.ty = standins::replaced(&q.ty, &map);
        }
        all
    }

    /// Asks for the instance `name` for `types`, and stops the check.
    pub(super) fn need_copy<T>(&mut self, template: &str, types: &[Type], name: String, span: Span) -> Result<T> {
        let args = types.iter().map(|t| self.written(*t, span)).collect();
        NEEDED.with(|n| n.borrow_mut().push(Needed { template: template.to_string(), args, name }));
        Err(Diagnostic::error(span, MISSING))
    }

    /// How `t` is written, with full names.
    pub(super) fn written(&self, t: Type, span: Span) -> TypeRef {
        let go = |t: Type| Box::new(self.written(t, span));
        let kind = if let Some(e) = t.array_elem() {
            TypeRefKind::Array(go(e))
        } else if let Some(i) = t.optional_inner() {
            TypeRefKind::Optional(go(i), false)
        } else if let Some((k, v)) = t.dict_types() {
            TypeRefKind::Dict(go(k), go(v))
        } else if let Some(es) = t.tuple_elems() {
            TypeRefKind::Tuple(es.into_iter().map(|(l, t)| (l, *go(t))).collect())
        } else if let Some((ps, r)) = t.func_parts() {
            let ps = ps.into_iter().map(|p| *go(p)).collect();
            TypeRefKind::Func(ps, go(r), t.func_throws(), t.func_is_async(), t.func_error().map(go))
        } else if let Some(ps) = t.existential_protos() {
            TypeRefKind::Existential(ps.into_iter().map(|p| (p, span)).collect(), Vec::new())
        } else if let Some((p, mutable)) = t.pointer_info() {
            let name = if mutable { "UnsafeMutablePointer" } else { "UnsafePointer" };
            TypeRefKind::Generic(name.to_string(), vec![*go(p)])
        } else if let Some(t) = t.inout_type() {
            TypeRefKind::Generic(INOUT.to_string(), vec![*go(t)])
        } else {
            let args = match t {
                Type::Struct(id) | Type::Class(id) | Type::Enum(id) => self.struct_info(id).type_args.clone(),
                _ => None,
            };
            match args {
                Some((n, ts)) => TypeRefKind::Generic(n, ts.into_iter().map(|t| *go(t)).collect()),
                None => TypeRefKind::Name(t.to_string()),
            }
        };
        TypeRef { kind, span }
    }
}
