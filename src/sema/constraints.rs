//! Constrained extensions: `extension Array where Element: Comparable`.
//!
//! Generic types are instantiated per list of type arguments, so what a
//! constraint decides is which members and conformances an instance has.
//! Each member carries the requirements it depends on
//! (`FuncDecl::requires`); making an instance drops the members whose
//! requirements its type arguments do not meet, and remembers why.

use super::*;

/// Protocols of Swift's number types. They can be used in constraints;
/// only the built-in number types conform to them.
pub(super) const NUMBER_PROTOCOLS: [&str; 11] = [
    "AdditiveArithmetic",
    "Numeric",
    "SignedNumeric",
    "BinaryInteger",
    "FixedWidthInteger",
    "SignedInteger",
    "UnsignedInteger",
    "FloatingPoint",
    "BinaryFloatingPoint",
    "Strideable",
    INTEGER,
];

/// `BinaryInteger` in the library, where a program may declare its own.
pub(super) const INTEGER: &str = "__Integer";

/// In place of the protocols of a placeholder: it may have any member type.
pub(super) const ANY_MEMBER: &str = "?";

/// A member that an instance does not have, because its type arguments do
/// not meet the member's requirements.
pub(super) struct Unmet {
    pub kind: FuncKind,
    pub name: String,
    pub labels: Vec<Option<String>>,
    /// `requires that 'S' conform to 'Comparable'`
    message: String,
    /// What the member belongs to, as declared.
    owner: String,
    note: String,
}

impl Unmet {
    pub(super) fn diagnostic(&self, span: Span) -> Diagnostic {
        let labels: String = self.labels.iter().map(|l| format!("{}:", l.as_deref().unwrap_or("_"))).collect();
        let name = &self.name;
        let member = match self.kind {
            FuncKind::Init => {
                return Diagnostic::error(span, format!("initializer 'init({labels})' {}", self.message))
                    .with_note(self.note.clone());
            }
            _ if name == "subscript" => format!("subscript 'subscript({labels})'"),
            FuncKind::Getter | FuncKind::Setter => format!("property '{name}'"),
            FuncKind::StaticGetter => format!("static property '{name}'"),
            FuncKind::Static => format!("static method '{name}({labels})'"),
            _ => format!("instance method '{name}({labels})'"),
        };
        Diagnostic::error(span, format!("referencing {member} on '{}' {}", self.owner, self.message))
            .with_note(self.note.clone())
    }
}

/// How the types and requirements of a declaration are written, to compare
/// two of them.
pub(super) fn text(t: &TypeRef) -> String {
    let list = |ts: &[TypeRef]| ts.iter().map(text).collect::<Vec<_>>().join(", ");
    let names = |ps: &[(String, Span)]| ps.iter().map(|p| p.0.as_str()).collect::<Vec<_>>().join(" & ");
    match &t.kind {
        TypeRefKind::Name(n) => n.clone(),
        TypeRefKind::Generic(n, args) => format!("{n}<{}>", list(args)),
        TypeRefKind::Array(e) => format!("[{}]", text(e)),
        TypeRefKind::Member(e, m) => format!("{}.{m}", text(e)),
        TypeRefKind::Dict(k, v) => format!("[{}: {}]", text(k), text(v)),
        TypeRefKind::Optional(e, _) => format!("({})?", text(e)),
        TypeRefKind::Tuple(ts) => {
            let elems: Vec<String> =
                ts.iter().map(|(l, t)| format!("{}: {}", l.as_deref().unwrap_or("_"), text(t))).collect();
            format!("({})", elems.join(", "))
        }
        TypeRefKind::Func(ps, r, throws, is_async, error) => {
            let error = error.as_ref().map_or(String::new(), |e| text(e));
            format!("({}) {throws} {is_async} {error} -> {}", list(ps), text(r))
        }
        TypeRefKind::Opaque(ps, _) => format!("some {}", names(ps)),
        TypeRefKind::Existential(ps, same) => {
            let known = same.iter().filter_map(|r| match r {
                AssocReq::Same(a, _, t) => Some(format!("<{a} == {}>", text(t))),
                _ => None,
            });
            format!("any {}{}", names(ps), known.collect::<String>())
        }
    }
}

/// The types that associated types are said to be.
pub(super) fn same_types(all: &[AssocReq]) -> impl Iterator<Item = &TypeRef> {
    all.iter().filter_map(|r| match r {
        AssocReq::Same(_, _, t) => Some(t),
        _ => None,
    })
}

fn texts(all: &[Requirement]) -> HashSet<String> {
    let mut out = HashSet::new();
    for r in all {
        let subject = r.path();
        match &r.kind {
            RequirementKind::Conforms(ps) => out.extend(ps.iter().map(|(p, _)| format!("{subject}: {p}"))),
            RequirementKind::Same(t) => {
                out.insert(format!("{subject} == {}", text(t)));
            }
            RequirementKind::Inherits(t) => {
                out.insert(format!("{subject}: {}", text(t)));
            }
        }
    }
    out
}

/// `all`, as text that is the same for the same requirements.
pub(super) fn sorted_texts(all: &[Requirement]) -> Vec<String> {
    let mut out: Vec<String> = texts(all).into_iter().collect();
    out.sort();
    out
}

/// A number type that conforms to `protocols`, if one of these is only for
/// numbers.
pub(super) fn number_for(protocols: &[String]) -> Option<&'static str> {
    let has = |all: &[&str]| protocols.iter().any(|p| all.contains(&p.as_str()));
    has(&NUMBER_PROTOCOLS).then(|| match () {
        _ if has(&["FloatingPoint", "BinaryFloatingPoint"]) => "Double",
        _ if has(&["UnsignedInteger"]) => "UInt",
        _ => "Int",
    })
}

/// Whether two members look the same to a caller.
fn same_member(a: &FuncDecl, b: &FuncDecl) -> bool {
    a.kind == b.kind
        && a.name == b.name
        && param_labels(a) == param_labels(b)
        && if a.generics.is_empty() && b.generics.is_empty() {
            a.params.iter().zip(&b.params).all(|(x, y)| text(&x.ty) == text(&y.ty))
        } else {
            overloads::alike(a, b)
        }
}

impl Checker {
    /// Whether `p` can be used in a constraint.
    pub(super) fn is_constraint(&self, p: &str) -> bool {
        self.is_protocol_name(p)
            || self.user_classes.contains(p)
            || NUMBER_PROTOCOLS.contains(&p) && !self.user_types.contains(p)
    }

    /// Why `T: name` is wrong, if `name` is no constraint.
    pub(super) fn not_constraint(&self, parameter: &str, name: &str) -> String {
        if is_builtin_type(name) || self.user_types.contains(name) {
            format!("type '{parameter}' constrained to non-protocol, non-class type '{name}'")
        } else {
            format!("cannot find type '{name}' in scope")
        }
    }

    /// Whether the number type `t` conforms to the number protocol `p`.
    pub(super) fn number_conforms(&self, t: Type, p: &str) -> bool {
        if !NUMBER_PROTOCOLS.contains(&p) || self.is_protocol_name(p) && !self.is_library_protocol(p) {
            return false;
        }
        is_number(t, p)
    }
}

/// Whether the number type `t` conforms to Swift's number protocol `p`.
pub(super) fn is_number(t: Type, p: &str) -> bool {
    let signed = t.int_info().map(|(_, signed)| signed);
    match p {
        "SignedNumeric" => t.is_numeric() && signed != Some(false),
        INTEGER | "BinaryInteger" | "FixedWidthInteger" => t.is_integer(),
        "SignedInteger" => signed == Some(true),
        "UnsignedInteger" => signed == Some(false),
        "FloatingPoint" | "BinaryFloatingPoint" => t.is_numeric() && !t.is_integer(),
        _ => t.is_numeric(),
    }
}

impl Checker {
    /// Whether ranges of `t`, which is no number, have elements that can be
    /// counted: it is `Strideable` in steps of `Int`.
    pub(super) fn counts(&self, t: Type) -> bool {
        let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return false };
        self.is_library_protocol("Strideable")
            && self.conforms_to(t, "Strideable")
            && self.methods.iter().any(|((i, n, labels), s)| {
                *i == id && is_named(n, "advanced") && labels.len() == 1 && s.params == [Type::Int]
            })
    }

    /// Turns the type arguments of `extension Box<Int>` into requirements,
    /// checks that the names in the extension's requirements are there, and
    /// gives them to its members.
    pub(super) fn constrain(&mut self, ext: &mut ExtensionDecl, generics: Option<&[GenericParam]>) -> Result<()> {
        let mut requires = std::mem::take(&mut ext.requires);
        let target = &ext.target;
        if let Some((args, span)) = ext.arguments.take() {
            let params = generics.unwrap_or_default();
            if params.is_empty() {
                return Err(Diagnostic::error(
                    ext.target_span,
                    format!("cannot specialize non-generic type '{target}'"),
                ));
            }
            if params.len() != args.len() {
                let how = if args.len() > params.len() { "many" } else { "few" };
                return Err(Diagnostic::error(
                    span,
                    format!(
                        "generic type '{target}' specialized with too {how} type parameters (got {}, but expected {})",
                        args.len(),
                        params.len()
                    ),
                ));
            }
            let same = params.iter().zip(args).map(|(g, t)| Requirement {
                name: g.name.clone(),
                span: t.span,
                member: None,
                kind: RequirementKind::Same(t),
            });
            requires.splice(0..0, same);
        }
        if !requires.is_empty() && generics.is_some_and(|g| g.is_empty()) {
            return Err(Diagnostic::error(
                ext.target_span,
                format!("trailing 'where' clause in extension of non-generic type '{target}'"),
            ));
        }
        self.check_requirement_names(&mut requires, target, generics, &[])?;
        for m in &mut ext.methods {
            self.check_requirement_names(&mut m.requires, target, generics, &m.generics)?;
            m.requires.splice(0..0, requires.iter().cloned());
        }
        if !requires.is_empty() {
            if let Some(s) = ext.statics.first() {
                return Err(Diagnostic::error(s.name_span, "static stored properties not supported in generic types"));
            }
            let associated = requires.iter().find_map(|r| r.member.as_ref());
            if let (Some((_, span)), true) = (associated, builtin_extensions::is_extendable(target))
                && !ext.conforms.is_empty()
            {
                let message = format!("conformances of '{target}' cannot depend on associated types yet");
                return Err(Diagnostic::error(*span, message));
            }
            for (p, _) in &ext.conforms {
                self.conditions.insert((target.clone(), p.clone()), requires.clone());
            }
        }
        Ok(())
    }

    /// Checks the names in the requirements of an extension of `owner` or of
    /// one of its members. (`generics`: its parameters; `None` for a
    /// protocol; `own`: those of the member.)
    pub(super) fn check_requirement_names(
        &mut self,
        all: &mut [Requirement],
        owner: &str,
        generics: Option<&[GenericParam]>,
        own: &[GenericParam],
    ) -> Result<()> {
        if all.is_empty() {
            return Ok(());
        }
        let mut names: Vec<String> = generics.unwrap_or_default().iter().map(|g| g.name.clone()).collect();
        let mut associated = Vec::new();
        if generics.is_none() {
            associated = self.associated_names(owner);
        }
        for r in all {
            if associated.contains(&r.name) {
                r.name = format!("Self.{}", r.name);
            } else if !(names.contains(&r.name) || r.name == "Self" && generics.is_none()) {
                return Err(Diagnostic::error(r.span, format!("cannot find type '{}' in scope", r.name)));
            }
            match &r.kind {
                RequirementKind::Conforms(ps) => {
                    for (p, span) in ps {
                        if !self.is_constraint(p) {
                            return Err(Diagnostic::error(*span, format!("cannot find type '{p}' in scope")));
                        }
                    }
                }
                RequirementKind::Same(t) | RequirementKind::Inherits(t) => {
                    names.push("Self".into());
                    names.extend(own.iter().map(|g| g.name.clone()));
                    self.requirement_types.push((names.clone(), associated.clone(), t.clone()));
                }
            }
        }
        Ok(())
    }

    /// Checks what protocols say about associated types: that the names are
    /// there. (`names`: the protocols, in order.)
    pub(super) fn check_protocol_requirements(&mut self, names: &[String]) -> Result<()> {
        for n in names {
            let mut wheres = std::mem::take(&mut self.protocols.get_mut(n).unwrap().wheres);
            self.check_requirement_names(&mut wheres, n, None, &[])?;
            self.protocols.get_mut(n).unwrap().wheres = wheres;
            let mut associated = self.associated_names(n);
            let d = &self.protocols[n];
            if let Some((a, span)) = d.primary.iter().find(|(a, _)| !associated.contains(a)) {
                return Err(Diagnostic::error(
                    *span,
                    format!(
                        "an associated type named '{a}' must be declared in the protocol '{n}' or a protocol it inherits"
                    ),
                ));
            }
            let not_protocol =
                |p: &str| self.user_types.contains(p) && !self.user_classes.contains(p) && !self.is_constraint(p);
            for a in &d.assoc {
                if let Some((p, span)) = a.constraints.iter().find(|(p, _)| not_protocol(p)) {
                    let message = format!("type 'Self.{}' constrained to non-protocol, non-class type '{p}'", a.name);
                    return Err(Diagnostic::error(*span, message));
                }
            }
            associated.push("Self".into());
            let types: Vec<TypeRef> = (d.assoc.iter().filter_map(|a| a.default.clone()))
                .chain(self.protocol_aliases.get(n).into_iter().flatten().map(|a| a.1.clone()))
                .collect();
            self.requirement_types.extend(types.into_iter().map(|t| (Vec::new(), associated.clone(), t)));
        }
        Ok(())
    }

    /// Checks that the types in the program's `T == Type` requirements are
    /// there, once all types are known.
    pub(super) fn check_requirement_types(&mut self) -> Result<()> {
        for (mut names, associated, t) in std::mem::take(&mut self.requirement_types) {
            // Nothing is known here about the members of associated types.
            let (first, any) = (names.clone(), vec![ANY_MEMBER.to_string()]);
            names.extend(associated.iter().cloned());
            let params = names.iter().map(|n| (n.clone(), Type::Int)).collect();
            let saved = std::mem::replace(&mut self.type_params, params);
            let unknown = associated.into_iter().map(|n| (n, any.clone()));
            self.placeholders = first.into_iter().map(|n| (n, Vec::new())).chain(unknown).collect();
            let r = self.resolve_type(&t);
            self.placeholders.clear();
            self.type_params = saved;
            r?;
        }
        Ok(())
    }

    /// Checks that types which conform to a protocol under a condition also
    /// say when they conform to those it inherits from.
    pub(super) fn check_conditions(&self, name: &str, generics: &[GenericParam]) -> Result<()> {
        let Some(declared) = self.declared_conforms.get(name) else { return Ok(()) };
        // (One without a condition says so for what it inherits from.)
        let always = declared.iter().filter(|(p, _)| !self.conditions.contains_key(&(name.to_string(), p.clone())));
        let always = self.protocol_closure(always.map(|(p, _)| p.clone()));
        for (p, span) in declared.iter().filter(|(p, _)| self.conditions.contains_key(&(name.to_string(), p.clone()))) {
            let missing = self.protocol_closure([p.clone()]).into_iter().find(|q| {
                q != "Sendable"
                    && !always.contains(q)
                    && !declared.iter().any(|(d, _)| d == q)
                    && !(self.extended_builtins.contains(name) && self.conforms_already(name, q))
            });
            if let Some(q) = missing {
                let params: Vec<&str> = generics.iter().map(|g| g.name.as_str()).collect();
                return Err(Diagnostic::error(
                    *span,
                    format!(
                        "conditional conformance of type '{name}<{}>' to protocol '{p}' does not imply conformance to inherited protocol '{q}'",
                        params.join(", ")
                    ),
                )
                .with_note(format!("state it explicitly, as in 'extension {name}: {q} where ...'")));
            }
        }
        Ok(())
    }

    /// When the type called `name`, which declares `conforms`, conforms to
    /// `p`: nothing if it always does.
    pub(super) fn condition(&self, name: &str, conforms: &[(String, Span)], p: &str) -> Vec<Requirement> {
        let mut found = None;
        for (q, _) in conforms {
            if !self.protocol_closure([q.clone()]).iter().any(|x| x == p) {
                continue;
            }
            match self.conditions.get(&(name.to_string(), q.clone())) {
                None => return Vec::new(),
                Some(c) if q == p || found.is_none() => found = Some(c.clone()),
                Some(_) => {}
            }
        }
        found.unwrap_or_default()
    }

    /// The type that a requirement of a member of `id` is about.
    fn requirement_type(&mut self, id: StructId, r: &Requirement) -> Result<Option<Type>> {
        let me = self.nominal_type(id);
        let mut t = if r.name == "Self" {
            me
        } else if let Some(member) = r.name.strip_prefix("Self.") {
            match self.assoc_binding(id, member)? {
                Some(t) => t,
                None => match self.member_type(me, member, r.span) {
                    Ok(t) => t,
                    Err(_) => return Ok(None),
                },
            }
        } else {
            match self.param(&r.name) {
                Some(t) => t,
                None => return Ok(None),
            }
        };
        if let Some((member, span)) = &r.member {
            t = self.member_type(t, member, *span)?;
        }
        Ok(Some(t))
    }

    /// The first of the requirements `all` that `id` does not meet: what it
    /// asks for, and what its subject is.
    pub(super) fn unmet_requirement(&mut self, id: StructId, all: &[Requirement]) -> Result<Option<(String, String)>> {
        for r in all {
            let subject = r.path();
            let Some(t) = self.requirement_type(id, r)? else {
                return Ok(Some((format!("requires '{subject}'"), format!("'{subject}' is not known"))));
            };
            let note = format!("where '{subject}' = '{t}'");
            match &r.kind {
                RequirementKind::Conforms(ps) => {
                    if let Some((p, _)) = ps.iter().find(|(p, _)| !self.conforms_to(t, p)) {
                        let p = if p == INTEGER { "BinaryInteger" } else { p };
                        return Ok(Some((format!("requires that '{t}' conform to '{p}'"), note)));
                    }
                }
                RequirementKind::Inherits(class) => {
                    let saved = self.sig_owner.replace(id);
                    let class = self.superclass_constraint(&subject, class);
                    self.sig_owner = saved;
                    let class = class?;
                    if !self.ancestors(t).any(|c| c == class) {
                        return Ok(Some((format!("requires that '{t}' inherit from '{class}'"), note)));
                    }
                }
                RequirementKind::Same(want) => {
                    let saved = self.sig_owner.replace(id);
                    let want = self.resolve_type(want);
                    self.sig_owner = saved;
                    let want = want?;
                    if want.as_value() != t.as_value() {
                        return Ok(Some((format!("requires the types '{t}' and '{want}' be equivalent"), note)));
                    }
                }
            }
        }
        Ok(None)
    }

    /// The class `t` and those it inherits from; nothing for other types.
    pub(super) fn ancestors(&self, t: Type) -> impl Iterator<Item = Type> + '_ {
        let first = match t {
            Type::Class(id) => Some(id),
            _ => None,
        };
        std::iter::successors(first, |id| self.struct_info(*id).superclass).map(Type::Class)
    }

    /// The class `written`, from which `subject` must inherit.
    pub(super) fn superclass_constraint(&mut self, subject: &str, written: &TypeRef) -> Result<Type> {
        let t = self.resolve_type(written)?;
        if matches!(t, Type::Class(_)) {
            return Ok(t);
        }
        let message = format!("type '{subject}' constrained to non-protocol, non-class type '{t}'");
        Err(Diagnostic::error(written.span, message))
    }

    /// What the type written in `r` is, if its subject is `t`: the same, or
    /// a class that this inherits from.
    pub(super) fn told_type(&self, r: &AssocReq, t: Type) -> Option<Type> {
        match r {
            AssocReq::Inherits(_, _, class) => self.ancestor_like(t, class),
            _ => Some(t),
        }
    }

    /// The instance of the generic class in `written` that `t` is or
    /// inherits from.
    pub(super) fn ancestor_like(&self, t: Type, written: &TypeRef) -> Option<Type> {
        let TypeRefKind::Generic(name, _) = &written.kind else { return None };
        self.ancestors(t).find(|c| {
            let Type::Class(id) = c else { return false };
            self.instance_args.get(id).is_some_and(|(template, _)| template == name)
        })
    }

    /// Whether a requirement of a conditional conformance of a generic
    /// built-in type is met by the type arguments `args`.
    pub(super) fn holds(&self, r: &Requirement, args: &[(&str, Type)]) -> bool {
        let Some(&(_, t)) = args.iter().find(|(n, _)| *n == r.name) else { return false };
        match &r.kind {
            RequirementKind::Conforms(ps) => ps.iter().all(|(p, _)| self.conforms_to(t, p)),
            RequirementKind::Same(want) => self.is_written(t, want, args),
            RequirementKind::Inherits(class) => self.ancestors(t).any(|c| self.is_written(c, class, args)),
        }
    }

    /// Whether `written` stands for `t`.
    fn is_written(&self, t: Type, written: &TypeRef, args: &[(&str, Type)]) -> bool {
        let all = |ts: &[Type], ws: &[TypeRef]| {
            ts.len() == ws.len() && ts.iter().zip(ws).all(|(t, w)| self.is_written(*t, w, args))
        };
        match &written.kind {
            TypeRefKind::Name(n) => match args.iter().find(|(p, _)| p == n) {
                Some((_, arg)) => *arg == t,
                None => self.aliases.get(n).map_or_else(|| t.to_string() == *n, |a| *a == t),
            },
            TypeRefKind::Array(e) => t.array_elem().is_some_and(|x| self.is_written(x, e, args)),
            TypeRefKind::Optional(e, _) => t.optional_inner().is_some_and(|x| self.is_written(x, e, args)),
            TypeRefKind::Dict(k, v) => {
                t.dict_types().is_some_and(|(a, b)| self.is_written(a, k, args) && self.is_written(b, v, args))
            }
            TypeRefKind::Generic(..) | TypeRefKind::Member(..) => {
                let Some((n, ws)) = nested::generic_name(written) else { return false };
                if let Some((name, ts)) = builtin_extensions::generic_parts(t) {
                    return name == n && all(&ts, ws);
                }
                self.member_owner(t)
                    .and_then(|id| self.struct_info(id).type_args.as_ref())
                    .is_some_and(|(name, ts)| *name == n && all(ts, ws))
            }
            TypeRefKind::Existential(ps, same) if same.is_empty() => t
                .existential_protos()
                .is_some_and(|have| have.len() == ps.len() && ps.iter().all(|(p, _)| have.contains(p))),
            _ => false,
        }
    }

    /// What `where Element == Box<U>` says of the member's own `U` in the
    /// instance `id`.
    fn told_generics(&mut self, id: StructId, m: &mut FuncDecl) -> Result<()> {
        let names: Vec<String> = m.generics.iter().map(|g| g.name.clone()).collect();
        let mut i = 0;
        while i < m.requires.len() {
            let r = m.requires[i].clone();
            i += 1;
            let RequirementKind::Same(want) = &r.kind else { continue };
            if !names.iter().any(|n| standins::mentions(want, n)) {
                continue;
            }
            // (The types of what a type does not conform to are not there.)
            if self.unmet_requirement(id, &m.requires[..i - 1])?.is_some() {
                return Ok(());
            }
            let Some(t) = self.requirement_type(id, &r)? else { continue };
            let mut bound = HashMap::new();
            let fits = unify(want, t, &names, &mut bound, r.span, &self.instance_args).is_ok();
            let map: Vec<_> = bound.iter().map(|(n, t)| (n.clone(), self.written(*t, r.span))).collect();
            for g in &mut m.generics {
                if let Some((_, to)) = map.iter().find(|(n, _)| fits && *n == g.name) {
                    g.assoc_reqs.push(AssocReq::Same(String::new(), r.span, to.clone()));
                }
            }
            let unknown =
                names.iter().map(|n| (n.clone(), TypeRef { kind: TypeRefKind::Name("Never".into()), span: r.span }));
            let map = map.into_iter().chain(unknown).collect::<Vec<_>>();
            m.requires[i - 1].kind = RequirementKind::Same(standins::replaced(want, &map));
        }
        Ok(())
    }

    /// Drops those of `id`'s members whose requirements it does not meet.
    /// (`owner`: its declared name.)
    pub(super) fn applicable(&mut self, id: StructId, methods: &mut Vec<FuncDecl>, owner: &str) -> Result<()> {
        if methods.iter().all(|m| m.requires.is_empty()) {
            return Ok(());
        }
        let generic = self.struct_info(id).type_args.is_some();
        let mut kept: Vec<FuncDecl> = Vec::new();
        for mut m in std::mem::take(methods) {
            self.told_generics(id, &mut m)?;
            if let Some((message, note)) = self.unmet_requirement(id, &m.requires)? {
                let protocol = self.default_of.get(&m.name_span.start);
                self.unmet.entry(self.nominal_type(id).to_string()).or_default().push(Unmet {
                    kind: m.kind,
                    name: m.name.clone(),
                    labels: param_labels(&m),
                    message,
                    owner: protocol.cloned().unwrap_or_else(|| owner.to_string()),
                    note,
                });
                continue;
            }
            // (One that the library gives a collection can write the types in
            // another way.)
            let given = stdlib::is_library(m.name_span) && self.default_of.contains_key(&m.name_span.start);
            let (wanted, giver) = (texts(&m.requires), self.default_of.get(&m.name_span.start));
            let same = |k: &FuncDecl| {
                same_member(k, &m)
                    || given
                        && (texts(&k.requires) != wanted || self.default_of.get(&k.name_span.start) != giver)
                        && k.kind == m.kind
                        && k.name == m.name
                        && param_labels(k) == param_labels(&m)
                        && assoc::alike(k, &m)
            };
            match kept.iter().position(|k| same(k) && !(k.requires.is_empty() && m.requires.is_empty())) {
                Some(i) => {
                    if self.prefers_later(&kept[i], &m, generic)? {
                        kept[i] = m;
                    }
                }
                None => kept.push(m),
            }
        }
        *methods = kept;
        Ok(())
    }

    /// Whether `b` is to be used rather than `a`, which looks the same and
    /// was declared before. (`generic`: in an instance of a generic type.)
    fn prefers_later(&self, a: &FuncDecl, b: &FuncDecl, generic: bool) -> Result<bool> {
        let (p, q) = (self.default_of.get(&a.name_span.start), self.default_of.get(&b.name_span.start));
        let (x, y) = (texts(&a.requires), texts(&b.requires));
        if p == q && x == y {
            return Err(match b.kind {
                FuncKind::Getter | FuncKind::Setter | FuncKind::StaticGetter if !is_named(&b.name, "subscript") => {
                    redeclared::redeclaration(&b.name, None, b.name_span)
                }
                _ => redeclared::redeclaration(&b.name, Some(&param_labels(b)), b.name_span),
            });
        }
        // A type's own members come before those of protocols, and those of
        // a protocol before those of what it inherits from. What a protocol
        // requires is chosen where a type conforms: the most constrained.
        // Swift chooses the others where they are used.
        let later = match (p, q) {
            (Some(_), None) => Some(true),
            (Some(p), Some(q)) if p == q => {
                let d = &self.protocols[p];
                let required = d.props.iter().any(|r| r.name == a.name)
                    || d.funcs.iter().any(|r| r.name == a.name && param_labels(r) == param_labels(a));
                match (x.is_subset(&y), y.is_subset(&x)) {
                    (true, _) if required => Some(true),
                    (_, true) if required => Some(false),
                    _ => None,
                }
            }
            (None, None) => None,
            _ => Some(false),
        };
        // A generic type conforms once for all type arguments, so there only
        // a member that is always available can be chosen.
        let always = |later: bool| if later { y.is_subset(&x) } else { x.is_subset(&y) };
        match later {
            Some(later) if !generic || stdlib::is_library(b.name_span) || always(later) => Ok(later),
            _ => Err(Diagnostic::error(
                b.name_span,
                format!("choosing between declarations of '{}' by their constraints is not supported yet", display(b)),
            )),
        }
    }

    /// Says why an instance lacks a member that its declaration has.
    pub(super) fn explain_unmet(&self, d: Diagnostic) -> Diagnostic {
        if self.unmet.is_empty() {
            return d;
        }
        let Some((_, rest)) = d.message.split_once("type '") else { return d };
        let parts = match rest.split_once("' has no member '") {
            None => rest.split_once("' must be unwrapped to refer to member '"),
            parts => parts,
        };
        let (t, member) = match parts {
            Some((t, member)) => (t, member.trim_end_matches('\'')),
            None => match rest.strip_suffix("' has no subscripts") {
                Some(t) => (t, "subscript"),
                None => return d,
            },
        };
        match self.unmet.get(t).and_then(|all| all.iter().find(|u| u.name == member)) {
            Some(u) => u.diagnostic(d.span),
            None => d,
        }
    }

    /// The error for a call of an initializer that `t` lacks, if its
    /// declaration has one with these labels.
    pub(super) fn unmet_init(&self, t: Type, labels: &[Option<String>], span: Span) -> Option<Diagnostic> {
        let all = self.unmet.get(&t.to_string())?;
        all.iter().find(|u| u.kind == FuncKind::Init && u.labels == labels).map(|u| u.diagnostic(span))
    }
}

/// `sum(of:)`, or a property's name.
fn display(m: &FuncDecl) -> String {
    match m.kind {
        FuncKind::Getter | FuncKind::Setter | FuncKind::StaticGetter if m.name != "subscript" => m.name.clone(),
        _ => {
            let labels: String = param_labels(m).iter().map(|l| format!("{}:", l.as_deref().unwrap_or("_"))).collect();
            format!("{}({labels})", m.name)
        }
    }
}
