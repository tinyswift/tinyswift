//! `enum Level: Comparable` without a `<` of its own: the cases are in the
//! order in which they are declared, and values of the same case in that of
//! what they hold.

use super::*;

/// The `<` of an enum with these cases.
fn less(cases: &[EnumCaseDecl]) -> String {
    if cases.is_empty() {
        return "struct __Members {\nstatic func < (a: Self, b: Self) -> Bool { return false }\n}\n".into();
    }
    let mut same = String::new();
    let mut ranks = String::new();
    for (i, c) in cases.iter().enumerate() {
        ranks += &format!("case .`{}`: $ = {i}\n", c.name);
        if c.payload.is_empty() {
            continue;
        }
        let bind = |v: &str| (0..c.payload.len()).map(|k| format!("let {v}{k}")).collect::<Vec<_>>().join(", ");
        same += &format!("case (.`{0}`({1}), .`{0}`({2})):\n", c.name, bind("a"), bind("b"));
        for k in 0..c.payload.len() {
            same += &format!("if a{k} < b{k} {{ return true }}\nif b{k} < a{k} {{ return false }}\n");
        }
        same += "return false\n";
    }
    if !same.is_empty() {
        same = format!("switch (a, b) {{\n{same}default: break\n}}\n");
    }
    let rank = |v: &str, n: &str| format!("var {n} = 0\nswitch {v} {{\n{}}}\n", ranks.replace('$', n));
    format!(
        "struct __Members {{\nstatic func < (a: Self, b: Self) -> Bool {{\n{same}{}{}return i < j\n}}\n}}\n",
        rank("a", "i"),
        rank("b", "j")
    )
}

/// Adds the `<` of each enum that conforms to `Comparable` and has none.
pub(super) fn synthesize(program: &mut Program) {
    let conforms = |all: &[(String, Span)]| all.iter().any(|(p, _)| p == "Comparable");
    // (What follows the colon first may be a type or a protocol.)
    let first = |e: &EnumDecl| match &e.raw_type {
        Some(TypeRef { kind: TypeRefKind::Name(n), .. }) => n.clone(),
        _ => String::new(),
    };
    let wants = |item: &Item| match item {
        Item::Enum(e) => (conforms(&e.conforms) || first(e) == "Comparable") && !stdlib::is_library(e.name_span),
        Item::Extension(e) => conforms(&e.conforms) && !stdlib::is_library(e.target_span),
        _ => false,
    };
    if !program.items.iter().any(wants) {
        return;
    }
    let mut enums: HashMap<&str, &EnumDecl> = HashMap::new();
    let mut has: HashSet<&str> = HashSet::new();
    for item in &program.items {
        let (name, methods) = match item {
            Item::Enum(e) => {
                enums.insert(&e.name, e);
                (&e.name, &e.methods)
            }
            Item::Extension(e) => (&e.target, &e.methods),
            Item::Func(f) if f.name == "<" => {
                if let Some(TypeRef { kind: TypeRefKind::Name(n), .. }) = f.params.first().map(|p| &p.ty) {
                    has.insert(n);
                }
                continue;
            }
            _ => continue,
        };
        if methods.iter().any(|m| m.name == "<") {
            has.insert(name);
        }
    }
    let protocols: HashSet<&str> = program
        .items
        .iter()
        .filter_map(|i| match i {
            Item::Protocol(p) => Some(p.name.as_str()),
            _ => None,
        })
        .collect();
    let is_raw = |e: &EnumDecl| {
        let n = first(e);
        e.raw_type.is_some() && !protocols.contains(n.as_str()) && !protocols::BUILTIN_PROTOCOLS.contains(&n.as_str())
    };
    let mut made = Vec::new();
    for (i, item) in program.items.iter().enumerate().filter(|(_, item)| wants(item)) {
        let (Item::Enum(EnumDecl { name, .. }) | Item::Extension(ExtensionDecl { target: name, .. })) = item else {
            continue;
        };
        if let Some(e) = enums.get(name.as_str())
            && !is_raw(e)
            && !program.unavailable.contains_key(&format!("case {}", name.rsplit('.').next().unwrap_or(name)))
            && !has.contains(name.as_str())
        {
            made.push((i, less(&e.cases)));
        }
    }
    for (i, source) in made {
        let parsed = stdlib::parse_generated(program, &source);
        let Some(Item::Struct(s)) = parsed.items.into_iter().next() else { unreachable!("generated members") };
        match &mut program.items[i] {
            Item::Enum(e) => e.methods.extend(s.methods),
            Item::Extension(e) => e.methods.extend(s.methods),
            _ => unreachable!(),
        }
    }
}

impl Checker {
    /// Whether the enum `id` holds what has no order, which its synthesized
    /// `less` needs.
    pub(super) fn lacks_order(&self, id: StructId, less: &FuncSig) -> bool {
        let info = self.struct_info(id);
        info.is_enum
            && stdlib::is_library(less.decl)
            && !info.cases.iter().flat_map(|c| &c.payload).all(|(_, t)| self.is_comparable(*t))
    }
}
