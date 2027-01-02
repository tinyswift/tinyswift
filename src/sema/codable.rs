//! `Codable`: the members that Swift gives the types that conform to
//! `Encodable`, `Decodable` and `CodingKey` without writing them.
//!
//! They are written as source text, once the program and the library are
//! parsed and before anything is resolved:
//!
//! * an enum that conforms to `CodingKey` gets `stringValue`, `intValue`
//!   and the initializers that take those;
//! * a type with stored properties gets the enum `CodingKeys` unless it has
//!   one, `encode(to:)` with a line for each key and `init(from:)`;
//! * an enum with raw values, or a `RawRepresentable` type, is its raw value;
//! * another enum is an object with one key, the case, whose value is an
//!   object with the associated values.
//!
//! What fails to compile in them says that the type does not conform (see
//! `not_codable`). The protocols, the containers and the JSON coders are
//! Swift code in `codable.swift`.

use super::*;

/// What the declarations of a type and its extensions say, that matters here.
#[derive(Default)]
struct Known {
    /// The protocols it conforms to, and those that they refine.
    all: HashSet<String>,
    encodes: bool,
    decodes: bool,
    /// The members of `CodingKey` that are there.
    members: HashSet<String>,
}

/// The names that a program with `Codable` types uses.
pub(crate) const NAMES: [&str; 12] = [
    "Codable",
    "CodingKeyRepresentable",
    "Encodable",
    "Decodable",
    "CodingKey",
    "Encoder",
    "Decoder",
    "EncodingError",
    "DecodingError",
    "JSONEncoder",
    "JSONDecoder",
    "CodingKeys",
];

fn key(name: &str) -> String {
    format!("`{name}`")
}

/// `text` as a string literal.
fn quoted(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '"' | '\\' => out.extend(['\\', c]),
            '\n' => out += "\\n",
            '\r' => out += "\\r",
            '\t' => out += "\\t",
            '\0' => out += "\\0",
            _ => out.push(c),
        }
    }
    out + "\""
}

/// The members of `CodingKey` that an enum with these cases lacks.
fn key_members(cases: &[&str], raw: Option<&str>, has: &HashSet<String>) -> String {
    let mut out = String::new();
    if !has.contains("stringValue") {
        out += "var stringValue: String {\n";
        if raw == Some("String") {
            out += "return self.rawValue\n";
        } else if cases.is_empty() {
            out += "return \"\"\n";
        } else {
            out += "switch self {\n";
            for c in cases {
                out += &format!("case .{}: return {}\n", key(c), quoted(c));
            }
            out += "}\n";
        }
        out += "}\n";
    }
    if !has.contains("intValue") {
        let value = if raw == Some("Int") { "self.rawValue" } else { "nil" };
        out += &format!("var intValue: Int? {{\nreturn {value}\n}}\n");
    }
    let by_raw = |label: &str, t: &str| {
        format!(
            "init?({label}: {t}) {{\nguard let __v = Self(rawValue: {label}) else {{\nreturn nil\n}}\nself = __v\n}}\n"
        )
    };
    if !has.contains("init(stringValue:)") {
        if raw == Some("String") {
            out += &by_raw("stringValue", "String");
        } else if cases.is_empty() {
            out += "init?(stringValue: String) {\nreturn nil\n}\n";
        } else {
            out += "init?(stringValue: String) {\nswitch stringValue {\n";
            for c in cases {
                out += &format!("case {}: self = .{}\n", quoted(c), key(c));
            }
            out += "default: return nil\n}\n}\n";
        }
    }
    if !has.contains("init(intValue:)") {
        if raw == Some("Int") {
            out += &by_raw("intValue", "Int");
        } else {
            out += "init?(intValue: Int) {\nreturn nil\n}\n";
        }
    }
    out
}

/// The enum `name` of coding keys.
fn keys_enum(name: &str, cases: &[&str]) -> String {
    let mut out = format!("enum {name}: CodingKey {{\n");
    for c in cases {
        out += &format!("case {}\n", key(c));
    }
    out + &key_members(cases, None, &HashSet::new()) + "}\n"
}

/// The keys of an enum's case with the associated values `payload`.
fn payload_keys(payload: &[(Option<String>, TypeRef)]) -> Vec<String> {
    payload.iter().enumerate().map(|(i, (l, _))| l.clone().unwrap_or_else(|| format!("_{i}"))).collect()
}

/// The name of the keys of the case `name`: `LoadCodingKeys` for `load`.
fn case_keys(name: &str) -> String {
    let mut cs = name.chars();
    let first: String = cs.next().into_iter().flat_map(char::to_uppercase).collect();
    format!("{first}{}CodingKeys", cs.as_str())
}

fn encode_method(body: &str) -> String {
    format!("func encode(to encoder: any Encoder) throws {{\n{body}}}\n")
}

fn decode_method(class: bool, body: &str) -> String {
    let word = if class { "required " } else { "" };
    format!("{word}init(from decoder: any Decoder) throws {{\n{body}}}\n")
}

/// `encode(to:)` and `init(from:)` of a type that is its raw value.
fn raw_members(class: bool, encodes: bool, decodes: bool) -> String {
    let mut out = String::new();
    if encodes {
        out +=
            &encode_method("var __container = encoder.singleValueContainer()\ntry __container.encode(self.rawValue)\n");
    }
    if decodes {
        out += &decode_method(
            class,
            "let __raw = try decoder.singleValueContainer().decode(RawValue.self)\n\
             let __made: Self? = Self(rawValue: __raw)\nguard let __v = __made else {\n\
             let __text = \"Cannot initialize \\(Self.self) from invalid \\(RawValue.self) value \\(__raw)\"\n\
             throw DecodingError.dataCorrupted(DecodingError.Context(codingPath: decoder.codingPath, debugDescription: __text))\n\
             }\nself = __v\n",
        );
    }
    out
}

/// The type a stored property is an optional of, if it says so.
fn is_optional(f: &FieldDecl) -> bool {
    match f.ty.as_ref().map(|t| &t.kind) {
        Some(TypeRefKind::Optional(..)) => true,
        Some(TypeRefKind::Generic(n, _)) => n == "Optional",
        _ => false,
    }
}

/// What marks a field that holds a property wrapper, before its name.
const WRAPPER: &str = "(wrapper)";

fn is_wrapper(f: &FieldDecl) -> bool {
    f.name.starts_with(WRAPPER)
}

fn stored_name(f: &FieldDecl) -> &str {
    f.name.strip_prefix(WRAPPER).unwrap_or(&f.name)
}

/// The name of the key for the property `f`: that of `@Clamped var x`, which
/// `_x` holds, is `x`.
fn key_name(f: &FieldDecl) -> &str {
    match f.name.strip_prefix(WRAPPER) {
        Some(held) => held.strip_prefix('_').unwrap_or(held),
        None => &f.name,
    }
}

/// `encode(to:)` and `init(from:)` of a type with the stored properties
/// `fields`, for the keys `keys`.
fn stored_members(class: bool, fields: &[FieldDecl], keys: &[String], encodes: bool, decodes: bool) -> String {
    let of = |k: &String| fields.iter().find(|f| key_name(f) == k).map(|f| (f, key(k)));
    let mut out = String::new();
    if encodes {
        let mut body = "var __container = encoder.container(keyedBy: CodingKeys.self)\n".to_string();
        for (f, k) in keys.iter().filter_map(of) {
            let how = if is_optional(f) { "encodeIfPresent" } else { "encode" };
            body += &format!("try __container.{how}(self.{}, forKey: .{k})\n", key(stored_name(f)));
        }
        out += &encode_method(&body);
    }
    if decodes {
        let mut body = "let __container = try decoder.container(keyedBy: CodingKeys.self)\n".to_string();
        // `let x = value` is never decoded.
        for (f, k) in keys.iter().filter_map(of).filter(|(f, _)| f.mutable || f.default.is_none()) {
            let name = key(stored_name(f));
            match (is_wrapper(f), &f.ty) {
                // (The program can have a `decode` of its own for that.)
                (true, Some(t)) => {
                    let t = super::constraints::text(t);
                    body += &format!("self.{name} = try __container.decode({t}.self, forKey: .{k})\n");
                }
                _ => {
                    let how = if is_optional(f) { "__getIfPresent" } else { "__get" };
                    body += &format!("self.{name} = try __container.{how}(.{k})\n");
                }
            }
        }
        out += &decode_method(class, &body);
    }
    out
}

/// `encode(to:)` and `init(from:)` of an enum without raw values.
fn case_members(e: &EnumDecl, own: &dyn Fn(&str) -> bool, encodes: bool, decodes: bool) -> String {
    let mut out = String::new();
    let has_keys = |c: &EnumCaseDecl| own(&c.name);
    if encodes && !e.cases.is_empty() {
        let mut body = "var __container = encoder.container(keyedBy: CodingKeys.self)\nswitch self {\n".to_string();
        for c in &e.cases {
            let keys = payload_keys(&c.payload);
            let name = key(&c.name);
            if keys.is_empty() {
                body += &format!("case .{name}:\n");
            } else {
                let vars: Vec<String> = (0..keys.len()).map(|i| format!("let __v{i}")).collect();
                body += &format!("case .{name}({}):\n", vars.join(", "));
            }
            if !has_keys(c) {
                body += "break\n";
                continue;
            }
            let word = if keys.is_empty() { "_" } else { "var __nested" };
            body += &format!(
                "{word} = __container.nestedContainer(keyedBy: {}.self, forKey: .{name})\n",
                case_keys(&c.name)
            );
            for (i, (k, (_, t))) in keys.iter().zip(&c.payload).enumerate() {
                let how = if matches!(t.kind, TypeRefKind::Optional(..)) { "encodeIfPresent" } else { "encode" };
                body += &format!("try __nested.{how}(__v{i}, forKey: .{})\n", key(k));
            }
        }
        out += &encode_method(&(body + "}\n"));
    }
    if decodes {
        let finds = e.cases.iter().any(has_keys);
        let mut body = "let __container = try decoder.container(keyedBy: CodingKeys.self)\n\
                        let __keys = __container.allKeys\n\
                        guard __keys.count == 1 else {\n\
                        throw DecodingError.typeMismatch(Self.self, DecodingError.Context(codingPath: __container.codingPath, \
                        debugDescription: \"Invalid number of keys found, expected one.\"))\n}\n"
            .to_string();
        body += if finds { "switch __keys[0] {\n" } else { "fatalError()\n" };
        for c in e.cases.iter().filter(|c| has_keys(c)) {
            let keys = payload_keys(&c.payload);
            let name = key(&c.name);
            let word = if keys.is_empty() { "_" } else { "let __nested" };
            body += &format!(
                "case .{name}:\n{word} = try __container.nestedContainer(keyedBy: {}.self, forKey: .{name})\n",
                case_keys(&c.name)
            );
            let mut args = Vec::new();
            for (k, (label, t)) in keys.iter().zip(&c.payload) {
                let how = if matches!(t.kind, TypeRefKind::Optional(..)) { "__getIfPresent" } else { "__get" };
                let label = label.as_ref().map_or(String::new(), |l| format!("{}: ", key(l)));
                args.push(format!("{label}try __nested.{how}(.{})", key(k)));
            }
            let args = if args.is_empty() { String::new() } else { format!("({})", args.join(", ")) };
            body += &format!("self = .{name}{args}\n");
        }
        out += &decode_method(false, &(body + if finds { "}\n" } else { "" }));
    }
    out
}

/// Whether the initializers among `methods`, if any, have one that a
/// subclass can call without arguments.
fn starts_alone(methods: &[FuncDecl], convenience: &[usize], access: &access::Access) -> bool {
    let alone = |f: &&FuncDecl| f.params.iter().all(|p| p.default.is_some());
    let fails = methods.iter().filter(alone).any(|f| is_named(&f.name, FAILABLE));
    let mut inits = methods.iter().filter(|f| f.kind == FuncKind::Init).peekable();
    inits.peek().is_none()
        || !fails
            && inits.filter(alone).any(|f| {
                let at = f.name_span.start;
                !convenience.contains(&at) && access.level(at) != AccessLevel::Private
            })
}

/// What is to be added to a program: members of a declared type (or of the
/// extension with this number among the items), as source text.
struct Addition {
    item: usize,
    /// Whether they keep a struct's memberwise initializer.
    apart: bool,
    owner: String,
    members: String,
    types: Vec<String>,
}

/// Which stored properties the generated members of a type code (with an
/// enum's cases, whose associated values they code): by the type's name and
/// `Encodable` or `Decodable`.
pub(super) type Coded = HashMap<(String, &'static str), Vec<String>>;

/// Adds the members that Swift gives `Codable` types and coding keys.
pub(super) fn synthesize(program: &mut Program, access: &access::Access) -> Result<Coded> {
    // `Codable` stands for two protocols: a conditional conformance to it is
    // one to each.
    for item in &mut program.items {
        if let Item::Extension(e) = item
            && !e.requires.is_empty()
            && let Some(&(_, span)) = e.conforms.iter().find(|(p, _)| p == "Codable")
        {
            e.conforms.extend(["Encodable", "Decodable"].map(|p| (p.to_string(), span)));
        }
    }
    let mut parents: HashMap<&str, Vec<&str>> = HashMap::new();
    for item in &program.items {
        if let Item::Protocol(p) = item {
            parents.insert(&p.name, p.parents.iter().map(|(n, _)| n.as_str()).collect());
        }
    }
    let closure = |conforms: &[(String, Span)], first: Option<&str>| {
        let mut all: HashSet<String> = HashSet::new();
        let mut stack: Vec<&str> = conforms.iter().map(|(n, _)| n.as_str()).chain(first).collect();
        while let Some(p) = stack.pop() {
            if let Some(more) = parents.get(p)
                && all.insert(p.to_string())
            {
                stack.extend(more);
            }
        }
        all
    };
    let of_item = |item: &Item| match item {
        Item::Struct(s) => closure(&s.conforms, s.superclass.as_ref().map(|(n, _)| n.as_str())),
        Item::Enum(e) => closure(
            &e.conforms,
            e.raw_type.as_ref().and_then(|t| match &t.kind {
                TypeRefKind::Name(n) => Some(n.as_str()),
                _ => None,
            }),
        ),
        Item::Extension(e) => closure(&e.conforms, None),
        _ => HashSet::new(),
    };
    let ours = ["Encodable", "Decodable", "CodingKey"];
    let mut known: HashMap<String, Known> = HashMap::new();
    let mut found = false;
    for item in &program.items {
        let (name, span, methods) = match item {
            Item::Struct(s) => (&s.name, s.name_span, &s.methods),
            Item::Enum(e) => (&e.name, e.name_span, &e.methods),
            Item::Extension(e) => (&e.target, e.target_span, &e.methods),
            _ => continue,
        };
        if stdlib::is_library(span) {
            continue;
        }
        let k = known.entry(name.clone()).or_default();
        k.all.extend(of_item(item));
        found |= ours.iter().any(|p| k.all.contains(*p));
        for m in methods {
            let labels: Vec<&str> = m.params.iter().map(|p| p.label.as_deref().unwrap_or("_")).collect();
            match (m.kind, m.name.as_str(), &labels[..]) {
                (FuncKind::Init, _, ["from"]) => k.decodes = true,
                (FuncKind::Init, _, [l @ ("stringValue" | "intValue")]) => {
                    k.members.insert(format!("init({l}:)"));
                }
                (FuncKind::Normal, "encode", ["to"]) => k.encodes = true,
                (FuncKind::Getter, n @ ("stringValue" | "intValue"), _) => {
                    k.members.insert(n.to_string());
                }
                _ => {}
            }
        }
    }
    let mut coded = Coded::new();
    if !found {
        return Ok(coded);
    }
    let mut decls: HashMap<&str, &Item> = HashMap::new();
    let mut aliases: HashMap<&str, &TypeRef> = HashMap::new();
    for item in &program.items {
        match item {
            Item::Struct(s) => drop(decls.insert(&s.name, item)),
            Item::Enum(e) => drop(decls.insert(&e.name, item)),
            Item::TypeAlias { name, ty, .. } => drop(aliases.insert(name, ty)),
            _ => {}
        }
    }
    // The cases of the enum `name` in the type `owner`: `None` if there is
    // no such type, and nothing in it if it isn't an enum.
    let keys_of = |owner: &str, name: &str| -> Option<Option<Vec<String>>> {
        let full = format!("{owner}.{name}");
        let cases = |item: Option<&&Item>| match item {
            Some(Item::Enum(e)) => Some(e.cases.iter().map(|c| c.name.clone()).collect::<Vec<_>>()),
            _ => None,
        };
        let mut alias = aliases.get(full.as_str());
        if alias.is_none() {
            return decls.get(full.as_str()).map(|i| cases(Some(i)));
        }
        // An alias can be of another one (but not of itself).
        for _ in 0..=aliases.len() {
            let TypeRefKind::Name(n) = &alias?.kind else { break };
            let mut around = Some(owner);
            alias = aliases.get(n.as_str());
            while let Some(o) = around {
                let inside = format!("{o}.{n}");
                if let Some(item) = decls.get(inside.as_str()) {
                    return Some(cases(Some(item)));
                }
                if let Some(t) = aliases.get(inside.as_str()) {
                    alias = Some(t);
                    break;
                }
                around = o.rsplit_once('.').map(|(o, _)| o);
            }
            if alias.is_none() {
                return Some(cases(decls.get(n.as_str())));
            }
        }
        Some(None)
    };
    let mut additions = Vec::new();
    for (i, item) in program.items.iter().enumerate() {
        let (name, span) = match item {
            Item::Struct(s) => (&s.name, s.name_span),
            Item::Enum(e) => (&e.name, e.name_span),
            Item::Extension(e) => (&e.target, e.target_span),
            _ => continue,
        };
        if stdlib::is_library(span) {
            continue;
        }
        let here = of_item(item);
        let (Some(decl), Some(k)) = (decls.get(name.as_str()), known.get(name)) else { continue };
        let mut add = Addition {
            item: i,
            apart: matches!(item, Item::Struct(_)),
            owner: name.clone(),
            members: String::new(),
            types: Vec::new(),
        };
        if let Item::Enum(e) = decl
            && here.contains("CodingKey")
        {
            let raw = e.raw_type.as_ref().and_then(|t| match &t.kind {
                TypeRefKind::Name(n) if n == "String" || n == "Int" => Some(n.as_str()),
                _ => None,
            });
            let cases: Vec<&str> = e.cases.iter().map(|c| c.name.as_str()).collect();
            add.members += &key_members(&cases, raw, &k.members);
        }
        let encodes = here.contains("Encodable") && !k.encodes;
        let decodes = here.contains("Decodable") && !k.decodes;
        if encodes || decodes {
            let fails = |note: Option<&str>| {
                let place = match decl {
                    Item::Struct(s) => s.name_span,
                    Item::Enum(e) => e.name_span,
                    _ => span,
                };
                let what = if encodes { "Encodable" } else { "Decodable" };
                let d = Diagnostic::error(place, format!("type '{name}' does not conform to protocol '{what}'"));
                match note {
                    Some(n) => d.with_note(n),
                    None => d,
                }
            };
            let note = |coded: &mut Coded, names: Vec<String>, decoded: &dyn Fn(&str) -> bool| {
                if decodes {
                    let names = names.iter().filter(|n| decoded(n)).cloned().collect();
                    coded.insert((name.clone(), "Decodable"), names);
                }
                if encodes {
                    coded.insert((name.clone(), "Encodable"), names);
                }
            };
            match decl {
                Item::Struct(s) if k.all.contains("RawRepresentable") => {
                    add.members += &raw_members(s.is_class, encodes, decodes);
                }
                Item::Struct(s) => {
                    if s.fields.iter().any(|f| f.name == "CodingKeys") {
                        return Err(fails(Some("'CodingKeys' is not an enum")));
                    }
                    if decodes
                        && let Some((p, _)) = &s.superclass
                        && let Some(Item::Struct(p)) = decls.get(p.as_str())
                        && !known.get(&p.name).is_some_and(|k| k.all.contains("Decodable"))
                        && !starts_alone(&p.methods, &program.convenience_inits, access)
                    {
                        return Err(fails(Some("the superclass has no designated 'init()' that can be called here")));
                    }
                    let mut fields: Vec<FieldDecl> =
                        s.fields.iter().filter(|f| !f.name.contains('$')).cloned().collect();
                    for f in fields.iter_mut().filter(|f| program.wrapped.contains(&f.name_span.start)) {
                        f.name.insert_str(0, WRAPPER);
                    }
                    let keys = match keys_of(name, "CodingKeys") {
                        None => {
                            let all: Vec<String> = fields.iter().map(|f| key_name(f).to_string()).collect();
                            let names: Vec<&str> = all.iter().map(String::as_str).collect();
                            add.types.push(keys_enum("CodingKeys", &names));
                            all
                        }
                        Some(Some(keys)) => keys,
                        Some(None) => return Err(fails(Some("'CodingKeys' is not an enum"))),
                    };
                    if keys.iter().any(|k| !fields.iter().any(|f| key_name(f) == k)) {
                        return Err(fails(None));
                    }
                    let given = |f: &FieldDecl| {
                        keys.iter().any(|k| k == key_name(f)) || f.default.is_some() || (f.mutable && is_optional(f))
                    };
                    if decodes && !fields.iter().all(given) {
                        return Err(fails(None));
                    }
                    let coded_fields = fields.iter().filter(|f| keys.iter().any(|k| k == key_name(f)));
                    note(&mut coded, coded_fields.map(|f| stored_name(f).to_string()).collect(), &|n| {
                        fields.iter().any(|f| stored_name(f) == n && (f.mutable || f.default.is_none()))
                    });
                    add.members += &stored_members(s.is_class, &fields, &keys, encodes, decodes);
                }
                Item::Enum(e) => {
                    let is_raw = e
                        .raw_type
                        .as_ref()
                        .is_some_and(|t| !matches!(&t.kind, TypeRefKind::Name(n) if parents.contains_key(n.as_str())));
                    if is_raw || k.all.contains("RawRepresentable") {
                        add.members += &raw_members(false, encodes, decodes);
                    } else {
                        if e.cases.is_empty() {
                            let what = if encodes { "Encodable" } else { "Decodable" };
                            let message =
                                format!("cannot automatically synthesize '{what}' conformance for empty enum '{name}'");
                            return Err(Diagnostic::error(e.name_span, message));
                        }
                        let keys = match keys_of(name, "CodingKeys") {
                            Some(None) => return Err(fails(Some("'CodingKeys' is not an enum"))),
                            None => {
                                let names: Vec<&str> = e.cases.iter().map(|c| c.name.as_str()).collect();
                                add.types.push(keys_enum("CodingKeys", &names));
                                e.cases.iter().map(|c| c.name.clone()).collect()
                            }
                            Some(Some(keys)) => keys,
                        };
                        for c in e.cases.iter().filter(|c| keys.contains(&c.name)) {
                            if keys_of(name, &case_keys(&c.name)).is_none() {
                                let all = payload_keys(&c.payload);
                                let names: Vec<&str> = all.iter().map(String::as_str).collect();
                                add.types.push(keys_enum(&case_keys(&c.name), &names));
                            }
                        }
                        note(&mut coded, keys.clone(), &|_| true);
                        add.members += &case_members(e, &|c| keys.iter().any(|k| k == c), encodes, decodes);
                    }
                }
                _ => {}
            }
        }
        if !add.members.is_empty() || !add.types.is_empty() {
            additions.push(add);
        }
    }
    for add in additions {
        apply(program, add);
    }
    Ok(coded)
}

/// Parses what an addition says and puts it where it belongs.
fn apply(program: &mut Program, add: Addition) {
    let target = &mut program.items[add.item];
    let class = matches!(target, Item::Struct(s) if s.is_class);
    let span = match target {
        Item::Struct(s) => s.name_span,
        Item::Enum(e) => e.name_span,
        Item::Extension(e) => e.target_span,
        _ => return,
    };
    let word = if class { "class" } else { "struct" };
    let source = format!("{word} __Members {{\n{}}}\n{}", add.members, add.types.concat());
    let lib = stdlib::parse_generated(program, &source);
    let mut parts = lib.items.into_iter();
    let Some(Item::Struct(s)) = parts.next() else { unreachable!("generated members") };
    match &mut program.items[add.item] {
        Item::Struct(t) if class => t.methods.extend(s.methods),
        Item::Struct(_) if add.apart => program.items.push(Item::Extension(ExtensionDecl {
            target: add.owner.clone(),
            target_span: span,
            conforms: Vec::new(),
            copyable_where: None,
            requires: Vec::new(),
            arguments: None,
            fields: Vec::new(),
            methods: s.methods,
            statics: Vec::new(),
        })),
        Item::Enum(e) => e.methods.extend(s.methods),
        Item::Extension(e) => e.methods.extend(s.methods),
        _ => {}
    }
    for part in parts {
        if let Item::Enum(mut e) = part {
            e.name = format!("{}.{}", add.owner, e.name);
            program.items.push(Item::Enum(e));
        }
    }
    program.required_inits.extend(lib.required_inits);
}

impl Checker {
    /// Checks that what the generated members of the type `id`, declared as
    /// `name`, code for the protocol `p` can be coded.
    pub(super) fn check_coded(&self, id: StructId, name: &str, p: &str, span: Span) -> Result<()> {
        let what = if p == "Encodable" { "Encodable" } else { "Decodable" };
        let Some(names) = self.coded.get(&(name.to_string(), what)) else { return Ok(()) };
        let info = self.struct_info(id);
        let stored = info.fields.iter().filter(|f| names.contains(&f.name)).map(|f| f.ty);
        let values = info.cases.iter().filter(|c| names.contains(&c.name)).flat_map(|c| c.payload.iter().map(|p| p.1));
        // (The type of a generic type's `var x = 1` is found out later.)
        match stored.chain(values).find(|t| *t != Type::Unknown && !self.conforms_to(*t, p)) {
            Some(bad) => {
                let message = format!("type '{}' does not conform to protocol '{p}'", info.name);
                let note = format!("cannot automatically synthesize '{p}' because '{bad}' does not conform to '{p}'");
                Err(Diagnostic::error(span, message).with_note(note))
            }
            None => Ok(()),
        }
    }

    /// The error for `d`, which is in the member `f` of the type `id` that
    /// `synthesize` wrote.
    pub(super) fn not_codable(&self, f: &FuncDecl, id: StructId, d: Diagnostic) -> Diagnostic {
        let info = self.struct_info(id);
        let name = info.type_args.as_ref().map_or(&info.name, |(n, _)| n);
        let what = match f.kind {
            FuncKind::Init => "Decodable",
            _ => "Encodable",
        };
        match self.type_places.get(name) {
            Some(place) if !stdlib::is_library(*place) && stdlib::is_library(d.span) => {
                let message = format!("type '{name}' does not conform to protocol '{what}'");
                Diagnostic::error(*place, message).with_note(d.message)
            }
            _ => d,
        }
    }
}
