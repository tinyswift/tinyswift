//! `Codable` and JSON: synthesized `Encodable`/`Decodable` conformances
//! and Foundation's `JSONEncoder`/`JSONDecoder`. The code is generated as
//! Swift source, type by type, and works on the library's `__JSONWriter`
//! and `__JSONParser` (see `stdlib.rs`):
//!
//! * a struct (or raw-value enum) conforming to `Encodable` gets
//!   `func __tsEncodeJSON(_ w: __JSONWriter)`, and one conforming to
//!   `Decodable` gets `static func __tsDecodeJSON(_ p: __JSONParser) -> T?`
//!   (`nil` after the parser records an error);
//! * `encoder.encode(x)` and `decoder.decode(T.self, from: data)` become
//!   calls of the library's `__tsJSONEncodeTop`/`__tsJSONDecodeTop` with a
//!   closure generated for the value's type.

use super::{Checker, Type};
use crate::ast::{
    Arg, CallTarget, Callee, EnumDecl, Expr, ExprKind, FuncDecl, Item, StmtKind, StructDecl, TypeRef, TypeRefKind, UnOp,
};
use crate::diag::{Diagnostic, Result, Span};

/// The shape of a type, as JSON sees it.
#[derive(Clone, Debug)]
enum Shape {
    Int,
    Double,
    Bool,
    String,
    /// A struct or enum with its own `__tsEncodeJSON`/`__tsDecodeJSON`.
    Named(String),
    Optional(Box<Shape>, String),
    /// The element's shape, and the array type's source text.
    Array(Box<Shape>, String),
    /// `[String: V]`: the value's shape, and the dictionary type's text.
    Dict(Box<Shape>, String),
}

pub(crate) fn type_text(t: &TypeRef) -> Option<String> {
    Some(match &t.kind {
        TypeRefKind::Name(n) => n.clone(),
        TypeRefKind::Optional(i, _) => format!("{}?", type_text(i)?),
        TypeRefKind::Array(i) => format!("[{}]", type_text(i)?),
        TypeRefKind::Dict(k, v) => format!("[{}: {}]", type_text(k)?, type_text(v)?),
        TypeRefKind::Generic(n, args) => {
            let args: Option<Vec<String>> = args.iter().map(type_text).collect();
            format!("{n}<{}>", args?.join(", "))
        }
        _ => return None,
    })
}

fn unsupported(span: Span, what: &str) -> Diagnostic {
    Diagnostic::error(span, format!("{what} is not supported in Codable types yet"))
}

fn shape_of_ref(t: &TypeRef) -> Result<Shape> {
    Ok(match &t.kind {
        TypeRefKind::Name(n) => match n.as_str() {
            "Int" => Shape::Int,
            "Double" => Shape::Double,
            "Bool" => Shape::Bool,
            "String" => Shape::String,
            _ if n.starts_with(|c: char| c.is_uppercase()) && Type::numeric_by_name(n).is_none() => {
                Shape::Named(n.clone())
            }
            _ => return Err(unsupported(t.span, &format!("'{n}'"))),
        },
        TypeRefKind::Optional(i, _) => {
            let inner = shape_of_ref(i)?;
            if matches!(inner, Shape::Optional(..)) {
                return Err(unsupported(t.span, "a nested optional"));
            }
            Shape::Optional(Box::new(inner), type_text(t).unwrap_or_default())
        }
        TypeRefKind::Array(i) => Shape::Array(Box::new(shape_of_ref(i)?), type_text(t).unwrap_or_default()),
        TypeRefKind::Dict(k, v) => {
            if !matches!(&k.kind, TypeRefKind::Name(n) if n == "String") {
                return Err(unsupported(k.span, "a dictionary key other than 'String'"));
            }
            Shape::Dict(Box::new(shape_of_ref(v)?), type_text(t).unwrap_or_default())
        }
        _ => return Err(unsupported(t.span, "this type")),
    })
}

/// Statements writing `v` (an expression of shape `s`) to `w`.
fn encode(s: &Shape, v: &str, depth: usize) -> String {
    match s {
        Shape::Int => format!("w.int({v})\n"),
        Shape::Double => format!("w.double({v})\n"),
        Shape::Bool => format!("w.bool({v})\n"),
        Shape::String => format!("w.string({v})\n"),
        Shape::Named(_) => format!("{v}.__tsEncodeJSON(w)\n"),
        Shape::Optional(inner, _) => {
            format!(
                "if let x{depth} = {v} {{\n{}}} else {{\nw.null()\n}}\n",
                encode(inner, &format!("x{depth}"), depth + 1)
            )
        }
        Shape::Array(inner, _) => format!(
            "w.beginArray()\nfor x{depth} in {v} {{\nw.element()\n{}}}\nw.endArray()\n",
            encode(inner, &format!("x{depth}"), depth + 1)
        ),
        Shape::Dict(inner, _) => format!(
            "w.beginObject()\nfor k{depth} in w.keys(Array({v}.keys)) {{\nw.key(k{depth})\nlet x{depth} = {v}[k{depth}]!\n{}}}\nw.endObject()\n",
            encode(inner, &format!("x{depth}"), depth + 1)
        ),
    }
}

/// An expression reading a value of shape `s` from `p`: an optional, `nil`
/// once the parser has failed.
fn decode(s: &Shape, depth: usize, span: Span) -> Result<String> {
    Ok(match s {
        Shape::Int => "p.readInt()".into(),
        Shape::Double => "p.readDouble()".into(),
        Shape::Bool => "p.readBool()".into(),
        Shape::String => "p.readString()".into(),
        Shape::Named(n) => format!("{n}.__tsDecodeJSON(p)"),
        Shape::Optional(..) => return Err(unsupported(span, "an optional inside a collection")),
        Shape::Array(inner, text) => format!(
            "{{ () -> {text}? in\nif !p.beginArray() {{\nreturn nil\n}}\nvar a{depth}: {text} = []\nwhile p.nextElement() {{\nguard let x{depth} = {} else {{\nreturn nil\n}}\na{depth}.append(x{depth})\n}}\nreturn p.failed ? nil : a{depth}\n}}()",
            decode(inner, depth + 1, span)?
        ),
        Shape::Dict(inner, text) => format!(
            "{{ () -> {text}? in\nif !p.beginObject() {{\nreturn nil\n}}\nvar a{depth}: {text} = [:]\nwhile let k{depth} = p.nextKey() {{\nguard let x{depth} = {} else {{\nreturn nil\n}}\na{depth}[k{depth}] = x{depth}\n}}\nreturn p.failed ? nil : a{depth}\n}}()",
            decode(inner, depth + 1, span)?
        ),
    })
}

/// Parses generated members (`func`s in a type body), every token at `span`.
fn parse_members(src: &str, span: Span) -> Vec<FuncDecl> {
    let mut tokens = crate::lexer::lex(&format!("struct __Generated {{\n{src}}}\n")).expect("generated code lexes");
    for t in &mut tokens {
        t.span = span;
    }
    let program = crate::parser::parse(tokens).expect("generated code parses");
    match program.items.into_iter().next() {
        Some(Item::Struct(s)) => s.methods,
        _ => unreachable!(),
    }
}

/// Parses a generated expression, every token at `span`.
fn parse_expr(src: &str, span: Span) -> Expr {
    let mut tokens = crate::lexer::lex(&format!("let __generated = {src}\n")).expect("generated code lexes");
    for t in &mut tokens {
        t.span = span;
    }
    let program = crate::parser::parse(tokens).expect("generated code parses");
    for item in program.items {
        if let Item::Stmt(s) = item
            && let StmtKind::VarDecl { init: Some(e), .. } = s.kind
        {
            return e;
        }
    }
    unreachable!()
}

/// The type of `var x = 1`, whose value is a literal.
fn literal_type(e: &Expr) -> Option<TypeRef> {
    let name = match &e.kind {
        ExprKind::Int(_) => "Int",
        ExprKind::Float(_) => "Double",
        ExprKind::Bool(_) => "Bool",
        ExprKind::Str(_) => "String",
        ExprKind::Unary(UnOp::Neg, x) => return literal_type(x),
        _ => return None,
    };
    Some(TypeRef { kind: TypeRefKind::Name(name.into()), span: e.span })
}

/// Adds the members of `Encodable` and `Decodable` to a struct.
pub(super) fn synthesize_struct(s: &mut StructDecl, encodable: bool, decodable: bool) -> Result<()> {
    if s.is_class {
        return Err(Diagnostic::error(s.name_span, "Codable classes are not supported yet"));
    }
    if !s.generics.is_empty() {
        return Err(Diagnostic::error(s.name_span, "generic Codable types are not supported yet"));
    }
    let mut fields = Vec::new();
    for f in &s.fields {
        if f.name == "CodingKeys" {
            let proto = if encodable { "Encodable" } else { "Decodable" };
            let message = format!("type '{}' does not conform to protocol '{proto}'", s.name);
            return Err(Diagnostic::error(s.name_span, message).with_note("'CodingKeys' is not an enum"));
        }
        let of_literal = f.default.as_ref().and_then(literal_type);
        let Some(t) = f.ty.as_ref().or(of_literal.as_ref()) else {
            return Err(Diagnostic::error(f.span, format!("add a type annotation to '{}' to encode it", f.name)));
        };
        // `let x: T = value` is encoded, never decoded (as in Swift).
        let decoded = f.mutable || f.default.is_none();
        fields.push((f.name.clone(), shape_of_ref(t)?, decoded, t.span));
    }
    let mut src = String::new();
    if encodable {
        let write = |order: &[&(String, Shape, bool, Span)]| -> String {
            let mut out = String::new();
            for (name, shape, ..) in order {
                match shape {
                    // `nil` properties are left out.
                    Shape::Optional(inner, _) => {
                        out += &format!("if let v = self.{name} {{\nw.key(\"{name}\")\n{}}}\n", encode(inner, "v", 0))
                    }
                    _ => out += &format!("w.key(\"{name}\")\n{}", encode(shape, &format!("self.{name}"), 0)),
                }
            }
            out
        };
        let declared: Vec<_> = fields.iter().collect();
        let mut sorted = declared.clone();
        sorted.sort_by(|a, b| a.0.cmp(&b.0));
        src += &format!(
            "func __tsEncodeJSON(_ w: __JSONWriter) {{\nw.beginObject()\nif w.sortedKeys {{\n{}}} else {{\n{}}}\nw.endObject()\n}}\n",
            write(&sorted),
            write(&declared)
        );
    }
    if decodable {
        if s.methods.iter().any(|m| m.kind == crate::ast::FuncKind::Init) {
            return Err(Diagnostic::error(
                s.name_span,
                "Decodable structs with their own initializers are not supported yet",
            ));
        }
        let mut body = String::new();
        let mut keys = String::new();
        let mut checks = String::new();
        let mut args = Vec::new();
        for (name, shape, decoded, span) in &fields {
            if !decoded {
                continue;
            }
            match shape {
                Shape::Optional(inner, text) => {
                    body += &format!("var f_{name}: {text} = nil\n");
                    keys += &format!(
                        "if key == \"{name}\" {{\nif !p.isNull() {{\nf_{name} = {}\n}}\n}} else ",
                        decode(inner, 0, *span)?
                    );
                    args.push(format!("{name}: f_{name}"));
                }
                _ => {
                    let text = match shape {
                        Shape::Int => "Int".to_string(),
                        Shape::Double => "Double".to_string(),
                        Shape::Bool => "Bool".to_string(),
                        Shape::String => "String".to_string(),
                        Shape::Named(n) => n.clone(),
                        Shape::Array(_, t) | Shape::Dict(_, t) | Shape::Optional(_, t) => t.clone(),
                    };
                    body += &format!("var f_{name}: {text}? = nil\n");
                    keys += &format!("if key == \"{name}\" {{\nf_{name} = {}\n}} else ", decode(shape, 0, *span)?);
                    checks += &format!(
                        "guard let v_{name} = f_{name} else {{\np.fail(\"No value associated with key \\\"{name}\\\".\")\nreturn nil\n}}\n"
                    );
                    args.push(format!("{name}: v_{name}"));
                }
            }
        }
        // Unknown keys are skipped (with no known keys, a bare block would
        // parse as a closure).
        let skip =
            if keys.is_empty() { "p.skipValue()\n".to_string() } else { format!("{keys}{{\np.skipValue()\n}}\n") };
        src += &format!(
            "static func __tsDecodeJSON(_ p: __JSONParser) -> {name}? {{\nif !p.beginObject() {{\nreturn nil\n}}\n{body}while let key = p.nextKey() {{\n{skip}}}\nif p.failed {{\nreturn nil\n}}\n{checks}return {name}({args})\n}}\n",
            name = s.name,
            args = args.join(", ")
        );
    }
    s.methods.extend(parse_members(&src, s.name_span));
    Ok(())
}

/// Adds the members of `Encodable` and `Decodable` to an enum with raw
/// values, which are encoded as their raw values.
pub(super) fn synthesize_enum(e: &mut EnumDecl, encodable: bool, decodable: bool) -> Result<()> {
    let raw = match &e.raw_type {
        Some(TypeRef { kind: TypeRefKind::Name(n), .. }) if n == "String" || n == "Int" => n.clone(),
        _ => return Err(Diagnostic::error(e.name_span, "Codable enums need 'String' or 'Int' raw values yet")),
    };
    let mut src = String::new();
    if encodable {
        let write = if raw == "Int" { "w.int(rawValue)" } else { "w.string(rawValue)" };
        src += &format!("func __tsEncodeJSON(_ w: __JSONWriter) {{\n{write}\n}}\n");
    }
    if decodable {
        let read = if raw == "Int" { "p.readInt()" } else { "p.readString()" };
        src += &format!(
            "static func __tsDecodeJSON(_ p: __JSONParser) -> {name}? {{\nguard let raw = {read} else {{\nreturn nil\n}}\nguard let v = {name}(rawValue: raw) else {{\np.fail(\"Cannot initialize {short} from invalid {raw} value \\(raw)\")\nreturn nil\n}}\nreturn v\n}}\n",
            name = e.name,
            short = crate::codegen_c::unqualified(&e.name),
        );
    }
    e.methods.extend(parse_members(&src, e.name_span));
    Ok(())
}

impl Checker {
    fn shape_of(&self, t: Type, span: Span) -> Result<Shape> {
        Ok(match t {
            Type::Int => Shape::Int,
            Type::Double => Shape::Double,
            Type::Bool => Shape::Bool,
            Type::String => Shape::String,
            Type::Struct(id) | Type::Enum(id) => {
                let name = self.struct_info(id).name.clone();
                if !self.conforms_to(t, "Encodable") && !self.conforms_to(t, "Decodable") {
                    return Err(Diagnostic::error(span, format!("type '{t}' does not conform to protocol 'Codable'")));
                }
                Shape::Named(name)
            }
            _ if t.optional_inner().is_some() => {
                let inner = self.shape_of(t.optional_inner().unwrap(), span)?;
                Shape::Optional(Box::new(inner), format!("{t}"))
            }
            _ if t.array_elem().is_some() => {
                Shape::Array(Box::new(self.shape_of(t.array_elem().unwrap(), span)?), format!("{t}"))
            }
            _ if t.dict_types().is_some_and(|(k, _)| k == Type::String) => {
                Shape::Dict(Box::new(self.shape_of(t.dict_types().unwrap().1, span)?), format!("{t}"))
            }
            _ => return Err(Diagnostic::error(span, format!("type '{t}' does not conform to protocol 'Codable'"))),
        })
    }

    /// `encoder.encode(x)` and `decoder.decode(T.self, from: data)` on
    /// Foundation's coders become calls of the library's generic helpers
    /// with code generated for the value's type. Returns whether `e` was
    /// rewritten.
    pub(super) fn json_call(&mut self, e: &mut Expr) -> Result<bool> {
        let ExprKind::Call { callee: Callee::Method(recv, name, nspan), args, .. } = &e.kind else {
            return Ok(false);
        };
        let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
        let coder = match (name.as_str(), labels.as_slice()) {
            ("encode", [None]) => "JSONEncoder",
            ("decode", [None, Some("from")]) => "JSONDecoder",
            _ => return Ok(false),
        };
        let span = *nspan;
        let rt = self.expr(&mut (**recv).clone(), None)?;
        if !matches!(rt, Type::Class(id) if self.struct_info(id).name == coder) {
            return Ok(false);
        }
        let ExprKind::Call { callee: Callee::Method(recv, _, _), args, .. } =
            std::mem::replace(&mut e.kind, ExprKind::Nil)
        else {
            unreachable!()
        };
        let mut args = args.into_iter();
        let first = args.next().unwrap().value;
        let new_args = if coder == "JSONEncoder" {
            let t = self.expr(&mut first.clone(), None)?;
            let shape = self.shape_of(t, first.span)?;
            let body =
                parse_expr(&format!("{{ (v: {t}, w: __JSONWriter) -> Void in\n{}}}", encode(&shape, "v", 0)), span);
            vec![*recv, first, body]
        } else {
            // `T.self` names the type to decode.
            let ExprKind::Member(base, member, _) = &first.kind else {
                return Err(Diagnostic::error(first.span, "expected a type, as in 'T.self'"));
            };
            if member != "self" {
                return Err(Diagnostic::error(first.span, "expected a type, as in 'T.self'"));
            }
            let tref =
                type_ref_of(base).ok_or_else(|| Diagnostic::error(first.span, "expected a type, as in 'T.self'"))?;
            let t = self.resolve_value_type(&tref)?;
            let shape = self.shape_of(t, first.span)?;
            let body = parse_expr(
                &format!("{{ (p: __JSONParser) -> {t}? in\nreturn {}\n}}", decode(&shape, 0, first.span)?),
                span,
            );
            let data = args.next().unwrap().value;
            vec![*recv, data, body]
        };
        let func = if coder == "JSONEncoder" { "__tsJSONEncodeTop" } else { "__tsJSONDecodeTop" };
        e.kind = ExprKind::Call {
            callee: Callee::Name(func.into(), span),
            args: new_args.into_iter().map(|value| Arg { label: None, value }).collect(),
            target: CallTarget::Unresolved,
        };
        Ok(true)
    }
}

/// Errors in generated code name the members it calls: say what is
/// missing instead.
pub(super) fn explain(mut d: Diagnostic) -> Diagnostic {
    for (member, proto) in [("__tsEncodeJSON", "Encodable"), ("__tsDecodeJSON", "Decodable")] {
        if let Some(rest) = d.message.strip_suffix(&format!("' has no member '{member}'"))
            && let Some(t) = rest.rsplit("type '").next()
        {
            d.message = format!("type '{t}' does not conform to protocol '{proto}'");
        }
    }
    d
}

/// The type an expression such as `Point`, `[Point]` or `Outer.Inner`
/// names.
pub(super) fn type_ref_of(e: &Expr) -> Option<TypeRef> {
    let kind = match &e.kind {
        ExprKind::Name(n) => TypeRefKind::Name(n.clone()),
        ExprKind::Member(base, m, _) => match type_ref_of(base)?.kind {
            TypeRefKind::Name(b) => TypeRefKind::Name(format!("{b}.{m}")),
            _ => TypeRefKind::Member(Box::new(type_ref_of(base)?), m.clone()),
        },
        ExprKind::ArrayLit(elems) if elems.len() == 1 => TypeRefKind::Array(Box::new(type_ref_of(&elems[0])?)),
        ExprKind::TypeExpr(t) => return Some(t.clone()),
        _ => return None,
    };
    Some(TypeRef { kind, span: e.span })
}
