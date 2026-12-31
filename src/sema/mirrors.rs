//! `Mirror(reflecting: x)` and `dump(x)`: `__mirrorOf(x)` in the library
//! (`mirror.swift`) becomes a call of a function that is written here for the
//! type of `x`. What an `Any` holds is asked for its own.

use super::opening::Doing;
use super::*;
use crate::parser::LAZY;

const MIRROR_OF: &str = "__mirrorOf";

impl Checker {
    /// Makes `__mirrorOf(x)` the call of the function for the type of `x`.
    pub(super) fn mirror(&mut self, e: &mut Expr) -> Result<bool> {
        let span = e.span;
        let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind else { return Ok(false) };
        if n != MIRROR_OF {
            return Ok(false);
        }
        let mut value = args.pop().unwrap().value;
        let t = self.expr(&mut value, None)?;
        let ret = Type::Struct(self.struct_ids["Mirror"]);
        let sig = if t.existential_protos().is_some() {
            let doing = Doing {
                params: vec![(t, false)],
                me: 0,
                ret,
                throws: None,
                is_async: false,
                body: format!("{MIRROR_OF}(__c)"),
                callee: String::new(),
                owner: None,
            };
            self.opened(MIRROR_OF.into(), doing, span)?
        } else {
            self.mirror_function(t, span)?
        };
        *e = opening::checked(self.opened_call(&sig, value, vec![], span)?, ret);
        Ok(true)
    }

    /// The function that gives the mirror of a `t`.
    fn mirror_function(&mut self, t: Type, span: Span) -> Result<FuncSig> {
        if let Some(s) = self.mirrors.get(&t) {
            return Ok(self.all_sigs[s].clone());
        }
        let mut names = HashMap::from([("__T".to_string(), t)]);
        let body = self.mirror_body(t, &mut names);
        let src = format!("func __mirror{}(_ __x: __T) -> Mirror {{\n{body}\n}}\n", self.mirrors.len());
        let decl = opening::parsed(&src, "", span).remove(0);
        let symbol = self.instance(&decl, None, &names, HashMap::new(), span)?;
        self.mirrors.insert(t, symbol.clone());
        Ok(self.all_sigs[&symbol].clone())
    }

    /// Its body, in which `names` are the types that it names.
    fn mirror_body(&self, t: Type, names: &mut HashMap<String, Type>) -> String {
        let made = |parts: &str, style: &str, above: &str, describes: bool, name: &str| {
            format!("Mirror(__parts: {parts}, {style}, type(of: __x), {above}, {describes}, {name})")
        };
        let plain = |parts: String, style: &str| format!("return {}", made(&parts, style, "[]", true, "\"\""));
        let describes =
            self.conforms_to(t, "CustomStringConvertible") || self.conforms_to(t, "CustomDebugStringConvertible");
        if self.conforms_to(t, "CustomReflectable") {
            return format!("return __x.customMirror.__made({describes})");
        }
        if t.optional_inner().is_some() {
            return format!(
                "if let __v = __x {{\n{}\n}}\n{}",
                plain("[__mirrorPart(\"some\", __v)]".into(), ".optional"),
                plain("[]".into(), ".optional")
            );
        }
        if t.array_elem().is_some() {
            return plain("__x.map { __mirrorPart(nil, $0) }".into(), ".collection");
        }
        if t.dict_types().is_some() {
            return plain("__x.map { __mirrorPart(nil, (key: $0.key, value: $0.value)) }".into(), ".dictionary");
        }
        if let Some(elems) = t.tuple_elems() {
            let parts = elems.iter().enumerate().map(|(i, (label, _))| {
                let label = label.clone().unwrap_or(format!(".{i}"));
                format!("__mirrorPart(\"{label}\", __x.{i})")
            });
            return plain(format!("[{}]", parts.collect::<Vec<_>>().join(", ")), ".tuple");
        }
        let (Type::Struct(id) | Type::Class(id) | Type::Enum(id)) = t else {
            return plain("[]".into(), if t == Type::Void { ".tuple" } else { "nil" });
        };
        let info = self.struct_info(id);
        if info.is_enum && !info.cases.is_empty() {
            let cases = info.cases.iter().map(|c| {
                let (name, n) = (&c.name, c.payload.len());
                let binds: Vec<String> = (0..n).map(|i| format!("let __v{i}")).collect();
                let given = c.payload.iter().enumerate().map(|(i, (l, _))| match l {
                    Some(l) if n > 1 => format!("{l}: __v{i}"),
                    _ => format!("__v{i}"),
                });
                let given = given.collect::<Vec<_>>().join(", ");
                let (pattern, parts) = match n {
                    0 => (String::new(), "[]".to_string()),
                    1 => (format!("({})", binds[0]), format!("[__mirrorPart(\"{name}\", {given})]")),
                    _ => (format!("({})", binds.join(", ")), format!("[__mirrorPart(\"{name}\", ({given}))]")),
                };
                format!(
                    "case .`{name}`{pattern}: return {}",
                    made(&parts, ".enum", "[]", describes, &format!("\"{name}\""))
                )
            });
            return format!("switch __x {{\n{}\n}}", cases.collect::<Vec<_>>().join("\n"));
        }
        // (What the library's own types are made of is not Swift's.)
        let template = info.type_args.as_ref().map_or(info.name.as_str(), |(n, _)| n);
        if self.type_places.get(template).is_some_and(|p| stdlib::is_library(*p)) {
            return match template {
                "Set" => plain("__x.map { __mirrorPart(nil, $0) }".into(), ".`set`"),
                "ContiguousArray" | "ArraySlice" => plain("__x.map { __mirrorPart(nil, $0) }".into(), ".collection"),
                "Range" | "ClosedRange" => plain(
                    "[__mirrorPart(\"lowerBound\", __x.lowerBound), __mirrorPart(\"upperBound\", __x.upperBound)]"
                        .into(),
                    "nil",
                ),
                _ => plain("[]".into(), if info.is_class { ".`class`" } else { ".`struct`" }),
            };
        }
        let fields = |info: &StructInfo| {
            let own = info.fields[info.own_start..].iter().filter(|f| !self.is_noncopyable(f.ty));
            let parts = own.filter_map(|f| {
                let hidden = f.name.contains('$') && !f.name.starts_with(LAZY);
                (!hidden).then(|| format!("__mirrorPart({:?}, __x.{})", f.name, quoted(&f.name)))
            });
            format!("[{}]", parts.collect::<Vec<_>>().join(", "))
        };
        let mut body = String::new();
        let mut above = "[]".to_string();
        let style = if info.is_class { ".`class`" } else { ".`struct`" };
        if info.is_class {
            for (i, s) in self.subclasses(t).into_iter().enumerate().rev() {
                names.insert(format!("__S{i}"), s);
                body += &format!("if let __s = __x as? __S{i} {{ return {MIRROR_OF}(__s) }}\n");
            }
            let mut ups = Vec::new();
            let mut up = info.superclass;
            while let Some(s) = up {
                ups.push(s);
                up = self.struct_info(s).superclass;
            }
            for s in ups.into_iter().rev() {
                let name = format!("__U{}", s.0);
                names.insert(name.clone(), Type::Class(s));
                above = format!(
                    "[Mirror(__parts: {}, {style}, {name}.self, {above}, {describes}, \"\")]",
                    fields(self.struct_info(s))
                );
            }
        }
        body + "return " + &made(&fields(info), style, &above, describes, "\"\"")
    }
}

/// The name of a field as one writes it.
fn quoted(name: &str) -> String {
    match name.strip_prefix(LAZY) {
        Some(n) => format!("{}{n}", opening::LAZY_NAME),
        None => format!("`{name}`"),
    }
}
