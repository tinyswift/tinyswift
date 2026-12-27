//! `tinyswift import-c header.h`: Swift declarations for a C header's
//! functions, structs and integer constants, so C libraries can be called
//! without writing `@_extern(c)` declarations by hand. It understands the
//! common subset of headers: prototypes with integer, floating-point,
//! `bool` and pointer types (pointers to pointers too); structs of those (`struct s {...};` and
//! `typedef struct {...} s;`); `enum`s and `#define NAME <integer>`.
//! Anything else becomes a `// skipped:` comment saying why.
//!
//! When a C compiler is available the header is preprocessed first
//! (`cc -E -dD`), so headers that build declarations with macros work, and
//! the types of the headers it includes are known; only the declarations
//! of the header itself are imported.
//!
//! selfhost/driver/cheader.swift is the same in tinyswift: a change here
//! must be made there too.

use std::collections::HashMap;

/// A C type, as far as Swift can represent it.
#[derive(Clone, Debug, PartialEq)]
enum CType {
    Void,
    Named(String),
    Pointer(Box<CType>, bool),
    /// `void *` (mutable) or `const void *`; `OpaquePointer` for pointers
    /// to structs the header doesn't define.
    Raw(bool),
    Opaque,
}

struct Importer {
    /// Struct tags and typedef names: their Swift names.
    structs: HashMap<String, String>,
    /// `typedef <scalar> name;`
    aliases: HashMap<String, CType>,
    /// Struct tags with a definition, even one that couldn't be imported.
    complete: std::collections::HashSet<String>,
    /// `typedef struct tag alias;` seen before the struct: alias → tag.
    forward: HashMap<String, String>,
    out: Vec<String>,
}

/// Removes comments and joins continued lines. What looks like a comment in
/// a string (`#define ALL "/*"`) stays.
fn strip_comments(src: &str) -> String {
    let mut out = Vec::with_capacity(src.len());
    let b = src.as_bytes();
    let mut i = 0;
    // The quote that ends the string or character here.
    let mut quote = None;
    while i < b.len() {
        if b[i] == b'\\' && b.get(i + 1) == Some(&b'\n') {
            i += 2;
        } else if let Some(q) = quote {
            if b[i] == b'\\' && i + 1 < b.len() {
                out.push(b[i]);
                i += 1;
            } else if b[i] == q || b[i] == b'\n' {
                quote = None;
            }
            out.push(b[i]);
            i += 1;
        } else if b[i] == b'/' && b.get(i + 1) == Some(&b'*') {
            i += 2;
            while i + 1 < b.len() && !(b[i] == b'*' && b[i + 1] == b'/') {
                i += 1;
            }
            i += 2;
            out.push(b' ');
        } else if b[i] == b'/' && b.get(i + 1) == Some(&b'/') {
            while i < b.len() && b[i] != b'\n' {
                i += 1;
            }
        } else {
            if b[i] == b'"' || b[i] == b'\'' {
                quote = Some(b[i]);
            }
            out.push(b[i]);
            i += 1;
        }
    }
    String::from_utf8_lossy(&out).into_owned()
}

/// Whether `c` can be in a C identifier or number. As C compilers do, this
/// takes everything outside ASCII for a letter.
fn is_word(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_' || !c.is_ascii()
}

/// Splits C source into identifiers, numbers and punctuation.
fn tokens(src: &str) -> Vec<String> {
    let mut out = Vec::new();
    let cs: Vec<char> = src.chars().collect();
    let mut i = 0;
    while i < cs.len() {
        let c = cs[i];
        if is_word(c) {
            let s = i;
            while i < cs.len() && is_word(cs[i]) {
                i += 1;
            }
            out.push(cs[s..i].iter().collect());
        } else {
            if !is_space(c) {
                out.push(c.to_string());
            }
            i += 1;
        }
    }
    out
}

fn is_space(c: char) -> bool {
    matches!(c, ' ' | '\t'..='\r')
}

/// Whether `t` is a name, not a number or punctuation.
fn is_name(t: &str) -> bool {
    t.chars().next().is_some_and(|c| is_word(c) && !c.is_ascii_digit())
}

/// The value of a C integer constant, `42`, `052` or `0x2aUL`, and how Swift
/// writes it.
fn integer(text: &str) -> Option<(i64, String)> {
    let digits = text.trim_end_matches(['u', 'U', 'l', 'L']);
    let (prefix, radix, digits) = if let Some(d) = digits.strip_prefix("0x").or(digits.strip_prefix("0X")) {
        ("0x", 16, d)
    } else if digits.len() > 1 && digits.starts_with('0') {
        ("0o", 8, &digits[1..])
    } else {
        ("", 10, digits)
    };
    if !digits.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    Some((i64::from_str_radix(digits, radix).ok()?, format!("{prefix}{digits}")))
}

/// Drops what system headers wrap declarations in: attributes and asm
/// labels with their arguments, `restrict`, and all-capitals macros such as
/// `__BEGIN_DECLS` and `__THROW` (headers are read without the
/// preprocessor).
fn without_noise(toks: Vec<String>) -> Vec<String> {
    let with_args = |t: &str| {
        matches!(t, "__attribute__" | "__attribute" | "__asm__" | "__asm" | "asm" | "__declspec")
            || t.starts_with("__attr_")
            || t.starts_with("__nonnull")
            || t.starts_with("__fortified_attr")
    };
    let dropped = |t: &str| {
        matches!(t, "__restrict" | "restrict" | "__restrict__" | "__extension__" | "_Noreturn" | "__inline" | "__wur")
            || (t.starts_with("__")
                && t.len() > 2
                && t[2..].chars().all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || c == '_'))
    };
    let mut out = Vec::with_capacity(toks.len());
    let mut i = 0;
    while i < toks.len() {
        let t = toks[i].as_str();
        if with_args(t) && toks.get(i + 1).is_some_and(|n| n == "(") {
            let mut depth = 0;
            i += 1;
            while i < toks.len() {
                match toks[i].as_str() {
                    "(" => depth += 1,
                    ")" => {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                    }
                    _ => {}
                }
                i += 1;
            }
            i += 1;
            continue;
        }
        if dropped(t) || with_args(t) {
            i += 1;
            continue;
        }
        out.push(toks[i].clone());
        i += 1;
    }
    out
}

/// The Swift name of a C scalar type, as Swift imports it.
fn scalar(words: &[&str]) -> Option<&'static str> {
    let unsigned = words.contains(&"unsigned");
    let rest: Vec<&str> = words.iter().copied().filter(|w| !matches!(*w, "unsigned" | "signed" | "int")).collect();
    let has_int = words.contains(&"int");
    Some(match (unsigned, rest.as_slice()) {
        (_, ["void"]) => return None,
        (false, ["char"]) => "Int8",
        (true, ["char"]) => "UInt8",
        (false, ["short"]) => "Int16",
        (true, ["short"]) => "UInt16",
        (false, []) if has_int || words.contains(&"signed") => "Int32",
        (true, []) => "UInt32",
        (false, ["long"]) => "Int",
        (true, ["long"]) => "UInt",
        (false, ["long", "long"]) => "Int64",
        (true, ["long", "long"]) => "UInt64",
        (_, ["float"]) => "Float",
        (_, ["double"]) => "Double",
        (_, ["bool"] | ["_Bool"]) => "Bool",
        (_, ["int8_t"]) => "Int8",
        (_, ["int16_t"]) => "Int16",
        (_, ["int32_t"]) => "Int32",
        (_, ["int64_t"]) => "Int64",
        (_, ["uint8_t"]) => "UInt8",
        (_, ["uint16_t"]) => "UInt16",
        (_, ["uint32_t"]) => "UInt32",
        (_, ["uint64_t"]) => "UInt64",
        (_, ["size_t"] | ["ssize_t"] | ["ptrdiff_t"] | ["intptr_t"]) => "Int",
        (_, ["uintptr_t"]) => "UInt",
        _ => return None,
    })
}

impl Importer {
    /// The type spelled by `words` (`const unsigned int`, `struct point`)
    /// followed by `stars` pointer levels (`consts[i]`: pointee is const).
    fn ctype(&self, words: &[&str], stars: &[bool]) -> Result<CType, String> {
        let is_const = words.contains(&"const");
        let words: Vec<&str> =
            words.iter().copied().filter(|w| !matches!(*w, "const" | "volatile" | "extern")).collect();
        let mut t = if words == ["void"] {
            CType::Void
        } else if let [tag, name] = words.as_slice()
            && *tag == "struct"
        {
            match self.structs.get(*name) {
                Some(s) => CType::Named(s.clone()),
                // A pointer to an incomplete struct: a handle.
                None if !stars.is_empty() && !self.complete.contains(*name) => {
                    let mut t = CType::Opaque;
                    let mut const_pointee = stars[0];
                    for &c in &stars[1..] {
                        t = CType::Pointer(Box::new(t), !const_pointee);
                        const_pointee = c;
                    }
                    return Ok(t);
                }
                None => return Err(format!("struct '{name}' is not supported")),
            }
        } else if let [name] = words.as_slice()
            && let Some(s) = self.structs.get(*name)
        {
            CType::Named(s.clone())
        } else if let [name] = words.as_slice()
            && let Some(tag) = self.forward.get(*name)
        {
            return self.ctype(&["struct", tag], stars);
        } else if let [name] = words.as_slice()
            && let Some(a) = self.aliases.get(*name)
        {
            a.clone()
        } else {
            match scalar(&words) {
                Some(s) => CType::Named(s.into()),
                None => return Err(format!("type '{}' is not supported", words.join(" "))),
            }
        };
        let mut const_pointee = is_const;
        for &c in stars {
            if t == CType::Void {
                t = CType::Raw(!const_pointee);
                const_pointee = c;
                continue;
            }
            t = CType::Pointer(Box::new(t), !const_pointee);
            const_pointee = c;
        }
        Ok(t)
    }

    fn swift(t: &CType) -> String {
        match t {
            CType::Void => "Void".into(),
            CType::Named(n) => n.clone(),
            CType::Pointer(p, true) => format!("UnsafeMutablePointer<{}>", Self::swift(p)),
            CType::Pointer(p, false) => format!("UnsafePointer<{}>", Self::swift(p)),
            CType::Raw(true) => "UnsafeMutableRawPointer".into(),
            CType::Raw(false) => "UnsafeRawPointer".into(),
            CType::Opaque => "OpaquePointer".into(),
        }
    }

    /// Splits `const char *name` into type words, pointer levels and name.
    fn declarator(toks: &[String]) -> Option<(Vec<&str>, Vec<bool>, String)> {
        let name = toks.last()?.clone();
        if !is_name(&name) {
            return None;
        }
        let mut words = Vec::new();
        let mut stars = Vec::new();
        for t in &toks[..toks.len() - 1] {
            match t.as_str() {
                "*" => stars.push(false),
                "const" if !stars.is_empty() => *stars.last_mut().unwrap() = true,
                w => words.push(w),
            }
        }
        Some((words, stars, name))
    }

    /// `struct tag { fields }` as a Swift struct named `name`.
    fn structure(&mut self, name: &str, body: &[String]) -> bool {
        let mut fields = Vec::new();
        for decl in body.split(|t| t == ";").filter(|d| !d.is_empty()) {
            // `int32_t v[4]`: a C array, imported as Swift does, as a tuple.
            if let [rest @ .., open, n, close] = decl
                && open == "["
                && close == "]"
                && !rest.iter().any(|t| t == "," || t == "[")
                && let Ok(n) = n.parse::<usize>()
                && (1..=64).contains(&n)
                && let Some((words, stars, field)) = Self::declarator(rest)
            {
                match self.ctype(&words, &stars) {
                    Ok(t) => {
                        let elem = Self::swift(&t);
                        fields.push(format!("    var {}: ({})", swift_ident(&field), vec![elem; n].join(", ")));
                        continue;
                    }
                    Err(e) => {
                        self.out.push(format!("// skipped: struct {name}: {e}"));
                        return false;
                    }
                }
            }
            if decl.iter().any(|t| t == "[" || t == "(" || t == ":" || t == "{") {
                self.out.push(format!("// skipped: struct {name}: multi-dimensional or large arrays, bit fields, function pointers and nested structs are not supported yet"));
                return false;
            }
            // `int x, y;`
            let parts: Vec<&[String]> = decl.split(|t| t == ",").collect();
            let Some((words, stars, first)) = Self::declarator(parts[0]) else { return false };
            let mut names = vec![(stars, first)];
            for p in &parts[1..] {
                let stars = p.iter().filter(|t| *t == "*").map(|_| false).collect();
                names.push((stars, p.last().cloned().unwrap_or_default()));
            }
            for (stars, n) in names {
                match self.ctype(&words, &stars) {
                    Ok(t) => fields.push(format!("    var {}: {}", swift_ident(&n), Self::swift(&t))),
                    Err(e) => {
                        self.out.push(format!("// skipped: struct {name}: {e}"));
                        return false;
                    }
                }
            }
        }
        self.out.push(format!("struct {name} {{\n{}\n}}", fields.join("\n")));
        true
    }

    fn function(&mut self, toks: &[String]) {
        let Some(open) = toks.iter().position(|t| t == "(") else { return };
        let Some((words, stars, name)) = Self::declarator(&toks[..open]) else { return };
        if words.contains(&"static") || words.contains(&"inline") {
            return;
        }
        let close = toks.iter().rposition(|t| t == ")").unwrap_or(toks.len());
        let ret = match self.ctype(&words, &stars) {
            Ok(t) => t,
            Err(e) => return self.out.push(format!("// skipped: {name}: {e}")),
        };
        if close < open {
            return;
        }
        let inner = &toks[open + 1..close];
        let mut params = Vec::new();
        if !(inner.is_empty() || inner == ["void"]) {
            for (i, p) in split_top(inner).into_iter().enumerate() {
                if p == ["."; 3] {
                    return self.out.push(format!("// skipped: {name}: variadic C functions are not supported"));
                }
                // A function pointer: `int (*cmp)(const void *, const void *)`.
                if p.iter().any(|t| t == "(") {
                    match self.callback(p) {
                        Ok((n, t)) => {
                            let n = if n.is_empty() { format!("arg{i}") } else { n };
                            params.push(format!("_ {}: {t}", swift_ident(&n)));
                            continue;
                        }
                        Err(e) => return self.out.push(format!("// skipped: {name}: {e}")),
                    }
                }
                // A parameter may be unnamed (`int`, `char *`).
                let last = p.last().map(String::as_str).unwrap_or("");
                let type_word = |w: &str| {
                    matches!(w, "*" | "const" | "volatile" | "unsigned" | "signed" | "int" | "long" | "short" | "char")
                        || scalar(&[w]).is_some()
                        || self.aliases.contains_key(w)
                        || self.structs.contains_key(w)
                };
                let named = p.len() > 1 && !type_word(last) && p[p.len() - 2] != "struct";
                let owned: Vec<String> = if named { p.to_vec() } else { [p, &["_".to_string()]].concat() };
                let Some((words, stars, pname)) = Self::declarator(&owned) else { return };
                match self.ctype(&words, &stars) {
                    Ok(t) => {
                        let n = if pname.is_empty() || pname == "_" { format!("arg{i}") } else { pname };
                        params.push(format!("_ {}: {}", swift_ident(&n), Self::swift(&t)));
                    }
                    Err(e) => return self.out.push(format!("// skipped: {name}: {e}")),
                }
            }
        }
        let ret = if ret == CType::Void { String::new() } else { format!(" -> {}", Self::swift(&ret)) };
        self.out.push(format!("@_extern(c)\nfunc {}({}){ret}", name, params.join(", ")));
    }

    /// A function pointer parameter, `ret (*name)(params)`: its name and
    /// its Swift type, `@convention(c) (A, B) -> R`. Like Swift, `void *`
    /// arguments become optional raw pointers; C callbacks only take C
    /// scalars and raw pointers.
    fn callback(&self, p: &[String]) -> Result<(String, String), String> {
        let unsupported = || "function pointers of this form are not supported".to_string();
        let open = p.iter().position(|t| t == "(").ok_or_else(unsupported)?;
        let close = p[open..].iter().position(|t| t == ")").map(|i| i + open).ok_or_else(unsupported)?;
        if p.get(open + 1).map(String::as_str) != Some("*")
            || p.get(close + 1).map(String::as_str) != Some("(")
            || p.last().map(String::as_str) != Some(")")
        {
            return Err(unsupported());
        }
        let name = if close == open + 3 { p[open + 2].clone() } else { String::new() };
        let value = |toks: &[String]| -> Result<String, String> {
            let mut words = Vec::new();
            let mut stars = Vec::new();
            for t in toks {
                match t.as_str() {
                    "*" => stars.push(false),
                    "const" if !stars.is_empty() => *stars.last_mut().unwrap() = true,
                    w => words.push(w),
                }
            }
            let t = self.ctype(&words, &stars)?;
            Ok(match t {
                CType::Void => "Void".into(),
                CType::Raw(_) | CType::Opaque => format!("{}?", Self::swift(&t)),
                CType::Pointer(..) => return Err("callbacks taking typed pointers are not supported yet".into()),
                _ => Self::swift(&t),
            })
        };
        let ret = value(&p[..open])?;
        let inner = &p[close + 2..p.len() - 1];
        let mut params = Vec::new();
        if !(inner.is_empty() || inner == ["void"]) {
            for q in split_top(inner) {
                // Drop a parameter name: the last word, after a type.
                let named = q.len() > 1
                    && q.last().is_some_and(|w| w.chars().all(is_word))
                    && scalar(&[q.last().unwrap().as_str()]).is_none()
                    && !matches!(
                        q.last().unwrap().as_str(),
                        "int" | "long" | "short" | "char" | "void" | "unsigned" | "signed"
                    )
                    && !self.aliases.contains_key(q.last().unwrap().as_str())
                    && !self.structs.contains_key(q.last().unwrap().as_str());
                params.push(value(if named { &q[..q.len() - 1] } else { q })?);
            }
        }
        Ok((name, format!("@convention(c) ({}) -> {ret}", params.join(", "))))
    }
}

/// Splits a parameter list at its top-level commas.
fn split_top(toks: &[String]) -> Vec<&[String]> {
    let mut out = Vec::new();
    let (mut depth, mut start) = (0, 0);
    for (i, t) in toks.iter().enumerate() {
        match t.as_str() {
            "(" => depth += 1,
            ")" => depth -= 1,
            "," if depth == 0 => {
                out.push(&toks[start..i]);
                start = i + 1;
            }
            _ => {}
        }
    }
    out.push(&toks[start..]);
    out
}

/// Replaces the declarations of `swift` (as `import` returns it) that
/// clash with tinyswift's own library, such as `abs`, with `// skipped:`
/// comments, so the output always compiles.
pub fn without_clashes(mut swift: String) -> String {
    for _ in 0..100 {
        let Err(d) = crate::check(&swift) else { break };
        if !(d.message.contains("already declared") || d.message.contains("invalid redeclaration")) {
            break;
        }
        // Declarations are separated by blank lines.
        let start = swift[..d.span.start].rfind("\n\n").map_or(0, |p| p + 2);
        let end = swift[d.span.start..].find("\n\n").map_or(swift.len(), |p| d.span.start + p);
        let name = swift[d.span.start..d.span.end].to_string();
        swift.replace_range(start..end, &format!("// skipped: {name}: tinyswift's library already declares it"));
    }
    swift
}

/// A name reserved for the C implementation (`__x`, `_X`).
fn reserved(name: &str) -> bool {
    name.starts_with("__") || (name.starts_with('_') && name[1..].starts_with(|c: char| c.is_ascii_uppercase()))
}

/// A C name that is a Swift keyword, in backquotes.
fn swift_ident(n: &str) -> String {
    const KEYWORDS: [&str; 13] =
        ["in", "func", "var", "let", "self", "class", "struct", "protocol", "inout", "is", "as", "where", "repeat"];
    if KEYWORDS.contains(&n) { format!("`{n}`") } else { n.to_string() }
}

/// Marks the start of the imported header's own lines in the token stream.
const MAIN: &str = "__ts_main_file";
/// Marks the start of lines from other files (included headers).
const OTHER: &str = "__ts_other_file";

/// The Swift source for the C header `src`, read as written.
pub fn import(src: &str, header: &str) -> String {
    convert(src, header, None)
}

/// The Swift source for a header from the output of `cc -E -dD` on it
/// (`cpp`); `path` is the header's path as given to the compiler.
pub fn import_preprocessed(cpp: &str, path: &str, header: &str) -> String {
    convert(cpp, header, Some(path))
}

fn convert(src: &str, header: &str, main_path: Option<&str>) -> String {
    let src = strip_comments(src);
    let mut im = Importer {
        structs: HashMap::new(),
        aliases: HashMap::new(),
        complete: std::collections::HashSet::new(),
        forward: HashMap::new(),
        out: Vec::new(),
    };
    let mut code = String::new();
    let mut in_main = true;
    let mut stack: Vec<bool> = Vec::new();
    let mut extra: HashMap<String, String> = HashMap::new();
    for line in src.lines() {
        let l = line.trim_start_matches(is_space);
        if let Some(rest) = l.strip_prefix('#') {
            let words: Vec<&str> = rest.split(is_space).filter(|w| !w.is_empty()).collect();
            // A line marker, `# 12 "file.h" 2`.
            if let (Some(path), Some(n)) = (main_path, words.first())
                && n.chars().all(|c| c.is_ascii_digit())
            {
                let file = words.get(1).map_or("", |f| f.trim_matches('"'));
                // Flag 1 enters an included file, 2 returns to the includer.
                let flags = &words[2.min(words.len())..];
                if flags.contains(&"1") {
                    // glibc puts a header's declarations in `bits/` files it
                    // includes (`math.h` → `bits/mathcalls.h`): those count
                    // as the header's own.
                    let parent = stack.last().copied().unwrap_or(false);
                    stack.push(parent && file.contains("/bits/") || file == path);
                } else if flags.contains(&"2") {
                    stack.pop();
                } else if let Some(top) = stack.last_mut() {
                    // A line-number reset within a file, or `<built-in>`.
                    if file == path || file.starts_with('<') {
                        *top = file == path;
                    }
                } else {
                    stack.push(file == path);
                }
                let now = stack.last().copied().unwrap_or(false);
                if now != in_main {
                    code.push_str(if now { MAIN } else { OTHER });
                    code.push('\n');
                    in_main = now;
                }
                continue;
            }
            if !in_main {
                continue;
            }
            if let ["define", name, value] = words.as_slice()
                && name.chars().all(is_word)
            {
                let v = value.trim_start_matches('(').trim_end_matches(')');
                let (sign, v) = v.strip_prefix('-').map_or(("", v), |v| ("-", v));
                if let Some((_, v)) = integer(v) {
                    im.out.push(format!("let {name} = {sign}{v}"));
                }
            }
            continue;
        }
        code.push_str(line);
        code.push('\n');
    }
    // Drop the file markers, remembering which tokens are the header's own.
    let mut toks = Vec::new();
    let mut own = Vec::new();
    let mut main = main_path.is_none();
    for t in without_noise(tokens(&code)) {
        match t.as_str() {
            MAIN => main = true,
            OTHER => main = false,
            _ => {
                toks.push(t);
                own.push(main);
            }
        }
    }
    let mut i = 0;
    while i < toks.len() {
        // `extern "C" {` (C++ guards).
        if toks[i] == "extern" && toks.get(i + 1).is_some_and(|t| t == "\"") {
            let mut j = i + 2;
            while j < toks.len() && toks[j] != "\"" {
                j += 1;
            }
            i = j + 1;
            if toks.get(i).is_some_and(|t| t == "{") {
                i += 1;
            }
            continue;
        }
        if toks[i] == "}" {
            i += 1;
            continue;
        }
        // One declaration, up to `;` at depth 0 (or a function body).
        let start = i;
        let mut depth = 0;
        let mut body = None;
        while i < toks.len() {
            match toks[i].as_str() {
                "{" => {
                    if depth == 0 {
                        body = Some(i - start);
                    }
                    depth += 1;
                }
                "}" => {
                    depth -= 1;
                    if depth == 0 && toks[start..start + body.unwrap_or(0)].contains(&")".to_string()) {
                        // An inline function's body.
                        break;
                    }
                }
                ";" if depth == 0 => break,
                _ => {}
            }
            i += 1;
        }
        let decl = &toks[start..i.min(toks.len())];
        i += 1;
        if decl.is_empty() {
            continue;
        }
        // Declarations of included headers are read for their types only.
        let emitted = im.out.len();
        let keep = own[start];
        let is_typedef = decl[0] == "typedef";
        let d = if is_typedef { &decl[1..] } else { decl };
        match (d.first().map(String::as_str), body) {
            (Some("struct"), Some(b)) if !decl[..b].contains(&"(".to_string()) => {
                let b = b - (decl.len() - d.len());
                let tag = if b >= 2 { Some(d[1].clone()) } else { None };
                let close = d.iter().rposition(|t| t == "}").unwrap_or(d.len());
                let alias = if is_typedef { d.get(close + 1).cloned() } else { None };
                let Some(name) = alias.clone().or(tag.clone()) else { continue };
                if close <= b {
                    continue;
                }
                if let Some(t) = &tag {
                    im.structs.insert(t.clone(), name.clone());
                    im.complete.insert(t.clone());
                }
                im.complete.insert(name.clone());
                im.structs.insert(name.clone(), name.clone());
                if !im.structure(&name, &d[b + 1..close]) {
                    // Pointers to it can't be imported either.
                    im.structs.retain(|_, v| *v != name);
                }
            }
            (Some("enum"), Some(b)) => {
                let b = b - (decl.len() - d.len());
                let close = d.iter().rposition(|t| t == "}").unwrap_or(d.len());
                if close <= b {
                    continue;
                }
                // The next value, if it is known.
                let mut next = Some(0);
                for case in split_top(&d[b + 1..close]).into_iter().filter(|c| !c.is_empty()) {
                    let name = &case[0];
                    let given = case.len() > 1;
                    if given {
                        let text = |i: usize| case.get(i).map_or("", String::as_str);
                        let (sign, number) = if text(2) == "-" { (-1, 3) } else { (1, 2) };
                        next = integer(text(number))
                            .filter(|_| text(1) == "=" && case.len() == number + 1)
                            .map(|(n, _)| sign * n);
                    }
                    let Some(value) = next.filter(|&n| i32::try_from(n).is_ok()) else {
                        im.out.push(if given || next.is_some() {
                            format!("// skipped: {name}: only integer enum values of 32 bits are supported")
                        } else {
                            format!("// skipped: {name}: it follows an enum value that is not supported")
                        });
                        next = None;
                        continue;
                    };
                    im.out.push(format!("let {name}: Int32 = {value}"));
                    next = Some(value + 1);
                }
                if is_typedef && let Some(alias) = d.get(close + 1) {
                    im.aliases.insert(alias.clone(), CType::Named("Int32".into()));
                }
            }
            (_, None) if is_typedef && !d.contains(&"(".to_string()) => {
                // `typedef unsigned int u32;`, `typedef struct point point_t;`
                // Standard names (`size_t`, `int32_t`) keep their Swift mapping.
                if let Some((words, stars, name)) = Importer::declarator(d)
                    && scalar(&[name.as_str()]).is_none()
                {
                    // `typedef struct tag alias;` before (or without) the
                    // struct's definition.
                    if let ["struct", tag] = words.as_slice()
                        && stars.is_empty()
                        && !im.structs.contains_key(*tag)
                    {
                        im.forward.insert(name, tag.to_string());
                        continue;
                    }
                    match im.ctype(&words, &stars) {
                        Ok(t @ CType::Named(_)) if im.structs.contains_key(&Importer::swift(&t)) => {
                            im.structs.insert(name, Importer::swift(&t));
                        }
                        Ok(t) => {
                            im.aliases.insert(name, t);
                        }
                        Err(e) => im.out.push(format!("// skipped: typedef {name}: {e}")),
                    }
                }
            }
            (_, None) if d.contains(&"(".to_string()) && !is_typedef => {
                let name = d.iter().position(|t| t == "(").and_then(|p| p.checked_sub(1)).map(|p| d[p].as_str());
                if keep && !name.is_some_and(reserved) {
                    im.function(d)
                }
            }
            (_, Some(_)) if d.contains(&"(".to_string()) => {}
            _ => {}
        }
        if !keep {
            // Structs of included headers are imported if the header uses them.
            for line in im.out.drain(emitted..).collect::<Vec<_>>() {
                if let Some(name) = line.strip_prefix("struct ").and_then(|s| s.split(' ').next()) {
                    extra.insert(name.to_string(), line);
                }
            }
        }
    }
    let mut needed: Vec<String> = Vec::new();
    let mut work: Vec<String> = im.out.clone();
    while let Some(line) = work.pop() {
        for word in line.split(|c: char| !is_word(c)) {
            if let Some(s) = extra.remove(word) {
                work.push(s.clone());
                needed.push(s);
            }
        }
    }
    needed.reverse();
    needed.append(&mut im.out);
    im.out = needed;
    // Names reserved for the implementation are not imported, nor names
    // declared twice (an enum case and a `#define` of the same constant).
    let mut lets = std::collections::HashSet::new();
    im.out.retain(|line| {
        if let Some(name) = line.strip_prefix("let ").and_then(|s| s.split([':', ' ']).next())
            && !lets.insert(name.to_string())
        {
            return false;
        }
        let subject = line
            .strip_prefix("// skipped: ")
            .map(|s| s.trim_start_matches("typedef ").trim_start_matches("struct "))
            .or(line.strip_prefix("let "))
            .map(|s| s.split([':', ' ']).next().unwrap_or(""));
        !subject.is_some_and(reserved)
    });
    format!("// Generated by `tinyswift import-c {header}`.\n\n{}\n", im.out.join("\n\n"))
}
