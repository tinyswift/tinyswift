//! Conditional compilation: `#if`, `#elseif`, `#else` and `#endif`.
//!
//! Conditions are decided before parsing, and the tokens of the branches
//! not taken are dropped, so a branch may hold anything from whole
//! declarations to a single `.member` line. Those branches must still lex.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{Tok, Token};

/// What conditions can ask about: the target and the `-D` flags.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Conditions {
    /// The target's operating system and architecture, by the names Swift
    /// gives them (`macOS`, `arm64`).
    os: String,
    arch: String,
    /// Names set with `-D`.
    pub defines: Vec<String>,
}

/// The version of Swift whose rules tinyswift follows, for `swift(>=6.0)`.
const SWIFT_VERSION: [u64; 2] = [6, 2];

const DIRECTIVES: [&str; 4] = ["#if", "#elseif", "#else", "#endif"];

impl Default for Conditions {
    /// The machine tinyswift runs on.
    fn default() -> Self {
        Conditions {
            os: swift_os(std::env::consts::OS).into(),
            arch: swift_arch(std::env::consts::ARCH).into(),
            defines: Vec::new(),
        }
    }
}

fn swift_os(os: &str) -> &str {
    match os {
        "linux" => "Linux",
        "macos" | "darwin" | "apple" => "macOS",
        "windows" => "Windows",
        "freebsd" => "FreeBSD",
        "wasi" => "WASI",
        _ => "none",
    }
}

fn swift_arch(arch: &str) -> &str {
    match arch {
        "aarch64" => "arm64",
        "riscv64gc" => "riscv64",
        a => a,
    }
}

impl Conditions {
    /// WebAssembly with WASI, the target of `emit-wasm`.
    pub fn wasi() -> Self {
        Conditions { os: "WASI".into(), arch: "wasm32".into(), defines: Vec::new() }
    }

    /// The conditions for a target triple such as
    /// `aarch64-unknown-linux-gnu`.
    pub fn for_target(triple: &str) -> Self {
        let mut parts = triple.split('-');
        let arch = swift_arch(parts.next().unwrap_or_default()).to_string();
        let known = ["linux", "macos", "darwin", "windows", "freebsd", "wasi"];
        // Systems may come with a version: `darwin23`, `wasip2`.
        let os = parts.find_map(|p| known.into_iter().find(|k| p.starts_with(k))).unwrap_or_default();
        Conditions { os: swift_os(os).into(), arch, defines: Vec::new() }
    }

    pub fn is_wasm(&self) -> bool {
        self.arch == "wasm32"
    }

    /// The module that Swift has for C's library.
    fn c_module(&self) -> &str {
        match self.os.as_str() {
            "Linux" => "Glibc",
            "macOS" => "Darwin",
            "WASI" => "WASILibc",
            _ => "",
        }
    }

    /// Whether addresses have 32 bits.
    fn has_small_pointers(&self) -> bool {
        ["wasm32", "arm", "armv7", "armv7em", "riscv32"].contains(&self.arch.as_str())
    }
}

/// An `#if` whose `#endif` has not come yet.
struct Open {
    span: Span,
    /// Whether the tokens around the `#if` are kept.
    outer: bool,
    /// Whether an earlier branch, or this one, was taken.
    taken: bool,
    active: bool,
    after_else: bool,
}

/// Drops the directives and the branches not taken. `modules` are the
/// modules `import` may name besides the library's.
pub fn resolve(tokens: Vec<Token>, conditions: &Conditions, modules: &[String]) -> Result<Vec<Token>> {
    let mut tokens = chosen(tokens, conditions, modules)?;
    // `import Glibc`: what is known of C's library comes with Foundation.
    for i in 1..tokens.len() {
        if matches!(&tokens[i].tok, Tok::Ident(n) if n == conditions.c_module() && !modules.contains(n))
            && matches!(&tokens[i - 1].tok, Tok::Ident(n) if n == "import")
        {
            tokens[i].tok = Tok::Ident("Foundation".into());
        }
    }
    crate::module_names::expand(&mut tokens, conditions.c_module(), modules);
    Ok(tokens)
}

/// The tokens of the branches that are taken.
fn chosen(tokens: Vec<Token>, conditions: &Conditions, modules: &[String]) -> Result<Vec<Token>> {
    if !tokens.iter().any(|t| directive(t).is_some()) {
        return Ok(tokens);
    }
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut open: Vec<Open> = Vec::new();
    let mut i = 0;
    while i < tokens.len() {
        let t = &tokens[i];
        let Some(name) = directive(t) else {
            if t.tok == Tok::Eof
                && let Some(o) = open.last()
            {
                return Err(Diagnostic::error(o.span, "'#if' without a matching '#endif'"));
            }
            if open.last().is_none_or(|o| o.active) {
                out.push(t.clone());
            }
            i += 1;
            continue;
        };
        if !t.newline_before {
            return Err(Diagnostic::error(t.span, format!("'{name}' must start a line")));
        }
        // The directive's own line.
        let start = i + 1;
        let end = (start..tokens.len()).find(|&j| tokens[j].newline_before).unwrap_or(tokens.len());
        i = end;
        let line = &tokens[start..end];
        let condition = || {
            let mut c = Condition { toks: line, pos: 0, end: t.span, conditions, modules };
            let v = c.or()?;
            match c.toks.get(c.pos) {
                Some(extra) => {
                    Err(Diagnostic::error(extra.span, format!("unexpected token after the '{name}' condition")))
                }
                None => Ok(v),
            }
        };
        if name == "#if" {
            let outer = open.last().is_none_or(|o| o.active);
            let active = condition()? && outer;
            open.push(Open { span: t.span, outer, taken: active, active, after_else: false });
            continue;
        }
        let Some(o) = open.last_mut() else {
            return Err(Diagnostic::error(t.span, format!("'{name}' without a matching '#if'")));
        };
        if name != "#endif" && o.after_else {
            return Err(Diagnostic::error(t.span, format!("'{name}' after '#else'")));
        }
        if name == "#elseif" {
            o.active = condition()? && o.outer && !o.taken;
            o.taken |= o.active;
            continue;
        }
        if let Some(extra) = line.first() {
            return Err(Diagnostic::error(extra.span, format!("unexpected token after '{name}'")));
        }
        if name == "#else" {
            o.active = o.outer && !o.taken;
            o.after_else = true;
        } else {
            open.pop();
        }
    }
    Ok(out)
}

fn directive(t: &Token) -> Option<&str> {
    match &t.tok {
        Tok::Ident(n) if DIRECTIVES.contains(&n.as_str()) => Some(n),
        _ => None,
    }
}

/// A condition being evaluated: `!`, `&&`, `||`, parentheses, `true`,
/// `false`, `-D` names and the platform checks.
struct Condition<'a> {
    toks: &'a [Token],
    pos: usize,
    /// Where to report a condition that ends too early.
    end: Span,
    conditions: &'a Conditions,
    modules: &'a [String],
}

impl Condition<'_> {
    fn eat(&mut self, tok: &Tok) -> bool {
        let hit = self.toks.get(self.pos).is_some_and(|t| t.tok == *tok);
        self.pos += hit as usize;
        hit
    }

    fn next(&mut self, what: &str) -> Result<&Token> {
        let t = self.toks.get(self.pos);
        self.pos += 1;
        t.ok_or_else(|| Diagnostic::error(self.end, format!("expected {what} in the condition")))
    }

    fn or(&mut self) -> Result<bool> {
        let mut v = self.and()?;
        while self.eat(&Tok::OrOr) {
            v |= self.and()?;
        }
        Ok(v)
    }

    fn and(&mut self) -> Result<bool> {
        let mut v = self.unary()?;
        while self.eat(&Tok::AndAnd) {
            v &= self.unary()?;
        }
        Ok(v)
    }

    fn unary(&mut self) -> Result<bool> {
        if self.eat(&Tok::Bang) {
            return Ok(!self.unary()?);
        }
        if self.eat(&Tok::LParen) {
            let v = self.or()?;
            self.close()?;
            return Ok(v);
        }
        let t = self.next("a name")?.clone();
        let name = match &t.tok {
            Tok::True => return Ok(true),
            Tok::False => return Ok(false),
            Tok::Ident(n) => n.clone(),
            _ => return Err(Diagnostic::error(t.span, "invalid conditional compilation expression")),
        };
        if !self.eat(&Tok::LParen) {
            return Ok(self.conditions.defines.contains(&name));
        }
        let v = match name.as_str() {
            "swift" | "compiler" => self.version()?,
            "os" | "arch" | "canImport" | "targetEnvironment" | "hasFeature" | "hasAttribute" | "_runtime"
            | "_endian" | "_pointerBitWidth" => {
                let a = self.next("a name")?;
                let Tok::Ident(arg) = &a.tok else {
                    return Err(Diagnostic::error(a.span, format!("expected a name in '{name}(...)'")));
                };
                let arg = arg.clone();
                match name.as_str() {
                    "os" => arg == self.conditions.os,
                    "arch" => arg == self.conditions.arch,
                    "_runtime" => arg == "_Native",
                    "_endian" => arg == "little",
                    "_pointerBitWidth" => arg == if self.conditions.has_small_pointers() { "_32" } else { "_64" },
                    "canImport" => {
                        crate::parser::LIBRARY_MODULES.contains(&arg.as_str())
                            || arg == self.conditions.c_module()
                            || self.modules.contains(&arg)
                    }
                    _ => false,
                }
            }
            _ => return Err(Diagnostic::error(t.span, format!("unknown platform condition '{name}'"))),
        };
        self.close()?;
        Ok(v)
    }

    fn close(&mut self) -> Result<()> {
        let t = self.next("')'")?;
        if t.tok != Tok::RParen {
            return Err(Diagnostic::error(t.span, "expected ')' in the condition"));
        }
        Ok(())
    }

    /// `>=5.9` or `<6`.
    fn version(&mut self) -> Result<bool> {
        let op = self.next("'>=' or '<'")?;
        let at_least = match op.tok {
            Tok::Ge => true,
            Tok::Lt => false,
            _ => return Err(Diagnostic::error(op.span, "expected '>=' or '<' and a version")),
        };
        // `6.2` lexes as a number, `6.2.1` as several tokens.
        let mut parts = Vec::new();
        let bad = |t: &Token| Diagnostic::error(t.span, "expected a version such as '6.2'");
        loop {
            let t = self.next("a version")?.clone();
            match &t.tok {
                Tok::Int(n) => parts.push(*n as u64),
                Tok::Float(v) => {
                    // The zeros its value lost: `5.10` is not `5.1`.
                    let mut text = format!("{v:?}");
                    while text.len() < t.span.end - t.span.start {
                        text.push('0');
                    }
                    for p in text.split('.') {
                        parts.push(p.parse().map_err(|_| bad(&t))?);
                    }
                }
                _ => return Err(bad(&t)),
            }
            if !self.eat(&Tok::Dot) {
                break;
            }
        }
        while parts.len() > 1 && parts.last() == Some(&0) {
            parts.pop();
        }
        let reached = parts.as_slice() <= SWIFT_VERSION.as_slice();
        Ok(reached == at_least)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The names left of `src` for `conditions`, or the error.
    fn names(src: &str, conditions: &Conditions) -> std::result::Result<String, String> {
        let toks = crate::lexer::lex(src).unwrap();
        let toks = resolve(toks, conditions, &["Net".into()]).map_err(|d| d.message)?;
        let names = toks.iter().filter_map(|t| if let Tok::Ident(n) = &t.tok { Some(n.as_str()) } else { None });
        Ok(names.collect::<Vec<_>>().join(" "))
    }

    #[test]
    fn platforms() {
        let src = "#if os(WASI)\nwasi\n#elseif os(Linux) && !arch(arm64)\nlinux\n#elseif os(macOS)\nmac\n#else\nother\n#endif\nend";
        for (target, want) in [
            ("x86_64-unknown-linux-gnu", "linux end"),
            ("aarch64-unknown-linux-musl", "other end"),
            ("aarch64-apple-darwin23", "mac end"),
            ("wasm32-wasip2", "wasi end"),
            ("thumbv7m-none-eabi", "other end"),
        ] {
            assert_eq!(names(src, &Conditions::for_target(target)).unwrap(), want, "{target}");
        }
        assert_eq!(names(src, &Conditions::wasi()).unwrap(), "wasi end");
    }

    #[test]
    fn conditions() {
        let c = Conditions { defines: vec!["DEBUG".into()], ..Conditions::wasi() };
        for (cond, want) in [
            ("DEBUG", true),
            ("RELEASE", false),
            ("!RELEASE && (DEBUG || false)", true),
            ("true && !true", false),
            ("swift(>=5.9)", true),
            ("swift(>=6)", true),
            ("swift(>=6.2.0)", true),
            ("swift(>=6.10)", false),
            ("compiler(<6.2)", false),
            ("canImport(Foundation)", true),
            ("canImport(Net) && !canImport(UIKit)", true),
            ("arch(wasm32)", true),
            ("_runtime(_ObjC) || !_endian(little) || _pointerBitWidth(_64)", false),
        ] {
            let src = format!("#if {cond}\nyes\n#endif");
            assert_eq!(names(&src, &c).unwrap() == "yes", want, "{cond}");
        }
    }

    #[test]
    fn nesting() {
        let src = "#if A\n#if B\nab\n#else\na\n#endif\n#else\n#if B\nb\n#else\nneither\n#endif\n#endif";
        for (defines, want) in [("A B", "ab"), ("A", "a"), ("B", "b"), ("", "neither")] {
            let defines = defines.split(' ').map(String::from).collect();
            assert_eq!(names(src, &Conditions { defines, ..Conditions::wasi() }).unwrap(), want);
        }
    }

    #[test]
    fn errors() {
        for (src, want) in [
            ("#if A\nx", "'#if' without a matching '#endif'"),
            ("#endif", "'#endif' without a matching '#if'"),
            ("#if A\n#else\n#else\n#endif", "'#else' after '#else'"),
            ("#if\n#endif", "expected a name in the condition"),
            ("#if os(Linux\n#endif", "expected ')' in the condition"),
            ("#if A B\n#endif", "unexpected token after the '#if' condition"),
            ("#if vendor(x)\n#endif", "unknown platform condition 'vendor'"),
            ("x #if A\n#endif", "'#if' must start a line"),
        ] {
            assert_eq!(names(src, &Conditions::wasi()).unwrap_err(), want, "{src}");
        }
    }
}
