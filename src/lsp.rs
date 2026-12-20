//! `tinyswift lsp`: a Language Server Protocol server over stdin/stdout.
//!
//! It keeps the open documents, type-checks the module a document belongs
//! to (the whole package when it is in one, with the editor's unsaved text)
//! after every change and publishes the diagnostic, and answers
//! formatting (`tinyswift fmt`), document symbols, go-to-definition and
//! hover (the declaration of the name under the cursor).

use std::collections::{HashMap, HashSet};
use std::io::{self, BufRead, Write};
use std::path::{Path, PathBuf};

use crate::ast::{FuncDecl, Item, StmtKind};
use crate::diag::{SourceFile, Span};
use crate::json::Json;
use crate::lexer::{self, Tok};
use crate::package::{MANIFEST, Package};

/// Serves one client until it sends `exit` or closes the input.
pub fn serve(input: impl BufRead, mut output: impl Write) -> io::Result<()> {
    let mut server = Server { docs: HashMap::new(), published: HashSet::new(), out: Vec::new() };
    let mut input = input;
    while let Some(msg) = read_message(&mut input)? {
        let Ok(msg) = Json::parse(&msg) else { continue };
        let method = msg.get("method").and_then(Json::as_str).unwrap_or("").to_string();
        if method == "exit" {
            break;
        }
        let id = msg.get("id").cloned();
        let params = msg.get("params").cloned().unwrap_or(Json::Null);
        let result = server.handle(&method, &params);
        if let Some(id) = id {
            let reply = match result {
                Some(r) => Json::obj(vec![("jsonrpc", Json::str("2.0")), ("id", id), ("result", r)]),
                None => Json::obj(vec![
                    ("jsonrpc", Json::str("2.0")),
                    ("id", id),
                    (
                        "error",
                        Json::obj(vec![
                            ("code", Json::num(-32601)),
                            ("message", Json::str(format!("unknown method '{method}'"))),
                        ]),
                    ),
                ]),
            };
            server.out.push(reply);
        }
        for m in server.out.drain(..) {
            let body = m.to_string();
            write!(output, "Content-Length: {}\r\n\r\n{body}", body.len())?;
        }
        output.flush()?;
    }
    Ok(())
}

fn read_message(input: &mut impl BufRead) -> io::Result<Option<String>> {
    let mut len = None;
    loop {
        let mut line = String::new();
        if input.read_line(&mut line)? == 0 {
            return Ok(None);
        }
        let line = line.trim_end();
        if line.is_empty() {
            if len.is_some() {
                break;
            }
            continue;
        }
        if let Some(v) = line.strip_prefix("Content-Length:") {
            len = v.trim().parse::<usize>().ok();
        }
    }
    let mut body = vec![0; len.unwrap()];
    input.read_exact(&mut body)?;
    Ok(Some(String::from_utf8_lossy(&body).into_owned()))
}

struct Server {
    /// Open documents by URI.
    docs: HashMap<String, String>,
    /// URIs with diagnostics showing.
    published: HashSet<String>,
    /// Messages to send.
    out: Vec<Json>,
}

/// A declaration, for symbols, definitions and hover.
struct Symbol {
    name: String,
    kind: u32,
    range: Span,
    selection: Span,
    children: Vec<Symbol>,
}

// LSP SymbolKind values.
const CLASS: u32 = 5;
const METHOD: u32 = 6;
const PROPERTY: u32 = 7;
const CONSTRUCTOR: u32 = 9;
const ENUM: u32 = 10;
const INTERFACE: u32 = 11;
const FUNCTION: u32 = 12;
const VARIABLE: u32 = 13;
const ENUM_MEMBER: u32 = 22;
const STRUCT: u32 = 23;
const TYPE_PARAMETER: u32 = 26;

impl Server {
    fn handle(&mut self, method: &str, params: &Json) -> Option<Json> {
        let uri = params.at(&["textDocument", "uri"]).and_then(Json::as_str).unwrap_or("").to_string();
        match method {
            "initialize" => Some(Json::obj(vec![
                (
                    "capabilities",
                    Json::obj(vec![
                        (
                            "textDocumentSync",
                            Json::obj(vec![("openClose", Json::Bool(true)), ("change", Json::num(1))]),
                        ),
                        ("documentFormattingProvider", Json::Bool(true)),
                        ("documentSymbolProvider", Json::Bool(true)),
                        ("definitionProvider", Json::Bool(true)),
                        ("hoverProvider", Json::Bool(true)),
                    ]),
                ),
                (
                    "serverInfo",
                    Json::obj(vec![
                        ("name", Json::str("tinyswift")),
                        ("version", Json::str(env!("CARGO_PKG_VERSION"))),
                    ]),
                ),
            ])),
            "shutdown" => Some(Json::Null),
            "textDocument/didOpen" => {
                let text = params.at(&["textDocument", "text"]).and_then(Json::as_str).unwrap_or("");
                self.docs.insert(uri.clone(), text.to_string());
                self.check(&uri);
                Some(Json::Null)
            }
            "textDocument/didChange" => {
                let changes = params.get("contentChanges").and_then(Json::as_array).unwrap_or(&[]);
                if let Some(text) = changes.last().and_then(|c| c.get("text")).and_then(Json::as_str) {
                    self.docs.insert(uri.clone(), text.to_string());
                    self.check(&uri);
                }
                Some(Json::Null)
            }
            "textDocument/didSave" => {
                self.check(&uri);
                Some(Json::Null)
            }
            "textDocument/didClose" => {
                self.docs.remove(&uri);
                if self.published.remove(&uri) {
                    self.publish(&uri, Vec::new());
                }
                Some(Json::Null)
            }
            "textDocument/formatting" => {
                let text = self.text(&uri)?;
                Some(match crate::fmt::format(&text) {
                    Ok(new) if new != text => Json::Arr(vec![Json::obj(vec![
                        ("range", range(&text, 0, text.len())),
                        ("newText", Json::str(new)),
                    ])]),
                    _ => Json::Arr(Vec::new()),
                })
            }
            "textDocument/documentSymbol" => {
                let text = self.text(&uri)?;
                let modules = self.module_files(&uri).1;
                let syms = symbols(&text, &modules);
                Some(Json::Arr(syms.iter().map(|s| symbol_json(&text, s)).collect()))
            }
            "textDocument/definition" | "textDocument/hover" => {
                let text = self.text(&uri)?;
                let line = params.at(&["position", "line"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let col = params.at(&["position", "character"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let Some(name) = name_at(&text, offset(&text, line, col)) else { return Some(Json::Null) };
                let found = self.lookup(&uri, &name);
                if method == "textDocument/hover" {
                    let Some((_, ftext, span)) = found.first() else { return Some(Json::Null) };
                    let line_start = ftext[..span.start].rfind('\n').map_or(0, |i| i + 1);
                    let line_end = ftext[span.start..].find('\n').map_or(ftext.len(), |i| span.start + i);
                    let decl = ftext[line_start..line_end].trim().trim_end_matches('{').trim_end();
                    return Some(Json::obj(vec![(
                        "contents",
                        Json::obj(vec![
                            ("kind", Json::str("markdown")),
                            ("value", Json::str(format!("```swift\n{decl}\n```"))),
                        ]),
                    )]));
                }
                Some(Json::Arr(
                    found
                        .iter()
                        .map(|(furi, ftext, span)| {
                            Json::obj(vec![
                                ("uri", Json::str(furi.clone())),
                                ("range", range(ftext, span.start, span.end)),
                            ])
                        })
                        .collect(),
                ))
            }
            _ if method.starts_with("$/") || params.get("textDocument").is_some() => Some(Json::Null),
            _ => None,
        }
    }

    /// An open document's text, or the file's.
    fn text(&self, uri: &str) -> Option<String> {
        self.docs.get(uri).cloned().or_else(|| std::fs::read_to_string(uri_to_path(uri)).ok())
    }

    /// The files of the module `uri` belongs to, as (URI, text), with the
    /// open documents' text, and the modules it may import. Test files are
    /// checked with the package's sources and the other tests.
    fn module_files(&self, uri: &str) -> (Vec<(String, String)>, Vec<String>) {
        let path = uri_to_path(uri);
        let root = path.ancestors().skip(1).find(|d| d.join(MANIFEST).exists()).map(Path::to_path_buf);
        let Some(root) = root else {
            return (vec![(uri.to_string(), self.text(uri).unwrap_or_default())], Vec::new());
        };
        let Ok(pkg) = Package::load(&root) else {
            return (vec![(uri.to_string(), self.text(uri).unwrap_or_default())], Vec::new());
        };
        let deps = pkg.resolve(false).unwrap_or_default();
        let is_test = path.starts_with(root.join("Tests"));
        let mut paths: Vec<PathBuf> = deps.iter().flat_map(|d| d.package.sources.clone()).collect();
        paths.extend(
            pkg.sources.iter().filter(|p| !is_test || p.file_name().is_none_or(|n| n != "main.swift")).cloned(),
        );
        if is_test {
            paths.extend(pkg.tests.iter().cloned());
        }
        let mut files = Vec::new();
        for p in paths {
            let u = path_to_uri(&p);
            let text = self.docs.get(&u).cloned().or_else(|| std::fs::read_to_string(&p).ok()).unwrap_or_default();
            files.push((u, text));
        }
        if !files.iter().any(|(u, _)| u == uri) {
            files.push((uri.to_string(), self.text(uri).unwrap_or_default()));
        }
        (files, deps.iter().map(|d| d.module()).collect())
    }

    /// Type-checks the module of `uri` and publishes its diagnostic.
    fn check(&mut self, uri: &str) {
        let (files, modules) = self.module_files(uri);
        let is_test = uri_to_path(uri).components().any(|c| c.as_os_str() == "Tests");
        let mut file = if is_test {
            crate::test_module(files.clone(), &modules)
                .map(|(f, _)| f)
                .unwrap_or_else(|_| SourceFile::concat(files.clone()))
        } else {
            SourceFile::concat(files.clone())
        };
        file.modules = modules;
        let mut fresh: Option<(String, Json)> = None;
        if let Err(d) = crate::check_module(&file) {
            let i = file.file_of(d.span.start);
            if let Some((furi, ftext)) = files.iter().find(|(u, _)| u == file.file_name(i)) {
                let start = file.file_start(i);
                let (s, e) = (d.span.start - start, (d.span.end.max(d.span.start) - start).min(ftext.len()));
                let mut message = d.message.clone();
                for n in &d.notes {
                    message.push_str(&format!("\n{n}"));
                }
                let diag = Json::obj(vec![
                    ("range", range(ftext, s, e)),
                    ("severity", Json::num(1)),
                    ("source", Json::str("tinyswift")),
                    ("message", Json::str(message)),
                ]);
                fresh = Some((furi.clone(), diag));
            }
        }
        // Clear what was shown before (and this document), then show the new one.
        let mut clear: Vec<String> = std::mem::take(&mut self.published).into_iter().collect();
        if !clear.iter().any(|u| u == uri) {
            clear.push(uri.to_string());
        }
        clear.sort();
        for old in clear {
            if fresh.as_ref().is_none_or(|(u, _)| *u != old) {
                self.publish(&old, Vec::new());
            }
        }
        if let Some((u, d)) = fresh {
            self.publish(&u, vec![d]);
            self.published.insert(u);
        }
    }

    fn publish(&mut self, uri: &str, diagnostics: Vec<Json>) {
        self.out.push(Json::obj(vec![
            ("jsonrpc", Json::str("2.0")),
            ("method", Json::str("textDocument/publishDiagnostics")),
            ("params", Json::obj(vec![("uri", Json::str(uri)), ("diagnostics", Json::Arr(diagnostics))])),
        ]));
    }

    /// The declarations named `name` in the module of `uri`: (URI, text,
    /// name span).
    fn lookup(&self, uri: &str, name: &str) -> Vec<(String, String, Span)> {
        let (files, modules) = self.module_files(uri);
        let mut out = Vec::new();
        for (furi, text) in files {
            let mut found = Vec::new();
            fn walk(syms: &[Symbol], name: &str, out: &mut Vec<Span>) {
                for s in syms {
                    if s.name == name {
                        out.push(s.selection);
                    }
                    walk(&s.children, name, out);
                }
            }
            walk(&symbols(&text, &modules), name, &mut found);
            out.extend(found.into_iter().map(|s| (furi.clone(), text.clone(), s)));
        }
        out
    }
}

/// The declarations in one file (empty if it does not parse).
fn symbols(text: &str, modules: &[String]) -> Vec<Symbol> {
    let mut sf = SourceFile::new("", text);
    sf.modules = modules.to_vec();
    let Ok(program) = lexer::lex(text).and_then(|t| crate::parser::parse_source(t, Some(std::rc::Rc::new(sf)))) else {
        return Vec::new();
    };
    let sym = |name: &str, kind, range: Span, selection: Span, children| Symbol {
        name: name.to_string(),
        kind,
        range: Span::new(range.start.min(selection.start), range.end.max(selection.end)),
        selection,
        children,
    };
    let func = |f: &FuncDecl, member: bool| {
        let kind = if f.name == "init" {
            CONSTRUCTOR
        } else if member {
            METHOD
        } else {
            FUNCTION
        };
        sym(&f.name, kind, f.span, f.name_span, Vec::new())
    };
    let members = |fields: &[crate::ast::FieldDecl], methods: &[FuncDecl], statics: &[crate::ast::StaticDecl]| {
        let mut out: Vec<Symbol> = Vec::new();
        out.extend(fields.iter().map(|f| sym(&f.name, PROPERTY, f.span, f.span, Vec::new())));
        out.extend(statics.iter().map(|s| sym(&s.name, PROPERTY, s.name_span, s.name_span, Vec::new())));
        out.extend(methods.iter().filter(|m| m.name_span != Span::default()).map(|m| func(m, true)));
        out.sort_by_key(|s| s.selection.start);
        out
    };
    let mut out = Vec::new();
    for item in &program.items {
        match item {
            Item::Func(f) => out.push(func(f, false)),
            Item::Struct(s) => out.push(sym(
                &s.name,
                if s.is_class { CLASS } else { STRUCT },
                s.name_span,
                s.name_span,
                members(&s.fields, &s.methods, &s.statics),
            )),
            Item::Enum(e) => {
                let mut children = members(&[], &e.methods, &e.statics);
                children.extend(e.cases.iter().map(|c| sym(&c.name, ENUM_MEMBER, c.span, c.span, Vec::new())));
                children.sort_by_key(|s| s.selection.start);
                out.push(sym(&e.name, ENUM, e.name_span, e.name_span, children));
            }
            Item::Protocol(p) => out.push(sym(&p.name, INTERFACE, p.name_span, p.name_span, Vec::new())),
            Item::Extension(x) => {
                let children = members(&x.fields, &x.methods, &x.statics);
                if !children.is_empty() {
                    // An extension contributes its members, under the type's name.
                    out.push(Symbol {
                        name: format!("extension {}", x.target),
                        kind: STRUCT,
                        range: x.target_span,
                        selection: x.target_span,
                        children,
                    });
                }
            }
            Item::TypeAlias { name, name_span, span, .. } => {
                out.push(sym(name, TYPE_PARAMETER, *span, *name_span, Vec::new()))
            }
            Item::Stmt(s) => {
                if let StmtKind::VarDecl { name, name_span, .. } = &s.kind {
                    out.push(sym(name, VARIABLE, s.span, *name_span, Vec::new()));
                }
            }
        }
    }
    out
}

fn symbol_json(text: &str, s: &Symbol) -> Json {
    Json::obj(vec![
        ("name", Json::str(s.name.clone())),
        ("kind", Json::num(s.kind)),
        ("range", range(text, s.range.start, s.range.end)),
        ("selectionRange", range(text, s.selection.start, s.selection.end)),
        ("children", Json::Arr(s.children.iter().map(|c| symbol_json(text, c)).collect())),
    ])
}

/// The identifier at byte `at`.
fn name_at(text: &str, at: usize) -> Option<String> {
    let toks = lexer::lex(text).ok()?;
    toks.iter().find_map(|t| match &t.tok {
        Tok::Ident(n) if t.span.start <= at && at <= t.span.end => Some(n.trim_matches('`').to_string()),
        Tok::Init if t.span.start <= at && at <= t.span.end => Some("init".into()),
        _ => None,
    })
}

/// An LSP position: line and UTF-16 column of byte `at`.
fn position(text: &str, at: usize) -> Json {
    let at = at.min(text.len());
    let before = &text[..at];
    let line = before.matches('\n').count();
    let start = before.rfind('\n').map_or(0, |i| i + 1);
    let col: usize = text[start..at].chars().map(char::len_utf16).sum();
    Json::obj(vec![("line", Json::num(line as f64)), ("character", Json::num(col as f64))])
}

fn range(text: &str, start: usize, end: usize) -> Json {
    Json::obj(vec![("start", position(text, start)), ("end", position(text, end))])
}

/// The byte offset of an LSP position.
fn offset(text: &str, line: usize, col: usize) -> usize {
    let start = if line == 0 { 0 } else { text.match_indices('\n').nth(line - 1).map_or(text.len(), |(i, _)| i + 1) };
    let mut units = 0;
    for (i, c) in text[start..].char_indices() {
        if units >= col || c == '\n' {
            return start + i;
        }
        units += c.len_utf16();
    }
    text.len()
}

fn uri_to_path(uri: &str) -> PathBuf {
    let raw = uri.strip_prefix("file://").unwrap_or(uri);
    let b = raw.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'%'
            && let Some(v) = raw.get(i + 1..i + 3).and_then(|h| u8::from_str_radix(h, 16).ok())
        {
            out.push(v);
            i += 3;
            continue;
        }
        out.push(b[i]);
        i += 1;
    }
    PathBuf::from(String::from_utf8_lossy(&out).into_owned())
}

fn path_to_uri(path: &Path) -> String {
    let abs = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
    let mut out = String::from("file://");
    for b in abs.to_string_lossy().bytes() {
        if b.is_ascii_alphanumeric() || b"/-_.~".contains(&b) {
            out.push(b as char);
        } else {
            out.push_str(&format!("%{b:02X}"));
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn positions() {
        let text = "let a = 1\nlet é😀 = 2\n";
        let at = text.find('=').unwrap();
        assert_eq!(position(text, at).to_string(), r#"{"line":0,"character":6}"#);
        let second = text.rfind('=').unwrap();
        assert_eq!(position(text, second).to_string(), r#"{"line":1,"character":8}"#);
        assert_eq!(offset(text, 1, 8), second);
        assert_eq!(uri_to_path("file:///tmp/a%20b.swift"), PathBuf::from("/tmp/a b.swift"));
    }
}
