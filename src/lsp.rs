//! `tinyswift lsp`: a Language Server Protocol server over stdin/stdout.
//!
//! It keeps the open documents, type-checks the module a document belongs
//! to (the whole package when it is in one, with the editor's unsaved text)
//! after every change and publishes the diagnostic, and answers
//! formatting (`tinyswift fmt`), document symbols, go-to-definition,
//! hover (the declaration of the name under the cursor) and completion.

use std::collections::{HashMap, HashSet};
use std::io::{self, BufRead, Write};
use std::path::{Path, PathBuf};

use crate::ast::{FuncDecl, Item, StmtKind};
use crate::diag::{SourceFile, Span};
use crate::json::Json;
use crate::lexer::{self, Tok};
use crate::modules::Modules;
use crate::package::{MANIFEST, Package};
use crate::sema::NamedType;

/// Serves one client until it sends `exit` or closes the input.
pub fn serve(input: impl BufRead, mut output: impl Write) -> io::Result<()> {
    let mut server = Server {
        docs: HashMap::new(),
        published: HashSet::new(),
        out: Vec::new(),
        types: HashMap::new(),
        actions: Vec::new(),
    };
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
                Some(Json::Obj(f)) if f.len() == 1 && f[0].0 == RPC_ERROR => {
                    Json::obj(vec![("jsonrpc", Json::str("2.0")), ("id", id), ("error", f[0].1.clone())])
                }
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

/// The key of the one field of a reply from `handle` that is an error.
const RPC_ERROR: &str = "$rpc_error";

/// An error reply for `handle` to return.
fn rpc_error(code: i64, message: &str) -> Json {
    Json::obj(vec![(RPC_ERROR, Json::obj(vec![("code", Json::num(code as f64)), ("message", Json::str(message))]))])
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
    /// From the last successful check of each file: its text then, and the
    /// types the checker recorded, with their places in the file.
    types: HashMap<String, (String, Vec<NamedType>)>,
    /// The quick fixes of the diagnostic showing: its URI and code actions.
    actions: Vec<(String, Json)>,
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
                        ("referencesProvider", Json::Bool(true)),
                        ("renameProvider", Json::Bool(true)),
                        ("codeActionProvider", Json::Bool(true)),
                        ("completionProvider", Json::obj(vec![("triggerCharacters", Json::Arr(vec![Json::str(".")]))])),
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
                let modules = self.module_files(&uri).1.names;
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
                    let at = offset(&text, line, col);
                    let typed = self.type_at(&uri, &text, at, &name);
                    let Some((_, ftext, span)) = found.first() else {
                        let Some(t) = typed else { return Some(Json::Null) };
                        return Some(Json::obj(vec![(
                            "contents",
                            Json::obj(vec![
                                ("kind", Json::str("markdown")),
                                ("value", Json::str(format!("```swift\n{name}: {t}\n```"))),
                            ]),
                        )]));
                    };
                    let line_start = ftext[..span.start].rfind('\n').map_or(0, |i| i + 1);
                    let line_end = ftext[span.start..].find('\n').map_or(ftext.len(), |i| span.start + i);
                    let decl = ftext[line_start..line_end].trim().trim_end_matches('{').trim_end();
                    let value = match typed {
                        Some(t) => format!("```swift\n{name}: {t}\n```\n```swift\n{decl}\n```"),
                        None => format!("```swift\n{decl}\n```"),
                    };
                    return Some(Json::obj(vec![(
                        "contents",
                        Json::obj(vec![("kind", Json::str("markdown")), ("value", Json::str(value))]),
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
            "textDocument/references" => {
                // Every use of the name under the cursor in the module (by
                // name: shadowing is not told apart).
                let text = self.text(&uri)?;
                let line = params.at(&["position", "line"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let col = params.at(&["position", "character"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let Some(name) = name_at(&text, offset(&text, line, col)) else { return Some(Json::Arr(vec![])) };
                let mut out = Vec::new();
                for (furi, ftext, spans) in self.occurrences(&uri, &name) {
                    for s in spans {
                        out.push(Json::obj(vec![
                            ("uri", Json::str(furi.clone())),
                            ("range", range(&ftext, s.start, s.end)),
                        ]));
                    }
                }
                Some(Json::Arr(out))
            }
            "textDocument/rename" => {
                // Every occurrence of a name the module declares, renamed
                // (by name, like references).
                let text = self.text(&uri)?;
                let line = params.at(&["position", "line"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let col = params.at(&["position", "character"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let new_name = params.get("newName").and_then(Json::as_str).unwrap_or("");
                let Some(name) = name_at(&text, offset(&text, line, col)) else {
                    return Some(rpc_error(-32602, "there is no name here to rename"));
                };
                if !matches!(lexer::lex(new_name).as_deref(), Ok([t, _]) if matches!(&t.tok, Tok::Ident(n) if n == new_name))
                {
                    return Some(rpc_error(-32602, &format!("'{new_name}' is not a valid identifier")));
                }
                let declared = !self.lookup(&uri, &name).is_empty()
                    || self.module_files(&uri).0.iter().any(|(_, t)| declared_names(t).contains(&name));
                if !declared {
                    return Some(rpc_error(-32602, &format!("'{name}' is not declared in this module")));
                }
                let changes = self
                    .occurrences(&uri, &name)
                    .into_iter()
                    .filter(|(_, _, spans)| !spans.is_empty())
                    .map(|(furi, ftext, spans)| {
                        let edits = spans
                            .iter()
                            .map(|s| {
                                Json::obj(vec![
                                    ("range", range(&ftext, s.start, s.end)),
                                    ("newText", Json::str(new_name)),
                                ])
                            })
                            .collect();
                        (furi, Json::Arr(edits))
                    })
                    .collect();
                Some(Json::obj(vec![("changes", Json::Obj(changes))]))
            }
            "textDocument/codeAction" => {
                Some(Json::Arr(self.actions.iter().filter(|(u, _)| *u == uri).map(|(_, a)| a.clone()).collect()))
            }
            "textDocument/completion" => {
                let text = self.text(&uri)?;
                let line = params.at(&["position", "line"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let col = params.at(&["position", "character"]).and_then(Json::as_i64).unwrap_or(0) as usize;
                let items = self.complete(&uri, &text, offset(&text, line, col));
                Some(Json::Arr(
                    items
                        .into_iter()
                        .map(|(label, kind)| Json::obj(vec![("label", Json::str(label)), ("kind", Json::num(kind))]))
                        .collect(),
                ))
            }
            _ if method.starts_with("$/") || params.get("textDocument").is_some() => Some(Json::Null),
            _ => None,
        }
    }

    /// The spans of identifier `name` in each file of the module of `uri`.
    fn occurrences(&self, uri: &str, name: &str) -> Vec<(String, String, Vec<Span>)> {
        let mut out = Vec::new();
        for (furi, ftext) in self.module_files(uri).0 {
            let Ok(toks) = lexer::lex(&ftext) else { continue };
            let spans = toks.iter().filter(|t| matches!(&t.tok, Tok::Ident(n) if n == name)).map(|t| t.span).collect();
            out.push((furi, ftext, spans));
        }
        out
    }

    /// An open document's text, or the file's.
    fn text(&self, uri: &str) -> Option<String> {
        self.docs.get(uri).cloned().or_else(|| std::fs::read_to_string(uri_to_path(uri)).ok())
    }

    /// The files of the module `uri` belongs to, as (URI, text), with the
    /// open documents' text, and the modules it may import. Test files are
    /// checked with the package's sources and the other tests.
    fn module_files(&self, uri: &str) -> (Vec<(String, String)>, Modules) {
        let path = uri_to_path(uri);
        let root = path.ancestors().skip(1).find(|d| d.join(MANIFEST).exists()).map(Path::to_path_buf);
        let Some(root) = root else {
            return (vec![(uri.to_string(), self.text(uri).unwrap_or_default())], Modules::default());
        };
        let Ok(pkg) = Package::load(&root) else {
            return (vec![(uri.to_string(), self.text(uri).unwrap_or_default())], Modules::default());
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
        (files, pkg.modules(&deps, path_to_uri))
    }

    /// The type of `name` at byte `at` of `text`, from the last successful
    /// check of the file (if its text is unchanged): the smallest recorded
    /// expression or declaration that is the name or ends in `.name`. In
    /// generic code, which is checked for each instance, it is the first
    /// type in alphabetical order.
    fn type_at(&self, uri: &str, text: &str, at: usize, name: &str) -> Option<String> {
        let (checked_text, entries) = self.types.get(uri)?;
        if checked_text != text {
            return None;
        }
        let member = format!(".{name}");
        entries
            .iter()
            .filter(|t| {
                let Span { start, end } = t.span;
                let Some(src) = text.get(start..end) else { return false };
                // (What the checker makes of an expression has its place but
                // other names.)
                t.name == name
                    && start <= at
                    && at <= end
                    && (src == name || (src.ends_with(&member) && at >= end - name.len()))
            })
            .min_by_key(|t| (t.span.end - t.span.start, &t.ty))
            .map(|t| t.ty.clone())
    }

    /// The type the last successful check gave `name` nearest before byte
    /// `before` (the text may have changed since, as while typing `x.`).
    fn checked_type_of(&self, uri: &str, name: &str, before: usize) -> Option<String> {
        let (checked_text, entries) = self.types.get(uri)?;
        entries
            .iter()
            .filter(|t| {
                t.name == name && t.span.start <= before && checked_text.get(t.span.start..t.span.end) == Some(name)
            })
            .max_by_key(|t| (t.span.start, std::cmp::Reverse(&t.ty)))
            .map(|t| t.ty.clone())
    }

    /// Type-checks the module of `uri` and publishes its diagnostic.
    fn check(&mut self, uri: &str) {
        let (files, modules) = self.module_files(uri);
        let is_test = uri_to_path(uri).components().any(|c| c.as_os_str() == "Tests");
        let mut file = if is_test {
            crate::test_module(files.clone(), &modules, &Default::default())
                .map(|(f, _)| f)
                .unwrap_or_else(|_| SourceFile::concat(files.clone()))
        } else {
            SourceFile::concat(files.clone())
        };
        file.set_modules(&modules);
        let mut fresh: Option<(String, Json)> = None;
        self.actions.clear();
        crate::sema::record_types(true);
        let result = crate::check_module(&file);
        crate::sema::record_types(false);
        if let Ok(checked) = &result {
            let mut by_file: HashMap<String, Vec<NamedType>> = HashMap::new();
            for t in &checked.types {
                let span = t.span;
                if span.end > file.text.len() || span.start >= span.end {
                    continue;
                }
                let i = file.file_of(span.start);
                let start = file.file_start(i);
                let end = if i + 1 < file.file_count() { file.file_start(i + 1) } else { file.text.len() };
                if span.end > end {
                    continue;
                }
                let span = Span::new(span.start - start, span.end - start);
                by_file.entry(file.file_name(i).to_string()).or_default().push(NamedType { span, ..t.clone() });
            }
            for (furi, ftext) in &files {
                let entries = by_file.remove(furi).unwrap_or_default();
                self.types.insert(furi.clone(), (ftext.clone(), entries));
            }
        }
        if let Err(d) = result {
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
                for fix in file.fixes(&d) {
                    let j = file.file_of(fix.span.start);
                    let Some((fix_uri, fix_text)) = files.iter().find(|(u, _)| u == file.file_name(j)) else {
                        continue;
                    };
                    let base = file.file_start(j);
                    let edit = Json::obj(vec![
                        ("range", range(fix_text, fix.span.start - base, fix.span.end - base)),
                        ("newText", Json::str(fix.text.clone())),
                    ]);
                    let action = Json::obj(vec![
                        ("title", Json::str(fix.title.clone())),
                        ("kind", Json::str("quickfix")),
                        ("isPreferred", Json::Bool(true)),
                        ("diagnostics", Json::Arr(vec![diag.clone()])),
                        (
                            "edit",
                            Json::obj(vec![("changes", Json::Obj(vec![(fix_uri.clone(), Json::Arr(vec![edit]))]))]),
                        ),
                    ]);
                    self.actions.push((furi.clone(), action));
                }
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
            walk(&symbols(&text, &modules.names), name, &mut found);
            out.extend(found.into_iter().map(|s| (furi.clone(), text.clone(), s)));
        }
        out
    }
}

// LSP CompletionItemKind values.
const C_METHOD: u32 = 2;
const C_FUNCTION: u32 = 3;
const C_VARIABLE: u32 = 6;
const C_CLASS: u32 = 7;
const C_INTERFACE: u32 = 8;
const C_PROPERTY: u32 = 10;
const C_ENUM: u32 = 13;
const C_KEYWORD: u32 = 14;
const C_ENUM_MEMBER: u32 = 20;
const C_STRUCT: u32 = 22;
const C_TYPE_PARAMETER: u32 = 25;

const KEYWORDS: &[&str] = &[
    "actor",
    "as",
    "async",
    "await",
    "break",
    "case",
    "catch",
    "class",
    "consume",
    "consuming",
    "continue",
    "default",
    "defer",
    "deinit",
    "do",
    "else",
    "enum",
    "extension",
    "false",
    "fileprivate",
    "for",
    "func",
    "guard",
    "if",
    "import",
    "in",
    "init",
    "inout",
    "internal",
    "is",
    "let",
    "mutating",
    "nil",
    "private",
    "protocol",
    "public",
    "repeat",
    "return",
    "self",
    "static",
    "struct",
    "switch",
    "throw",
    "throws",
    "true",
    "try",
    "typealias",
    "unsafe",
    "var",
    "where",
    "while",
];

/// Library functions and types every program can use.
const LIBRARY: &[(&str, u32)] = &[
    ("print", C_FUNCTION),
    ("readLine", C_FUNCTION),
    ("min", C_FUNCTION),
    ("max", C_FUNCTION),
    ("abs", C_FUNCTION),
    ("precondition", C_FUNCTION),
    ("fatalError", C_FUNCTION),
    ("Int", C_STRUCT),
    ("Double", C_STRUCT),
    ("Float", C_STRUCT),
    ("Bool", C_STRUCT),
    ("String", C_STRUCT),
    ("Character", C_STRUCT),
    ("Array", C_STRUCT),
    ("Dictionary", C_STRUCT),
    ("Task", C_STRUCT),
];

const STRING_MEMBERS: &[&str] = &[
    "count",
    "isEmpty",
    "first",
    "last",
    "uppercased",
    "lowercased",
    "hasPrefix",
    "hasSuffix",
    "contains",
    "split",
    "reversed",
    "sorted",
    "map",
    "filter",
    "utf8",
    "unicodeScalars",
    "append",
    "indices",
    "dropFirst",
    "dropLast",
    "prefix",
    "suffix",
    "starts",
    "joined",
];

const ARRAY_MEMBERS: &[&str] = &[
    "count",
    "isEmpty",
    "first",
    "last",
    "append",
    "insert",
    "remove",
    "removeLast",
    "removeFirst",
    "removeAll",
    "popLast",
    "contains",
    "firstIndex",
    "map",
    "compactMap",
    "flatMap",
    "filter",
    "reduce",
    "forEach",
    "sorted",
    "sort",
    "reversed",
    "enumerated",
    "indices",
    "min",
    "max",
    "joined",
    "allSatisfy",
    "dropFirst",
    "dropLast",
    "prefix",
    "suffix",
    "swapAt",
];

/// Where the word that ends `text` starts.
fn start_of_word(text: &str) -> usize {
    text.trim_end_matches(|c: char| c.is_alphanumeric() || c == '_').len()
}

fn completion_kind(symbol_kind: u32) -> u32 {
    match symbol_kind {
        CLASS => C_CLASS,
        METHOD | CONSTRUCTOR => C_METHOD,
        PROPERTY => C_PROPERTY,
        ENUM => C_ENUM,
        INTERFACE => C_INTERFACE,
        FUNCTION => C_FUNCTION,
        ENUM_MEMBER => C_ENUM_MEMBER,
        STRUCT => C_STRUCT,
        TYPE_PARAMETER => C_TYPE_PARAMETER,
        _ => C_VARIABLE,
    }
}

impl Server {
    /// Completions at byte `at` of `text` (the document `uri`): after a
    /// `.`, the members of the receiver's type when it can be told (a type
    /// name, `self`, or a variable declared with a type or initialized by
    /// a call of one), else the enum cases; elsewhere the keywords, the
    /// module's declarations, the names declared earlier in the file and
    /// the library's. Only names starting with the word being typed.
    fn complete(&self, uri: &str, text: &str, at: usize) -> Vec<(String, u32)> {
        let at = at.min(text.len());
        let word_start = start_of_word(&text[..at]);
        let word = &text[word_start..at];
        let before = text[..word_start].trim_end_matches([' ', '\t']);
        // The module's declarations, this document without the line being
        // edited (which may not parse yet).
        let (files, modules) = self.module_files(uri);
        let line_start = text[..at].rfind('\n').map_or(0, |i| i + 1);
        let line_end = text[at..].find('\n').map_or(text.len(), |i| at + i);
        let edited = format!("{}{}", &text[..line_start], &text[line_end..]);
        let mut syms = Vec::new();
        for (furi, ftext) in &files {
            syms.extend(symbols(if furi == uri { &edited } else { ftext }, &modules.names));
        }
        let mut out: Vec<(String, u32)> = Vec::new();
        let mut add = |name: &str, kind: u32| {
            if name.starts_with(word) && !name.is_empty() && !out.iter().any(|(n, _)| n == name) {
                out.push((name.to_string(), kind));
            }
        };
        if let Some(recv_end) = before.strip_suffix('.').map(str::len) {
            let recv_start = start_of_word(&before[..recv_end]);
            let recv = &before[recv_start..recv_end];
            let ty = if recv.is_empty() {
                None
            } else if recv.starts_with(char::is_uppercase) {
                Some(recv.to_string())
            } else if recv == "self" {
                enclosing_type(&text[..at])
            } else {
                self.checked_type_of(uri, recv, recv_start).or_else(|| declared_type(&text[..at], recv))
            };
            match ty.as_deref() {
                Some("String") => STRING_MEMBERS.iter().for_each(|m| add(m, C_METHOD)),
                Some(t) if t.starts_with('[') => ARRAY_MEMBERS.iter().for_each(|m| add(m, C_METHOD)),
                Some(t) => {
                    let ext = format!("extension {t}");
                    for s in syms.iter().filter(|s| s.name == t || s.name == ext) {
                        for c in &s.children {
                            add(&c.name, completion_kind(c.kind));
                        }
                    }
                }
                // An implicit member (`.north`): the enums' cases.
                None if recv.is_empty() => {
                    for s in syms.iter().filter(|s| s.kind == ENUM) {
                        for c in s.children.iter().filter(|c| c.kind == ENUM_MEMBER) {
                            add(&c.name, C_ENUM_MEMBER);
                        }
                    }
                }
                None => {}
            }
            out.sort();
            return out;
        }
        for s in &syms {
            if !s.name.starts_with("extension ") {
                add(&s.name, completion_kind(s.kind));
            }
        }
        for n in declared_names(&text[..word_start]) {
            add(&n, C_VARIABLE);
        }
        for (n, k) in LIBRARY {
            add(n, *k);
        }
        for k in KEYWORDS {
            add(k, C_KEYWORD);
        }
        out.sort();
        out
    }
}

/// The names declared with `let`/`var`, as parameters or loop variables
/// in `text` (the document before the cursor).
fn declared_names(text: &str) -> Vec<String> {
    let Ok(toks) = lexer::lex(text) else { return Vec::new() };
    let mut out = Vec::new();
    for (i, t) in toks.iter().enumerate() {
        let next = toks.get(i + 1).map(|t| &t.tok);
        match (&t.tok, next) {
            (Tok::Let | Tok::Var | Tok::For | Tok::Case, Some(Tok::Ident(n))) => out.push(n.clone()),
            // `name: Type` in a parameter list.
            (Tok::Ident(n), Some(Tok::Colon))
                if matches!(
                    toks.get(i.wrapping_sub(1)).map(|t| &t.tok),
                    Some(Tok::LParen | Tok::Comma | Tok::Ident(_) | Tok::Underscore)
                ) =>
            {
                out.push(n.clone())
            }
            _ => {}
        }
    }
    out
}

/// The type of variable `name` as written in `text`: `name: Type` or
/// `name = Type(...)`, the last such declaration.
fn declared_type(text: &str, name: &str) -> Option<String> {
    let toks = lexer::lex(text).ok()?;
    let mut found = None;
    for (i, t) in toks.iter().enumerate() {
        if !matches!(&t.tok, Tok::Ident(n) if n == name) {
            continue;
        }
        match (toks.get(i + 1).map(|t| &t.tok), toks.get(i + 2).map(|t| &t.tok)) {
            (Some(Tok::Colon), Some(Tok::Ident(ty))) => found = Some(ty.clone()),
            (Some(Tok::Colon), Some(Tok::LBracket)) => found = Some("[".into()),
            (Some(Tok::Assign), Some(Tok::Ident(ty))) if ty.starts_with(char::is_uppercase) => found = Some(ty.clone()),
            (Some(Tok::Assign), Some(Tok::Str(_))) => found = Some("String".into()),
            (Some(Tok::Assign), Some(Tok::LBracket)) => found = Some("[".into()),
            _ => {}
        }
    }
    found
}

/// The type whose declaration (or extension) the end of `text` is in.
fn enclosing_type(text: &str) -> Option<String> {
    let toks = lexer::lex(text).ok()?;
    let mut stack: Vec<Option<String>> = Vec::new();
    let mut pending = None;
    for (i, t) in toks.iter().enumerate() {
        match &t.tok {
            Tok::Struct | Tok::Enum => {
                if let Some(Tok::Ident(n)) = toks.get(i + 1).map(|t| &t.tok) {
                    pending = Some(n.clone());
                }
            }
            Tok::Ident(k) if matches!(k.as_str(), "class" | "actor" | "extension" | "protocol") => {
                if let Some(Tok::Ident(n)) = toks.get(i + 1).map(|t| &t.tok) {
                    pending = Some(n.clone());
                }
            }
            Tok::LBrace => stack.push(pending.take()),
            Tok::RBrace => {
                stack.pop();
            }
            _ => {}
        }
    }
    stack.into_iter().rev().flatten().next()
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
        // (A `$` marks the compiler's own.)
        out.extend(
            fields
                .iter()
                .filter(|f| !f.name.starts_with('$'))
                .map(|f| sym(&f.name, PROPERTY, f.span, f.span, Vec::new())),
        );
        out.extend(statics.iter().map(|s| sym(&s.name, PROPERTY, s.name_span, s.name_span, Vec::new())));
        out.extend(
            methods
                .iter()
                .filter(|m| m.name_span != Span::default() && !m.name.starts_with('$'))
                .map(|m| func(m, true)),
        );
        out.sort_by_key(|s| s.selection.start);
        out
    };
    let mut out = Vec::new();
    let place = |i: &Item| if let Item::Enum(e) = i { Some(e.name_span.start) } else { None };
    let enums: Vec<usize> = program.items.iter().filter_map(place).collect();
    for item in &program.items {
        match item {
            Item::Func(f) => out.push(func(f, false)),
            // (A number as a type argument.)
            Item::Enum(e) if e.name.starts_with(|c: char| c == '-' || c.is_ascii_digit()) => {}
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
                // (What the compiler adds for a raw type is at the name.)
                children.retain(|s| s.selection.start != e.name_span.start);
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
            Item::TypeAlias { name_span, .. } if enums.contains(&name_span.start) => {}
            Item::TypeAlias { name, name_span, span, .. } => {
                out.push(sym(name, TYPE_PARAMETER, *span, *name_span, Vec::new()))
            }
            Item::Stmt(s) => {
                if let StmtKind::VarDecl { name, name_span, .. } = &s.kind
                    && !name.starts_with('$')
                {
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

    #[test]
    fn completion_context() {
        let text =
            "struct P {\n    var x = 0\n    func f(by k: Int) {\n        let s = \"a\"\n        for i in [1] {\n";
        assert_eq!(enclosing_type(text).as_deref(), Some("P"));
        assert_eq!(enclosing_type("struct P {}\nfunc g() {\n"), None);
        assert_eq!(declared_type(text, "s").as_deref(), Some("String"));
        assert_eq!(declared_type(text, "k").as_deref(), Some("Int"));
        assert_eq!(declared_names(text), ["x", "k", "s", "i"]);
    }
}
