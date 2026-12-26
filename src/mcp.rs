//! `tinyswift mcp`: a Model Context Protocol server (newline-delimited
//! JSON-RPC over stdin/stdout) that gives AI coding agents the compiler as
//! tools: type-check, run (in the sandboxed tinyIR interpreter, with a step
//! limit), test and format, on source text or on files and packages.

use std::io::{self, BufRead, Write};
use std::path::{Path, PathBuf};

use crate::diag::SourceFile;
use crate::json::Json;
use crate::package::{MANIFEST, Package};

/// The protocol versions this server speaks, newest first.
const VERSIONS: [&str; 3] = ["2025-06-18", "2025-03-26", "2024-11-05"];

/// Basic blocks a `run` or `test` may execute before it is stopped, by
/// default (a few seconds).
const STEPS: u64 = 200_000_000;

/// Serves one client until the input closes.
pub fn serve(input: impl BufRead, mut output: impl Write) -> io::Result<()> {
    for line in input.lines() {
        let line = line?;
        if line.trim().is_empty() {
            continue;
        }
        let reply = match Json::parse(&line) {
            Ok(msg) => handle(&msg),
            Err(e) => Some(error(Json::Null, -32700, &format!("parse error: {e}"))),
        };
        if let Some(r) = reply {
            writeln!(output, "{r}")?;
            output.flush()?;
        }
    }
    Ok(())
}

fn error(id: Json, code: i32, message: &str) -> Json {
    Json::obj(vec![
        ("jsonrpc", Json::str("2.0")),
        ("id", id),
        ("error", Json::obj(vec![("code", Json::num(code)), ("message", Json::str(message))])),
    ])
}

fn handle(msg: &Json) -> Option<Json> {
    let id = msg.get("id").cloned()?;
    let method = msg.get("method").and_then(Json::as_str).unwrap_or("");
    let params = msg.get("params").cloned().unwrap_or(Json::Null);
    let result = match method {
        "initialize" => {
            let asked = params.get("protocolVersion").and_then(Json::as_str).unwrap_or(VERSIONS[0]);
            let version = VERSIONS.iter().find(|v| **v == asked).unwrap_or(&VERSIONS[0]);
            Json::obj(vec![
                ("protocolVersion", Json::str(*version)),
                ("capabilities", Json::obj(vec![("tools", Json::obj(vec![("listChanged", Json::Bool(false))]))])),
                (
                    "serverInfo",
                    Json::obj(vec![
                        ("name", Json::str("tinyswift")),
                        ("version", Json::str(env!("CARGO_PKG_VERSION"))),
                    ]),
                ),
                (
                    "instructions",
                    Json::str(
                        "tinyswift compiles a subset of Swift. Use `check` after editing Swift code to get compiler \
                         errors, `run` to execute a program safely (in an interpreter, with a step limit), `test` to \
                         run a package's @Test functions and `format` to format code. Each tool takes either \
                         `source` (the text of main.swift) or `path` (a .swift file or a package directory with \
                         tinyswift.toml).",
                    ),
                ),
            ])
        }
        "ping" => Json::obj(vec![]),
        "tools/list" => Json::obj(vec![("tools", Json::Arr(tools()))]),
        "tools/call" => {
            let name = params.get("name").and_then(Json::as_str).unwrap_or("");
            let args = params.get("arguments").cloned().unwrap_or(Json::obj(vec![]));
            match call(name, &args) {
                Some((text, is_error)) => Json::obj(vec![
                    (
                        "content",
                        Json::Arr(vec![Json::obj(vec![("type", Json::str("text")), ("text", Json::str(text))])]),
                    ),
                    ("isError", Json::Bool(is_error)),
                ]),
                None => return Some(error(id, -32602, &format!("unknown tool '{name}'"))),
            }
        }
        _ => return Some(error(id, -32601, &format!("unknown method '{method}'"))),
    };
    Some(Json::obj(vec![("jsonrpc", Json::str("2.0")), ("id", id), ("result", result)]))
}

fn tools() -> Vec<Json> {
    let input = |extra: Vec<(&str, Json)>| {
        let mut props = vec![
            (
                "source",
                Json::obj(vec![
                    ("type", Json::str("string")),
                    ("description", Json::str("Swift source code (a whole program, as main.swift)")),
                ]),
            ),
            (
                "path",
                Json::obj(vec![
                    ("type", Json::str("string")),
                    (
                        "description",
                        Json::str(
                            "A .swift file, or a package directory (with tinyswift.toml); default: the current directory",
                        ),
                    ),
                ]),
            ),
        ];
        props.extend(extra);
        Json::obj(vec![("type", Json::str("object")), ("properties", Json::obj(props))])
    };
    let steps = (
        "max_steps",
        Json::obj(vec![
            ("type", Json::str("integer")),
            ("description", Json::str("Stop the program after this many basic blocks (default 200000000)")),
        ]),
    );
    let tool = |name: &str, title: &str, description: &str, schema: Json, read_only: bool| {
        Json::obj(vec![
            ("name", Json::str(name)),
            ("title", Json::str(title)),
            ("description", Json::str(description)),
            ("inputSchema", schema),
            ("annotations", Json::obj(vec![("readOnlyHint", Json::Bool(read_only))])),
        ])
    };
    vec![
        tool(
            "check",
            "Type-check Swift code",
            "Parses and type-checks the code; returns the compiler error (with file, line, column and the source \
             line), or says there is none.",
            input(vec![]),
            true,
        ),
        tool(
            "run",
            "Run a Swift program",
            "Compiles the program and runs it in the tinyswift interpreter (no file, network or process access; \
             stopped after a step limit). Returns its output and how it ended.",
            input(vec![steps.clone()]),
            true,
        ),
        tool(
            "test",
            "Run a package's tests",
            "Runs the @Test functions of a package (under Tests/) in the interpreter and returns the report.",
            input(vec![steps]),
            true,
        ),
        tool(
            "format",
            "Format Swift code",
            "Returns the code formatted as `tinyswift fmt` formats it (files are not changed).",
            input(vec![]),
            true,
        ),
    ]
}

/// Runs a tool: its text and whether it is an error.
fn call(name: &str, args: &Json) -> Option<(String, bool)> {
    let source = args.get("source").and_then(Json::as_str);
    let path = args.get("path").and_then(Json::as_str).map(PathBuf::from).unwrap_or_else(|| PathBuf::from("."));
    Some(match name {
        "format" => {
            let (name, text) = match source {
                Some(s) => ("main.swift".to_string(), s.to_string()),
                None => match std::fs::read_to_string(&path) {
                    Ok(t) => (path.display().to_string(), t),
                    Err(e) => return Some((format!("cannot read '{}': {e}", path.display()), true)),
                },
            };
            match crate::fmt::format(&text) {
                Ok(f) => (f, false),
                Err(d) => (SourceFile::new(name, text.as_str()).render(&d), true),
            }
        }
        "check" | "run" | "test" => {
            let test = name == "test";
            let (file, module) = match load(source, &path, test) {
                Ok(x) => x,
                Err(e) => return Some((e, true)),
            };
            let checked = match crate::check_module(&file) {
                Ok(c) => c.one_thread(),
                Err(d) => return Some((file.render(&d), name != "check")),
            };
            if name == "check" {
                return Some(("No errors.".into(), false));
            }
            let steps = args.get("max_steps").and_then(Json::as_i64).map_or(STEPS, |n| n.max(1) as u64);
            let (text, failed) = run(&file, &checked, &module, steps);
            // A test run fails unless its report ends with "✔ Test run ... passed."
            let report_ok = text.lines().rev().nth(1).is_some_and(|l| l.starts_with('✔'));
            (text, failed || (test && !report_ok))
        }
        _ => return None,
    })
}

/// The module to compile: the source text, a file, or a package (with its
/// dependencies; with `test`, its tests and a generated test runner).
fn load(source: Option<&str>, path: &Path, test: bool) -> Result<(SourceFile, String), String> {
    if let Some(s) = source {
        if test {
            return Err("`test` needs a package `path`".into());
        }
        return Ok((SourceFile::new("main.swift", s), "main".into()));
    }
    if path.is_file() {
        let text = std::fs::read_to_string(path).map_err(|e| format!("cannot read '{}': {e}", path.display()))?;
        return Ok((SourceFile::new(path.display().to_string(), text), crate::module_name(path)));
    }
    if !path.join(MANIFEST).exists() {
        return Err(format!("'{}' is neither a .swift file nor a package (no {MANIFEST})", path.display()));
    }
    let pkg = Package::load(path)?;
    let deps = pkg.resolve(false)?;
    let mut paths: Vec<PathBuf> = deps.iter().flat_map(|d| d.package.sources.clone()).collect();
    paths.extend(pkg.sources.iter().cloned());
    if test {
        paths.extend(pkg.tests.iter().cloned());
    }
    let mut files = Vec::new();
    for p in paths {
        let text = std::fs::read_to_string(&p).map_err(|e| format!("cannot read '{}': {e}", p.display()))?;
        files.push((p.display().to_string(), text));
    }
    let modules: Vec<String> = deps.iter().map(|d| d.module()).collect();
    let mut file =
        if test { crate::test_module(files, &modules, &Default::default())?.0 } else { SourceFile::concat(files) };
    file.modules = modules;
    Ok((file, pkg.module()))
}

/// Runs a checked program in the interpreter: its output and status.
fn run(file: &SourceFile, checked: &crate::sema::Checked, module: &str, steps: u64) -> (String, bool) {
    use crate::ir;
    let mut m = match ir::lower::lower(checked, module) {
        Ok(m) => m,
        Err(d) => return (format!("{}\n(the interpreter cannot run this program yet)", file.render(&d)), true),
    };
    ir::opt::optimize(&mut m);
    ir::opt::remove_unused_functions(&mut m);
    ir::rt::link(&mut m);
    let (out, result) = std::thread::Builder::new()
        .stack_size(1 << 30)
        .spawn(move || {
            let mut out = String::new();
            let r = ir::interp::run_limited(&m, &mut out, steps);
            (out, r)
        })
        .expect("interpreter thread")
        .join()
        .unwrap_or_else(|_| (String::new(), Err(ir::interp::Trap("internal error: the interpreter crashed".into()))));
    let sep = if out.is_empty() || out.ends_with('\n') { "" } else { "\n" };
    match result {
        Ok(_) => (format!("{out}{sep}[exit status 0]"), false),
        Err(ir::interp::Trap(msg)) => (format!("{out}{sep}{msg}\n[exit status 134]"), true),
    }
}
