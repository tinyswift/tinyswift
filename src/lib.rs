//! tinyswift: a small, fast compiler for a subset of Swift.

pub mod any_patterns;
pub mod ast;
pub mod build_cache;
mod captured;
pub mod cheader;
mod closure_types;
pub mod codegen_c;
pub mod conditional;
pub mod coro;
pub mod diag;
mod fallthrough;
pub mod fmt;
pub mod ir;
pub mod json;
pub mod lexer;
pub mod library;
pub mod library_aliases;
pub mod llvm;
pub mod local_types;
pub mod lsp;
pub mod mcp;
mod module_names;
pub mod modules;
#[cfg(feature = "cranelift")]
pub mod native;
pub mod noalloc;
pub mod ns_errors;
mod observers;
pub mod operators;
pub mod package;
pub mod packs;
pub mod parallel;
pub mod parser;
mod places;
pub mod raw_values;
pub mod regex;
pub mod registry;
pub mod sema;
pub mod semver;
pub mod sha256;
pub mod tar;
pub mod token_rules;
pub mod unavailable;
pub mod unicode;
pub mod unsafety;
pub mod wasm;
mod wrappers;
mod yields;
#[rustfmt::skip]
mod entry;
mod unicode_tables;

use diag::Diagnostic;

/// Runs the front end (lex, parse, type check) on one source file.
pub fn check(src: &str) -> Result<sema::Checked, Diagnostic> {
    check_module(&diag::SourceFile::new("", src))
}

/// Runs the front end on a module of one or more files. With several
/// files, only the one named `main.swift` may contain top-level code, as
/// in Swift.
pub fn check_module(file: &diag::SourceFile) -> Result<sema::Checked, Diagnostic> {
    let tokens = lexer::lex_files(file)?;
    let mut program = parser::parse_source(tokens, Some(std::rc::Rc::new(file.clone())))?;
    modules::resolve(&mut program, file)?;
    if file.file_count() > 1 {
        let is_main = |i: usize| std::path::Path::new(file.file_name(i)).file_name().is_some_and(|n| n == "main.swift");
        let main = (0..file.file_count()).find(|&i| is_main(i));
        let main_globals: Vec<String> = program
            .items
            .iter()
            .filter_map(|item| match item {
                ast::Item::Stmt(ast::Stmt { kind: ast::StmtKind::VarDecl { name, .. }, span })
                    if Some(file.file_of(span.start)) == main =>
                {
                    Some(name.clone())
                }
                _ => None,
            })
            .collect();
        let mut statics: Vec<ast::StaticDecl> = Vec::new();
        let mut items = Vec::new();
        for item in std::mem::take(&mut program.items) {
            let ast::Item::Stmt(s) = &item else {
                items.push(item);
                continue;
            };
            if Some(file.file_of(s.span.start)) == main {
                items.push(item);
                continue;
            }
            let ast::Item::Stmt(s) = item else { unreachable!() };
            let msg = match (s.kind, main) {
                // A global outside `main.swift` is initialized lazily, on
                // first use, like a static stored property (also in a
                // library, which has no `main.swift`).
                (ast::StmtKind::VarDecl { mutable, name, name_span, ty, init: Some(init), .. }, _) => {
                    if main_globals.contains(&name) || statics.iter().any(|st| st.name == name) {
                        return Err(Diagnostic::error(name_span, format!("invalid redeclaration of '{name}'")));
                    }
                    statics.push(ast::StaticDecl {
                        mutable,
                        name,
                        name_span,
                        ty,
                        init,
                        unique: String::new(),
                        resolved: ast::Type::Unknown,
                    });
                    continue;
                }
                (ast::StmtKind::VarDecl { .. }, _) => "global variables outside 'main.swift' need an initial value",
                (ast::StmtKind::TupleDecl { .. }, _) => {
                    "tuple destructuring of global variables outside 'main.swift' is not supported yet"
                }
                (_, None) => "top-level code in a module of several files must be in 'main.swift'",
                _ => "expressions are not allowed at the top level",
            };
            return Err(Diagnostic::error(s.span, msg));
        }
        if !statics.is_empty() {
            let span = statics[0].name_span;
            let computed = items.iter_mut().find_map(|i| match i {
                ast::Item::Enum(e) if e.name == ast::FILE_GLOBALS => Some(e),
                _ => None,
            });
            match computed {
                Some(e) => e.statics = statics,
                None => items.push(ast::Item::Enum(ast::EnumDecl::globals(span, Vec::new(), statics))),
            }
        }
        program.items = items;
    }
    entry::add(&mut program)?;
    sema::check(program)
}

/// Builds the test runner for a module: its files (without `main.swift`)
/// plus a generated `main.swift` that runs every `@Test` function and
/// reports, as Swift Testing does. Returns the module and its test count,
/// or the rendered parse error.
pub fn test_module(
    mut files: Vec<(String, String)>,
    modules: &modules::Modules,
    conditions: &conditional::Conditions,
) -> Result<(diag::SourceFile, usize), String> {
    files.retain(|(n, _)| std::path::Path::new(n).file_name().is_none_or(|f| f != "main.swift"));
    let mut file = diag::SourceFile::concat(files.clone());
    file.set_modules(modules);
    file.conditions = conditions.clone();
    let tests = lexer::lex_files(&file)
        .and_then(|t| parser::parse_source(t, Some(std::rc::Rc::new(file.clone()))))
        .map_err(|d| file.render(&d))?
        .tests;
    files.push(("<test runner>/main.swift".into(), test_runner(&tests)));
    let mut file = diag::SourceFile::concat(files);
    file.set_modules(modules);
    file.conditions = conditions.clone();
    Ok((file, tests.len()))
}

/// The first part of a test run's `main.swift`.
pub(crate) const TEST_RUNNER: &str = r#"var __tsIssues = 0
var __tsTestIssues = 0
var __tsFailed = 0
var __tsCurrent = ""
func __tsExpect(_ ok: Bool, _ what: String, _ loc: String) {
    if !ok {
        __tsIssues += 1
        __tsTestIssues += 1
        print("✘ Test \(__tsCurrent) recorded an issue at \(loc): Expectation failed: \(what)")
    }
}
func __tsIssueCount(_ n: Int) -> String {
    return n == 1 ? "1 issue" : "\(n) issues"
}
func __tsStart(_ name: String) {
    __tsCurrent = name
    __tsTestIssues = 0
}
func __tsFinish() {
    if __tsTestIssues == 0 {
        print("✔ Test \(__tsCurrent) passed.")
    } else {
        __tsFailed += 1
        print("✘ Test \(__tsCurrent) failed with \(__tsIssueCount(__tsTestIssues)).")
    }
}
print("◇ Test run started.")
"#;

fn test_runner(tests: &[ast::TestDecl]) -> String {
    let mut s = String::from(TEST_RUNNER);
    for t in tests {
        let name = match &t.display {
            Some(d) => format!("\\\"{}\\\"", d.replace('\\', "\\\\").replace('"', "\\\"")),
            None => format!("{}()", t.func),
        };
        s.push_str(&format!("__tsStart(\"{name}\")\n"));
        if t.throws {
            s.push_str(&format!(
                "do {{\n    try {}()\n}} catch {{\n    __tsIssues += 1\n    __tsTestIssues += 1\n    print(\"✘ Test \\(__tsCurrent) recorded an issue: Caught error: \\(error)\")\n}}\n",
                t.func
            ));
        } else {
            s.push_str(&format!("{}()\n", t.func));
        }
        s.push_str("__tsFinish()\n");
    }
    let n = tests.len();
    let with = if n == 1 { "1 test".to_string() } else { format!("{n} tests") };
    s.push_str(&format!(
        "if __tsFailed == 0 {{\n    print(\"✔ Test run with {with} passed.\")\n}} else {{\n    print(\"✘ Test run with {with} failed with \\(__tsIssueCount(__tsIssues)).\")\n}}\n"
    ));
    s
}

/// Runs the front end on the source of a runtime library, which may use
/// the memory intrinsics.
pub fn check_runtime(src: &str) -> Result<sema::Checked, Diagnostic> {
    let tokens = lexer::lex(src)?;
    let program = parser::parse(tokens)?;
    sema::check_with(program, true)
}

/// Compiles Swift source to a self-contained C translation unit.
/// `module` is the Swift module name (Swift uses the file name in script
/// mode, or `main`).
pub fn compile_to_c(src: &str, module: &str) -> Result<String, Diagnostic> {
    Ok(codegen_c::generate(&check(src)?, module))
}

/// Lowers Swift source to optimized tinyIR (the subset it covers so far).
/// `module` is the Swift module name, as for `compile_to_c`.
pub fn compile_to_ir(src: &str, module: &str) -> Result<ir::Module, Diagnostic> {
    checked_to_ir(check(src)?, module)
}

fn checked_to_ir(checked: sema::Checked, module: &str) -> Result<ir::Module, Diagnostic> {
    let mut m = ir::lower::lower(&checked.one_thread(), module)?;
    if let Err(e) = ir::verify(&m) {
        panic!("tinyIR verification failed after lowering: {e}\n{m}");
    }
    ir::opt::optimize_program(&mut m);
    if let Err(e) = ir::verify(&m) {
        panic!("tinyIR verification failed after optimization: {e}\n{m}");
    }
    Ok(m)
}

/// Compiles Swift source to a WebAssembly module (WASI preview 1: it
/// imports only `fd_write` and `proc_exit`). Errors come back rendered,
/// as the command line shows them, with `file` as the file name.
pub fn compile_to_wasm(src: &str, file: &str) -> Result<Vec<u8>, String> {
    let module = module_name(std::path::Path::new(file));
    let mut source = diag::SourceFile::new(file, src);
    source.conditions = conditional::Conditions::wasi();
    let mut m = check_module(&source).and_then(|c| checked_to_ir(c, &module)).map_err(|d| source.render(&d))?;
    ir::rt::link_portable(&mut m, ir::suspend::Host::Preview1);
    wasm::compile(&m).map_err(|what| format!("{file}: error: the WebAssembly backend does not support {what} yet"))
}

/// The module name Swift derives from a source file name.
pub fn module_name(path: &std::path::Path) -> String {
    let stem = path.file_stem().map(|s| s.to_string_lossy().to_string()).unwrap_or_default();
    let mut m: String = stem.chars().map(|c| if c.is_alphanumeric() || c == '_' { c } else { '_' }).collect();
    if m.is_empty() || m.starts_with(|c: char| c.is_ascii_digit()) {
        m.insert(0, '_');
    }
    m
}
