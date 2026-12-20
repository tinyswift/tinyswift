//! tinyswift: a small, fast compiler for a subset of Swift.

pub mod ast;
pub mod codegen_c;
pub mod diag;
pub mod ir;
pub mod lexer;
#[cfg(feature = "cranelift")]
pub mod native;
pub mod noalloc;
pub mod package;
pub mod parser;
pub mod sema;
pub mod unicode;
pub mod wasm;
#[rustfmt::skip]
mod unicode_tables;

use diag::Diagnostic;

/// Runs the front end (lex, parse, type check) on one source file.
pub fn check(src: &str) -> Result<sema::Checked, Diagnostic> {
    let tokens = lexer::lex(src)?;
    let program = parser::parse(tokens)?;
    sema::check(program)
}

/// Runs the front end on a module of one or more files. With several
/// files, only the one named `main.swift` may contain top-level code, as
/// in Swift.
pub fn check_module(file: &diag::SourceFile) -> Result<sema::Checked, Diagnostic> {
    let tokens = lexer::lex(&file.text)?;
    let program = parser::parse(tokens)?;
    if file.file_count() > 1 {
        let is_main = |i: usize| std::path::Path::new(file.file_name(i)).file_name().is_some_and(|n| n == "main.swift");
        let main = (0..file.file_count()).find(|&i| is_main(i));
        for item in &program.items {
            let ast::Item::Stmt(s) = item else { continue };
            if Some(file.file_of(s.span.start)) == main {
                continue;
            }
            let msg = match (&s.kind, main) {
                (_, None) => "top-level code in a module of several files must be in 'main.swift'",
                (ast::StmtKind::VarDecl { .. } | ast::StmtKind::TupleDecl { .. }, _) => {
                    "global variables outside 'main.swift' are not supported yet"
                }
                _ => "expressions are not allowed at the top level",
            };
            return Err(Diagnostic::error(s.span, msg));
        }
    }
    sema::check(program)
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
    let mut m = ir::lower::lower(&check(src)?, module)?;
    if let Err(e) = ir::verify(&m) {
        panic!("tinyIR verification failed after lowering: {e}\n{m}");
    }
    ir::opt::optimize(&mut m);
    ir::opt::remove_unused_functions(&mut m);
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
    let source = diag::SourceFile::new(file, src);
    let mut m = compile_to_ir(src, &module).map_err(|d| source.render(&d))?;
    ir::rt::link(&mut m);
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
