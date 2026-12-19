//! tinyswift: a small, fast compiler for a subset of Swift.

pub mod ast;
pub mod codegen_c;
pub mod diag;
pub mod lexer;
pub mod parser;
pub mod sema;

use diag::Diagnostic;

/// Runs the front end (lex, parse, type check) on one source file.
pub fn check(src: &str) -> Result<sema::Checked, Diagnostic> {
    let tokens = lexer::lex(src)?;
    let program = parser::parse(tokens)?;
    sema::check(program)
}

/// Compiles Swift source to a self-contained C translation unit.
pub fn compile_to_c(src: &str) -> Result<String, Diagnostic> {
    Ok(codegen_c::generate(&check(src)?))
}
