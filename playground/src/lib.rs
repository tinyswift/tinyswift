//! The tinyswift compiler as a WebAssembly module for the browser
//! playground. The page writes the file name and then the source (UTF-8)
//! into memory from `ts_buffer(len)`, calls `ts_compile(name_len,
//! src_len)`, and reads the result from
//! `ts_result_ptr()`/`ts_result_len()`: a Wasm module when `ts_compile`
//! returns 0, or rendered error text when it returns 1. `ts_format(src_len)`
//! formats the source in the buffer the same way.

use std::cell::RefCell;

thread_local! {
    static INPUT: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
    static RESULT: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
}

/// A buffer of `len` bytes for the source text; returns its address.
#[unsafe(no_mangle)]
pub extern "C" fn ts_buffer(len: usize) -> *mut u8 {
    INPUT.with(|b| {
        let mut b = b.borrow_mut();
        b.clear();
        b.resize(len, 0);
        b.as_mut_ptr()
    })
}

/// Compiles the source in the buffer, after a file name of `name_len`
/// bytes (the Swift module is named after it): 0 on success (the result
/// is a Wasm module), 1 on error (the result is the message).
#[unsafe(no_mangle)]
pub extern "C" fn ts_compile(name_len: usize, src_len: usize) -> u32 {
    let (name, src) = INPUT.with(|b| {
        let b = b.borrow();
        let name = String::from_utf8_lossy(&b[..name_len]).into_owned();
        (name, String::from_utf8_lossy(&b[name_len..name_len + src_len]).into_owned())
    });
    let (code, out) = match tinyswift::compile_to_wasm(&src, &name) {
        Ok(bytes) => (0, bytes),
        Err(msg) => (1, msg.into_bytes()),
    };
    RESULT.with(|r| *r.borrow_mut() = out);
    code
}

/// Formats the source in the buffer (`src_len` bytes): 0 on success (the
/// result is the formatted text), 1 on error (the result is the message).
#[unsafe(no_mangle)]
pub extern "C" fn ts_format(src_len: usize) -> u32 {
    let src = INPUT.with(|b| String::from_utf8_lossy(&b.borrow()[..src_len]).into_owned());
    let (code, out) = match tinyswift::fmt::format(&src) {
        Ok(text) => (0, text),
        Err(d) => (1, tinyswift::diag::SourceFile::new("main.swift", src.as_str()).render(&d)),
    };
    RESULT.with(|r| *r.borrow_mut() = out.into_bytes());
    code
}

#[unsafe(no_mangle)]
pub extern "C" fn ts_result_ptr() -> *const u8 {
    RESULT.with(|r| r.borrow().as_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn ts_result_len() -> usize {
    RESULT.with(|r| r.borrow().len())
}
