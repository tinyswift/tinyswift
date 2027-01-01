//! Mutation fuzzing of the front end: programs from `tests/` and
//! `examples/`, with tokens deleted, duplicated, swapped or cut off, must
//! never make the compiler panic. Errors are fine; crashes are not.
//!
//! `cargo test --test fuzz` runs a fixed, quick set of mutants. Set
//! `TINYSWIFT_FUZZ_ITERS` (mutants per file) and `TINYSWIFT_FUZZ_SEED` for
//! longer or different runs; a failure prints the program that crashed.

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

/// A small deterministic PRNG (xorshift64*).
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 >> 12;
        self.0 ^= self.0 << 25;
        self.0 ^= self.0 >> 27;
        self.0.wrapping_mul(0x2545_F491_4F6C_DD1D)
    }

    fn below(&mut self, n: usize) -> usize {
        (self.next() % n.max(1) as u64) as usize
    }
}

fn sources() -> Vec<(PathBuf, String)> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    for dir in ["tests/run", "tests/errors", "examples"] {
        tinyswift::package::collect_swift(&root.join(dir), &mut files).unwrap();
    }
    files.sort();
    files.into_iter().map(|f| (f.clone(), std::fs::read_to_string(&f).unwrap())).collect()
}

/// Token boundaries of `src` (byte ranges), or of its characters when it
/// does not lex.
fn pieces(src: &str) -> Vec<(usize, usize)> {
    match tinyswift::lexer::lex(src) {
        Ok(toks) => toks.iter().filter(|t| t.span.end > t.span.start).map(|t| (t.span.start, t.span.end)).collect(),
        Err(_) => src.char_indices().map(|(i, c)| (i, i + c.len_utf8())).collect(),
    }
}

fn mutate(src: &str, rng: &mut Rng) -> String {
    let p = pieces(src);
    if p.is_empty() {
        return src.to_string();
    }
    let i = rng.below(p.len());
    let a = p[i];
    let b = p[rng.below(p.len())];
    let text = |r: (usize, usize)| &src[r.0..r.1];
    match rng.below(6) {
        // Delete a token.
        0 => format!("{}{}", &src[..a.0], &src[a.1..]),
        // Duplicate a token.
        1 => format!("{}{} {}", &src[..a.1], " ", text(a)) + &src[a.1..],
        // Replace a token with another from the file.
        2 => format!("{}{}{}", &src[..a.0], text(b), &src[a.1..]),
        // Swap two tokens.
        3 => {
            let (x, y) = if a.0 <= b.0 { (a, b) } else { (b, a) };
            if x.1 > y.0 {
                return src.to_string();
            }
            format!("{}{}{}{}{}", &src[..x.0], text(y), &src[x.1..y.0], text(x), &src[y.1..])
        }
        // Cut the program off.
        4 => src[..a.0].to_string(),
        // Delete a run of up to 30 tokens.
        _ => {
            let end = p[(i + rng.below(30)).min(p.len() - 1)].1;
            format!("{}{}", &src[..a.0], &src[end..])
        }
    }
}

/// Runs the front end, and the back ends on what type-checks. Returns the
/// panic message, if any.
fn compile(src: &str) -> Option<String> {
    let src = src.to_string();
    let r = std::thread::Builder::new()
        .stack_size(256 << 20)
        .spawn(move || {
            catch_unwind(AssertUnwindSafe(|| {
                let _ = tinyswift::fmt::format(&src);
                let file = tinyswift::diag::SourceFile::new("main.swift", src.as_str());
                if let Ok(checked) = tinyswift::check_module(&file) {
                    let _ = tinyswift::codegen_c::generate(&checked, "main");
                    let _ = tinyswift::compile_to_ir(&src, "main");
                }
            }))
        })
        .unwrap()
        .join()
        .unwrap();
    r.err().map(|e| {
        e.downcast_ref::<String>()
            .cloned()
            .or_else(|| e.downcast_ref::<&str>().map(|s| s.to_string()))
            .unwrap_or_else(|| "panic".into())
    })
}

#[test]
fn mutants_do_not_crash_the_compiler() {
    let iters: usize = std::env::var("TINYSWIFT_FUZZ_ITERS").ok().and_then(|v| v.parse().ok()).unwrap_or(12);
    let seed: u64 = std::env::var("TINYSWIFT_FUZZ_SEED").ok().and_then(|v| v.parse().ok()).unwrap_or(0x5eed);
    // The programs being compiled, for crashes that abort (a stack overflow
    // cannot be caught): `<TINYSWIFT_FUZZ_TRACE>.0` and so on, for each thread.
    let trace = std::env::var("TINYSWIFT_FUZZ_TRACE").ok();
    std::panic::set_hook(Box::new(|_| {}));
    let files = sources();
    let next = AtomicUsize::new(0);
    let failures = Mutex::new(Vec::new());
    let work = |worker: usize| {
        while let Some((i, (path, src))) = {
            let i = next.fetch_add(1, Ordering::Relaxed);
            files.get(i).map(|f| (i, f))
        } {
            let mut rng = Rng(seed ^ (i as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15));
            for _ in 0..iters {
                let mut m = mutate(src, &mut rng);
                if rng.below(3) == 0 {
                    m = mutate(&m, &mut rng);
                }
                if let Some(trace) = &trace {
                    std::fs::write(format!("{trace}.{worker}"), &m).unwrap();
                }
                if let Some(msg) = compile(&m) {
                    let crash = format!("--- {} (mutant) panicked: {msg}\n{m}", path.display());
                    failures.lock().unwrap().push(crash);
                    break;
                }
            }
        }
    };
    let workers = std::thread::available_parallelism().map_or(1, |n| n.get());
    std::thread::scope(|s| {
        (0..workers).for_each(|k| {
            drop(s.spawn({
                let work = &work;
                move || work(k)
            }))
        })
    });
    let failures = failures.into_inner().unwrap();
    let _ = std::panic::take_hook();
    assert!(failures.is_empty(), "{} crashes:\n{}", failures.len(), failures.join("\n"));
}
