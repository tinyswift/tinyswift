//! Differential testing: random, well-typed programs (integer arithmetic,
//! control flow, functions, structs, arrays, optionals, strings, closures)
//! must print the same on every backend: C, the tinyIR interpreter,
//! Cranelift, LLVM and WebAssembly. The generated programs are valid Swift that
//! never traps (wrapping arithmetic, safe divisors and indices), so
//! `scripts/swift-diff.sh` also checks them against the Swift toolchain.
//!
//! `cargo test --test difftest` checks a few programs. Set
//! `TINYSWIFT_DIFF_ITERS` and `TINYSWIFT_DIFF_SEED` for more or other
//! programs, and `TINYSWIFT_DIFF_OUT` to a directory to keep each program
//! (`NNN.swift`) with its output (`NNN.out`).

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::Command;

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

    fn chance(&mut self, percent: usize) -> bool {
        self.below(100) < percent
    }

    fn pick<'a, T>(&mut self, xs: &'a [T]) -> &'a T {
        &xs[self.below(xs.len())]
    }
}

/// A generated function: `func name(_ a: Int, _ b: Int) -> Int`.
struct Func {
    name: String,
}

struct Gen {
    rng: Rng,
    out: String,
    indent: usize,
    /// Int variables in scope, and whether each is mutable.
    vars: Vec<(String, bool)>,
    /// `[Int]` variables in scope (never empty).
    arrays: Vec<String>,
    funcs: Vec<Func>,
    /// Structs `S0`, `S1`, ...: two Int fields `a`, `b` and a method `mix`.
    structs: usize,
    counter: usize,
    /// Statements left to generate in this program (bounds its size).
    budget: usize,
}

impl Gen {
    fn fresh(&mut self, prefix: &str) -> String {
        self.counter += 1;
        format!("{prefix}{}", self.counter)
    }

    fn line(&mut self, s: &str) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(s);
        self.out.push('\n');
    }

    fn literal(&mut self) -> String {
        match self.rng.below(10) {
            0 => "9_223_372_036_854_775_807".into(),
            1 => "(0 &- 9_223_372_036_854_775_807)".into(),
            2..=4 => self.rng.below(10).to_string(),
            _ => self.rng.below(100_000).to_string(),
        }
    }

    /// An `Int` expression.
    fn int(&mut self, depth: usize) -> String {
        if depth == 0 || self.rng.chance(25) {
            return self.atom();
        }
        match self.rng.below(12) {
            0..=4 => {
                let op = *self.rng.pick(&["&+", "&-", "&*", "&", "|", "^"]);
                format!("({} {op} {})", self.int(depth - 1), self.int(depth - 1))
            }
            5 => {
                let op = *self.rng.pick(&["/", "%"]);
                format!("({} {op} (({} & 15) + 1))", self.int(depth - 1), self.int(depth - 1))
            }
            6 => {
                let op = *self.rng.pick(&["<<", ">>"]);
                format!("({} {op} {})", self.int(depth - 1), self.rng.below(64))
            }
            // Typed branches keep Swift's solver from picking another integer type.
            7 => format!(
                "({} ? ({} as Int) : ({} as Int))",
                self.cond(depth - 1),
                self.int(depth - 1),
                self.int(depth - 1)
            ),
            8 => {
                let f = *self.rng.pick(&["min", "max"]);
                format!("{f}({}, {})", self.int(depth - 1), self.int(depth - 1))
            }
            9 if !self.funcs.is_empty() => {
                let f = self.rng.below(self.funcs.len());
                let name = self.funcs[f].name.clone();
                format!("{name}({}, {})", self.int(depth - 1), self.int(depth - 1))
            }
            10 if !self.arrays.is_empty() => {
                let a = self.rng.pick(&self.arrays).clone();
                format!("{a}[{}]", self.index(&a, depth - 1))
            }
            11 if self.structs > 0 => {
                let s = self.rng.below(self.structs);
                format!("S{s}(a: {}, b: {}).mix()", self.int(depth - 1), self.int(depth - 1))
            }
            _ => self.atom(),
        }
    }

    fn atom(&mut self) -> String {
        if !self.vars.is_empty() && self.rng.chance(70) {
            return self.rng.pick(&self.vars).0.clone();
        }
        if !self.arrays.is_empty() && self.rng.chance(20) {
            return format!("{}.count", self.rng.pick(&self.arrays));
        }
        self.literal()
    }

    /// A valid index into the (non-empty) array `a`.
    fn index(&mut self, a: &str, depth: usize) -> String {
        format!("(({} % {a}.count) + {a}.count) % {a}.count", self.int(depth))
    }

    /// An `Int` expression where nothing else makes it an `Int`: Swift
    /// gives integer literals there a type of its choice (even `Int128`).
    fn typed_int(&mut self, depth: usize) -> String {
        format!("({} as Int)", self.int(depth))
    }

    fn cond(&mut self, depth: usize) -> String {
        match self.rng.below(5) {
            0 if depth > 0 => {
                let op = *self.rng.pick(&["&&", "||"]);
                format!("({} {op} {})", self.cond(depth - 1), self.cond(depth - 1))
            }
            1 if depth > 0 => format!("!({})", self.cond(depth - 1)),
            _ => {
                let op = *self.rng.pick(&["<", "<=", ">", ">=", "==", "!="]);
                format!("({} {op} {})", self.typed_int(depth), self.typed_int(depth))
            }
        }
    }

    fn mutable_var(&mut self) -> Option<String> {
        let ms: Vec<String> = self.vars.iter().filter(|v| v.1).map(|v| v.0.clone()).collect();
        (!ms.is_empty()).then(|| self.rng.pick(&ms).clone())
    }

    fn block(&mut self, n: usize, loop_depth: usize) {
        let (vars, arrays) = (self.vars.len(), self.arrays.len());
        self.indent += 1;
        for _ in 0..n {
            self.stmt(loop_depth);
        }
        self.indent -= 1;
        self.vars.truncate(vars);
        self.arrays.truncate(arrays);
    }

    fn stmt(&mut self, loop_depth: usize) {
        if self.budget == 0 {
            return;
        }
        self.budget -= 1;
        match self.rng.below(16) {
            0..=2 => {
                let v = self.fresh("v");
                let e = self.int(3);
                self.line(&format!("var {v}: Int = {e}"));
                self.vars.push((v, true));
            }
            3..=4 => match self.mutable_var() {
                Some(v) => {
                    let e = self.int(3);
                    // Swift rejects `x = x`.
                    let op = if e == v { "&+=" } else { *self.rng.pick(&["=", "&+=", "|=", "^="]) };
                    self.line(&format!("{v} {op} {e}"));
                }
                None => self.stmt(loop_depth),
            },
            5..=6 => {
                let e = self.typed_int(3);
                self.line(&format!("print({e})"));
            }
            7 => {
                let (a, b, c) = (self.typed_int(2), self.cond(1), self.typed_int(1));
                self.line(&format!("print(\"x=\\({a}) c=\\({b})\", {c}, separator: \"; \")"));
            }
            8 => {
                let c = self.cond(2);
                self.line(&format!("if {c} {{"));
                self.block(2, loop_depth);
                if self.rng.chance(50) {
                    self.line("} else {");
                    self.block(2, loop_depth);
                }
                self.line("}");
            }
            9 if loop_depth < 2 => {
                let i = self.fresh("i");
                let n = self.rng.below(6);
                self.line(&format!("for {i} in 0..<{n} {{"));
                self.vars.push((i, false));
                self.block(3, loop_depth + 1);
                self.vars.pop();
                self.line("}");
            }
            10 => {
                let a = self.fresh("arr");
                let n = 1 + self.rng.below(4);
                let elems: Vec<String> = (0..n).map(|_| self.int(1)).collect();
                self.line(&format!("var {a}: [Int] = [{}]", elems.join(", ")));
                self.arrays.push(a);
            }
            11 if !self.arrays.is_empty() => {
                let a = self.rng.pick(&self.arrays).clone();
                if self.rng.chance(50) {
                    let e = self.int(2);
                    self.line(&format!("{a}.append({e})"));
                } else {
                    let (i, e) = (self.index(&a, 1), self.int(2));
                    self.line(&format!("{a}[{i}] = {e}"));
                }
            }
            12 if !self.arrays.is_empty() => {
                let a = self.rng.pick(&self.arrays).clone();
                let k = self.int(1);
                match self.rng.below(3) {
                    0 => self.line(&format!("print({a})")),
                    1 => self.line(&format!("print({a}.map {{ $0 &* {k} }})")),
                    _ => self.line(&format!("print({a}.filter {{ $0 > {k} }}.count)")),
                }
            }
            13 => {
                let o = self.fresh("o");
                let (c, e) = (self.cond(1), self.int(2));
                self.line(&format!("let {o}: Int? = {c} ? {e} : nil"));
                let d = self.int(1);
                if self.rng.chance(50) {
                    self.line(&format!("if let u = {o} {{"));
                    self.indent += 1;
                    self.line("print(\"some\", u)");
                    self.indent -= 1;
                    self.line("} else {");
                    self.indent += 1;
                    self.line("print(\"none\")");
                    self.indent -= 1;
                    self.line("}");
                } else {
                    self.line(&format!("print({o} ?? {d})"));
                }
            }
            14 => {
                let e = self.typed_int(2);
                self.line(&format!("switch {e} & 7 {{"));
                self.line("case 0:");
                self.indent += 1;
                self.line("print(\"case 0\")");
                self.indent -= 1;
                self.block(1, loop_depth);
                self.line("case 1...3:");
                self.indent += 1;
                self.line("print(\"case 1\")");
                self.indent -= 1;
                self.block(1, loop_depth);
                self.line("default:");
                self.indent += 1;
                self.line("print(\"case 2\")");
                self.indent -= 1;
                self.block(1, loop_depth);
                self.line("}");
            }
            15 if self.structs > 0 => {
                let s = self.rng.below(self.structs);
                let (a, b) = (self.int(2), self.int(2));
                let v = self.fresh("s");
                self.line(&format!("var {v} = S{s}(a: {a}, b: {b})"));
                let e = self.int(1);
                self.line(&format!("{v}.a = {v}.a &+ {e}"));
                self.line(&format!("print({v}, {v}.mix())"));
            }
            _ => {
                let e = self.typed_int(2);
                self.line(&format!("print(\"\\({e})\".count)"));
            }
        }
    }

    fn program(seed: u64) -> String {
        let mut g = Gen {
            rng: Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1),
            out: String::new(),
            indent: 0,
            vars: Vec::new(),
            arrays: Vec::new(),
            funcs: Vec::new(),
            structs: 0,
            counter: 0,
            budget: 0,
        };
        writeln!(g.out, "// Generated by tests/difftest.rs (seed {seed}).").unwrap();
        for s in 0..1 + g.rng.below(2) {
            g.vars = vec![("a".into(), false), ("b".into(), false)];
            let e = g.int(3);
            g.out += &format!(
                "struct S{s} {{\n    var a: Int\n    var b: Int\n    func mix() -> Int {{\n        return {e}\n    }}\n}}\n"
            );
            g.structs += 1;
        }
        for f in 0..1 + g.rng.below(4) {
            g.vars = vec![("a".into(), false), ("b".into(), false)];
            g.arrays.clear();
            g.budget = 8;
            let name = format!("f{f}");
            g.line(&format!("func {name}(_ a: Int, _ b: Int) -> Int {{"));
            g.indent += 1;
            g.line("var r: Int = a ^ b");
            g.vars.push(("r".into(), true));
            for _ in 0..1 + g.rng.below(5) {
                g.stmt(0);
            }
            let e = g.int(3);
            g.line(&format!("return r &+ {e}"));
            g.indent -= 1;
            g.line("}");
            g.funcs.push(Func { name });
        }
        g.vars.clear();
        g.arrays.clear();
        g.budget = 40;
        while g.budget > 0 {
            g.stmt(0);
        }
        g.out
    }
}

fn tinyswift() -> &'static str {
    env!("CARGO_BIN_EXE_tinyswift")
}

fn run(args: &[&str], file: &Path) -> String {
    let out = Command::new(tinyswift()).args(args).arg(file).output().unwrap();
    assert!(
        out.status.success(),
        "tinyswift {args:?} failed on {}:\n{}",
        file.display(),
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8(out.stdout).unwrap()
}

#[test]
fn backends_agree() {
    let iters: u64 = std::env::var("TINYSWIFT_DIFF_ITERS").ok().and_then(|s| s.parse().ok()).unwrap_or(6);
    let seed: u64 = std::env::var("TINYSWIFT_DIFF_SEED").ok().and_then(|s| s.parse().ok()).unwrap_or(1);
    let keep = std::env::var("TINYSWIFT_DIFF_OUT").ok().map(PathBuf::from);
    let dir =
        keep.clone().unwrap_or_else(|| std::env::temp_dir().join(format!("tinyswift-difftest-{}", std::process::id())));
    std::fs::create_dir_all(&dir).unwrap();
    let wasmtime = Command::new("wasmtime").arg("--version").output().is_ok_and(|o| o.status.success());
    let clang = Command::new("clang").arg("--version").output().is_ok_and(|o| o.status.success());
    for i in 0..iters {
        let s = seed.wrapping_mul(1_000_003).wrapping_add(i);
        let src = Gen::program(s);
        let file = dir.join(format!("{i:03}.swift"));
        std::fs::write(&file, &src).unwrap();
        let expected = run(&["run"], &file);
        let check = |what: &str, got: String| {
            assert!(
                got == expected,
                "{what} differs from C on {} (seed {s}):\n--- C\n{expected}\n--- {what}\n{got}",
                file.display()
            );
        };
        check("tinyIR", run(&["run-ir"], &file));
        if cfg!(feature = "cranelift") {
            check("Cranelift", run(&["run", "--backend=cranelift"], &file));
        }
        if clang {
            check("LLVM", run(&["run", "--backend=llvm"], &file));
        }
        if wasmtime {
            let wasm = dir.join(format!("{i:03}.wasm"));
            run(&["emit-wasm", "-o", wasm.to_str().unwrap()], &file);
            let out = Command::new("wasmtime").arg(&wasm).output().unwrap();
            check("Wasm", String::from_utf8(out.stdout).unwrap());
            std::fs::remove_file(&wasm).ok();
        }
        std::fs::write(dir.join(format!("{i:03}.out")), &expected).unwrap();
    }
    if keep.is_none() {
        std::fs::remove_dir_all(&dir).ok();
    }
}
