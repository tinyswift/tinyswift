//! End-to-end tests.
//!
//! * `tests/run/*.swift` are compiled and run; stdout must match the sibling
//!   `.out` file. A `// expect-trap: <msg>` line means the program must abort
//!   with `<msg>` on stderr.
//! * `tests/errors/*.swift` must fail to compile. A
//!   `// expect-error: <line>:<col>: <message>` line gives the expected
//!   diagnostic (the message is matched as a prefix).
//! * A `// flags: <flags>` line passes extra flags to the compiler.
//! * Every run test that tinyIR can express also runs through the tinyIR
//!   interpreter (`run-ir`), which must produce the same output and traps.
//!   For programs with classes, the number of objects still alive at exit
//!   must match the C backend's (built with `TS_DEBUG_ARC`).
//! * Every run test the WebAssembly backend supports is compiled to Wasm
//!   and run with Node.js's WASI support (skipped when `node` is missing,
//!   unless `TINYSWIFT_REQUIRE_NODE` is set, as in CI), and again as a
//!   WASI 0.2 component under wasmtime.
//! * With the `cranelift` feature, every run test is also compiled to
//!   native code with the Cranelift backend.
//! * Every run test is compiled with the LLVM backend too (skipped when
//!   `clang` is missing, unless `TINYSWIFT_REQUIRE_CLANG` is set, as in CI).

use std::path::{Path, PathBuf};
use std::process::Command;

#[path = "common/library.rs"]
mod library;
#[path = "common/registry.rs"]
mod registry;

fn bin() -> &'static str {
    env!("CARGO_BIN_EXE_tinyswift")
}

fn swift_files(dir: &str) -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join(dir);
    let mut files: Vec<PathBuf> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == "swift"))
        .collect();
    files.sort();
    assert!(!files.is_empty(), "no tests in {}", dir.display());
    files
}

fn directive<'a>(src: &'a str, key: &str) -> Option<&'a str> {
    src.lines().find_map(|l| l.trim().strip_prefix(key)).map(str::trim)
}

/// Extra compiler flags from a `// flags: ...` line.
fn flags(src: &str) -> Vec<&str> {
    directive(src, "// flags:").map(|f| f.split_whitespace().collect()).unwrap_or_default()
}

/// The program's arguments (after its name), from a `// args: ...` line.
fn program_args(src: &str) -> Vec<&str> {
    directive(src, "// args:").map(|f| f.split_whitespace().collect()).unwrap_or_default()
}

/// A working directory of its own for each suite's programs (which may
/// write files), since the suites run at the same time.
fn work_dir(tag: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("tinyswift-work-{tag}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// The program's standard input: `name.in` next to the test, or nothing.
fn program_stdin(file: &Path) -> std::process::Stdio {
    match std::fs::File::open(file.with_extension("in")) {
        Ok(f) => f.into(),
        Err(_) => std::process::Stdio::null(),
    }
}

#[test]
fn run_tests() {
    run_suite(&[], false);
}

/// The run tests again, compiled with the Cranelift backend.
#[test]
#[cfg(feature = "cranelift")]
fn native_tests() {
    run_suite(&["--backend=cranelift"], true);
}

/// The run tests again, compiled with the LLVM backend.
#[test]
fn llvm_tests() {
    if Command::new("clang").arg("--version").output().is_err() {
        assert!(std::env::var_os("TINYSWIFT_REQUIRE_CLANG").is_none(), "clang is required");
        eprintln!("skipping the LLVM backend tests: clang not found");
        return;
    }
    run_suite(&["--backend=llvm"], true);
}

/// The run tests again with the runtime of programs that run tasks on
/// several threads (atomic reference counts, state per thread), which must
/// behave the same.
#[test]
#[cfg(feature = "cranelift")]
fn parallel_native_tests() {
    run_suite_with(&["--backend=cranelift"], true, true);
}

#[test]
fn parallel_c_tests() {
    run_suite_with(&[], false, true);
}

#[test]
fn parallel_llvm_tests() {
    if Command::new("clang").arg("--version").output().is_ok() {
        run_suite_with(&["--backend=llvm"], true, true);
    }
}

/// `emit-obj --target` produces an object file for each supported target
/// (`scripts/cross.sh` links and runs them under qemu).
#[test]
#[cfg(feature = "cranelift")]
fn cross_objects() {
    let file = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/fib.swift");
    let dir = std::env::temp_dir().join(format!("tinyswift-cross-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    // ELF e_machine, or Mach-O cputype.
    let targets: [(&str, &[u8]); 5] = [
        ("x86_64-unknown-linux-gnu", b"\x7fELF"),
        ("aarch64-unknown-linux-gnu", b"\x7fELF"),
        ("riscv64gc-unknown-linux-gnu", b"\x7fELF"),
        ("x86_64-apple-darwin", b"\xcf\xfa\xed\xfe"),
        ("aarch64-apple-darwin", b"\xcf\xfa\xed\xfe"),
    ];
    let machine = |o: &[u8]| -> u32 {
        if o.starts_with(b"\x7fELF") {
            u16::from_le_bytes([o[18], o[19]]) as u32
        } else {
            u32::from_le_bytes([o[4], o[5], o[6], o[7]])
        }
    };
    let expected = [0x3e, 0xb7, 0xf3, 0x0100_0007, 0x0100_000c];
    for ((t, magic), want) in targets.iter().zip(expected) {
        let out = dir.join(format!("{t}.o"));
        let st = Command::new(bin())
            .arg("emit-obj")
            .arg(format!("--target={t}"))
            .arg(&file)
            .arg("-o")
            .arg(&out)
            .output()
            .unwrap();
        assert!(st.status.success(), "{t}: {}", String::from_utf8_lossy(&st.stderr));
        let o = std::fs::read(&out).unwrap();
        assert!(o.starts_with(magic), "{t}: wrong format");
        assert_eq!(machine(&o), want, "{t}: wrong architecture");
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Compiles and runs every run test with `run <extra>`; tests with
/// `// flags:` are skipped when `ir_only` (their flags only apply to the C
/// backend).
fn run_suite(extra: &[&str], ir_only: bool) {
    run_suite_with(extra, ir_only, false);
}

/// Compiles and runs every run test; with `parallel`, as if each program
/// ran tasks on several threads.
fn run_suite_with(extra: &[&str], ir_only: bool, parallel: bool) {
    let mut failures = Vec::new();
    let backend = extra.first().map_or("c", |b| b.trim_start_matches("--backend="));
    let cwd = work_dir(&format!("{backend}{}", if parallel { "-parallel" } else { "" }));
    for file in swift_files("tests/run") {
        let src = std::fs::read_to_string(&file).unwrap();
        if ir_only && !flags(&src).is_empty() {
            continue;
        }
        let expected = std::fs::read_to_string(file.with_extension("out")).unwrap_or_default();
        let out = Command::new(bin())
            .arg("run")
            .args(extra)
            .args(flags(&src))
            .arg(&file)
            .arg("--")
            .args(program_args(&src))
            .stdin(program_stdin(&file))
            .current_dir(&cwd)
            .envs(parallel.then_some(("TINYSWIFT_PARALLEL", "1")))
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        let name = file.file_name().unwrap().to_string_lossy();
        match directive(&src, "// expect-trap:") {
            Some(msg) => {
                if out.status.success() || !stderr.contains(msg) {
                    failures
                        .push(format!("{name}: expected trap '{msg}', got status {:?}, stderr:\n{stderr}", out.status));
                }
            }
            None if !out.status.success() => {
                failures.push(format!("{name}: failed with {:?}:\n{stderr}", out.status));
                continue;
            }
            None => {}
        }
        if stdout != expected {
            failures.push(format!("{name}: stdout mismatch\n--- expected\n{expected}--- actual\n{stdout}"));
        }
    }
    assert!(failures.is_empty(), "\n{}", failures.join("\n\n"));
}

#[test]
fn ir_tests() {
    let mut failures = Vec::new();
    let cwd = work_dir("ir");
    for file in swift_files("tests/run") {
        let src = std::fs::read_to_string(&file).unwrap();
        if !flags(&src).is_empty() {
            continue;
        }
        let expected = std::fs::read_to_string(file.with_extension("out")).unwrap_or_default();
        let out = Command::new(bin())
            .arg("run-ir")
            .arg(&file)
            .arg("--")
            .args(program_args(&src))
            .stdin(program_stdin(&file))
            .current_dir(&cwd)
            .env("TINYSWIFT_DEBUG_ARC", "1")
            .output()
            .unwrap();
        let name = file.file_name().unwrap().to_string_lossy();
        if out.status.code() == Some(3) {
            // Every run test must stay inside what tinyIR covers.
            failures.push(format!("{name}: outside tinyIR:\n{}", String::from_utf8_lossy(&out.stderr)));
            continue;
        }
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        match directive(&src, "// expect-trap:") {
            Some(msg) if out.status.success() || !stderr.contains(msg) => {
                failures.push(format!("{name}: expected trap '{msg}', got status {:?}, stderr:\n{stderr}", out.status));
            }
            None if !out.status.success() => {
                failures.push(format!("{name}: failed with {:?}:\n{stderr}", out.status));
                continue;
            }
            _ => {}
        }
        if stdout != expected {
            failures.push(format!("{name}: stdout mismatch\n--- expected\n{expected}--- actual\n{stdout}"));
        }
        // Every program must leave as many heap objects alive as the C
        // backend's (which reports nothing when there are none).
        if out.status.success() {
            let live = live_objects(&stderr).unwrap_or(0);
            let c_live = c_live_objects(&file).unwrap_or(0);
            if live != c_live {
                failures.push(format!("{name}: {live} objects alive at exit, the C backend has {c_live}"));
            }
        }
    }
    assert!(failures.is_empty(), "\n{}", failures.join("\n\n"));
}

/// The text form of tinyIR says what a program does: every run test reads
/// back as it was written, and runs from there.
#[test]
fn tinyir_text() {
    let dir = work_dir("tir");
    let mut failures = Vec::new();
    for file in swift_files("tests/run") {
        let src = std::fs::read_to_string(&file).unwrap();
        if !flags(&src).is_empty() {
            continue;
        }
        let name = file.file_name().unwrap().to_string_lossy().to_string();
        let emit = |input: &Path| {
            let out = Command::new(bin()).args(["emit-ir", "-O0"]).arg(input).output().unwrap();
            assert!(out.status.success(), "{name}: {}", String::from_utf8_lossy(&out.stderr));
            String::from_utf8(out.stdout).unwrap()
        };
        let text = emit(&file);
        let tir = dir.join(&name).with_extension("tir");
        std::fs::write(&tir, &text).unwrap();
        if emit(&tir) != text {
            failures.push(format!("{name}: its tinyIR changed when read back"));
            continue;
        }
        // The interpreter has one thread, and `run-ir` lowers programs for it.
        if directive(&src, "// expect-trap:").is_some() || text.contains(" atomic.") {
            continue;
        }
        let expected = std::fs::read_to_string(file.with_extension("out")).unwrap_or_default();
        let out = Command::new(bin())
            .arg("run-ir")
            .arg(&tir)
            .arg("--")
            .args(program_args(&src))
            .stdin(program_stdin(&file))
            .current_dir(&dir)
            .output()
            .unwrap();
        if String::from_utf8_lossy(&out.stdout) != expected {
            failures.push(format!("{name}: its tinyIR ran differently:\n{}", String::from_utf8_lossy(&out.stderr)));
        }
    }
    assert!(failures.is_empty(), "\n{}", failures.join("\n"));
}

/// The count in a "tinyswift: N live objects at exit" report.
fn live_objects(stderr: &str) -> Option<u64> {
    stderr.lines().find_map(|l| l.strip_prefix("tinyswift: ")?.strip_suffix(" live objects at exit")?.parse().ok())
}

/// Builds `file` with the C backend and `TS_DEBUG_ARC`, runs it and
/// returns the number of objects alive at exit.
fn c_live_objects(file: &Path) -> Option<u64> {
    let dir = std::env::temp_dir().join(format!("tinyswift-arc-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let stem = file.file_stem().unwrap().to_string_lossy().to_string();
    let c = dir.join(format!("{stem}.c"));
    let exe = dir.join(&stem);
    let ok = Command::new(bin()).arg("emit-c").arg(file).arg("-o").arg(&c).status().unwrap().success();
    assert!(ok, "emit-c failed for {}", file.display());
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let ok = Command::new(cc)
        .args(["-O1", "-std=c11", "-w", "-DTS_DEBUG_ARC", "-o"])
        .arg(&exe)
        .arg(&c)
        .arg("-lm")
        .status()
        .unwrap()
        .success();
    assert!(ok, "cc failed for {}", file.display());
    let src = std::fs::read_to_string(file).unwrap();
    let out = Command::new(&exe)
        .args(program_args(&src))
        .stdin(program_stdin(file))
        .current_dir(work_dir("arc"))
        .output()
        .unwrap();
    live_objects(&String::from_utf8_lossy(&out.stderr))
}

fn node_available() -> bool {
    let ok = Command::new("node").arg("--version").output().is_ok_and(|o| o.status.success());
    if !ok && std::env::var_os("TINYSWIFT_REQUIRE_NODE").is_some() {
        panic!("node is required for the WebAssembly tests");
    }
    ok
}

#[test]
fn wasm_tests() {
    if !node_available() {
        eprintln!("skipping WebAssembly tests: node not found");
        return;
    }
    let runner = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/support/wasi_run.mjs");
    wasm_suite("wasm", &[], Some(134), |wasm, args, stdin| {
        Command::new("node")
            .arg("--no-warnings")
            .arg(&runner)
            .arg(wasm)
            .args(args)
            .stdin(stdin)
            .current_dir(work_dir("wasm"))
            .output()
            .unwrap()
    });
}

/// Programs that need what only the Wasm backend has to get right: calls
/// in tail position are tail calls (deep tail recursion overflows the
/// stack without them), and freed large blocks are reused (a program that
/// allocates 6 GB in all runs out of memory otherwise).
#[test]
fn wasm_limits() {
    if !node_available() {
        return;
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = temp_dir("wasm-limits");
    std::fs::create_dir_all(&dir).unwrap();
    for (name, expected) in [("tail_calls", "8999997\n"), ("large_blocks", "359400\n")] {
        let wasm = dir.join(name).with_extension("wasm");
        let src = root.join("tests/wasm").join(name).with_extension("swift");
        let out = Command::new(bin()).arg("emit-wasm").arg(&src).arg("-o").arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{name}: {}", String::from_utf8_lossy(&out.stderr));
        let out = Command::new("node")
            .arg("--no-warnings")
            .arg(root.join("tests/support/wasi_run.mjs"))
            .arg(&wasm)
            .output()
            .unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), expected, "{name}: {}", String::from_utf8_lossy(&out.stderr));
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// A program with more constant text than fits below the heap (32 KB)
/// keeps it, the character property table and its heap apart.
#[test]
fn large_constant_data() {
    let dir = temp_dir("large-constants");
    std::fs::create_dir_all(&dir).unwrap();
    let mut src = String::from("var all: [String] = []\n");
    let mut letters = 0;
    for i in 0..400 {
        let text = format!("{i} {}", "abcdefghij ".repeat(i % 30));
        letters += text.chars().filter(|c| c.is_alphabetic()).count();
        src += &format!("all.append(\"{text}\")\n");
    }
    src += "var letters = 0\nfor s in all {\n    for c in s where c.isLetter {\n        letters += 1\n    }\n}\n";
    src += "print(letters, all[399].count, all[0] + all[1] + \"end\")\n";
    let expected = format!("{letters} {} 0 1 abcdefghij end\n", 4 + 11 * 9);
    let file = dir.join("large.swift");
    std::fs::write(&file, src).unwrap();
    let check = |what: &str, cmd: &mut Command| {
        let out = cmd.output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(String::from_utf8_lossy(&out.stdout), expected, "{what}: {err}");
    };
    check("C", Command::new(bin()).arg("run").arg(&file));
    check("interpreter", Command::new(bin()).arg("run-ir").arg(&file));
    if cfg!(feature = "cranelift") {
        check("Cranelift", Command::new(bin()).args(["run", "--backend=cranelift"]).arg(&file));
    }
    if Command::new("clang").arg("--version").output().is_ok() {
        check("LLVM", Command::new(bin()).args(["run", "--backend=llvm"]).arg(&file));
    }
    if node_available() {
        let wasm = dir.join("large.wasm");
        let out = Command::new(bin()).arg("emit-wasm").arg(&file).arg("-o").arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        let runner = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/support/wasi_run.mjs");
        check("WebAssembly", Command::new("node").arg("--no-warnings").arg(runner).arg(&wasm));
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Whether wasmtime is installed; in CI it has to be.
fn wasmtime_available() -> bool {
    let ok = Command::new("wasmtime").arg("--version").output().is_ok_and(|o| o.status.success());
    if !ok {
        assert!(std::env::var_os("TINYSWIFT_REQUIRE_WASMTIME").is_none(), "wasmtime is required for this test");
        eprintln!("skipped: wasmtime not found");
    }
    ok
}

/// `@_extern(wasm)`: functions a host provides to a core module, and WASI
/// 0.2 functions in components.
#[test]
fn wasm_imports() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = temp_dir("wasm-imports");
    std::fs::create_dir_all(&dir).unwrap();
    let emit = |src: &Path, flags: &[&str]| {
        let wasm = dir.join("out.wasm");
        let out = Command::new(bin()).arg("emit-wasm").args(flags).arg(src).arg("-o").arg(&wasm).output().unwrap();
        (wasm, out.status.success(), String::from_utf8_lossy(&out.stderr).into_owned())
    };
    if node_available() {
        for opt in ["-O0", "-O2"] {
            let (wasm, ok, err) = emit(&root.join("tests/wasm/host_imports.swift"), &[opt]);
            assert!(ok, "{err}");
            let runner = root.join("tests/support/wasm_imports.mjs");
            let out = Command::new("node").arg("--no-warnings").arg(runner).arg(&wasm).output().unwrap();
            assert_eq!(
                String::from_utf8_lossy(&out.stdout),
                "42 -3 4.5\n255 -1 false true\nfrom Swift 🌍\n",
                "{}",
                String::from_utf8_lossy(&out.stderr)
            );
        }
    }
    if wasmtime_available() {
        for opt in ["-O0", "-O2"] {
            let (wasm, ok, err) = emit(&root.join("tests/wasm/wasi_imports.swift"), &["--component", opt]);
            assert!(ok, "{err}");
            let out = Command::new("wasmtime").arg("run").arg(&wasm).args(["héllo", "two"]).output().unwrap();
            assert_eq!(
                String::from_utf8_lossy(&out.stdout),
                "false\ntrue true\n10000000\nready: 1 1\nhéllo\ntwo\n3 true\n",
                "{}",
                String::from_utf8_lossy(&out.stderr)
            );
        }
    }
    // Components only import what WASI has, with its types; other targets
    // have no Wasm imports.
    let src = dir.join("bad.swift");
    for (import, ty, flags, want) in [
        ("env\", name: \"now", "()", &["--component"][..], "components cannot import 'now' from 'env'"),
        (
            "wasi:clocks/monotonic-clock@0.2.0\", name: \"now",
            "() -> Int32",
            &["--component"],
            "has the Wasm type () -> (i64), but is declared as () -> (i32)",
        ),
        ("wasi:clocks/monotonic-clock@0.2.0\", name: \"now", "() -> Int32", &[], ""),
    ] {
        std::fs::write(&src, format!("@_extern(wasm, module: \"{import}\")\nfunc f{ty}\n_ = f()\n")).unwrap();
        let (_, ok, err) = emit(&src, flags);
        assert_eq!(ok, want.is_empty(), "{err}");
        assert!(err.contains(want), "{err}");
    }
    let out = Command::new(bin()).arg("run").arg(&src).output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("'f' is a WebAssembly import"), "{err}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// WASI 0.2 components (`emit-wasm --component`), run with wasmtime
/// (skipped when it is missing, unless `TINYSWIFT_REQUIRE_WASMTIME` is set,
/// as in CI). `wasi:cli/exit` only reports failure, so a trap exits with 1.
#[test]
fn component_tests() {
    if !wasmtime_available() {
        return;
    }
    wasm_suite("component", &["--component"], Some(1), |wasm, args, stdin| {
        Command::new("wasmtime").arg("run").arg(wasm).args(args).stdin(stdin).output().unwrap()
    });
}

/// `@_expose(wasm)` functions, called from Node (core module) and from
/// wasmtime (component, `--invoke`).
#[test]
fn wasm_exports() {
    let dir = temp_dir("exports");
    std::fs::create_dir_all(&dir).unwrap();
    let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/run/wasm_exports.swift");
    if node_available() {
        let wasm = dir.join("exports.wasm");
        let out = Command::new(bin()).arg("emit-wasm").arg(&src).arg("-o").arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        let runner = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/support/wasm_exports.mjs");
        let out = Command::new("node").arg("--no-warnings").arg(&runner).arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        let expected = std::fs::read_to_string(src.with_extension("out")).unwrap()
            + "exports: memory _start add scale count_words isEven greet welcome count_chars total squares flip \
               words join_all midpoint norm summarize turn celsius measure cabi_realloc\n\
               42 -2147483648\n6\nmade 3 words\n3n\n1 0\nhi from Swift\n\
               Hello, Node 🌍! Hello, Node 🌍! \nHello, ! \n5n\n100n 0n\n0 1 4 9 0\n0 1 1\nNode|is|🌍 0\na, , é\n1 2 25\n3 3 1\n1 0 0\n100 0 21.5 2\n";
        assert_eq!(String::from_utf8_lossy(&out.stdout), expected);
    }
    if !wasmtime_available() {
        return;
    }
    let wasm = dir.join("exports.component.wasm");
    let out = Command::new(bin()).arg("emit-wasm").arg("--component").arg(&src).arg("-o").arg(&wasm).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    // Component names are kebab case.
    for (call, expected) in [
        ("add(2, 40)", "42\n"),
        ("add(2147483647, 1)", "-2147483648\n"),
        ("scale(1.5, 4.0)", "6\n"),
        ("count-words(3)", "made 3 words\n3\n"),
        ("is-even(255)", "false\n"),
        ("greet()", "hi from Swift\n"),
        ("welcome(\"Wasm 🌍\", 2)", "\"Hello, Wasm 🌍! Hello, Wasm 🌍! \"\n"),
        ("count-chars(\"héllo\")", "5\n"),
        ("total([1, 2, -3, 100])", "100\n"),
        ("squares(3)", "[0, 1, 4]\n"),
        ("total([])", "0\n"),
        ("squares(0)", "[]\n"),
        ("words(\"a bb  ccc\")", "[\"a\", \"bb\", \"ccc\"]\n"),
        ("join-all([\"x\", \"\", \"z\"], \"-\")", "\"x--z\"\n"),
        ("midpoint({x: 0.0, y: 0.0}, {x: 2.0, y: 4.0})", "{x: 1, y: 2}\n"),
        ("summarize([1.0, 2.0, 6.0])", "{count: 3, mean: 3, positive: true}\n"),
        ("flip([true, false])", "[false, true]\n"),
        ("turn(west, true)", "north\n"),
        ("celsius(fahrenheit(212.0))", "100\n"),
        ("measure(21.5, true)", "celsius(21.5)\n"),
        ("measure(21.5, false)", "missing\n"),
    ] {
        let out = Command::new("wasmtime").arg("run").arg("--invoke").arg(call).arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{call}: {}", String::from_utf8_lossy(&out.stderr));
        // wasmtime may print `()` for no result.
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(stdout.starts_with(expected), "{call}: {stdout}");
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Compiles every run test with `emit-wasm <flags>` and runs it with `run`;
/// a trap must exit with `trap_status`.
fn wasm_suite(
    tag: &str,
    extra: &[&str],
    trap_status: Option<i32>,
    run: impl Fn(&Path, &[&str], std::process::Stdio) -> std::process::Output,
) {
    let dir = std::env::temp_dir().join(format!("tinyswift-{tag}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let mut failures = Vec::new();
    for file in swift_files("tests/run") {
        let src = std::fs::read_to_string(&file).unwrap();
        if !flags(&src).is_empty() {
            continue;
        }
        let name = file.file_name().unwrap().to_string_lossy().to_string();
        let wasm = dir.join(&name).with_extension("wasm");
        let out = Command::new(bin()).arg("emit-wasm").args(extra).arg(&file).arg("-o").arg(&wasm).output().unwrap();
        // `// component-error: ...`: what components cannot do yet.
        if let Some(msg) = directive(&src, "// component-error:").filter(|_| tag == "component") {
            if out.status.success() || !String::from_utf8_lossy(&out.stderr).contains(msg) {
                failures.push(format!("{name}: expected the component error '{msg}'"));
            }
            continue;
        }
        if !out.status.success() {
            failures.push(format!("{name}: emit-wasm failed:\n{}", String::from_utf8_lossy(&out.stderr)));
            continue;
        }
        let expected = std::fs::read_to_string(file.with_extension("out")).unwrap_or_default();
        let out = run(&wasm, &program_args(&src), program_stdin(&file));
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        match directive(&src, "// expect-trap:") {
            Some(msg) if out.status.code() != trap_status || !stderr.contains(msg) => {
                failures.push(format!("{name}: expected trap '{msg}', got status {:?}, stderr:\n{stderr}", out.status));
            }
            None if !out.status.success() => {
                failures.push(format!("{name}: failed with {:?}:\n{stderr}", out.status));
                continue;
            }
            _ => {}
        }
        if stdout != expected {
            failures.push(format!("{name}: stdout mismatch\n--- expected\n{expected}--- actual\n{stdout}"));
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
    assert!(failures.is_empty(), "\n{}", failures.join("\n\n"));
}

#[test]
fn error_tests() {
    let mut failures = Vec::new();
    for file in swift_files("tests/errors") {
        let src = std::fs::read_to_string(&file).unwrap();
        let name = file.file_name().unwrap().to_string_lossy().to_string();
        let want = directive(&src, "// expect-error:").unwrap_or_else(|| panic!("{name}: missing expect-error"));
        let out = Command::new(bin()).arg("check").args(flags(&src)).arg(&file).output().unwrap();
        let stderr = String::from_utf8_lossy(&out.stderr);
        if out.status.success() {
            failures.push(format!("{name}: compiled successfully but should have failed"));
            continue;
        }
        let first = stderr.lines().next().unwrap_or("");
        // "<path>:<line>:<col>: error: <message>"
        let got = first.split_once(".swift:").map(|(_, r)| r.replacen(" error: ", " ", 1)).unwrap_or_default();
        if !got.starts_with(want) {
            failures.push(format!("{name}:\n  expected: {want}\n  actual:   {got}"));
        }
    }
    assert!(failures.is_empty(), "\n{}", failures.join("\n"));
}

/// Which declarations may share a name is as in Swift, which
/// `scripts/swift-redeclarations.sh` asks about the same programs.
#[test]
fn redeclarations() {
    first_errors(include_str!("redeclarations.txt"), 650);
}

/// Programs that break one rule each, and valid ones close to them.
/// `scripts/swift-rejected.sh` asks Swift about the same programs.
#[test]
fn rejected() {
    first_errors(include_str!("rejected.txt"), 80);
}

/// Checks the programs in `text`, each of which starts with the line
/// `// name: line:column message` or `// name: ok`.
fn first_errors(text: &str, least: usize) {
    let mut failures = Vec::new();
    let programs = text.strip_prefix("// ").unwrap().split("\n// ");
    let mut count = 0;
    for program in programs {
        let program = format!("// {program}\n");
        let (name, want) = program.lines().next().unwrap().split_once(": ").unwrap();
        let shown = match tinyswift::check(&program) {
            Ok(_) => "ok".to_string(),
            Err(d) => tinyswift::diag::SourceFile::new("x.swift", &program).render(&d).replacen(" error: ", " ", 1),
        };
        let got = shown.lines().next().unwrap().trim_start_matches("x.swift:").replacen(": ", " ", 1);
        if got != want {
            failures.push(format!("{name}: expected {want}, got {got}"));
        }
        count += 1;
    }
    assert!(failures.is_empty() && count > least, "{count} programs\n{}", failures.join("\n"));
}

#[test]
fn json_diagnostics() {
    let file = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/errors/undefined.swift");
    let out = Command::new(bin()).args(["check", "--diagnostics=json"]).arg(&file).output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(!out.status.success());
    assert!(stdout.contains("\"line\":1,\"column\":7"), "{stdout}");
    assert!(stdout.contains("\"message\":\"cannot find 'y' in scope\""), "{stdout}");

    // A likely typo comes with a fix-it.
    let dir = temp_dir("fixit");
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("main.swift");
    std::fs::write(&file, "let total = 3\nprint(totl)\n").unwrap();
    let out = Command::new(bin()).args(["check", "--diagnostics=json"]).arg(&file).output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("\"notes\":[\"did you mean 'total'?\"]"), "{stdout}");
    assert!(stdout.contains("\"line\":2,\"column\":7,\"endLine\":2,\"endColumn\":11,\"text\":\"total\""), "{stdout}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// What is left open in one file is an error at its end, not in the next.
#[test]
fn files_end_where_they_end() {
    let dir = temp_dir("file-ends");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join("main.swift"), "print(1)\n").unwrap();
    for (open, want) in [
        ("struct A {\n    func f() {\n    }\n", "a.swift:4:1: error: expected '}' at end of struct"),
        ("struct A {\n    func f() {", "a.swift:2:15: error: expected '}' at end of block"),
        ("let x = [1,\n", "a.swift:2:1: error: expected expression, found end of file"),
        ("let x = 1 /* one\n", "a.swift:1:11: error: unterminated '/*' comment"),
        ("private struct A {\n", "a.swift:2:1: error: expected '}' at end of struct"),
    ] {
        std::fs::write(dir.join("a.swift"), open).unwrap();
        for files in [["a.swift", "main.swift"], ["main.swift", "a.swift"]] {
            let out = Command::new(bin()).arg("check").args(files).current_dir(&dir).output().unwrap();
            let err = String::from_utf8_lossy(&out.stderr);
            assert_eq!(err.lines().next(), Some(want), "{files:?}");
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn examples_compile() {
    for file in swift_files("examples").into_iter().chain(swift_files("benchmarks")) {
        let out = Command::new(bin()).arg("check").arg(&file).output().unwrap();
        assert!(out.status.success(), "{}: {}", file.display(), String::from_utf8_lossy(&out.stderr));
    }
}

/// Tasks that wait (for a continuation resumed later, `Task.yield`,
/// `Task.sleep`, another task's value) let the others run: natively each
/// task has its own stack; in WebAssembly and the interpreter it saves its
/// state and returns.
#[test]
fn tasks_suspend() {
    let clang = Command::new("clang").arg("--version").output().is_ok();
    let node = node_available();
    let dir = temp_dir("tasks");
    std::fs::create_dir_all(&dir).unwrap();
    for name in [
        "accesses",
        "actors",
        "async_let",
        "detached",
        "groups",
        "large_blocks",
        "main_actor",
        "mutex",
        "parallel",
        "sleeping",
        "start_while_changing",
        "streams",
        "suspend",
        "suspend_deep",
        "suspended_inout",
    ] {
        let src = Path::new(env!("CARGO_MANIFEST_DIR")).join(format!("tests/tasks/{name}.swift"));
        let want = std::fs::read_to_string(src.with_extension("out")).unwrap();
        for backend in ["c", "cranelift", "llvm"] {
            if cfg!(not(feature = "cranelift")) && backend == "cranelift" || backend == "llvm" && !clang {
                continue;
            }
            let out = Command::new(bin()).args(["run", &format!("--backend={backend}")]).arg(&src).output().unwrap();
            assert_eq!(
                String::from_utf8_lossy(&out.stdout),
                want,
                "{name} {backend}: {}",
                String::from_utf8_lossy(&out.stderr)
            );
        }
        for opt in ["-O0", "-O2"] {
            // Too much work for the interpreter.
            if name != "large_blocks" {
                let out = Command::new(bin()).args(["run-ir", opt]).arg(&src).output().unwrap();
                let err = String::from_utf8_lossy(&out.stderr);
                assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name} interpreter {opt}: {err}");
            }
            if node {
                let wasm = dir.join("task.wasm");
                let out = Command::new(bin()).args(["emit-wasm", opt]).arg(&src).arg("-o").arg(&wasm).output().unwrap();
                assert!(out.status.success(), "{name}: {}", String::from_utf8_lossy(&out.stderr));
                let runner = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/support/wasi_run.mjs");
                let out = Command::new("node").arg("--no-warnings").arg(runner).arg(&wasm).output().unwrap();
                let err = String::from_utf8_lossy(&out.stderr);
                assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name} WebAssembly {opt}: {err}");
            }
        }
    }
    // Components sleep too, by way of WASI 0.2.
    if wasmtime_available() {
        let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/tasks/sleeping.swift");
        let wasm = dir.join("sleeping.wasm");
        let out =
            Command::new(bin()).args(["emit-wasm", "--component"]).arg(&src).arg("-o").arg(&wasm).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        let out = Command::new("wasmtime").arg("run").arg(&wasm).output().unwrap();
        let want = std::fs::read_to_string(src.with_extension("out")).unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{}", String::from_utf8_lossy(&out.stderr));
    }
    // A wait that nothing can end is reported.
    let src = dir.join("deadlock.swift");
    let program = "func never() async -> Int {\n    await withCheckedContinuation { _ in }\n}\n\
                   let t = Task { await never() }\nprint(\"waiting\")\nprint(await t.value)\n";
    std::fs::write(&src, program).unwrap();
    for how in [&["run"][..], &["run-ir"]] {
        let out = Command::new(bin()).args(how).arg(&src).output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), "waiting\n", "{how:?}");
        assert!(String::from_utf8_lossy(&out.stderr).contains("deadlock"), "{}", String::from_utf8_lossy(&out.stderr));
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Waits for file descriptors end when a task on another thread closes them.
/// Native only: the runtime functions it calls exist nowhere else.
#[test]
fn closing_ends_waits() {
    let clang = Command::new("clang").arg("--version").output().is_ok();
    let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/native/close_waits.swift");
    for backend in ["c", "cranelift", "llvm"] {
        if cfg!(not(feature = "cranelift")) && backend == "cranelift" || backend == "llvm" && !clang {
            continue;
        }
        let out = Command::new(bin()).args(["run", &format!("--backend={backend}")]).arg(&src).output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(String::from_utf8_lossy(&out.stdout), "400 rounds\n", "{backend}: {err}");
    }
}

/// `examples/http_server.swift` serves HTTP over POSIX sockets on every
/// native backend.
#[test]
fn http_server_example() {
    use std::io::{Read, Write};
    let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/http_server.swift");
    let dir = temp_dir("http");
    std::fs::create_dir_all(&dir).unwrap();
    let clang = Command::new("clang").arg("--version").output().is_ok();
    for backend in ["c", "cranelift", "llvm"] {
        if cfg!(not(feature = "cranelift")) && backend == "cranelift" || backend == "llvm" && !clang {
            continue;
        }
        let exe = dir.join(format!("server-{backend}"));
        let out = Command::new(bin())
            .args(["build", &format!("--backend={backend}")])
            .arg(&src)
            .arg("-o")
            .arg(&exe)
            .output()
            .unwrap();
        assert!(out.status.success(), "{backend}: {}", String::from_utf8_lossy(&out.stderr));
        let port = std::net::TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port();
        let mut server = Command::new(&exe)
            .args([port.to_string(), "1".into()])
            .stdout(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        let mut stream = None;
        for _ in 0..100 {
            match std::net::TcpStream::connect(("127.0.0.1", port)) {
                Ok(s) => {
                    stream = Some(s);
                    break;
                }
                Err(_) => std::thread::sleep(std::time::Duration::from_millis(50)),
            }
        }
        let Some(mut stream) = stream else {
            let _ = server.kill();
            panic!("{backend}: the server did not start listening");
        };
        stream.write_all(b"GET /hello HTTP/1.1\r\nHost: localhost\r\n\r\n").unwrap();
        let mut response = String::new();
        stream.read_to_string(&mut response).unwrap();
        assert!(response.starts_with("HTTP/1.1 200 OK\r\n"), "{backend}: {response}");
        assert!(
            response.ends_with("\r\n\r\nHello from tinyswift! You asked for: GET /hello HTTP/1.1\n"),
            "{backend}: {response}"
        );
        let out = server.wait_with_output().unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            format!("listening on port {port}\nserved 1 requests\n"),
            "{backend}"
        );
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// `packages/TLS`: TLS over OpenSSL, with a self-signed certificate made
/// by `openssl req`. Skipped where OpenSSL's library or tool is missing.
#[test]
fn tls_package() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = temp_dir("tls");
    copy_tree(&root.join("packages/Net"), &dir.join("packages/Net"));
    copy_tree(&root.join("packages/TLS"), &dir.join("packages/TLS"));
    let pkg = dir.join("packages/TLS");
    let made = Command::new("openssl")
        .args(["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-keyout", "key.pem", "-out", "cert.pem"])
        .args(["-days", "2", "-subj", "/CN=localhost", "-addext", "subjectAltName=DNS:localhost"])
        .current_dir(&pkg)
        .output();
    if !made.is_ok_and(|o| o.status.success()) {
        eprintln!("skipping tls_package: no openssl tool");
        return;
    }
    // Homebrew's OpenSSL on macOS is not on the linker's default path.
    let extra: Vec<String> = ["/opt/homebrew/opt/openssl@3/lib", "/usr/local/opt/openssl@3/lib"]
        .iter()
        .filter(|d| Path::new(d).is_dir())
        .map(|d| format!("-L{d}"))
        .collect();
    let backends: &[&str] = if cfg!(feature = "cranelift") { &["c", "cranelift"] } else { &["c"] };
    for backend in backends {
        let out = Command::new(bin())
            .args(["test", &format!("--backend={backend}")])
            .args(&extra)
            .current_dir(&pkg)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        if stderr.contains("-lssl") || stderr.contains("library 'ssl' not found") {
            eprintln!("skipping tls_package: no libssl to link with");
            return;
        }
        assert!(out.status.success(), "{backend}: {stdout}{stderr}");
        assert!(stdout.contains("Test run with 4 tests passed"), "{backend}: {stdout}");
    }
}

/// The Net package (`packages/Net`): its own tests, and the `examples/web`
/// service built on it, driven by its own HTTP client.
#[test]
fn net_package() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = temp_dir("net");
    copy_tree(&root.join("packages/Net"), &dir.join("packages/Net"));
    copy_tree(&root.join("examples/web"), &dir.join("examples/web"));
    let out = Command::new(bin()).arg("test").current_dir(dir.join("packages/Net")).output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(out.status.success(), "{stdout}{}", String::from_utf8_lossy(&out.stderr));
    assert!(stdout.contains("Test run with 11 tests passed"), "{stdout}");
    let web = dir.join("examples/web");
    let backends: &[&str] = if cfg!(feature = "cranelift") { &["c", "cranelift"] } else { &["c"] };
    for backend in backends {
        let out =
            Command::new(bin()).args(["build", &format!("--backend={backend}")]).current_dir(&web).output().unwrap();
        assert!(out.status.success(), "{backend}: {}", String::from_utf8_lossy(&out.stderr));
        let exe = web.join(".build/web");
        let port = std::net::TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port().to_string();
        let server =
            Command::new(&exe).args(["serve", &port, "3"]).stdout(std::process::Stdio::piped()).spawn().unwrap();
        let client = |args: &[&str]| {
            for _ in 0..100 {
                let out = Command::new(&exe).args(args).output().unwrap();
                let s = String::from_utf8_lossy(&out.stdout).into_owned();
                if !s.starts_with("cannot reach") {
                    return s;
                }
                std::thread::sleep(std::time::Duration::from_millis(50));
            }
            panic!("{backend}: the server did not start");
        };
        assert_eq!(client(&["get", &port, "/hello"]), "200 Hello, tinyswift!\n", "{backend}");
        assert_eq!(client(&["post", &port, "/reverse", "tiny"]), "200 ynit", "{backend}");
        assert_eq!(client(&["get", &port, "/nope"]), "404 no route for GET /nope\n", "{backend}");
        let out = server.wait_with_output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), format!("serving on port {port}\n"), "{backend}");
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// The Net package in WebAssembly components, on WASI sockets.
#[test]
fn net_package_wasm() {
    use std::io::{Read, Write};
    if !wasmtime_available() {
        return;
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = temp_dir("net-wasm");
    for p in ["packages/Net", "examples/web", "tests/wasm/net", "tests/wasm/net_tasks"] {
        copy_tree(&root.join(p), &dir.join(p));
    }
    let build = |package: &str| {
        let wasm = dir.join(package).join("out.wasm");
        let out = Command::new(bin())
            .args(["emit-wasm", "--component", "-o"])
            .arg(&wasm)
            .current_dir(dir.join(package))
            .output()
            .unwrap();
        assert!(out.status.success(), "{package}: {}", String::from_utf8_lossy(&out.stderr));
        wasm
    };
    let run = |wasm: &Path, args: &[&str]| {
        let mut c = Command::new("wasmtime");
        c.args(["run", "-S", "inherit-network,allow-ip-name-lookup"]).arg(wasm).args(args);
        c
    };

    // A client and a server in one program.
    let out = run(&build("tests/wasm/net"), &[]).output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    let ipv6 = "IPv6: [\"hello\", \"world\"] bye true\n";
    assert_eq!(
        stdout.replace(ipv6, ""),
        "IPv4: [\"hello\", \"world\"] bye true\nname: [\"hello\", \"world\"] bye true\n[127, 0, 0, 1] true\n200\n\
         nobody there: true\nbad port: true\n",
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );

    // Tasks that wait for sockets let the others run, as in native code.
    let tasks = build("tests/wasm/net_tasks");
    let native = || {
        let mut c = Command::new(bin());
        c.arg("run").current_dir(dir.join("tests/wasm/net_tasks"));
        c
    };
    for (how, mut c) in [("component", run(&tasks, &[])), ("native", native())] {
        let out = c.output().unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "clients: 40\n[\"slept\", \"echo late\"] true\ntrue\nreceived: 8000000\nclosed: true true\ndone\n",
            "{how}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    // The web service, with its own client and with one that sends more
    // than any buffer on the way holds. Two that say nothing yet hold
    // nobody up.
    let web = build("examples/web");
    let port = std::net::TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port().to_string();
    let mut server = run(&web, &["serve", &port, "5"]).stdout(std::process::Stdio::piped()).spawn().unwrap();
    // What it prints before waiting for connections shows right away.
    let mut line = String::new();
    let mut stdout = std::io::BufReader::new(server.stdout.take().unwrap());
    std::io::BufRead::read_line(&mut stdout, &mut line).unwrap();
    assert_eq!(line, format!("serving on port {port}\n"));
    let connect = || {
        let stream = (0..100)
            .find_map(|_| {
                std::thread::sleep(std::time::Duration::from_millis(50));
                std::net::TcpStream::connect(format!("127.0.0.1:{port}")).ok()
            })
            .expect("the server did not start");
        stream.set_read_timeout(Some(std::time::Duration::from_secs(60))).unwrap();
        stream
    };
    let mut quiet = [connect(), connect()];
    write!(quiet[1], "GET /hello HTTP/1.1\r\n").unwrap();
    let mut big = connect();
    let body = "0123456789".repeat(30_000);
    write!(big, "POST /reverse HTTP/1.1\r\nContent-Length: {}\r\n\r\n{body}", body.len()).unwrap();
    let mut response = String::new();
    big.read_to_string(&mut response).unwrap();
    assert!(response.starts_with("HTTP/1.1 200 OK\r\n"), "{}", &response[..response.len().min(200)]);
    assert!(response.ends_with(&format!("\r\n\r\n{}", "9876543210".repeat(30_000))), "{} bytes", response.len());
    let client = |args: &[&str]| String::from_utf8(run(&web, args).output().unwrap().stdout).unwrap();
    assert_eq!(client(&["get", &port, "/hello"]), "200 Hello, tinyswift!\n");
    assert_eq!(client(&["post", &port, "/nope", "x"]), "404 no route for POST /nope\n");
    write!(quiet[0], "GET /hello HTTP/1.1\r\n").unwrap();
    for q in quiet.iter_mut().rev() {
        write!(q, "X-Name: late\r\n\r\n").unwrap();
        let mut response = String::new();
        q.read_to_string(&mut response).unwrap();
        assert!(response.ends_with("\r\n\r\nHello, late!\n"), "{response}");
    }
    assert!(server.wait().unwrap().success());
    let _ = std::fs::remove_dir_all(&dir);
}

/// The firmware examples compile without allocating, to C whose register
/// accesses are volatile (`scripts/embedded.sh` builds and runs them).
/// Backends without physical addresses reject them.
#[test]
fn embedded_examples() {
    for board in ["qemu-mps2", "rp2040", "stm32f4", "esp32c6"] {
        let file = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/embedded").join(board).join("main.swift");
        let out = Command::new(bin()).args(["emit-c", "--no-alloc"]).arg(&file).output().unwrap();
        assert!(out.status.success(), "{board}: {}", String::from_utf8_lossy(&out.stderr));
        let c = String::from_utf8_lossy(&out.stdout);
        assert!(c.contains("*(volatile uint32_t *)(uintptr_t)("), "{board}: no volatile access");
    }
    let file = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/embedded/rp2040/main.swift");
    let out = Command::new(bin()).arg("run-ir").arg(&file).output().unwrap();
    assert_eq!(out.status.code(), Some(3));
    assert!(String::from_utf8_lossy(&out.stderr).contains("memory-mapped registers"));
}

/// Closures that outlive the call can use its `consuming` parameters. (Swift
/// asks for `copy f` here, so this is not in `tests/run`.)
#[test]
fn escaping_consuming_captures() {
    let dir = work_dir("consuming_captures");
    let file = dir.join("main.swift");
    let src = "func count(_ xs: consuming [Int]) -> () -> Int { return { xs.append(1); return xs.count } }\n\
               func next(_ f: consuming @escaping (Int) -> Int) -> () -> Int { f = { $0 + 2 }; return { f(1) } }\n\
               let xs = [1, 2]\nlet c = count(xs)\nprint(c(), c(), xs.count, next({ $0 })())\n";
    std::fs::write(&file, src).unwrap();
    for args in [&["run-ir"][..], &["run", "--backend=c"], &["run", "--backend=cranelift"]] {
        let out = Command::new(bin()).args(args).arg(&file).output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), "3 4 2 3\n", "{}", String::from_utf8_lossy(&out.stderr));
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Retains and releases that cancel out are removed: here every count
/// operation on the borrowed parameter goes away.
#[test]
fn arc_pairs_removed() {
    let src = "final class Box {\n    var n = 0\n    func get() -> Int { n }\n}\n\
               func twice(_ b: Box) -> Int {\n    b.get() + b.get()\n}\nprint(twice(Box()))\n";
    let m = tinyswift::compile_to_ir(src, "main").unwrap();
    // `twice` may be inlined into `main`; either way no count changes.
    for f in m.funcs.iter().filter(|f| !f.name.starts_with('$')) {
        let text = f.to_string();
        assert!(!text.contains("$retain"), "{text}");
    }
}

#[test]
fn arc_pairs_removed_across_blocks() {
    let src = "final class Box {\n    var n = 0\n}\n\
               func bump(_ b: Box, _ c: Bool) -> Int {\n    let other = b\n    if c {\n        other.n += 1\n    } else {\n        other.n -= 1\n    }\n    return other.n\n}\n\
               let box = Box()\nfor i in 0..<4 {\n    print(bump(box, i % 2 == 0))\n}\n";
    let m = tinyswift::compile_to_ir(src, "main").unwrap();
    for f in m.funcs.iter().filter(|f| !f.name.starts_with('$')) {
        let text = f.to_string();
        assert!(!text.contains("$retain"), "{text}");
    }
}

/// Copies directory `from` into a fresh temporary directory.
fn copy_tree(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for e in std::fs::read_dir(from).unwrap() {
        let p = e.unwrap().path();
        let dest = to.join(p.file_name().unwrap());
        if p.is_dir() {
            copy_tree(&p, &dest);
        } else {
            std::fs::copy(&p, &dest).unwrap();
        }
    }
}

fn temp_dir(tag: &str) -> PathBuf {
    let d = std::env::temp_dir().join(format!("tinyswift-test-{tag}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&d);
    d
}

/// `tinyswift test` runs Swift Testing's tests and the classes of XCTest as
/// Swift does (`scripts/swift-testing.sh` compares them with its own).
#[test]
fn tests_of_all_forms() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/testing");
    for name in ["checks", "suites", "waiting", "classes"] {
        let want = std::fs::read_to_string(dir.join(format!("{name}.out"))).unwrap();
        for backend in ["c", "cranelift"] {
            if cfg!(not(feature = "cranelift")) && backend == "cranelift" {
                continue;
            }
            let out = Command::new(bin())
                .args(["test", &format!("--backend={backend}"), &format!("{name}.swift")])
                .current_dir(&dir)
                .output()
                .unwrap();
            let err = String::from_utf8_lossy(&out.stderr);
            assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name}, {backend}: {err}");
            assert_eq!(out.status.code(), Some(1), "{name}, {backend}: {err}");
        }
    }
}

/// A package of several files builds and runs from its directory, with
/// every backend.
#[test]
fn package_builds() {
    let dir = temp_dir("pkg");
    copy_tree(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/packages/shapes"), &dir);
    let want = "(separator initialized)\ncircle: area 6.7\nrect: area 6.0\nsquare: area 16.0\ntotal 28.7\nformatted 4 numbers\n";
    for args in [&["run"][..], &["run-ir"], &["run", "--backend=cranelift"]] {
        if cfg!(not(feature = "cranelift")) && args.len() > 1 {
            continue;
        }
        let out = Command::new(bin()).args(args).current_dir(&dir).output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{args:?}: {}", String::from_utf8_lossy(&out.stderr));
    }
    let out = Command::new(bin()).arg("build").current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let run = Command::new(dir.join(".build/shapes")).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&run.stdout), want);

    // `tinyswift test` runs the @Test functions, with every backend.
    let passed = "◇ Test run started.\n✔ Test rectArea() passed.\n✔ Test \"A square is a rectangle\" passed.\n(separator initialized)\n✔ Test formatting() passed.\n✔ Test run with 3 tests passed.\n";
    for args in [&["test"][..], &["test", "--backend=cranelift"]] {
        if cfg!(not(feature = "cranelift")) && args.len() > 1 {
            continue;
        }
        let out = Command::new(bin()).args(args).current_dir(&dir).output().unwrap();
        assert!(out.status.success(), "{args:?}: {}", String::from_utf8_lossy(&out.stderr));
        assert_eq!(String::from_utf8_lossy(&out.stdout), passed);
    }
    std::fs::write(
        dir.join("Tests/failing.swift"),
        "import Testing\nstruct Oops: Error {}\n@Test func fails() {\n    #expect(1 + 1 == 3)\n}\n@Test func throwing() throws {\n    throw Oops()\n}\n",
    )
    .unwrap();
    let out = Command::new(bin()).arg("test").current_dir(&dir).output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(!out.status.success(), "{stdout}");
    assert!(
        stdout
            .contains("✘ Test fails() recorded an issue at Tests/failing.swift:4:5: Expectation failed: 1 + 1 == 3\n"),
        "{stdout}"
    );
    assert!(stdout.contains("✘ Test throwing() recorded an issue: Caught error: Oops()\n"), "{stdout}");
    assert!(stdout.ends_with("✘ Test run with 5 tests failed with 2 issues.\n"), "{stdout}");
    std::fs::remove_file(dir.join("Tests/failing.swift")).unwrap();

    // Diagnostics name the file and line within it.
    std::fs::write(
        dir.join("Sources/format.swift"),
        "func format(_ d: Double) -> String {\n    return d\n}\nvar formatted = 0\n",
    )
    .unwrap();
    let out = Command::new(bin()).arg("check").arg(&dir).output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("Sources/format.swift:2:12: error: cannot convert"), "{err}");

    // Only main.swift may contain top-level code.
    std::fs::write(dir.join("Sources/format.swift"), "func format(_ d: Double) -> String { \"\" }\nprint(1)\n")
        .unwrap();
    let out = Command::new(bin()).arg("check").arg(&dir).output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("format.swift:2:1: error: expressions are not allowed at the top level"), "{err}");

    // A global outside main.swift needs an initial value and a unique name.
    for (src, msg) in [
        ("var width: Int\n", "format.swift:2:1: error: global variables outside 'main.swift' need an initial value"),
        ("let shapes = 1\n", "format.swift:2:5: error: invalid redeclaration of 'shapes'"),
    ] {
        std::fs::write(
            dir.join("Sources/format.swift"),
            format!("func format(_ d: Double) -> String {{ \"\" }}\n{src}"),
        )
        .unwrap();
        let out = Command::new(bin()).arg("check").arg(&dir).output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert!(err.contains(msg), "{err}");
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// `tinyswift new` creates a package that runs.
#[test]
fn new_package() {
    let dir = temp_dir("new");
    std::fs::create_dir_all(&dir).unwrap();
    let out = Command::new(bin()).args(["new", "hello"]).current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let out = Command::new(bin()).arg("run").current_dir(dir.join("hello")).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), "Hello, world!\n", "{}", String::from_utf8_lossy(&out.stderr));
    let out = Command::new(bin()).arg("test").current_dir(dir.join("hello")).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stdout));
    let out = Command::new(bin()).args(["new", "hello"]).current_dir(&dir).output().unwrap();
    assert!(!out.status.success());
    let _ = std::fs::remove_dir_all(&dir);
}

/// A program calls functions of a C file it is built with, on both native
/// backends, and its output stays in order with the C code's.
#[test]
fn c_interop() {
    let dir = temp_dir("cffi");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(
        dir.join("vec.c"),
        "#include <stdio.h>\n#include <stdint.h>\n#include <stdbool.h>\n\
         int64_t dot3(int64_t a, int64_t b, int64_t c) { return a * 1 + b * 10 + c * 100; }\n\
         uint8_t clamp8(int32_t x) { return x < 0 ? 0 : x > 255 ? 255 : (uint8_t)x; }\n\
         bool is_even(int16_t x) { return x % 2 == 0; }\n\
         double scale(double x, float f) { return x * f; }\n\
         void hello(int32_t n) { printf(\"hello from C %d\\n\", n); }\n\
         void fill(int32_t *p, int64_t n, int32_t v) { for (int64_t i = 0; i < n; i++) p[i] = v + (int32_t)i; }\n\
         int64_t sum(const int32_t *p, int64_t n) { int64_t s = 0; for (int64_t i = 0; i < n; i++) s += p[i]; return s; }\n\
         static double table[3] = { 0.5, 1.5, 2.5 };\n\
         double *get_table(void) { return table; }\n\
         struct particle { uint8_t id; struct { int32_t x, y; } pos; double mass; bool alive; };\n\
         void step(struct particle *p, int64_t n) {\n\
           for (int64_t i = 0; i < n; i++) { p[i].pos.x += p[i].id; p[i].mass *= 2; p[i].alive = !p[i].alive; }\n\
         }\n\
         static struct particle origin = { 42, { -1, -2 }, 0.25, true };\n\
         struct particle *get_origin(void) { return &origin; }\n\
         struct vec2 { double x, y; };\n\
         struct vec2 vadd(struct vec2 a, struct vec2 b) { return (struct vec2){ a.x + b.x, a.y + b.y }; }\n\
         double vlen2(struct vec2 v) { return v.x * v.x + v.y * v.y; }\n\
         struct particle spawn(uint8_t id, struct vec2 at) { return (struct particle){ id, { (int32_t)at.x, (int32_t)at.y }, at.x * at.y, true }; }\n\
         int64_t weigh(struct particle p, int64_t k) { return (int64_t)(p.mass * k) + p.pos.y + p.id + p.alive; }\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("main.swift"),
        "@_extern(c) func dot3(_ a: Int, _ b: Int, _ c: Int) -> Int\n\
         @_extern(c) func clamp8(_ x: Int32) -> UInt8\n\
         @_extern(c, \"is_even\") func isEven(_ x: Int16) -> Bool\n\
         @_extern(c) func scale(_ x: Double, _ f: Float) -> Double\n\
         @_extern(c) func hello(_ n: Int32)\n\
         @_extern(c) func pow(_ x: Double, _ y: Double) -> Double\n\
         @_extern(c) func fill(_ p: UnsafeMutablePointer<Int32>, _ n: Int, _ v: Int32)\n\
         @_extern(c) func sum(_ p: UnsafePointer<Int32>, _ n: Int) -> Int\n\
         @_extern(c, \"get_table\") func getTable() -> UnsafeMutablePointer<Double>\n\
         struct Point { var x: Int32; var y: Int32 }\n\
         struct Particle { var id: UInt8; var pos: Point; var mass: Double; var alive: Bool }\n\
         @_extern(c) func step(_ p: UnsafeMutablePointer<Particle>, _ n: Int)\n\
         @_extern(c, \"get_origin\") func getOrigin() -> UnsafeMutablePointer<Particle>\n\
         print(\"before\")\n\
         hello(7)\n\
         print(dot3(1, 2, 3), clamp8(-5), clamp8(300), clamp8(42))\n\
         print(isEven(4), isEven(-3), scale(1.5, 2), pow(2, 0.5))\n\
         let buf = UnsafeMutablePointer<Int32>.allocate(capacity: 5)\n\
         fill(buf, 5, 10)\n\
         buf[4] = 100\n\
         print(buf[0], buf[3], sum(UnsafePointer(buf), 5))\n\
         buf.deallocate()\n\
         let t = getTable()\n\
         t[1] = t[0] + t[2]\n\
         print(t.pointee, t[1], (t + 2).pointee)\n\
         let ps = UnsafeMutablePointer<Particle>.allocate(capacity: 2)\n\
         ps.initialize(repeating: Particle(id: 3, pos: Point(x: 10, y: 20), mass: 1.5, alive: true), count: 2)\n\
         ps[1].id = 5\n\
         step(ps, 2)\n\
         print(ps[0].pos.x, ps[1].pos.x, ps[1].pos.y, ps[1].mass, ps[0].alive)\n\
         ps.deallocate()\n\
         let o = getOrigin()\n\
         o.pointee.pos.y -= 1\n\
         print(o.pointee.id, o.pointee.pos.x, o.pointee.pos.y, o.pointee.mass, o.pointee.alive)\n\
         struct Vec2 { var x: Double; var y: Double }\n\
         @_extern(c) func vadd(_ a: Vec2, _ b: Vec2) -> Vec2\n\
         @_extern(c) func vlen2(_ v: Vec2) -> Double\n\
         @_extern(c) func spawn(_ id: UInt8, _ at: Vec2) -> Particle\n\
         @_extern(c) func weigh(_ p: Particle, _ k: Int) -> Int\n\
         let v = vadd(Vec2(x: 1, y: 2), Vec2(x: 0.5, y: 4))\n\
         let sp = spawn(9, Vec2(x: 3, y: 7))\n\
         print(v.x, v.y, vlen2(v), sp.id, sp.pos.x, sp.pos.y, sp.mass, sp.alive, weigh(sp, 2))\n",
    )
    .unwrap();
    let want = "before\nhello from C 7\n321 0 255 42\ntrue false 3.0 1.4142135623730951\n10 13 146\n0.5 3.0 2.5\n13 15 20 3.0 false\n42 -1 -3 0.25 true\n1.5 6.0 38.25 9 3 7 21.0 true 59\n";
    let clang = Command::new("clang").arg("--version").output().is_ok();
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin()).args(["run", backend, "main.swift", "vec.c"]).current_dir(&dir).output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{backend}: {}", String::from_utf8_lossy(&out.stderr));
    }
    // The interpreter has only the math functions.
    let out = Command::new(bin()).args(["run-ir", "main.swift"]).current_dir(&dir).output().unwrap();
    assert!(String::from_utf8_lossy(&out.stderr).contains("cannot call the C function 'hello'"));
    let _ = std::fs::remove_dir_all(&dir);
}

/// `import-c` turns a C header into Swift declarations that every native
/// backend can call (`tests/cheader`).
#[test]
fn import_c_header() {
    let src = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/cheader");
    let dir = temp_dir("cheader");
    std::fs::create_dir_all(&dir).unwrap();
    for f in ["vec.h", "vec.c", "main.swift"] {
        std::fs::copy(src.join(f), dir.join(f)).unwrap();
    }
    let out = Command::new(bin()).args(["import-c", "vec.h", "-o", "vec.swift"]).current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let swift = std::fs::read_to_string(dir.join("vec.swift")).unwrap();
    for want in [
        "struct vec2 {\n    var x: Double\n    var y: Double\n}",
        "func vec2_dot(_ a: UnsafePointer<vec2>, _ b: UnsafePointer<vec2>) -> Double",
        "let VEC_ERR_OTHER: Int32 = -1",
        "// skipped: vec_printf: variadic C functions are not supported",
        "func vec_ready(_ arg0: Int32) -> Bool",
    ] {
        assert!(swift.contains(want), "missing {want:?} in:\n{swift}");
    }
    assert!(!swift.contains("vec_twice"), "{swift}");
    let want = "4.0 6.0 11.0\n28 3 256\ntrue true 0.25 3.0\n1099511627776 true false\n";
    let clang = Command::new("clang").arg("--version").output().is_ok();
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .args(["run", backend, "main.swift", "vec.swift", "vec.c"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{backend}: {}", String::from_utf8_lossy(&out.stderr));
    }
    // Handles: incomplete structs as `OpaquePointer`, `void *` as raw pointers.
    std::fs::create_dir_all(dir.join("db")).unwrap();
    for f in ["db.h", "db.c", "main.swift"] {
        std::fs::copy(src.join("db").join(f), dir.join("db").join(f)).unwrap();
    }
    let out =
        Command::new(bin()).args(["import-c", "db/db.h", "-o", "db/db.swift"]).current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let swift = std::fs::read_to_string(dir.join("db/db.swift")).unwrap();
    assert!(swift.contains("func db_cursor(_ d: OpaquePointer) -> OpaquePointer"), "{swift}");
    assert!(
        swift.contains("func db_copy(_ dst: UnsafeMutableRawPointer, _ src: UnsafeRawPointer, _ n: Int) -> Int"),
        "{swift}"
    );
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .args(["run", backend, "db/main.swift", "db/db.swift", "db/db.c"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "0 0 20 -1\n[1, 2]\ntrue\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // Constants keep their values: octal ones, enum values that cannot be
    // imported and those that follow them.
    for how in [&[][..], &["--no-cpp"]] {
        let out = Command::new(bin()).arg("import-c").args(how).arg(src.join("values/values.h")).output().unwrap();
        let swift = String::from_utf8_lossy(&out.stdout).into_owned();
        for want in [
            "let MODE = 0o644",
            "let LOWEST = -0x10",
            "let READ: Int32 = 8",
            "let WRITE: Int32 = 16",
            "let NEXT: Int32 = 17",
            "// skipped: SHIFTED: only integer enum values of 32 bits are supported",
            "// skipped: AFTER_SHIFTED: it follows an enum value that is not supported",
            "let KNOWN: Int32 = -5",
            "    var `repeat`: Int32",
            "func after_all(_ `in`: Int32) -> Int32",
        ] {
            assert!(swift.contains(want), "missing {want:?} in:\n{swift}");
        }
        assert!(!swift.contains("TWICE"), "{swift}");
        std::fs::write(dir.join("values.swift"), swift).unwrap();
        let out = Command::new(bin()).arg("check").arg(dir.join("values.swift")).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    }
    // Pointer fields (a linked list), pointers to pointers (`char **`,
    // `struct handle **`).
    std::fs::create_dir_all(dir.join("list")).unwrap();
    for f in ["list.h", "list.c", "main.swift"] {
        std::fs::copy(src.join("list").join(f), dir.join("list").join(f)).unwrap();
    }
    let out = Command::new(bin())
        .args(["import-c", "list/list.h", "-o", "list/list.swift"])
        .current_dir(&dir)
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let swift = std::fs::read_to_string(dir.join("list/list.swift")).unwrap();
    assert!(swift.contains("var next: UnsafeMutablePointer<node>"), "{swift}");
    assert!(swift.contains("_ out: UnsafeMutablePointer<OpaquePointer>"), "{swift}");
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .args(["run", backend, "list/main.swift", "list/list.swift", "list/list.c"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "8\n3 5 97\ntrue\n13\n2\n1 true\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // Arrays in C structs, as tuples.
    std::fs::create_dir_all(dir.join("arrays")).unwrap();
    for f in ["arrays.h", "arrays.c", "main.swift"] {
        std::fs::copy(src.join("arrays").join(f), dir.join("arrays").join(f)).unwrap();
    }
    let out = Command::new(bin())
        .args(["import-c", "arrays/arrays.h", "-o", "arrays/arrays.swift"])
        .current_dir(&dir)
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let swift = std::fs::read_to_string(dir.join("arrays/arrays.swift")).unwrap();
    assert!(swift.contains("var weights: (Double, Double, Double, Double)"), "{swift}");
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .args(["run", backend, "arrays/main.swift", "arrays/arrays.swift", "arrays/arrays.c"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "7 (1, 2, 3) 1.5 -1\n122.0\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // Memory C hands over through raw pointers, read and written as typed
    // pointers, and typed pointers passed as raw ones.
    let raw = src.join("raw");
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .arg("run")
            .arg(backend)
            .args([raw.join("main.swift"), raw.join("raw.c")])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "10 40\n105\n1.5 -2.5\n7 7\n6\ntrue false\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // C function pointers: Swift functions that C calls back (and libc's
    // `qsort`).
    let cb = src.join("callback");
    let out = Command::new(bin()).arg("import-c").arg(cb.join("callback.h")).output().unwrap();
    let swift = String::from_utf8_lossy(&out.stdout);
    for want in [
        "func each(_ n: Int64, _ visit: @convention(c) (UnsafeMutableRawPointer?, Int64) -> Void, _ ctx: UnsafeMutableRawPointer)",
        "func integrate(_ arg0: @convention(c) (Double) -> Double, _ a: Double, _ b: Double, _ steps: Int32) -> Double",
        "// skipped: visit_ints: callbacks taking typed pointers are not supported yet",
    ] {
        assert!(swift.contains(want), "missing {want:?} in:\n{swift}");
    }
    std::fs::write(dir.join("callback_decls.swift"), swift.as_bytes()).unwrap();
    let out = Command::new(bin()).arg("check").arg(dir.join("callback_decls.swift")).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .arg("run")
            .arg(backend)
            .args([cb.join("main.swift"), cb.join("callback.c")])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "45\n14\ntrue\n9 7 5 3 1\n7\n2 4 6 8\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // Pointers inside C memory (struct fields, pointers to pointers) and
    // nullable typed pointers.
    let ptrs = src.join("ptrs");
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .arg("run")
            .arg(backend)
            .args([ptrs.join("main.swift"), ptrs.join("ptrs.c")])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "fixed 3 6\n26 3\n5 2\nab 2\n10 three\nhello\nfound 2\ntrue -1 2\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // Nullable raw pointers: `nil` is C's null pointer.
    let nullable = src.join("nullable");
    for backend in ["--backend=c", "--backend=cranelift", "--backend=llvm"] {
        if cfg!(not(feature = "cranelift")) && backend.ends_with("cranelift") || backend.ends_with("llvm") && !clang {
            continue;
        }
        let out = Command::new(bin())
            .arg("run")
            .arg(backend)
            .args([nullable.join("main.swift"), nullable.join("nullable.c")])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "false true 1\n5 7\n",
            "{backend}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    // A system header, preprocessed: glibc declares math.h's functions in
    // `bits/` headers through macros.
    if cfg!(target_os = "linux") && Path::new("/usr/include/math.h").exists() {
        std::fs::create_dir_all(dir.join("m")).unwrap();
        let out = Command::new(bin())
            .args(["import-c", "/usr/include/math.h", "-o", "m/cmath.swift"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        std::fs::write(
            dir.join("m/main.swift"),
            "print(hypot(3.0, 4.0), ldexp(1.0, 10), fmaf(2, 3, 1), ilogb(1024.0))\n",
        )
        .unwrap();
        let out = Command::new(bin())
            .args(["run", "m/main.swift", "m/cmath.swift", "-lm"])
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "5.0 1024.0 7.0 10\n",
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// `build --emit-library` makes a static library of the `@_cdecl`
/// functions and a header, which a C program links with.
#[test]
fn c_library() {
    let dir = temp_dir("clib");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(
        dir.join("geometry.swift"),
        "struct Vec2 {\n    var x: Double\n    var y: Double\n}\n\n\
         @_cdecl(\"geo_add\")\nfunc add(_ a: Vec2, _ b: Vec2) -> Vec2 {\n    return Vec2(x: a.x + b.x, y: a.y + b.y)\n}\n\n\
         @_cdecl(\"geo_sum\")\nfunc sum(_ p: UnsafePointer<Int32>, _ n: Int) -> Int {\n    var total = 0\n    for i in 0..<n {\n        total += Int(p[i])\n    }\n    return total\n}\n\n\
         @_cdecl(\"geo_greet\")\nfunc greet(_ times: Int) {\n    for _ in 0..<times {\n        print(\"hello from Swift\")\n    }\n}\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("app.c"),
        "#include <stdio.h>\n#include \"geometry.h\"\n\
         int main(void) {\n\
           Vec2 v = geo_add((Vec2){1, 2}, (Vec2){0.5, 4});\n\
           int32_t xs[] = {1, 2, 3, 40};\n\
           printf(\"%g %g %lld\\n\", v.x, v.y, (long long)geo_sum(xs, 4));\n\
           fflush(stdout);\n\
           geo_greet(2);\n\
           return 0;\n\
         }\n",
    )
    .unwrap();
    let out =
        Command::new(bin()).args(["build", "--emit-library", "geometry.swift"]).current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let header = std::fs::read_to_string(dir.join("geometry.h")).unwrap();
    assert!(header.contains("Vec2 geo_add(Vec2, Vec2);"), "{header}");
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let out =
        Command::new(&cc).args(["app.c", "-L.", "-lgeometry", "-lm", "-o", "app"]).current_dir(&dir).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let out = Command::new(dir.join("app")).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), "1.5 6 46\nhello from Swift\nhello from Swift\n");
    // Top-level code would never run in a library.
    std::fs::write(dir.join("bad.swift"), "print(1)\n").unwrap();
    let out = Command::new(bin()).args(["build", "--emit-library", "bad.swift"]).current_dir(&dir).output().unwrap();
    assert!(String::from_utf8_lossy(&out.stderr).contains("a library cannot have top-level code"));
    library::c_libraries(&|| Command::new(bin()), &[], &dir.join("three"));
    let _ = std::fs::remove_dir_all(&dir);
}

/// Every Swift file in the repository is already formatted, so `fmt`
/// leaves it alone (and it is a fixed point for real-world code). Error
/// tests that do not lex are skipped.
#[test]
fn sources_are_formatted() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    for dir in ["tests/run", "tests/errors", "tests/packages", "tests/library", "examples", "selfhost", "benchmarks"] {
        tinyswift::package::collect_swift(&root.join(dir), &mut files).unwrap();
    }
    files.push(root.join("src/ir/runtime.swift"));
    let mut unformatted = Vec::new();
    for f in files {
        let src = std::fs::read_to_string(&f).unwrap();
        match tinyswift::fmt::format(&src) {
            Ok(out) if out != src => unformatted.push(f.display().to_string()),
            Ok(_) => {}
            Err(d) if d.message.contains("internal error") => panic!("{}: {}", f.display(), d.message),
            Err(_) => {}
        }
    }
    assert!(unformatted.is_empty(), "run `tinyswift fmt` on:\n{}", unformatted.join("\n"));
}

/// `fmt` rewrites files in place, `fmt --check` lists the files it would
/// change, and `fmt -` formats stdin.
#[test]
fn fmt_command() {
    let dir = temp_dir("fmt");
    std::fs::create_dir_all(dir.join("Sources")).unwrap();
    std::fs::write(dir.join("tinyswift.toml"), "[package]\nname = \"f\"\n").unwrap();
    let messy = "func f(x:Int)->Int{\nreturn x*2 // double\n}\nprint(f(x:2))\n";
    let tidy = "func f(x: Int) -> Int {\n    return x * 2 // double\n}\nprint(f(x: 2))\n";
    std::fs::write(dir.join("Sources/main.swift"), messy).unwrap();
    let fmt = |args: &[&str]| Command::new(bin()).arg("fmt").args(args).current_dir(&dir).output().unwrap();
    let out = fmt(&["--check"]);
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), Path::new("Sources/main.swift").display().to_string());
    assert!(fmt(&[]).status.success());
    assert_eq!(std::fs::read_to_string(dir.join("Sources/main.swift")).unwrap(), tidy);
    assert!(fmt(&["--check"]).status.success());
    let mut child = Command::new(bin())
        .args(["fmt", "-"])
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    use std::io::Write;
    child.stdin.take().unwrap().write_all(messy.as_bytes()).unwrap();
    let out = child.wait_with_output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), tidy);
    let _ = std::fs::remove_dir_all(&dir);
}

/// A package uses a path dependency (which has its own path dependency)
/// and a git dependency; the lock file pins the git commit until
/// `tinyswift update`.
#[test]
fn package_dependencies() {
    let dir = temp_dir("deps");
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    write("Units/tinyswift.toml", "[package]\nname = \"Units\"\n");
    write(
        "Units/Sources/units.swift",
        "public func meters(_ x: Double) -> String {\n    return \"\\(x) \\(suffix())\"\n}\n\nfunc suffix() -> String {\n    return \"m\"\n}\n",
    );
    write(
        "Geometry/tinyswift.toml",
        "[package]\nname = \"Geometry\"\n\n[dependencies]\nUnits = { path = \"../Units\" }\n",
    );
    write(
        "Geometry/Sources/square.swift",
        "import Units\n\npublic struct Square {\n    public var side: Double\n    public init(side: Double) {\n        self.side = side\n    }\n    public func describe() -> String {\n        return \"square of \\(meters(side))\"\n    }\n}\n",
    );
    write("Greeter/tinyswift.toml", "[package]\nname = \"Greeter\"\n");
    write("Greeter/Sources/greet.swift", "public func greet() -> String {\n    return \"hello v1\"\n}\n");
    let git = |args: &[&str]| {
        let out = Command::new("git")
            .args(["-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "init.defaultBranch=main"])
            .args(args)
            .current_dir(dir.join("Greeter"))
            .output()
            .unwrap();
        assert!(out.status.success(), "git {args:?}: {}", String::from_utf8_lossy(&out.stderr));
    };
    git(&["init", "-q"]);
    git(&["add", "."]);
    git(&["commit", "-q", "-m", "v1"]);
    let url = dir.join("Greeter").display().to_string();
    write(
        "App/tinyswift.toml",
        &format!(
            "[package]\nname = \"App\"\n\n[dependencies]\nGeometry = {{ path = \"../Geometry\" }}\nGreeter = {{ git = \"{url}\" }}\n"
        ),
    );
    write(
        "App/Sources/main.swift",
        "import Geometry\nimport Greeter\n\nprint(Square(side: 2).describe())\nprint(greet())\n",
    );
    let run = |cmd: &str| {
        let out = Command::new(bin()).arg(cmd).current_dir(dir.join("App")).output().unwrap();
        assert!(out.status.success(), "{cmd}: {}", String::from_utf8_lossy(&out.stderr));
        String::from_utf8_lossy(&out.stdout).to_string()
    };
    assert_eq!(run("run"), "square of 2.0 m\nhello v1\n");
    let lock = std::fs::read_to_string(dir.join("App/tinyswift.lock")).unwrap();
    assert!(lock.contains("name = \"Units\"\nsource = \"path+../Units\""), "{lock}");
    assert!(lock.contains(&format!("source = \"git+{url}\"\nrev = \"")), "{lock}");
    // A new commit upstream changes nothing until `update`.
    write("Greeter/Sources/greet.swift", "public func greet() -> String {\n    return \"hello v2\"\n}\n");
    git(&["commit", "-q", "-am", "v2"]);
    assert_eq!(run("run"), "square of 2.0 m\nhello v1\n");
    assert!(run("update").contains("Greeter"));
    assert_ne!(std::fs::read_to_string(dir.join("App/tinyswift.lock")).unwrap(), lock);
    assert_eq!(run("run"), "square of 2.0 m\nhello v2\n");
    // A dependency's declarations without `public` are its own.
    write("App/Sources/main.swift", "import Geometry\n\nprint(suffix())\n");
    let out = Command::new(bin()).arg("check").current_dir(dir.join("App")).output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("'suffix' is inaccessible due to 'internal' protection level"), "{err}");
    assert!(err.contains("declared in module 'Units' without 'public'"), "{err}");
    // A local of the same name is the root module's own.
    write("App/Sources/main.swift", "let suffix = \"own\"\nprint(suffix)\n");
    assert_eq!(run("run"), "own\n");
    // `import` of a package that is not a dependency fails.
    write("App/Sources/main.swift", "import Nope\n");
    let out = Command::new(bin()).arg("check").current_dir(dir.join("App")).output().unwrap();
    assert!(String::from_utf8_lossy(&out.stderr).contains("no such module 'Nope'"));
    // A cycle is reported.
    write(
        "Units/tinyswift.toml",
        "[package]\nname = \"Units\"\n[dependencies]\nGeometry = { path = \"../Geometry\" }\n",
    );
    let out = Command::new(bin()).arg("check").current_dir(dir.join("App")).output().unwrap();
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("dependency cycle: Geometry -> Units -> Geometry"),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// Two dependencies and the package itself declare the same names (types,
/// functions, globals, C functions), and some of the library's: each
/// module has a namespace of its own, on every backend.
#[test]
fn package_namespaces() {
    let dir = temp_dir("namespaces");
    copy_tree(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/packages/namespaces"), &dir);
    let app = dir.join("App");
    let want = r#"12 <a/> 8 100
Entry(json: Json.Value.number(12), xml: Xml.Value(tag: "a"))
3 5
json 12 xml <a/>
in text: "x""x"
2 2 Stack<Value>(items: [Json.Value.number(1), Json.Value.text("t")])
mine
3
"a.b" Path(parts: ["a", "b"])
1 7
3.0 2.0 [3]
Duration(ticks: 3)
Value(tag: "fn")
cast number(3)
2.0 seconds
json generic 1 xml generic x 2 own same json same
1 a
2 b
4 k
t2 3 100 q2 3
"#;
    for args in [&["run"][..], &["run-ir"], &["run", "--backend=cranelift"]] {
        if cfg!(not(feature = "cranelift")) && args.len() > 1 {
            continue;
        }
        let out = Command::new(bin()).args(args).current_dir(&app).output().unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{args:?}: {}", String::from_utf8_lossy(&out.stderr));
    }
    // The MCP server builds packages on its own.
    let call = format!(
        r#"{{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{{"name":"run","arguments":{{"path":{}}}}}}}"#,
        tinyswift::json::Json::str(app.display().to_string())
    );
    let mut child = Command::new(bin())
        .arg("mcp")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    std::io::Write::write_all(&mut child.stdin.take().unwrap(), (call + "\n").as_bytes()).unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(String::from_utf8_lossy(&out.stdout).contains("t2 3 100 q2 3"), "{}", String::from_utf8_lossy(&out.stdout));

    // What is wrong, and what the error must say.
    let both = "import Json\nimport Xml\n";
    for (src, wants) in [
        (
            format!("{both}let v: Value = Json.parse(\"x\")\n"),
            &[
                "main.swift:3:8: error: 'Value' is ambiguous for type lookup in this context",
                "found in module 'Json': write 'Json.Value' to use this one",
                "found in module 'Xml': write 'Xml.Value' to use this one",
            ][..],
        ),
        (
            format!("{both}print(parse(\"x\"))\n"),
            &["error: ambiguous use of 'parse'", "found candidate 'parse(_: String)' in module 'Xml'"],
        ),
        (
            format!("{both}let v: Json.Value = Xml.parse(\"x\")\n"),
            &["cannot convert value of type 'Xml.Value' to specified type 'Json.Value'"],
        ),
        (
            "import Json\nprint(Json.helper(\"x\"))\n".to_string(),
            &["main.swift:2:7: error: 'helper' is inaccessible", "declared in module 'Json' without 'public'"],
        ),
        ("import Json\nprint(Json.nope)\n".to_string(), &["module 'Json' has no member named 'nope'"]),
        ("import Json\nlet x: Json.Nope = 1\n".to_string(), &["module 'Json' has no member named 'Nope'"]),
        ("print(wrap(1))\n".to_string(), &["cannot find 'wrap' in scope", "add 'import Json' to this file"]),
        ("import Json\nprint(Xml.maxDepth())\n".to_string(), &["cannot find 'Xml' in scope", "add 'import Xml'"]),
    ] {
        std::fs::write(app.join("Sources/main.swift"), &src).unwrap();
        let out = Command::new(bin()).arg("check").current_dir(&app).output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        for w in wants {
            assert!(err.contains(w), "{src}: {err}");
        }
    }
    // A dependency does not see the names of the package that uses it.
    std::fs::write(app.join("Sources/main.swift"), "import Json\n\nfunc own() -> Int {\n    return 1\n}\n").unwrap();
    std::fs::write(dir.join("Json/Sources/more.swift"), "public func leak() -> Int {\n    return own()\n}\n").unwrap();
    let out = Command::new(bin()).arg("check").current_dir(&app).output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr);
    assert!(err.contains("more.swift:2:12: error: cannot find 'own' in scope"), "{err}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// Member access between packages (tests/access/Lib.swift and its users) and
/// inside a module (tests/access/private): what is allowed works, and each
/// program in uses.swift, private_uses.swift and declarations.swift is an
/// error. scripts/swift-access.sh checks that Swift agrees.
#[test]
fn member_access() {
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/access");
    let read = |name: &str| std::fs::read_to_string(source.join(name)).unwrap();
    let dir = temp_dir("access");
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    write("Lib/tinyswift.toml", "[package]\nname = \"Lib\"\n");
    write("Lib/Sources/lib.swift", &read("Lib.swift"));
    write("App/tinyswift.toml", "[package]\nname = \"App\"\n\n[dependencies]\nLib = { path = \"../Lib\" }\n");
    write("App/Sources/main.swift", &read("main.swift"));
    for args in [&["run"][..], &["run-ir"], &["run", "--backend=cranelift"]] {
        if cfg!(not(feature = "cranelift")) && args.len() > 1 {
            continue;
        }
        let out = Command::new(bin()).args(args).current_dir(dir.join("App")).output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(String::from_utf8_lossy(&out.stdout), read("main.out"), "{args:?}: {err}");
    }
    let mut count = 0;
    // The files of one module, and what they keep to themselves.
    let files = [source.join("private/store.swift"), source.join("private/main.swift")];
    for args in [&["run"][..], &["run-ir"], &["run", "--backend=cranelift"]] {
        if cfg!(not(feature = "cranelift")) && args.len() > 1 {
            continue;
        }
        let out = Command::new(bin()).args(args).args(&files).output().unwrap();
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(String::from_utf8_lossy(&out.stdout), read("private/main.out"), "{args:?}: {err}");
    }
    for file in ["uses.swift", "private_uses.swift", "declarations.swift"] {
        for program in read(file).split("// ---\n").skip(1) {
            let want = program.lines().next().unwrap().strip_prefix("// error: ").unwrap();
            let mut check = Command::new(bin());
            check.arg("check");
            if file == "uses.swift" {
                write("App/Sources/main.swift", &format!("import Lib\n{program}"));
                check.current_dir(dir.join("App"));
            } else {
                write("one/main.swift", program);
                if file == "private_uses.swift" {
                    check.arg(&files[0]);
                }
                check.arg(dir.join("one/main.swift"));
            }
            let out = check.output().unwrap();
            let err = String::from_utf8_lossy(&out.stderr);
            assert!(err.contains(&format!("error: {want}")), "{program}\n{err}");
            count += 1;
        }
    }
    assert!(count > 110, "{count}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// A registry's life: publishing, adding, updating, yanking, and what is
/// refused (see `common/registry.rs`).
#[test]
fn package_registry() {
    let dir = temp_dir("registry");
    registry::package_registry(&|| Command::new(bin()), &dir);
    let _ = std::fs::remove_dir_all(&dir);
}

/// The packages in `packages/` can be published, and TLS finds Net in the
/// registry. (Net has global variables, which a library without a
/// `main.swift` may have.)
#[test]
fn publishes_own_packages() {
    let dir = temp_dir("publish");
    copy_tree(&Path::new(env!("CARGO_MANIFEST_DIR")).join("packages"), &dir.join("packages"));
    std::fs::create_dir(dir.join("registry")).unwrap();
    for name in ["Net", "TLS"] {
        let out = Command::new(bin())
            .args(["publish", "--registry", "../../registry"])
            .current_dir(dir.join("packages").join(name))
            .output()
            .unwrap();
        assert!(out.status.success(), "{name}: {}", String::from_utf8_lossy(&out.stderr));
    }
    let index = std::fs::read_to_string(dir.join("registry/index/TLS")).unwrap();
    assert!(index.contains("\"dependencies\":[{\"name\":\"Net\",\"version\":\"0.1\"}]"), "{index}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// The language server checks a package with the editor's text, and
/// answers definition, hover, symbols and formatting.
#[test]
fn language_server() {
    use std::io::{BufRead, BufReader, Read, Write};
    use tinyswift::json::Json;
    let dir = temp_dir("lsp");
    std::fs::create_dir_all(dir.join("Sources")).unwrap();
    std::fs::write(dir.join("tinyswift.toml"), "[package]\nname = \"shapes\"\n").unwrap();
    let shapes =
        "struct Rect {\n    var w: Int\n    var h: Int\n}\n\nfunc area(_ r: Rect) -> Int {\n    return r.w * r.h\n}\n";
    std::fs::write(dir.join("Sources/shapes.swift"), shapes).unwrap();
    std::fs::write(dir.join("Sources/main.swift"), "print(area(Rect(w: 2, h: 3)))\n").unwrap();
    let root = dir.canonicalize().unwrap();
    let main_uri = format!("file://{}/Sources/main.swift", root.display());
    let shapes_uri = format!("file://{}/Sources/shapes.swift", root.display());

    let mut child = Command::new(bin())
        .arg("lsp")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    let mut stdout = BufReader::new(child.stdout.take().unwrap());
    let mut send = |msg: String| {
        write!(stdin, "Content-Length: {}\r\n\r\n{msg}", msg.len()).unwrap();
        stdin.flush().unwrap();
    };
    let mut recv = || -> Json {
        let mut len = 0;
        loop {
            let mut line = String::new();
            stdout.read_line(&mut line).unwrap();
            let line = line.trim_end();
            if line.is_empty() {
                break;
            }
            if let Some(v) = line.strip_prefix("Content-Length: ") {
                len = v.parse().unwrap();
            }
        }
        let mut body = vec![0; len];
        stdout.read_exact(&mut body).unwrap();
        Json::parse(&String::from_utf8(body).unwrap()).unwrap()
    };
    let esc = |s: &str| Json::Str(s.into()).to_string();

    send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#.into());
    let init = recv();
    assert_eq!(init.at(&["result", "capabilities", "definitionProvider"]), Some(&Json::Bool(true)));

    // An error in the open (unsaved) text is reported.
    let bad = "let n: String = area(Rect(w: 2, h: 3))\nprint(n)\n";
    send(format!(
        r#"{{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{{"textDocument":{{"uri":{},"languageId":"swift","version":1,"text":{}}}}}}}"#,
        esc(&main_uri),
        esc(bad)
    ));
    let diag = recv();
    assert_eq!(diag.get("method").and_then(Json::as_str), Some("textDocument/publishDiagnostics"));
    assert_eq!(diag.at(&["params", "uri"]).and_then(Json::as_str), Some(main_uri.as_str()));
    let d = &diag.at(&["params", "diagnostics"]).and_then(Json::as_array).unwrap()[0];
    assert!(d.get("message").and_then(Json::as_str).unwrap().contains("cannot convert"), "{d}");
    assert_eq!(d.at(&["range", "start", "line"]).and_then(Json::as_i64), Some(0));

    // Fixing it clears the diagnostic.
    let good = "let n: Int = area(Rect(w: 2, h: 3))\nprint(n)\n";
    send(format!(
        r#"{{"jsonrpc":"2.0","method":"textDocument/didChange","params":{{"textDocument":{{"uri":{},"version":2}},"contentChanges":[{{"text":{}}}]}}}}"#,
        esc(&main_uri),
        esc(good)
    ));
    let mut cleared = false;
    for _ in 0..2 {
        let m = recv();
        if m.at(&["params", "uri"]).and_then(Json::as_str) == Some(main_uri.as_str()) {
            cleared = m.at(&["params", "diagnostics"]).and_then(Json::as_array).is_some_and(|a| a.is_empty());
            break;
        }
    }
    assert!(cleared);

    // Go to the definition of `area` (line 0, column 15), in another file.
    send(format!(
        r#"{{"jsonrpc":"2.0","id":2,"method":"textDocument/definition","params":{{"textDocument":{{"uri":{}}},"position":{{"line":0,"character":15}}}}}}"#,
        esc(&main_uri)
    ));
    let def = recv();
    let loc = &def.get("result").and_then(Json::as_array).unwrap()[0];
    assert_eq!(loc.get("uri").and_then(Json::as_str), Some(shapes_uri.as_str()));
    assert_eq!(loc.at(&["range", "start", "line"]).and_then(Json::as_i64), Some(5));

    send(format!(
        r#"{{"jsonrpc":"2.0","id":3,"method":"textDocument/hover","params":{{"textDocument":{{"uri":{}}},"position":{{"line":0,"character":22}}}}}}"#,
        esc(&main_uri)
    ));
    let hover = recv();
    assert_eq!(hover.at(&["result", "contents", "value"]).and_then(Json::as_str), Some("```swift\nstruct Rect\n```"));

    // References to `area`: its declaration and its use, in two files.
    send(format!(
        r#"{{"jsonrpc":"2.0","id":31,"method":"textDocument/references","params":{{"textDocument":{{"uri":{}}},"position":{{"line":0,"character":15}},"context":{{"includeDeclaration":true}}}}}}"#,
        esc(&main_uri)
    ));
    let refs = recv();
    let mut uris: Vec<&str> = refs
        .get("result")
        .and_then(Json::as_array)
        .unwrap()
        .iter()
        .filter_map(|l| l.get("uri").and_then(Json::as_str))
        .collect();
    uris.sort();
    let mut want = vec![main_uri.as_str(), shapes_uri.as_str()];
    want.sort();
    assert_eq!(uris, want);

    // Renaming `area` edits both files; `Int` (not declared here) and a
    // keyword as the new name are refused.
    let rename = |id: u32, character: u32, new_name: &str| {
        format!(
            r#"{{"jsonrpc":"2.0","id":{id},"method":"textDocument/rename","params":{{"textDocument":{{"uri":{}}},"position":{{"line":0,"character":{character}}},"newName":"{new_name}"}}}}"#,
            esc(&main_uri)
        )
    };
    send(rename(32, 15, "surface"));
    let renamed = recv();
    let changes = renamed.at(&["result", "changes"]).unwrap();
    for u in [&main_uri, &shapes_uri] {
        let edits = changes.get(u).and_then(Json::as_array).unwrap();
        assert!(edits.iter().all(|e| e.get("newText").and_then(Json::as_str) == Some("surface")));
    }
    send(rename(33, 15, "while"));
    assert_eq!(recv().at(&["error", "code"]).and_then(Json::as_i64), Some(-32602));
    send(rename(34, 8, "Integer"));
    assert_eq!(recv().at(&["error", "code"]).and_then(Json::as_i64), Some(-32602));

    // Hovering a variable shows its type from the checker.
    send(format!(
        r#"{{"jsonrpc":"2.0","id":30,"method":"textDocument/hover","params":{{"textDocument":{{"uri":{}}},"position":{{"line":1,"character":7}}}}}}"#,
        esc(&main_uri)
    ));
    let hover = recv();
    let value = hover.at(&["result", "contents", "value"]).and_then(Json::as_str).unwrap_or_default().to_string();
    assert!(value.starts_with("```swift\nn: Int\n```"), "{value}");

    send(format!(
        r#"{{"jsonrpc":"2.0","id":4,"method":"textDocument/documentSymbol","params":{{"textDocument":{{"uri":{}}}}}}}"#,
        esc(&shapes_uri)
    ));
    let syms = recv();
    let syms = syms.get("result").and_then(Json::as_array).unwrap();
    let names: Vec<&str> = syms.iter().filter_map(|s| s.get("name").and_then(Json::as_str)).collect();
    assert_eq!(names, ["Rect", "area"]);
    assert_eq!(syms[0].get("children").and_then(Json::as_array).map(|c| c.len()), Some(2));

    send(format!(
        r#"{{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{{"textDocument":{{"uri":{},"languageId":"swift","version":1,"text":{}}}}}}}"#,
        esc(&shapes_uri),
        esc("func area(_ r:Rect)->Int{\nreturn r.w*r.h\n}\nstruct Rect {\n    var w: Int\n    var h: Int\n}\n")
    ));
    let _ = recv();
    send(format!(
        r#"{{"jsonrpc":"2.0","id":5,"method":"textDocument/formatting","params":{{"textDocument":{{"uri":{}}},"options":{{"tabSize":4,"insertSpaces":true}}}}}}"#,
        esc(&shapes_uri)
    ));
    let mut fmt = recv();
    while fmt.get("id").is_none() {
        fmt = recv();
    }
    let edit = &fmt.get("result").and_then(Json::as_array).unwrap()[0];
    assert!(
        edit.get("newText")
            .and_then(Json::as_str)
            .unwrap()
            .starts_with("func area(_ r: Rect) -> Int {\n    return r.w * r.h\n}")
    );

    // A receiver whose type only the checker knows: the last good check's.
    for text in [
        "let made = [Rect(w: 1, h: 2)].first!\nprint(made.w)\n",
        "let made = [Rect(w: 1, h: 2)].first!\nprint(made.)\n",
    ] {
        send(format!(
            r#"{{"jsonrpc":"2.0","method":"textDocument/didChange","params":{{"textDocument":{{"uri":{},"version":3}},"contentChanges":[{{"text":{}}}]}}}}"#,
            esc(&main_uri),
            esc(text)
        ));
    }
    send(format!(
        r#"{{"jsonrpc":"2.0","id":13,"method":"textDocument/completion","params":{{"textDocument":{{"uri":{}}},"position":{{"line":1,"character":11}}}}}}"#,
        esc(&main_uri)
    ));
    let mut m = recv();
    while m.get("id").is_none() {
        m = recv();
    }
    let got: Vec<&str> = m
        .get("result")
        .and_then(Json::as_array)
        .unwrap()
        .iter()
        .filter_map(|i| i.get("label").and_then(Json::as_str))
        .collect();
    assert_eq!(got, ["h", "w"]);

    // Completion: members after `.` (here of a variable initialized by a
    // call of `Rect`), and names in scope elsewhere.
    let editing = "let r = Rect(w: 1, h: 1)\nlet total = ar\nprint(r.)\n";
    send(format!(
        r#"{{"jsonrpc":"2.0","method":"textDocument/didChange","params":{{"textDocument":{{"uri":{},"version":3}},"contentChanges":[{{"text":{}}}]}}}}"#,
        esc(&main_uri),
        esc(editing)
    ));
    let labels = |m: &Json| -> Vec<String> {
        m.get("result")
            .and_then(Json::as_array)
            .unwrap()
            .iter()
            .filter_map(|i| i.get("label").and_then(Json::as_str).map(String::from))
            .collect()
    };
    let mut complete = |id: u32, line: usize, character: usize| -> Vec<String> {
        send(format!(
            r#"{{"jsonrpc":"2.0","id":{id},"method":"textDocument/completion","params":{{"textDocument":{{"uri":{}}},"position":{{"line":{line},"character":{character}}}}}}}"#,
            esc(&main_uri)
        ));
        let mut m = recv();
        while m.get("id").is_none() {
            m = recv();
        }
        labels(&m)
    };
    assert_eq!(complete(10, 2, 8), ["h", "w"]);
    assert_eq!(complete(11, 1, 14), ["area"]);
    assert!(complete(12, 2, 1).iter().any(|l| l == "print"));

    // An error with a fix-it offers it as a quick fix.
    send(format!(
        r#"{{"jsonrpc":"2.0","method":"textDocument/didChange","params":{{"textDocument":{{"uri":{},"version":9}},"contentChanges":[{{"text":{}}}]}}}}"#,
        esc(&main_uri),
        esc("let n = 1\nn = 2\nprint(n)\n")
    ));
    loop {
        let m = recv();
        if m.at(&["params", "uri"]).and_then(Json::as_str) == Some(main_uri.as_str())
            && m.at(&["params", "diagnostics"]).and_then(Json::as_array).is_some_and(|a| !a.is_empty())
        {
            break;
        }
    }
    send(format!(
        r#"{{"jsonrpc":"2.0","id":13,"method":"textDocument/codeAction","params":{{"textDocument":{{"uri":{}}},"range":{{"start":{{"line":1,"character":0}},"end":{{"line":1,"character":1}}}},"context":{{"diagnostics":[]}}}}}}"#,
        esc(&main_uri)
    ));
    let mut actions = recv();
    while actions.get("id").is_none() {
        actions = recv();
    }
    let action = &actions.get("result").and_then(Json::as_array).unwrap()[0];
    assert_eq!(action.get("title").and_then(Json::as_str), Some("Change 'let' to 'var'"));
    let edit = &action.at(&["edit", "changes"]).and_then(|c| c.get(&main_uri)).and_then(Json::as_array).unwrap()[0];
    assert_eq!(edit.get("newText").and_then(Json::as_str), Some("var"));
    assert_eq!(edit.at(&["range", "end", "character"]).and_then(Json::as_i64), Some(3));

    send(r#"{"jsonrpc":"2.0","id":6,"method":"shutdown"}"#.into());
    let mut bye = recv();
    while bye.get("id").is_none() {
        bye = recv();
    }
    send(r#"{"jsonrpc":"2.0","method":"exit"}"#.into());
    assert!(child.wait().unwrap().success());
    let _ = std::fs::remove_dir_all(&dir);
}

/// The MCP server gives agents check, run, test and format as tools.
#[test]
fn mcp_server() {
    use std::io::Write;
    use tinyswift::json::Json;
    let dir = temp_dir("mcp");
    std::fs::create_dir_all(dir.join("Sources")).unwrap();
    std::fs::create_dir_all(dir.join("Tests")).unwrap();
    std::fs::write(dir.join("tinyswift.toml"), "[package]\nname = \"calc\"\n").unwrap();
    std::fs::write(dir.join("Sources/main.swift"), "print(double(21))\n").unwrap();
    std::fs::write(dir.join("Sources/double.swift"), "func double(_ x: Int) -> Int {\n    return x * 2\n}\n").unwrap();
    std::fs::write(
        dir.join("Tests/double_tests.swift"),
        "import Testing\n\n@Test func doubles() {\n    #expect(double(2) == 4)\n}\n",
    )
    .unwrap();
    let calls = [
        r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}"#.to_string(),
        r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#.to_string(),
        r#"{"jsonrpc":"2.0","id":2,"method":"tools/list"}"#.to_string(),
        r#"{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"run","arguments":{"source":"for i in 1...3 { print(i * i) }"}}}"#.to_string(),
        r#"{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"check","arguments":{"source":"let x: Int = \"a\"\n"}}}"#.to_string(),
        format!(r#"{{"jsonrpc":"2.0","id":5,"method":"tools/call","params":{{"name":"run","arguments":{{"path":{}}}}}}}"#, Json::str(dir.display().to_string())),
        format!(r#"{{"jsonrpc":"2.0","id":6,"method":"tools/call","params":{{"name":"test","arguments":{{"path":{}}}}}}}"#, Json::str(dir.display().to_string())),
        r#"{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"run","arguments":{"source":"while true {}","max_steps":1000}}}"#.to_string(),
        r#"{"jsonrpc":"2.0","id":8,"method":"tools/call","params":{"name":"format","arguments":{"source":"let x=1+2"}}}"#.to_string(),
        r#"{"jsonrpc":"2.0","id":9,"method":"nope"}"#.to_string(),
        // Tasks that native code would run on several threads.
        format!(
            r#"{{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{{"name":"run","arguments":{{"path":{}}}}}}}"#,
            Json::str(format!("{}/tests/run/task_groups.swift", env!("CARGO_MANIFEST_DIR")))
        ),
    ];
    let mut child = Command::new(bin())
        .arg("mcp")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all((calls.join("\n") + "\n").as_bytes()).unwrap();
    let out = child.wait_with_output().unwrap();
    let replies: Vec<Json> = String::from_utf8_lossy(&out.stdout).lines().map(|l| Json::parse(l).unwrap()).collect();
    assert_eq!(replies.len(), 10, "the notification gets no reply");
    assert_eq!(replies[0].at(&["result", "protocolVersion"]).and_then(Json::as_str), Some("2025-06-18"));
    let tools: Vec<&str> = replies[1]
        .at(&["result", "tools"])
        .and_then(Json::as_array)
        .unwrap()
        .iter()
        .filter_map(|t| t.get("name").and_then(Json::as_str))
        .collect();
    assert_eq!(tools, ["check", "run", "test", "format"]);
    let text = |i: usize| -> (String, bool) {
        let r = &replies[i];
        let t = r.at(&["result", "content"]).and_then(Json::as_array).unwrap()[0].get("text").and_then(Json::as_str);
        (t.unwrap().to_string(), r.at(&["result", "isError"]) == Some(&Json::Bool(true)))
    };
    assert_eq!(text(2), ("1\n4\n9\n[exit status 0]".to_string(), false));
    assert!(text(3).0.contains("main.swift:1:14: error: cannot convert value of type 'String'"));
    assert_eq!(text(4), ("42\n[exit status 0]".to_string(), false));
    assert!(text(5).0.contains("✔ Test run with 1 test passed."), "{}", text(5).0);
    assert!(!text(5).1);
    assert_eq!(
        text(6),
        ("Fatal error: the program ran too long (step limit reached)\n[exit status 134]".to_string(), true)
    );
    assert_eq!(text(7), ("let x = 1 + 2\n".to_string(), false));
    assert_eq!(replies[8].at(&["error", "code"]).and_then(Json::as_i64), Some(-32601));
    let groups = include_str!("run/task_groups.out");
    assert_eq!(text(9), (format!("{groups}[exit status 0]"), false));
    let _ = std::fs::remove_dir_all(&dir);
}

/// Cranelift builds reuse the machine code of the functions that did not
/// change since the last build of the same output.
#[test]
#[cfg(feature = "cranelift")]
fn function_cache() {
    let dir = temp_dir("function-cache");
    let cache = dir.join("cache");
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join("main.swift");
    let program = |n: i32| {
        format!(
            "func twice(_ x: Int) -> Int {{\n    return x * 2\n}}\n\nfunc offset(_ x: Int) -> Int {{\n    return x + {n}\n}}\n\nprint(twice(offset(Int(CommandLine.arguments.count))))\n"
        )
    };
    let run = |n: i32| {
        std::fs::write(&src, program(n)).unwrap();
        let out = Command::new(bin())
            .args(["run", "--backend=cranelift"])
            .arg(&src)
            .env("TINYSWIFT_CACHE_DIR", &cache)
            .env("TINYSWIFT_TIME_PASSES", "1")
            .output()
            .unwrap();
        let err = String::from_utf8(out.stderr).unwrap();
        let line = err.lines().find(|l| l.starts_with("reused")).unwrap_or_else(|| panic!("{err}")).to_string();
        let words: Vec<&str> = line.split(' ').collect();
        (String::from_utf8(out.stdout).unwrap(), words[4].parse::<usize>().unwrap(), words[6].parse::<usize>().unwrap())
    };
    let (out, reused, total) = run(10);
    assert_eq!((out.as_str(), reused), ("22\n", 0));
    // One function changed: the rest come from the cache.
    let (out, reused, again) = run(20);
    assert_eq!(out, "42\n");
    assert_eq!(again, total);
    assert!(reused > 0 && reused < total, "reused {reused} of {total}");
    let _ = std::fs::remove_dir_all(&dir);
}

/// Optimized functions kept from an earlier build are the ones the
/// optimizer would make now: for every test program, built, then built
/// again unchanged, with declarations in front (which renumber its types)
/// and a changed function, and from a damaged cache.
#[test]
fn optimized_ir_cache() {
    use tinyswift::ir;
    let dir = temp_dir("ir_cache");
    std::fs::create_dir_all(&dir).unwrap();
    let before = "final class Shift0 { var x = 1 }\nenum Shift1 { case a(Shift0), b([Shift0?]) }\n\
                  func shift2(_ a: Shift1?, _ b: (Int, Shift0)) -> [String: Shift1]? { return nil }\n";
    let lower = |src: &str| {
        let checked = tinyswift::check_module(&tinyswift::diag::SourceFile::new("main.swift", src)).ok()?;
        ir::lower::lower(&checked, "main").ok()
    };
    // The numbers of reused and of all functions once a function changed, and
    // once types were added as well.
    let check = |file: &Path| -> Option<[(usize, usize); 2]> {
        let name = file.file_name().unwrap().to_string_lossy();
        let cache = dir.join(&*name);
        let build = |lowered: &ir::Module, fresh: &ir::Module| {
            let mut m = lowered.clone();
            let r = ir::cache::optimize(&mut m, &cache, b"compiler");
            assert_eq!(m.funcs.len(), fresh.funcs.len(), "{name}");
            for (a, b) in m.funcs.iter().zip(&fresh.funcs) {
                // (NaN constants are not equal.)
                assert!(a == b || a.to_string() == b.to_string(), "{name}: cached\n{a}\nfresh\n{b}");
            }
            r
        };
        let optimized = |m: &ir::Module| {
            let mut m = m.clone();
            ir::opt::optimize_program(&mut m);
            m
        };
        let src = std::fs::read_to_string(file).unwrap();
        let edited = src.replacen(" + ", " - ", 1);
        let changed = [lower(&edited), lower(&format!("{before}{edited}"))];
        let m = lower(&src)?;
        let fresh = optimized(&m);
        assert_eq!(build(&m, &fresh).reused, 0, "{name}");
        let again = build(&m, &fresh);
        assert_eq!(again.reused, again.total, "{name}");
        let mut bytes = std::fs::read(&cache).unwrap();
        let middle = bytes.len() / 2;
        bytes[middle] ^= 0x55;
        std::fs::write(&cache, bytes).unwrap();
        build(&m, &fresh);
        let [edited, moved] = changed;
        let (edited, moved) = (edited?, moved?);
        let after = |m: &ir::Module| {
            let r = build(m, &optimized(m));
            (r.reused, r.total)
        };
        let first = after(&edited);
        build(&m, &fresh);
        Some([first, after(&moved)])
    };
    let files = std::sync::Mutex::new(swift_files("tests/run").into_iter());
    let next = || files.lock().unwrap().next();
    let results: Vec<[(usize, usize); 2]> = std::thread::scope(|s| {
        let work = || std::iter::from_fn(next).filter_map(|f| check(&f)).collect::<Vec<_>>();
        let threads: Vec<_> = (0..4).map(|_| s.spawn(work)).collect();
        threads.into_iter().flat_map(|t| t.join().unwrap()).collect()
    });
    assert!(results.len() > 100, "only {} programs", results.len());
    // Of the functions the programs use (the others are dropped first), an
    // edit leaves nearly all as they were. Types added before the others
    // change those that call helpers numbered by type.
    for (i, percent) in [(0, 90), (1, 20)] {
        let (reused, total) = results.iter().fold((0, 0), |(a, b), r| (a + r[i].0, b + r[i].1));
        assert!(reused * 100 > total * percent, "edit {i}: reused {reused} of {total}");
    }
    let _ = std::fs::remove_dir_all(&dir);
}

/// Changing a string literal, or adding a global variable, moves the ones
/// after it: the functions that use those must still come from the cache.
#[cfg(feature = "cranelift")]
#[test]
fn moved_data_keeps_code_cached() {
    let dir = temp_dir("moved_data");
    let cache = dir.join("cache");
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join("main.swift");
    let run = |global: &str, text: &str| {
        let program = format!(
            "struct A {{\n    static let first = 1\n{global}\n    static let last = 7\n}}\n\
             func a(_ n: Int) -> String {{ return n == 0 ? \"{text}\" : a(n - 1) }}\n\
             func b(_ n: Int) -> String {{ return n == 0 ? \"other\" : b(n - 1) }}\n\
             func c(_ n: Int) -> Int {{ return n == 0 ? A.last : c(n - 1) }}\n\
             print(a(1), b(1), c(1), A.first)\n"
        );
        std::fs::write(&src, program).unwrap();
        let out = Command::new(bin())
            .args(["run", "--backend=cranelift"])
            .arg(&src)
            .env("TINYSWIFT_CACHE_DIR", &cache)
            .env("TINYSWIFT_TIME_PASSES", "1")
            .output()
            .unwrap();
        let err = String::from_utf8(out.stderr).unwrap();
        let line = err.lines().find(|l| l.starts_with("reused machine code")).unwrap_or_else(|| panic!("{err}"));
        let words: Vec<&str> = line.split(' ').collect();
        let (reused, total) = (words[4].parse::<usize>().unwrap(), words[6].parse::<usize>().unwrap());
        (String::from_utf8(out.stdout).unwrap(), total - reused)
    };
    assert_eq!(run("", "short").0, "short other 7 1\n");
    // Only `main` is compiled again, which copies the (longer) data.
    let (out, compiled) = run("", "a much longer text than before");
    assert_eq!(out, "a much longer text than before other 7 1\n");
    assert!(compiled <= 1, "compiled {compiled} functions");
    // The new global's initializer is new code.
    let (out, compiled) = run("    static let middle = 3", "a much longer text than before");
    assert_eq!(out, "a much longer text than before other 7 1\n");
    assert!(compiled <= 2, "compiled {compiled} functions");
    // New types renumber none of the object kinds in use: new are the
    // helpers of `B`, `[B]` and `$release`, which dispatches on the kinds.
    let types = "    static let middle = 3\n}\nfinal class B { var x = 1 }\nfunc many(_ b: B) -> [B] { return [b, b] }\n\
                 print(many(B()).count)\nfinal class D { var y = [\"d\"] }\nlet d = D()\nextension A {";
    let (_, before) =
        run("    static let middle = 3\n}\nfinal class D { var y = [\"d\"] }\nlet d = D()\nextension A {", "text");
    assert!(before > 0);
    let (out, compiled) = run(types, "text");
    assert_eq!(out, "2\ntext other 7 1\n");
    assert!(compiled <= 8, "compiled {compiled} functions");
    let _ = std::fs::remove_dir_all(&dir);
}

/// `run` and `build` reuse the executable built from the same inputs:
/// the second run takes it from the build cache, and a changed source
/// misses it.
#[test]
fn build_cache() {
    let dir = temp_dir("cache");
    let cache = dir.join("cache");
    std::fs::create_dir_all(&dir).unwrap();
    let src = dir.join("main.swift");
    std::fs::write(&src, "print(\"fresh\")\n").unwrap();
    let run = || {
        let out = Command::new(bin()).arg("run").arg(&src).env("TINYSWIFT_CACHE_DIR", &cache).output().unwrap();
        String::from_utf8(out.stdout).unwrap()
    };
    assert_eq!(run(), "fresh\n");
    let mut entries: Vec<_> = std::fs::read_dir(&cache).unwrap().map(|e| e.unwrap().path()).collect();
    // (Besides the one that says when the cache was last looked through.)
    entries.retain(|p| !p.ends_with("tidied"));
    assert_eq!(entries.len(), 1);
    // Replace the cached executable: the next run must use it.
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::write(&entries[0], "#!/bin/sh\necho cached\n").unwrap();
        std::fs::set_permissions(&entries[0], std::fs::Permissions::from_mode(0o755)).unwrap();
        assert_eq!(run(), "cached\n");
    }
    std::fs::write(&src, "print(\"changed\")\n").unwrap();
    assert_eq!(run(), "changed\n");
    let _ = std::fs::remove_dir_all(&dir);
}
