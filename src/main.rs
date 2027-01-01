use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

use tinyswift::diag::SourceFile;
use tinyswift::package::Package;
use tinyswift::registry::{Registry, Release};

#[cfg(feature = "mimalloc")]
#[global_allocator]
static ALLOCATOR: mimalloc::MiMalloc = mimalloc::MiMalloc;

const USAGE: &str = "\
tinyswift — a small, fast compiler for a subset of Swift

USAGE:
    tinyswift new <name>                       Create a package in directory <name>
    tinyswift import-c <header.h> [-o <out>]   Swift declarations (@_extern(c)
                                               functions, structs, constants)
                                               for a C header
    tinyswift run <file.swift> [-- args...]    Compile and run
    tinyswift build <file.swift> [-o <out>]    Compile to a native executable
    tinyswift test [files...]                  Run the @Test functions (of the
                                               package, Sources/ and Tests/)
    tinyswift check <file.swift>               Type-check only
    tinyswift update                           Update the package's dependencies
                                               (and tinyswift.lock)
    tinyswift add <name>[@<version>] [--registry <name>]
                                               Depend on a package from a registry
    tinyswift publish [--registry <registry>] [--dry-run]
                                               Add this version of the package to
                                               a registry in a directory
    tinyswift yank [--undo] <name> <version> [--registry <registry>]
                                               Withdraw a published version from
                                               new uses
    tinyswift lsp                              Run the language server (LSP over
                                               stdin/stdout) for editors
    tinyswift mcp                              Run the MCP server: check, run, test
                                               and format as tools for AI agents
    tinyswift fmt [--check] [files or dirs...] Format source files in place (all
                                               of the package without arguments;
                                               `-` formats stdin to stdout)
    tinyswift emit-c <file.swift> [-o <out>]   Print the generated C
    tinyswift emit-ir <file.swift>             Print the program in tinyIR (which
                                               run, build, run-ir and emit-*
                                               also take, as <file.tir>)
    tinyswift run-ir <file.swift>              Run through the tinyIR interpreter
    tinyswift emit-obj <file.swift> [-o <out>]  Compile to an object file with Cranelift
    tinyswift emit-llvm <file.swift> [-o <out>] Print the program in LLVM IR
    tinyswift emit-wasm <file.swift> [-o <out>]
                                               Compile to a WebAssembly (WASI) module

    Every command takes one or more files (the module's top-level code goes
    in main.swift), or none inside a package: a directory with a
    tinyswift.toml manifest and sources under Sources/. A package builds to
    .build/<name>.

OPTIONS:
    --diagnostics=json    Print errors as JSON lines (for editors and agents)
    -O0 / -O2             Optimization level for the C compiler (default -O2)
    --no-alloc            Reject anything that allocates on the heap (for
                          firmware, kernels and other heapless targets)
    --strict-memory-safety
                          Require `unsafe` in front of every expression that
                          uses pointers (Swift 6.2 strict memory safety)
    --backend=<c|cranelift|llvm>
                          With build and run: generate C and compile it with
                          the C compiler (default), generate machine code
                          directly with Cranelift (much faster to compile;
                          the C compiler is only used to link), or generate
                          LLVM IR and optimize it with clang (fastest code)
    --target=<triple>     Cross-compile (with --backend=cranelift and emit-obj):
                          x86_64, aarch64 or riscv64 Linux, x86_64 or
                          aarch64 macOS. The linker gets `-target <triple>`,
                          so set CC to a cross linker such as `zig cc` or
                          clang
    -D <NAME>             Make NAME true in `#if` conditions
    --static              Link a static executable
    --emit-library        With build: a static C library (lib<name>.a) of the
                          functions marked @_cdecl(\"c_name\"), and a header
                          (<name>.h) declaring them
    x.c x.o libx.a -lx -Ldir
                          C sources, objects and libraries to link with,
                          for functions declared with @_extern(c)
    --component           With emit-wasm: emit a WASI 0.2 component (exports
                          wasi:cli/run) instead of a WASI preview 1 module

ENVIRONMENT:
    CC                   C compiler to use (default: cc; the LLVM backend
                         uses it if it is a clang, else clang)
    TINYSWIFT_DEBUG_ARC  With run-ir: report objects still alive at exit
    TINYSWIFT_CACHE_DIR  Where build and run keep executables for reuse
                         (default: $XDG_CACHE_HOME/tinyswift or
                         ~/.cache/tinyswift); TINYSWIFT_NO_CACHE turns the
                         cache off. What no build used for a week is
                         removed, and the oldest files past 2 GB
    TINYSWIFT_REGISTRY   The package registry (an https URL or a directory)
                         for packages without one under [registries]
";

struct Opts {
    cmd: String,
    /// `test`: run the module's tests (`cmd` is then `run`).
    test: bool,
    inputs: Vec<PathBuf>,
    /// The package's dependencies, which `import` may name (their sources
    /// come first in `inputs`).
    modules: tinyswift::modules::Modules,
    /// The Swift module name.
    module: String,
    /// The default output path, before any extension.
    out_stem: PathBuf,
    output: Option<PathBuf>,
    json: bool,
    /// `run-ir --sandbox=N`: no files, arguments or input, and at most `N`
    /// basic blocks (for the self-hosted tool server).
    sandbox: Option<u64>,
    opt: String,
    no_alloc: bool,
    strict_memory_safety: bool,
    component: bool,
    backend: String,
    target: Option<String>,
    /// `-D NAME`: names that are true in `#if` conditions.
    defines: Vec<String>,
    static_link: bool,
    /// `build --emit-library`: a static C library and header.
    library: bool,
    /// `emit-ir --linked`: with the runtime library, for the C back end of
    /// the self-hosted compiler.
    linked: bool,
    /// C sources, objects and libraries (`x.c`, `x.o`, `x.a`, `-lname`,
    /// `-Ldir`), passed to the C compiler when linking.
    link: Vec<String>,
    run_args: Vec<String>,
}

fn parse_args() -> Result<Opts, String> {
    let mut args = std::env::args().skip(1);
    let cmd = args.next().ok_or_else(|| USAGE.to_string())?;
    if matches!(cmd.as_str(), "-h" | "--help" | "help") {
        return Err(USAGE.to_string());
    }
    if matches!(cmd.as_str(), "-V" | "--version" | "version") {
        return Err(format!("tinyswift {}", env!("CARGO_PKG_VERSION")));
    }
    if cmd == "new" {
        let name = args.next().ok_or("error: 'new' needs a package name")?;
        let dir = PathBuf::from(&name);
        let pkg = dir.file_name().map(|n| n.to_string_lossy().to_string()).unwrap_or_default();
        return match tinyswift::package::create(&dir, &pkg) {
            Ok(()) => Err(format!("Created package '{pkg}' in {}", dir.display())),
            Err(e) => Err(format!("error: {e}")),
        };
    }
    let test = cmd == "test";
    let cmd = if test { "run".to_string() } else { cmd };
    if !matches!(
        cmd.as_str(),
        "run" | "build" | "check" | "emit-c" | "emit-ir" | "run-ir" | "emit-wasm" | "emit-obj" | "emit-llvm"
    ) {
        return Err(format!("error: unknown command '{cmd}'\n\n{USAGE}"));
    }
    let mut inputs = Vec::new();
    let mut output = None;
    let mut json = false;
    let mut sandbox = None;
    let mut opt = "-O2".to_string();
    let mut no_alloc = false;
    let mut strict_memory_safety = false;
    let mut component = false;
    let mut backend = "c".to_string();
    let mut target = None;
    let mut defines = Vec::new();
    let mut static_link = false;
    let mut library = false;
    let mut linked = false;
    let mut run_args = Vec::new();
    let mut link = Vec::new();
    while let Some(a) = args.next() {
        match a.as_str() {
            s if (s.starts_with("-l") || s.starts_with("-L")) && s.len() > 2 => link.push(a),
            s if [".c", ".o", ".a", ".so", ".dylib"].iter().any(|e| s.ends_with(e)) => link.push(a),
            "-o" => output = Some(PathBuf::from(args.next().ok_or("error: '-o' needs a path")?)),
            "-D" => defines.push(args.next().ok_or("error: '-D' needs a name")?),
            s if s.starts_with("-D") => defines.push(s[2..].to_string()),
            "--diagnostics=json" => json = true,
            "--diagnostics=text" => json = false,
            s if s.starts_with("--sandbox=") => {
                let steps = s["--sandbox=".len()..].parse();
                sandbox = Some(steps.map_err(|_| "error: '--sandbox' needs a number of steps")?);
            }
            "-O0" | "-O1" | "-O2" | "-O3" | "-Os" => opt = a,
            "--no-alloc" => no_alloc = true,
            "--strict-memory-safety" => strict_memory_safety = true,
            "--component" => component = true,
            "--static" => static_link = true,
            "--emit-library" => library = true,
            "--linked" => linked = true,
            s if s.starts_with("--target=") => target = Some(s["--target=".len()..].to_string()),
            s if s.starts_with("--backend=") => {
                backend = s["--backend=".len()..].to_string();
                if !matches!(backend.as_str(), "c" | "cranelift" | "llvm") {
                    return Err(format!("error: unknown backend '{backend}' (expected 'c', 'cranelift' or 'llvm')"));
                }
            }
            "--" => {
                run_args.extend(args.by_ref());
            }
            s if s.starts_with('-') => return Err(format!("error: unknown option '{s}'")),
            _ => inputs.push(PathBuf::from(a)),
        }
    }
    let (inputs, module, out_stem, modules, libs) = match inputs.as_slice() {
        [] => package_inputs(Path::new("."), test)?,
        [d] if d.is_dir() => package_inputs(d, test)?,
        // `emit-wasm` and `emit-obj` write next to the file; `build` writes
        // the executable to the current directory.
        [f] => (inputs.clone(), tinyswift::module_name(f), f.with_extension(""), Default::default(), Vec::new()),
        // Like swiftc, a module of several files is named `main`.
        _ => (inputs.clone(), "main".to_string(), PathBuf::from("main"), Default::default(), Vec::new()),
    };
    link.extend(libs);
    let tinyir = inputs.iter().any(|i| i.extension().is_some_and(|e| e == "tir"));
    if linked && (cmd != "emit-ir" || !tinyir) {
        return Err("error: '--linked' works with 'emit-ir' and tinyIR".into());
    }
    if library && !linked && (cmd != "build" || (backend != "c" && !tinyir)) {
        return Err("error: '--emit-library' works with 'build' and the C backend".into());
    }
    if sandbox.is_some() && cmd != "run-ir" {
        return Err("error: '--sandbox' works with 'run-ir'".into());
    }
    if cmd == "run" && target.is_some() {
        return Err("error: 'run' cannot run a cross-compiled program; use 'build'".into());
    }
    Ok(Opts {
        cmd,
        test,
        inputs,
        modules,
        module,
        out_stem,
        output,
        json,
        sandbox,
        opt,
        no_alloc,
        strict_memory_safety,
        component,
        backend,
        target,
        defines,
        static_link,
        library,
        linked,
        link,
        run_args,
    })
}

/// The sources (the dependencies' first), module name, output path and
/// dependency modules of the package in `dir`.
/// The last part is the `-l` options for the C libraries they link with.
type PackageInputs = (Vec<PathBuf>, String, PathBuf, tinyswift::modules::Modules, Vec<String>);

fn package_inputs(dir: &Path, with_tests: bool) -> Result<PackageInputs, String> {
    if !dir.join(tinyswift::package::MANIFEST).exists() {
        return Err(format!(
            "error: no input files, and no {} in '{}'\n\n{USAGE}",
            tinyswift::package::MANIFEST,
            dir.display()
        ));
    }
    let pkg = tinyswift::package::Package::load(dir).map_err(|e| format!("error: {e}"))?;
    let build = pkg.build_dir();
    std::fs::create_dir_all(&build).map_err(|e| format!("error: cannot create '{}': {e}", build.display()))?;
    let deps = pkg.resolve(false).map_err(|e| format!("error: {e}"))?;
    let module = pkg.module();
    let tests = if with_tests { pkg.tests.as_slice() } else { &[] };
    let tidy = |p: &PathBuf| p.strip_prefix("./").unwrap_or(p).to_path_buf();
    let sources =
        deps.iter().flat_map(|d| d.package.sources.iter()).chain(&pkg.sources).chain(tests).map(tidy).collect();
    let modules = pkg.modules(&deps, |p| tidy(&p.to_path_buf()).display().to_string());
    let mut libs: Vec<String> = Vec::new();
    for l in deps.iter().flat_map(|d| &d.package.manifest.link).chain(&pkg.manifest.link) {
        let flag = format!("-l{l}");
        if !libs.contains(&flag) {
            libs.push(flag);
        }
    }
    Ok((sources, module, build.join(&pkg.manifest.name), modules, libs))
}

/// `tinyswift update`: resolves the dependencies again, ignoring the lock
/// file, and records the new versions.
fn update() -> ExitCode {
    let pkg = match tinyswift::package::Package::load(Path::new(".")) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("error: {e}");
            return ExitCode::from(2);
        }
    };
    match pkg.resolve(true) {
        Ok(deps) => {
            for d in deps {
                let rev = match (&d.rev, &d.entry) {
                    (Some(r), _) => format!(" @ {}", &r[..r.len().min(12)]),
                    (_, Some(e)) => format!(" @ {}", e.version),
                    _ => String::new(),
                };
                println!("{} {}{rev}", d.name, d.source);
            }
            ExitCode::SUCCESS
        }
        Err(e) => {
            eprintln!("error: {e}");
            ExitCode::FAILURE
        }
    }
}

/// `tinyswift add`, `publish` and `yank`.
fn registry_command(cmd: &str, args: &[String]) -> ExitCode {
    let result = registry_args(cmd, args).and_then(|a| match cmd {
        "add" => add(&a),
        "publish" => publish(&a),
        _ => yank(&a),
    });
    match result {
        Ok(msg) => {
            println!("{msg}");
            ExitCode::SUCCESS
        }
        Err(e) => {
            eprintln!("error: {e}");
            ExitCode::FAILURE
        }
    }
}

#[derive(Default)]
struct RegistryArgs {
    registry: Option<String>,
    /// `publish --dry-run` or `yank --undo`.
    flag: bool,
    names: Vec<String>,
}

fn registry_args(cmd: &str, args: &[String]) -> Result<RegistryArgs, String> {
    let (flag, names, usage) = match cmd {
        "add" => ("", 1, "add <name>[@<version>] [--registry <name>]"),
        "publish" => ("--dry-run", 0, "publish [--registry <registry>] [--dry-run]"),
        _ => ("--undo", 2, "yank [--undo] <name> <version> [--registry <registry>]"),
    };
    let usage = || format!("usage: tinyswift {usage}");
    let mut out = RegistryArgs::default();
    let mut it = args.iter();
    while let Some(a) = it.next() {
        match a.as_str() {
            "--registry" => out.registry = Some(it.next().ok_or_else(usage)?.clone()),
            f if f == flag => out.flag = true,
            f if f.starts_with('-') => return Err(usage()),
            _ => out.names.push(a.clone()),
        }
    }
    if out.names.len() == names { Ok(out) } else { Err(usage()) }
}

/// The registry `--registry` names: one of the package's `[registries]`, a
/// directory or a URL; without it, the default one.
fn chosen_registry(pkg: Option<&Package>, name: Option<&str>) -> Result<Registry, String> {
    match (pkg, name) {
        (Some(p), Some(n)) if p.manifest.registries.iter().any(|(r, _)| r == n) => p.registry(name, None),
        (_, Some(n)) => Registry::parse(n, Path::new(".")),
        (Some(p), None) => p.registry(None, None),
        (None, None) => tinyswift::package::default_registry(),
    }
}

fn add(args: &RegistryArgs) -> Result<String, String> {
    let (name, req) = match args.names[0].split_once('@') {
        Some((n, r)) => (n, Some(r)),
        None => (args.names[0].as_str(), None),
    };
    let line = Package::load(Path::new("."))?.add(name, req, args.registry.as_deref())?;
    Ok(format!("Added {line}"))
}

/// Checks the package as its users will get it, from the archive and with
/// its dependencies from the registry, and adds it to the registry.
fn publish(args: &RegistryArgs) -> Result<String, String> {
    let pkg = Package::load(Path::new("."))?;
    let registry = chosen_registry(Some(&pkg), args.registry.as_deref())?;
    let release = Release::new(&pkg, &registry)?;
    release.check_new(&registry)?;
    let dir = std::env::temp_dir().join(format!("tinyswift-publish-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let _guard = TempDir(dir.clone());
    tinyswift::tar::write(&release.files, &dir)?;
    let exe = std::env::current_exe().map_err(|e| format!("cannot find this compiler: {e}"))?;
    let checked = Command::new(exe)
        .arg("check")
        .arg(&dir)
        .env(tinyswift::registry::REGISTRY_ENV, registry.to_string())
        .status()
        .map_err(|e| format!("cannot check the package: {e}"))?;
    if !checked.success() {
        return Err("the package was not published, because it does not compile from its published files".into());
    }
    let what = format!("{} {}", release.name, release.version());
    if args.flag {
        let files: Vec<String> =
            release.files.iter().map(|(f, data)| format!("    {f} ({} bytes)", data.len())).collect();
        return Ok(format!("{what} can be published to {registry}, with the files\n{}", files.join("\n")));
    }
    release.publish(&registry)?;
    Ok(format!("Published {what} to {registry}\nsha256 {}", release.checksum()))
}

fn yank(args: &RegistryArgs) -> Result<String, String> {
    let pkg = Package::load(Path::new(".")).ok();
    let registry = chosen_registry(pkg.as_ref(), args.registry.as_deref())?;
    let (name, version) = (&args.names[0], &args.names[1]);
    if !tinyswift::registry::is_package_name(name) {
        return Err(format!("invalid package name '{name}'"));
    }
    let v = tinyswift::semver::Version::parse(version).ok_or_else(|| format!("invalid version '{version}'"))?;
    tinyswift::registry::yank(&registry, name, &v, !args.flag)?;
    Ok(format!("{} {name} {v} in {registry}", if args.flag { "Restored" } else { "Yanked" }))
}

/// `tinyswift fmt [--check] [paths...]`.
fn fmt(args: &[String]) -> ExitCode {
    let check = args.iter().any(|a| a == "--check");
    let mut paths: Vec<PathBuf> = args.iter().filter(|a| *a != "--check").map(PathBuf::from).collect();
    if let Some(bad) = paths.iter().find(|p| p.to_string_lossy().starts_with('-') && p.as_os_str() != "-") {
        eprintln!("error: unknown option '{}'", bad.display());
        return ExitCode::from(2);
    }
    if paths.is_empty() {
        if !Path::new(tinyswift::package::MANIFEST).exists() {
            eprintln!("error: no input files, and no {} here", tinyswift::package::MANIFEST);
            return ExitCode::from(2);
        }
        paths = ["Sources", "Tests"].iter().map(PathBuf::from).filter(|p| p.is_dir()).collect();
    }
    let mut files = Vec::new();
    for p in paths {
        if p.is_dir() {
            if let Err(e) = tinyswift::package::collect_swift(&p, &mut files) {
                eprintln!("error: cannot read '{}': {e}", p.display());
                return ExitCode::from(2);
            }
        } else {
            files.push(p);
        }
    }
    files.sort();
    let mut code = ExitCode::SUCCESS;
    for path in files {
        let stdin = path.as_os_str() == "-";
        let name = if stdin { "<stdin>".to_string() } else { path.display().to_string() };
        let text = if stdin { std::io::read_to_string(std::io::stdin()) } else { std::fs::read_to_string(&path) };
        let text = match text {
            Ok(t) => t,
            Err(e) => {
                eprintln!("error: cannot read '{name}': {e}");
                return ExitCode::from(2);
            }
        };
        let formatted = match tinyswift::fmt::format(&text) {
            Ok(f) => f,
            Err(d) => {
                eprintln!("{}", SourceFile::new(&name, text.as_str()).render(&d));
                code = ExitCode::FAILURE;
                continue;
            }
        };
        if stdin {
            print!("{formatted}");
        } else if formatted != text {
            if check {
                println!("{name}");
                code = ExitCode::FAILURE;
            } else if let Err(e) = std::fs::write(&path, formatted) {
                eprintln!("error: cannot write '{name}': {e}");
                return ExitCode::from(2);
            }
        }
    }
    code
}

/// `tinyswift import-c header.h [-o out.swift]`.
fn import_c(args: &[String]) -> ExitCode {
    let usage = || {
        eprintln!("usage: tinyswift import-c <header.h> [-o <out.swift>] [-I<dir>] [-D<name>[=<value>]] [--no-cpp]");
        ExitCode::from(2)
    };
    let (mut header, mut out, mut cpp_flags, mut no_cpp) = (None, None, Vec::new(), false);
    let mut it = args.iter();
    while let Some(a) = it.next() {
        match a.as_str() {
            "-o" => match it.next() {
                Some(p) => out = Some(p),
                None => return usage(),
            },
            "--no-cpp" => no_cpp = true,
            f if f.starts_with("-I") || f.starts_with("-D") => cpp_flags.push(f.to_string()),
            f if f.starts_with('-') => return usage(),
            h if header.is_none() => header = Some(h.to_string()),
            _ => return usage(),
        }
    }
    let Some(header) = header else { return usage() };
    let src = match std::fs::read_to_string(&header) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("error: cannot read '{header}': {e}");
            return ExitCode::from(2);
        }
    };
    let name = Path::new(&header).file_name().map_or(header.clone(), |n| n.to_string_lossy().into_owned());
    // Preprocess when a C compiler is available; read the header as
    // written otherwise.
    let compiler = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let cpp = if no_cpp {
        None
    } else {
        Command::new(&compiler)
            .args(["-E", "-dD", "-x", "c"])
            .args(&cpp_flags)
            .arg(&header)
            .output()
            .ok()
            .filter(|o| o.status.success())
            .map(|o| String::from_utf8_lossy(&o.stdout).into_owned())
    };
    let swift = match cpp {
        Some(cpp) => tinyswift::cheader::import_preprocessed(&cpp, &header, &name),
        None => tinyswift::cheader::import(&src, &name),
    };
    let swift = tinyswift::cheader::without_clashes(swift);
    let swift = tinyswift::fmt::format(&swift).unwrap_or(swift);
    match out {
        Some(p) => {
            if let Err(e) = std::fs::write(p, swift) {
                eprintln!("error: cannot write '{p}': {e}");
                return ExitCode::FAILURE;
            }
        }
        None => print!("{swift}"),
    }
    ExitCode::SUCCESS
}

fn report(opts: &Opts, file: &SourceFile, d: &tinyswift::diag::Diagnostic) {
    if opts.json {
        println!("{}", file.render_json(d));
    } else {
        eprintln!("{}", file.render(d));
    }
}

/// What the program's `#if` conditions see.
fn conditions(opts: &Opts) -> tinyswift::conditional::Conditions {
    use tinyswift::conditional::Conditions;
    let mut c = match &opts.target {
        _ if opts.cmd == "emit-wasm" => Conditions::wasi(),
        Some(t) => Conditions::for_target(t),
        None => Conditions::default(),
    };
    c.defines = opts.defines.clone();
    c
}

/// How much stack compiling may take: every pass follows the nesting of
/// expressions, and a sum of a thousand terms is a thousand levels deep.
const STACK: usize = 1 << 30;

fn main() -> ExitCode {
    std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(compiler)
        .expect("the compiler's thread")
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

fn compiler() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.first().is_some_and(|a| a == "fmt") {
        return fmt(&args[1..]);
    }
    if args.len() == 1 && args[0] == "update" {
        return update();
    }
    if let Some(cmd) = args.first().filter(|a| matches!(a.as_str(), "add" | "publish" | "yank")) {
        return registry_command(cmd, &args[1..]);
    }
    if args.first().is_some_and(|a| a == "import-c") {
        return import_c(&args[1..]);
    }
    if args.len() == 1 && args[0] == "mcp" {
        return match tinyswift::mcp::serve(std::io::stdin().lock(), std::io::stdout().lock()) {
            Ok(()) => ExitCode::SUCCESS,
            Err(e) => {
                eprintln!("error: {e}");
                ExitCode::FAILURE
            }
        };
    }
    if args.len() == 1 && args[0] == "library-source" {
        // For the self-hosted checker (see selfhost/README.md).
        print!("{}", tinyswift::sema::library_source());
        return ExitCode::SUCCESS;
    }
    if args.len() == 1 && args[0] == "lsp" {
        return match tinyswift::lsp::serve(std::io::stdin().lock(), std::io::stdout().lock()) {
            Ok(()) => ExitCode::SUCCESS,
            Err(e) => {
                eprintln!("error: {e}");
                ExitCode::FAILURE
            }
        };
    }
    let opts = match parse_args() {
        Ok(o) => o,
        Err(msg) => {
            // The help or the version, asked for.
            if msg.starts_with("tinyswift") {
                println!("{msg}");
                return ExitCode::SUCCESS;
            }
            eprintln!("{msg}");
            return if msg.starts_with("error") { ExitCode::from(2) } else { ExitCode::SUCCESS };
        }
    };
    if let [input] = opts.inputs.as_slice()
        && input.extension().is_some_and(|e| e == "tir")
    {
        return tinyir_file(&opts, input);
    }
    let mut files = Vec::new();
    for input in &opts.inputs {
        match std::fs::read_to_string(input) {
            Ok(t) => files.push((input.display().to_string(), t)),
            Err(e) => {
                eprintln!("error: cannot read '{}': {e}", input.display());
                return ExitCode::from(2);
            }
        }
    }
    // An executable built from exactly these inputs and options before is
    // reused (`build` copies it, `run` runs it).
    if let Some(entry) = cache_entry(&opts, &files) {
        if entry.exists() {
            tinyswift::build_cache::used(&entry);
            if opts.cmd == "build" {
                let (exe, _tmp) = exe_path(&opts);
                if std::fs::copy(&entry, &exe).is_ok() {
                    return finish(&opts, &exe);
                }
            } else {
                return finish(&opts, &entry);
            }
        }
        let _ = CACHE_ENTRY.set(entry);
    }
    let file = if opts.test {
        match tinyswift::test_module(files, &opts.modules, &conditions(&opts)) {
            Ok((f, _)) => f,
            Err(msg) => {
                eprintln!("{msg}");
                return ExitCode::FAILURE;
            }
        }
    } else {
        let mut file = SourceFile::concat(files);
        file.set_modules(&opts.modules);
        file.conditions = conditions(&opts);
        file
    };

    let uses_ir = matches!(opts.cmd.as_str(), "emit-ir" | "run-ir" | "emit-wasm" | "emit-obj" | "emit-llvm")
        || (opts.backend != "c" && matches!(opts.cmd.as_str(), "build" | "run"));
    if uses_ir && opts.cmd != "emit-ir" {
        tinyswift::ir::rt::prepare();
    }
    let mut checked = match timed("front end", || tinyswift::check_module(&file))
        .and_then(|c| if opts.no_alloc { tinyswift::noalloc::check(&c).map(|_| c) } else { Ok(c) })
        .and_then(|c| if opts.strict_memory_safety { tinyswift::unsafety::check(&c).map(|_| c) } else { Ok(c) })
    {
        Ok(c) => c,
        Err(d) => {
            report(&opts, &file, &d);
            return ExitCode::FAILURE;
        }
    };
    if opts.cmd == "check" {
        return ExitCode::SUCCESS;
    }
    if std::env::var_os("TINYSWIFT_PARALLEL").is_some() {
        checked.parallel = true;
    }
    if matches!(opts.cmd.as_str(), "run-ir" | "emit-wasm") {
        checked = checked.one_thread();
    }
    if let Err(d) = tinyswift::wasm::check_imports(&checked, opts.cmd == "emit-wasm", opts.component) {
        report(&opts, &file, &d);
        return ExitCode::FAILURE;
    }
    if uses_ir {
        return ir_command(&opts, &file, &checked);
    }
    let mut c_src = tinyswift::codegen_c::generate(&checked, &opts.module);
    if opts.no_alloc {
        c_src.insert_str(0, "#define TS_NO_ALLOC 1\n");
    }
    if opts.cmd == "emit-c" {
        match &opts.output {
            Some(p) => {
                if let Err(e) = std::fs::write(p, c_src) {
                    eprintln!("error: cannot write '{}': {e}", p.display());
                    return ExitCode::FAILURE;
                }
            }
            None => print!("{c_src}"),
        }
        return ExitCode::SUCCESS;
    }

    if opts.library {
        return library(&opts, &file, &checked, &c_src);
    }
    let (exe, _tmp) = exe_path(&opts);
    if let Err(e) = cc(&c_src, &exe, &opts) {
        eprintln!("{e}");
        return ExitCode::FAILURE;
    }
    finish(&opts, &exe)
}

/// `build --emit-library`: `lib<name>.a` with the module's `@_cdecl`
/// functions, and `<name>.h` declaring them.
fn library(opts: &Opts, file: &SourceFile, checked: &tinyswift::sema::Checked, c_src: &str) -> ExitCode {
    use tinyswift::ast::Item;
    let top = checked.program.items.iter().find_map(|i| match i {
        Item::Stmt(s) if !tinyswift::sema::stdlib::is_library(s.span) && s.span != Default::default() => Some(s.span),
        _ => None,
    });
    if let Some(span) = top {
        let d = tinyswift::diag::Diagnostic::error(
            span,
            "a library cannot have top-level code, which only runs in a program",
        )
        .with_note("move it into a function, or into a static property, which is initialized on first use");
        report(opts, file, &d);
        return ExitCode::FAILURE;
    }
    if checked.c_exports.is_empty() {
        eprintln!("warning: the library exports no functions (mark them '@_cdecl(\"name\")')");
    }
    let (exe, name) = library_path(opts);
    let source = format!("{}{c_src}", tinyswift::library::defines(&tinyswift::library::suffix(&name)));
    let result = archive(opts, &exe, &[("c", source.as_bytes())], &["-std=c11", "-DTS_NO_MAIN"]).and_then(|_| {
        let header = exe.with_file_name(format!("{name}.h"));
        std::fs::write(&header, tinyswift::codegen_c::c_header(checked, &name))
            .map_err(|e| format!("error: cannot write '{}': {e}", header.display()))
    });
    finish_library(result)
}

/// The path that `build --emit-library` adds `lib`, `.a` and `.h` to, and
/// the library's name.
fn library_path(opts: &Opts) -> (PathBuf, String) {
    let exe = opts.output.clone().unwrap_or_else(|| exe_path(opts).0);
    let name = exe.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_else(|| "main".into());
    (exe, name)
}

fn finish_library(result: Result<(), String>) -> ExitCode {
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("{e}");
            ExitCode::FAILURE
        }
    }
}

/// Writes `lib<name>.a` for the path `exe` of a library: `parts` are its C
/// ("c") or LLVM IR ("ll") source, compiled with `flags`, or objects ("o").
/// The C sources and objects on the command line go into it too.
fn archive(opts: &Opts, exe: &Path, parts: &[(&str, &[u8])], flags: &[&str]) -> Result<(), String> {
    let name = exe.file_name().map(|n| n.to_string_lossy().into_owned()).unwrap_or_default();
    let lib = exe.with_file_name(format!("lib{name}.a"));
    let dir = exe.with_file_name(format!(".{name}.lib{}", std::process::id()));
    std::fs::create_dir_all(&dir).map_err(|e| format!("error: cannot create '{}': {e}", dir.display()))?;
    let _dir = TempDir(dir.clone());
    let mut objects = Vec::new();
    let compile = |source: &Path, object: &Path, flags: &[&str], own: bool| -> Result<(), String> {
        let (compiler, mut cmd) =
            if source.extension().is_some_and(|e| e == "ll") { clang(opts) } else { c_compiler(opts) };
        let out = cmd
            .arg(opts.opt.as_str())
            .args(flags)
            .args(["-c", "-o"])
            .arg(object)
            .arg(source)
            .output()
            .map_err(|e| format!("error: cannot run C compiler '{compiler}': {e} (set CC to choose one)"))?;
        if out.status.success() {
            return Ok(());
        }
        let what = if own {
            "internal error: the C compiler rejected generated code; please report this".to_string()
        } else {
            format!("error: cannot compile '{}'", source.display())
        };
        Err(format!("{what}\n{}", String::from_utf8_lossy(&out.stderr)))
    };
    for (i, (kind, bytes)) in parts.iter().enumerate() {
        let path = dir.join(format!("{name}{i}.{kind}"));
        std::fs::write(&path, bytes).map_err(|e| format!("error: cannot write '{}': {e}", path.display()))?;
        let object = path.with_extension("o");
        if *kind != "o" {
            let flags: Vec<&str> = flags.iter().copied().chain(["-w"]).collect();
            compile(&path, &object, &flags, true)?;
        }
        objects.push(object);
    }
    for (i, l) in opts.link.iter().enumerate() {
        if l.ends_with(".c") {
            let object = dir.join(format!("{name}.c{i}.o"));
            compile(Path::new(l), &object, &[], false)?;
            objects.push(object);
        } else if l.ends_with(".o") {
            objects.push(PathBuf::from(l));
        }
    }
    let ar = std::env::var("AR").unwrap_or_else(|_| "ar".into());
    let _ = std::fs::remove_file(&lib);
    let out = Command::new(&ar)
        .arg("rcs")
        .arg(&lib)
        .args(&objects)
        .output()
        .map_err(|e| format!("error: cannot run '{ar}': {e} (set AR to choose an archiver)"))?;
    if !out.status.success() {
        return Err(format!("error: '{ar}' failed\n{}", String::from_utf8_lossy(&out.stderr)));
    }
    Ok(())
}

/// The library of a module in tinyIR: `object` is its code ("o" or "ll").
/// Whoever wrote the tinyIR writes the header.
fn ir_library(opts: &Opts, m: &tinyswift::ir::Module, object: (&str, &[u8])) -> ExitCode {
    let runtime = if object.0 == "ll" { tinyswift::llvm::RUNTIME_C } else { "" };
    let source = native_source(m, runtime);
    finish_library(archive(opts, &library_path(opts).0, &[object, ("c", source.as_bytes())], &[]))
}

/// The C source that a module's code is linked with, after `runtime`.
fn native_source(m: &tinyswift::ir::Module, runtime: &str) -> String {
    let library = if m.library.is_empty() { "" } else { "#define TS_LIBRARY 1\n" };
    let parallel = if m.parallel { "#define TS_PARALLEL 1\n" } else { "" };
    let names = if m.library.is_empty() { String::new() } else { tinyswift::library::defines(&m.library) };
    format!("{library}{parallel}{names}{runtime}\n{}", m.c_source)
}

/// Where `build` and `run` put the executable (`run` in a temporary
/// directory, removed when the guard is dropped).
fn exe_path(opts: &Opts) -> (PathBuf, Option<TempDir>) {
    match (&opts.cmd[..], &opts.output) {
        ("build", Some(p)) => (p.clone(), None),
        ("build", None) if opts.inputs.len() == 1 && opts.out_stem == opts.inputs[0].with_extension("") => {
            (PathBuf::from(opts.out_stem.file_name().unwrap_or_default()), None)
        }
        ("build", None) => (opts.out_stem.clone(), None),
        _ => {
            let dir = std::env::temp_dir().join(format!("tinyswift-{}", std::process::id()));
            let _ = std::fs::create_dir_all(&dir);
            (dir.join("main"), Some(TempDir(dir)))
        }
    }
}

/// Where this build's executable goes in the build cache, once built.
static CACHE_ENTRY: std::sync::OnceLock<PathBuf> = std::sync::OnceLock::new();

/// The build cache: `$TINYSWIFT_CACHE_DIR`, else `$XDG_CACHE_HOME/tinyswift`
/// or `~/.cache/tinyswift`; none with `TINYSWIFT_NO_CACHE` set.
fn cache_dir() -> Option<PathBuf> {
    if std::env::var_os("TINYSWIFT_NO_CACHE").is_some() {
        return None;
    }
    if let Some(d) = std::env::var_os("TINYSWIFT_CACHE_DIR") {
        return Some(PathBuf::from(d));
    }
    if let Some(d) = std::env::var_os("XDG_CACHE_HOME") {
        return Some(PathBuf::from(d).join("tinyswift"));
    }
    std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache").join("tinyswift"))
}

/// The cache path of the executable for `build`/`run` of `files` with
/// `opts`: named by a hash of everything that goes into it (this compiler
/// binary, the sources, the options, the C inputs and `CC`).
fn cache_entry(opts: &Opts, files: &[(String, String)]) -> Option<PathBuf> {
    use std::hash::{Hash, Hasher};
    if !matches!(opts.cmd.as_str(), "build" | "run") || opts.library {
        return None;
    }
    let dir = cache_dir()?;
    // Two independently seeded hashes make a 128-bit key.
    let mut hashers =
        [std::collections::hash_map::DefaultHasher::new(), std::collections::hash_map::DefaultHasher::new()];
    "tinyswift-build-cache".hash(&mut hashers[1]);
    let compiler = compiler_identity()?;
    for h in &mut hashers {
        compiler.hash(h);
        files.hash(h);
        (opts.test, &opts.modules, &opts.module, &opts.opt, opts.no_alloc, opts.strict_memory_safety).hash(h);
        (&opts.backend, &opts.target, opts.static_link, &opts.link, &opts.defines).hash(h);
        std::env::var("CC").ok().hash(h);
        std::env::var_os("TINYSWIFT_PARALLEL").hash(h);
        for l in &opts.link {
            // The contents of C sources, objects and libraries.
            std::fs::read(l).ok().hash(h);
        }
    }
    std::fs::create_dir_all(&dir).ok()?;
    Some(dir.join(format!("{:016x}{:016x}", hashers[0].finish(), hashers[1].finish())))
}

/// What tells this compiler from others: its version, and its executable's
/// path, size and time.
fn compiler_identity() -> Option<Vec<u8>> {
    let exe = std::env::current_exe().ok()?;
    let meta = std::fs::metadata(&exe).ok()?;
    Some(format!("{} {exe:?} {} {:?}", env!("CARGO_PKG_VERSION"), meta.len(), meta.modified().ok()).into_bytes())
}

/// The cache file of a build's functions: one per output (and target and
/// optimization level), so rebuilding a program after an edit does again
/// only what changed. `kind` (the extension) is "ir" for optimized tinyIR,
/// and empty for Cranelift's machine code.
fn function_cache(opts: &Opts, kind: &str) -> Option<PathBuf> {
    use std::hash::{Hash, Hasher};
    if !matches!(opts.cmd.as_str(), "build" | "run" | "emit-obj") {
        return None;
    }
    let dir = cache_dir()?.join("functions");
    std::fs::create_dir_all(&dir).ok()?;
    let mut h = std::collections::hash_map::DefaultHasher::new();
    let out = opts.output.clone().unwrap_or_else(|| opts.out_stem.clone());
    (std::path::absolute(out).ok(), &opts.target, &opts.opt, opts.cmd == "emit-obj").hash(&mut h);
    Some(dir.join(format!("{:016x}", h.finish())).with_extension(kind))
}

/// Runs the executable `build` or `run` produced (for `run`).
fn finish(opts: &Opts, exe: &Path) -> ExitCode {
    if let Some(entry) = CACHE_ENTRY.get()
        && !entry.exists()
    {
        // Into the cache under a temporary name, then renamed: a reader
        // never sees half a file.
        let tmp = entry.with_extension(format!("tmp{}", std::process::id()));
        if std::fs::copy(exe, &tmp).is_ok() {
            let _ = std::fs::rename(&tmp, entry);
        }
        let _ = std::fs::remove_file(&tmp);
        if let Some(dir) = cache_dir() {
            tinyswift::build_cache::tidy(&dir);
        }
    }
    if opts.cmd == "build" {
        return ExitCode::SUCCESS;
    }
    if opts.test {
        return finish_tests(opts, exe);
    }
    match Command::new(exe).args(&opts.run_args).status() {
        Ok(s) => match s.code() {
            Some(c) => ExitCode::from(c as u8),
            None => ExitCode::from(134), // killed by a signal (e.g. a runtime trap)
        },
        Err(e) => {
            eprintln!("error: cannot run '{}': {e}", exe.display());
            ExitCode::FAILURE
        }
    }
}

/// Runs the test runner, passing its output through. The run fails if a
/// test failed (the runner's last line says so) or the runner crashed.
fn finish_tests(opts: &Opts, exe: &Path) -> ExitCode {
    use std::io::{BufRead, Write};
    let mut child = match Command::new(exe).args(&opts.run_args).stdout(std::process::Stdio::piped()).spawn() {
        Ok(c) => c,
        Err(e) => {
            eprintln!("error: cannot run '{}': {e}", exe.display());
            return ExitCode::FAILURE;
        }
    };
    let mut last = String::new();
    let mut stdout = std::io::stdout();
    for line in std::io::BufReader::new(child.stdout.take().unwrap()).lines().map_while(|l| l.ok()) {
        let _ = writeln!(stdout, "{line}");
        last = line;
    }
    let status = child.wait().map(|s| s.success()).unwrap_or(false);
    if !status {
        let _ = stdout.flush();
        eprintln!("✘ Test run crashed (a test trapped)");
        return ExitCode::FAILURE;
    }
    if last.starts_with("✔") { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}

/// `emit-ir` and `run-ir`. Programs outside the subset tinyIR covers so
/// far fail with exit code 3 (so tools can tell that from a compile error).
fn ir_command(opts: &Opts, file: &SourceFile, checked: &tinyswift::sema::Checked) -> ExitCode {
    use tinyswift::ir;
    // Debug builds favor reusing code over small dispatch code.
    let stable =
        opts.cmd == "emit-obj" || (opts.backend == "cranelift" && matches!(opts.cmd.as_str(), "build" | "run"));
    let mut m = match timed("lowering", || ir::lower::lower_with(checked, &opts.module, stable)) {
        Ok(m) => m,
        Err(d) => {
            eprintln!("{}", file.render(&d));
            return ExitCode::from(3);
        }
    };
    if let Err(e) = ir::verify(&m) {
        eprintln!("internal error: invalid tinyIR after lowering: {e}\n{m}");
        return ExitCode::FAILURE;
    }
    if opts.opt != "-O0" {
        timed("optimization", || match function_cache(opts, "ir").zip(compiler_identity()) {
            Some((path, compiler)) => {
                let r = ir::cache::optimize(&mut m, &path, &compiler);
                if std::env::var_os("TINYSWIFT_TIME_PASSES").is_some() {
                    eprintln!("reused optimized IR of {} of {} functions", r.reused, r.total);
                }
            }
            None => ir::opt::optimize_program(&mut m),
        });
        if let Err(e) = ir::verify(&m) {
            eprintln!("internal error: invalid tinyIR after optimization: {e}\n{m}");
            return ExitCode::FAILURE;
        }
    }
    run_backend(opts, file, m)
}

/// The commands that take tinyIR, on a file of it (`program.tir`, as
/// `emit-ir` prints it) in place of a program.
fn tinyir_file(opts: &Opts, input: &Path) -> ExitCode {
    use tinyswift::ir;
    if opts.backend == "c" && matches!(opts.cmd.as_str(), "build" | "run" | "check" | "emit-c") {
        eprintln!("error: the C backend doesn't take tinyIR (use --backend=cranelift or --backend=llvm)");
        return ExitCode::from(2);
    }
    let text = match std::fs::read_to_string(input) {
        Ok(t) => t,
        Err(e) => {
            eprintln!("error: cannot read '{}': {e}", input.display());
            return ExitCode::from(2);
        }
    };
    let mut m = match timed("reading tinyIR", || ir::text::parse(&text).and_then(|m| ir::verify(&m).map(|_| m))) {
        Ok(m) => m,
        Err(e) => {
            eprintln!("{}: error: {e}", input.display());
            return ExitCode::FAILURE;
        }
    };
    if opts.opt != "-O0" {
        timed("optimization", || ir::opt::optimize_program(&mut m));
        if let Err(e) = ir::verify(&m) {
            eprintln!("internal error: invalid tinyIR after optimization: {e}\n{m}");
            return ExitCode::FAILURE;
        }
    }
    if opts.library {
        m.library = tinyswift::library::suffix(&library_path(opts).1);
    }
    run_backend(opts, &SourceFile::concat(Vec::new()), m)
}

/// What the command asks for, from a program's (optimized) tinyIR.
fn run_backend(opts: &Opts, file: &SourceFile, mut m: tinyswift::ir::Module) -> ExitCode {
    use tinyswift::ir;
    if opts.linked {
        ir::rt::link(&mut m);
        print!("{}", ir::text::linked(&m, &native_source(&m, tinyswift::llvm::RUNTIME_C)));
        return ExitCode::SUCCESS;
    }
    if opts.cmd == "emit-ir" {
        print!("{m}");
        return ExitCode::SUCCESS;
    }
    if matches!(opts.cmd.as_str(), "run-ir" | "emit-wasm") {
        let host = match opts.cmd.as_str() {
            "run-ir" => ir::suspend::Host::Interpreter,
            _ if opts.component => ir::suspend::Host::Preview2,
            _ => ir::suspend::Host::Preview1,
        };
        ir::rt::link_portable(&mut m, host);
        debug_assert_eq!(ir::verify(&m), Ok(()));
    } else {
        ir::rt::link(&mut m);
    }
    if opts.cmd == "emit-llvm" || (opts.backend == "llvm" && matches!(opts.cmd.as_str(), "build" | "run")) {
        return llvm(opts, file, &m);
    }
    if matches!(opts.cmd.as_str(), "build" | "run" | "emit-obj") {
        return native(opts, file, &m);
    }
    if opts.cmd == "emit-wasm" {
        let compile = if opts.component { tinyswift::wasm::compile_component } else { tinyswift::wasm::compile };
        let bytes = match compile(&m) {
            Ok(b) => b,
            Err(what) => {
                eprintln!("{}: error: the WebAssembly backend does not support {what} yet", file.name);
                return ExitCode::from(3);
            }
        };
        let out = opts.output.clone().unwrap_or_else(|| opts.out_stem.with_extension("wasm"));
        if let Err(e) = std::fs::write(&out, bytes) {
            eprintln!("error: cannot write '{}': {e}", out.display());
            return ExitCode::FAILURE;
        }
        return ExitCode::SUCCESS;
    }
    if let Some(steps) = opts.sandbox {
        // Only the trap's message goes to standard error.
        std::panic::set_hook(Box::new(|_| {}));
        let (out, errors, result) = ir::interp::run_sandboxed(m, steps);
        eprint!("{errors}");
        return interpreted(&out, result);
    }
    // The program's path comes first, as in a compiled program's argv.
    let program = opts.inputs.first().map_or_else(|| "main".to_string(), |p| p.display().to_string());
    let run_args: Vec<String> = std::iter::once(program).chain(opts.run_args.iter().cloned()).collect();
    // Deeply recursive programs need more stack than the main thread has.
    let result = std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(move || {
            let mut out = String::new();
            let mut stdin = std::io::stdin().lock();
            let process = ir::interp::Process { args: run_args, stdin: Some(&mut stdin), files: true, errors: None };
            let r = ir::interp::run_with(&m, &mut out, u64::MAX, process);
            (out, r)
        })
        .expect("interpreter thread")
        .join()
        .expect("interpreter panicked");
    interpreted(&result.0, result.1)
}

/// Prints what a program printed in the interpreter and how it ended.
fn interpreted(out: &str, result: Result<u64, tinyswift::ir::interp::Trap>) -> ExitCode {
    print!("{out}");
    let report = |live: u64| {
        if std::env::var_os("TINYSWIFT_DEBUG_ARC").is_some() {
            eprintln!("tinyswift: {live} live objects at exit");
        }
    };
    match result {
        Ok(live) => {
            report(live);
            ExitCode::SUCCESS
        }
        Err(trap) if let Some((status, live)) = trap.exit_status() => {
            report(live);
            ExitCode::from(status as u8)
        }
        Err(tinyswift::ir::interp::Trap(msg)) => {
            use std::io::Write;
            let _ = std::io::stdout().flush();
            eprintln!("{msg}");
            ExitCode::from(134)
        }
    }
}

/// `emit-llvm`, and `build` and `run` with the LLVM backend: clang
/// optimizes the module and compiles it with the C runtime.
fn llvm(opts: &Opts, file: &SourceFile, m: &tinyswift::ir::Module) -> ExitCode {
    let ll = match tinyswift::llvm::compile(m) {
        Ok(s) => s,
        Err(what) => {
            eprintln!("{}: error: the LLVM backend does not support {what} yet", file.name);
            return ExitCode::from(3);
        }
    };
    if opts.cmd == "emit-llvm" {
        match &opts.output {
            Some(p) => {
                if let Err(e) = std::fs::write(p, ll) {
                    eprintln!("error: cannot write '{}': {e}", p.display());
                    return ExitCode::FAILURE;
                }
            }
            None => print!("{ll}"),
        }
        return ExitCode::SUCCESS;
    }
    if opts.library {
        return ir_library(opts, m, ("ll", ll.as_bytes()));
    }
    let (exe, _tmp) = exe_path(opts);
    let ll_path = exe.with_extension("ll");
    let rt_path = exe.with_extension("rt.c");
    let written = std::fs::write(&ll_path, ll)
        .and_then(|_| std::fs::write(&rt_path, native_source(m, tinyswift::llvm::RUNTIME_C)));
    if let Err(e) = written {
        eprintln!("error: cannot write '{}': {e}", ll_path.display());
        return ExitCode::FAILURE;
    }
    let (compiler, mut cmd) = clang(opts);
    let out = cmd
        .args(m.parallel.then_some("-pthread"))
        .args([opts.opt.as_str(), "-w", "-o"])
        .arg(&exe)
        .arg(&ll_path)
        .arg(&rt_path)
        .args(&opts.link)
        .arg("-lm")
        .output();
    let _ = std::fs::remove_file(&ll_path);
    let _ = std::fs::remove_file(&rt_path);
    match out {
        Err(e) => {
            eprintln!("error: cannot run '{compiler}': {e} (the LLVM backend needs clang; set CC to choose one)");
            return ExitCode::FAILURE;
        }
        // LLVM IR without typed pointers.
        Ok(o) if !o.status.success() && String::from_utf8_lossy(&o.stderr).contains("-opaque-pointers mode") => {
            eprintln!(
                "error: '{compiler}' is too old: the LLVM backend needs clang 15 or later (set CC to choose one)"
            );
            return ExitCode::FAILURE;
        }
        Ok(o) if !o.status.success() => {
            eprintln!(
                "internal error: clang rejected the generated LLVM IR; please report this\n{}",
                String::from_utf8_lossy(&o.stderr)
            );
            return ExitCode::FAILURE;
        }
        Ok(_) => {}
    }
    finish(opts, &exe)
}

/// The clang that the LLVM backend uses, `$CC` if it is one, with the target
/// and static-linking options.
fn clang(opts: &Opts) -> (String, Command) {
    let cc = std::env::var("CC").ok().filter(|c| c.contains("clang"));
    let compiler = cc.unwrap_or_else(|| "clang".into());
    let mut words = compiler.split_whitespace();
    let mut cmd = Command::new(words.next().unwrap_or("clang"));
    cmd.args(words);
    if let Some(t) = &opts.target {
        cmd.args(["-target", t]);
    }
    if opts.static_link {
        cmd.arg("-static");
    }
    (compiler, cmd)
}

/// Runs one phase of the compiler; with `TINYSWIFT_TIME_PASSES` set, also
/// prints how long it took to stderr.
fn timed<T>(phase: &str, f: impl FnOnce() -> T) -> T {
    if std::env::var_os("TINYSWIFT_TIME_PASSES").is_none() {
        return f();
    }
    let start = std::time::Instant::now();
    let r = f();
    eprintln!("{phase:>16}: {:8.1} ms", start.elapsed().as_secs_f64() * 1000.0);
    r
}

/// `build` and `run` with the Cranelift backend.
#[cfg(feature = "cranelift")]
fn native(opts: &Opts, file: &SourceFile, m: &tinyswift::ir::Module) -> ExitCode {
    use tinyswift::native::{OptLevel, compile_cached};
    let level = if opts.opt == "-O0" { OptLevel::None } else { OptLevel::Speed };
    let cache = function_cache(opts, "");
    let obj = match timed("code generation", || compile_cached(m, level, opts.target.as_deref(), cache.as_deref())) {
        Ok(o) => o,
        Err(what) => {
            eprintln!("{}: error: the Cranelift backend does not support {what} yet", file.name);
            return ExitCode::from(3);
        }
    };
    if opts.cmd == "emit-obj" {
        let out = opts.output.clone().unwrap_or_else(|| opts.out_stem.with_extension("o"));
        if let Err(e) = std::fs::write(&out, obj) {
            eprintln!("error: cannot write '{}': {e}", out.display());
            return ExitCode::FAILURE;
        }
        return ExitCode::SUCCESS;
    }
    if opts.library {
        return ir_library(opts, m, ("o", &obj));
    }
    let (exe, _tmp) = exe_path(opts);
    if let Err(e) = timed("linking", || link(&obj, &m.c_source, m.parallel, &exe, opts)) {
        eprintln!("{e}");
        return ExitCode::FAILURE;
    }
    finish(opts, &exe)
}

#[cfg(not(feature = "cranelift"))]
fn native(_: &Opts, _: &SourceFile, _: &tinyswift::ir::Module) -> ExitCode {
    eprintln!("error: this tinyswift was built without the Cranelift backend (feature 'cranelift')");
    ExitCode::from(2)
}

/// Links an object file into an executable with the C compiler driver.
#[cfg(feature = "cranelift")]
fn link(obj: &[u8], c_source: &str, parallel: bool, exe: &Path, opts: &Opts) -> Result<(), String> {
    let o_path = exe.with_extension("o");
    std::fs::write(&o_path, obj).map_err(|e| format!("error: cannot write '{}': {e}", o_path.display()))?;
    let (compiler, mut cmd) = c_compiler(opts);
    // The shims for C functions with struct parameters or results.
    let shim_path = exe.with_extension("shim.c");
    if !c_source.is_empty() {
        std::fs::write(&shim_path, c_source)
            .map_err(|e| format!("error: cannot write '{}': {e}", shim_path.display()))?;
        cmd.args([opts.opt.as_str(), "-w"]).arg(&shim_path);
    }
    let out = cmd
        .args(parallel.then_some("-pthread"))
        .arg("-o")
        .arg(exe)
        .arg(&o_path)
        .args(&opts.link)
        .arg("-lm")
        .output()
        .map_err(|e| format!("error: cannot run the linker '{compiler}': {e} (set CC to choose one)"))?;
    let _ = std::fs::remove_file(&o_path);
    let _ = std::fs::remove_file(&shim_path);
    if !out.status.success() {
        return Err(format!("error: linking failed\n{}", String::from_utf8_lossy(&out.stderr)));
    }
    Ok(())
}

struct TempDir(PathBuf);
impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// The C compiler driver (`$CC`, which may include arguments, such as
/// `zig cc`), with the target and static-linking options.
fn c_compiler(opts: &Opts) -> (String, Command) {
    let compiler = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let mut words = compiler.split_whitespace();
    let mut cmd = Command::new(words.next().unwrap_or("cc"));
    cmd.args(words);
    // clang and `zig cc` take the target as an option; a GCC is built for
    // one target, so CC names the cross compiler itself.
    if let Some(t) = &opts.target
        && !compiler.contains("gcc")
    {
        cmd.args(["-target", t]);
    }
    if opts.static_link {
        cmd.arg("-static");
    }
    (compiler, cmd)
}

fn cc(c_src: &str, exe: &Path, opts: &Opts) -> Result<(), String> {
    let c_path = exe.with_extension("c");
    std::fs::write(&c_path, c_src).map_err(|e| format!("error: cannot write '{}': {e}", c_path.display()))?;
    let (compiler, mut cmd) = c_compiler(opts);
    let out = cmd
        .args(c_src.starts_with("#define TS_PARALLEL 1").then_some("-pthread"))
        .args([opts.opt.as_str(), "-std=c11", "-w", "-o"])
        .arg(exe)
        .arg(&c_path)
        .args(&opts.link)
        .arg("-lm")
        .output()
        .map_err(|e| format!("error: cannot run C compiler '{compiler}': {e} (set CC to choose one)"))?;
    let _ = std::fs::remove_file(&c_path);
    if !out.status.success() {
        return Err(format!(
            "internal error: the C compiler rejected generated code; please report this\n{}",
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    Ok(())
}
