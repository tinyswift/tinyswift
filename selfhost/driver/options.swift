// The command line, as src/main.rs reads it.

// A mistake in how the tool is used, or a file that cannot be read.
struct UsageError: Error {
    let message: String
}

// What this program leaves to the Rust compiler, with the same arguments.
struct NotPorted: Error {
    let what: String
}

struct Options {
    var command = ""
    var inputs: [String] = []
    // The dependencies' modules, and which of them has each of their files.
    var dependencies: [String] = []
    var fileModules: [String: String] = [:]
    // The Swift module name, and the default output path.
    var module = "main"
    var stem = "main"
    var output: String? = nil
    var optimization = "-O2"
    var component = false
    var backend = "cranelift"
    var target: String? = nil
    var defines: [String] = []
    // Whether errors are printed as JSON.
    var json = false
    var staticLink = false
    // `build --emit-library`: a C library and its header.
    var library = false
    // The rules of safety.swift.
    var noAlloc = false
    var strict = false
    // C objects and libraries, for the linker.
    var link: [String] = []
    var runArguments: [String] = []
}

let compileCommands = [
    "run", "build", "test", "check", "emit-c", "emit-ir", "run-ir", "emit-wasm", "emit-obj", "emit-llvm",
]

// The options in `args`, which start with the command.
func parseOptions(_ args: [String]) throws -> Options {
    var o = Options()
    o.command = args[0]
    var i = 1
    func value(_ missing: String) throws -> String {
        i += 1
        if i >= args.count {
            throw UsageError(message: missing)
        }
        return args[i]
    }
    while i < args.count {
        let a = args[i]
        if (a.hasPrefix("-l") || a.hasPrefix("-L")) && a.count > 2 {
            o.link.append(a)
        } else if [".c", ".o", ".a", ".so", ".dylib"].contains(where: { a.hasSuffix($0) }) {
            o.link.append(a)
        } else if a == "-o" {
            o.output = try value("'-o' needs a path")
        } else if a == "-D" {
            o.defines.append(try value("'-D' needs a name"))
        } else if a.hasPrefix("-D") {
            o.defines.append(String(a.dropFirst(2)))
        } else if ["-O0", "-O1", "-O2", "-O3", "-Os"].contains(a) {
            o.optimization = a
        } else if a == "--component" {
            o.component = true
        } else if a == "--static" {
            o.staticLink = true
        } else if a.hasPrefix("--target=") {
            o.target = String(a.dropFirst(9))
        } else if a.hasPrefix("--backend=") {
            o.backend = String(a.dropFirst(10))
            if !["c", "cranelift", "llvm"].contains(o.backend) {
                throw UsageError(message: "unknown backend '\(o.backend)' (expected 'c', 'cranelift' or 'llvm')")
            }
        } else if a == "--diagnostics=json" || a == "--diagnostics=text" {
            o.json = a.hasSuffix("json")
        } else if a == "--emit-library" {
            o.library = true
        } else if a == "--no-alloc" {
            o.noAlloc = true
        } else if a == "--strict-memory-safety" {
            o.strict = true
        } else if a == "--" {
            o.runArguments = Array(args[(i + 1)...])
            break
        } else if a.hasPrefix("-") {
            throw UsageError(message: "unknown option '\(a)'")
        } else {
            if a.hasSuffix(".tir") {
                throw NotPorted(what: "tinyIR files")
            }
            o.inputs.append(a)
        }
        i += 1
    }
    if o.command == "emit-c" {
        o.backend = "c"
    }
    if o.library && o.command != "build" {
        throw UsageError(message: "'--emit-library' works with 'build'")
    }
    if o.command == "run" && o.target != nil {
        throw UsageError(message: "'run' cannot run a cross-compiled program; use 'build'")
    }
    if o.inputs.isEmpty {
        try usePackage(".", &o)
    } else if o.inputs.count == 1 && isDirectory(o.inputs[0]) {
        let dir = o.inputs.removeLast()
        try usePackage(dir, &o)
    } else if o.inputs.count == 1 {
        o.module = moduleName(o.inputs[0])
        o.stem = withoutExtension(o.inputs[0])
        if o.command == "build" {
            // An executable goes in the current directory.
            o.stem = fileName(o.stem)
        }
    }
    return o
}

// The module name of the single file `path`.
func moduleName(_ path: String) -> String {
    var out = ""
    for ch in fileName(withoutExtension(path)) {
        out += ch.isLetter || ch.isNumber || ch == "_" ? String(ch) : "_"
    }
    return out.first == nil || out.first!.isNumber ? "_" + out : out
}

// What `#if` conditions see.
func conditions(_ o: Options) -> Conditions {
    var c = Conditions()
    if o.command == "emit-wasm" {
        c.os = "WASI"
        c.arch = "wasm32"
    } else if let triple = o.target {
        let parts = triple.split(separator: "-")
        let archs = ["aarch64": "arm64", "riscv64gc": "riscv64"]
        let systems = [
            ("linux", "Linux"), ("macos", "macOS"), ("darwin", "macOS"), ("windows", "Windows"),
            ("freebsd", "FreeBSD"), ("wasi", "WASI"),
        ]
        let arch = parts.first.map { String($0) } ?? ""
        c.arch = archs[arch] ?? arch
        c.os = "none"
        for p in parts {
            for (prefix, name) in systems where c.os == "none" && p.hasPrefix(prefix) {
                c.os = name
            }
        }
    }
    c.defines = o.defines
    return c
}
