// `emit-c`, and `build`, `run` and `test` with the C back end: the Rust
// compiler optimizes the program's tinyIR and adds the runtime library,
// `CBackend` turns that into C, and the C compiler does the rest.

// Calls `body` with the path of a new directory, and removes that with the
// files in it.
func withTemporaryDirectory<T>(_ body: (String) throws -> T) throws -> T {
    let base = environment("TMPDIR") ?? "/tmp"
    let dir = joinPath(base.isEmpty ? "/tmp" : base, "tinyswift-c-\(c_getpid())")
    defer {
        for f in directory(dir) ?? [] {
            removeFile(joinPath(dir, f))
        }
        removeDirectory(dir)
    }
    guard makeDirectory(dir) else {
        throw UsageError(message: "cannot create '\(dir)'")
    }
    return try body(dir)
}

// The program's C, from its tinyIR, and whether its tasks use threads.
func generateC(_ backend: String, _ o: Options, _ ir: String) throws -> (String, Bool) {
    var command = [backend, "emit-ir", "--linked", o.optimization]
    if o.library {
        command += ["--emit-library", "-o", outputPath(o)]
    }
    let linked = try withTemporaryFile("program.tir", ir) { output(command + [$0]) }
    guard let text = linked else {
        throw UsageError(message: "cannot run '\(backend)' (set TINYSWIFT_BACKEND to the Rust compiler)")
    }
    let generator = CBackend(text, noAlloc: o.noAlloc)
    let c = try generator.generate()
    return (c, generator.parallel)
}

// The C compiler, `$CC` or `cc`, with the options for the target.
func cCompiler(_ o: Options) -> [String] {
    let name = environment("CC") ?? "cc"
    var command = name.split(separator: " ").map { String($0) }
    // A GCC is built for one target.
    if let t = o.target, !name.contains("gcc") {
        command += ["-target", t]
    }
    if o.staticLink {
        command.append("-static")
    }
    return command
}

// Runs the C compiler or archiver `command`, and says whether it worked. If
// not, `what` went wrong.
func runTool(_ command: [String], _ what: String) -> Bool {
    let r = capture(command)
    if r.code == 0 {
        return true
    }
    if r.code == 127 {
        printError("error: cannot run '\(command[0])' (set CC to choose a C compiler, AR an archiver)")
    } else {
        printError("\(what)\n\(r.errors)")
    }
    return false
}

let rejectedC = "internal error: the C compiler rejected generated code; please report this"

// Does `o`'s command with the C back end. Returns the exit code.
func runCBackend(_ backend: String, _ o: Options, _ ir: String) throws -> Int32 {
    let (c, threads) = try generateC(backend, o, ir)
    if o.command == "emit-c" {
        guard let path = o.output else {
            print(c, terminator: "")
            return 0
        }
        if !writeFile(path, c) {
            printError("error: cannot write '\(path)'")
            return 1
        }
        return 0
    }
    return try withTemporaryDirectory { dir in
        let source = joinPath(dir, "program.c")
        if !writeFile(source, c) {
            throw UsageError(message: "cannot write '\(source)'")
        }
        if o.library {
            return archive(o, source, dir)
        }
        let exe = o.command == "build" ? outputPath(o) : joinPath(dir, "main")
        var command = cCompiler(o)
        if threads {
            command.append("-pthread")
        }
        command += [o.optimization, "-std=c11", "-w", "-o", exe, source] + o.link + ["-lm"]
        if !runTool(command, rejectedC) {
            return 1
        }
        switch o.command {
        case "run":
            return run([exe] + o.runArguments)
        case "test":
            return runTests([exe] + o.runArguments)
        default:
            return 0
        }
    }
}

// Makes the C library `lib<name>.a` of the C file `source`, and of the C
// files and objects on the command line.
func archive(_ o: Options, _ source: String, _ dir: String) -> Int32 {
    let compiler = cCompiler(o)
    let name = fileName(outputPath(o))
    let object = joinPath(dir, name + ".o")
    if !runTool(compiler + [o.optimization, "-std=c11", "-w", "-c", "-o", object, source], rejectedC) {
        return 1
    }
    var objects = [object]
    for (i, l) in o.link.enumerated() {
        if l.hasSuffix(".c") {
            let to = joinPath(dir, "\(name).c\(i).o")
            if !runTool(compiler + [o.optimization, "-c", "-o", to, l], "error: cannot compile '\(l)'") {
                return 1
            }
            objects.append(to)
        } else if l.hasSuffix(".o") {
            objects.append(l)
        }
    }
    let library = joinPath(parentPath(outputPath(o)) ?? ".", "lib\(name).a")
    removeFile(library)
    let ar = environment("AR") ?? "ar"
    return runTool([ar, "rcs", library] + objects, "error: '\(ar)' failed") ? 0 : 1
}

// Runs the test runner, passing its output through. The run fails if a test
// failed (the runner's last line says so) or the runner crashed.
func runTests(_ command: [String]) -> Int32 {
    let ends = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
    defer { ends.deallocate() }
    if c_pipe(ends) != 0 {
        return 1
    }
    let pid = c_fork()
    if pid == 0 {
        _ = c_dup2(ends[1], 1)
        _ = c_close(ends[0])
        _ = c_close(ends[1])
        become(command)
        c_exitNow(127)
    }
    _ = c_close(ends[1])
    let size = 65536
    let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
    defer { buffer.deallocate() }
    var last: [UInt8] = []
    var ended = false
    while true {
        let n = c_read(ends[0], buffer, size)
        if n <= 0 {
            break
        }
        _ = c_write(1, buffer, n)
        for i in 0..<n {
            if ended {
                last = []
            }
            ended = buffer[i] == 10
            last.append(buffer[i])
        }
    }
    _ = c_close(ends[0])
    if pid < 0 || wait(pid) != 0 {
        printError("✘ Test run crashed (a test trapped)")
        return 1
    }
    return String(decoding: last, as: UTF8.self).hasPrefix("✔") ? 0 : 1
}
