// The `tinyswift` command, written in tinyswift: it reads the command line
// and packages, and compiles programs to tinyIR with the ported front end
// (see ../README.md). The Rust compiler optimizes that and generates code.
// It also gets, with the same arguments, the commands and programs that are
// not ported yet; with TINYSWIFT_ONLY_PORTED set, those are errors.
import Foundation

let toolVersion = "0.1.2"

// The Rust compiler: $TINYSWIFT_BACKEND, or `tinyswift-backend` next to
// this program or in PATH.
func findBackend() -> String {
    if let path = environment("TINYSWIFT_BACKEND"), !path.isEmpty {
        return path
    }
    let name = "tinyswift-backend"
    let me = CommandLine.arguments[0]
    if me.contains("/"), let real = realPath(me), let dir = parentPath(real) {
        let path = joinPath(dir, name)
        if FileManager.default.fileExists(atPath: path) {
            return path
        }
    }
    return name
}

// Calls `body` with the path of a file `name` that holds `text`, on its way
// to the back end, and removes it.
func withTemporaryFile<T>(_ name: String, _ text: String, _ body: (String) throws -> T) throws -> T {
    let base = environment("TMPDIR") ?? "/tmp"
    let dir = joinPath(base.isEmpty ? "/tmp" : base, "tinyswift-ir-\(c_getpid())")
    let path = joinPath(dir, name)
    defer {
        removeFile(path)
        removeDirectory(dir)
    }
    guard makeDirectory(dir), writeFile(path, text) else {
        throw UsageError(message: "cannot write '\(path)'")
    }
    return try body(path)
}

// Has the back end do the rest of `o`'s command, from the program's
// tinyIR. Returns the exit code.
func runBackend(_ backend: String, _ o: Options, _ ir: String) throws -> Int32 {
    if o.backend == "c" && ["emit-c", "build", "run", "test"].contains(o.command) {
        return try runCBackend(backend, o, ir)
    }
    var command = [backend, o.command, "--backend=" + o.backend, o.optimization]
    if let t = o.target {
        command.append("--target=" + t)
    }
    if o.staticLink {
        command.append("--static")
    }
    if o.library {
        command.append("--emit-library")
    }
    if o.component {
        command.append("--component")
    }
    let extensions = ["build": "", "emit-obj": ".o", "emit-wasm": ".wasm"]
    if let output = o.output ?? extensions[o.command].map({ o.stem + $0 }) {
        command += ["-o", output]
    }
    command += o.link
    var rest: [String] = []
    if !o.runArguments.isEmpty {
        rest = ["--"] + o.runArguments
    }
    let code = try withTemporaryFile("program.tir", ir) { run(command + [$0] + rest) }
    if code == 127 && o.command != "run" {
        printError("error: cannot run '\(backend)' (set TINYSWIFT_BACKEND to the Rust compiler)")
    }
    return code
}

// Has the back end make the C library `lib<name>.a`, and writes its header.
func buildLibrary(_ backend: String, _ o: Options, _ program: Compiled) throws -> Int32 {
    if !program.hasExports {
        printError("warning: the library exports no functions (mark them '@_cdecl(\"name\")')")
    }
    let code = try runBackend(backend, o, program.ir)
    let header = outputPath(o) + ".h"
    if code == 0 && !writeFile(header, program.header) {
        printError("error: cannot write '\(header)'")
        return 1
    }
    return code
}

// The library's source, which the Rust compiler has.
func librarySource(_ backend: String) throws -> String {
    guard let library = output([backend, "library-source"]) else {
        throw UsageError(message: "cannot run '\(backend)' (set TINYSWIFT_BACKEND to the Rust compiler)")
    }
    return library
}

func drive(_ args: [String], _ backend: String) -> Int32 {
    var sources = Sources()
    var json = false
    do {
        if args == ["--version"] || args == ["-V"] || args == ["version"] {
            print("tinyswift \(toolVersion) (self-hosted)")
            return 0
        }
        if args.first == "new" {
            if args.count < 2 {
                throw UsageError(message: "'new' needs a package name")
            }
            printError(try createPackage(args[1]))
            return 0
        }
        if args == ["update"] {
            return try updateDependencies()
        }
        if let command = args.first, ["add", "publish", "yank"].contains(command) {
            return registryCommand(args)
        }
        if args.first == "fmt" {
            return try formatCommand(args)
        }
        if args.first == "import-c" {
            return try importHeader(args, backend)
        }
        if args == ["lsp"] {
            return try serveLanguage(librarySource(backend))
        }
        if args == ["mcp"] {
            return try serveTools(backend)
        }
        guard let command = args.first, compileCommands.contains(command) else {
            throw NotPorted(what: args.first.map { "'\($0)'" } ?? "the usage text")
        }
        let o = try parseOptions(args)
        json = o.json
        sources = try readSources(o)
        var library = try parseLibrary(librarySource(backend))
        library.conditions = conditions(o)
        let program = try compile(sources, o, library)
        if o.library {
            return try buildLibrary(backend, o, program)
        }
        return o.command == "check" ? 0 : try runBackend(backend, o, program.ir)
    } catch let e as UsageError {
        printError("error: \(e.message)")
        return 2
    } catch let e as ConnectionError {
        printError("error: \(e.message)")
        return 1
    } catch let e as CBackendError {
        printError("internal error: \(e.message)")
        return 1
    } catch let e as Diagnostic {
        if json {
            print(sources.renderJSON(e))
        } else {
            printError(sources.render(e))
        }
        return 1
    } catch let e as NotPorted {
        if environment("TINYSWIFT_ONLY_PORTED") != nil {
            printError("error: not ported yet: \(e.what)")
            return 3
        }
        become([backend] + args)
        printError("error: cannot run '\(backend)' (set TINYSWIFT_BACKEND to the Rust compiler)")
        return 2
    } catch {
        printError("error: \(error)")
        return 1
    }
}

growStack()
c_exit(drive(Array(CommandLine.arguments[1...]), findBackend()))
