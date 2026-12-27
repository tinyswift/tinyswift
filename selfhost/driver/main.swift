// The `tinyswift` command, written in tinyswift: it reads the command line
// and packages, and compiles programs to tinyIR with the ported front end
// (see ../README.md). The Rust compiler optimizes that and generates code.
// It also gets, with the same arguments, the commands and programs that are
// not ported yet; with TINYSWIFT_ONLY_PORTED set, those are errors.
import Foundation

let toolVersion = "0.1.0"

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

// Where compiled programs go on their way to the back end.
func temporaryDirectory() -> String {
    let base = environment("TMPDIR") ?? "/tmp"
    return joinPath(base.isEmpty ? "/tmp" : base, "tinyswift-ir-\(c_getpid())")
}

// Has the back end do the rest of `o`'s command, from the program's
// tinyIR. Returns the exit code.
func runBackend(_ backend: String, _ o: Options, _ ir: String) throws -> Int32 {
    let dir = temporaryDirectory()
    let path = joinPath(dir, "program.tir")
    guard makeDirectory(dir), writeFile(path, ir) else {
        throw UsageError(message: "cannot write '\(path)'")
    }
    defer {
        removeFile(path)
        removeDirectory(dir)
    }
    var command = [backend, o.command, "--backend=" + o.backend, o.optimization]
    if let t = o.target {
        command.append("--target=" + t)
    }
    if o.staticLink {
        command.append("--static")
    }
    if o.component {
        command.append("--component")
    }
    let extensions = ["build": "", "emit-obj": ".o", "emit-wasm": ".wasm"]
    if let output = o.output ?? extensions[o.command].map({ o.stem + $0 }) {
        command += ["-o", output]
    }
    command += o.link
    command.append(path)
    if !o.runArguments.isEmpty {
        command += ["--"] + o.runArguments
    }
    let code = run(command)
    if code == 127 && o.command != "run" {
        printError("error: cannot run '\(backend)' (set TINYSWIFT_BACKEND to the Rust compiler)")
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
            printError("tinyswift \(toolVersion) (self-hosted)")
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
        if args == ["lsp"] {
            return try serveLanguage(librarySource(backend))
        }
        guard let command = args.first, compileCommands.contains(command) else {
            throw NotPorted(what: args.first.map { "'\($0)'" } ?? "the usage text")
        }
        let o = try parseOptions(args)
        json = o.json
        sources = try readSources(o)
        let ir = try compile(sources, o, try librarySource(backend))
        return o.command == "check" ? 0 : try runBackend(backend, o, ir)
    } catch let e as UsageError {
        printError("error: \(e.message)")
        return 2
    } catch let e as ConnectionError {
        printError("error: \(e.message)")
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

c_exit(drive(Array(CommandLine.arguments[1...]), findBackend()))
