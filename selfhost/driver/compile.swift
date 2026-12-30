// From source files to tinyIR, with the ported front end.
import Foundation

// Reads the files that `o` names.
func readSources(_ o: Options) throws -> Sources {
    let sources = Sources()
    // The tests have a main file of their own.
    for path in o.inputs where o.command != "test" || fileName(path) != "main.swift" {
        sources.add(path, try readText(path))
    }
    return sources
}

// Where the files of the program start and the modules they belong to.
func sourceFiles(_ sources: Sources, _ o: Options) -> SourceFiles {
    var files = SourceFiles(starts: sources.starts)
    if !o.dependencies.isEmpty {
        let modules = sources.names.map { o.fileModules[$0] ?? o.module }
        files = SourceFiles(starts: sources.starts, modules: modules, root: o.module, dependencies: o.dependencies)
    }
    files.mainModule = sources.names.count == 1 ? o.module : "main"
    sources.files = files
    return files
}

// The Rust compiler gets programs with C functions for WebAssembly, where
// they are unknown here.
func requirePorted(_ tokens: [Token], _ o: Options) throws {
    for t in tokens where identText(t) == "@_extern" && o.command == "emit-wasm" {
        throw NotPorted(what: "C functions in WebAssembly")
    }
}

// Runs `body`, the front end, whose errors are of its own kinds.
func reporting<T>(_ body: () throws -> T) throws -> T {
    do {
        return try body()
    } catch let e as Unsupported {
        throw NotPorted(what: plainMessage(e.what))
    } catch {
        if let d = diagnostic(error) {
            throw d
        }
        // "unsupported: ..." marks what the ported parser lacks.
        if let e = error as? ParseError {
            throw NotPorted(what: String(e.message.dropFirst(13)))
        }
        throw error
    }
}

// What the front end makes of a program.
struct Compiled {
    // The program as tinyIR text.
    var ir = ""
    // The header of a C library, and whether that declares anything.
    var header = ""
    var hasExports = false
}

// Compiles the program in `sources`, or only checks it, if `o` asks for
// that.
func compile(_ sources: Sources, _ o: Options, _ library: Library) throws -> Compiled {
    return try reporting {
        if o.command == "test" {
            try addTestRunner(sources, o, library)
        }
        let files = sourceFiles(sources, o)
        let tokens = try fileTokens(sources.chars, files, conditions(o))
        // The interpreter and WebAssembly have one thread.
        var threads = !["run-ir", "emit-wasm"].contains(o.command)
        if o.command != "check" {
            for t in tokens {
                try requirePorted(t, o)
                threads = threads && !marksOthers(t)
            }
        }
        var file = try parseProgram(sources.names, sources.chars, files, library, tokens)
        file.tests = []
        var checker = Checker(library: library)
        checker.keepBodies = o.command != "check" || o.noAlloc
        if o.noAlloc || o.strict {
            checker.safety = SafetyRules(noAlloc: o.noAlloc, strict: o.strict)
        }
        try checker.checkFile(&file)
        if o.command == "check" && !o.noAlloc {
            return Compiled()
        }
        if o.command == "check" {
            // Some of what needs a heap shows only here.
            do {
                _ = try lowered(checker, o.module, file.items, false, false, library, [], true, true)
            } catch is Unsupported {
            }
            return Compiled()
        }
        let registers = o.backend == "c" || ["emit-c", "emit-ir"].contains(o.command)
        let forced = threads && environment("TINYSWIFT_PARALLEL") != nil
        if !o.library {
            return Compiled(ir: try lowered(checker, o.module, file.items, threads, forced, library, [], o.noAlloc, registers))
        }
        for item in file.items {
            if case .statement(let s) = item {
                throw CheckError(
                    message: "a library cannot have top-level code, which only runs in a program", at: s.at, end: s.end
                )
                    .noted("move it into a function, or into a static property, which is initialized on first use")
            }
        }
        let exports = checker.cExports
        let header = checker.cHeader(fileName(outputPath(o)))
        let ir = try lowered(checker, o.module, file.items, threads, forced, library, exports, o.noAlloc, registers)
        let source = "source \(irString(checker.cSource(header)))\n"
        return Compiled(ir: ir + "\n" + source, header: header, hasExports: !exports.isEmpty)
    }
}

// Where `build` writes to: the path of the executable, or of a library
// without its `lib` and `.a`.
func outputPath(_ o: Options) -> String {
    return o.output ?? o.stem
}

// Adds the main file of a run of the tests in `sources`.
func addTestRunner(_ sources: Sources, _ o: Options, _ library: Library) throws {
    var tests: [TestDecl] = []
    let tokens = try fileTokens(sources.chars, sourceFiles(sources, o), conditions(o))
    for k in 0..<tokens.count {
        let source = SourceText(sources.names[k], sources.chars, sources.starts[k])
        tests += try parseTokens(tokens[k], o.dependencies, source).tests
    }
    sources.add("<test runner>/main.swift", testRunner(library.testRunner, tests))
}

// Checks the program in `sources` for the language server, with the types
// of what it names going to `recorder`.
func checkSources(_ sources: Sources, _ o: Options, _ library: Library, _ recorder: TypeRecorder) throws {
    _ = try reporting { () throws -> Bool in
        let files = sourceFiles(sources, o)
        let tokens = try fileTokens(sources.chars, files, conditions(o))
        var file = try parseProgram(sources.names, sources.chars, files, library, tokens)
        file.tests = []
        var checker = Checker(library: library)
        checker.recorder = recorder
        try checker.checkFile(&file)
        return true
    }
}

// The main file of a test run, as in src/lib.rs: it calls every test and
// reports as Swift Testing does. `prelude` is its first part.
func testRunner(_ prelude: String, _ tests: [TestDecl]) -> String {
    var s = prelude
    for t in tests {
        var name = "\(t.name)()"
        if let d = t.display {
            name = "\\\"" + d.replacing("\\", with: "\\\\").replacing("\"", with: "\\\"") + "\\\""
        }
        s += "__tsStart(\"\(name)\")\n"
        if t.throwing {
            s += [
                "do {",
                "    try \(t.name)()",
                "} catch {",
                "    __tsIssues += 1",
                "    __tsTestIssues += 1",
                "    print(\"✘ Test \\(__tsCurrent) recorded an issue: Caught error: \\(error)\")",
                "}",
                "",
            ].joined(separator: "\n")
        } else {
            s += "\(t.name)()\n"
        }
        s += "__tsFinish()\n"
    }
    let with = tests.count == 1 ? "1 test" : "\(tests.count) tests"
    s += [
        "if __tsFailed == 0 {",
        "    print(\"✔ Test run with \(with) passed.\")",
        "} else {",
        "    print(\"✘ Test run with \(with) failed with \\(__tsIssueCount(__tsIssues)).\")",
        "}",
        "",
    ].joined(separator: "\n")
    return s
}
