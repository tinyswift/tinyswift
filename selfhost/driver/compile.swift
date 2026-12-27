// From source files to tinyIR, with the ported front end.
import Foundation

// Reads the files that `o` names.
func readSources(_ o: Options) throws -> Sources {
    let sources = Sources()
    // The tests have a main file of their own.
    for path in o.inputs where o.command != "test" || fileName(path) != "main.swift" {
        guard let text = try? String(contentsOfFile: path, encoding: .utf8) else {
            throw UsageError(message: "cannot read '\(path)'")
        }
        sources.add(path, text)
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

// The program in `sources` as tinyIR text, or "" if `o` only asks for a
// check. `library` is what `tinyswift library-source` prints.
func compile(_ sources: Sources, _ o: Options, _ library: String) throws -> String {
    let parts = try parseLibrary(library)
    return try reporting {
        if o.command == "test" {
            try addTestRunner(sources, o, parts)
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
        var file = try parseProgram(sources.names, sources.chars, files, parts, tokens)
        file.tests = []
        var checker = Checker(library: parts)
        checker.keepBodies = o.command != "check"
        try checker.checkFile(file)
        if o.command == "check" {
            return ""
        }
        let forced = threads && environment("TINYSWIFT_PARALLEL") != nil
        return try lowered(checker, o.module, file.items, threads, forced, parts)
    }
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
        try checker.checkFile(file)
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
