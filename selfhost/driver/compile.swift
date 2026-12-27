// From source files to tinyIR, with the ported front end.
import Foundation

// A mistake in the program being compiled, and where it is in the sources.
struct Failure: Error {
    let message: String
    let at: Int
    // Where the text at fault ends, if that is known.
    var end = noPlace
}

// The files of a program, one after the other. Positions are indices into
// `chars`.
final class Sources {
    var names: [String] = []
    var chars: [Character] = []
    var starts: [Int] = []

    init() {}

    func add(_ name: String, _ text: String) {
        names.append(name)
        starts.append(chars.count)
        chars += sourceCharacters(text)
        if let last = chars.last, last != "\n" {
            chars.append("\n")
        }
    }

    func end(_ file: Int) -> Int {
        return file + 1 < starts.count ? starts[file + 1] : chars.count
    }

    func fileOf(_ at: Int) -> Int {
        var file = 0
        for k in 0..<starts.count where starts[k] <= at {
            file = k
        }
        return file
    }

    // `message` with its place and the line it is about.
    func render(_ failure: Failure) -> String {
        if failure.at < 0 || starts.isEmpty {
            return "error: \(failure.message)"
        }
        let file = fileOf(failure.at)
        let (line, column) = lineColumn(chars, starts[file], failure.at)
        func isEnd(_ i: Int) -> Bool {
            return i >= chars.count || chars[i] == "\n"
        }
        var from = failure.at
        while from > starts[file] && !isEnd(from - 1) {
            from -= 1
        }
        var to = failure.at
        while !isEnd(to) {
            to += 1
        }
        // What is marked: up to the end if it is on this line, or else the
        // whole word there.
        var width = 0
        if failure.end >= 0 {
            width = failure.end <= to ? failure.end - failure.at : 1
        } else {
            while !isEnd(failure.at + width) && isWord(chars[failure.at + width]) {
                width += 1
            }
        }
        while to > from && chars[to - 1] == "\r" {
            to -= 1
        }
        let number = String(line)
        let gutter = String(repeating: " ", count: number.count) + " |"
        return [
            "\(names[file]):\(line):\(column): error: \(failure.message)",
            "\(gutter)",
            "\(number) | \(String(chars[from..<to]))",
            "\(gutter) \(String(repeating: " ", count: column - 1))\(String(repeating: "^", count: width > 0 ? width : 1))",
        ].joined(separator: "\n")
    }
}

func isWord(_ ch: Character) -> Bool {
    return ch.isLetter || ch.isNumber || ch == "_"
}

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
    if o.dependencies.isEmpty {
        return SourceFiles(starts: sources.starts)
    }
    let modules = sources.names.map { o.fileModules[$0] ?? o.module }
    return SourceFiles(starts: sources.starts, modules: modules, root: o.module, dependencies: o.dependencies)
}

// The Rust compiler gets programs with C functions for WebAssembly, where
// they are unknown here, and native programs with child or detached tasks:
// those may run on several threads, and here all tasks take turns on one.
func requirePorted(_ tokens: [Token], _ o: Options) throws {
    let native = ["build", "run", "test", "emit-obj", "emit-llvm"].contains(o.command)
    for k in 0..<tokens.count {
        guard case .ident(let name) = tokens[k].tok else {
            continue
        }
        if name == "@_extern" && o.command == "emit-wasm" {
            throw NotPorted(what: "C functions in WebAssembly")
        }
        var child = name == "addTask" || name == "addTaskUnlessCancelled" || name == "detached"
        if name == "async", k + 1 < tokens.count, case .punct("let") = tokens[k + 1].tok {
            child = true
        }
        if native && child {
            throw NotPorted(what: "tasks on several threads")
        }
    }
}

// Runs `body`, the front end, whose errors are of its own kinds.
func reporting(_ body: () throws -> String) throws -> String {
    do {
        return try body()
    } catch let e as LexError {
        throw Failure(message: plainMessage(e.message), at: e.at, end: e.end)
    } catch let e as ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        if e.message.hasPrefix("unsupported:") {
            throw NotPorted(what: String(e.message.dropFirst(13)))
        }
        throw Failure(message: plainMessage(e.message), at: e.at)
    } catch let e as CheckError {
        throw Failure(message: plainMessage(e.message), at: e.at)
    } catch let e as Unsupported {
        throw NotPorted(what: plainMessage(e.what))
    }
}

// The program in `sources` as tinyIR text, or "" if `o` only asks for a
// check. `library` is what `tinyswift library-source` prints.
func compile(_ sources: Sources, _ o: Options, _ library: String) throws -> String {
    let parts = try parseLibrary(library)
    return try reporting {
        if o.command == "test" {
            var tests: [TestDecl] = []
            let tokens = try fileTokens(sources.chars, sourceFiles(sources, o), conditions(o))
            for k in 0..<tokens.count {
                let source = SourceText(sources.names[k], sources.chars, sources.starts[k])
                tests += try parseTokens(tokens[k], o.dependencies, source).tests
            }
            sources.add("<test runner>/main.swift", testRunner(parts.testRunner, tests))
        }
        let files = sourceFiles(sources, o)
        let tokens = try fileTokens(sources.chars, files, conditions(o))
        if o.command != "check" {
            for t in tokens {
                try requirePorted(t, o)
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
        return try Lower(checker, o.module).program(file.items) + "\n" + parts.runtime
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
