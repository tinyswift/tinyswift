// From source files to tinyIR, with the ported front end.
import Foundation

// A mistake in the program being compiled, and where it is in the sources.
struct Failure: Error {
    let message: String
    let at: Int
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
        chars += Array(text)
        if let last = chars.last, last != "\n" && last != "\r\n" {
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
            return i >= chars.count || chars[i] == "\n" || chars[i] == "\r\n"
        }
        var from = failure.at
        while from > starts[file] && !isEnd(from - 1) {
            from -= 1
        }
        var to = failure.at
        while !isEnd(to) {
            to += 1
        }
        // The whole word there is marked.
        var width = 0
        while !isEnd(failure.at + width) && isWord(chars[failure.at + width]) {
            width += 1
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
    for path in o.inputs {
        guard let text = try? String(contentsOfFile: path, encoding: .utf8) else {
            throw UsageError(message: "cannot read '\(path)'")
        }
        sources.add(path, text)
    }
    return sources
}

// Tasks compiled here run to their end when they start, and C functions
// are unknown to WebAssembly, so the Rust compiler gets these programs.
func requirePorted(_ tokens: [Token], _ o: Options) throws {
    for t in tokens {
        if case .ident(let name) = t.tok {
            if name == "async" || name == "await" || name == "Task" {
                throw NotPorted(what: "tasks")
            }
            if name == "@_extern" && o.command == "emit-wasm" {
                throw NotPorted(what: "C functions in WebAssembly")
            }
        }
    }
}

func parseFile(_ sources: Sources, _ k: Int, _ o: Options) throws -> File {
    var parser = Parser(toks: [], pos: 0)
    do {
        var lexer = Lexer(src: sources.chars, end: sources.end(k), pos: sources.starts[k], inner: false)
        let tokens = try lexer.run()
        if o.command != "check" {
            try requirePorted(tokens, o)
        }
        parser = Parser(toks: try parserTokens(tokens, conditions(o)), pos: 0)
        parser.source = SourceText(sources.names[k], sources.chars, sources.starts[k])
        return try parser.file()
    } catch let e as LexError {
        throw Failure(message: e.message, at: e.at)
    } catch let e as ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        if e.message.hasPrefix("unsupported:") {
            throw NotPorted(what: String(e.message.dropFirst(13)))
        }
        throw Failure(message: e.message, at: e.at == noPlace ? parser.here() : e.at)
    }
}

// The program in `sources` as tinyIR text, or "" if `o` only asks for a
// check. `library` is what `tinyswift library-source` prints.
func compile(_ sources: Sources, _ o: Options, _ library: String) throws -> String {
    let parts = try parseLibrary(library)
    var names: [String] = []
    var files: [File] = []
    var tests: [TestDecl] = []
    for k in 0..<sources.starts.count {
        // The tests have a main file of their own.
        if o.command == "test" && fileName(sources.names[k]) == "main.swift" {
            continue
        }
        let file = try parseFile(sources, k, o)
        names.append(sources.names[k])
        files.append(file)
        tests += file.tests
    }
    if o.command == "test" {
        sources.add("<test runner>/main.swift", testRunner(parts.testRunner, tests))
        names.append("<test runner>/main.swift")
        files.append(try parseFile(sources, sources.starts.count - 1, o))
    }
    do {
        var file = try moduleFile(names, files)
        file.tests = []
        var checker = Checker(library: parts)
        checker.keepBodies = o.command != "check"
        try checker.checkFile(file)
        if o.command == "check" {
            return ""
        }
        return try Lower(checker, o.module).program(file.items) + "\n" + parts.runtime
    } catch let e as CheckError {
        throw Failure(message: e.message, at: e.at)
    } catch let e as Unsupported {
        throw NotPorted(what: e.what)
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
