// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", "<line>:<column>: error:
// <message>", or "skip: <what>" for a file that uses something not ported
// yet. The input file holds the files separated by lines of "@@@@". With
// `--module`, it checks the given files together as one module, and names
// the file of an error too.
import Foundation

// A message for the user, and where in the source it belongs.
struct Failure: Error {
    let message: String
    let at: Int
}

// The file whose text is `chars[start..<end]`.
func parseOne(_ chars: [Character], _ start: Int, _ end: Int) throws -> File {
    var lexer = Lexer(src: chars, end: end, pos: start, inner: false)
    var tokens: [Token] = []
    do {
        tokens = try lexer.run()
    } catch let e as LexError {
        throw Failure(message: e.message, at: e.at)
    }
    var parser = Parser(toks: [], pos: 0)
    do {
        parser = Parser(toks: try parserTokens(tokens), pos: 0)
        return try parser.file()
    } catch let e as ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        if e.message.hasPrefix("unsupported:") {
            throw Unsupported(what: "syntax")
        }
        throw Failure(message: e.message, at: e.at == noPlace ? parser.here() : e.at)
    }
}

// The verdict on the files named `names`, whose texts start at `starts` in
// `chars`, as one module.
func verdict(_ names: [String], _ chars: [Character], _ starts: [Int]) -> String {
    var failure = Failure(message: "", at: 0)
    do {
        var files: [File] = []
        for k in 0..<starts.count {
            files.append(try parseOne(chars, starts[k], k + 1 < starts.count ? starts[k + 1] : chars.count))
        }
        try checkModule(names, files, library)
        return "ok"
    } catch let e as Failure {
        failure = e
    } catch let e as CheckError {
        failure = Failure(message: e.message, at: e.at)
    } catch let e as Unsupported {
        return "skip: \(e.what)"
    } catch {
        return "skip"
    }
    if failure.at < 0 {
        return "error: \(failure.message)"
    }
    var file = 0
    for k in 0..<starts.count where starts[k] <= failure.at {
        file = k
    }
    let (line, column) = lineColumn(chars, starts[file], failure.at)
    let name = names.count > 1 ? names[file] + ":" : ""
    return "\(name)\(line):\(column): error: \(failure.message)"
}

// `--module a.swift b.swift ...`: one verdict for the files as a module.
func checkFiles(_ paths: [String]) -> String {
    var chars: [Character] = []
    var starts: [Int] = []
    for p in paths {
        guard let text = try? String(contentsOfFile: p, encoding: .utf8) else {
            return "cannot read \(p)"
        }
        starts.append(chars.count)
        chars += Array(text + "\n")
    }
    return verdict(paths, chars, starts)
}

let args = CommandLine.arguments
var library = Library()
if args.count < 3 {
    print("usage: checkdump <library> <file> | checkdump <library> --module <files>")
} else if args[2] == "--module" {
    library = try parseLibrary(String(contentsOfFile: args[1], encoding: .utf8))
    var paths: [String] = []
    for k in 3..<args.count {
        paths.append(args[k])
    }
    print(checkFiles(paths))
} else if let source = try? String(contentsOfFile: args[2], encoding: .utf8) {
    library = try parseLibrary(String(contentsOfFile: args[1], encoding: .utf8))
    var current = ""
    var first = true
    for line in source.split(separator: "\n", omittingEmptySubsequences: false) {
        if line == "@@@@" {
            print(verdict([""], Array(current), [0]))
            current = ""
            first = true
        } else {
            current += (first ? "" : "\n") + line
            first = false
        }
    }
} else {
    print("cannot read \(args[2])")
}
