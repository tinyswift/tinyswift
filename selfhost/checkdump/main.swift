// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", "error: <message>", or
// "skip: <what>" for a file that uses something not ported yet. The input file holds
// the files separated by lines of "@@@@". With `--module`, it checks the
// given files together as one module.
import Foundation

// The parsed file, or the verdict on a file the ported front end cannot
// parse: the lexer's or parser's error.
func parseOne(_ text: String) -> (File?, String) {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var tokens: [Token] = []
    do {
        tokens = try lexer.run()
    } catch let e as LexError {
        return (nil, "error: \(e.message)")
    } catch {
        return (nil, "skip: syntax")
    }
    var parser = Parser(toks: dropAccessModifiers(tokens), pos: 0)
    do {
        return (try parser.file(), "")
    } catch let e as ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        return (nil, e.message.hasPrefix("unsupported:") ? "skip: syntax" : "error: \(e.message)")
    } catch {
        return (nil, "skip: syntax")
    }
}

func checkOne(_ text: String) -> String {
    let (parsed, verdict) = parseOne(text)
    guard let file = parsed else {
        return verdict
    }
    return checkSource(file, library)
}

// `--module a.swift b.swift ...`: one verdict for the files as a module.
func checkFiles(_ paths: [String]) -> String {
    var files: [File] = []
    for p in paths {
        guard let text = try? String(contentsOfFile: p, encoding: .utf8) else {
            return "cannot read \(p)"
        }
        let (parsed, verdict) = parseOne(text)
        guard let file = parsed else {
            return verdict
        }
        files.append(file)
    }
    return checkModule(paths, files, library)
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
    for line in source.split(separator: "\n") {
        if line == "@@@@" {
            print(checkOne(current))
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
