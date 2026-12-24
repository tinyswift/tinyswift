// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", "error: <message>", or
// "skip: <what>" for a file that uses something not ported yet. The input file holds
// the files separated by lines of "@@@@". With `--module`, it checks the
// given files together as one module.
import Foundation

// The parsed file, or nil when the ported front end cannot parse it.
func parseOne(_ text: String) -> File? {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var tokens: [Token] = []
    do {
        tokens = try lexer.run()
    } catch {
        return nil
    }
    var parser = Parser(toks: dropAccessModifiers(tokens), pos: 0)
    do {
        return try parser.file()
    } catch {
        return nil
    }
}

func checkOne(_ text: String) -> String {
    guard let file = parseOne(text) else {
        return "skip: syntax"
    }
    return checkSource(file)
}

// `--module a.swift b.swift ...`: one verdict for the files as a module.
func checkFiles(_ paths: [String]) -> String {
    var files: [File] = []
    for p in paths {
        guard let text = try? String(contentsOfFile: p, encoding: .utf8) else {
            return "cannot read \(p)"
        }
        guard let file = parseOne(text) else {
            return "skip: syntax"
        }
        files.append(file)
    }
    return checkModule(paths, files)
}

let args = CommandLine.arguments
if args.count > 2 && args[1] == "--module" {
    var paths: [String] = []
    for k in 2..<args.count {
        paths.append(args[k])
    }
    print(checkFiles(paths))
} else if args.count != 2 {
    print("usage: checkdump <file> | checkdump --module <files>")
} else if let source = try? String(contentsOfFile: args[1], encoding: .utf8) {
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
    print("cannot read \(args[1])")
}
