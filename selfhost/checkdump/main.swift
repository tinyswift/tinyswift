// Type-checks whole files with the ported checker (see ../checker.swift)
// and prints one verdict for each: "ok", "error: <message>", or
// "skip: <what>" for a file that uses something not ported yet. The input file holds
// the files separated by lines of "@@@@".
import Foundation

func checkOne(_ text: String) -> String {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var tokens: [Token] = []
    do {
        tokens = try lexer.run()
    } catch {
        return "skip: syntax"
    }
    var parser = Parser(toks: dropAccessModifiers(tokens), pos: 0)
    do {
        let file = try parser.file()
        return checkSource(file)
    } catch {
        return "skip: syntax"
    }
}

let args = CommandLine.arguments
if args.count != 2 {
    print("usage: checkdump <file>")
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
