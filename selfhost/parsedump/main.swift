// Parses expressions (or with `--stmts`, statement lists, and with
// `--items`, declarations and statements) and prints
// each as an S-expression (see ../parser.swift). The input file holds
// them separated by lines of "@@@@"; the output has one line for each:
// its S-expression, "skip" for syntax that is not ported yet, or
// "error: ...".
import Foundation

func parseOne(_ text: String, _ mode: String) -> String {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var tokens: [Token] = []
    do {
        tokens = try lexer.run()
    } catch let e as LexError {
        return "error: \(e.message)"
    } catch {
        return "error"
    }
    var parser = Parser(toks: tokens, pos: 0, noTrailing: false)
    do {
        if mode == "--stmts" {
            return blockSexpr(try parser.statements())
        }
        if mode == "--items" {
            var out = "(file"
            let items = try parser.items()
            for item in items {
                out += " " + itemSexpr(item)
            }
            return out + ")"
        }
        let e = try parser.expr()
        if parser.atEnd() {
            return sexpr(e)
        }
        return "error: extra tokens after the expression"
    } catch let e as ParseError {
        return e.message.hasPrefix("unsupported") ? "skip" : "error: \(e.message)"
    } catch {
        return "error"
    }
}

let args = CommandLine.arguments
let mode = args.count == 3 ? args[1] : ""
if args.count != 2 && mode != "--stmts" && mode != "--items" {
    print("usage: parsedump [--stmts | --items] <file>")
} else if let source = try? String(contentsOfFile: args[args.count - 1], encoding: .utf8) {
    var current = ""
    var first = true
    for line in source.split(separator: "\n") {
        if line == "@@@@" {
            print(parseOne(current, mode))
            current = ""
            first = true
        } else {
            current += (first ? "" : "\n") + line
            first = false
        }
    }
} else {
    print("cannot read \(args[args.count - 1])")
}
