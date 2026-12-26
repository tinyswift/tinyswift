// Compiles a program to tinyIR text with the ported front end: the parser,
// the checker and the lowering (see ../lower.swift). The arguments are what
// `tinyswift library-source` prints, the directory of ../support.swift and
// ../support.tir, and the program's files. Prints the IR, "error: <message>", or "skip: <what>" for a program
// that uses something not ported yet.
import Foundation

func parseFile(_ text: String) throws -> File {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var parser = Parser(toks: dropAccessModifiers(try lexer.run()), pos: 0)
    return try parser.file()
}

// The module of the single file `path`.
func moduleName(_ path: String) -> String {
    var out = ""
    let name = path.split(separator: "/").last!
    for ch in name.dropLast(6) {
        out += ch.isLetter || ch.isNumber || ch == "_" ? String(ch) : "_"
    }
    return out.first == nil || out.first!.isNumber ? "_" + out : out
}

func compile(_ paths: [String]) -> String {
    // The function being lowered, for messages.
    var lowering: Lower? = nil
    do {
        var library = try parseLibrary(try String(contentsOfFile: paths[0], encoding: .utf8))
        library.parts["lowering"] = try parseItems(try String(contentsOfFile: paths[1] + "/support.swift", encoding: .utf8))
        let runtime = try String(contentsOfFile: paths[1] + "/support.tir", encoding: .utf8)
        let names = Array(paths[2...])
        var files: [File] = []
        for p in names {
            files.append(try parseFile(try String(contentsOfFile: p, encoding: .utf8)))
        }
        let file = try moduleFile(names, files)
        var checker = Checker(library: library)
        checker.keepBodies = true
        try checker.checkFile(file)
        let lower = Lower(checker, names.count == 1 ? moduleName(names[0]) : "main")
        lowering = lower
        return try lower.program(file.items) + "\n" + runtime
    } catch let e as LexError {
        return "error: \(e.message)"
    } catch let e as ParseError {
        return "error: \(e.message)"
    } catch let e as CheckError {
        return "error: \(e.message)" + (lowering.map { ", lowering \($0.f.name)" } ?? "")
    } catch let e as Unsupported {
        return "skip: \(e.what)" + (lowering.map { ", in \($0.f.name)" } ?? "")
    } catch {
        return "error: cannot read the files"
    }
}

let args = CommandLine.arguments
if args.count < 4 {
    print("usage: irdump <library> <selfhost directory> <files>")
} else {
    print(compile(Array(args[1...])))
}
