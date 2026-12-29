// Prints the tokens of a Swift file, one per line (see ../lexer.swift).
import Foundation

let args = CommandLine.arguments
if args.count != 2 {
    print("usage: lexer <file.swift>")
} else if let source = try? String(contentsOfFile: args[1], encoding: .utf8) {
    let chars = sourceCharacters(source)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false, operators: DeclaredOperators(chars))
    do {
        dump(try lexer.run(), "")
    } catch let e as LexError {
        print("error at \(e.at): \(e.message)")
    }
} else {
    print("cannot read \(args[1])")
}
