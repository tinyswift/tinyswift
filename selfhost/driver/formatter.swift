// `tinyswift fmt`, ported from src/fmt.rs: a source formatter in the spirit
// of gofmt.
//
// It works on tokens, not the syntax tree, so it keeps every comment and
// never needs the program to type-check. It only changes whitespace:
// indentation, the spaces inside a line, blank lines and the end of the
// file. Line breaks stay where they are. Spacing that changes meaning in
// Swift is left as written, and the result is lexed again and checked to
// hold the same tokens and comments.
//
// Any change to the rules must be made in src/fmt.rs too.
import Foundation

// What the formatter asks about a token.
struct TokenShape {
    // The text of a keyword, an operator or punctuation; "" for the rest.
    var spelling = ""
    var isName = false
    var isTry = false
    // An operator that the program declares, or an operator function's name.
    var isOperator = false
    // `func` and `operator`, which an operator's name may follow.
    var introduces = false
    var isInteger = false
    var opens = false
    var closes = false
    // An operator that gets a space on each side when it is binary (and so
    // do `<`, `>` and `>>` that do not delimit generic arguments).
    var spaced = false
    // It can end a callee, a type or an operand: a `(`, `?` or `!` right
    // after it means something else than after a space.
    var endsOperand = false
}

enum FormatRules {
    static let spaced: [String] = [
        "=", "->", "+", "-", "*", "/", "%", "+=", "-=", "*=", "/=", "%=", "==", "!=", "<=", ">=", "&&", "||", "??",
        "&", "|", "^", "<<", "&+", "&-", "&*", "&<<", "&>>", "===", "!==", "&=", "|=", "^=", "<<=", ">>=", "&+=",
        "&-=", "&*=", "&<<=", "&>>=",
    ]
    static let endsOperand: [String] = ["true", "false", "nil", "self", "init", ")", "]", "}", ">", "?", "!"]
    // What may stand between the `<` and `>` of generic arguments, besides
    // names.
    static let inGenerics: [String] = ["repeat", "_", ",", ":", ".", "?", "!", "[", "]", "(", ")", "->", "&", "~"]
}

func tokenShape(_ t: Token) -> TokenShape {
    var s = TokenShape()
    switch t.tok {
    case .ident(let name):
        s.isName = true
        s.isTry = name == "try"
        s.introduces = name == "operator"
        s.endsOperand = true
    case .int(_):
        s.isInteger = true
        s.endsOperand = true
    case .float(_), .str(_), .regex:
        s.endsOperand = true
    case .punct(let p):
        s.spelling = p
        s.introduces = p == "func"
        s.opens = p == "(" || p == "[" || p == "{"
        s.closes = p == ")" || p == "]" || p == "}"
        s.spaced = FormatRules.spaced.contains(p)
        s.endsOperand = FormatRules.endsOperand.contains(p)
    case .custom(let fix, _):
        s.isOperator = true
        s.spaced = fix == .infix
    case .eof:
        break
    }
    return s
}

// A token or a comment, and the whitespace before it.
struct FormatItem {
    // An index into the tokens, or -1 for a comment.
    let token: Int
    // Its text, as indices into the source's characters.
    let start: Int
    let end: Int
    let newlines: Int
    let space: Bool
}

// The tokens and comments of the file, in order. `ends` says where each
// token ends.
func formatItems(_ src: [Character], _ tokens: [Token]) -> [FormatItem] {
    var out: [FormatItem] = []
    var pos = 0
    for i in 0..<tokens.count {
        let isLast = i == tokens.count - 1
        let end = isLast ? src.count : tokens[i].at
        var newlines = 0
        var space = false
        while pos < end {
            let c = src[pos]
            let next: Character = pos + 1 < src.count ? src[pos + 1] : " "
            if c == "/" && (next == "/" || next == "*") {
                let start = pos
                var stop = pos
                if next == "/" {
                    while pos < end && src[pos] != "\n" {
                        pos += 1
                    }
                    stop = pos
                    while stop > start && (src[stop - 1] == " " || src[stop - 1] == "\t" || src[stop - 1] == "\r") {
                        stop -= 1
                    }
                } else {
                    pos += 2
                    var depth = 1
                    while depth > 0 && pos < end {
                        if pos + 1 < src.count && src[pos] == "/" && src[pos + 1] == "*" {
                            depth += 1
                            pos += 2
                        } else if pos + 1 < src.count && src[pos] == "*" && src[pos + 1] == "/" {
                            depth -= 1
                            pos += 2
                        } else {
                            pos += 1
                        }
                    }
                    stop = pos
                }
                out.append(FormatItem(token: -1, start: start, end: stop, newlines: newlines, space: space))
                newlines = 0
                space = false
            } else {
                if c == "\n" {
                    newlines += 1
                }
                space = true
                pos += 1
            }
        }
        if !isLast {
            out.append(FormatItem(token: i, start: end, end: tokens[i].end, newlines: newlines, space: space))
            pos = tokens[i].end
        }
    }
    return out
}

// Marks the `<` and `>` (or `>>`) of generic parameter and argument lists:
// a `<` right after a name, up to a matching `>` with only type syntax in
// between.
func genericBrackets(_ tokens: [Token], _ shapes: [TokenShape]) -> [Bool] {
    var out = Array(repeating: false, count: tokens.count)
    for i in 1..<max(tokens.count, 1) {
        let before = shapes[i - 1]
        // `func +++ <T>(...)`
        let named = i > 1 && before.isOperator && shapes[i - 2].spelling == "func"
        // `init?<T>(...)`
        let failable = i > 1 && shapes[i - 2].spelling == "init" && (before.spelling == "?" || before.spelling == "!")
        let follows = !tokens[i].spaceBefore && (before.isName || before.spelling == "init" || failable)
        if shapes[i].spelling != "<" || !(named || follows) {
            continue
        }
        var depth = 0
        var k = i
        while k < tokens.count {
            let t = shapes[k]
            if t.spelling == "<" {
                depth += 1
            } else if t.spelling == ">" {
                depth -= 1
            } else if t.spelling == ">>" {
                depth -= 2
            } else if !(t.isName || FormatRules.inGenerics.contains(t.spelling)) {
                // `Grid<3, -2>`, `struct Grid<let rows: Int>`.
                let before = shapes[k - 1].spelling
                let first = before == "<" || before == ","
                let counts = t.isInteger ? first || before == "-" : first && (t.spelling == "-" || t.spelling == "let")
                if !counts {
                    break
                }
            }
            if depth <= 0 {
                out[i] = true
                out[k] = true
                break
            }
            k += 1
        }
    }
    return out
}

// A bracket that is still open.
struct OpenBracket {
    // The line it was opened on.
    let line: Int
    // The `{` of a `switch`.
    let isSwitch: Bool
    let isBrace: Bool
}

final class SourcePrinter {
    let src: [Character]
    let shapes: [TokenShape]
    let items: [FormatItem]
    // Tokens that delimit generic arguments.
    let generic: [Bool]
    var out: [Character] = []
    var stack: [OpenBracket] = []
    // The bracket depth at a `switch` whose `{` has not been seen yet.
    var switchAt = -1
    // Bracket depths of the `?` of ternaries whose `:` has not been seen.
    var ternaries: [Int] = []
    // Whether the last `:` printed was a ternary's.
    var ternaryColon = false
    // The last token of the previous line with code on it.
    var previousLast = -1
    // Lines that hold only comments, waiting for the next line of code to
    // decide their indentation. A line is a range of items.
    var pending: [Range<Int>] = []

    init(_ src: [Character], _ shapes: [TokenShape], _ items: [FormatItem], _ generic: [Bool]) {
        self.src = src
        self.shapes = shapes
        self.items = items
        self.generic = generic
    }

    func isComment(_ i: Int) -> Bool {
        return items[i].token < 0
    }

    // The token of item `i`; nothing is true of a comment.
    func shape(_ i: Int) -> TokenShape {
        return isComment(i) ? TokenShape() : shapes[items[i].token]
    }

    func print() -> [Character] {
        var start = 0
        var number = 0
        while start < items.count {
            var end = start + 1
            var hasCode = !isComment(start)
            while end < items.count && items[end].newlines == 0 {
                hasCode = hasCode || !isComment(end)
                end += 1
            }
            if hasCode {
                printLine(number, start..<end)
            } else {
                pending.append(start..<end)
            }
            start = end
            number += 1
        }
        let indent = indentation(stack.count)
        for line in pending {
            emit(line, indent)
        }
        if !out.isEmpty {
            out.append("\n")
        }
        return out
    }

    // The indentation inside the first `depth` open brackets.
    func indentation(_ depth: Int) -> Int {
        var n = 0
        var last = -1
        for i in 0..<depth where stack[i].line != last {
            n += 1
            last = stack[i].line
        }
        return n
    }

    func printLine(_ number: Int, _ line: Range<Int>) {
        let first = shape(line.lowerBound)
        var closers = 0
        while line.lowerBound + closers < line.upperBound && shape(line.lowerBound + closers).closes {
            closers += 1
        }
        let depth = max(stack.count - closers, 0)
        var indent = indentation(depth)
        if (first.spelling == "case" || first.spelling == "default") && depth > 0 && stack[depth - 1].isSwitch {
            indent -= 1
        }
        var continues = false
        if previousLast >= 0 {
            let last = shapes[previousLast]
            // `prefix operator √` ends there.
            let declares = previousLast > 0 && shapes[previousLast - 1].isName && shapes[previousLast - 1].introduces
            continues = last.spelling == "," ? stack.last?.isBrace ?? true : last.spaced && !declares
        }
        // A line that starts with `.member` or a binary operator continues
        // the one before.
        // So does one that starts with the `?` or the `:` of a choice.
        var isChoice = false
        if first.spelling == "?" {
            ternaries.append(stack.count)
            isChoice = true
        } else if first.spelling == ":" && ternaries.last == stack.count {
            _ = ternaries.popLast()
            ternaryColon = true
            isChoice = true
        }
        if closers == 0 && (first.spelling == "." || isChoice || isBinary(line, line.lowerBound) || continues) {
            indent += 1
        }
        let commentIndent = closers > 0 ? indentation(stack.count) : indent
        for comment in pending {
            emit(comment, commentIndent)
        }
        pending = []
        emit(line, indent)
        for i in line where !isComment(i) {
            previousLast = items[i].token
            let t = shapes[previousLast]
            if t.spelling == "switch" {
                switchAt = stack.count
            } else if t.opens {
                let isBrace = t.spelling == "{"
                let isSwitch = isBrace && switchAt == stack.count
                if isSwitch {
                    switchAt = -1
                }
                stack.append(OpenBracket(line: number, isSwitch: isSwitch, isBrace: isBrace))
            } else if t.closes {
                _ = stack.popLast()
                let depth = stack.count
                ternaries = ternaries.filter { $0 <= depth }
            }
        }
    }

    // Prints one line at the given indentation.
    func emit(_ line: Range<Int>, _ indent: Int) {
        if !out.isEmpty {
            out.append("\n")
            if items[line.lowerBound].newlines > 1 {
                out.append("\n")
            }
        }
        for _ in 0..<(4 * indent) {
            out.append(" ")
        }
        // The stack itself is updated once the line is printed.
        var depth = stack.count
        for i in line {
            if i > line.lowerBound && needsSpace(line, i, depth) {
                out.append(" ")
            }
            for k in items[i].start..<items[i].end {
                out.append(src[k])
            }
            let t = shape(i)
            if t.opens {
                depth += 1
            } else if t.closes {
                depth = max(depth - 1, 0)
            }
        }
    }

    // Whether item `i` is the name of an operator being declared, or of its
    // function.
    func namesOperator(_ line: Range<Int>, _ i: Int) -> Bool {
        return i > line.lowerBound && shape(i).isOperator && shape(i - 1).introduces
    }

    // Whether item `i` is a binary operator, by Swift's rule: operands touch
    // it on both sides or on neither.
    func isBinary(_ line: Range<Int>, _ i: Int) -> Bool {
        let t = shape(i)
        if t.spelling == "<" || t.spelling == ">" || t.spelling == ">>" {
            if generic[items[i].token] {
                return false
            }
        } else if !t.spaced || namesOperator(line, i) {
            return false
        }
        func separates(_ t: TokenShape) -> Bool {
            return t.spelling == "," || t.spelling == ";" || t.spelling == ":"
        }
        var left = false
        if i > line.lowerBound && !items[i].space && !isComment(i - 1) {
            let before = shape(i - 1)
            left = !before.opens && !separates(before) && !(before.spelling == "<" && generic[items[i - 1].token])
        }
        var right = false
        if i + 1 < line.upperBound && !items[i + 1].space && !isComment(i + 1) {
            let after = shape(i + 1)
            right = !after.closes && !separates(after)
            // `a??.b` looks into an optional in an optional.
            if t.spelling == "??" && left && (after.spelling == "." || after.spelling == "[") {
                return false
            }
        }
        return left == right
    }

    // Whether to print a space between items `i - 1` and `i`. `depth` is the
    // bracket depth before `i`.
    func needsSpace(_ line: Range<Int>, _ i: Int, _ depth: Int) -> Bool {
        let original = items[i].space
        if isComment(i) {
            return true
        }
        if isComment(i - 1) {
            return original
        }
        let left = shape(i - 1)
        let right = shape(i)
        let a = left.spelling
        let b = right.spelling
        if b == "?" && original {
            ternaries.append(depth)
        }
        var endsTernary = false
        if b == ":" && ternaries.last == depth {
            _ = ternaries.popLast()
            endsTernary = true
        }
        if left.isName && left.introduces && right.isOperator {
            return true
        }
        if namesOperator(line, i - 1) && (b == ":" || b == "(" || b == "<") {
            return original
        }
        if a == "(" || a == "[" || b == ")" || b == "]" || b == "," || b == ";" {
            return false
        }
        if a == "," || a == ";" {
            return true
        }
        if left.isTry {
            return original
        }
        if isBinary(line, i - 1) || isBinary(line, i) || b == "{" {
            return true
        }
        if (a == ")" || a == "]") && (right.isName || b == "in" || b == "where") {
            // `() throws`, `(a) in`, `[T] where`
            return true
        }
        if a == "<" || a == ">" || a == "?" || a == "!" || b == "<" || b == ">" {
            return original
        }
        if (b == "(" || b == "?" || b == "!") && left.endsOperand {
            return original
        }
        if b == ":" {
            ternaryColon = endsTernary
            return endsTernary
        }
        if a == ":" {
            if ternaryColon {
                return true
            }
            // `f(_:x:)`: an argument label list.
            let isLabel = right.isName || b == "_"
            let selector = !original && isLabel && i + 1 < line.upperBound && shape(i + 1).spelling == ":"
                && !items[i + 1].space
            return !selector
        }
        if a == "." || a == "\\" {
            return false
        }
        if b == "." {
            return original
        }
        if a == "{" {
            return b != "}"
        }
        return b == "}" || original
    }
}

func sameToken(_ a: Tok, _ b: Tok) -> Bool {
    switch (a, b) {
    case (.ident(let x), .ident(let y)):
        return x == y
    case (.int(let x), .int(let y)):
        return x == y
    case (.float(let x), .float(let y)):
        return x == y
    case (.punct(let x), .punct(let y)):
        return x == y
    case (.regex(let x, _), .regex(let y, _)):
        return x == y
    case (.str(let x), .str(let y)):
        if x.count != y.count {
            return false
        }
        for i in 0..<x.count {
            switch (x[i], y[i]) {
            case (.lit(let s), .lit(let t)):
                if s != t {
                    return false
                }
            case (.interp(let s), .interp(let t)):
                if s.count != t.count {
                    return false
                }
                for k in 0..<s.count {
                    if !sameToken(s[k].tok, t[k].tok) || s[k].newlineBefore != t[k].newlineBefore {
                        return false
                    }
                }
            default:
                return false
            }
        }
        return true
    case (.custom(let f, let x), .custom(let g, let y)):
        return f == g && x == y
    case (.eof, .eof):
        return true
    default:
        return false
    }
}

// Formats Swift source text.
func formatSource(_ src: [Character]) throws -> [Character] {
    var lexer = Lexer(src: src, end: src.count, pos: 0, inner: false, operators: DeclaredOperators(src))
    let tokens = try lexer.run()
    let shapes = tokens.map { tokenShape($0) }
    let items = formatItems(src, tokens)
    let generic = genericBrackets(tokens, shapes)
    let out = SourcePrinter(src, shapes, items, generic).print()

    // Check that it holds the same tokens, line breaks, comments and
    // meaningful spacing.
    func failure(_ why: String) -> LexError {
        return LexError(message: "internal error: the formatter would change the program (\(why))", at: 0, end: 0)
    }
    var again = Lexer(src: out, end: out.count, pos: 0, inner: false, operators: DeclaredOperators(out))
    guard let new = try? again.run() else {
        throw failure("it no longer lexes")
    }
    if new.count != tokens.count {
        throw failure("token count")
    }
    for k in 0..<new.count {
        let a = tokens[k]
        let b = new[k]
        if !sameToken(a.tok, b.tok) || a.newlineBefore != b.newlineBefore {
            throw failure("tokens")
        }
        if k == 0 || a.spaceBefore == b.spaceBefore {
            continue
        }
        let s = shapes[k].spelling
        let isCall = (s == "(" || s == "?" || s == "!") && shapes[k - 1].endsOperand
        if isCall || (s == "<" && generic[k]) || shapes[k - 1].isTry {
            throw failure("spacing")
        }
    }
    let comments = items.filter { $0.token < 0 }
    let kept = formatItems(out, new).filter { $0.token < 0 }
    if comments.count != kept.count {
        throw failure("comments")
    }
    for i in 0..<comments.count {
        if String(src[comments[i].start..<comments[i].end]) != String(out[kept[i].start..<kept[i].end]) {
            throw failure("comments")
        }
    }
    return out
}

// The `.swift` files that `paths` name, or those of the package here if
// there are none.
func filesToFormat(_ paths: [String]) throws -> [String] {
    var paths = paths
    if paths.isEmpty {
        if !FileManager.default.fileExists(atPath: manifestName) {
            throw UsageError(message: "no input files, and no \(manifestName) here")
        }
        paths = ["Sources", "Tests"].filter { isDirectory($0) }
    }
    var files: [String] = []
    for path in paths {
        if isDirectory(path) {
            // Files in `.` are listed as `./a.swift`.
            files += try swiftFiles(path == "." ? "./" : path)
        } else {
            files.append(path)
        }
    }
    return sortedPaths(files)
}

// `tinyswift fmt [--check] [paths...]`. `args` starts with `fmt`. Returns
// the exit code.
func formatCommand(_ args: [String]) throws -> Int32 {
    let check = args.contains("--check")
    let paths = Array(args[1...]).filter { $0 != "--check" }
    if let bad = paths.first(where: { $0.hasPrefix("-") && $0 != "-" }) {
        throw UsageError(message: "unknown option '\(bad)'")
    }
    var code: Int32 = 0
    for path in try filesToFormat(paths) {
        let isInput = path == "-"
        let name = isInput ? "<stdin>" : path
        guard let text = isInput ? validText(readAll(0)) : try readText(path) else {
            throw UsageError(message: "cannot read '\(name)': \(invalidText)")
        }
        var formatted = ""
        do {
            formatted = String(try formatSource(sourceCharacters(text)))
        } catch let e as LexError {
            let sources = Sources()
            sources.add(name, text)
            printError(sources.render(Diagnostic(e.message, at: e.at, end: e.end, notes: e.notes)))
            code = 1
            continue
        }
        if isInput {
            print(formatted, terminator: "")
        } else if formatted != text {
            if check {
                print(name)
                code = 1
            } else if !writeBytes(path, Array(formatted.utf8)) {
                throw UsageError(message: "cannot write '\(name)': \(systemError())")
            }
        }
    }
    return code
}
