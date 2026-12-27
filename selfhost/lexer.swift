// The tinyswift lexer, ported from src/lexer.rs to tinyswift itself: the
// first step of the self-hosting study (see README.md here).
// `lexdump/main.swift` prints one line per token of a file;
// `tests/selfhost.rs` checks the output against the Rust lexer's on every
// test program.

enum Tok {
    case ident(String)
    case int(String)
    case float(String)
    case str([Part])
    case punct(String)
    case eof
}

enum Part {
    case lit(String)
    case interp([Token])
}

struct Token {
    let tok: Tok
    let newlineBefore: Bool
    let spaceBefore: Bool
    // Where it starts: an index into the source's characters.
    var at = noPlace
    // Whether `@MainActor` marks what it starts or names (see
    // `mainActorMarks`).
    var mainActor = false
}

// The position of what the compiler made up, or took from its library.
let noPlace = -1

struct LexError: Error {
    let message: String
    let at: Int
    // Where the text at fault ends.
    var end = noPlace
}

// The characters of a file, each a single Unicode scalar: in a String,
// "\r\n" is one Character.
func sourceCharacters(_ text: String) -> [Character] {
    var out: [Character] = []
    for u in text.unicodeScalars {
        out.append(Character(u))
    }
    return out
}

// The line and column of the character at `at`, counted from 1 as the
// compiler does (in Unicode scalars), in the file whose text starts at
// `start` in `src`.
func lineColumn(_ src: [Character], _ start: Int, _ at: Int) -> (Int, Int) {
    var line = 1
    var column = 1
    for i in start..<at {
        // A "\r\n" is one Character.
        if src[i] == "\n" || src[i] == "\r\n" {
            line += 1
            column = 1
        } else {
            column += String(src[i]).unicodeScalars.count
        }
    }
    return (line, column)
}

// Token tables.
enum Syntax {
    static let keywords: [String] = [
        "func", "let", "var", "if", "else", "while", "for", "in", "return", "break", "continue", "true", "false", "_",
        "struct", "self", "mutating", "guard", "repeat", "init", "enum", "case", "switch", "default", "where", "nil",
    ]

    // Bitwise, shift and wrapping operators, longest first; they may be
    // followed by '=' (compound assignment).
    static let assignableOps: [String] = ["&<<", "&>>", "<<", ">>", "&+", "&-", "&*", "&", "|", "^"]

    // The other punctuation, longest first.
    static let puncts: [String] = [
        "...", "..<", "->", "+=", "-=", "*=", "/=", "%=", "==", "!=", "<=", ">=", "&&", "??", "||", "&", "?", ".", "(",
        ")", "{", "}", "[", "]", ",", ":", ";", "=", "+", "-", "*", "/", "%", "<", ">", "!",
    ]
}

func isDigit(_ c: Character) -> Bool {
    return c >= "0" && c <= "9"
}

func isAlpha(_ c: Character) -> Bool {
    return (c >= "a" && c <= "z") || (c >= "A" && c <= "Z")
}

func isIdentChar(_ c: Character) -> Bool {
    return isAlpha(c) || isDigit(c) || c == "_" || c.asciiValue == nil
}

func isHexDigit(_ c: Character) -> Bool {
    return isDigit(c) || (c >= "a" && c <= "f") || (c >= "A" && c <= "F")
}

// The value of the integer literal `text`, which may have a prefix (`0x`,
// `0o`, `0b`) and underscores; nil if it is malformed or too large.
func integerLiteral(_ text: String) -> UInt64? {
    let chars = Array(text)
    var radix: UInt64 = 10
    var i = 0
    if chars.count > 1 && chars[0] == "0" {
        switch chars[1] {
        case "x":
            radix = 16
        case "o":
            radix = 8
        case "b":
            radix = 2
        default:
            break
        }
        i = radix == 10 ? 0 : 2
    }
    var value: UInt64 = 0
    var digits = 0
    while i < chars.count {
        if chars[i] != "_" {
            guard let d = Int(String(chars[i]), radix: Int(radix)) else {
                return nil
            }
            let digit = UInt64(d)
            if value > (UInt64.max - digit) / radix {
                return nil
            }
            value = value * radix + digit
            digits += 1
        }
        i += 1
    }
    return digits == 0 ? nil : value
}

struct Lexer {
    let src: [Character]
    // Where the text ends (an interpolation's lexer stops at its ')').
    let end: Int
    var pos: Int
    // An interpolation's lexer (which, like the Rust one, neither marks
    // its first token as starting a line nor reads tuple indexes).
    let inner: Bool
    // The library's text: its tokens have no position in the program.
    var library = false
    // Where each token that `run` returns ends.
    var ends: [Int] = []

    func peek(_ n: Int) -> Character {
        return pos + n < end ? src[pos + n] : "\0"
    }

    func place(_ at: Int) -> Int {
        return library ? noPlace : at
    }

    func error(_ message: String, _ start: Int) -> LexError {
        return LexError(message: message, at: start, end: max(min(pos, end), start + 1))
    }

    func text(_ from: Int, _ to: Int) -> String {
        var s = ""
        for i in from..<to {
            s.append(src[i])
        }
        return s
    }

    func startsWith(_ s: String) -> Bool {
        var i = pos
        for c in s {
            if i >= end || src[i] != c {
                return false
            }
            i += 1
        }
        return true
    }

    // Skips whitespace and comments; returns whether a newline was seen.
    mutating func skipTrivia() throws -> Bool {
        var newline = false
        while true {
            let c = peek(0)
            if c == "\n" {
                newline = true
                pos += 1
            } else if c == " " || c == "\t" || c == "\r" {
                pos += 1
            } else if c == "/" && peek(1) == "/" {
                while pos < end && peek(0) != "\n" {
                    pos += 1
                }
            } else if c == "/" && peek(1) == "*" {
                // Swift block comments nest.
                let start = pos
                pos += 2
                var depth = 1
                while depth > 0 {
                    if pos >= end {
                        throw error("unterminated '/*' comment", start)
                    }
                    if peek(0) == "/" && peek(1) == "*" {
                        depth += 1
                        pos += 2
                    } else if peek(0) == "*" && peek(1) == "/" {
                        depth -= 1
                        pos += 2
                    } else {
                        if peek(0) == "\n" {
                            newline = true
                        }
                        pos += 1
                    }
                }
            } else {
                return newline
            }
        }
    }

    mutating func run() throws -> [Token] {
        var out: [Token] = []
        var afterDot = false
        while true {
            let before = pos
            let newline = try skipTrivia() || (out.isEmpty && !inner)
            let space = pos != before || out.isEmpty
            if pos >= end {
                out.append(Token(tok: .eof, newlineBefore: true, spaceBefore: true, at: place(pos)))
                ends.append(pos)
                return out
            }
            let start = pos
            var tok: Tok = .eof
            if afterDot && !inner && isDigit(peek(0)) {
                // `t.0`: after a '.', digits are a tuple index.
                while isDigit(peek(0)) {
                    pos += 1
                }
                tok = .int(text(start, pos))
            } else {
                tok = try next(start)
            }
            switch tok {
            case .punct(let p):
                afterDot = p == "."
            default:
                afterDot = false
            }
            out.append(Token(tok: tok, newlineBefore: newline, spaceBefore: space, at: place(start)))
            ends.append(pos)
        }
    }

    mutating func next(_ start: Int) throws -> Tok {
        let c = peek(0)
        if isAlpha(c) || c == "_" || c.asciiValue == nil {
            while pos < end && isIdentChar(peek(0)) {
                pos += 1
            }
            let word = text(start, pos)
            return Syntax.keywords.contains(word) ? .punct(word) : .ident(word)
        }
        // `$0`, `@escaping` and `#expect`.
        let next = peek(1)
        if (c == "$" && isDigit(next)) || (c == "@" && (isAlpha(next) || next == "_")) || (c == "#" && isAlpha(next)) {
            pos += 1
            while isAlpha(peek(0)) || isDigit(peek(0)) || peek(0) == "_" {
                pos += 1
            }
            return .ident(text(start, pos))
        }
        if c == "`" {
            pos += 1
            let s = pos
            while pos < end && peek(0) != "`" && peek(0) != "\n" {
                pos += 1
            }
            if peek(0) != "`" || pos == s {
                throw error("malformed escaped identifier", start)
            }
            pos += 1
            return .ident(text(s, pos - 1))
        }
        if isDigit(c) {
            return try number(start)
        }
        if c == "\"" {
            return try string(start)
        }
        if c == "~" {
            pos += 1
            return .punct("~")
        }
        for op in ["===", "!=="] {
            if startsWith(op) {
                pos += 3
                return .punct(op)
            }
        }
        if !startsWith("&&") && !startsWith("||") {
            for op in Syntax.assignableOps {
                if startsWith(op) {
                    pos += op.count
                    if peek(0) == "=" {
                        pos += 1
                        return .punct(op + "=")
                    }
                    return .punct(op)
                }
            }
        }
        for p in Syntax.puncts {
            if startsWith(p) {
                pos += p.count
                return .punct(p)
            }
        }
        pos += 1
        throw error("unexpected character '\(c)'", start)
    }

    mutating func number(_ start: Int) throws -> Tok {
        if peek(0) == "0" && peek(1) == "x", let end = hexFloatEnd() {
            pos = end
            if isAlpha(peek(0)) || isDigit(peek(0)) {
                throw error("invalid character in numeric literal", start)
            }
            return .float(text(start, pos))
        }
        if peek(0) == "0" && (peek(1) == "x" || peek(1) == "o" || peek(1) == "b") {
            pos += 2
            while isAlpha(peek(0)) || isDigit(peek(0)) || peek(0) == "_" {
                pos += 1
            }
            if integerLiteral(text(start, pos)) == nil {
                throw error("invalid integer literal", start)
            }
            return .int(text(start, pos))
        }
        while isDigit(peek(0)) || peek(0) == "_" {
            pos += 1
        }
        var isFloat = false
        // A '.' followed by a digit is a fraction; `1..<3` is a range.
        if peek(0) == "." && isDigit(peek(1)) {
            isFloat = true
            pos += 1
            while isDigit(peek(0)) || peek(0) == "_" {
                pos += 1
            }
        }
        if peek(0) == "e" || peek(0) == "E" {
            let save = pos
            pos += 1
            if peek(0) == "+" || peek(0) == "-" {
                pos += 1
            }
            if isDigit(peek(0)) {
                isFloat = true
                while isDigit(peek(0)) {
                    pos += 1
                }
            } else {
                pos = save
            }
        }
        if isAlpha(peek(0)) {
            while isAlpha(peek(0)) || isDigit(peek(0)) {
                pos += 1
            }
            throw error("invalid character in numeric literal", start)
        }
        if isFloat {
            return .float(text(start, pos))
        }
        if integerLiteral(text(start, pos)) == nil {
            throw error("integer literal is too large", start)
        }
        return .int(text(start, pos))
    }

    // Where a hexadecimal float (`0x1.8p3`, which needs the exponent)
    // starting here ends, if this is one.
    func hexFloatEnd() -> Int? {
        var i = 2
        while isHexDigit(peek(i)) || peek(i) == "_" {
            i += 1
        }
        if i == 2 {
            return nil
        }
        if peek(i) == "." && isHexDigit(peek(i + 1)) {
            i += 1
            while isHexDigit(peek(i)) || peek(i) == "_" {
                i += 1
            }
        }
        if peek(i) != "p" && peek(i) != "P" {
            return nil
        }
        i += 1
        if peek(i) == "+" || peek(i) == "-" {
            i += 1
        }
        if !isDigit(peek(i)) {
            return nil
        }
        while isDigit(peek(i)) || peek(i) == "_" {
            i += 1
        }
        return pos + i
    }

    mutating func string(_ start: Int) throws -> Tok {
        pos += 1
        var parts: [Part] = []
        var cur = ""
        while true {
            if pos >= end || peek(0) == "\n" {
                throw error("unterminated string literal", start)
            }
            let c = peek(0)
            if c == "\"" {
                pos += 1
                break
            }
            if c != "\\" {
                cur.append(c)
                pos += 1
                continue
            }
            let escStart = pos
            let e = peek(1)
            pos += 2
            if e == "n" {
                cur.append("\n")
            } else if e == "t" {
                cur.append("\t")
            } else if e == "r" {
                cur.append("\r")
            } else if e == "0" {
                cur.append("\0")
            } else if e == "\\" || e == "\"" || e == "'" {
                cur.append(e)
            } else if e == "(" {
                if !cur.isEmpty {
                    parts.append(.lit(cur))
                    cur = ""
                }
                let close = try interpolationEnd(escStart)
                var sub = Lexer(src: src, end: close, pos: pos, inner: true, library: library)
                parts.append(.interp(try sub.run()))
                pos = close + 1
            } else if e == "u" && peek(0) == "{" {
                pos += 1
                let s = pos
                while isHexDigit(peek(0)) {
                    pos += 1
                }
                let digits = text(s, pos)
                guard peek(0) == "}", let v = Int(digits, radix: 16), let scalar = Unicode.Scalar(v) else {
                    throw error("invalid unicode scalar escape", escStart)
                }
                pos += 1
                cur.append(Character(scalar))
            } else {
                throw error("invalid escape sequence in literal", escStart)
            }
        }
        if !cur.isEmpty || parts.isEmpty {
            parts.append(.lit(cur))
        }
        return .str(parts)
    }

    // The ')' that closes an interpolation, past nested parentheses and
    // strings.
    func interpolationEnd(_ escStart: Int) throws -> Int {
        var depth = 1
        var i = pos
        var inString = false
        while i < end && src[i] != "\n" {
            let c = src[i]
            if inString {
                if c == "\\" {
                    i += 1
                } else if c == "\"" {
                    inString = false
                }
            } else if c == "\"" {
                inString = true
            } else if c == "(" {
                depth += 1
            } else if c == ")" {
                depth -= 1
                if depth == 0 {
                    return i
                }
            }
            i += 1
        }
        throw error("unterminated string interpolation", escStart)
    }
}

// One line per token: its flags (newline before, space before), kind and
// text; string parts follow, interpolations indented.
func dump(_ tokens: [Token], _ indent: String) {
    for t in tokens {
        let flags = (t.newlineBefore ? "n" : "-") + (t.spaceBefore ? "s" : "-")
        switch t.tok {
        case .ident(let n):
            print(indent + flags + " ident " + n)
        case .int(let v):
            print(indent + flags + " int " + v)
        case .float(let v):
            print(indent + flags + " float " + v)
        case .punct(let p):
            print(indent + flags + " punct " + p)
        case .eof:
            print(indent + flags + " eof")
        case .str(let parts):
            print(indent + flags + " str")
            for part in parts {
                switch part {
                case .lit(let s):
                    print(indent + "  lit " + escaped(s))
                case .interp(let inner):
                    print(indent + "  interp")
                    dump(inner, indent + "    ")
                }
            }
        }
    }
}

func escaped(_ s: String) -> String {
    var out = ""
    for c in s {
        if c == "\r\n" {
            // One Character (a grapheme cluster), unlike in Rust.
            out += "\\r\\n"
        } else if c == "\n" {
            out += "\\n"
        } else if c == "\t" {
            out += "\\t"
        } else if c == "\r" {
            out += "\\r"
        } else if c == "\0" {
            out += "\\0"
        } else {
            out.append(c)
        }
    }
    return out
}
