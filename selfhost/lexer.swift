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
    // The pattern of a regular expression, and whether it has several lines.
    case regex(String, Bool)
    case punct(String)
    // An operator that the program declares, or the name of an operator
    // function.
    case custom(Fix, String)
    case eof
}

// Where an operator stands.
enum Fix {
    case prefix, infix, postfix

    var word: String {
        switch self {
        case .prefix:
            return "prefix"
        case .infix:
            return "infix"
        case .postfix:
            return "postfix"
        }
    }

    static func named(_ word: String) -> Fix? {
        return word == "prefix" ? .prefix : word == "infix" ? .infix : word == "postfix" ? .postfix : nil
    }

    // The name of the function for the operator `op`.
    func function(_ op: String) -> String {
        return self == .infix ? op : word + " " + op
    }
}

enum Part {
    case lit(String)
    case interp([Token])
}

struct Token {
    let tok: Tok
    var newlineBefore: Bool
    let spaceBefore: Bool
    // Where it starts: an index into the source's characters.
    var at = noPlace
    // Where it ends.
    var end = noPlace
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
    var notes: [String] = []
}

// What a multi-line string literal looks like: where its text ends (at the
// line break before the closing quotes), where the literal ends, and how
// much indentation (that of the closing quotes) its lines have in front of
// the text.
struct MultilineText {
    let textEnd: Int
    let end: Int
    let indent: Int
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
        ")", "{", "}", "[", "]", ",", ":", ";", "=", "+", "-", "*", "/", "%", "<", ">", "!", "\\",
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

func withoutUnderscores(_ text: String) -> String {
    var out = ""
    for c in text where c != "_" {
        out.append(c)
    }
    return out
}

// The decimal digits of an integer literal too big for `Int`, or nil.
func bigValue(_ text: String) -> String? {
    var chars = Array(withoutUnderscores(text))
    var radix = 10
    if chars.count > 2 && chars[0] == "0" && (chars[1] == "x" || chars[1] == "b" || chars[1] == "o") {
        radix = chars[1] == "x" ? 16 : chars[1] == "b" ? 2 : 8
        chars = Array(chars[2...])
    }
    // Little-endian decimal digits.
    var dec: [Int] = [0]
    for c in chars {
        guard let d = Int(String(c), radix: radix) else {
            return nil
        }
        var carry = d
        for k in 0..<dec.count {
            let v = dec[k] * radix + carry
            dec[k] = v % 10
            carry = v / 10
        }
        while carry > 0 {
            dec.append(carry % 10)
            carry /= 10
        }
    }
    var out = ""
    var k = dec.count - 1
    while k >= 0 {
        out += String(dec[k])
        k -= 1
    }
    return out
}

// Whether `text` is an integer literal that fits in 127 bits.
func isLiteralNumber(_ text: String) -> Bool {
    if integerLiteral(text) != nil {
        return true
    }
    let most = "170141183460469231731687303715884105727"
    guard let v = bigValue(text) else {
        return false
    }
    return v.count < most.count || v.count == most.count && v <= most
}

// The decimal text of the integer literal `text`.
func literalDecimal(_ text: String) -> String {
    if let v = integerLiteral(text) {
        return String(v)
    }
    return bigValue(text) ?? "0"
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

// The operators that have tokens of their own, or mean something else.
let infixOperators = [
    "+", "-", "*", "/", "%", "==", "!=", "<", ">", "<=", ">=", "&&", "||", "??", "..<", "...", "&", "|", "^", "<<",
    ">>", "&+", "&-", "&*", "&<<", "&>>", "===", "!==", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "<<=", ">>=",
    "&+=", "&-=", "&*=", "=", "->",
]
let prefixOperators = ["+", "-", "!", "~", "&", "..<", "...", "."]
let postfixOperators = ["!", "?", "...", "."]

func knownOperators(_ fix: Fix) -> [String] {
    switch fix {
    case .prefix:
        return prefixOperators
    case .infix:
        return infixOperators
    case .postfix:
        return postfixOperators
    }
}

// The operators of patterns and of the vectors in `simd.swift`, next to `.!`,
// and their groups.
let libraryOperators = [
    "~=": 4, ".<": 4, ".<=": 4, ".>": 4, ".>=": 4, ".==": 4, ".!=": 4, ".&": 9, ".|": 8, ".^": 8, ".&=": 0, ".|=": 0, ".^=": 0,
]

// The operators that the lexer does not know by itself: how they are
// written, by `Fix.word` and name.
struct DeclaredOperators {
    var all: [String: Bool] = [:]

    init() {}

    // Looks for `infix operator +++` and the like in `src`.
    init(_ src: [Character]) {
        let word = Array("operator")
        let afterDot = Array("<>=!&|^")
        for i in 0..<src.count {
            // Swift declares this one.
            if src[i] == "~" && i + 1 < src.count && src[i + 1] == "=" {
                all["infix ~="] = true
            }
            if src[i] == "." && i > 0 && src[i - 1] != "." && i + 1 < src.count
                && afterDot.contains(where: { $0 == src[i + 1] }) && all["prefix .!"] == nil
            {
                all["prefix .!"] = true
                for op in libraryOperators.keys {
                    all["infix " + op] = true
                }
            }
            if src[i] != "o" || i + word.count >= src.count {
                continue
            }
            var same = true
            for k in 0..<word.count where src[i + k] != word[k] {
                same = false
                break
            }
            if !same {
                continue
            }
            var from = i
            while from > 0 && (src[from - 1] == " " || src[from - 1] == "\t") {
                from -= 1
            }
            var start = from
            while start > 0 && src[start - 1] >= "a" && src[start - 1] <= "z" {
                start -= 1
            }
            var before = ""
            for k in start..<from {
                before.append(src[k])
            }
            guard from < i, let fix = Fix.named(before) else {
                continue
            }
            var at = i + word.count
            while at < src.count && (src[at] == " " || src[at] == "\t") {
                at += 1
            }
            let op = operatorAt(src, at, src.count)
            if !op.isEmpty && !knownOperators(fix).contains(op) {
                all[fix.word + " " + op] = true
            }
        }
    }

    // The operator at `pos` in `src`, which ends at `end`, if it is a
    // declared one.
    func at(_ src: [Character], _ pos: Int, _ end: Int) -> (Fix, String)? {
        if all.isEmpty {
            return nil
        }
        let op = operatorAt(src, pos, end)
        if op.isEmpty {
            return nil
        }
        var left = false
        if pos > 0 {
            let c = src[pos - 1]
            let opens = c == "(" || c == "[" || c == "{" || c == "," || c == ";" || c == ":"
            left = !c.isWhitespace && !opens && !(c == "/" && pos > 1 && src[pos - 2] == "*")
        }
        var next = pos + op.count
        var right = false
        if next < end {
            let c = src[next]
            if c == "." {
                right = !left
            } else {
                right = c != "/" && !c.isWhitespace && !closesOperand(c) && c != "}" && c != ";" && c != ":"
            }
        }
        var fix: Fix = .infix
        if left && !right {
            fix = .postfix
        } else if right && !left {
            fix = .prefix
        }
        if all[fix.word + " " + op] == nil && !left && !right {
            // `map(√)`: the operator as a function.
            while next < end && src[next].isWhitespace {
                next += 1
            }
            if next < end && closesOperand(src[next]) {
                fix = all["prefix " + op] != nil ? .prefix : .postfix
            }
        }
        return all[fix.word + " " + op] != nil ? (fix, op) : nil
    }
}

func closesOperand(_ c: Character) -> Bool {
    return c == ")" || c == "]" || c == ","
}

func isOperatorCharacter(_ c: Character) -> Bool {
    if let a = c.asciiValue {
        return a == 47 || (a >= 60 && a <= 63) || a == 45 || a == 43 || a == 33 || a == 42 || a == 37 || a == 38
            || a == 124 || a == 94 || a == 126 || a == 46
    }
    var v = 0
    for u in c.unicodeScalars {
        v = Int(u.value)
        break
    }
    if v < 0x2016 {
        return (v >= 0xA1 && v <= 0xA7) || v == 0xA9 || v == 0xAB || v == 0xAC || v == 0xAE || v == 0xB0 || v == 0xB1
            || v == 0xB6 || v == 0xBB || v == 0xBF || v == 0xD7 || v == 0xF7
    }
    let ranges = [
        (0x2016, 0x2017), (0x2020, 0x2027), (0x2030, 0x203E), (0x2041, 0x2053), (0x2055, 0x205E), (0x2190, 0x23FF),
        (0x2500, 0x2775), (0x2794, 0x2BFF), (0x2E00, 0x2E7F), (0x3001, 0x3003), (0x3008, 0x3020), (0x3030, 0x3030),
    ]
    return ranges.contains { v >= $0.0 && v <= $0.1 }
}

// The operator that starts at `pos` in `src`, which ends at `end`.
func operatorAt(_ src: [Character], _ pos: Int, _ end: Int) -> String {
    var op = ""
    var i = pos
    let dots = pos < end && src[pos] == "."
    while i < end && isOperatorCharacter(src[i]) && (dots || src[i] != ".") {
        if src[i] == "/" && i + 1 < end && (src[i + 1] == "/" || src[i + 1] == "*") {
            break
        }
        op.append(src[i])
        i += 1
    }
    return op
}

// The operator that a declaration names at `pos`. In `func +<T>(...)` the
// `<` starts the generic parameters.
func declaredOperator(_ src: [Character], _ pos: Int, _ end: Int) -> String {
    let op = operatorAt(src, pos, end)
    let next = pos + op.count
    if op.count > 1 && op.hasSuffix("<") && next < end && (src[next].isLetter || src[next] == "_") {
        return String(op.dropLast())
    }
    return op
}

// Whether `name` is an operator's function.
func isOperator(_ name: String) -> Bool {
    var some = false
    for c in operatorSymbol(name) {
        if !isOperatorCharacter(c) {
            return false
        }
        some = true
    }
    return some
}

// The operator as written, without `prefix` or `postfix`.
func operatorSymbol(_ name: String) -> String {
    if name.hasPrefix("prefix ") {
        return String(name.dropFirst(7))
    }
    return name.hasPrefix("postfix ") ? String(name.dropFirst(8)) : name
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
    // The operators that the program declares.
    var operators = DeclaredOperators()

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
        // After `func` or `operator`, which an operator's name may follow.
        var naming = false
        while true {
            let before = pos
            let newline = try skipTrivia() || (out.isEmpty && !inner)
            let space = pos != before || out.isEmpty
            if pos >= end {
                out.append(Token(tok: .eof, newlineBefore: true, spaceBefore: true, at: place(pos), end: place(pos)))
                return out
            }
            let start = pos
            var tok: Tok = .eof
            let name = naming ? declaredOperator(src, pos, end) : ""
            if !name.isEmpty {
                pos += name.count
                tok = .custom(.infix, name)
            } else if afterDot && !inner && isDigit(peek(0)) {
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
                naming = p == "func"
            case .ident(let n):
                afterDot = false
                naming = n == "operator"
            default:
                afterDot = false
                naming = false
            }
            out.append(Token(tok: tok, newlineBefore: newline, spaceBefore: space, at: place(start), end: place(pos)))
        }
    }

    mutating func next(_ start: Int) throws -> Tok {
        let c = peek(0)
        let declared = operators.at(src, pos, end)
        // (`0 /^/ 1` where the program declares the operator `/^/`;
        // `f(/^/)` is a regular expression all the same.)
        var divides = false
        let opened = pos > 0 && "([{,;:".contains(src[pos - 1])
        if c == "/" && !opened, let (fix, op) = declared, case .infix = fix {
            divides = op.count > 1
        }
        if !divides && (c == "/" || c == "#"), let (regexEnd, hashes) = regexEnd(src, pos, end) {
            let pattern = text(start + hashes + 1, regexEnd - hashes - 1)
            pos = regexEnd
            return .regex(pattern, hashes > 0 && pattern.contains(where: { $0.isNewline }))
        }
        if c == "#" && peek(hashes(pos)) == "/" {
            throw error("unterminated regex literal", start)
        }
        if let declared {
            let (fix, op) = declared
            pos += op.count
            return .custom(fix, op)
        }
        if isAlpha(c) || c == "_" || c.asciiValue == nil {
            while pos < end && isIdentChar(peek(0)) {
                pos += 1
            }
            let word = text(start, pos)
            // `.default`, `x.in`: any keyword is a name after a dot, but for two.
            let isMember = start > 0 && src[start - 1] == "." && (start == 1 || src[start - 2] != ".")
            if isMember && word != "init" && word != "self" && word != "_" {
                return .ident(word)
            }
            return Syntax.keywords.contains(word) ? .punct(word) : .ident(word)
        }
        // `$0`, `@escaping` and `#expect`.
        let next = peek(1)
        if (c == "$" && (isDigit(next) || isAlpha(next) || next == "_")) || (c == "@" && (isAlpha(next) || next == "_")) || (c == "#" && isAlpha(next)) {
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
        if c == "\"" || (c == "#" && peek(hashes(pos)) == "\"") {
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
            if !isLiteralNumber(text(start, pos)) {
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
        if !isLiteralNumber(text(start, pos)) {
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
        // `#"..."#`: escapes and the closing quotes need as many `#`.
        let hashes = hashes(start)
        pos += hashes
        let multiline = opensMultiline(pos, hashes)
        var lines = MultilineText(textEnd: end, end: end, indent: 0)
        if multiline {
            lines = try multilineText(start, hashes)
            pos += 3
            lineBreak(lines.indent)
        } else {
            pos += 1
        }
        var parts: [Part] = []
        var cur = ""
        while true {
            if multiline {
                if pos >= lines.textEnd {
                    pos = lines.end
                    break
                }
                if isLineBreak(peek(0)) {
                    lineBreak(lines.indent)
                    cur.append("\n")
                    continue
                }
            } else if pos >= end || peek(0) == "\n" {
                throw error("unterminated string literal", start)
            }
            let c = peek(0)
            let escapes = c == "\\" || (c == "\"" && !multiline)
            if !escapes || self.hashes(pos + 1) < hashes {
                cur.append(c)
                pos += 1
                continue
            }
            let escStart = pos
            pos += 1 + hashes
            if c == "\"" {
                break
            }
            if hashes > 0 {
                try noMoreHashes("delimited escape")
            }
            let e = peek(0)
            pos += 1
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
                let close = try closingParen(escStart, multiline)
                var sub = Lexer(src: src, end: close, pos: pos, inner: true, library: library, operators: operators)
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
            } else if multiline, let lineEnd = escapedLineBreak(escStart + hashes) {
                pos = lineEnd
                lineBreak(lines.indent)
            } else {
                throw error("invalid escape sequence in literal", escStart)
            }
        }
        if hashes > 0 {
            try noMoreHashes("closing delimiter")
        }
        if !cur.isEmpty || parts.isEmpty {
            parts.append(.lit(cur))
        }
        return .str(parts)
    }

    // How many `#` are at `i`.
    func hashes(_ i: Int) -> Int {
        var n = 0
        while i + n < end && src[i + n] == "#" {
            n += 1
        }
        return n
    }

    // Reports `#`s after those that `what` needs.
    mutating func noMoreHashes(_ what: String) throws {
        let start = pos
        pos += hashes(start)
        if pos > start {
            throw error("too many '#' characters in \(what)", start)
        }
    }

    // Whether the quote at `at`, after `hashes` times `#`, starts a
    // multi-line literal. `#"""#` is one line: a quote in quotes.
    func opensMultiline(_ at: Int, _ hashes: Int) -> Bool {
        if !threeQuotes(at) {
            return false
        }
        var i = at + 2
        while hashes > 0 && i < end && !isLineBreak(src[i]) {
            if src[i] == "\"" && self.hashes(i + 1) >= hashes {
                return false
            }
            i += 1
        }
        return true
    }

    func isLineBreak(_ c: Character) -> Bool {
        return c == "\n" || c == "\r"
    }

    func isBlank(_ c: Character) -> Bool {
        return c == " " || c == "\t"
    }

    func threeQuotes(_ i: Int) -> Bool {
        return i + 2 < end && src[i] == "\"" && src[i + 1] == "\"" && src[i + 2] == "\""
    }

    // The ')' that closes an interpolation, past nested parentheses and
    // strings.
    func closingParen(_ escStart: Int, _ multiline: Bool) throws -> Int {
        guard let close = interpolationEnd(pos, multiline) else {
            throw error("unterminated string interpolation", escStart)
        }
        return close
    }

    // The ')' that closes the interpolation whose expression starts at
    // `start`, which can only be on another line in a multi-line literal.
    func interpolationEnd(_ start: Int, _ multiline: Bool) -> Int? {
        var depth = 1
        var i = start
        while i < end {
            let c = src[i]
            let next: Character = i + 1 < end ? src[i + 1] : "\0"
            if c == "\n" && !multiline {
                return nil
            } else if c == "\"" {
                guard let after = stringEnd(i, 0) else {
                    return nil
                }
                i = after
                continue
            } else if c == "#" {
                let hashes = hashes(i)
                i += hashes
                if i < end && src[i] == "\"" {
                    guard let after = stringEnd(i, hashes) else {
                        return nil
                    }
                    i = after
                }
                continue
            } else if c == "(" {
                depth += 1
            } else if c == ")" {
                depth -= 1
                if depth == 0 {
                    return i
                }
            } else if multiline && c == "/" && next == "/" {
                while i < end && src[i] != "\n" {
                    i += 1
                }
                continue
            } else if multiline && c == "/" && next == "*" {
                var comment = Lexer(src: src, end: end, pos: i, inner: true)
                do {
                    _ = try comment.skipTrivia()
                } catch {
                    return nil
                }
                i = comment.pos
                continue
            }
            i += 1
        }
        return nil
    }

    // Where the string literal ends whose opening quote is at `start`,
    // after `hashes` times `#`.
    func stringEnd(_ start: Int, _ hashes: Int) -> Int? {
        let multiline = opensMultiline(start, hashes)
        let quotes = multiline ? 3 : 1
        var i = start + quotes
        while i < end {
            let c = src[i]
            if c == "\n" && !multiline {
                return nil
            } else if c == "\"" && (!multiline || threeQuotes(i)) && self.hashes(i + quotes) >= hashes {
                return i + quotes + hashes
            } else if c == "\\" && self.hashes(i + 1) >= hashes {
                i += hashes
                let next: Character = i + 1 < end ? src[i + 1] : "\0"
                if next == "(" {
                    guard let close = interpolationEnd(i + 2, multiline) else {
                        return nil
                    }
                    i = close
                } else if next != "\n" {
                    i += 1
                }
            }
            i += 1
        }
        return nil
    }

    // Finds the end and the indentation of the multi-line string literal
    // at `start`, and checks its lines. It starts with `hashes` times `#`.
    func multilineText(_ start: Int, _ hashes: Int) throws -> MultilineText {
        let first = start + hashes + 3
        guard let after = stringEnd(start + hashes, hashes) else {
            throw LexError(message: "unterminated string literal", at: start, end: first)
        }
        let close = after - hashes - 3
        if !isLineBreak(src[first]) {
            throw LexError(
                message: "multi-line string literal content must begin on a new line", at: first, end: first + 1)
        }
        var line = close
        while isBlank(src[line - 1]) {
            line -= 1
        }
        if !isLineBreak(src[line - 1]) {
            throw LexError(
                message: "multi-line string literal closing delimiter must begin on a new line", at: close, end: after)
        }
        let indent = close - line
        var last = line - 1
        if src[last] == "\n" && src[last - 1] == "\r" {
            last -= 1
        }
        // A backslash (and its `#`s) at the end of the last line, unless it
        // is escaped.
        var slash = last
        while isBlank(src[slash - 1]) {
            slash -= 1
        }
        var slashes = 0
        var escape = slash - hashes - 1
        while escape >= first && src[escape] == "\\" && self.hashes(escape + 1) >= hashes {
            slashes += 1
            escape -= hashes + 1
        }
        if slashes % 2 == 1 {
            throw LexError(
                message: "escaped newline at the last line is not allowed", at: slash - hashes - 1, end: last)
        }
        // The first lines in a row that differ from the closing quotes'
        // indentation at the same place.
        var wrong = noPlace
        var wrongSame = 0
        var count = 0
        var i = first
        while i < line - 1 {
            let next = i + 1
            if src[i] == "\n" && !isLineBreak(src[next]) {
                var same = 0
                while same < indent && src[next + same] == src[line + same] {
                    same += 1
                }
                if wrong == noPlace {
                    if same < indent {
                        wrong = next + same
                        wrongSame = same
                        count = 1
                    }
                } else if same == wrongSame {
                    count += 1
                } else {
                    break
                }
            }
            i = next
        }
        if wrong != noPlace {
            let c = src[wrong]
            let what = c == " " ? "unexpected space in" : c == "\t" ? "unexpected tab in" : "insufficient"
            let which = count == 1 ? "line" : "next \(count) lines"
            let these = count == 1 ? "this line" : "these lines"
            throw LexError(
                message: "\(what) indentation of \(which) in multi-line string literal", at: wrong, end: wrong + 1,
                notes: ["change indentation of \(these) to match closing delimiter"])
        }
        return MultilineText(textEnd: last, end: after, indent: indent)
    }

    // Skips a line break in a multi-line literal and the indentation of
    // the line after it.
    mutating func lineBreak(_ indent: Int) {
        pos += peek(0) == "\r" && peek(1) == "\n" ? 2 : 1
        if !isLineBreak(peek(0)) {
            pos += indent
        }
    }

    // The line break after the escape that ends at `at`, if only blanks
    // are between them.
    func escapedLineBreak(_ at: Int) -> Int? {
        var i = at + 1
        while i < end && isBlank(src[i]) {
            i += 1
        }
        return i < end && isLineBreak(src[i]) ? i : nil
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
        case .custom(let fix, let op):
            print(indent + flags + " operator " + fix.function(op))
        case .eof:
            print(indent + flags + " eof")
        case .regex(let pattern, let lines):
            print(indent + flags + (lines ? " regex lines " : " regex ") + escaped(pattern))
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

// Where the literal at `at` in `src` ends, and how many `#` it has, or nil if
// there is none: `/.../`, `#/.../#`.
func regexEnd(_ src: [Character], _ at: Int, _ limit: Int) -> (Int, Int)? {
    var hashes = 0
    while at + hashes < limit && src[at + hashes] == "#" {
        hashes += 1
    }
    let open = at + hashes + 1
    if open > limit || src[open - 1] != "/" {
        return nil
    }
    func isBreak(_ c: Character) -> Bool {
        return c == "\n" || c == "\r\n"
    }
    if hashes > 0 {
        var lineEnd = open
        var blank = true
        while lineEnd < limit && !isBreak(src[lineEnd]) {
            blank = blank && isRegexSpace(src[lineEnd])
            lineEnd += 1
        }
        let lines = blank && lineEnd < limit
        var i = open
        while i < (lines ? limit : lineEnd) {
            if src[i] == "\\" {
                i += 2
                continue
            }
            let end = i + 1 + hashes
            if src[i] == "/" && end <= limit {
                var closes = true
                for k in (i + 1)..<end where src[k] != "#" {
                    closes = false
                }
                if closes {
                    return (end, hashes)
                }
            }
            i += 1
        }
        return nil
    }
    // Not after an operand.
    if at > 0 && !isRegexSpace(src[at - 1]) && !"([{,;:".contains(src[at - 1]) {
        return nil
    }
    if open >= limit || isRegexSpace(src[open]) || src[open] == "/" || src[open] == "*" {
        return nil
    }
    var classes = 0
    var groups = 0
    var i = open
    while i < limit && src[i] != "/" {
        let c = src[i]
        if isBreak(c) || c == "\r" {
            return nil
        }
        if c == "\\" {
            i += 1
        } else if c == "[" {
            classes += 1
        } else if c == "]" && classes > 0 {
            classes -= 1
        } else if c == "(" && classes == 0 {
            groups += 1
        } else if c == ")" && classes == 0 {
            if groups == 0 {
                return nil
            }
            groups -= 1
        }
        i += 1
    }
    if i >= limit {
        return nil
    }
    // A comment is more likely.
    if i + 1 < limit && (src[i + 1] == "/" || src[i + 1] == "*") {
        return nil
    }
    if i - open > 1 && (src[i - 1] == " " || src[i - 1] == "\t") && src[i - 2] != "\\" {
        return nil
    }
    return (i + 1, 0)
}

func isRegexSpace(_ c: Character) -> Bool {
    return c == " " || c == "\t" || c == "\n" || c == "\r" || c == "\r\n"
}
