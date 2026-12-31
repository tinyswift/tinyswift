// Literals of regular expressions. Before parsing, `/(\d+)-(?<rest>x)?/`
// becomes
//
//     Regex<(Substring, Substring, rest: Substring?)>(__pattern: "(\\d+)-(?<rest>x)?", __flags: 0,
//         __output: { (g: __RegexGroups) -> (Substring, Substring, rest: Substring?) in
//             (g[0]!, g[1]!, rest: g[2]) })
//
// The library reads the pattern and matches it (src/sema/regex.swift); here
// only its groups are found. As src/regex.rs.

let regexNames = ["Regex", "RegexComponent", "AnyRegexOutput"]

struct RegexGroup {
    let name: String
    // Whether it may have no text.
    var mayMiss = false
}

struct RegexProblem: Error {
    let message: String
}

// Finds the groups of a pattern.
struct RegexGroups {
    let chars: [Character]
    var i = 0
    var spaced: Bool
    var found: [RegexGroup] = []

    init(_ pattern: String, _ spaced: Bool) {
        chars = Array(pattern)
        self.spaced = spaced
    }

    var atEnd: Bool { i >= chars.count }

    func peek() -> Character {
        return i < chars.count ? chars[i] : "\0"
    }

    mutating func eat(_ text: String) -> Bool {
        var k = i
        for c in text {
            if k >= chars.count || chars[k] != c {
                return false
            }
            k += 1
        }
        i = k
        return true
    }

    mutating func mayMiss(_ from: Int) {
        for k in from..<found.count {
            found[k].mayMiss = true
        }
    }

    mutating func all() throws {
        try alternatives()
        if !atEnd {
            throw RegexProblem(message: "closing ')' does not balance any groups openings")
        }
    }

    mutating func alternatives() throws {
        let from = found.count
        let before = spaced
        try sequence()
        var more = false
        while eat("|") {
            more = true
            try sequence()
        }
        if more {
            mayMiss(from)
        }
        spaced = before
    }

    mutating func skipSpaces() {
        while spaced && !atEnd {
            if peek().isWhitespace {
                i += 1
            } else if peek() == "#" {
                while !atEnd && !peek().isNewline {
                    i += 1
                }
            } else {
                break
            }
        }
    }

    mutating func sequence() throws {
        while true {
            skipSpaces()
            if atEnd || peek() == "|" || peek() == ")" {
                return
            }
            let from = found.count
            let start = i
            try atom()
            let place = isPlace(start)
            skipSpaces()
            let count = i
            if eat("*") || eat("?") {
                mayMiss(from)
            } else if !eat("+") {
                guard let (least, most, end) = amount() else {
                    continue
                }
                if most < least {
                    throw RegexProblem(
                        message: "range lower bound '\(least)' must be less than or equal to upper bound '\(most)'")
                }
                i = end
                if least == 0 {
                    mayMiss(from)
                }
            }
            if place {
                i = count
                throw RegexProblem(message: "expression is not quantifiable")
            }
            _ = eat("?") || eat("+")
        }
    }

    // Whether what starts at `at` matches a place, not text.
    func isPlace(_ at: Int) -> Bool {
        let c = chars[at]
        let next: Character = at + 1 < chars.count ? chars[at + 1] : " "
        if c == "(" {
            return next == "?" && at + 2 < chars.count && (chars[at + 2] == "=" || chars[at + 2] == "!")
        }
        return c == "^" || c == "$" || c == "\\" && "bBAzZG".contains(next)
    }

    // The least and most counts of `{n,m}` here, and where it ends.
    func amount() -> (Int, Int, Int)? {
        if peek() != "{" {
            return nil
        }
        func digits(_ from: Int) -> Int {
            var k = from
            while k < chars.count && chars[k] >= "0" && chars[k] <= "9" {
                k += 1
            }
            return k
        }
        let low = digits(i + 1)
        var k = low
        var high = low
        var found = low > i + 1
        for middle in [",", "...", "..<"] where k == low {
            var m = k
            var fits = true
            for c in middle {
                fits = fits && m < chars.count && chars[m] == c
                m += 1
            }
            if fits {
                high = m
                k = digits(m)
                found = found || k > m
            }
        }
        if !found || k >= chars.count || chars[k] != "}" {
            return nil
        }
        func number(_ from: Int, _ to: Int) -> Int {
            var n = 0
            for d in chars[from..<to] {
                n = min(n * 10 + (d.wholeNumberValue ?? 0), 1_000_000)
            }
            return n
        }
        let least = number(i + 1, low)
        if k == low {
            return (least, least, k + 1)
        }
        var most = k > high ? number(high, k) : Int.max
        if k > high && chars[high - 1] == "<" {
            most = max(most - 1, 0)
        }
        return (least, most, k + 1)
    }

    mutating func close() throws {
        if !eat(")") {
            throw RegexProblem(message: "expected ')'")
        }
    }

    mutating func capture(_ end: Character?) throws {
        var name = ""
        if let end {
            while !atEnd && peek() != end {
                name.append(peek())
                i += 1
            }
            // (Problems with the name are at its end.)
            if name.isEmpty {
                throw RegexProblem(message: "expected group name")
            }
            if !name.allSatisfy({ $0.isLetter || $0.isNumber || $0 == "_" }) || isDigit(name.first ?? "0") {
                throw RegexProblem(message: "group name must only contain alphanumeric characters")
            }
            if found.contains(where: { $0.name == name }) {
                throw RegexProblem(message: "group named '\(name)' already exists")
            }
            i += 1
        }
        found.append(RegexGroup(name: name))
        try alternatives()
        try close()
    }

    mutating func atom() throws {
        let c = peek()
        i += 1
        if c == "\\" {
            try escape()
        } else if c == "[" {
            _ = eat("^")
            _ = eat("]")
            var depth = 1
            while depth > 0 {
                if atEnd {
                    throw RegexProblem(message: "expected ']'")
                }
                if peek() == "\\" {
                    i += 1
                } else if peek() == "[" {
                    depth += 1
                } else if peek() == "]" {
                    depth -= 1
                }
                i += 1
            }
        } else if c == "(" {
            try group()
        } else if c == "*" || c == "+" || c == "?" {
            i -= 1
            throw RegexProblem(message: "quantifier '\(c)' must appear after expression")
        }
    }

    mutating func escape() throws {
        if atEnd {
            throw RegexProblem(message: "expected escape sequence")
        }
        if eat("Q") {
            while !atEnd && !eat("\\E") {
                i += 1
            }
            return
        }
        let c = peek()
        if isAlpha(c) && !"nrtfaexuUdDwWsShHvVRNpPbBAzZGXOkQE".contains(c) {
            throw RegexProblem(message: "invalid escape sequence '\\\(c)'")
        }
        i += 1
        if "pPxukU".contains(c) && peek() == "{" {
            while !atEnd && !eat("}") {
                i += 1
            }
        }
    }

    // After `(`.
    mutating func group() throws {
        if !eat("?") {
            try capture(nil)
        } else if eat("#") {
            while !atEnd && peek() != ")" {
                i += 1
            }
            try close()
        } else if eat("<=") || eat("<!") {
            throw RegexProblem(message: "lookbehind is not currently supported")
        } else if eat("P<") || eat("<") {
            try capture(">")
        } else if eat("'") {
            try capture("'")
        } else {
            let before = spaced
            var on = true
            while !atEnd && peek() != ")" {
                let c = peek()
                i += 1
                if c == ":" || c == "=" || c == "!" || c == ">" {
                    try alternatives()
                    spaced = before
                    break
                }
                if c == "-" {
                    on = false
                } else if c == "^" {
                    spaced = false
                } else if c == "x" {
                    spaced = on
                }
            }
            try close()
        }
    }
}

// The tokens for the literal `t` of `pattern`, which may be one of several
// lines.
func regexExpression(_ t: Token, _ pattern: String, _ lines: Bool) throws -> [Token] {
    var groups = RegexGroups(pattern, lines)
    do {
        try groups.all()
    } catch let e as RegexProblem {
        // (`#/` and `/#` have the same length.)
        let inside = lines ? 0 : (t.end - t.at - groups.chars.count) / 2 + groups.i
        throw ParseError(message: "cannot parse regular expression: \(e.message)", at: t.at + inside, end: t.end)
    }
    var type = "Substring"
    var value = "g[0]!"
    for k in 0..<groups.found.count {
        let g = groups.found[k]
        let label = g.name.isEmpty ? "" : g.name + ": "
        type += ", " + label + (g.mayMiss ? "Substring?" : "Substring")
        value += ", " + label + "g[\(k + 1)]" + (g.mayMiss ? "" : "!")
    }
    if !groups.found.isEmpty {
        type = "(" + type + ")"
        value = "(" + value + ")"
    }
    let text = "Regex<\(type)>(__pattern: \"\", __flags: \(lines ? 8 : 0), "
        + "__output: { (g: __RegexGroups) -> \(type) in \(value) })"
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var out: [Token] = []
    for made in try lexer.run() {
        var tok = made.tok
        if case .eof = tok {
            continue
        }
        if case .str = tok {
            tok = .str([.lit(pattern)])
        }
        let first = out.isEmpty
        out.append(
            Token(
                tok: tok, newlineBefore: first && t.newlineBefore, spaceBefore: first ? t.spaceBefore : made.spaceBefore,
                at: t.at, end: t.end))
    }
    return out
}

// The builders of the RegexBuilder library and what takes them, for
// builders.swift. (The functions are in src/sema/regex_builder.swift.)
let regexBuilders = """
    @resultBuilder enum RegexComponentBuilder {
        static func buildBlock() {}
        static func buildPartialBlock(first: R) {}
        static func buildPartialBlock(accumulated: R, next: S) {}
    }
    @resultBuilder enum AlternationBuilder {
        static func buildPartialBlock(first: R) {}
        static func buildPartialBlock(accumulated: R, next: S) {}
    }
    protocol RegexComponent {
        @RegexComponentBuilder var regex: R { get }
    }
    func __RegexOf(@RegexComponentBuilder _ content: () -> R) {}
    func OneOrMore(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
    func OneOrMore(@RegexComponentBuilder _ content: () -> R) {}
    func ZeroOrMore(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
    func ZeroOrMore(@RegexComponentBuilder _ content: () -> R) {}
    func Optionally(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
    func Optionally(@RegexComponentBuilder _ content: () -> R) {}
    func Repeat(count: Int, @RegexComponentBuilder _ content: () -> R) {}
    func Repeat(_ counts: C, @RegexComponentBuilder _ content: () -> R) {}
    func Repeat(_ counts: C, _ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
    func ChoiceOf(@AlternationBuilder _ content: () -> R) {}
    func Local(@RegexComponentBuilder _ content: () -> R) {}
    func Lookahead(@RegexComponentBuilder _ content: () -> R) {}
    func NegativeLookahead(@RegexComponentBuilder _ content: () -> R) {}
    func Capture(@RegexComponentBuilder _ content: () -> R) {}
    func Capture(as reference: F, @RegexComponentBuilder _ content: () -> R) {}
    func Capture(@RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
    func Capture(as reference: F, @RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
    func TryCapture(@RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
    func TryCapture(as reference: F, @RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
    """

// What takes characters, where `"a"..."z"` stands for those.
let classTakers = [
    "CharacterClass", "One", "OneOrMore", "ZeroOrMore", "Optionally", "Repeat", "Capture", "union", "intersection",
    "subtracting", "symmetricDifference",
]

// What takes a closure that gives its parts.
let contentTakers = [
    "__RegexOf", "OneOrMore", "ZeroOrMore", "Optionally", "Repeat", "ChoiceOf", "Local", "Lookahead",
    "NegativeLookahead", "Capture", "TryCapture", "One",
]

// Whether a file imports RegexBuilder.
func importsRegexBuilder(_ tokens: [Token]) -> Bool {
    for i in tokens.indices.dropFirst() where identText(tokens[i]) == "RegexBuilder" {
        if identText(tokens[i - 1]) == "import" {
            return true
        }
    }
    return false
}

func isText(_ t: Token) -> Bool {
    if case .str = t.tok {
        return true
    }
    return false
}

// Makes `CharacterClass.__range("a", "z")` of `"a"..."z"` where one is
// wanted, and `__RegexOf { ... }` of `Regex { ... }`.
func builderCalls(_ tokens: [Token]) -> [Token] {
    var out: [Token] = []
    // Whether the parentheses around are those of one of `classTakers`.
    var around: [Bool] = []
    var i = 0
    while i < tokens.count {
        let t = tokens[i]
        if isPunctToken(t, "(") || isPunctToken(t, "{") || isPunctToken(t, "[") {
            around.append(i > 0 && classTakers.contains(identText(tokens[i - 1])))
        } else if isPunctToken(t, ")") || isPunctToken(t, "}") || isPunctToken(t, "]") {
            _ = around.popLast()
        } else if isText(t), around.last == true, isPunctToken(tokens[i - 1], "(") || isPunctToken(tokens[i - 1], ","),
            isPunctIn(tokens, i + 1, "..."), i + 3 < tokens.count, isText(tokens[i + 2]),
            isPunctToken(tokens[i + 3], ")") || isPunctToken(tokens[i + 3], ",")
        {
            var call = quotedTokens("CharacterClass.__range(,)", t.at, tokens[i + 2].end)
            call.insert(tokens[i + 2], at: 5)
            call.insert(t, at: 4)
            call[0] = Token(
                tok: call[0].tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: call[0].end)
            out += call
            i += 3
            continue
        } else if i > 0 && identText(t) == "Regex" {
            var end = i
            if isPunctIn(tokens, i + 1, "<") && !tokens[i + 1].spaceBefore {
                end = closingAngle(tokens, i + 1)
            }
            let before = tokens[i - 1]
            // (Not `var regex: Regex<Substring> { ... }` or `-> Regex<...> {`.)
            if isPunctIn(tokens, end + 1, "{") && !tokens[end + 1].newlineBefore
                && !isPunctToken(before, ":") && !isPunctToken(before, "->") && !isPunctToken(before, ".")
            {
                out.append(
                    Token(
                        tok: .ident("__RegexOf"), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at,
                        end: t.end))
                i = end + 1
                continue
            }
        }
        out.append(t)
        i += 1
    }
    return out
}

// `tokens` with expressions for the literals.
func expandRegexes(_ tokens: [Token]) throws -> [Token] {
    if !hasRegex(tokens) {
        return tokens
    }
    var out: [Token] = []
    for t in tokens {
        if case .regex(let pattern, let lines) = t.tok {
            out += try regexExpression(t, pattern, lines)
        } else if case .str(let parts) = t.tok, hasRegex([t]) {
            var made: [Part] = []
            for p in parts {
                if case .interp(let inner) = p {
                    made.append(.interp(try expandRegexes(inner)))
                } else {
                    made.append(p)
                }
            }
            out.append(
                Token(tok: .str(made), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end))
        } else {
            out.append(t)
        }
    }
    return out
}

func hasRegex(_ tokens: [Token]) -> Bool {
    for t in tokens {
        if case .regex = t.tok {
            return true
        }
        if case .str(let parts) = t.tok {
            for p in parts {
                if case .interp(let inner) = p, hasRegex(inner) {
                    return true
                }
            }
        }
    }
    return false
}

// Whether `tokens` name a regular expression.
func usesRegex(_ tokens: [Token]) -> Bool {
    for t in tokens {
        if regexNames.contains(identText(t)) {
            return true
        }
        if case .str(let parts) = t.tok {
            for p in parts {
                if case .interp(let inner) = p, usesRegex(inner) {
                    return true
                }
            }
        }
    }
    return false
}
