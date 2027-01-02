// Numbers as type parameters (`struct Grid<let rows: Int>`, `Grid<3>`),
// ported from src/value_generics.rs. Before parsing they become types: `rows`
// a parameter that conforms to the library's `__tsCount`, and `3` an enum of
// that name which does. Where the parameter is an expression it is
// `rows.__tsValue`. `[3 of Int]` is `InlineArray<3, Int>`.

let inlineArrayName = "InlineArray"

// The number of elements of the type `InlineArray<3, Int>`, as written, or
// nothing.
func inlineCount(_ name: String) -> String {
    let start = inlineArrayName + "<"
    if !name.hasPrefix(start) {
        return ""
    }
    var count = ""
    for c in name.dropFirst(start.count) {
        if c == "," {
            return count
        }
        if !c.isNumber {
            return ""
        }
        count.append(c)
    }
    return ""
}

// Where a parameter that is a number can be named.
struct NumberScope {
    let name: String
    // What it is called from now on, or nothing where another variable of
    // that name is meant.
    let real: String
    let from: Int
    let to: Int
}

// The body of a type at a token, and its parameters that are numbers.
struct NumberedBody {
    let at: Int
    let names: [String]
}

// The items of a list in angle brackets, and the token after it.
struct AngleList {
    var items: [Range<Int>] = []
    var end = 0
}

func expandValueGenerics(_ files: [[Token]]) throws -> [[Token]] {
    var wanted = false
    for tokens in files where !wanted {
        for i in 0..<tokens.count {
            let first = (isPunctToken(tokens[i], "<") || isPunctToken(tokens[i], ",")) && hasPunct(tokens, i + 1, "let")
            if first || identText(tokens[i]) == inlineArrayName || countedEnd(tokens, i) >= 0 {
                wanted = true
                break
            }
        }
    }
    if !wanted {
        return files
    }
    var passes: [ValueGenerics] = []
    // What takes numbers, by name.
    var takers: [String: [String]] = [inlineArrayName: ["count", ""]]
    var found = false
    for tokens in files {
        var pass = ValueGenerics(withoutCounts(tokens))
        try pass.declared(&takers)
        found = found || !pass.bodies.isEmpty || pass.tokens.contains { identText($0) == inlineArrayName }
        passes.append(pass)
    }
    var out: [[Token]] = []
    var counts: [String: Bool] = [:]
    for i in 0..<passes.count {
        if !found {
            out.append(passes[i].tokens)
            continue
        }
        passes[i].extensions(takers)
        passes[i].arguments(takers)
        passes[i].hidden()
        out.append(passes[i].rewritten())
        for n in passes[i].counts.keys {
            counts[n] = true
        }
    }
    if let last = out.popLast() {
        out.append(withNumbers(last, counts.keys.sorted()))
    }
    return out
}

// `tokens` with an enum for each of the numbers `names`.
func withNumbers(_ tokens: [Token], _ names: [String]) -> [Token] {
    var out = tokens
    guard let end = out.popLast() else {
        return tokens
    }
    for name in names {
        let digits = name.hasPrefix("-") ? String(name.dropFirst()) : name
        let sign: [Tok] = name.hasPrefix("-") ? [.punct("-")] : []
        let head: [Tok] = [.punct("enum"), .ident(name), .punct(":"), .ident("__tsCount"), .punct("{")]
        let body = staticNumber("__tsValue", sign + [.int(digits)])
        out += tokensAt(end, head + body + [.punct("}")])
    }
    out.append(end)
    return out
}

func hasPunct(_ tokens: [Token], _ i: Int, _ p: String) -> Bool {
    return i < tokens.count && isPunctToken(tokens[i], p)
}

// The bracket that closes `[3 of Int]` at token `i`, or -1.
func countedEnd(_ tokens: [Token], _ i: Int) -> Int {
    if !isPunctToken(tokens[i], "[") || i + 3 >= tokens.count || identText(tokens[i + 2]) != "of" {
        return -1
    }
    if tokens[i + 2].newlineBefore || isPunctToken(tokens[i + 3], "]") {
        return -1
    }
    switch tokens[i + 1].tok {
    case .int(_), .ident(_):
        break
    default:
        if !isPunctToken(tokens[i + 1], "_") {
            return -1
        }
    }
    return closedAt(tokens, i) - 1
}

func withoutCounts(_ tokens: [Token]) -> [Token] {
    var out = tokens
    var i = 0
    while i < out.count {
        let end = countedEnd(out, i)
        if end >= 0 && isPunctToken(out[end], "]") {
            out[end] = like(out[end], .punct(">"), out[end].newlineBefore, false)
            out[i + 2] = like(out[i + 2], .punct(","))
            let open = like(out[i], .punct("<"), false, false)
            out[i] = like(out[i], .ident(inlineArrayName))
            out.insert(open, at: i + 1)
        }
        i += 1
    }
    return out
}

func angleList(_ tokens: [Token], _ open: Int) -> AngleList? {
    var list = AngleList()
    var from = open + 1
    var depth = 1
    var i = open + 1
    while i < tokens.count {
        let t = tokens[i]
        if case .eof = t.tok {
            return nil
        }
        if isPunctToken(t, "(") || isPunctToken(t, "[") {
            i = closedAt(tokens, i)
            continue
        }
        if isPunctToken(t, in: ["{", "}", ")", "]", ";"]) {
            return nil
        }
        if isPunctToken(t, "<") {
            depth += 1
        } else if isPunctToken(t, ">") {
            depth -= 1
        } else if isPunctToken(t, ">>") {
            depth -= 2
        } else if depth == 1 && isPunctToken(t, ",") {
            list.items.append(from..<i)
            from = i + 1
        }
        if depth <= 0 {
            list.items.append(from..<i)
            list.end = i + 1
            return list
        }
        i += 1
    }
    return nil
}

// The name of a parameter that is a number.
func numberName(_ name: String) -> String {
    return "\(name)\(renameMark)0v"
}

func staticNumber(_ name: String, _ value: [Tok]) -> [Tok] {
    let head: [Tok] = [.ident("static"), .punct("var"), .ident(name), .punct(":"), .ident("Int"), .punct("{")]
    return head + value + [.punct("}")]
}

// Tokens at the place of `t`, which start a line.
func tokensAt(_ t: Token, _ toks: [Tok]) -> [Token] {
    var out: [Token] = []
    for tok in toks {
        out.append(Token(tok: tok, newlineBefore: out.isEmpty, spaceBefore: true, at: t.at, end: t.end))
    }
    return out
}

// The number `real` as a type, or its value.
func numberTokens(_ t: Token, _ real: String, _ asType: Bool) -> [Token] {
    let name = like(t, .ident(real))
    if asType {
        return [name]
    }
    return [name, like(t, .punct("."), false, false), like(t, .ident("__tsValue"), false, false)]
}

struct ValueGenerics {
    var tokens: [Token]
    var scopes: [NumberScope] = []
    // The tokens that are type arguments or requirements.
    var types: [Bool]
    var counts: [String: Bool] = [:]
    // The `let` of each parameter.
    var dropped: [Int: Bool] = [:]
    var bodies: [NumberedBody] = []

    init(_ tokens: [Token]) {
        self.tokens = tokens
        types = Array(repeating: false, count: tokens.count)
    }

    func startsType(_ i: Int) -> Bool {
        let w = word(tokens[i])
        return w == "struct" || w == "enum" || ((w == "class" || w == "actor") && !hasPunct(tokens, i + 1, "func"))
    }

    // Finds the parameters that are numbers.
    mutating func declared(_ takers: inout [String: [String]]) throws {
        for i in 0..<tokens.count {
            let w = word(tokens[i])
            let named = w == "func" || w == "typealias" || startsType(i)
            if !named && w != "init" && w != "subscript" {
                continue
            }
            let at = named ? i + 1 : i
            // (`init?<let n: Int>`)
            let open = at + (hasPunct(tokens, at + 1, "?") ? 2 : 1)
            if !hasPunct(tokens, open, "<") {
                continue
            }
            guard let list = angleList(tokens, open) else {
                continue
            }
            var values: [String] = []
            for item in list.items {
                values.append(try number(item))
            }
            let names = values.filter { !$0.isEmpty }
            if names.isEmpty {
                continue
            }
            let to = declarationAt(tokens, i)
            for name in names {
                scopes.append(NumberScope(name: name, real: numberName(name), from: list.end, to: to))
            }
            header(list.end, to)
            if named && w != "func" {
                takers[word(tokens[at])] = values
            }
            if startsType(i) {
                for k in list.end..<to where isPunctToken(tokens[k], "{") {
                    bodies.append(NumberedBody(at: k, names: names))
                    break
                }
            }
        }
    }

    // The name of the parameter in these tokens, if it is a number. It gets
    // its constraint.
    mutating func number(_ item: Range<Int>) throws -> String {
        let from = item.lowerBound
        if !hasPunct(tokens, from, "let") || from + 1 >= tokens.count {
            return ""
        }
        let t = tokens[from + 1]
        let name = identText(t)
        if name.isEmpty {
            return ""
        }
        if item.upperBound < from + 4 || !hasPunct(tokens, from + 2, ":") {
            throw LexError(message: "value generic '\(name)' must have an explicit value type declared", at: t.at, end: t.end)
        }
        let type = tokens[from + 3]
        if item.upperBound > from + 4 || identText(type) != "Int" {
            let message = "'\(identText(type))' is not a supported value type for '\(name)'"
            throw LexError(message: message, at: type.at, end: type.end)
        }
        dropped[from] = true
        tokens[from + 1] = like(t, .ident(numberName(name)))
        tokens[from + 3] = like(type, .ident("__tsCount"))
        return name
    }

    // The requirements of a declaration, from the end of its parameters.
    mutating func header(_ from: Int, _ to: Int) {
        var inside = false
        for k in from..<max(from, to) {
            if isPunctToken(tokens[k], "{") {
                return
            }
            inside = inside || isPunctToken(tokens[k], "where")
            if inside {
                types[k] = true
            }
        }
    }

    // The parameters of a type can be named in its extensions, too.
    mutating func extensions(_ takers: [String: [String]]) {
        for i in 0..<tokens.count {
            if identText(tokens[i]) != "extension" || (i > 0 && isPunctToken(tokens[i - 1], ".")) {
                continue
            }
            var at = i + 1
            while hasPunct(tokens, at + 1, ".") {
                at += 2
            }
            guard at < tokens.count, let values = takers[identText(tokens[at])] else {
                continue
            }
            // (The library's own array.)
            let library = identText(tokens[at]) == inlineArrayName
            let to = declarationAt(tokens, i)
            for name in values where !name.isEmpty {
                scopes.append(NumberScope(name: name, real: library ? "__N" : numberName(name), from: at + 1, to: to))
            }
            header(at + 1, to)
        }
    }

    // Numbers that are type arguments.
    mutating func arguments(_ takers: [String: [String]]) {
        for i in 0..<tokens.count {
            if !hasPunct(tokens, i + 1, "<") {
                continue
            }
            guard let values = takers[identText(tokens[i])], let list = angleList(tokens, i + 1) else {
                continue
            }
            for k in 0..<min(values.count, list.items.count) where !values[k].isEmpty {
                for j in list.items[k] {
                    types[j] = true
                }
            }
        }
    }

    // Where a parameter or a variable of a function hides the number.
    mutating func hidden() {
        var names: [String: Bool] = [:]
        for s in scopes {
            names[s.name] = true
        }
        // Where each open brace closes, and whether it is a type's.
        var closes: [Int] = []
        var types: [Bool] = []
        var ofType = false
        for i in 0..<tokens.count {
            while let to = closes.last, to <= i {
                closes.removeLast()
                types.removeLast()
            }
            let w = word(tokens[i])
            if isPunctToken(tokens[i], "{") {
                closes.append(closedAt(tokens, i))
                types.append(ofType)
                ofType = false
            } else if startsType(i) || w == "extension" || w == "protocol" {
                ofType = true
            } else if w == "func" || w == "init" {
                hideParameters(i, names)
            } else if names[w] != nil && !identText(tokens[i]).isEmpty && types.last == false {
                let declares = i > 0 && (isPunctToken(tokens[i - 1], "let") || isPunctToken(tokens[i - 1], "var"))
                if declares || hasPunct(tokens, i + 1, "in") {
                    // (`let n = n + 1`)
                    let from = declares ? declarationAt(tokens, i - 1) : i
                    scopes.append(NumberScope(name: w, real: "", from: from, to: closes.last ?? 0))
                }
            }
        }
    }

    mutating func hideParameters(_ i: Int, _ names: [String: Bool]) {
        var open = i
        while open < tokens.count && !isPunctToken(tokens[open], "(") {
            open += 1
        }
        if open == tokens.count {
            return
        }
        let from = closedAt(tokens, open)
        let to = declarationAt(tokens, i)
        for k in open..<max(open, from) where hasPunct(tokens, k + 1, ":") && names[identText(tokens[k])] != nil {
            scopes.append(NumberScope(name: identText(tokens[k]), real: "", from: from, to: to))
        }
    }

    // What the number `name` at token `i` is called from now on, or nothing.
    func numberAt(_ name: String, _ i: Int) -> String {
        var best = -1
        var real = ""
        for s in scopes where s.name == name && s.from <= i && i < s.to && s.from >= best {
            best = s.from
            real = s.real
        }
        return real
    }

    mutating func rewritten() -> [Token] {
        var out: [Token] = []
        for i in 0..<tokens.count where dropped[i] == nil {
            var t = tokens[i]
            let before = i > 0 ? word(tokens[i - 1]) : ""
            switch t.tok {
            case .int(let v) where types[i]:
                let minus = before == "-"
                if minus {
                    out.removeLast()
                }
                // (`0x10` and `16` are the same number.)
                let value = integerLiteral(v) ?? 0
                let name = minus ? "-\(value)" : "\(value)"
                counts[name] = true
                t = like(t, .ident(name))
            case .ident(let n) where before != ".":
                let real = numberAt(n, i)
                if real.isEmpty {
                    break
                }
                let colon = hasPunct(tokens, i + 1, ":")
                let named = i > 0 && !identText(tokens[i - 1]).isEmpty
                let isLabel = (named || ["(", ",", "_"].contains(before)) && colon && !types[i]
                let declares = ["let", "var", "func"].contains(before) || (before == "case" && !colon)
                if !isLabel && !declares {
                    out += numberTokens(t, real, types[i])
                    continue
                }
            case .str(let parts):
                t = like(t, .str(inText(parts, i)))
            default:
                break
            }
            out.append(t)
            for b in bodies where b.at == i {
                for name in b.names where !hasOwn(i, name) {
                    let value: [Tok] = [.ident(numberName(name)), .punct("."), .ident("__tsValue")]
                    out += tokensAt(t, staticNumber(name, value) + [.punct(";")])
                }
            }
        }
        return out
    }

    func inText(_ parts: [Part], _ i: Int) -> [Part] {
        var out: [Part] = []
        for p in parts {
            guard case .interp(let inner) = p else {
                out.append(p)
                continue
            }
            var changed: [Token] = []
            for t in inner {
                let afterDot = !changed.isEmpty && isPunctToken(changed[changed.count - 1], ".")
                if case .str(let parts) = t.tok {
                    changed.append(like(t, .str(inText(parts, i))))
                    continue
                }
                let real = afterDot || identText(t).isEmpty ? "" : numberAt(identText(t), i)
                if real.isEmpty {
                    changed.append(t)
                } else {
                    changed += numberTokens(t, real, false)
                }
            }
            out.append(.interp(changed))
        }
        return out
    }

    // Whether the type whose body starts at token `body` has a static
    // property of that name.
    func hasOwn(_ body: Int, _ name: String) -> Bool {
        var i = body + 1
        while i + 2 < tokens.count && !isPunctToken(tokens[i], "}") {
            let own = identText(tokens[i]) == "static" && (hasPunct(tokens, i + 1, "let") || hasPunct(tokens, i + 1, "var"))
            if own && identText(tokens[i + 2]) == name {
                return true
            }
            i = isPunctToken(tokens[i], "{") ? closedAt(tokens, i) : i + 1
        }
        return false
    }
}
