// The tinyswift expression parser, ported from src/parser.rs to tinyswift
// itself: step 2 of the self-hosting study (see README.md here). It turns
// the ported lexer's tokens into an AST, and prints it as an
// S-expression that `tests/selfhost.rs` compares with the Rust parser's.
// Closures, casts and generic type expressions are not ported yet; they
// make the parser give up on an expression ("skip").

indirect enum Expr {
    case int(Int)
    case float
    case str([Piece])
    case bool(Bool)
    case null
    case selfRef
    case name(String)
    case call(Callee, [Arg])
    case member(Expr, String)
    case field(Expr, Int)
    case implicitMember(String)
    case unary(String, Expr)
    case inOut(Expr)
    case binary(String, Expr, Expr)
    case coalesce(Expr, Expr)
    case ternary(Expr, Expr, Expr)
    case tryExpr(String, Expr)
    case awaitExpr(Expr)
    case force(Expr)
    case bind(Expr)
    case optional(Expr)
    case subscriptExpr(Expr, Expr)
    case subscriptDefault(Expr, Expr, Expr)
    case array([Expr])
    case dict([Expr], [Expr])
    case paren(Expr)
    case tuple([String], [Expr])
}

enum Piece {
    case lit(String)
    case interp(Expr)
}

indirect enum Callee {
    case name(String)
    case method(Expr, String)
    case value(Expr)
    case implicit(String)
}

struct Arg {
    let label: String
    let value: Expr
}

struct ParseError: Error {
    let message: String
}

// Binary operators: precedence, in the Rust parser's numbering.
enum Prec {
    static let or = 1
    static let and = 2
    static let cmp = 3
    static let coalesce = 4
    static let add = 6
    static let mul = 7
    static let shift = 8
}

func binaryPrecedence(_ op: String) -> Int {
    switch op {
    case "||":
        return Prec.or
    case "&&":
        return Prec.and
    case "==", "!=", "<", "<=", ">", ">=", "===", "!==":
        return Prec.cmp
    case "+", "-", "|", "^", "&+", "&-":
        return Prec.add
    case "*", "/", "%", "&", "&*":
        return Prec.mul
    case "<<", ">>", "&<<", "&>>":
        return Prec.shift
    default:
        return 0
    }
}

func withoutUnderscores(_ text: String) -> String {
    var out = ""
    for c in text where c != "_" {
        out.append(c)
    }
    return out
}

// The value of an integer literal's text (`1_000`, `0xFF`, `0b101`, `0o17`).
func intValue(_ text: String) throws -> Int {
    let digits = withoutUnderscores(text)
    var radix = 10
    let chars = Array(digits)
    if chars.count > 2 && chars[0] == "0" {
        if chars[1] == "x" {
            radix = 16
        } else if chars[1] == "b" {
            radix = 2
        } else if chars[1] == "o" {
            radix = 8
        }
    }
    let body = radix == 10 ? digits : String(chars[2...])
    guard let v = Int(body, radix: radix) else {
        throw ParseError(message: "unsupported: integer out of range")
    }
    return v
}

struct Parser {
    let toks: [Token]
    var pos: Int

    func peek(_ n: Int) -> Tok {
        let i = pos + n
        return i < toks.count ? toks[i].tok : Tok.eof
    }

    func token() -> Token {
        return toks[pos < toks.count ? pos : toks.count - 1]
    }

    mutating func bump() -> Tok {
        let t = peek(0)
        if pos < toks.count - 1 {
            pos += 1
        }
        return t
    }

    func isPunct(_ p: String) -> Bool {
        return isPunctAt(0, p)
    }

    func isPunctAt(_ n: Int, _ p: String) -> Bool {
        return punctAt(n) == p
    }

    // The punctuation or keyword at `n` tokens ahead, or "".
    func punctAt(_ n: Int) -> String {
        switch peek(n) {
        case .punct(let q):
            return q
        default:
            return ""
        }
    }

    // The identifier at `n` tokens ahead, or "".
    func identAt(_ n: Int) -> String {
        switch peek(n) {
        case .ident(let q):
            return q
        default:
            return ""
        }
    }

    func atEnd() -> Bool {
        switch peek(0) {
        case .eof:
            return true
        default:
            return false
        }
    }

    func isIdent(_ word: String) -> Bool {
        return identAt(0) == word
    }

    mutating func eat(_ p: String) -> Bool {
        if isPunct(p) {
            _ = bump()
            return true
        }
        return false
    }

    mutating func expect(_ p: String) throws {
        if !eat(p) {
            throw ParseError(message: "expected '\(p)'")
        }
    }

    // `await` is a plain name before a newline or a closing token.
    func awaitIsName() -> Bool {
        if pos + 1 < toks.count && toks[pos + 1].newlineBefore {
            return true
        }
        switch peek(1) {
        case .eof:
            return true
        case .punct(let p):
            return p == "=" || p == ")" || p == "," || p == ":" || p == "." || p == "]" || p == "}"
        default:
            return false
        }
    }

    mutating func expr() throws -> Expr {
        if isIdent("await") && !awaitIsName() {
            _ = bump()
            return .awaitExpr(try expr())
        }
        if isIdent("try") {
            _ = bump()
            var kind = "plain"
            if !token().spaceBefore {
                if eat("?") {
                    kind = "optional"
                } else if eat("!") {
                    kind = "forced"
                }
            }
            return .tryExpr(kind, try expr())
        }
        let cond = try binary(Prec.or)
        if isPunct("?") && token().spaceBefore {
            _ = bump()
            let a = try expr()
            try expect(":")
            let b = try expr()
            return .ternary(cond, a, b)
        }
        return cond
    }

    func binaryOperator() -> String? {
        let p = punctAt(0)
        return binaryPrecedence(p) > 0 ? p : nil
    }

    mutating func binary(_ minPrec: Int) throws -> Expr {
        var lhs = try unary()
        while true {
            if minPrec <= Prec.coalesce && (isIdent("is") || isIdent("as")) {
                throw ParseError(message: "unsupported: casts")
            }
            if isPunct("??") && Prec.coalesce >= minPrec {
                _ = bump()
                lhs = .coalesce(lhs, try binary(Prec.coalesce))
                continue
            }
            guard let op = binaryOperator() else {
                break
            }
            let prec = binaryPrecedence(op)
            if prec < minPrec {
                break
            }
            _ = bump()
            let rhs = try binary(prec + 1)
            if prec == Prec.cmp, let next = binaryOperator(), binaryPrecedence(next) == Prec.cmp {
                throw ParseError(message: "adjacent comparison operators")
            }
            lhs = .binary(op, lhs, rhs)
        }
        return lhs
    }

    mutating func unary() throws -> Expr {
        var op = ""
        if isPunct("-") {
            op = "-"
        } else if isPunct("!") {
            op = "!"
        } else if isPunct("~") {
            op = "~"
        } else if isPunct("+") {
            _ = bump()
            return try unary()
        } else if isPunct("&") {
            _ = bump()
            return .inOut(try unary())
        } else if isIdent("consume") && !identAt(1).isEmpty {
            throw ParseError(message: "unsupported: consume")
        } else {
            return try postfix()
        }
        _ = bump()
        if (isPunct("-") || isPunct("!") || isPunct("~") || isPunct("+")) && !token().spaceBefore {
            throw ParseError(message: "unary operators must not be juxtaposed")
        }
        // `-9223372036854775808` is `Int.min`.
        if op == "-" {
            switch peek(0) {
            case .int(let text) where withoutUnderscores(text) == "9223372036854775808":
                _ = bump()
                let tight = !token().spaceBefore
                let newline = token().newlineBefore
                if isPunct(".") || (tight && (isPunct("!") || isPunct("?")))
                    || (!newline && (isPunct("[") || isPunct("(")))
                {
                    throw ParseError(message: "unsupported: integer out of range")
                }
                return .int(Int.min)
            default:
                break
            }
        }
        let operand = try unary()
        if op == "-" {
            switch operand {
            case .int(let v):
                return .int(-v)
            case .float:
                return .float
            default:
                break
            }
        }
        return .unary(op, operand)
    }

    mutating func postfix() throws -> Expr {
        return try postfixOf(try primary())
    }

    mutating func postfixOf(_ start: Expr) throws -> Expr {
        var e = start
        var chained = false
        while true {
            let tight = !token().spaceBefore
            if isPunct("!") && tight {
                _ = bump()
                e = .force(e)
                continue
            }
            if isPunct("?") && tight {
                _ = bump()
                e = .bind(e)
                chained = true
                if !isPunct(".") {
                    throw ParseError(message: "expected '.' after '?' in optional chain")
                }
                continue
            }
            if isPunct("[") && !token().newlineBefore {
                _ = bump()
                let index = try subscriptIndex()
                if eat(",") {
                    if !isPunct("default") {
                        throw ParseError(message: "expected 'default:' in subscript")
                    }
                    _ = bump()
                    try expect(":")
                    let dflt = try expr()
                    try expect("]")
                    e = .subscriptDefault(e, index, dflt)
                    continue
                }
                try expect("]")
                e = .subscriptExpr(e, index)
                continue
            }
            if isPunct("(") && !token().newlineBefore {
                var isName = false
                switch e {
                case .name:
                    isName = true
                default:
                    break
                }
                if isName {
                    break
                }
                _ = bump()
                let args = try callArgs()
                try expect(")")
                e = .call(.value(e), args)
                continue
            }
            if isPunct("{") && !token().newlineBefore {
                switch e {
                case .call, .member, .name:
                    throw ParseError(message: "unsupported: trailing closures")
                default:
                    break
                }
            }
            if !isPunct(".") {
                break
            }
            _ = bump()
            var name = ""
            switch bump() {
            case .int(let text):
                e = .field(e, try intValue(text))
                continue
            case .ident(let n):
                name = n
            case .punct(let p) where p == "init" || p == "default" || p == "self":
                name = p
            default:
                throw ParseError(message: "expected member name following '.'")
            }
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")")
                e = .call(.method(e, name), args)
            } else {
                e = .member(e, name)
            }
        }
        return chained ? .optional(e) : e
    }

    // `a[i]`, or a range (`i..<j`, `i...j`, `i...`, `..<j`, `...j`): a call
    // of the marker `__tsSliceIndex`, as in the Rust parser.
    mutating func subscriptIndex() throws -> Expr {
        var args: [Arg] = []
        if !isPunct("..<") && !isPunct("...") {
            let lo = try expr()
            if !isPunct("..<") && !isPunct("...") {
                return lo
            }
            args.append(Arg(label: "from", value: lo))
        }
        let closed = isPunct("...")
        _ = bump()
        if isPunct("]") {
            if !closed || args.isEmpty {
                throw ParseError(message: "expected an upper bound for the range")
            }
        } else {
            args.append(Arg(label: closed ? "through" : "upTo", value: try expr()))
        }
        return .call(.name("__tsSliceIndex"), args)
    }

    mutating func primary() throws -> Expr {
        let t = bump()
        switch t {
        case .int(let text):
            return .int(try intValue(text))
        case .float:
            return .float
        case .str(let parts):
            var pieces: [Piece] = []
            for p in parts {
                switch p {
                case .lit(let s):
                    pieces.append(.lit(s))
                case .interp(let inner):
                    var sub = Parser(toks: inner, pos: 0)
                    if sub.atEnd() {
                        throw ParseError(message: "expected expression in interpolation")
                    }
                    let e = try sub.expr()
                    if !sub.atEnd() {
                        throw ParseError(message: "expected ')' in interpolation")
                    }
                    pieces.append(.interp(e))
                }
            }
            return .str(pieces)
        case .ident(let name):
            if name == "#expect" {
                throw ParseError(message: "unsupported: #expect")
            }
            if isPunct("<") && !token().spaceBefore && name.first!.isUppercase {
                let end = typeEnd(pos)
                if end > 0 && end < toks.count {
                    let after = toks[end]
                    switch after.tok {
                    case .punct(let q) where (q == "(" && !after.spaceBefore) || q == ".":
                        throw ParseError(message: "unsupported: generic types")
                    default:
                        break
                    }
                }
            }
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")")
                return .call(.name(name), args)
            }
            return .name(name)
        case .punct(let p):
            return try primaryPunct(p)
        case .eof:
            throw ParseError(message: "expected expression")
        }
    }

    mutating func primaryPunct(_ p: String) throws -> Expr {
        switch p {
        case "true":
            return .bool(true)
        case "false":
            return .bool(false)
        case "nil":
            return .null
        case "self":
            return .selfRef
        case "{":
            throw ParseError(message: "unsupported: closures")
        case ".":
            let name = identAt(0)
            if name.isEmpty {
                throw ParseError(message: "expected member name following '.'")
            }
            _ = bump()
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")")
                return .call(.implicit(name), args)
            }
            return .implicitMember(name)
        case "[":
            return try collection()
        case "(":
            var labels: [String] = []
            var elems: [Expr] = []
            while true {
                var label = ""
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    _ = bump()
                    _ = bump()
                }
                labels.append(label)
                elems.append(try expr())
                if !eat(",") {
                    break
                }
            }
            try expect(")")
            if elems.count == 1 && labels[0].isEmpty {
                return .paren(elems[0])
            }
            if elems.count == 1 {
                throw ParseError(message: "cannot create a single-element tuple with an element label")
            }
            return .tuple(labels, elems)
        default:
            throw ParseError(message: "expected expression, found '\(p)'")
        }
    }

    // After `[`: an array or dictionary literal.
    mutating func collection() throws -> Expr {
        // `[T](...)` calls an array type's initializer.
        let end = typeEnd(pos - 1)
        if end > 0 && end < toks.count && !toks[end].spaceBefore {
            switch toks[end].tok {
            case .punct(let q) where q == "(":
                throw ParseError(message: "unsupported: array type initializers")
            default:
                break
            }
        }
        if isPunct(":") && isPunctAt(1, "]") {
            _ = bump()
            _ = bump()
            return .dict([], [])
        }
        var elems: [Expr] = []
        var keys: [Expr] = []
        var values: [Expr] = []
        while !isPunct("]") {
            let x = try expr()
            if (keys.isEmpty && elems.isEmpty && isPunct(":")) || !keys.isEmpty {
                try expect(":")
                keys.append(x)
                values.append(try expr())
            } else {
                elems.append(x)
            }
            if !eat(",") {
                break
            }
        }
        try expect("]")
        return keys.isEmpty ? .array(elems) : .dict(keys, values)
    }

    // Where a type that starts with a bracket (at `start`, `[` or `<`)
    // would end, roughly: the index after its closing bracket, or -1.
    func typeEnd(_ start: Int) -> Int {
        var depth = 0
        var i = start
        while i < toks.count {
            switch toks[i].tok {
            case .ident:
                break
            case .punct(let p):
                if p == "[" || p == "<" {
                    depth += 1
                } else if p == "]" || p == ">" {
                    depth -= 1
                } else if p == ">>" {
                    depth -= 2
                } else if p != ":" && p != "," && p != "?" && p != "." {
                    return -1
                }
            default:
                return -1
            }
            i += 1
            if depth <= 0 {
                return depth == 0 ? i : -1
            }
        }
        return -1
    }

    mutating func callArgs() throws -> [Arg] {
        var args: [Arg] = []
        while !isPunct(")") {
            var label = ""
            if isPunctAt(1, ":") {
                switch peek(0) {
                case .ident(let n):
                    label = n
                case .punct(let k) where k.first!.isLetter && k != "inout" && k != "var" && k != "let":
                    label = k
                default:
                    break
                }
                if !label.isEmpty {
                    _ = bump()
                    _ = bump()
                }
            }
            args.append(Arg(label: label, value: try expr()))
            if !eat(",") {
                break
            }
        }
        return args
    }
}

// The S-expression form that tests/selfhost.rs prints for the Rust AST.
func sexpr(_ e: Expr) -> String {
    switch e {
    case .int(let v):
        return "(int \(v))"
    case .float:
        return "(float)"
    case .str(let pieces):
        var out = "(str"
        for p in pieces {
            switch p {
            case .lit(let s):
                out += " (lit \(escaped(s)))"
            case .interp(let x):
                out += " " + sexpr(x)
            }
        }
        return out + ")"
    case .bool(let b):
        return "(bool \(b))"
    case .null:
        return "(nil)"
    case .selfRef:
        return "(self)"
    case .name(let n):
        return "(name \(n))"
    case .call(let callee, let args):
        var out = "(call "
        switch callee {
        case .name(let n):
            out += "(name \(n))"
        case .method(let recv, let m):
            out += "(method \(sexpr(recv)) \(m))"
        case .value(let f):
            out += "(value \(sexpr(f)))"
        case .implicit(let m):
            out += "(implicit \(m))"
        }
        for a in args {
            out += " (\(a.label.isEmpty ? "_" : a.label) \(sexpr(a.value)))"
        }
        return out + ")"
    case .member(let base, let m):
        return "(member \(sexpr(base)) \(m))"
    case .field(let base, let i):
        return "(field \(sexpr(base)) \(i))"
    case .implicitMember(let m):
        return "(implicit \(m))"
    case .unary(let op, let x):
        return "(\(op) \(sexpr(x)))"
    case .inOut(let x):
        return "(& \(sexpr(x)))"
    case .binary(let op, let a, let b):
        return "(\(op) \(sexpr(a)) \(sexpr(b)))"
    case .coalesce(let a, let b):
        return "(?? \(sexpr(a)) \(sexpr(b)))"
    case .ternary(let c, let a, let b):
        return "(?: \(sexpr(c)) \(sexpr(a)) \(sexpr(b)))"
    case .tryExpr(let kind, let x):
        return "(try \(kind) \(sexpr(x)))"
    case .awaitExpr(let x):
        return "(await \(sexpr(x)))"
    case .force(let x):
        return "(force \(sexpr(x)))"
    case .bind(let x):
        return "(bind \(sexpr(x)))"
    case .optional(let x):
        return "(chain \(sexpr(x)))"
    case .subscriptExpr(let base, let i):
        return "(sub \(sexpr(base)) \(sexpr(i)))"
    case .subscriptDefault(let base, let i, let d):
        return "(sub \(sexpr(base)) \(sexpr(i)) (default \(sexpr(d))))"
    case .array(let elems):
        var out = "(array"
        for x in elems {
            out += " " + sexpr(x)
        }
        return out + ")"
    case .dict(let keys, let values):
        var out = "(dict"
        for i in 0..<keys.count {
            out += " (\(sexpr(keys[i])) \(sexpr(values[i])))"
        }
        return out + ")"
    case .paren(let x):
        return "(paren \(sexpr(x)))"
    case .tuple(let labels, let elems):
        var out = "(tuple"
        for i in 0..<elems.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(sexpr(elems[i])))"
        }
        return out + ")"
    }
}
