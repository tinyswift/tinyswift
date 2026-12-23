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
    case cast(Expr, String, TypeRef)
    case typeExpr(TypeRef)
    case closure(Closure)
}

struct Closure {
    let params: [Param]
    let implicitParams: Bool
    let ret: TypeRef?
    let body: [Stmt]
}

struct Param {
    let name: String
    let type: TypeRef?
}

indirect enum Stmt {
    case varDecl(Bool, String, TypeRef?, Expr?)
    case tupleDecl(Bool, [String], Expr)
    case assign(Expr, String, Expr)
    case expr(Expr)
    case ifStmt([Cond], [Stmt], [Stmt]?)
    case guardStmt([Cond], [Stmt])
    case switchStmt(Expr, [SwitchCase])
    case repeatWhile([Stmt], Expr)
    case whileStmt([Cond], [Stmt])
    case forRange(String, Expr, Expr, Bool, [Stmt])
    case forEach([String], Bool, Expr, [Stmt])
    case returnStmt(Expr?)
    case breakStmt(String)
    case continueStmt(String)
    case block([Stmt])
    case deferStmt([Stmt])
    case throwStmt(Expr)
    case doCatch([Stmt], [CatchClause])
    case labeled(String, Stmt)
    case localFunc(FuncDecl)
}

struct FuncDecl {
    let name: String
    let generics: [GenericParam]
    let params: [FuncParam]
    let isAsync: Bool
    let throwing: Bool
    // The error type of `throws(E)`.
    let throwsType: TypeRef?
    let ret: TypeRef?
    let body: [Stmt]
}

struct GenericParam {
    var name: String
    var constraints: [String]
    var assocReqs: [AssocReq]
}

enum AssocReq {
    case conforms(String, [String])
    case same(String, TypeRef)
}

struct FuncParam {
    let label: String?
    let name: String
    var type: TypeRef
    let defaultValue: Expr?
    let isInout: Bool
    let convention: String
}

// A top-level declaration or statement.
enum Item {
    case function(FuncDecl)
    case typeAlias(String, TypeRef)
    case statement(Stmt)
}

enum Cond {
    case expr(Expr)
    case bind(Bool, String, Expr)
}

struct SwitchCase {
    let patterns: [Pattern]
    let guardExpr: Expr?
    let body: [Stmt]
}

struct CatchClause {
    let type: TypeRef?
    let pattern: Pattern?
    let guardExpr: Expr?
    let body: [Stmt]
}

indirect enum Pattern {
    case wildcard
    case bind(Bool, String)
    case expr(Expr)
    case range(Expr, Expr, Bool)
    case enumCase(String, String, [String], [Pattern])
}

indirect enum TypeRef {
    case name(String)
    case optional(TypeRef)
    case tuple([String], [TypeRef])
    case array(TypeRef)
    case dict(TypeRef, TypeRef)
    case function([TypeRef], TypeRef)
    case generic(String, [TypeRef])
    case opaque([String])
    case existential([String])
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
    case type(TypeRef)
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
    var toks: [Token]
    var pos: Int
    // Inside conditions and `switch`/`for` heads, `{` starts the body,
    // not a trailing closure.
    var noTrailing = false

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
                var kind = identAt(0)
                _ = bump()
                if kind == "as" && !token().spaceBefore {
                    if eat("?") {
                        kind = "as?"
                    } else if eat("!") {
                        kind = "as!"
                    }
                }
                lhs = .cast(lhs, kind, try typeRef())
                continue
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
            if isPunct("{") && !noTrailing && !token().newlineBefore {
                var callee: Callee? = nil
                var args: [Arg] = []
                switch e {
                case .call(let c, let a):
                    callee = c
                    args = a
                case .member(let base, let name):
                    callee = .method(base, name)
                case .name(let name):
                    callee = .name(name)
                default:
                    break
                }
                if let c = callee {
                    _ = bump()
                    let saved = noTrailing
                    noTrailing = false
                    let closure = try closureExpr()
                    noTrailing = saved
                    args.append(Arg(label: "", value: closure))
                    e = .call(c, args)
                    continue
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
        // Inside brackets and parentheses, `{` is a closure again.
        if isPunct("(") || isPunct("[") || isPunct("{") {
            let saved = noTrailing
            noTrailing = false
            defer { noTrailing = saved }
            return try primaryInner()
        }
        return try primaryInner()
    }

    mutating func primaryInner() throws -> Expr {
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
                    var sub = Parser(toks: inner, pos: 0, noTrailing: false)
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
                // `Stack<Int>(...)` calls a generic type's initializer.
                let save = pos
                pos -= 1
                if let ty = try? typeRef(), isPunct("("), !token().spaceBefore {
                    _ = bump()
                    let args = try callArgs()
                    try expect(")")
                    return .call(.type(ty), args)
                }
                pos = save - 1
                if let ty = try? typeRef(), isPunct(".") {
                    return .typeExpr(ty)
                }
                pos = save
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
            return try closureExpr()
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
        let save = pos
        pos -= 1
        if let ty = try? typeRef(), isPunct("("), !token().spaceBefore {
            _ = bump()
            let args = try callArgs()
            try expect(")")
            return .call(.type(ty), args)
        }
        pos = save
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

    mutating func identName() throws -> String {
        let n = identAt(0)
        if n.isEmpty {
            throw ParseError(message: "expected a name")
        }
        _ = bump()
        return n
    }

    mutating func protocolList() throws -> [String] {
        var out = [try identName()]
        while eat("&") {
            out.append(try identName())
        }
        return out
    }

    // The `>` closing generic arguments, splitting a `>>` token.
    mutating func closeAngle() throws {
        if isPunct(">>") {
            toks[pos] = Token(tok: .punct(">"), newlineBefore: toks[pos].newlineBefore, spaceBefore: false)
            return
        }
        try expect(">")
    }

    mutating func typeRef() throws -> TypeRef {
        while identAt(0).hasPrefix("@") {
            _ = bump()
        }
        var t = TypeRef.name("")
        if eat("(") {
            var labels: [String] = []
            var elems: [TypeRef] = []
            while !isPunct(")") {
                var label = ""
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    _ = bump()
                    _ = bump()
                }
                labels.append(label)
                elems.append(try typeRef())
                if !eat(",") {
                    break
                }
            }
            try expect(")")
            if eat("->") {
                return .function(elems, try typeRef())
            }
            if elems.isEmpty {
                t = .name("Void")
            } else if elems.count == 1 && labels[0].isEmpty {
                t = elems[0]
            } else if elems.count == 1 {
                throw ParseError(message: "cannot create a single-element tuple with an element label")
            } else {
                t = .tuple(labels, elems)
            }
        } else if eat("[") {
            let elem = try typeRef()
            if eat(":") {
                let value = try typeRef()
                try expect("]")
                t = .dict(elem, value)
            } else {
                try expect("]")
                t = .array(elem)
            }
        } else if (isIdent("any") || isIdent("some")) && !identAt(1).isEmpty && !toks[pos + 1].newlineBefore {
            let any = isIdent("any")
            _ = bump()
            let protocols = try protocolList()
            t = any ? .existential(protocols) : .opaque(protocols)
        } else {
            let name = try identName()
            let angle = isPunct("<") && !token().spaceBefore
            if name == "Dictionary" && angle {
                _ = bump()
                let k = try typeRef()
                try expect(",")
                let v = try typeRef()
                try closeAngle()
                t = .dict(k, v)
            } else if (name == "Array" || name == "Optional") && angle {
                _ = bump()
                let arg = try typeRef()
                try closeAngle()
                t = name == "Array" ? .array(arg) : .optional(arg)
            } else if angle {
                _ = bump()
                var args = [try typeRef()]
                while eat(",") {
                    args.append(try typeRef())
                }
                try closeAngle()
                t = .generic(name, args)
            } else {
                // `C.Item`: an associated or nested type.
                var full = name
                while isPunct(".") && !token().spaceBefore && identAt(1).first?.isUppercase == true {
                    _ = bump()
                    full += "." + (try identName())
                }
                t = .name(full)
            }
        }
        while isPunct("?") && !token().spaceBefore {
            _ = bump()
            t = .optional(t)
        }
        return t
    }

    mutating func callArgs() throws -> [Arg] {
        let saved = noTrailing
        noTrailing = false
        defer { noTrailing = saved }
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

    // A file's declarations and statements, up to the end of the input.
    mutating func items() throws -> [Item] {
        var out: [Item] = []
        while !atEnd() {
            if eat(";") {
                continue
            }
            if isPunct("func") {
                out.append(.function(try funcDecl()))
                try endOfStmt()
            } else if isIdent("typealias") {
                _ = bump()
                let name = try identName()
                try expect("=")
                out.append(.typeAlias(name, try typeRef()))
                try endOfStmt()
            } else if isIdent("import") || isIdent("@testable") || identAt(0).hasPrefix("@")
                || isIdent("protocol") || isIdent("extension") || isPunct("enum") || isIdent("indirect")
                || isPunct("struct") || isIdent("class") || isIdent("actor") || isIdent("final")
                || isPunct("mutating")
            {
                throw ParseError(message: "unsupported: declarations")
            } else {
                out.append(.statement(try stmt()))
            }
        }
        return out
    }

    mutating func funcDecl() throws -> FuncDecl {
        try expect("func")
        // `static func == (lhs: T, rhs: T) -> Bool` defines an operator.
        let op = punctAt(0)
        var name = ""
        if ["==", "!=", "<", "<=", ">", ">=", "+", "-", "*", "/", "%"].contains(op) {
            _ = bump()
            name = op
        } else {
            name = try identName()
        }
        var generics = try genericParams()
        var params = try funcParams()
        // `x: some P` is shorthand for a generic parameter `<T: P>`.
        for i in 0..<params.count {
            switch params[i].type {
            case .opaque(let protocols):
                var g = "some " + protocols.joined(separator: " & ")
                while generics.contains(where: { $0.name == g }) {
                    g += " "
                }
                generics.append(GenericParam(name: g, constraints: protocols, assocReqs: []))
                params[i].type = .name(g)
            default:
                break
            }
        }
        let isAsync = isIdent("async")
        if isAsync {
            _ = bump()
        }
        var throwing = false
        var throwsType: TypeRef? = nil
        if isIdent("throws") {
            _ = bump()
            throwing = true
            if isPunct("(") && !token().spaceBefore {
                _ = bump()
                throwsType = try typeRef()
                try expect(")")
            }
        } else if isIdent("rethrows") {
            throw ParseError(message: "'rethrows' is not supported yet")
        }
        var ret: TypeRef? = nil
        if eat("->") {
            ret = try typeRef()
        }
        try whereClause(&generics)
        let body = try block()
        return FuncDecl(
            name: name, generics: generics, params: params, isAsync: isAsync, throwing: throwing, throwsType: throwsType, ret: ret,
            body: body)
    }

    // `<T, U: P & Q>` after a declaration's name, if present.
    mutating func genericParams() throws -> [GenericParam] {
        var out: [GenericParam] = []
        if !eat("<") {
            return out
        }
        while true {
            let name = try identName()
            var constraints: [String] = []
            if eat(":") {
                constraints = try protocolList()
            }
            out.append(GenericParam(name: name, constraints: constraints, assocReqs: []))
            if !eat(",") {
                break
            }
        }
        try expect(">")
        return out
    }

    // `where T: P, C.Item == U`, adding the requirements to `generics`.
    mutating func whereClause(_ generics: inout [GenericParam]) throws {
        if !eat("where") {
            return
        }
        while true {
            let name = try identName()
            var member = ""
            if eat(".") {
                member = try identName()
            }
            var index = -1
            for i in 0..<generics.count where index < 0 && generics[i].name == name {
                index = i
            }
            if index < 0 {
                throw ParseError(message: "cannot find type '\(name)' in scope")
            }
            if member.isEmpty {
                try expect(":")
                generics[index].constraints += try protocolList()
            } else if eat("==") {
                generics[index].assocReqs.append(.same(member, try typeRef()))
            } else {
                try expect(":")
                generics[index].assocReqs.append(.conforms(member, try protocolList()))
            }
            if !eat(",") {
                return
            }
        }
    }

    // A keyword used as an argument label (`in`, `default`), or "".
    func keywordLabel(_ n: Int) -> String {
        let k = punctAt(n)
        if k.isEmpty || k == "inout" || k == "var" || k == "let" {
            return ""
        }
        for c in k where !((c >= "a" && c <= "z") || (c >= "A" && c <= "Z")) {
            return ""
        }
        return k
    }

    mutating func funcParams() throws -> [FuncParam] {
        try expect("(")
        var params: [FuncParam] = []
        while !isPunct(")") {
            // `label name: T`, `_ name: T`, or `name: T`
            var first: String? = nil
            if eat("_") {
            } else if !identAt(0).isEmpty {
                first = identAt(0)
                _ = bump()
            } else if !identAt(1).isEmpty && !keywordLabel(0).isEmpty {
                first = keywordLabel(0)
                _ = bump()
            } else {
                throw ParseError(message: "expected parameter name")
            }
            var label: String? = first
            var name = ""
            if !identAt(0).isEmpty {
                name = identAt(0)
                _ = bump()
            } else if let n = first {
                name = n
            } else {
                throw ParseError(message: "expected parameter name after '_'")
            }
            try expect(":")
            let isInout = isIdent("inout")
            if isInout {
                _ = bump()
            }
            var convention = ""
            if (isIdent("borrowing") || isIdent("consuming")) && !isInout {
                convention = identAt(0)
                _ = bump()
            }
            let ty = try typeRef()
            var value: Expr? = nil
            if eat("=") {
                value = try expr()
            }
            params.append(
                FuncParam(
                    label: label, name: name, type: ty, defaultValue: value, isInout: isInout,
                    convention: convention))
            if !eat(",") {
                break
            }
        }
        try expect(")")
        return params
    }

    // After `{`: `{ params in body }` or `{ body }`.
    mutating func closureExpr() throws -> Expr {
        if isPunct("[") && isCaptureList() {
            throw ParseError(message: "closure capture lists are not supported yet")
        }
        let save = pos
        var params: [Param] = []
        var ret: TypeRef? = nil
        var implicitParams = false
        if let header = closureHeader() {
            params = header.0
            ret = header.1
        } else {
            pos = save
            implicitParams = true
        }
        let saved = noTrailing
        noTrailing = false
        defer { noTrailing = saved }
        let body = try blockRest()
        return .closure(Closure(params: params, implicitParams: implicitParams, ret: ret, body: body))
    }

    func isCaptureList() -> Bool {
        if identAt(1) == "weak" || identAt(1) == "unowned" {
            return true
        }
        var depth = 0
        var i = 0
        while true {
            switch peek(i) {
            case .eof:
                return false
            case .punct(let p):
                if p == "[" {
                    depth += 1
                } else if p == "]" {
                    depth -= 1
                    if depth == 0 {
                        return isPunctAt(i + 1, "in")
                    }
                }
            default:
                break
            }
            i += 1
        }
    }

    mutating func closureParamName() -> String? {
        let n = identAt(0)
        if !n.isEmpty && !n.hasPrefix("$") {
            _ = bump()
            return n
        }
        if isPunct("_") {
            _ = bump()
            return "_"
        }
        return nil
    }

    // `(a: Int, b) -> R in` or `a, b in`; nil if there is no header.
    mutating func closureHeader() -> ([Param], TypeRef?)? {
        var params: [Param] = []
        if eat("(") {
            while !isPunct(")") {
                guard let n = closureParamName() else {
                    return nil
                }
                var ty: TypeRef? = nil
                if eat(":") {
                    guard let t = try? typeRef() else {
                        return nil
                    }
                    ty = t
                }
                params.append(Param(name: n, type: ty))
                if !eat(",") {
                    break
                }
            }
            if !eat(")") {
                return nil
            }
        } else {
            while true {
                guard let n = closureParamName() else {
                    return nil
                }
                params.append(Param(name: n, type: nil))
                if !eat(",") {
                    break
                }
            }
        }
        var ret: TypeRef? = nil
        if eat("->") {
            guard let t = try? typeRef() else {
                return nil
            }
            ret = t
        }
        return eat("in") ? (params, ret) : nil
    }

    mutating func block() throws -> [Stmt] {
        try expect("{")
        let saved = noTrailing
        noTrailing = false
        defer { noTrailing = saved }
        return try blockRest()
    }

    // Statements up to and including the closing `}`.
    mutating func blockRest() throws -> [Stmt] {
        var stmts: [Stmt] = []
        while true {
            if eat("}") {
                return stmts
            }
            if atEnd() {
                throw ParseError(message: "expected '}' at end of block")
            }
            if !eat(";") {
                stmts.append(try stmt())
            }
        }
    }

    // Statements up to the end of the input.
    mutating func statements() throws -> [Stmt] {
        var stmts: [Stmt] = []
        while !atEnd() {
            if !eat(";") {
                stmts.append(try stmt())
            }
        }
        return stmts
    }

    mutating func endOfStmt() throws {
        if eat(";") {
            return
        }
        if !token().newlineBefore && !isPunct("}") && !atEnd() {
            throw ParseError(message: "consecutive statements on a line must be separated by ';'")
        }
    }

    mutating func conds() throws -> [Cond] {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        var out: [Cond] = []
        while true {
            if isPunct("let") || isPunct("var") {
                let mutable = isPunct("var")
                _ = bump()
                let name = try identName()
                if isPunct(":") {
                    throw ParseError(message: "type annotations in conditions are not supported yet")
                }
                var value = Expr.name(name)
                if eat("=") {
                    value = try expr()
                }
                out.append(.bind(mutable, name, value))
            } else if isPunct("case") {
                throw ParseError(message: "'if case' patterns are not supported yet")
            } else {
                out.append(.expr(try expr()))
            }
            if !eat(",") {
                return out
            }
        }
    }

    mutating func exprNoTrailing() throws -> Expr {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        return try expr()
    }

    mutating func rangeOperand() throws -> Expr {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        return try binary(Prec.coalesce + 2)
    }

    mutating func stmt() throws -> Stmt {
        if isIdent("async") && isPunctAt(1, "let") {
            _ = bump()
            let s = try stmt()
            switch s {
            case .varDecl(let m, let n, let ty, let initial):
                if let e = initial {
                    return .varDecl(m, n, ty, .awaitExpr(e))
                }
                return s
            default:
                return s
            }
        }
        if isIdent("discard") && isPunctAt(1, "self") {
            _ = bump()
            _ = bump()
            return .assign(.member(.selfRef, "$discarded"), "=", .bool(true))
        }
        let label = identAt(0)
        if !label.isEmpty && isPunctAt(1, ":") {
            _ = bump()
            _ = bump()
            return .labeled(label, try stmt())
        }
        var s = Stmt.expr(.null)
        if (isPunct("let") || isPunct("var")) && isPunctAt(1, "(") {
            let mutable = isPunct("var")
            _ = bump()
            _ = bump()
            var names: [String] = []
            while !isPunct(")") {
                if eat("_") {
                    names.append("_")
                } else {
                    names.append(try identName())
                }
                if !eat(",") {
                    break
                }
            }
            try expect(")")
            try expect("=")
            s = .tupleDecl(mutable, names, try expr())
        } else if isPunct("let") || isPunct("var") {
            let mutable = isPunct("var")
            _ = bump()
            let name = try identName()
            var ty: TypeRef? = nil
            if eat(":") {
                ty = try typeRef()
            }
            var initial: Expr? = nil
            if eat("=") {
                initial = try expr()
            }
            if ty == nil && initial == nil {
                throw ParseError(message: "type annotation missing in pattern")
            }
            s = .varDecl(mutable, name, ty, initial)
        } else if isPunct("if") {
            return try ifStmt()
        } else if isPunct("switch") {
            return try switchStmt()
        } else if eat("guard") {
            let cs = try conds()
            try expect("else")
            s = .guardStmt(cs, try block())
        } else if eat("repeat") {
            let body = try block()
            try expect("while")
            s = .repeatWhile(body, try expr())
        } else if eat("while") {
            let cs = try conds()
            return .whileStmt(cs, try block())
        } else if eat("for") {
            return try forStmt()
        } else if eat("return") {
            if token().newlineBefore || isPunct("}") || isPunct(";") || atEnd() {
                s = .returnStmt(nil)
            } else {
                s = .returnStmt(try expr())
            }
        } else if isPunct("break") || isPunct("continue") {
            let isBreak = isPunct("break")
            _ = bump()
            var target = ""
            if !identAt(0).isEmpty && !token().newlineBefore {
                target = identAt(0)
                _ = bump()
            }
            s = isBreak ? .breakStmt(target) : .continueStmt(target)
        } else if isPunct("{") {
            throw ParseError(message: "closure expression is unused")
        } else if isPunct("func") {
            return .localFunc(try funcDecl())
        } else if isIdent("defer") && isPunctAt(1, "{") {
            _ = bump()
            return .deferStmt(try block())
        } else if isIdent("do") && isPunctAt(1, "{") {
            _ = bump()
            let body = try block()
            var catches: [CatchClause] = []
            while isIdent("catch") {
                catches.append(try catchClause())
            }
            return catches.isEmpty ? .block(body) : .doCatch(body, catches)
        } else if isIdent("throw") {
            _ = bump()
            s = .throwStmt(try expr())
        } else if isPunct("_") && isPunctAt(1, "=") {
            _ = bump()
            _ = bump()
            s = .expr(try expr())
        } else {
            let e = try expr()
            let op = punctAt(0)
            let assignments = [
                "=", "+=", "-=", "*=", "/=", "%=", "&<<=", "&>>=", "<<=", ">>=", "&+=", "&-=", "&*=", "&=", "|=", "^=",
            ]
            if assignments.contains(op) {
                _ = bump()
                s = .assign(e, op, try expr())
            } else {
                s = .expr(e)
            }
        }
        try endOfStmt()
        return s
    }

    mutating func ifStmt() throws -> Stmt {
        try expect("if")
        let cs = try conds()
        let then = try block()
        var els: [Stmt]? = nil
        if eat("else") {
            if isPunct("if") {
                els = [try ifStmt()]
            } else {
                els = try block()
            }
        }
        return .ifStmt(cs, then, els)
    }

    mutating func forStmt() throws -> Stmt {
        var vars: [String] = []
        var tuple = false
        if eat("(") {
            tuple = true
            vars.append(try loopVar())
            while eat(",") {
                vars.append(try loopVar())
            }
            try expect(")")
        } else {
            vars.append(try loopVar())
        }
        try expect("in")
        let lo = try rangeOperand()
        var hi: Expr? = nil
        var inclusive = false
        if isPunct("..<") || isPunct("...") {
            if tuple {
                throw ParseError(message: "a range's elements are integers, not tuples")
            }
            inclusive = isPunct("...")
            _ = bump()
            hi = try rangeOperand()
        }
        var filter: Expr? = nil
        if eat("where") {
            filter = try exprNoTrailing()
        }
        var body = try block()
        // `for x in r where c { ... }` runs the body only when `c` holds.
        if let c = filter {
            body.insert(.ifStmt([.expr(.unary("!", .paren(c)))], [.continueStmt("")], nil), at: 0)
        }
        if let h = hi {
            return .forRange(vars[0], lo, h, inclusive, body)
        }
        return .forEach(vars, tuple, lo, body)
    }

    mutating func loopVar() throws -> String {
        if eat("_") {
            return "_"
        }
        return try identName()
    }

    mutating func switchStmt() throws -> Stmt {
        try expect("switch")
        let subject = try exprNoTrailing()
        try expect("{")
        var cases: [SwitchCase] = []
        while !isPunct("}") {
            var patterns: [Pattern] = []
            var guardExpr: Expr? = nil
            if eat("default") {
            } else if eat("case") {
                while true {
                    patterns.append(try pattern(""))
                    if !eat(",") {
                        break
                    }
                }
                if eat("where") {
                    guardExpr = try expr()
                }
            } else {
                throw ParseError(message: "all statements inside a switch must be covered by a 'case' or 'default'")
            }
            try expect(":")
            var stmts: [Stmt] = []
            while !isPunct("case") && !isPunct("default") && !isPunct("}") && !atEnd() {
                if !eat(";") {
                    stmts.append(try stmt())
                }
            }
            if stmts.isEmpty {
                throw ParseError(message: "a case must have at least one statement")
            }
            cases.append(SwitchCase(patterns: patterns, guardExpr: guardExpr, body: stmts))
        }
        _ = bump()
        if cases.isEmpty {
            throw ParseError(message: "'switch' statement body must have at least one 'case' or 'default' block")
        }
        return .switchStmt(subject, cases)
    }

    // A pattern; `bind` is "let" or "var" inside one, where bare names
    // introduce variables, and "" outside.
    mutating func pattern(_ bind: String) throws -> Pattern {
        if eat("_") {
            return .wildcard
        }
        if (isPunct("let") || isPunct("var")) && bind.isEmpty {
            let b = punctAt(0)
            _ = bump()
            return try pattern(b)
        }
        if eat(".") {
            let c = try identName()
            let subs = try subpatterns(bind)
            return .enumCase("", c, subs.0, subs.1)
        }
        let n = identAt(0)
        if !n.isEmpty && n.first! >= "A" && n.first! <= "Z" && isPunctAt(1, ".") && !identAt(2).isEmpty {
            _ = bump()
            _ = bump()
            let c = try identName()
            let subs = try subpatterns(bind)
            return .enumCase(n, c, subs.0, subs.1)
        }
        if !n.isEmpty && !bind.isEmpty {
            _ = bump()
            return .bind(bind == "var", n)
        }
        let lo = try binary(Prec.coalesce + 2)
        if isPunct("..<") || isPunct("...") {
            let inclusive = isPunct("...")
            _ = bump()
            return .range(lo, try binary(Prec.coalesce + 2), inclusive)
        }
        return .expr(lo)
    }

    mutating func subpatterns(_ bind: String) throws -> ([String], [Pattern]) {
        var labels: [String] = []
        var subs: [Pattern] = []
        if !isPunct("(") || token().newlineBefore {
            return (labels, subs)
        }
        _ = bump()
        while !isPunct(")") {
            var label = ""
            if !identAt(0).isEmpty && isPunctAt(1, ":") {
                label = identAt(0)
                _ = bump()
                _ = bump()
            }
            labels.append(label)
            subs.append(try pattern(bind))
            if !eat(",") {
                break
            }
        }
        try expect(")")
        return (labels, subs)
    }

    mutating func catchClause() throws -> CatchClause {
        _ = bump()
        var ty: TypeRef? = nil
        var pat: Pattern? = nil
        if !isPunct("{") && !isPunct("where") {
            if isIdent("is") {
                _ = bump()
                ty = try typeRef()
            } else if isPunct("let") || isPunct("var") {
                let p = try pattern("")
                if isIdent("as") {
                    _ = bump()
                    ty = try typeRef()
                }
                pat = p
            } else {
                let p = try pattern("")
                switch p {
                case .enumCase(let typeName, _, _, _) where !typeName.isEmpty:
                    ty = .name(typeName)
                default:
                    throw ParseError(message: "this 'catch' pattern is not supported yet")
                }
                pat = p
            }
        }
        var guardExpr: Expr? = nil
        if eat("where") {
            guardExpr = try expr()
        }
        return CatchClause(type: ty, pattern: pat, guardExpr: guardExpr, body: try block())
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
        case .type(let ty):
            out += "(type \(typeSexpr(ty)))"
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
    case .cast(let x, let kind, let ty):
        return "(\(kind) \(sexpr(x)) \(typeSexpr(ty)))"
    case .typeExpr(let ty):
        return "(type \(typeSexpr(ty)))"
    case .closure(let c):
        var out = "(closure (params"
        for p in c.params {
            out += " (\(p.name) \(optionalType(p.type)))"
        }
        out += ")\(c.implicitParams ? " implicit" : "") \(optionalType(c.ret)) "
        return out + blockSexpr(c.body) + ")"
    }
}

func optionalType(_ t: TypeRef?) -> String {
    if let x = t {
        return typeSexpr(x)
    }
    return "_"
}

func optionalExpr(_ prefix: String, _ e: Expr?) -> String {
    if let x = e {
        return prefix + sexpr(x)
    }
    return ""
}

func blockSexpr(_ stmts: [Stmt]) -> String {
    var out = "(block"
    for s in stmts {
        out += " " + stmtSexpr(s)
    }
    return out + ")"
}

func condsSexpr(_ conds: [Cond]) -> String {
    var out = "(conds"
    for c in conds {
        switch c {
        case .expr(let e):
            out += " " + sexpr(e)
        case .bind(let mutable, let name, let e):
            out += " (\(mutable ? "var" : "let") \(name) \(sexpr(e)))"
        }
    }
    return out + ")"
}

func patternSexpr(_ p: Pattern) -> String {
    switch p {
    case .wildcard:
        return "_"
    case .bind(let mutable, let name):
        return "(bind \(mutable ? "var" : "let") \(name))"
    case .expr(let e):
        return "(expr \(sexpr(e)))"
    case .range(let lo, let hi, let inclusive):
        return "(range \(sexpr(lo)) \(sexpr(hi)) \(inclusive ? "closed" : "open"))"
    case .enumCase(let typeName, let name, let labels, let subs):
        var out = "(case \(typeName.isEmpty ? "_" : typeName) \(name)"
        for i in 0..<subs.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(patternSexpr(subs[i])))"
        }
        return out + ")"
    }
}

func stmtSexpr(_ s: Stmt) -> String {
    switch s {
    case .varDecl(let mutable, let name, let ty, let initial):
        var value = "_"
        if let e = initial {
            value = sexpr(e)
        }
        return "(\(mutable ? "var" : "let") \(name) \(optionalType(ty)) \(value))"
    case .tupleDecl(let mutable, let names, let e):
        return "(\(mutable ? "var" : "let") (\(names.joined(separator: " "))) \(sexpr(e)))"
    case .assign(let target, let op, let value):
        return "(\(op) \(sexpr(target)) \(sexpr(value)))"
    case .expr(let e):
        return "(expr \(sexpr(e)))"
    case .ifStmt(let conds, let then, let els):
        var out = "(if \(condsSexpr(conds)) \(blockSexpr(then))"
        if let b = els {
            out += " " + blockSexpr(b)
        }
        return out + ")"
    case .guardStmt(let conds, let els):
        return "(guard \(condsSexpr(conds)) \(blockSexpr(els)))"
    case .switchStmt(let subject, let cases):
        var out = "(switch \(sexpr(subject))"
        for c in cases {
            out += " (case ("
            var first = true
            for p in c.patterns {
                out += (first ? "" : " ") + patternSexpr(p)
                first = false
            }
            out += ")" + optionalExpr(" (where) ", c.guardExpr) + " " + blockSexpr(c.body) + ")"
        }
        return out + ")"
    case .repeatWhile(let body, let cond):
        return "(repeat \(blockSexpr(body)) \(sexpr(cond)))"
    case .whileStmt(let conds, let body):
        return "(while \(condsSexpr(conds)) \(blockSexpr(body)))"
    case .forRange(let v, let lo, let hi, let inclusive, let body):
        return "(for-range \(v) \(sexpr(lo)) \(sexpr(hi)) \(inclusive ? "closed" : "open") \(blockSexpr(body)))"
    case .forEach(let vars, let tuple, let seq, let body):
        let names = vars.joined(separator: " ")
        return "(for \(tuple ? "(\(names))" : names) \(sexpr(seq)) \(blockSexpr(body)))"
    case .returnStmt(let e):
        return "(return\(optionalExpr(" ", e)))"
    case .breakStmt(let label):
        return label.isEmpty ? "(break)" : "(break \(label))"
    case .continueStmt(let label):
        return label.isEmpty ? "(continue)" : "(continue \(label))"
    case .block(let body):
        return "(do \(blockSexpr(body)))"
    case .deferStmt(let body):
        return "(defer \(blockSexpr(body)))"
    case .throwStmt(let e):
        return "(throw \(sexpr(e)))"
    case .doCatch(let body, let catches):
        var out = "(do \(blockSexpr(body))"
        for c in catches {
            var pat = "_"
            if let p = c.pattern {
                pat = patternSexpr(p)
            }
            out += " (catch \(optionalType(c.type)) \(pat)\(optionalExpr(" (where) ", c.guardExpr)) \(blockSexpr(c.body)))"
        }
        return out + ")"
    case .labeled(let label, let body):
        return "(label \(label) \(stmtSexpr(body)))"
    case .localFunc(let f):
        return funcSexpr(f)
    }
}

func funcSexpr(_ f: FuncDecl) -> String {
    var out = "(func \(f.name) (generics"
    for g in f.generics {
        out += " (\(g.name)"
        for c in g.constraints {
            out += " " + c
        }
        for r in g.assocReqs {
            switch r {
            case .conforms(let m, let ps):
                out += " (conforms \(m) \(ps.joined(separator: " ")))"
            case .same(let m, let ty):
                out += " (same \(m) \(typeSexpr(ty)))"
            }
        }
        out += ")"
    }
    out += ") (params"
    for p in f.params {
        var label = "_"
        if let l = p.label {
            label = l
        }
        out += " (\(label) \(p.name)\(p.isInout ? " inout" : "")"
        out += "\(p.convention.isEmpty ? "" : " " + p.convention) \(typeSexpr(p.type))\(optionalExpr(" ", p.defaultValue)))"
    }
    out += ")"
    if f.isAsync {
        out += " async"
    }
    if f.throwing {
        out += " (throws \(optionalType(f.throwsType)))"
    }
    return out + " \(optionalType(f.ret)) \(blockSexpr(f.body)))"
}

func itemSexpr(_ item: Item) -> String {
    switch item {
    case .function(let f):
        return funcSexpr(f)
    case .typeAlias(let name, let ty):
        return "(typealias \(name) \(typeSexpr(ty)))"
    case .statement(let s):
        return stmtSexpr(s)
    }
}

func typeSexpr(_ t: TypeRef) -> String {
    switch t {
    case .name(let n):
        return n
    case .optional(let x):
        return "(opt \(typeSexpr(x)))"
    case .tuple(let labels, let elems):
        var out = "(tuple"
        for i in 0..<elems.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(typeSexpr(elems[i])))"
        }
        return out + ")"
    case .array(let x):
        return "(array \(typeSexpr(x)))"
    case .dict(let k, let v):
        return "(dict \(typeSexpr(k)) \(typeSexpr(v)))"
    case .function(let params, let ret):
        var out = "(func"
        for p in params {
            out += " " + typeSexpr(p)
        }
        return out + " -> \(typeSexpr(ret)))"
    case .generic(let n, let args):
        var out = "(generic \(n)"
        for a in args {
            out += " " + typeSexpr(a)
        }
        return out + ")"
    case .opaque(let ps):
        return "(some \(ps.joined(separator: " ")))"
    case .existential(let ps):
        return "(any \(ps.joined(separator: " ")))"
    }
}
