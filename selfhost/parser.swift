// The tinyswift expression parser, ported from src/parser.rs to tinyswift
// itself: step 2 of the self-hosting study (see README.md here). It turns
// the ported lexer's tokens into an AST, and prints it as an
// S-expression that `tests/selfhost.rs` compares with the Rust parser's.
// Closures, casts and generic type expressions are not ported yet; they
// make the parser give up on an expression ("skip").

indirect enum Expr {
    case int(Int)
    // An integer literal above `Int.max`, in decimal.
    case bigInt(String)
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
    // The value of an `async let`, which a task works out.
    case asyncLet(Expr)
    case consume(Expr)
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
    // A value the type checker has already checked: the index of its type
    // in `Checker.checkedTypes`. (Never made by the parser.)
    case checked(Int)
}

// Whether `name` is written like a type (`Box`, or the library's `__Box`).
func startsUppercase(_ name: String) -> Bool {
    for c in name where c != "_" {
        return c.isUppercase
    }
    return false
}

struct Closure {
    var params: [Param]
    var implicitParams: Bool
    var ret: TypeRef?
    let body: [Stmt]
    // The body of `Task { ... }` (set by the type checker).
    var isTask = false
    // Written `throws`.
    var throws = false
    // Written `async`.
    var isAsync = false
    // Written after the call's parentheses: `f(x) { ... }`.
    var trailing = false
    // `[x, y = e]`: values copied when the closure is made.
    var captureNames: [String] = []
    var captureValues: [Expr] = []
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
    // "normal", "static", "init", "getter", "staticGetter", "setter" or
    // "deinit".
    var kind = "normal"
    var isMutating = false
    var isOverride = false
    var consuming = false
    // `nonisolated`: an actor member used without `await`.
    var nonisolated = false
    // The C symbol of an `@_extern(c)` function.
    var externC: String? = nil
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
    // `T: ~Copyable`.
    var noncopyable = false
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
    // `@escaping`: a closure argument may outlive the call.
    var escaping = false
    // `xs: T...`, of type `[T]`.
    var variadic = false
}

// A top-level declaration or statement.
enum Item {
    case function(FuncDecl)
    case typeAlias(String, TypeRef)
    case statement(Stmt)
    case typeDecl(TypeDecl)
    case enumDecl(EnumDecl)
    case protocolDecl(ProtocolDecl)
    case extensionDecl(TypeDecl)
}

// A struct, class, actor or extension.
struct TypeDecl {
    // "struct", "class", "actor" or "extension".
    let kind: String
    let name: String
    let generics: [GenericParam]
    let superclass: String?
    let conforms: [String]
    let noncopyable: Bool
    let body: TypeBody
    // `extension T: Copyable where P: Copyable`: the parameters it names.
    var copyableWhere: [String]? = nil
}

struct TypeBody {
    var fields: [Field] = []
    var statics: [StaticDecl] = []
    var methods: [FuncDecl] = []
    var cases: [EnumCase] = []
}

struct Field {
    let mutable: Bool
    let ownership: String
    let name: String
    let type: TypeRef?
    let defaultValue: Expr?
}

struct StaticDecl {
    let mutable: Bool
    let name: String
    let type: TypeRef?
    let value: Expr
}

struct EnumCase {
    let name: String
    let labels: [String]
    let payload: [TypeRef]
    let raw: Expr?
    var indirect: Bool
}

struct EnumDecl {
    let name: String
    let generics: [GenericParam]
    let rawType: TypeRef?
    let conforms: [String]
    let body: TypeBody
    // `enum E: ~Copyable`.
    var noncopyable = false
}

struct PropReq {
    let name: String
    let type: TypeRef
    let settable: Bool
    let isStatic: Bool
}

struct AssocType {
    let name: String
    let constraints: [String]
}

struct ProtocolDecl {
    let name: String
    let parents: [String]
    let funcs: [FuncDecl]
    let props: [PropReq]
    let assoc: [AssocType]
}

struct TestDecl {
    let name: String
    let display: String?
    let throwing: Bool
}

// A whole file.
struct File {
    let items: [Item]
    let imports: [String]
    let tests: [TestDecl]
    // The export names of `@_expose(wasm)` functions.
    var exposes: [String] = []
    // The functions they export.
    var exposed: [String] = []
    // The types declared `@unchecked Sendable`, and the `final` classes.
    var uncheckedSendable: [String] = []
    var finalClasses: [String] = []
    // The counts of the `InlineArray` types it names.
    var inlineArrays: [Int] = []
}

// Access control (`public`, `private(set)`, ...) changes nothing in one
// module, so the modifiers are dropped before parsing, as in the Rust
// parser: a modifier followed on its line by a declaration keyword (or
// another modifier, or `(set)`).
// Attributes the parser drops, as in the Rust parser.
let noOpAttributes = [
    "@MainActor", "@Sendable", "@preconcurrency", "@discardableResult", "@inlinable", "@usableFromInline", "@frozen",
    "@inline", "@safe", "@unsafe",
]

func dropAccessModifiers(_ tokens: [Token]) -> [Token] {
    let modifiers = ["public", "private", "fileprivate", "internal", "open", "package"]
    let declWords = [
        "class", "protocol", "extension", "typealias", "static", "final", "override", "subscript", "convenience",
        "required", "deinit", "weak", "unowned", "nonmutating", "indirect",
    ]
    var out: [Token] = []
    var newline = false
    var i = 0
    while i < tokens.count {
        let t = tokens[i]
        var modifier = ""
        switch t.tok {
        case .ident(let n):
            modifier = n
        default:
            break
        }
        // Attributes that change nothing here (`{ @MainActor in` loses
        // its `in` too).
        if noOpAttributes.contains(modifier) {
            var next = i + 1
            if modifier == "@inline" && next < tokens.count && isPunctToken(tokens[next], "(") {
                next += 3
            }
            if let last = out.last, isPunctToken(last, "{"), next < tokens.count, isPunctToken(tokens[next], "in") {
                next += 1
            }
            newline = newline || t.newlineBefore
            i = next
            continue
        }
        if modifiers.contains(modifier) {
            // `private(set)`
            var next = i + 1
            if i + 3 < tokens.count && isPunctToken(tokens[i + 1], "(") && isIdentToken(tokens[i + 2], "set")
                && isPunctToken(tokens[i + 3], ")")
            {
                next = i + 4
            }
            var broken = false
            for k in i + 1..<next where tokens[k].newlineBefore {
                broken = true
            }
            if !broken && next < tokens.count && !tokens[next].newlineBefore {
                var starts = false
                switch tokens[next].tok {
                case .punct(let p):
                    starts = ["func", "var", "let", "struct", "enum", "init", "mutating"].contains(p)
                case .ident(let n):
                    starts = declWords.contains(n) || modifiers.contains(n)
                default:
                    break
                }
                if starts {
                    newline = newline || t.newlineBefore
                    i = next
                    continue
                }
            }
        }
        out.append(Token(tok: t.tok, newlineBefore: t.newlineBefore || newline, spaceBefore: t.spaceBefore))
        newline = false
        i += 1
    }
    return out
}

// The memberwise initializer of a noncopyable struct without one.
func memberwiseInit(_ fields: [Field]) -> FuncDecl {
    var params: [FuncParam] = []
    var stmts: [Stmt] = []
    for f in fields where f.name != "$discarded" && !(f.defaultValue != nil && !f.mutable) {
        guard let ty = f.type else {
            continue
        }
        params.append(
            FuncParam(label: f.name, name: f.name, type: ty, defaultValue: f.defaultValue, isInout: false, convention: ""))
        stmts.append(.assign(.member(.selfRef, f.name), "=", .name(f.name)))
    }
    var f = FuncDecl(
        name: "init", generics: [], params: params, isAsync: false, throwing: false, throwsType: nil, ret: nil,
        body: stmts)
    f.kind = "init"
    f.isMutating = true
    return f
}

func isPunctToken(_ t: Token, _ p: String) -> Bool {
    switch t.tok {
    case .punct(let q):
        return q == p
    default:
        return false
    }
}

func isIdentToken(_ t: Token, _ n: String) -> Bool {
    switch t.tok {
    case .ident(let q):
        return q == n
    default:
        return false
    }
}

enum Cond {
    case expr(Expr)
    case bind(Bool, String, Expr)
    case match(Pattern, Expr)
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
    case optionalSome(Pattern)
    case tuple([Pattern])
}

indirect enum TypeRef {
    case name(String)
    case optional(TypeRef)
    case tuple([String], [TypeRef])
    case array(TypeRef)
    case dict(TypeRef, TypeRef)
    // Parameters, result and effects ("", "async", "throws" or both).
    case function([TypeRef], TypeRef, String)
    // `(A) throws -> R`.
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
    static let range = 5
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

// The decimal digits of an integer literal too big for `Int` (up to
// 2^128), or nil.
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

// The decimal text of a literal above `Int.max`, which must fit in a
// `UInt64` (the lexer's limit).
func bigLiteral(_ text: String) throws -> String {
    let hex = text.hasPrefix("0x") || text.hasPrefix("0b") || text.hasPrefix("0o")
    let tooLarge = ParseError(message: hex ? "invalid integer literal" : "integer literal is too large")
    guard let v = bigValue(text) else {
        throw tooLarge
    }
    if v.count > 20 || (v.count == 20 && v > "18446744073709551615") {
        throw tooLarge
    }
    return v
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

// Where a `break`, `continue` or `return` is: the enclosing statement
// labels (and which of them label loops), and whether it is in a loop, a
// `switch` or a `defer` body.
struct JumpContext {
    var inLoop = false
    var inSwitch = false
    var labels: [String] = []
    var loopLabels: [String] = []
    var inDefer = false
}

struct Parser {
    var toks: [Token]
    var pos: Int
    // Inside conditions and `switch`/`for` heads, `{` starts the body,
    // not a trailing closure.
    var noTrailing = false
    // Whether the last closure header said `throws`.
    var closureThrows = false
    var closureAsync = false
    var pendingExtern = false
    var jumps = JumpContext()
    var sawDiscard = false
    var sawReplacedSelf = false
    // The type whose body is being parsed, and whether it is generic.
    var aliasOwner = ""
    var aliasOwnerGeneric = false
    var nestPrefix = ""
    // Nested types and type aliases, hoisted to the top level.
    var nested: [Item] = []
    var imports: [String] = []
    var tests: [TestDecl] = []
    var exposes: [String] = []
    var exposed: [String] = []
    // Whether the conformance list just read said `@unchecked Sendable`.
    var unchecked = false
    var uncheckedSendable: [String] = []
    var finalClasses: [String] = []
    // The counts of the `InlineArray` types read.
    var inlineArrays: [Int] = []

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

    mutating func expect(_ p: String, _ what: String = "") throws {
        if !eat(p) {
            throw ParseError(message: "expected '\(p)' \(what), found \(found())")
        }
    }

    // The next token, as error messages name it.
    func found() -> String {
        switch peek(0) {
        case .ident(let n):
            return "identifier '\(n)'"
        case .int(let v):
            return "integer literal '\(integerLiteral(v) ?? 0)'"
        case .float(let v):
            return "floating-point literal '\(v)'"
        case .str:
            return "string literal"
        case .punct(let p):
            return "'\(p)'"
        case .eof:
            return "end of file"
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

    // Whether `unsafe` (Swift 6.2) is the contextual keyword here: it is
    // followed, on the same line, by the start of an expression.
    func unsafeKeyword() -> Bool {
        if !isIdent("unsafe") || pos + 1 >= toks.count || toks[pos + 1].newlineBefore {
            return false
        }
        switch peek(1) {
        case .ident, .int, .float, .str:
            return true
        case .punct(let p):
            if p == "self" || p == "true" || p == "false" || p == "nil" {
                return true
            }
            return (p == "(" || p == "[" || p == "&") && toks[pos + 1].spaceBefore
        default:
            return false
        }
    }

    mutating func expr() throws -> Expr {
        if unsafeKeyword() {
            // `unsafe` covers everything to its right and changes nothing.
            _ = bump()
            return try expr()
        }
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
            try expect(":", "in ternary expression")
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
        return try binaryRest(try unary(), minPrec)
    }

    // The operators after `start`, binding at least as tightly as `minPrec`.
    mutating func binaryRest(_ start: Expr, _ minPrec: Int) throws -> Expr {
        var lhs = start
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
            // `a..<b` and `a...b` as values (a range bound by `)`, `]` or
            // `,` is a one-sided one, which only subscripts take).
            if (isPunct("..<") || isPunct("...")) && Prec.range >= minPrec && !isPunctAt(1, ")")
                && !isPunctAt(1, "]") && !isPunctAt(1, ",")
            {
                let closed = isPunct("...")
                _ = bump()
                let rhs = try binary(Prec.range + 1)
                lhs = .call(.name(closed ? "__tsClosedRange" : "__tsRange"), [
                    Arg(label: "", value: lhs), Arg(label: "", value: rhs),
                ])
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
                throw ParseError(message: "adjacent operators are in non-associative precedence group 'ComparisonPrecedence'")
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
            _ = bump()
            return .consume(try postfix())
        } else {
            return try postfix()
        }
        _ = bump()
        if (isPunct("-") || isPunct("!") || isPunct("~") || isPunct("+")) && !token().spaceBefore {
            throw ParseError(message: "unary operators must not be juxtaposed; parenthesize inner expression")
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
                // `a?.b`, `a?[i]` or `f?(x)`.
                let tightOpen = (isPunct("[") || isPunct("(")) && !token().spaceBefore
                if !isPunct(".") && !tightOpen {
                    throw ParseError(message: "expected '.', '[' or '(' after '?' in optional chain")
                }
                continue
            }
            if isPunct("[") && !token().newlineBefore {
                _ = bump()
                // `a[i]`, or `g[x, y]` / `m[row: 1]` (a user subscript's
                // arguments, as a tuple).
                var label = ""
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    _ = bump()
                    _ = bump()
                }
                var index = try subscriptIndex()
                if !label.isEmpty || (isPunct(",") && !isPunctAt(1, "default")) {
                    var labels = [label]
                    var elems = [index]
                    while eat(",") {
                        var l = ""
                        if !identAt(0).isEmpty && isPunctAt(1, ":") {
                            l = identAt(0)
                            _ = bump()
                            _ = bump()
                        }
                        labels.append(l)
                        elems.append(try expr())
                    }
                    index = .tuple(labels, elems)
                }
                if eat(",") {
                    if !isPunct("default") {
                        throw ParseError(message: "expected 'default:' in subscript, found \(found())")
                    }
                    _ = bump()
                    try expect(":", "after 'default'")
                    let dflt = try expr()
                    try expect("]", "to end subscript")
                    e = .subscriptDefault(e, index, dflt)
                    continue
                }
                try expect("]", "to end subscript")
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
                try expect(")", "to end argument list")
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
                    var closure = try closureExpr()
                    noTrailing = saved
                    if case .closure(var c) = closure {
                        c.trailing = true
                        closure = .closure(c)
                    }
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
            let next = found()
            switch bump() {
            case .int(let text):
                e = .field(e, try intValue(text))
                continue
            case .ident(let n):
                name = n
            case .punct(let p) where p == "init" || p == "default" || p == "self":
                name = p
            default:
                throw ParseError(message: "expected member name following '.', found \(next)")
            }
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")", "to end argument list")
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
            // `a[i..<j]` was parsed as a range value.
            if case .call(let c, let bounds) = lo, case .name(let n) = c, n == "__tsRange" || n == "__tsClosedRange",
                bounds.count == 2
            {
                return .call(.name("__tsSliceIndex"), [
                    Arg(label: "from", value: bounds[0].value),
                    Arg(label: n == "__tsRange" ? "upTo" : "through", value: bounds[1].value),
                ])
            }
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
            do {
                return .int(try intValue(text))
            } catch {
                return .bigInt(try bigLiteral(text))
            }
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
                        throw ParseError(message: "expected ')' in interpolation, found \(sub.found())")
                    }
                    pieces.append(.interp(e))
                }
            }
            return .str(pieces)
        case .ident(let name):
            if name == "#expect" {
                throw ParseError(message: "unsupported: #expect")
            }
            if isPunct("<") && !token().spaceBefore && startsUppercase(name) {
                // `Stack<Int>(...)` calls a generic type's initializer.
                let save = pos
                pos -= 1
                if let ty = try? typeRef(), isPunct("{"), !noTrailing, !token().newlineBefore {
                    // `Stack<Int> { ... }`: the caller adds the closure.
                    return .call(.type(ty), [])
                }
                pos = save - 1
                if let ty = try? typeRef(), isPunct("("), !token().spaceBefore {
                    _ = bump()
                    let args = try callArgs()
                    try expect(")", "to end argument list")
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
                try expect(")", "to end argument list")
                return .call(.name(name), args)
            }
            return .name(name)
        case .punct(let p):
            return try primaryPunct(p)
        case .eof:
            throw ParseError(message: "expected expression, found end of file")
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
                throw ParseError(message: "expected member name following '.', found \(found())")
            }
            _ = bump()
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")", "to end argument list")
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
            try expect(")", "to match '('")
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
            try expect(")", "to end argument list")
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
                try expect(":", "between dictionary key and value")
                keys.append(x)
                values.append(try expr())
            } else {
                elems.append(x)
            }
            if !eat(",") {
                break
            }
        }
        try expect("]", "to end collection literal")
        return keys.isEmpty ? .array(elems) : .dict(keys, values)
    }

    mutating func identName(_ what: String) throws -> String {
        let n = identAt(0)
        if n.isEmpty {
            throw ParseError(message: "expected \(what), found \(found())")
        }
        if n == "try" {
            throw ParseError(message: "keyword 'try' cannot be used as an identifier here")
        }
        _ = bump()
        return n
    }

    // A protocol in a conformance list: `@unchecked Sendable` is `Sendable`.
    mutating func protocolName() throws -> String {
        if isIdent("@unchecked") && identAt(1) == "Sendable" {
            _ = bump()
            unchecked = true
        }
        return try identName("protocol name")
    }

    // Records that type `name` was declared `@unchecked Sendable`, if its
    // conformance list said so.
    mutating func noteUnchecked(_ name: String) {
        if unchecked {
            unchecked = false
            uncheckedSendable.append(name)
        }
    }

    // `nonisolated` or `nonisolated(unsafe)` before a declaration: "",
    // "nonisolated" or "unsafe".
    mutating func nonisolatedModifier() -> String {
        if !isIdent("nonisolated") {
            return ""
        }
        let unsafe = isPunctAt(1, "(") && identAt(2) == "unsafe" && isPunctAt(3, ")")
        let next = unsafe ? 4 : 1
        let decl =
            ["func", "var", "let", "init"].contains(punctAt(next))
            || ["static", "subscript", "final"].contains(identAt(next))
        if !decl || toks[pos + next].newlineBefore {
            return ""
        }
        for _ in 0..<next {
            _ = bump()
        }
        return unsafe ? "unsafe" : "nonisolated"
    }

    mutating func protocolList() throws -> [String] {
        var out = [try identName("protocol name")]
        while eat("&") {
            out.append(try identName("protocol name"))
        }
        return out
    }

    // The `>` closing generic arguments, splitting a `>>` token.
    mutating func closeAngle() throws {
        if isPunct(">>") {
            // Two tokens from now on, so that parsing again from an earlier
            // position sees both.
            let first = Token(tok: .punct(">"), newlineBefore: toks[pos].newlineBefore, spaceBefore: toks[pos].spaceBefore)
            toks[pos] = Token(tok: .punct(">"), newlineBefore: false, spaceBefore: false)
            toks.insert(first, at: pos)
            pos += 1
            return
        }
        try expect(">", "to end generic argument list")
    }

    mutating func typeRef() throws -> TypeRef {
        while identAt(0).hasPrefix("@") {
            let convention = identAt(0) == "@convention"
            _ = bump()
            if convention && isPunctAt(0, "(") && isPunctAt(2, ")") {
                _ = bump()
                _ = bump()
                _ = bump()
            }
        }
        // `sending T`
        if isIdent("sending") && (!identAt(1).isEmpty || isPunctAt(1, "(") || isPunctAt(1, "["))
            && !toks[pos + 1].newlineBefore
        {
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
                // `(borrowing T) -> R`: closure parameters are borrowed anyway.
                if isIdent("borrowing") && !identAt(1).isEmpty {
                    _ = bump()
                }
                elems.append(try typeRef())
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to end tuple type")
            var effects = ""
            if isIdent("async") && (isPunctAt(1, "->") || identAt(1) == "throws") {
                _ = bump()
                effects = "async"
            }
            if isIdent("throws") && isPunctAt(1, "->") {
                _ = bump()
                effects += effects.isEmpty ? "throws" : " throws"
            }
            if eat("->") {
                return .function(elems, try typeRef(), effects)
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
                try expect("]", "to end dictionary type")
                t = .dict(elem, value)
            } else {
                try expect("]", "to end array type")
                t = .array(elem)
            }
        } else if (isIdent("any") || isIdent("some")) && !identAt(1).isEmpty && !toks[pos + 1].newlineBefore {
            let any = isIdent("any")
            _ = bump()
            let protocols = try protocolList()
            t = any ? .existential(protocols) : .opaque(protocols)
        } else {
            let name = try identName("type name")
            let angle = isPunct("<") && !token().spaceBefore
            var count = ""
            if name == "InlineArray" && angle {
                switch toks[pos + 1].tok {
                case .int(let text): count = text
                default: break
                }
            }
            if !count.isEmpty {
                // `InlineArray<3, Int>`: the library's `__InlineArray3<Int>`.
                _ = bump()
                _ = bump()
                guard let n = Int(count), n <= 1048576 else {
                    throw ParseError(message: "an 'InlineArray' holds at most 1048576 elements here")
                }
                try expect(",", "between an inline array's count and element type")
                let elem = try typeRef()
                try closeAngle()
                t = .generic("__InlineArray\(n)", [elem])
                if !inlineArrays.contains(n) {
                    inlineArrays.append(n)
                }
            } else if name == "Dictionary" && angle {
                _ = bump()
                let k = try typeRef()
                try expect(",", "between dictionary key and value types")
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
                // The library's ranges hold integers: `Range<Int>` is `Range`.
                if name == "Range" || name == "ClosedRange" {
                    // Ranges of `Double` are library structs of their own.
                    if args.count == 1, case .name(let a) = args[0], a == "Double" {
                        return .name(name == "Range" ? "__DoubleRange" : "__DoubleClosedRange")
                    }
                    guard args.count == 1, case .name(let a) = args[0], a == "Int" else {
                        throw ParseError(message: "only '\(name)<Int>' is supported yet")
                    }
                    return .name(name)
                }
                t = .generic(name, args)
            } else {
                // `C.Item`: an associated or nested type.
                var full = name
                while isPunct(".") && !token().spaceBefore && identAt(1).first?.isUppercase == true {
                    _ = bump()
                    full += "." + (try identName("member type name"))
                }
                // `String.Index` is the library's `__StringIndex`.
                if full == "String.Index" || full == "Substring.Index" {
                    full = "__StringIndex"
                }
                t = .name(full)
            }
        }
        // `Int??` lexes as the `??` operator.
        while (isPunct("?") || isPunct("??")) && !token().spaceBefore {
            let double = isPunct("??")
            _ = bump()
            if double {
                t = .optional(t)
            }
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
            // An operator as a function: `reduce(0, +)` is `{ $0 + $1 }`.
            if let op = binaryOperator(), isPunctAt(1, ")") || isPunctAt(1, ",") {
                _ = bump()
                let body = Stmt.expr(.binary(op, .name("$0"), .name("$1")))
                args.append(Arg(label: label, value: .closure(Closure(params: [], implicitParams: true, ret: nil, body: [body]))))
            } else {
                args.append(Arg(label: label, value: try expr()))
            }
            if !eat(",") {
                break
            }
        }
        return args
    }

    // A file's declarations and statements, up to the end of the input.
    mutating func file() throws -> File {
        var out: [Item] = []
        while !atEnd() {
            out += nested
            nested = []
            if eat(";") {
                continue
            }
            if try importDecl() {
                continue
            }
            _ = nonisolatedModifier()
            if isIdent("@_expose") {
                _ = bump()
                try expect("(", "after '@_expose'")
                let target = try identName("'wasm'")
                if target != "wasm" {
                    throw ParseError(message: "unsupported '@_expose' target '\(target)' (expected 'wasm')")
                }
                var ename = ""
                if eat(",") {
                    switch bump() {
                    case .str(let parts) where parts.count == 1:
                        switch parts[0] {
                        case .lit(let n) where !n.isEmpty:
                            ename = n
                        default:
                            throw ParseError(message: "expected a string literal naming the export")
                        }
                    default:
                        throw ParseError(message: "expected a string literal naming the export")
                    }
                }
                try expect(")", "to end '@_expose'")
                if !isPunct("func") {
                    throw ParseError(message: "'@_expose(wasm)' must be followed by a top-level 'func'")
                }
                let f = try funcDecl()
                if !f.generics.isEmpty {
                    throw ParseError(message: "'@_expose(wasm)' cannot export a generic function")
                }
                exposes.append(ename.isEmpty ? f.name : ename)
                exposed.append(f.name)
                out.append(.function(f))
                try endOfStmt()
                continue
            }
            if isIdent("@_extern") {
                _ = bump()
                try expect("(", "after '@_extern'")
                let convention = try identName("'c' or 'wasm'")
                if convention != "c" {
                    throw ParseError(message: "unsupported '@_extern' convention '\(convention)' (expected 'c' or 'wasm')")
                }
                var cname = ""
                if eat(",") {
                    switch bump() {
                    case .str(let parts) where parts.count == 1:
                        switch parts[0] {
                        case .lit(let n) where !n.isEmpty:
                            cname = n
                        default:
                            throw ParseError(message: "expected a string literal naming the C symbol")
                        }
                    default:
                        throw ParseError(message: "expected a string literal naming the C symbol")
                    }
                }
                try expect(")", "to end '@_extern'")
                if !isPunct("func") {
                    throw ParseError(message: "'@_extern(c)' must be followed by a top-level 'func'")
                }
                pendingExtern = true
                var f = try funcDecl()
                f.externC = cname.isEmpty ? f.name : cname
                out.append(.function(f))
                try endOfStmt()
            } else if isIdent("@Test") {
                _ = bump()
                var display: String? = nil
                if eat("(") {
                    switch bump() {
                    case .str(let parts) where parts.count <= 1:
                        display = ""
                        for p in parts {
                            switch p {
                            case .lit(let s):
                                display = s
                            case .interp:
                                throw ParseError(message: "expected a string literal naming the test")
                            }
                        }
                    default:
                        throw ParseError(message: "expected a string literal naming the test")
                    }
                    try expect(")", "to end '@Test' arguments")
                }
                if !isPunct("func") {
                    throw ParseError(message: "'@Test' must be followed by a top-level 'func'")
                }
                let f = try funcDecl()
                if !f.params.isEmpty || !f.generics.isEmpty {
                    throw ParseError(message: "a test function cannot take parameters")
                }
                tests.append(TestDecl(name: f.name, display: display, throwing: f.throwing))
                out.append(.function(f))
                try endOfStmt()
            } else if isPunct("func") {
                out.append(.function(try funcDecl()))
                try endOfStmt()
            } else if isPunct("mutating") {
                throw ParseError(message: "'mutating' is only valid on methods")
            } else if isIdent("typealias") {
                _ = bump()
                let name = try identName("type alias name")
                try expect("=", "in type alias")
                out.append(.typeAlias(name, try typeRef()))
                try endOfStmt()
            } else if isIdent("protocol") {
                out.append(.protocolDecl(try protocolDecl()))
                try endOfStmt()
            } else if isIdent("extension") {
                out.append(.extensionDecl(try extensionDecl()))
                try endOfStmt()
            } else if atEnum() {
                out.append(.enumDecl(try enumDecl()))
                try endOfStmt()
            } else if isPunct("struct") {
                out.append(.typeDecl(try structDecl()))
                try endOfStmt()
            } else if isIdent("class") || (isIdent("actor") && !identAt(1).isEmpty)
                || (isIdent("final") && identAt(1) == "class")
            {
                out.append(.typeDecl(try classDecl()))
                try endOfStmt()
            } else {
                out.append(.statement(try stmt()))
            }
        }
        out += nested
        nested = []
        return File(
            items: out, imports: imports, tests: tests, exposes: exposes, exposed: exposed,
            uncheckedSendable: uncheckedSendable, finalClasses: finalClasses, inlineArrays: inlineArrays)
    }

    // `import M`; only the modules tinyswift provides parse.
    mutating func importDecl() throws -> Bool {
        let testable = isIdent("@testable") && identAt(1) == "import"
        if !testable && !isIdent("import") {
            return false
        }
        if testable {
            _ = bump()
        }
        _ = bump()
        let name = try identName("module name")
        if name == "Foundation" || name == "_Volatile" || name == "Synchronization" {
            imports.append(name)
        } else if !testable && name != "Testing" {
            throw ParseError(message: "no such module '\(name)'")
        }
        try endOfStmt()
        return true
    }

    func atEnum() -> Bool {
        return isPunct("enum") || (isIdent("indirect") && isPunctAt(1, "enum"))
    }

    mutating func nameList() throws -> [String] {
        var out = [try protocolName()]
        while eat(",") {
            out.append(try protocolName())
        }
        return out
    }

    mutating func enumDecl() throws -> EnumDecl {
        let indirect = isIdent("indirect")
        if indirect {
            _ = bump()
        }
        try expect("enum")
        let name = nestPrefix + (try identName("enum name"))
        let generics = try genericParams()
        var rawType: TypeRef? = nil
        var conforms: [String] = []
        var noncopyable = false
        if eat(":") {
            while true {
                if eat("~") {
                    let p = try identName("protocol name")
                    if p != "Copyable" {
                        throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is")
                    }
                    noncopyable = true
                } else if rawType == nil && conforms.isEmpty {
                    rawType = try typeRef()
                } else {
                    conforms.append(try protocolName())
                }
                if !eat(",") {
                    break
                }
            }
        }
        noteUnchecked(name)
        aliasOwner = name
        aliasOwnerGeneric = !generics.isEmpty
        var body = try typeBody("enum")
        for m in body.methods where m.kind == "deinit" {
            if noncopyable {
                throw ParseError(message: "deinitializers are not yet supported on noncopyable enums")
            }
            throw ParseError(message: "deinitializer cannot be declared in enum '\(name)' that conforms to 'Copyable'")
        }
        if indirect {
            for i in 0..<body.cases.count {
                body.cases[i].indirect = true
            }
        }
        var d = EnumDecl(name: name, generics: generics, rawType: rawType, conforms: conforms, body: body)
        d.noncopyable = noncopyable
        return d
    }

    mutating func structDecl() throws -> TypeDecl {
        try expect("struct")
        let name = nestPrefix + (try identName("struct name"))
        let generics = try genericParams()
        var conforms: [String] = []
        var noncopyable = false
        if eat(":") {
            while true {
                if eat("~") {
                    let p = try identName("protocol name")
                    if p != "Copyable" {
                        throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is")
                    }
                    noncopyable = true
                } else {
                    conforms.append(try protocolName())
                }
                if !eat(",") {
                    break
                }
            }
        }
        noteUnchecked(name)
        aliasOwner = name
        aliasOwnerGeneric = !generics.isEmpty
        sawDiscard = false
        sawReplacedSelf = false
        var body = try typeBody("struct")
        var deinitIndex = -1
        for i in 0..<body.methods.count where body.methods[i].kind == "deinit" {
            deinitIndex = i
        }
        if deinitIndex >= 0 && !noncopyable {
            throw ParseError(message: "deinitializer cannot be declared in struct '\(name)' that conforms to 'Copyable'")
        }
        for m in body.methods where m.consuming && !noncopyable {
            throw ParseError(message: "'consuming' methods are only supported in noncopyable structs and enums")
        }
        let replaced = sawReplacedSelf && noncopyable && deinitIndex >= 0
        sawReplacedSelf = false
        if sawDiscard || replaced {
            sawDiscard = false
            if deinitIndex < 0 {
                throw ParseError(message: "'discard' requires a deinitializer in '\(name)'")
            }
            // `discard self` sets a hidden flag that the deinitializer checks first.
            body.fields.append(
                Field(mutable: true, ownership: "", name: "$discarded", type: .name("Bool"), defaultValue: .bool(false)))
            let old = body.methods[deinitIndex]
            let check = Stmt.ifStmt([.expr(.unary("!", .member(.selfRef, "$discarded")))], old.body, nil)
            var wrapped = FuncDecl(
                name: old.name, generics: old.generics, params: old.params, isAsync: old.isAsync,
                throwing: old.throwing, throwsType: old.throwsType, ret: old.ret, body: [check])
            wrapped.kind = old.kind
            body.methods[deinitIndex] = wrapped
        }
        if noncopyable {
            if let p = conforms.first {
                throw ParseError(message: "noncopyable struct '\(name)' cannot conform to '\(p)' yet")
            }
            if !body.methods.contains(where: { $0.kind == "init" }) {
                body.methods.append(memberwiseInit(body.fields))
            }
        }
        return TypeDecl(
            kind: "struct", name: name, generics: generics, superclass: nil, conforms: conforms,
            noncopyable: noncopyable, body: body)
    }

    mutating func classDecl() throws -> TypeDecl {
        let isFinal = isIdent("final")
        if isFinal {
            _ = bump()
        }
        let kind = identAt(0)
        _ = bump()
        let name = nestPrefix + (try identName("class name"))
        if isFinal {
            finalClasses.append(name)
        }
        let generics = try genericParams()
        var conforms: [String] = []
        if eat(":") {
            conforms = try nameList()
        }
        var superclass: String? = nil
        if !conforms.isEmpty {
            superclass = conforms.removeFirst()
        }
        noteUnchecked(name)
        aliasOwner = name
        aliasOwnerGeneric = !generics.isEmpty
        let body = try typeBody("class")
        return TypeDecl(
            kind: kind, name: name, generics: generics, superclass: superclass, conforms: conforms,
            noncopyable: false, body: body)
    }

    mutating func extensionDecl() throws -> TypeDecl {
        _ = bump()
        var target = try identName("type name")
        while isPunct(".") && !identAt(1).isEmpty {
            _ = bump()
            target += "." + (try identName("type name"))
        }
        if isPunct("<") {
            throw ParseError(message: "extensions of a specialized generic type are not supported yet")
        }
        var conforms: [String] = []
        if eat(":") {
            conforms = try nameList()
        }
        noteUnchecked(target)
        if isPunct("where") {
            if conforms != ["Copyable"] {
                throw ParseError(message: "constrained extensions are not supported yet")
            }
            // A conditional `Copyable` conformance.
            _ = bump()
            var params: [String] = []
            while true {
                params.append(try identName("generic parameter name"))
                try expect(":", "after the generic parameter")
                if try identName("protocol name") != "Copyable" {
                    throw ParseError(message: "a conditional 'Copyable' conformance may only require 'Copyable'")
                }
                if !eat(",") {
                    break
                }
            }
            try expect("{", "to start the extension body")
            if !isPunct("}") {
                throw ParseError(message: "members in a conditional 'Copyable' extension are not supported yet")
            }
            _ = bump()
            return TypeDecl(
                kind: "extension", name: target, generics: [], superclass: nil, conforms: conforms,
                noncopyable: false, body: TypeBody(), copyableWhere: params)
        }
        aliasOwner = target
        aliasOwnerGeneric = false
        let body = try typeBody("extension")
        return TypeDecl(
            kind: "extension", name: target, generics: [], superclass: nil, conforms: conforms, noncopyable: false,
            body: body)
    }

    // `throws`, `throws(E)`, `rethrows` or nothing: whether the function
    // throws, and its error type.
    mutating func throwsClause() throws -> (Bool, TypeRef?) {
        if isIdent("throws") {
            _ = bump()
            if isPunct("(") && !token().spaceBefore {
                _ = bump()
                let t = try typeRef()
                try expect(")", "after thrown error type")
                return (true, t)
            }
            return (true, nil)
        }
        if isIdent("rethrows") {
            // Marked with the error type name `rethrows`, as the compiler does.
            _ = bump()
            return (true, .name("rethrows"))
        }
        return (false, nil)
    }

    mutating func protocolDecl() throws -> ProtocolDecl {
        _ = bump()
        let name = try identName("protocol name")
        var parents: [String] = []
        if eat(":") {
            parents = try nameList()
        }
        try expect("{", "to start protocol body")
        var funcs: [FuncDecl] = []
        var props: [PropReq] = []
        var assoc: [AssocType] = []
        while true {
            if eat(";") {
                continue
            }
            if eat("}") {
                break
            }
            if isIdent("associatedtype") {
                _ = bump()
                let aname = try identName("associated type name")
                var constraints: [String] = []
                if eat(":") {
                    constraints = try protocolList()
                }
                if isPunct("=") {
                    throw ParseError(message: "default associated types are not supported yet")
                }
                assoc.append(AssocType(name: aname, constraints: constraints))
                continue
            }
            let isStatic = isIdent("static")
            if isStatic {
                _ = bump()
            }
            let isMutating = eat("mutating")
            if eat("func") {
                let fname = try identName("function name")
                if isPunct("<") {
                    throw ParseError(message: "generic protocol requirements are not supported yet")
                }
                let params = try funcParams()
                let isAsync = isIdent("async")
                if isAsync {
                    _ = bump()
                }
                let (throwing, throwsType) = try throwsClause()
                var ret: TypeRef? = nil
                if eat("->") {
                    ret = try typeRef()
                }
                if isPunct("{") {
                    throw ParseError(message: "protocol methods must not have bodies")
                }
                var f = FuncDecl(
                    name: fname, generics: [], params: params, isAsync: isAsync, throwing: throwing,
                    throwsType: throwsType,
                    ret: ret, body: [])
                f.isMutating = isMutating
                f.kind = isStatic ? "static" : "normal"
                funcs.append(f)
            } else if isPunct("init") && !isStatic {
                _ = bump()
                let params = try funcParams()
                let (throwing, throwsType) = try throwsClause()
                var f = FuncDecl(
                    name: "init", generics: [], params: params, isAsync: false, throwing: throwing, throwsType: throwsType,
                    ret: nil, body: [])
                f.isMutating = true
                f.kind = "init"
                funcs.append(f)
            } else if eat("var") {
                let pname = try identName("property name")
                try expect(":", "after property name")
                let ty = try typeRef()
                try expect("{", "for property requirement ('{ get }' or '{ get set }')")
                var settable = false
                while !identAt(0).isEmpty {
                    let w = identAt(0)
                    if w == "set" {
                        settable = true
                    } else if w != "get" {
                        throw ParseError(message: "expected 'get' or 'set' in property requirement")
                    }
                    _ = bump()
                }
                try expect("}", "to end property requirement")
                props.append(PropReq(name: pname, type: ty, settable: settable, isStatic: isStatic))
            } else if isPunct("let") {
                throw ParseError(
                    message:
                    "protocols cannot require properties to be immutable; declare read-only properties by using 'var' with a '{ get }' specifier"
                )
            } else {
                throw ParseError(message: "expected a requirement in protocol body, found \(found())")
            }
            try endOfStmt()
        }
        return ProtocolDecl(name: name, parents: parents, funcs: funcs, props: props, assoc: assoc)
    }

    // `lazy var x: T = e` in a class becomes a hidden `T?` property and a
    // computed one, which works the value out when it is first read.
    mutating func lazyProperty(_ inClass: Bool, _ body: inout TypeBody) throws {
        _ = bump()
        _ = bump()
        let name = try identName("property name")
        if !inClass {
            throw ParseError(message: "'lazy' properties are only supported in classes for now")
        }
        if !isPunct(":") {
            throw ParseError(message: "a 'lazy' property needs a type annotation here")
        }
        _ = bump()
        let ty = try typeRef()
        try expect("=", "to give the 'lazy' property its value")
        let value = try expr()
        let slot = Expr.member(.selfRef, "$lazy_" + name)
        let made = Expr.name("$lazyValue")
        body.fields.append(
            Field(mutable: true, ownership: "", name: "$lazy_" + name, type: .optional(ty), defaultValue: .null))
        let getter: [Stmt] = [
                .ifStmt([.bind(false, "$lazyValue", slot)], [.returnStmt(made)], nil),
                .varDecl(false, "$lazyValue", ty, value),
                .assign(slot, "=", made),
                .returnStmt(made),
        ]
        body.methods.append(accessorDecl(name, ty, [], getter, "getter"))
        let param = FuncParam(
            label: nil, name: "newValue", type: ty, defaultValue: nil, isInout: false, convention: "")
        var setter = accessorDecl(name, nil, [param], [.assign(slot, "=", .name("newValue"))], "setter")
        setter.isMutating = true
        body.methods.append(setter)
    }

    // The `{ members }` of a struct, class, enum or extension.
    mutating func typeBody(_ kind: String) throws -> TypeBody {
        try expect("{", "to start \(kind) body")
        var body = TypeBody()
        var overriding = -1
        // Whether the previous member was `nonisolated`, and what it starts at.
        var nonisolated = ""
        var firstMethod = 0
        var firstField = 0
        var indirectCase = false
        while true {
            // Mark what the previous member (if it had `override`) declared.
            if overriding >= 0 {
                for i in overriding..<body.methods.count {
                    body.methods[i].isOverride = true
                }
                overriding = -1
            }
            if !nonisolated.isEmpty {
                for k in firstField..<body.fields.count where body.fields[k].mutable && nonisolated != "unsafe" {
                    throw ParseError(message: "'nonisolated' cannot be applied to mutable stored properties")
                }
                for k in firstMethod..<body.methods.count {
                    body.methods[k].nonisolated = true
                }
            }
            var isOverride = false
            while kind == "class" && (isIdent("final") || isIdent("override")) {
                isOverride = isOverride || isIdent("override")
                _ = bump()
            }
            if isOverride {
                overriding = body.methods.count
            }
            nonisolated = nonisolatedModifier()
            firstMethod = body.methods.count
            firstField = body.fields.count
            if isIdent("typealias") {
                _ = bump()
                let name = try identName("type alias name")
                try expect("=", "in type alias")
                let ty = try typeRef()
                if aliasOwner.isEmpty || aliasOwnerGeneric {
                    throw ParseError(message: "type aliases inside generic types are not supported yet")
                }
                nested.append(.typeAlias(aliasOwner + "." + name, ty))
                continue
            }
            let nestedClass = (isIdent("class") || isIdent("actor")) && !identAt(1).isEmpty
            if isPunct("struct") || atEnum() || nestedClass {
                if aliasOwner.isEmpty || aliasOwnerGeneric {
                    throw ParseError(message: "types nested in generic types are not supported yet")
                }
                let owner = aliasOwner
                let prefix = nestPrefix
                nestPrefix = owner + "."
                let discard = sawDiscard
                let replacedSelf = sawReplacedSelf
                var item = Item.statement(.expr(.null))
                if isPunct("struct") {
                    item = .typeDecl(try structDecl())
                } else if atEnum() {
                    item = .enumDecl(try enumDecl())
                } else {
                    item = .typeDecl(try classDecl())
                }
                nestPrefix = prefix
                aliasOwner = owner
                aliasOwnerGeneric = false
                sawDiscard = discard
                sawReplacedSelf = replacedSelf
                nested.append(item)
                try endOfStmt()
                continue
            }
            let isStatic = isIdent("static")
            if isStatic {
                _ = bump()
            }
            if !isStatic && isIdent("lazy") && isPunctAt(1, "var") {
                try lazyProperty(kind == "class", &body)
                try endOfStmt()
                continue
            }
            var ownership = ""
            if !isStatic && (isIdent("weak") || isIdent("unowned")) && (isPunctAt(1, "var") || isPunctAt(1, "let")) {
                ownership = identAt(0)
                _ = bump()
                if kind != "class" {
                    throw ParseError(message: "'\(ownership)' properties are only supported in classes for now")
                }
                if ownership == "weak" && isPunct("let") {
                    throw ParseError(message: "'weak' must be a mutable variable")
                }
            }
            if isIdent("deinit") && !isStatic {
                _ = bump()
                if kind != "class" && kind != "struct" && kind != "enum" {
                    throw ParseError(message: "deinitializers may only be declared within a class")
                }
                var f = FuncDecl(
                    name: "deinit", generics: [], params: [], isAsync: false, throwing: false, throwsType: nil,
                    ret: nil, body: try functionBody())
                f.kind = "deinit"
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("}") && !isStatic {
                _ = bump()
                return body
            } else if isPunct(";") && !isStatic {
                _ = bump()
            } else if isIdent("indirect") && kind == "enum" && !isStatic && isPunctAt(1, "case") {
                _ = bump()
                indirectCase = true
                continue
            } else if isPunct("case") && kind == "enum" && !isStatic {
                _ = bump()
                let indirect = indirectCase
                indirectCase = false
                while true {
                    let cname = try identName("enum case name")
                    var labels: [String] = []
                    var payload: [TypeRef] = []
                    if isPunct("(") && !token().newlineBefore {
                        _ = bump()
                        while !isPunct(")") {
                            var label = ""
                            if !identAt(0).isEmpty && isPunctAt(1, ":") {
                                label = identAt(0)
                                _ = bump()
                                _ = bump()
                            }
                            labels.append(label)
                            payload.append(try typeRef())
                            if !eat(",") {
                                break
                            }
                        }
                        try expect(")", "to end associated values")
                    }
                    var raw: Expr? = nil
                    if eat("=") {
                        raw = try unary()
                    }
                    body.cases.append(
                        EnumCase(name: cname, labels: labels, payload: payload, raw: raw, indirect: indirect))
                    if !eat(",") {
                        break
                    }
                }
                try endOfStmt()
            } else if isPunct("let") || isPunct("var") {
                let mutable = isPunct("var")
                _ = bump()
                let fname = try identName("property name")
                var ty: TypeRef? = nil
                if eat(":") {
                    ty = try typeRef()
                }
                if isPunct("{") {
                    guard let t = ty else {
                        throw ParseError(message: "computed property must have an explicit type")
                    }
                    if !mutable {
                        throw ParseError(message: "'let' declarations cannot be computed properties")
                    }
                    try computed(&body, fname, t, isStatic)
                    try endOfStmt()
                    continue
                }
                var value: Expr? = nil
                if eat("=") {
                    value = try expr()
                }
                if ty == nil && value == nil {
                    throw ParseError(message: "type annotation missing in pattern")
                }
                if isStatic {
                    guard let v = value else {
                        throw ParseError(message: "'static var' declaration requires an initializer expression")
                    }
                    body.statics.append(StaticDecl(mutable: mutable, name: fname, type: ty, value: v))
                } else if kind == "enum" {
                    throw ParseError(message: "enums must not contain stored properties")
                } else {
                    body.fields.append(
                        Field(mutable: mutable, ownership: ownership, name: fname, type: ty, defaultValue: value))
                }
                try endOfStmt()
            } else if isIdent("subscript") && isPunctAt(1, "(") {
                // `subscript(i: Int) -> T { ... }`: a computed property with
                // parameters, named "subscript".
                _ = bump()
                if isStatic {
                    throw ParseError(message: "static subscripts are not supported yet")
                }
                var params: [FuncParam] = []
                for p in try funcParams() {
                    if p.isInout || p.defaultValue != nil {
                        throw ParseError(message: "this subscript parameter is not supported yet")
                    }
                    // No argument label unless one is written.
                    let label = p.label == p.name ? nil : p.label
                    params.append(
                        FuncParam(
                            label: label, name: p.name, type: p.type, defaultValue: nil, isInout: false,
                            convention: p.convention))
                }
                try expect("->", "after subscript parameters")
                let ty = try typeRef()
                if !isPunct("{") {
                    throw ParseError(message: "expected '{' to start subscript body")
                }
                try computed(&body, "subscript", ty, false, params)
                try endOfStmt()
            } else if isPunct("func") {
                var f = try funcDecl()
                if isStatic {
                    f.kind = "static"
                }
                body.methods.append(f)
                try endOfStmt()
            } else if (isIdent("consuming") || isIdent("borrowing")) && !isStatic && isPunctAt(1, "func") {
                let word = identAt(0)
                _ = bump()
                if kind != "struct" && kind != "enum" {
                    throw ParseError(message: "'\(word)' methods are only supported in noncopyable structs and enums")
                }
                var f = try funcDecl()
                f.consuming = word == "consuming"
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("mutating") && !isStatic {
                _ = bump()
                if kind == "class" {
                    throw ParseError(message: "'mutating' is not valid on methods in classes")
                }
                if !isPunct("func") {
                    throw ParseError(message: "expected 'func' after 'mutating'")
                }
                var f = try funcDecl()
                f.isMutating = true
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("init") && !isStatic {
                _ = bump()
                if isPunct("?") || isPunct("!") {
                    throw ParseError(message: "failable initializers are not supported yet")
                }
                let params = try funcParams()
                var throwing = false
                var throwsType: TypeRef? = nil
                if isIdent("throws") {
                    _ = bump()
                    throwing = true
                    if isPunct("(") && !token().spaceBefore {
                        _ = bump()
                        throwsType = try typeRef()
                        try expect(")", "to end tuple pattern")
                    }
                } else if isIdent("rethrows") {
                    // Marked with the error type name `rethrows`, as the compiler does.
                    _ = bump()
                    throwing = true
                    throwsType = .name("rethrows")
                }
                var f = FuncDecl(
                    name: "init", generics: [], params: params, isAsync: false, throwing: throwing,
                    throwsType: throwsType, ret: nil, body: try functionBody())
                f.kind = "init"
                f.isMutating = kind != "class"
                body.methods.append(f)
                try endOfStmt()
            } else if atEnd() {
                throw ParseError(message: "expected '}' at end of \(kind)")
            } else {
                throw ParseError(message: "expected a declaration in \(kind), found \(found())")
            }
        }
    }

    // `var name: T { get-body }` or `{ get { } set { } }`.
    mutating func computed(
        _ body: inout TypeBody, _ name: String, _ ty: TypeRef, _ isStatic: Bool, _ index: [FuncParam] = []
    ) throws {
        let accessor = identAt(1) == "get" || identAt(1) == "set"
        if accessor && (isPunctAt(2, "{") || isPunctAt(2, "(")) {
            _ = bump()
            var getter: [Stmt]? = nil
            var setter: [Stmt]? = nil
            var setterName = "newValue"
            while !isPunct("}") {
                let acc = try identName("'get' or 'set'")
                if acc == "get" {
                    getter = try functionBody()
                } else if acc == "set" {
                    if eat("(") {
                        setterName = try identName("setter parameter name")
                        try expect(")", "after setter parameter")
                    }
                    setter = try functionBody()
                } else {
                    throw ParseError(message: "expected 'get' or 'set' accessor")
                }
                _ = eat(";")
            }
            _ = bump()
            guard let g = getter else {
                throw ParseError(message: "computed property must have a getter")
            }
            body.methods.append(accessorDecl(name, ty, index, g, isStatic ? "staticGetter" : "getter"))
            if let s = setter {
                if isStatic {
                    throw ParseError(message: "static computed properties with a setter are not supported yet")
                }
                let param = FuncParam(
                    label: nil, name: setterName, type: ty, defaultValue: nil, isInout: false, convention: "")
                var f = accessorDecl(name, nil, index + [param], s, "setter")
                f.isMutating = true
                body.methods.append(f)
            }
        } else {
            body.methods.append(accessorDecl(name, ty, index, try functionBody(), isStatic ? "staticGetter" : "getter"))
        }
    }

    func accessorDecl(_ name: String, _ ret: TypeRef?, _ params: [FuncParam], _ body: [Stmt], _ kind: String)
        -> FuncDecl
    {
        var f = FuncDecl(
            name: name, generics: [], params: params, isAsync: false, throwing: false, throwsType: nil, ret: ret,
            body: body)
        f.kind = kind
        return f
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
            name = try identName("function name")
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
        let (throwing, throwsType) = try throwsClause()
        var ret: TypeRef? = nil
        if eat("->") {
            ret = try typeRef()
        }
        try whereClause(&generics)
        var body: [Stmt] = []
        if pendingExtern {
            pendingExtern = false
            if isPunct("{") {
                throw ParseError(message: "an '@_extern(c)' function cannot have a body")
            }
        } else {
            body = try functionBody()
        }
        return FuncDecl(
            name: name, generics: generics, params: params, isAsync: isAsync, throwing: throwing,
            throwsType: throwsType, ret: ret, body: body)
    }

    // `<T, U: P & Q>` after a declaration's name, if present.
    mutating func genericParams() throws -> [GenericParam] {
        var out: [GenericParam] = []
        if !eat("<") {
            return out
        }
        while true {
            let name = try identName("generic parameter name")
            var constraints: [String] = []
            var noncopyable = false
            if eat(":") {
                while true {
                    if eat("~") {
                        let p = try identName("protocol name")
                        if p != "Copyable" {
                            throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is")
                        }
                        noncopyable = true
                    } else {
                        constraints.append(try identName("protocol name"))
                    }
                    if !eat("&") {
                        break
                    }
                }
            }
            var g = GenericParam(name: name, constraints: constraints, assocReqs: [])
            g.noncopyable = noncopyable
            out.append(g)
            if !eat(",") {
                break
            }
        }
        try expect(">", "to end generic parameter list")
        return out
    }

    // `where T: P, C.Item == U`, adding the requirements to `generics`.
    mutating func whereClause(_ generics: inout [GenericParam]) throws {
        if !eat("where") {
            return
        }
        while true {
            let name = try identName("generic parameter name")
            var member = ""
            if eat(".") {
                member = try identName("associated type name")
            }
            var index = -1
            for i in 0..<generics.count where index < 0 && generics[i].name == name {
                index = i
            }
            if index < 0 {
                throw ParseError(message: "cannot find type '\(name)' in scope")
            }
            if member.isEmpty {
                try expect(":", "in 'where' requirement")
                generics[index].constraints += try protocolList()
            } else if eat("==") {
                generics[index].assocReqs.append(.same(member, try typeRef()))
            } else {
                try expect(":", "in 'where' requirement")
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
        try expect("(", "to start parameter list")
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
                throw ParseError(message: "expected parameter name, found \(found())")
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
            try expect(":", "after parameter name")
            let isInout = isIdent("inout")
            if isInout {
                _ = bump()
            }
            var convention = ""
            if (isIdent("borrowing") || isIdent("consuming")) && !isInout {
                convention = identAt(0)
                _ = bump()
            }
            let escaping = identAt(0) == "@escaping"
            var ty = try typeRef()
            // `xs: Int...`: an array of the arguments.
            let variadic = eat("...")
            if variadic {
                ty = .array(ty)
            }
            var value: Expr? = nil
            if eat("=") {
                value = try expr()
            }
            params.append(
                FuncParam(
                    label: label, name: name, type: ty, defaultValue: value, isInout: isInout,
                    convention: convention, escaping: escaping, variadic: variadic))
            if !eat(",") {
                break
            }
        }
        try expect(")", "to end parameter list")
        return params
    }

    // After `{`: `{ params in body }` or `{ body }`.
    mutating func closureExpr() throws -> Expr {
        var names: [String] = []
        var values: [Expr] = []
        let listed = isPunct("[") && isCaptureList()
        if listed {
            _ = bump()
            while true {
                // `[weak x]` and `[unowned x]` wrap the value in a marker
                // call, as the compiler does.
                if isIdent("weak") || isIdent("unowned") {
                    let marker = isIdent("weak") ? "__tsWeakCapture" : "__tsUnownedCapture"
                    _ = bump()
                    if isPunct("(") {
                        throw ParseError(message: "'unowned(safe)' and 'unowned(unsafe)' are not supported yet")
                    }
                    var name = "self"
                    var value = Expr.selfRef
                    if !eat("self") {
                        name = try identName("captured variable name")
                        value = .name(name)
                    }
                    if eat("=") {
                        value = try expr()
                    }
                    if names.contains(name) {
                        throw ParseError(message: "invalid redeclaration of '\(name)'")
                    }
                    names.append(name)
                    values.append(.call(.name(marker), [Arg(label: "", value: value)]))
                } else if isPunct("self") {
                    // `[self]` only allows implicit `self` in the body.
                    _ = bump()
                } else {
                    let name = try identName("captured variable name")
                    var value = Expr.name(name)
                    if eat("=") {
                        value = try expr()
                    }
                    if names.contains(name) {
                        throw ParseError(message: "invalid redeclaration of '\(name)'")
                    }
                    names.append(name)
                    values.append(value)
                }
                if !eat(",") {
                    break
                }
            }
            try expect("]", "to end the capture list")
        }
        let save = pos
        var params: [Param] = []
        var ret: TypeRef? = nil
        var implicitParams = false
        var throwing = false
        var isAsync = false
        if listed && eat("in") {
        } else if let header = closureHeader() {
            params = header.0
            ret = header.1
            throwing = closureThrows
            isAsync = closureAsync
        } else {
            pos = save
            implicitParams = true
        }
        let saved = noTrailing
        noTrailing = false
        let savedJumps = jumps
        jumps = JumpContext()
        defer {
            noTrailing = saved
            jumps = savedJumps
        }
        let body = try blockRest()
        var c = Closure(params: params, implicitParams: implicitParams, ret: ret, body: body)
        c.throws = throwing
        c.isAsync = isAsync
        c.captureNames = names
        c.captureValues = values
        return .closure(c)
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
                        return isPunctAt(i + 1, "in") || isPunctAt(i + 1, "(")
                            || !identAt(i + 1).isEmpty && !toks[pos + i + 1].newlineBefore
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
        closureAsync = isIdent("async") && (isPunctAt(1, "->") || isPunctAt(1, "in") || identAt(1) == "throws")
        if closureAsync {
            _ = bump()
        }
        closureThrows = isIdent("throws") && (isPunctAt(1, "->") || isPunctAt(1, "in"))
        if closureThrows {
            _ = bump()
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

    // A function's body, where the jumps around it mean nothing.
    mutating func functionBody() throws -> [Stmt] {
        return try blockIn(JumpContext())
    }

    mutating func loopBody() throws -> [Stmt] {
        var inner = jumps
        inner.inLoop = true
        return try blockIn(inner)
    }

    mutating func blockIn(_ context: JumpContext) throws -> [Stmt] {
        let saved = jumps
        jumps = context
        defer { jumps = saved }
        return try block()
    }

    // `break` or `continue` (to `label`, unless that is empty) must have
    // a place to go.
    func checkJump(_ isBreak: Bool, _ label: String) throws {
        let word = isBreak ? "break" : "continue"
        let known = label.isEmpty ? jumps.inLoop || (isBreak && jumps.inSwitch) : jumps.labels.contains(label)
        if known {
            if !isBreak && !label.isEmpty && !jumps.loopLabels.contains(label) {
                throw ParseError(message: "'continue' label '\(label)' does not refer to a loop")
            }
            return
        }
        if jumps.inDefer {
            throw ParseError(message: "'\(word)' cannot transfer control out of a defer statement")
        }
        if label.isEmpty {
            throw ParseError(message: "'\(word)' is only allowed inside a loop")
        }
        throw ParseError(message: "cannot find label '\(label)' in scope")
    }

    mutating func block() throws -> [Stmt] {
        try expect("{", "to start block")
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
                // `guard let self = self`, in a closure that captures `self`
                // weakly.
                var name = "self"
                if !eat("self") {
                    name = try identName("variable name")
                }
                if isPunct(":") {
                    throw ParseError(message: "type annotations in conditions are not supported yet")
                }
                var value = Expr.name(name)
                if name == "self" {
                    value = .selfRef
                }
                if eat("=") {
                    value = try expr()
                }
                out.append(.bind(mutable, name, value))
            } else if eat("case") {
                let p = try pattern("")
                try expect("=", "after 'case' pattern")
                out.append(.match(p, try expr()))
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

    /// `try`/`await` in front of a range operand, as in `for x in try items()`.
    mutating func prefixed() throws -> Expr {
        if unsafeKeyword() {
            _ = bump()
            return try prefixed()
        }
        if isIdent("await") && !awaitIsName() {
            _ = bump()
            return .awaitExpr(try prefixed())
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
            return .tryExpr(kind, try prefixed())
        }
        return try rangeOperand()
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
                    return .varDecl(m, n, ty, .asyncLet(e))
                }
                return s
            default:
                return s
            }
        }
        if isIdent("discard") && isPunctAt(1, "self") {
            _ = bump()
            _ = bump()
            sawDiscard = true
            return .assign(.member(.selfRef, "$discarded"), "=", .bool(true))
        }
        if isPunct("self") && (isPunctAt(1, "=") || (isPunctAt(1, ".") && isPunctAt(2, "init"))) {
            sawReplacedSelf = true
        }
        let label = identAt(0)
        if !label.isEmpty && isPunctAt(1, ":") {
            let isLoop = isPunctAt(2, "while") || isPunctAt(2, "for") || isPunctAt(2, "repeat")
            if !isLoop && !isPunctAt(2, "switch") && !isPunctAt(2, "if") && identAt(2) != "do" {
                throw ParseError(message: "labels are only valid on loops, 'if', 'switch' and 'do' statements")
            }
            if jumps.labels.contains(label) {
                throw ParseError(message: "label '\(label)' cannot be reused on an inner statement")
            }
            _ = bump()
            _ = bump()
            let saved = jumps
            defer { jumps = saved }
            jumps.labels.append(label)
            if isLoop {
                jumps.loopLabels.append(label)
            }
            let body = try stmt()
            // A `for await` loop is a block around a `while`: the label goes on the loop.
            switch body {
            case .block(let stmts):
                if stmts.count == 2 {
                    switch stmts[0] {
                    case .varDecl(_, let name, _, _):
                        if name == "$asyncIterator" {
                            return .block([stmts[0], .labeled(label, stmts[1])])
                        }
                    default:
                        break
                    }
                }
            default:
                break
            }
            return .labeled(label, body)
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
                    names.append(try identName("a name in tuple pattern"))
                }
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to end tuple pattern")
            // `let (a, b): (Int, String) = e` checks `e` against the type.
            var ty: TypeRef? = nil
            if eat(":") {
                ty = try typeRef()
            }
            try expect("=", "after tuple pattern")
            var e = try expr()
            if let t = ty {
                e = .cast(e, "as", t)
            }
            s = .tupleDecl(mutable, names, e)
        } else if isPunct("let") || isPunct("var") {
            let mutable = isPunct("var")
            _ = bump()
            let name = try identName("variable name")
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
            try expect("else", "after 'guard' condition")
            s = .guardStmt(cs, try block())
        } else if eat("repeat") {
            let body = try loopBody()
            try expect("while", "after 'repeat' body")
            s = .repeatWhile(body, try expr())
        } else if eat("while") {
            let cs = try conds()
            return .whileStmt(cs, try loopBody())
        } else if eat("for") {
            return try forStmt()
        } else if eat("return") {
            if jumps.inDefer {
                throw ParseError(message: "'return' cannot transfer control out of a defer statement")
            }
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
            try checkJump(isBreak, target)
            s = isBreak ? .breakStmt(target) : .continueStmt(target)
        } else if isPunct("{") {
            // A closure; the checker rejects it unless it is a
            // single-expression body's value: `{ x in { x + 1 } }`.
            s = .expr(try expr())
        } else if isPunct("func") {
            return .localFunc(try funcDecl())
        } else if isIdent("defer") && isPunctAt(1, "{") {
            _ = bump()
            var inner = JumpContext()
            inner.inDefer = true
            return .deferStmt(try blockIn(inner))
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
        // `for try await x in seq`: an async sequence.
        let tried = isIdent("try") && identAt(1) == "await"
        if tried {
            _ = bump()
        }
        let awaited = isIdent("await") && (!identAt(1).isEmpty || isPunctAt(1, "_") || isPunctAt(1, "("))
        if awaited {
            _ = bump()
        }
        // `for unsafe x in seq`.
        if isIdent("unsafe") && (!identAt(1).isEmpty || isPunctAt(1, "_") || isPunctAt(1, "(")) {
            _ = bump()
        }
        var vars: [String] = []
        var tuple = false
        if eat("(") {
            tuple = true
            vars.append(try loopVar())
            while eat(",") {
                vars.append(try loopVar())
            }
            try expect(")", "to end tuple pattern")
        } else {
            vars.append(try loopVar())
        }
        try expect("in", "after for-in pattern")
        var lo = try prefixed()
        // The sequence was parsed tighter than `??`, comparisons and
        // ternaries, to find a range operator. Without one, the rest of the
        // expression follows: `for x in a ?? b`, `for x in c ? a : b`.
        if !isPunct("..<") && !isPunct("...") {
            let saved = noTrailing
            noTrailing = true
            lo = try binaryRest(lo, Prec.or)
            noTrailing = saved
        }
        if isPunct("?") && token().spaceBefore {
            _ = bump()
            let a = try exprNoTrailing()
            try expect(":", "in ternary expression")
            lo = .ternary(lo, a, try exprNoTrailing())
        }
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
        var body = try loopBody()
        // `for x in r where c { ... }` runs the body only when `c` holds.
        if let c = filter {
            body.insert(.ifStmt([.expr(.unary("!", .paren(c)))], [.continueStmt("")], nil), at: 0)
        }
        if awaited {
            return try forAwait(tried, vars, tuple, lo, body)
        }
        if let h = hi {
            return .forRange(vars[0], lo, h, inclusive, body)
        }
        return .forEach(vars, tuple, lo, body)
    }

    // `for [try] await x in seq { body }` is
    // `{ var it = seq.makeAsyncIterator(); while let x = [try] await it.next() { body } }`
    // (with `try`, `while true { guard let x = try await it.next() else { break } ... }`).
    func forAwait(_ tried: Bool, _ vars: [String], _ tuple: Bool, _ seq: Expr, _ body: [Stmt]) throws -> Stmt {
        if tuple {
            throw ParseError(message: "tuple patterns in 'for await' loops are not supported yet")
        }
        let it = "$asyncIterator"
        let make = Expr.call(.method(seq, "makeAsyncIterator"), [])
        var value = Expr.awaitExpr(.call(.method(.name(it), "next"), []))
        if tried {
            value = .tryExpr("plain", value)
        }
        let name = vars[0] == "_" ? "$asyncElement" : vars[0]
        let cond = Cond.bind(false, name, value)
        var loop: Stmt
        if tried {
            loop = .whileStmt([.expr(.bool(true))], [.guardStmt([cond], [.breakStmt("")])] + body)
        } else {
            loop = .whileStmt([cond], body)
        }
        return .block([.varDecl(true, it, nil, make), loop])
    }

    mutating func loopVar() throws -> String {
        if eat("_") {
            return "_"
        }
        if isIdent("try") {
            _ = bump()
            return "try"
        }
        return try identName("loop variable")
    }

    mutating func switchStmt() throws -> Stmt {
        try expect("switch")
        let subject = try exprNoTrailing()
        try expect("{", "after 'switch' subject")
        let saved = jumps
        jumps.inSwitch = true
        defer { jumps = saved }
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
                if atEnd() {
                    throw ParseError(message: "expected '}' at end of 'switch'")
                }
                throw ParseError(message: "all statements inside a switch must be covered by a 'case' or 'default', found \(found())")
            }
            try expect(":", "after case pattern")
            var stmts: [Stmt] = []
            while !isPunct("case") && !isPunct("default") && !isPunct("}") && !atEnd() {
                if !eat(";") {
                    stmts.append(try stmt())
                }
            }
            if stmts.isEmpty {
                let label = patterns.isEmpty ? "default" : "case"
                throw ParseError(message: "'\(label)' label in a 'switch' must have at least one executable statement")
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
        var p = try patternBase(bind)
        // `let x?` matches a non-nil optional.
        while (isPunct("?") || isPunct("??")) && !token().spaceBefore && optionalBase(p) {
            let double = isPunct("??")
            _ = bump()
            if double {
                p = .optionalSome(p)
            }
            p = .optionalSome(p)
        }
        return p
    }

    func optionalBase(_ p: Pattern) -> Bool {
        switch p {
        case .wildcard, .bind, .enumCase, .optionalSome:
            return true
        default:
            return false
        }
    }

    mutating func patternBase(_ bind: String) throws -> Pattern {
        if eat("_") {
            return .wildcard
        }
        if (isPunct("let") || isPunct("var")) && bind.isEmpty {
            let b = punctAt(0)
            _ = bump()
            return try pattern(b)
        }
        // `(p, q)`: a tuple pattern; `(p)` is just `p`.
        if isPunct("(") && parenPattern() {
            _ = bump()
            var elems: [Pattern] = []
            while !isPunct(")") {
                elems.append(try pattern(bind))
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to end tuple pattern")
            return elems.count == 1 ? elems[0] : .tuple(elems)
        }
        if eat(".") {
            let c = try identName("enum case name")
            let subs = try subpatterns(bind)
            return .enumCase("", c, subs.0, subs.1)
        }
        let n = identAt(0)
        if !n.isEmpty && n.first! >= "A" && n.first! <= "Z" && isPunctAt(1, ".") && !identAt(2).isEmpty {
            _ = bump()
            _ = bump()
            let c = try identName("enum case name")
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

    // Whether the `(` here starts a tuple pattern rather than a
    // parenthesized expression: it holds a top-level comma, `_`, `let`
    // or `var`.
    func parenPattern() -> Bool {
        var depth = 0
        var k = 0
        while true {
            if case .eof = peek(k) {
                return false
            }
            let p = punctAt(k)
            if p == "(" || p == "[" || p == "{" {
                depth += 1
            } else if p == ")" || p == "]" || p == "}" {
                depth -= 1
                if depth == 0 {
                    return false
                }
            } else if depth == 1 && (p == "," || p == "_" || p == "let" || p == "var") {
                return true
            } else if p == ":" {
                return false
            }
            k += 1
        }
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
        try expect(")", "to end pattern")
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
                    throw ParseError(message: "this 'catch' pattern is not supported yet; use 'catch Type.case' or 'catch let e as Type'")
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
    case .checked(_):
        return ""
    case .int(let v):
        return "(int \(v))"
    case .bigInt(let v):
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
    case .consume(let x):
        return "(consume \(sexpr(x)))"
    case .binary(let op, let a, let b):
        return "(\(op) \(sexpr(a)) \(sexpr(b)))"
    case .coalesce(let a, let b):
        return "(?? \(sexpr(a)) \(sexpr(b)))"
    case .ternary(let c, let a, let b):
        return "(?: \(sexpr(c)) \(sexpr(a)) \(sexpr(b)))"
    case .tryExpr(let kind, let x):
        return "(try \(kind) \(sexpr(x)))"
    case .awaitExpr(let x), .asyncLet(let x):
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
        case .match(let p, let e):
            out += " (case \(patternSexpr(p)) \(sexpr(e)))"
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
    case .optionalSome(let sub):
        return "(some \(patternSexpr(sub)))"
    case .tuple(let elems):
        var out = "(tuple"
        for e in elems {
            out += " " + patternSexpr(e)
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

// A method: its kind and flags, then the function.
func methodSexpr(_ f: FuncDecl) -> String {
    var flags = ""
    if f.isMutating {
        flags += " mutating"
    }
    if f.isOverride {
        flags += " override"
    }
    if f.consuming {
        flags += " consuming"
    }
    return "(method \(f.kind)\(flags) \(funcSexpr(f)))"
}

func namesSexpr(_ label: String, _ names: [String]) -> String {
    var out = "(" + label
    for n in names {
        out += " " + n
    }
    return out + ")"
}

func bodySexpr(_ b: TypeBody) -> String {
    var out = "(fields"
    for f in b.fields {
        var value = "_"
        if let v = f.defaultValue {
            value = sexpr(v)
        }
        let own = f.ownership.isEmpty ? "" : " " + f.ownership
        out += " (\(f.mutable ? "var" : "let") \(f.name)\(own) \(optionalType(f.type)) \(value))"
    }
    out += ") (statics"
    for s in b.statics {
        out += " (\(s.mutable ? "var" : "let") \(s.name) \(optionalType(s.type)) \(sexpr(s.value)))"
    }
    out += ") (cases"
    for c in b.cases {
        out += " (\(c.name)\(c.indirect ? " indirect" : "")"
        for i in 0..<c.payload.count {
            out += " (\(c.labels[i].isEmpty ? "_" : c.labels[i]) \(typeSexpr(c.payload[i])))"
        }
        out += optionalExpr(" = ", c.raw) + ")"
    }
    out += ") (methods"
    for m in b.methods {
        out += " " + methodSexpr(m)
    }
    return out + ")"
}

func genericsSexpr(_ generics: [GenericParam]) -> String {
    var out = "(generics"
    for g in generics {
        out += " (\(g.name)"
        for c in g.constraints {
            out += " " + c
        }
        out += ")"
    }
    return out + ")"
}

func fileSexpr(_ f: File) -> String {
    var out = "(file \(namesSexpr("imports", f.imports)) (tests"
    for t in f.tests {
        var display = "_"
        if let d = t.display {
            display = escaped(d)
        }
        out += " (\(t.name) \(display)\(t.throwing ? " throws" : ""))"
    }
    out += ")"
    for item in f.items {
        out += " " + itemSexpr(item)
    }
    return out + ")"
}

func itemSexpr(_ item: Item) -> String {
    switch item {
    case .function(let f):
        if let c = f.externC {
            return "(extern \(c) \(funcSexpr(f)))"
        }
        return funcSexpr(f)
    case .typeDecl(let d):
        return typeDeclSexpr(d)
    case .extensionDecl(let d):
        return typeDeclSexpr(d)
    case .enumDecl(let d):
        return enumSexpr(d)
    case .protocolDecl(let p):
        return protocolSexpr(p)
    case .typeAlias(let name, let ty):
        return "(typealias \(name) \(typeSexpr(ty)))"
    case .statement(let s):
        return stmtSexpr(s)
    }
}

func typeDeclSexpr(_ d: TypeDecl) -> String {
    var sup = "_"
    if let s = d.superclass {
        sup = s
    }
    return "(\(d.kind) \(d.name) \(genericsSexpr(d.generics)) \(sup) \(namesSexpr("conforms", d.conforms))"
        + "\(d.noncopyable ? " noncopyable" : "") \(bodySexpr(d.body)))"
}

func enumSexpr(_ d: EnumDecl) -> String {
    return "(enum \(d.name) \(genericsSexpr(d.generics)) \(optionalType(d.rawType)) "
        + "\(namesSexpr("conforms", d.conforms)) \(bodySexpr(d.body)))"
}

func protocolSexpr(_ p: ProtocolDecl) -> String {
    var out = "(protocol \(p.name) \(namesSexpr("parents", p.parents)) (assoc"
    for a in p.assoc {
        out += " " + namesSexpr(a.name, a.constraints)
    }
    out += ") (props"
    for r in p.props {
        out += " (\(r.name) \(typeSexpr(r.type))\(r.settable ? " set" : "")\(r.isStatic ? " static" : ""))"
    }
    out += ") (funcs"
    for f in p.funcs {
        out += " " + methodSexpr(f)
    }
    return out + "))"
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
    case .function(let params, let ret, let effects):
        var out = "(func" + (effects.isEmpty ? "" : " " + effects)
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
