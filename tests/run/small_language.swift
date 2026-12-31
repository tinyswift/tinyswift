// An interpreter of a small language: tokens, a parser, scopes and closures.
enum Token: Equatable, CustomStringConvertible {
    case number(Double), identifier(String), string(String), op(Character), keyword(Keyword), eof
    enum Keyword: String, CaseIterable { case `let`, fn, `if`, `else`, `return`, `true`, `false` }
    var description: String {
        switch self {
        case .number(let n): return n.truncatingRemainder(dividingBy: 1) == 0 ? "\(Int(n))" : "\(n)"
        case .identifier(let s), .string(let s): return s
        case .op(let c): return String(c)
        case .keyword(let k): return k.rawValue
        case .eof: return "<eof>"
        }
    }
}
struct SyntaxError: Error, CustomStringConvertible { let message: String; let line: Int; var description: String { "\(line): \(message)" } }
struct Lexer: Sequence, IteratorProtocol {
    private var rest: Substring
    private(set) var line = 1
    init(_ s: String) { rest = s[...] }
    mutating func next() -> Token? {
        while let c = rest.first, c.isWhitespace { if c.isNewline { line += 1 }; rest.removeFirst() }
        guard let c = rest.first else { return nil }
        switch c {
        case "0"..."9":
            let digits = rest.prefix { $0.isNumber || $0 == "." }
            rest = rest[digits.endIndex...]
            return .number(Double(digits)!)
        case "\"":
            rest.removeFirst()
            guard let end = rest.firstIndex(of: "\"") else { return nil }
            defer { rest = rest[rest.index(after: end)...] }
            return .string(String(rest[..<end]))
        case _ where c.isLetter || c == "_":
            let word = String(rest.prefix(while: { $0.isLetter || $0.isNumber || $0 == "_" }))
            rest.removeFirst(word.count)
            return Token.Keyword(rawValue: word).map(Token.keyword) ?? .identifier(word)
        default:
            return .op(rest.removeFirst())
        }
    }
}
indirect enum Node {
    case literal(Value), variable(String), binary(Character, Node, Node), call(Node, [Node]), function([String], [Node])
    case declare(String, Node), conditional(Node, [Node], [Node]?), ret(Node)
}
enum Value: CustomStringConvertible {
    case number(Double), text(String), bool(Bool), function(([Value]) throws -> Value), none
    var description: String { switch self { case .number(let n): Token.number(n).description; case .text(let s): s; case .bool(let b): "\(b)"; case .function: "<fn>"; case .none: "none" } }
    var isTrue: Bool { if case .bool(false) = self { false } else if case .none = self { false } else { true } }
}
struct Parser {
    var tokens: [Token], at = 0
    static let power: [Character: Int] = ["=": 1, "<": 2, "+": 3, "-": 3, "*": 4, "/": 4]
    init(_ s: String) { tokens = Array(Lexer(s)) + [.eof] }
    var peek: Token { tokens[at] }
    @discardableResult mutating func take() -> Token { defer { if at < tokens.count - 1 { at += 1 } }; return tokens[at] }
    mutating func expect(_ c: Character) throws { guard take() == .op(c) else { throw SyntaxError(message: "expected '\(c)' before '\(tokens[at])'", line: at) } }
    mutating func program() throws -> [Node] { var all: [Node] = []; while peek != .eof { all.append(try statement()) }; return all }
    mutating func block() throws -> [Node] { try expect("{"); var all: [Node] = []; while peek != .op("}") { if peek == .eof { throw SyntaxError(message: "missing '}'", line: at) }; all.append(try statement()) }; take(); return all }
    mutating func statement() throws -> Node {
        defer { while peek == .op(";") { take() } }
        switch peek {
        case .keyword(.let): take(); guard case .identifier(let n) = take() else { throw SyntaxError(message: "expected a name", line: at) }; try expect("="); return .declare(n, try expression())
        case .keyword(.return): take(); return .ret(try expression())
        case .keyword(.if):
            take(); let c = try expression(), a = try block(); var b: [Node]?
            if peek == .keyword(.else) { take(); b = try block() }
            return .conditional(c, a, b)
        default: return try expression()
        }
    }
    mutating func expression(_ least: Int = 0) throws -> Node {
        var left = try primary()
        while case .op(let c) = peek, let p = Self.power[c], p > least { take(); left = .binary(c, left, try expression(p)) }
        return left
    }
    mutating func primary() throws -> Node {
        var node: Node
        switch take() {
        case .number(let n): node = .literal(.number(n))
        case .string(let s): node = .literal(.text(s))
        case .keyword(let k) where [.true, .false].contains(k): node = .literal(.bool(k == .true))
        case .identifier(let n): node = .variable(n)
        case .op("("): node = try expression(); try expect(")")
        case .keyword(.fn):
            try expect("("); var names: [String] = []
            while case .identifier(let n) = peek { take(); names.append(n); if peek == .op(",") { take() } }
            try expect(")"); node = .function(names, try block())
        case let other: throw SyntaxError(message: "unexpected '\(other)'", line: at)
        }
        while peek == .op("(") {
            take(); var args: [Node] = []
            while peek != .op(")") { args.append(try expression()); if peek == .op(",") { take() } }
            take(); node = .call(node, args)
        }
        return node
    }
}
final class Scope { var values: [String: Value]; let parent: Scope?
    init(_ values: [String: Value] = [:], parent: Scope? = nil) { self.values = values; self.parent = parent }
    subscript(name: String) -> Value? { values[name] ?? parent?[name] } }
struct Returned: Error { let value: Value }
enum RuntimeError: Error { case unknown(String), type(Character, String, String), notCallable(Value) }
func run(_ nodes: [Node], in scope: Scope) throws -> Value { try nodes.reduce(.none) { _, n in try eval(n, scope) } }
func eval(_ n: Node, _ s: Scope) throws -> Value {
    switch n {
    case .literal(let v): return v
    case .variable(let x): guard let v = s[x] else { throw RuntimeError.unknown(x) }; return v
    case .declare(let x, let e): s.values[x] = try eval(e, s); return .none
    case .ret(let e): throw Returned(value: try eval(e, s))
    case .conditional(let c, let a, let b): return try eval(c, s).isTrue ? run(a, in: Scope(parent: s)) : b.map { try run($0, in: Scope(parent: s)) } ?? .none
    case .function(let ps, let body):
        return .function { args in
            let inner = Scope(Dictionary(uniqueKeysWithValues: zip(ps, args)), parent: s)
            do { return try run(body, in: inner) } catch let r as Returned { return r.value }
        }
    case .call(let f, let args):
        guard case .function(let body) = try eval(f, s) else { throw RuntimeError.notCallable(try eval(f, s)) }
        return try body(args.map { try eval($0, s) })
    case .binary(let op, let a, let b):
        switch (op, try eval(a, s), try eval(b, s)) {
        case ("+", .number(let x), .number(let y)): return .number(x + y)
        case ("-", .number(let x), .number(let y)): return .number(x - y)
        case ("*", .number(let x), .number(let y)): return .number(x * y)
        case ("/", .number(let x), .number(let y)): return .number(x / y)
        case ("<", .number(let x), .number(let y)): return .bool(x < y)
        case ("+", .text(let x), let y): return .text(x + y.description)
        case (_, let x, let y): throw RuntimeError.type(op, "\(x)", "\(y)")
        }
    }
}
var output: [String] = []
let globals = Scope(["print": .function { output.append($0.map(\.description).joined(separator: " ")); return .none }, "sqrt": .function { guard case .number(let x)? = $0.first else { return .none }; return .number(x.squareRoot()) }])
for source in ["let fib = fn(n) { if n < 2 { return n } fib(n - 1) + fib(n - 2) }; print(\"fib\", fib(15)); print(1 + 2 * 3 - 4 / 8)",
    "let counter = fn(a) { fn(b) { a + b } }; print(counter(2)(3), sqrt(2 * 8)); print(\"n=\" + 1.5)", "let x = ", "print(y)", "1 + \"a\"", "if true { print(\"t\")", "3(4)"] {
    do { var p = Parser(source); _ = try run(p.program(), in: globals) }
    catch let e as SyntaxError { print("syntax", e) }
    catch RuntimeError.unknown(let n) { print("unknown", n) }
    catch { print("error", error) }
}
print(output.joined(separator: "\n"))
