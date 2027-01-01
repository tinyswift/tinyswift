import Foundation
// A tokenizer with regex-like classes, precedence climbing, and an interpreter with closures and scopes.
enum Value: CustomStringConvertible { case int(Int), str(String), list([Value]), fn(([Value]) throws -> Value), null
    var description: String { switch self { case .int(let n): "\(n)"; case .str(let s): s; case .list(let xs): "[" + xs.map(\.description).joined(separator: ", ") + "]"; case .fn: "<fn>"; case .null: "null" } }
    var truthy: Bool { switch self { case .int(0), .null: false; case .str(let s): !s.isEmpty; default: true } } }
struct LangError: LocalizedError { let line: Int, message: String; var errorDescription: String? { "line \(line): \(message)" } }
enum Token: Equatable { case num(Int), str(String), id(String), op(String), end }
struct Lexer { private var rest: Substring; private(set) var line = 1; private static let ops = ["==", "<=", "->", "=", "<", "+", "-", "*", "/", "(", ")", "{", "}", ",", ";", "[", "]"]
    init(_ s: String) { rest = s[...] }
    mutating func next() throws -> Token { while let c = rest.first, c.isWhitespace { if c.isNewline { line += 1 }; rest.removeFirst() }
        guard let c = rest.first else { return .end }
        if c.isNumber { let d = rest.prefix(while: \.isNumber); rest = rest[d.endIndex...]; return .num(Int(d)!) }
        if c.isLetter { let w = rest.prefix { $0.isLetter || $0 == "_" }; rest.removeFirst(w.count); return .id(String(w)) }
        if c == "\"" { rest = rest.dropFirst(); guard let e = rest.firstIndex(of: "\"") else { throw LangError(line: line, message: "open string") }; defer { rest = rest[rest.index(after: e)...] }; return .str(String(rest[..<e])) }
        if let o = Self.ops.first(where: { rest.hasPrefix($0) }) { rest.removeFirst(o.count); return .op(o) }
        throw LangError(line: line, message: "unexpected '\(c)'") } }
indirect enum Node { case lit(Value), name(String), bin(String, Node, Node), call(Node, [Node]), fn([String], [Node]), assign(String, Node), cond(Node, [Node], [Node]), loop(Node, [Node]), list([Node]) }
struct Parser { private var toks: [(Token, Int)] = []; private var i = 0
    init(_ s: String) throws { var l = Lexer(s); while true { let t = try l.next(); toks.append((t, l.line)); if t == .end { break } } }
    private var tok: Token { toks[i].0 }; private func fail(_ m: String) -> LangError { LangError(line: toks[i].1, message: m) }
    private mutating func eat(_ o: String) -> Bool { if tok == .op(o) { i += 1; return true }; return false }
    private mutating func need(_ o: String) throws { if !eat(o) { throw fail("expected '\(o)'") } }
    mutating func program() throws -> [Node] { var out: [Node] = []; while tok != .end { out.append(try stmt()) }; return out }
    private mutating func block() throws -> [Node] { try need("{"); var out: [Node] = []; while !eat("}") { if tok == .end { throw fail("expected '}'") }; out.append(try stmt()) }; return out }
    private mutating func stmt() throws -> Node { defer { _ = eat(";") }; switch tok {
    case .id("if"): i += 1; let c = try expr(0), t = try block(); var e: [Node] = []; if tok == .id("else") { i += 1; e = try block() }; return .cond(c, t, e)
    case .id("while"): i += 1; return .loop(try expr(0), try block())
    case .id(let n) where toks[i + 1].0 == .op("="): i += 2; return .assign(n, try expr(0))
    default: return try expr(0) } }
    private static let power = ["==": 1, "<": 2, "<=": 2, "+": 3, "-": 3, "*": 4, "/": 4]
    private mutating func expr(_ min: Int) throws -> Node { var l = try atom(); while case .op(let o) = tok, let p = Self.power[o], p > min { i += 1; l = .bin(o, l, try expr(p)) }; return l }
    private mutating func atom() throws -> Node { var n: Node; switch tok { case .num(let v): i += 1; n = .lit(.int(v)); case .str(let s): i += 1; n = .lit(.str(s))
    case .id("fn"): i += 1; try need("("); var ps: [String] = []; while case .id(let p) = tok { ps.append(p); i += 1; if !eat(",") { break } }; try need(")"); n = .fn(ps, try block())
    case .id(let s): i += 1; n = .name(s); case .op("("): i += 1; n = try expr(0); try need(")")
    case .op("["): i += 1; n = .list(try args("]")); default: throw fail("unexpected \(tok)") }
        while eat("(") { n = .call(n, try args(")")) }; return n }
    private mutating func args(_ end: String) throws -> [Node] { var a: [Node] = []; if eat(end) { return a }; repeat { a.append(try expr(0)) } while eat(","); try need(end); return a } }
final class Scope { var vars: [String: Value]; let up: Scope?; init(_ v: [String: Value] = [:], up: Scope? = nil) { vars = v; self.up = up }
    func find(_ n: String) -> Scope? { vars[n] != nil ? self : up?.find(n) } }
func run(_ body: [Node], _ s: Scope) throws -> Value { try body.reduce(.null) { _, n in try eval(n, s) } }
func eval(_ n: Node, _ s: Scope) throws -> Value { switch n { case .lit(let v): return v; case .list(let xs): return .list(try xs.map { try eval($0, s) })
case .name(let x): guard let v = s.find(x)?.vars[x] else { throw LangError(line: 0, message: "no '\(x)'") }; return v
case .assign(let x, let e): let v = try eval(e, s); (s.find(x) ?? s).vars[x] = v; return v
case .cond(let c, let t, let e): return try run(try eval(c, s).truthy ? t : e, s); case .loop(let c, let b): var last = Value.null; while try eval(c, s).truthy { last = try run(b, s) }; return last
case let .fn(ps, body): return .fn { args in try run(body, Scope(Dictionary(uniqueKeysWithValues: zip(ps, args)), up: s)) }
case .call(let f, let a): guard case .fn(let g) = try eval(f, s) else { throw LangError(line: 0, message: "not a function") }; return try g(a.map { try eval($0, s) })
case .bin(let o, let a, let b): switch (o, try eval(a, s), try eval(b, s)) { case ("+", .int(let x), .int(let y)): return .int(x + y); case ("+", let x, let y): return .str("\(x)\(y)"); case ("-", .int(let x), .int(let y)): return .int(x - y); case ("*", .int(let x), .int(let y)): return .int(x * y)
    case ("/", .int, .int(0)): throw LangError(line: 0, message: "division by zero"); case ("/", .int(let x), .int(let y)): return .int(x / y); case ("<", .int(let x), .int(let y)): return .int(x < y ? 1 : 0); case ("<=", .int(let x), .int(let y)): return .int(x <= y ? 1 : 0); case ("==", let x, let y): return .int(x.description == y.description ? 1 : 0); default: throw LangError(line: 0, message: "bad operands for \(o)") } } }
let globals = Scope(["print": .fn { print($0.map(\.description).joined(separator: " ")); return .null }, "len": .fn { if case .list(let xs)? = $0.first { return .int(xs.count) }; return .int($0.first?.description.count ?? 0) }])
let programs = ["fib = fn(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }\nprint(\"fib\", fib(15))", "make = fn() { c = 0; fn() { c = c + 1; c } }; a = make(); a(); a(); print(a(), len([1, \"two\", [3]]), [1, \"two\", [3]])", "i = 0; while i <= 3 { i = i + 1 } print(i * 2 - 1)", "x = 1 /\n 0", "y = (1", "print(1 @ 2)", "zz + 1", "\"abc"]
for p in programs { do { _ = try run(try { var q = try Parser(p); return try q.program() }(), globals) } catch let e as LangError { print("error:", e.localizedDescription) } catch { print("?") } }
