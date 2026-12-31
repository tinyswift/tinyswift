// A calculator: a lexer that is a sequence, an expression tree, tables of functions.
import Foundation

enum Token: Equatable, CustomStringConvertible {
    case number(Double), op(Character), lparen, rparen, ident(String)
    var description: String {
        switch self {
        case .number(let n): "num(\(n))"
        case .op(let c): "op(\(c))"
        case .lparen: "("
        case .rparen: ")"
        case .ident(let s): "id(\(s))"
        }
    }
}
struct ParseError: LocalizedError {
    let message: String
    var errorDescription: String? { message }
}
struct Lexer: Sequence, IteratorProtocol {
    private var rest: Substring
    init(_ s: String) { rest = s[...] }
    mutating func next() -> Token? {
        rest = rest.drop(while: \.isWhitespace)
        guard let c = rest.first else { return nil }
        if c.isNumber {
            let digits = rest.prefix { $0.isNumber || $0 == "." }
            rest.removeFirst(digits.count)
            return .number(Double(digits)!)
        }
        if c.isLetter {
            let word = rest.prefix(while: { $0.isLetter })
            rest = rest[word.endIndex...]
            return .ident(String(word))
        }
        rest.removeFirst()
        return switch c {
        case "(": .lparen
        case ")": .rparen
        default: .op(c)
        }
    }
}
indirect enum Expr {
    case num(Double), variable(String), binary(Character, Expr, Expr), call(String, Expr)
}
final class Parser {
    private let tokens: [Token]
    private var i = 0
    private static let precedence: [Character: Int] = ["+": 1, "-": 1, "*": 2, "/": 2, "^": 3]
    init(_ s: String) { tokens = Array(Lexer(s)) }
    private var current: Token? { tokens.indices.contains(i) ? tokens[i] : nil }
    func parse() throws -> Expr {
        let e = try expression(0)
        if let t = current { throw ParseError(message: "unexpected \(t)") }
        return e
    }
    private func expression(_ least: Int) throws -> Expr {
        var left = try atom()
        while case let .op(c)? = current, let p = Self.precedence[c], p > least {
            i += 1
            left = .binary(c, left, try expression(c == "^" ? p - 1 : p))
        }
        return left
    }
    private func atom() throws -> Expr {
        defer { i += 1 }
        switch current {
        case .number(let n)?: return .num(n)
        case .ident(let name)?:
            if i + 1 < tokens.count, tokens[i + 1] == .lparen {
                i += 2
                let e = try expression(0)
                guard current == .rparen else { throw ParseError(message: "missing )") }
                return .call(name, e)
            }
            return .variable(name)
        case .lparen?:
            i += 1
            let e = try expression(0)
            guard current == .rparen else { throw ParseError(message: "missing )") }
            return e
        case let t?: throw ParseError(message: "unexpected \(t)")
        case nil: throw ParseError(message: "unexpected end")
        }
    }
}
// (Not `pow`, which the WebAssembly output has not.)
func power(_ x: Double, _ n: Double) -> Double { (0..<Int(n)).reduce(1) { r, _ in r * x } }
extension Expr {
    func evaluate(_ env: [String: Double] = [:]) throws -> Double {
        switch self {
        case let .num(n): return n
        case let .variable(v):
            guard let x = env[v] else { throw ParseError(message: "no \(v)") }
            return x
        case let .binary(op, a, b):
            let (x, y) = (try a.evaluate(env), try b.evaluate(env))
            let table: [Character: (Double, Double) -> Double] = ["+": (+), "-": (-), "*": (*), "/": (/), "^": power]
            return table[op]!(x, y)
        case let .call(f, a):
            let fs: [String: (Double) -> Double] = ["sqrt": sqrt, "abs": { abs($0) }, "neg": (-)]
            guard let g = fs[f] else { throw ParseError(message: "no function \(f)") }
            return g(try a.evaluate(env))
        }
    }
}
for s in ["1 + 2 * 3", "2 ^ 3 ^ 2", "sqrt(16) * (x - 1)", "1 +", "foo(2)", "2 2"] {
    do { print(s, "=", String(format: "%.2f", try Parser(s).parse().evaluate(["x": 4]))) }
    catch { print(s, "->", error.localizedDescription) }
}
