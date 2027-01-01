// Text: tokenizing, tables and formatting.
import Foundation
enum Token: Equatable, CustomStringConvertible { case number(Int), word(Substring), symbol(Character)
    var description: String { switch self { case .number(let n): return "#\(n)"; case let .word(w): return "'\(w)'"; case .symbol(let c): return String(c) } } }
struct Lexer: Sequence, IteratorProtocol { var rest: Substring; init(_ s: String) { rest = s[...] }
    mutating func next() -> Token? { rest = rest.drop(while: \.isWhitespace); guard let c = rest.first else { return nil }
        func take(_ p: (Character) -> Bool) -> Substring { let t = rest.prefix(while: p); rest.removeFirst(t.count); return t }
        if c.isNumber { return Int(take(\.isNumber)).map(Token.number) }
        if c.isLetter || c == "_" { return .word(take { $0.isLetter || $0.isNumber || $0 == "_" }) }
        rest = rest.dropFirst(); return .symbol(c) } }
print(Array(Lexer("let x1 = 42 + (y * 7)")))
print(Lexer("a b c").reversed().map(\.description).joined(separator: ","))
let rows = [("Name", "Qty", "Price"), ("Apple", "3", "1.25"), ("Watermelon", "12", "0.5")]
let w = rows.reduce(into: (0, 0, 0)) { $0 = (max($0.0, $1.0.count), max($0.1, $1.1.count), max($0.2, $1.2.count)) }
for (a, b, c) in rows { print(a.padding(toLength: w.0, withPad: " ", startingAt: 0), String(repeating: " ", count: w.1 - b.count) + b, c, separator: " | ") }
print(String(format: "%05.2f|%-6@|%x|%+d", 3.14159, "ab", 255, 7))
let text = "the cat and the dog and the bird"
let freq = Dictionary(text.split(separator: " ").map { ($0, 1) }, uniquingKeysWith: +).sorted { ($1.value, $0.key) < ($0.value, $1.key) }
print(freq.prefix(3).map { "\($0.key)=\($0.value)" })
print(text.replacingOccurrences(of: "the", with: "a").capitalized, text.components(separatedBy: " and ").count)
