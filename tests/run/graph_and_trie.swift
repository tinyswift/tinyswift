// component-error: files in WASI 0.2 components
import Foundation
// Graph algorithms, generic trie, text table, simple regex-free tokenizer, simulation with random generator, protocol default + where, nested generics, operators on arrays
struct Graph<Node: Hashable & Comparable> { private(set) var adj: [Node: [(to: Node, w: Int)]] = [:]
    mutating func connect(_ a: Node, _ b: Node, _ w: Int = 1) { adj[a, default: []].append((b, w)); adj[b, default: []].append((a, w)) }
    func dijkstra(from s: Node) -> [Node: Int] { var dist = [s: 0], done: Set<Node> = []; while let (u, d) = dist.filter({ !done.contains($0.key) }).min(by: { ($0.value, $0.key) < ($1.value, $1.key) }) { done.insert(u); for (v, w) in adj[u] ?? [] where d + w < dist[v, default: .max] { dist[v] = d + w } }; return dist }
    func bfs(_ s: Node, _ visit: (Node, Int) -> Void) { var q = [(s, 0)], seen: Set = [s]; while !q.isEmpty { let (n, d) = q.removeFirst(); visit(n, d); for e in (adj[n] ?? []).sorted(by: { $0.to < $1.to }) where seen.insert(e.to).inserted { q.append((e.to, d + 1)) } } }
    var components: Int { var left = Set(adj.keys), n = 0; while let s = left.first { bfs(s) { x, _ in left.remove(x) }; n += 1 }; return n } }
var g = Graph<String>(); for (a, b, w) in [("a", "b", 4), ("a", "c", 1), ("c", "b", 2), ("b", "d", 5), ("x", "y", 1)] { g.connect(a, b, w) }
print(g.dijkstra(from: "a").sorted { $0.key < $1.key }.map { "\($0.key)\($0.value)" }, g.components); g.bfs("a") { print($0, $1, terminator: ";") }; print()
final class Trie { private var kids: [Character: Trie] = [:]; private var end = false
    func insert<S: StringProtocol>(_ s: S) { guard let c = s.first else { end = true; return }; kids[c, default: Trie()].insert(s.dropFirst()) }
    func words(_ prefix: String = "") -> [String] { (end ? [prefix] : []) + kids.sorted { $0.key < $1.key }.flatMap { $1.words(prefix + String($0)) } }
    func find(_ p: String) -> [String] { var n: Trie? = self; for c in p { n = n?.kids[c] }; return n?.words(p) ?? [] } }
let trie = Trie(); ["car", "card", "care", "cat", "dog"].forEach { trie.insert($0) }; print(trie.find("car"), trie.find("z"), trie.words().count)
struct LCG: RandomNumberGenerator { var s: UInt64; mutating func next() -> UInt64 { s = s &* 6364136223846793005 &+ 1442695040888963407; return s } }
var rng = LCG(s: 42); let rolls = (0..<1000).map { _ in Int.random(in: 1...6, using: &rng) }; print(rolls.allSatisfy((1...6).contains), Set(rolls).count, Double.random(in: 0..<1, using: &rng) < 1, [1, 2, 3].shuffled(using: &rng).sorted(), "abc".randomElement(using: &rng) != nil)
enum Token: Equatable { case num(Int), ident(String), sym(Character) }
func lex(_ s: String) -> [Token] { var out: [Token] = [], rest = Substring(s); while let c = rest.first { if c.isWhitespace { rest.removeFirst() } else if c.isNumber { let d = rest.prefix(while: \.isNumber); out.append(.num(Int(d)!)); rest = rest[d.endIndex...] } else if c.isLetter || c == "_" { let w = rest.prefix { $0.isLetter || $0.isNumber || $0 == "_" }; out.append(.ident(String(w))); rest = rest.dropFirst(w.count) } else { out.append(.sym(rest.removeFirst())) } }; return out }
print(lex("let x1 = 42+y").map { "\($0)" }, lex("a b").contains(.ident("b")), lex("1").first == .num(1)); if case .ident(let kw)? = lex("let x").first, kw == "let" { print("keyword") }
func table(_ rows: [[String]]) -> String { let ws = rows[0].indices.map { c in rows.map { $0[c].count }.max() ?? 0 }; return rows.map { r in zip(r, ws).map { $0 + String(repeating: " ", count: $1 - $0.count) }.joined(separator: " | ") }.joined(separator: "\n") }
print(table([["name", "n"], ["x", "100"], ["longer", "2"]]))
protocol Monoid { static var unit: Self { get }; static func <> (a: Self, b: Self) -> Self }; infix operator <>: AdditionPrecedence; extension Int: Monoid { static let unit = 0; static func <> (a: Int, b: Int) -> Int { a + b } }; extension String: Monoid { static var unit: String { "" }; static func <> (a: String, b: String) -> String { a + b } }
extension Array: Monoid { static var unit: [Element] { [] }; static func <> (a: Self, b: Self) -> Self { a + b } }; extension Optional: Monoid where Wrapped: Monoid { static var unit: Self { nil }; static func <> (a: Self, b: Self) -> Self { switch (a, b) { case let (x?, y?): x <> y; case (nil, let y): y; case (let x, nil): x } } }
extension Sequence where Element: Monoid { func fold() -> Element { reduce(.unit, <>) } }; print([1, 2, 3].fold(), ["a", "b"].fold(), [[1], [2, 3]].fold(), [1, nil, 5].fold() as Any)
struct Interval: Hashable { var lo, hi: Int; func overlaps(_ o: Interval) -> Bool { lo <= o.hi && o.lo <= hi } }; func merge(_ xs: [Interval]) -> [Interval] { xs.sorted { $0.lo < $1.lo }.reduce(into: []) { acc, x in if let l = acc.last, l.overlaps(x) { acc[acc.count - 1].hi = max(l.hi, x.hi) } else { acc.append(x) } } }
print(merge([.init(lo: 5, hi: 8), .init(lo: 1, hi: 3), .init(lo: 2, hi: 4), .init(lo: 9, hi: 9)]).map { "\($0.lo)-\($0.hi)" })
let date = Date(timeIntervalSince1970: 1_700_000_000); let f = ISO8601DateFormatter(); print(f.string(from: date), Calendar(identifier: .iso8601).component(.year, from: date), date.addingTimeInterval(60) > date)
let url = URL(string: "https://example.com:8080/a/b?q=1&r=x%20y#frag")!; print(url.host ?? "", url.port ?? 0, url.path, url.query ?? "", url.fragment ?? "", url.lastPathComponent, URLComponents(url: url, resolvingAgainstBaseURL: false)!.queryItems!.map { "\($0.name)=\($0.value ?? "")" })
var memo: [Int: Int] = [:]; func collatz(_ n: Int) -> Int { if n == 1 { return 1 }; if let m = memo[n] { return m }; let r = 1 + collatz(n % 2 == 0 ? n / 2 : 3 * n + 1); memo[n] = r; return r }; print((1..<1000).max { collatz($0) < collatz($1) }!, collatz(27))
