// Extensions of Swift's own protocols give members to the built-in types, too.
extension Sequence {
    func second() -> Element? { var it = makeIterator(); _ = it.next(); return it.next() }
    func collect<T>(_ f: (Element) -> T) -> [T] { var out: [T] = []; for x in self { out.append(f(x)) }; return out }
    var total: Int { return reduce(0) { n, _ in n + 1 } }
}
extension Sequence where Element: Equatable {
    func count(of x: Element) -> Int { var n = 0; for y in self where y == x { n += 1 }; return n }
}
extension Sequence where Element == Int {
    func sum() -> Int { return reduce(0, +) }
}
extension Comparable {
    func clamped(_ lo: Self, _ hi: Self) -> Self { return self < lo ? lo : self > hi ? hi : self }
}
extension Equatable { func same(_ x: Self) -> Bool { return self == x } }
struct Countdown: Sequence, IteratorProtocol {
    var n: Int
    mutating func next() -> Int? { if n == 0 { return nil }; n -= 1; return n + 1 }
}
print([1, 2].second() ?? 0, "abc".second() ?? "-", ["k": 3].total, (1...5).second() ?? 0, Set([4]).total)
print([1, 2].collect { $0 * 2 }, "ab".collect { String($0) + "." }, Countdown(n: 3).collect { $0 + 1 })
print([1, 2, 1].count(of: 1), "hello".count(of: "l"), [3, 4].sum(), Countdown(n: 3).sum(), (1..<4).sum())
print(5.clamped(1, 3), 2.5.clamped(3, 4), "m".clamped("a", "c"), 3.same(3), "a".same("b"), [1].same([1]))
func twice<S: Sequence>(_ s: S) -> Int where S.Element == Int { return s.sum() * 2 + (s.second() ?? 0) }
print(twice([1, 2]), twice(Countdown(n: 2)))
extension CustomStringConvertible {
    var shout: String { return description.uppercased() + "!" }
    func label(_ n: String) -> String { return "\(n)=\(self)" }
}
extension Hashable {
    func sameHash(_ o: Self) -> Bool { return hashValue == o.hashValue }
}
extension IteratorProtocol {
    mutating func skip(_ n: Int) -> Element? { for _ in 0..<n { _ = next() }; return next() }
}
extension Comparable {
    static func largest(_ xs: [Self]) -> Self? { return xs.max() }
    func isBetween(_ a: Self, and b: Self) -> Bool { return a <= self && self <= b }
}
extension Equatable { static func differ(_ a: Self, _ b: Self) -> Bool { return a != b } }
enum Level: Int, Comparable { case low = 1, high; static func < (a: Level, b: Level) -> Bool { return a.rawValue < b.rawValue } }
struct P: Hashable, CustomStringConvertible { let x: Int; var description: String { return "p\(x)" } }
final class Box<T>: CustomStringConvertible { let v: T; init(_ v: T) { self.v = v }; var description: String { return "box \(v)" } }
print(P(x: 1).shout, 12.shout, "a".shout, [1, 2].shout, Box(3).shout, true.label("b"), 1.5.label("d"))
print(P(x: 1).sameHash(P(x: 1)), "a".sameHash("a"), 3.sameHash(3))
var it = [1, 2, 3].makeIterator()
print(it.skip(1) ?? 0, it.skip(5) ?? -1)
print(Int.largest([1, 4, 2]) ?? 0, Level.largest([.low, .high]) ?? .low, Level.high.isBetween(.low, and: .high), "b".isBetween("a", and: "c"))
print(Int.differ(1, 2), P.differ(P(x: 1), P(x: 1)))
extension Sequence where Element: CustomStringConvertible {
    func list() -> String { return map { $0.description }.joined(separator: "|") }
}
extension Sequence where Element: Sequence, Element.Element: Comparable {
    func deepMax() -> Element.Element? { return compactMap { $0.max() }.max() }
}
print([P(x: 1), P(x: 2)].list(), (1...3).list(), ["a", "b"].list(), Set([5]).list())
print([[1, 5], [3]].deepMax() ?? 0)
extension Sequence {
    func at(_ i: Int) -> Element? { for (k, x) in enumerated() where k == i { return x }; return nil }
    func pairs() -> [(Element, Element)] {
        var out: [(Element, Element)] = []
        var last: Element? = nil
        for x in self { if let l = last { out.append((l, x)) }; last = x }
        return out
    }
}
print("héllo".at(1) ?? "-", ["k": 1].at(0)?.value ?? 0, [1, 2, 3].pairs())
func show<S: Sequence>(_ s: S) -> [String] where S.Element: Comparable & CustomStringConvertible { return s.sorted().map { $0.shout } }
print(show([3, 1]), show("ba"))
let m = [1, 2, 3].at
print(m(2) ?? 0)
extension Int { var twice: Int { return self * 2 } }
extension Array { func ends() -> [Element?] { var it = makeIterator(); return [it.next(), indices.last.map { self[$0] }] } }
print(4.twice, 4.shout, [1, 2, 3].ends())
let actions: [() -> Int] = [{ 1 }]
print(actions.count, [1].same([1]), Optional(1).same(nil), ["a": [1]].same([:]))
print([Level.high, .low].max() ?? .low, [Level.high, .low].sorted().first ?? .high)
for (i, x) in ["ab": 1].enumerated() { print(i, x) }
