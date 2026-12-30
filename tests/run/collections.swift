// Collections that a program writes itself, and functions over any collection.
struct Evens: Collection {
    let n: Int
    var startIndex: Int { return 0 }
    var endIndex: Int { return n }
    subscript(i: Int) -> Int { return i * 2 }
    func index(after i: Int) -> Int { return i + 1 }
}
let e = Evens(n: 4)
print(e.count, e.isEmpty, e.first ?? -1)
for x in e { print(x) }
print(e.map { $0 + 1 }, e.reduce(0, +), Array(e))
print(Array(e.prefix(2)), e.prefix(3).prefix(1).count)
func middleOf<C: Collection>(_ c: C) -> C.Element? where C.Index == Int { return c.isEmpty ? nil : c[c.startIndex + c.count / 2] }
func two<C: Collection>(_ c: C) -> Int { return c.prefix(3).prefix(2).count }
func firstTwo<C: Collection>(_ c: C) -> C.SubSequence { return c.prefix(2) }
print(middleOf(e) ?? -1, two(e), Array(firstTwo(e)))
extension Collection {
    var middle: Element? { return isEmpty ? nil : self[index(startIndex, offsetBy: count / 2)] }
    func every(_ n: Int) -> [Element] { var out: [Element] = []; var i = startIndex; while i != endIndex { out.append(self[i]); guard let j = index(i, offsetBy: n, limitedBy: endIndex) else { break }; i = j }; return out }
}
func mid<C: Collection>(_ c: C) -> C.Element? { return c.isEmpty ? nil : c[c.index(c.startIndex, offsetBy: c.count / 2)] }
func afterFirst<C: Collection>(_ c: C) -> C.SubSequence { return c.dropFirst().prefix(2) }
print(mid([1, 2, 3]) ?? 0, mid("abc") ?? "-", mid(1..<4) ?? 0, mid([1, 2, 3][1...]) ?? 0)
print(afterFirst([1, 2, 3, 4]), afterFirst("abcd"), afterFirst(1..<9))
print([1, 2, 3].middle ?? 0, "abc".middle ?? "-", (1...3).middle ?? 0)
print([1, 2, 3, 4, 5].every(2), "abcde".every(3), (0..<10).every(4))
struct Pairs<Base: Collection>: Collection {
    let base: Base
    struct Index: Comparable { let i: Base.Index; static func < (a: Index, b: Index) -> Bool { return a.i < b.i } }
    var startIndex: Index { return Index(i: base.startIndex) }
    var endIndex: Index { return Index(i: base.endIndex) }
    func index(after x: Index) -> Index { return Index(i: base.index(after: x.i)) }
    subscript(x: Index) -> (Base.Element, Base.Element) { return (base[x.i], base[x.i]) }
}
for (a, b) in Pairs(base: "ab") { print(a, b) }
print(Pairs(base: [1, 2]).count)
extension BidirectionalCollection { func backwards() -> [Element] { var out: [Element] = []; var i = endIndex; while i != startIndex { i = index(before: i); out.append(self[i]) }; return out } }
extension MutableCollection { mutating func fill(_ x: Element) { var i = startIndex; while i != endIndex { self[i] = x; formIndex(after: &i) } } }
extension RangeReplaceableCollection { mutating func twice(_ x: Element) { append(x); append(x) }
    static func made(_ x: Element) -> Self { var s = Self(); s.append(x); return s } }
print([1, 2].backwards(), "ab".backwards(), (1..<3).backwards())
var a = [1, 2]; a.fill(4); a.twice(5); print(a, [Int].made(3), String.made("x"))
func f<C: RandomAccessCollection>(_ c: C) -> Int where C.Element == Int, C.Index == Int { var n = 0; for i in c.startIndex..<c.endIndex { n += c[i] }; return n }
print(f([1, 2, 3]), f([1, 2, 3][1...]), f(0..<4))
func g(_ c: some Collection<Int>) -> Int { return c.reduce(0, +) }
print(g([1, 2]), g(1...3))
