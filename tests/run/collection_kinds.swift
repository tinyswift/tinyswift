// A set, and arrays and strings that conform to refined protocols, as collections.
func total<C: Collection>(_ c: C) -> Int where C.Element == Int { return c.dropFirst().count + c.count }
let s: Set = [3, 4, 5]
print(total(s), s[s.startIndex] == s.first!, s.indices.map { s[$0] }.sorted(), s.count, Array(s.prefix(1)).count)
func distinct<C: Collection>(_ c: C) -> Int where C.Element: Hashable { return Set(c).count }
print(distinct(s), distinct("aab"))
var t = Set<String>(); t.insert("q"); print(t.first ?? "", t.isEmpty)
extension Collection { var second: Element? { return dropFirst().first } }
print(s.second != nil)
let one: Set = [1]; if let i = one.firstIndex(of: 1) { print(one[i]) }
protocol CollectionOf<Element>: Collection {}
extension Array: CollectionOf {}
extension String: CollectionOf {}
func size<C: CollectionOf>(_ c: C) -> Int { return c.count }
print(size([1, 2]), size("abc"))
struct GenericType<T: Collection> {
    let c: T
    subscript<C: Collection>(indices: C) -> [T.Iterator.Element]
    where C.Iterator.Element == T.Index { return indices.map { c[$0] } }
}
print(GenericType(c: [1, 2, 3])[[0, 2]])
struct Both<A: Sequence, B: Sequence>: Sequence, IteratorProtocol {
    var a: A.Iterator, b: B.Iterator
    init(_ x: A, _ y: B) { a = x.makeIterator(); b = y.makeIterator() }
    mutating func next() -> (A.Element, B.Element)? { guard let x = a.next(), let y = b.next() else { return nil }; return (x, y) }
}
for (x, y) in Both([1, 2], "ab") { print(x, y) }
print(Array(Both(["k": 1], 1...3)).count)
func elements<T: Collection, C: Collection>(_ t: T, _ c: C) -> [T.Iterator.Element] where C.Iterator.Element == T.Element { return Array(t) }
print(elements([1], [2]))
