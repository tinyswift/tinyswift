// `some P` that is an associated type of a generic type.
struct Bag<T>: Sequence { var c: [T]; func makeIterator() -> some IteratorProtocol<T> { c.makeIterator() } }
let b = Bag(c: [3, 9, 4])
print(b.reduce(0, +), b.map { $0 + 1 }, b.contains(9), b.sorted(), b.max()!)
for x in Bag(c: ["a", "b"]) { print(x) }
protocol Source { associatedtype Out; func out() -> Out }
extension Source { func twice() -> [Out] { [out(), out()] } }
struct One<T: CustomStringConvertible & Equatable>: Source { var c: T; func out() -> some CustomStringConvertible & Equatable { c } }
print(One(c: 5).twice().count, One(c: "a").twice()[0].description, One(c: 2).twice().first == One(c: 2).out())
struct Pages<T>: Sequence { let all: [T], size: Int
    func makeIterator() -> some IteratorProtocol<ArraySlice<T>> { var at = 0; return AnyIterator { guard at < all.count else { return nil }; defer { at += size }; return all[at..<Swift.min(at + size, all.count)] } } }
for p in Pages(all: Array(1...5), size: 2) { print(Array(p)) }
struct Old<T>: Sequence { var c: Array<T>; func makeIterator() -> IndexingIterator<Array<T>> { return c.makeIterator() } }
print(Old(c: [1, 2]).map { $0 * 2 }, zip(Old(c: [7]), b).map { $0 + $1 })
struct Letters: Sequence { func makeIterator() -> IndexingIterator<[Character]> { return Array("xyz").makeIterator() } }
print(String(Letters().reversed()))
