// Constrained extensions of classes, enums, optionals and protocols together.
protocol Shape { var area: Double { get } }
protocol Container { associatedtype Item; var items: [Item] { get } }
struct Sq: Shape { var s: Double; var area: Double { s * s } }
struct Bag<T>: Container { var items: [T] }
enum Kind: Equatable { case a(Int), b }
enum Bad { case a(Int), b }
final class Cell<T> {
    var v: T
    init(_ v: T) { self.v = v }
}
extension Cell where T == Int { func bump() { v += 1 }; var twice: Int { get { v * 2 } set { v = newValue / 2 } } }
extension Cell: Shape where T: Shape { var area: Double { v.area } }
struct Pair<A, B> { var a: A; var b: B }
extension Pair: Equatable where A: Equatable, B: Equatable {}
extension Pair: Hashable where A: Hashable, B: Hashable {}
extension Pair: CustomStringConvertible where A: CustomStringConvertible, B: CustomStringConvertible {
    var description: String { "<\(a), \(b)>" }
}
extension Pair where A == B {
    func swapped() -> Pair<A, B> { Pair(a: b, b: a) }
}
extension Array where Element: Shape { var area: Double { var t = 0.0; for x in self { t += x.area }; return t } }
extension Array where Element: Container, Element.Item == Int {
    func deep() -> Int { var t = 0; for x in self { for y in x.items { t += y } }; return t }
}
extension Container where Item: Shape {
    var area: Double { items.area }
    subscript(i: Int) -> Item { items[i] }
}
extension Container where Self: Shape { func big() -> Bool { area > 5 } }
extension Bag: Shape where T: Shape {}
extension Optional: Shape where Wrapped: Shape { var area: Double { self?.area ?? 0 } }
extension Dictionary where Key == Value { func fixed() -> Int { var n = 0; for (k, v) in self where k == v { n += 1 }; return n } }
struct Node: Equatable { var v: Int; var kids: Wrap<Node> }
struct Wrap<T> { var items: [T] }
extension Wrap: Equatable where T: Equatable {}
extension Wrap {
    func with<U: Equatable>(_ u: U, _ n: T) -> Bool where T: Equatable { items.contains(n) && u == u }
    func isBig() -> Bool where T: Comparable { items.count > 1 && items[0] < items[1] }
}
extension Array where Element == [Int] { func flatSum() -> Int { var t = 0; for x in self { for y in x { t += y } }; return t } }
extension Array where Element == (Int, String) { func names() -> [String] { map { $0.1 } } }
extension Array where Element == Int? { func compacted() -> [Int] { compactMap { $0 } } }
extension Array where Element: BinaryInteger { func sumAll() -> Element { reduce(0, +) } }
extension Array where Element: FloatingPoint { func avg() -> Element { reduce(0, +) / 2 } }
let c = Cell(3)
c.bump()
c.twice = 20
print(c.v, c.twice, Cell(Sq(s: 2)).area)
print(Pair(a: 1, b: "x") == Pair(a: 1, b: "x"), Pair(a: 1, b: 2).swapped(), Pair(a: 1, b: 2.5))
var seen: [Pair<Int, String>: Int] = [:]
seen[Pair(a: 1, b: "q")] = 5
print(seen[Pair(a: 1, b: "q")] ?? 0, seen[Pair(a: 2, b: "q")] ?? 0)
print([Sq(s: 1), Sq(s: 2)].area, [Bag(items: [1, 2]), Bag(items: [3])].deep())
let b = Bag(items: [Sq(s: 3)])
print(b.area, b[0].s, b.big(), [b, b].area)
let o: Sq? = Sq(s: 2)
let os: [Sq]? = [Sq(s: 1)]
print(o.area, os.map { $0.area } ?? 0)
print([1: 1, 2: 3].fixed())
let n = Node(v: 1, kids: Wrap(items: [Node(v: 2, kids: Wrap(items: []))]))
print(n == n, n == n.kids.items[0], n.kids.with(1, n.kids.items[0]), Wrap(items: [1, 2]).isBig())
print([[1, 2], [3]].flatSum(), [(1, "a"), (2, "b")].names(), [1, nil, 3].compacted())
print([UInt8(3), 4].sumAll(), [1.5, 2.5].avg(), [1, 2].sumAll())
let shapes: [any Shape] = [b, Cell(Sq(s: 1)), o]
for s in shapes { print(s.area) }
print(Pair(a: Kind.a(1), b: Kind.b) == Pair(a: Kind.a(1), b: Kind.b))
struct Uses { var w: Wrap<Bad>; var k: Wrap<Kind> }
print(Uses(w: Wrap(items: [.b]), k: Wrap(items: [.a(1)])).k == Wrap(items: [Kind.a(1)]))
