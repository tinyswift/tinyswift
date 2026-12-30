// Generic functions over collections, and the operators of those that can grow.
func a<C: Collection>(_ c: C) -> C.Element? { return c.first }
func b<C: Collection>(_ c: C) -> C.SubSequence where C.Element: Equatable { return c.dropFirst().dropFirst() }
func d<C: Collection>(_ c: C) -> Int where C.Element == Int { return c.prefix(2).reduce(0, +) }
func e<C: Collection>(_ c: C) -> Bool where C.SubSequence == C { return c.dropFirst().isEmpty }
func f<C: Collection>(_ c: C) -> [Int] where C.Index == Int { return c.indices.map { $0 } }
func g<C: BidirectionalCollection & MutableCollection>(_ c: inout C) { if !c.isEmpty { c.swapAt(c.startIndex, c.index(before: c.endIndex)) } }
func h<C: RangeReplaceableCollection>(_ c: inout C, _ x: C.Element) { c.append(x); c.insert(x, at: c.startIndex); c += [x] }
func i<C: Collection>(_ c: C) -> Int { var n = 0; for x in c { _ = x; n += 1 }; for i in c.indices { _ = c[i]; n += 1 }; return n }
func j<C: Collection>(_ c: C) -> C.Index where C.Element: Comparable { var m = c.startIndex; for i in c.indices where c[i] > c[m] { m = i }; return m }
func k<C: RandomAccessCollection>(_ c: C, _ x: C.Element) -> C.Index where C.Element: Comparable {
    var lo = c.startIndex, hi = c.endIndex
    while lo < hi { let m = c.index(lo, offsetBy: c.distance(from: lo, to: hi) / 2); if c[m] < x { lo = c.index(after: m) } else { hi = m } }
    return lo
}
func l<C: Collection>(_ c: C) -> [C.SubSequence] { var r: [C.SubSequence] = []; var rest = c[...]; while !rest.isEmpty { r.append(rest.prefix(2)); rest = rest.dropFirst(2) }; return r }
struct Chunks<Base: Collection>: Sequence, IteratorProtocol { var rest: Base.SubSequence; let n: Int
    init(_ b: Base, _ n: Int) { rest = b[...]; self.n = n }
    mutating func next() -> Base.SubSequence? { if rest.isEmpty { return nil }; let p = rest.prefix(n); rest = rest.dropFirst(n); return p } }
extension Collection { func chunks(_ n: Int) -> Chunks<Self> { return Chunks(self, n) }
    func allEqual() -> Bool where Element: Equatable { guard let f = first else { return true }; return allSatisfy { $0 == f } } }
extension Collection where Element: Comparable { func top() -> Element? { return self.max() } }
print(a([1]) ?? 0, b("abc"), d([1, 2, 3]), f([5, 6]), i("ab"), j([1, 3, 2]), k([1, 3, 5], 4))
var v = [1, 2, 3]; g(&v); h(&v, 9); print(v, l([1, 2, 3]), Array([1, 2, 3].chunks(2)), "aa".allEqual(), [1, 4].top() ?? 0)
struct Stack: RangeReplaceableCollection, RandomAccessCollection {
    var items: [Int] = []
    var startIndex: Int { return 0 }
    var endIndex: Int { return items.count }
    subscript(i: Int) -> Int { return items[i] }
    mutating func replaceSubrange<C: Collection>(_ r: Range<Int>, with new: C) where C.Element == Int { items.replaceSubrange(r, with: new) }
}
var s = Stack()
s += [1, 2]
let t = s + [3]
print(Array(s), Array(t), Array(t + s))
for i in "añb".indices { print("añb"[i]) }
