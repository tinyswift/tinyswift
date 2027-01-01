// Collections: a ring buffer, an ordered dictionary and a sparse matrix.
struct Ring<T>: RandomAccessCollection, MutableCollection, ExpressibleByArrayLiteral { private var store: [T?]; private var head = 0; private(set) var count = 0
    init(capacity: Int) { store = Array(repeating: nil, count: capacity) }
    init(arrayLiteral xs: T...) { self.init(capacity: Swift.max(xs.count, 1)); xs.forEach { push($0) } }
    var startIndex: Int { 0 }; var endIndex: Int { count }
    subscript(i: Int) -> T { get { precondition(indices.contains(i)); return store[(head + i) % store.count]! } set { store[(head + i) % store.count] = newValue } }
    mutating func push(_ x: T) { if count == store.count { store[head] = x; head = (head + 1) % store.count } else { store[(head + count) % store.count] = x; count += 1 } } }
var r = Ring<Int>(capacity: 3); (1...5).forEach { r.push($0) }
print(Array(r), r.last!, r.firstIndex(of: 4)!, r.map { $0 * 2 }, r.sorted(by: >), r.dropFirst().reduce(0, +))
r.swapAt(0, 2); r[1] += 10; print(r.map(String.init).joined(separator: "-"), r.reversed().first!, r.max()!, (r as Ring).count)
let lit: Ring = ["x", "y"]; print(lit.enumerated().map { "\($0.offset)\($0.element)" })
struct OrderedMap<K: Hashable, V>: Sequence, ExpressibleByDictionaryLiteral { private var keys: [K] = []; private var values: [K: V] = [:]
    init(dictionaryLiteral xs: (K, V)...) { for (k, v) in xs { self[k] = v } }
    subscript(k: K) -> V? { get { values[k] } set { if let v = newValue { if values.updateValue(v, forKey: k) == nil { keys.append(k) } } else if values.removeValue(forKey: k) != nil { keys.removeAll { $0 == k } } } }
    func makeIterator() -> AnyIterator<(key: K, value: V)> { var i = keys.makeIterator(); return AnyIterator { i.next().map { ($0, self.values[$0]!) } } } }
var m: OrderedMap = ["z": 1, "a": 2, "m": 3]; m["a"] = nil; m["q"] = 9; m["z"]? += 5
for (k, v) in m { print(k, v, terminator: ";") }; print()
extension OrderedMap where V: Numeric { var total: V { reduce(.zero) { $0 + $1.value } } }
print(m.total, m.contains { $0.key == "m" }, m.first { $0.value > 6 }.map(\.key) ?? "none")
struct Point: Hashable, Comparable { var x, y: Int; static func < (a: Self, b: Self) -> Bool { (a.y, a.x) < (b.y, b.x) } }
var grid: [Point: Character] = [:]; for (y, row) in ["#..", ".#.", "..#"].enumerated() { for (x, c) in row.enumerated() where c != "." { grid[Point(x: x, y: y)] = c } }
print(grid.keys.sorted().map { "\($0.x),\($0.y)" }, grid.keys.min()!)
print(stride(from: 10, through: 0, by: -5).map { $0 }, zip(1..., "abc").map { "\($0)\($1)" }, Set(1...3).isSuperset(of: [2, 3]))
