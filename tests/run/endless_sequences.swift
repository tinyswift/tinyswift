// Sequences without an end, subscripts with a default, closures that change
// `self` in initializers, members of associated types.
struct Fib: Sequence { func makeIterator() -> AnyIterator<Int> { var (a, b) = (0, 1); return AnyIterator { defer { (a, b) = (b, a + b) }; return a } } }
print(Array(Fib().lazy.filter { $0.isMultiple(of: 2) }.map { $0 * $0 }.prefix(5)))
print(Array(Fib().prefix { $0 < 30 }.reversed()))
print(Fib().dropFirst(5).prefix(2).map { $0 })
for (a, b) in zip(["x", "y"], Fib()) { print(a, b, terminator: " ") }
print(Array(Fib().dropFirst().prefix(4)), Fib().dropFirst(3).first { $0 > 10 } ?? 0)
struct Cache<K: Hashable, V> {
    private var stored: [K: V] = [:]
    subscript(k: K) -> V? { get { stored[k] } set { stored[k] = newValue } }
}
extension Cache {
    subscript(k: K, default d: @autoclosure () -> V) -> V { self[k] ?? d() }
}
var cache = Cache<String, Int>()
cache["a"] = 3
print(cache["a", default: 0], cache["b", default: 7])
struct Bag {
    var items: [Int] = []
    var total = 0
    mutating func add(_ x: Int) { items.append(x); total += x }
    init(_ xs: some Sequence<Int>) { xs.forEach { add($0) } }
    init(twice xs: [Int]) {
        self.init(xs)
        if !xs.isEmpty { xs.forEach { self.items.append($0 * 2) } }
        total = items.reduce(0, +)
    }
}
print(Bag(1...3), Bag(twice: [4, 5]))
struct Sheet {
    private var cells: [Int]
    let w: Int
    init(_ w: Int, _ h: Int, _ f: (Int, Int) -> Int) {
        self.w = w
        cells = (0..<h).flatMap { y in (0..<w).map { x in f(x, y) } }
        [1, 2].forEach { cells[$0] += $0 * 100 }
    }
    func row(_ y: Int) -> [Int] { Array(cells[y * w..<(y + 1) * w]) }
}
print(Sheet(3, 2) { $0 + $1 * 10 }.row(0), Sheet(3, 2) { $0 + $1 * 10 }.row(1))
func f<C: Collection>(_ c: C) -> C.Element where C.Element: BinaryInteger { C.Element(3) + c.first! }
print(f([1, 2]), f(ArraySlice([2 as UInt8])))
func g<C: Collection>(_ c: C) -> C.Element where C.Element: BinaryFloatingPoint { c.reduce(0, +) / C.Element(c.count) + C.Element.zero + C.Element.pi * 0 }
print(g([1.5, 2]), g([Float(1)]))
extension Optional where Wrapped == Int { static var unit: Self { nil }; static func of(_ n: Int) -> Self { n } }
extension Int { static var unit: Int { 0 }; static func of(_ n: Int) -> Int { -n } }
let first: Int? = .unit
let second: Int? = .of(3)
let whole: Int = .unit
print(first as Any, second as Any, whole)
