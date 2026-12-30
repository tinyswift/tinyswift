struct Tup<each T> {
    var items: (repeat each T)
    init(_ x: repeat each T) { items = (repeat each x) }
    func describe() -> String {
        var parts: [String] = []
        repeat parts.append("\(each items)")
        return parts.joined(separator: "|")
    }
    func with<each U>(_ u: repeat each U) -> (Tup<repeat each T>, (repeat each U)) { (self, (repeat each u)) }
    static var count: Int { var n = 0; for _ in repeat (each T).self { n += 1 }; return n }
}
extension Tup where repeat each T: Equatable {
    func same(_ o: Tup) -> Bool {
        for (a, b) in repeat (each items, each o.items) { guard a == b else { return false } }
        return true
    }
}
struct Plain<each T> { let v: (repeat each T) }
typealias Pair<each T> = (repeat each T, Int)
let t = Tup(1, "a", 2.5)
print(t.describe(), t.same(Tup(1, "a", 2.5)), t.same(Tup(2, "a", 2.5)))
let w = t.with(true, 7)
print(w.0.describe(), w.1)
print(Tup<Int, Bool>(1, false).describe())
let e: Tup< > = Tup< >()
print(e.describe() == "", Tup<Int, Int, Int>.count)
print(Plain(v: (1, "x")).v.1, Plain<Int>(v: 4).v)
let p: Pair<Bool, String> = (true, "s", 3)
print(p)
func wrap<each T>(_ x: repeat each T) -> Tup<repeat Array<each T>> { Tup(repeat [each x]) }
print(wrap(1, "b").describe())
protocol Shape { func area<each T>(_ x: repeat each T) -> Int }
struct S: Shape { func area<each T>(_ x: repeat each T) -> Int { var n = 0; for _ in repeat each x { n += 2 }; return n } }
let s: any Shape = S()
print(S().area(1, 2, 3))
struct Sub { subscript<each T>(_ x: repeat each T) -> String { "\((repeat each x))" } }
print(Sub()[1, "z"])
