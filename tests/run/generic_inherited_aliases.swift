// Generic type aliases in protocols, generic types and superclasses.
protocol Source {
    associatedtype Item
    typealias Pairs<T> = [(Item, T)]
    func get() -> Item
}
extension Source {
    typealias Twice<T> = (T, T)
    func both<T>(_ t: T) -> Pairs<T> { return [(get(), t)] }
    func two<T>(_ t: T) -> Self.Twice<T> { return (t, t) }
}
struct One: Source { func get() -> Int { return 1 }; func more() -> Twice<Item> { return (get(), get()) } }
print(One().both("a"), One().two(3), One().more())
struct Outer<K: Hashable, V> {
    struct Entry { var k: Int }
    enum Kind { case a, b }
    typealias Row<T> = (Kind, [K: V], T)
    struct Deep { typealias L = Int; func r(_ x: Row<Int>) -> Int { return x.2 } }
    static func row() -> Row<Entry> { return (.b, [:], Entry(k: 4)) }
}
let row: Outer<String, Int>.Row<Bool> = (.a, ["a": 1], true)
print(row.1, row.2, Outer<Int, Int>.row().2.k)
print(Outer<String, Int>.Deep().r((.a, [:], 9)))
enum Space { struct In { var n = 3 }; typealias F<X> = (In, X) -> In; typealias Box<T> = Wrapped<T>; struct Wrapped<T> { var t: T } }
let f: Space.F<Int> = { a, b in Space.In(n: a.n + b) }
print(f(Space.In(), 4).n, Space.Box<Int>(t: 5).t)
class Base { typealias M<T> = [String: T]; func m() -> M<Int> { return ["x": 1] } }
class Sub: Base { func k() -> M<Bool> { return ["y": true] } }
print(Sub().m(), Sub().k())
