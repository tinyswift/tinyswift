// A class inherits `==` and `<`, which take the superclass.
class Item: Comparable {
    let rank: Int
    init(rank: Int) { self.rank = rank }
    static func == (a: Item, b: Item) -> Bool { a.rank == b.rank }
    static func < (a: Item, b: Item) -> Bool { a.rank < b.rank }
}
class Named: Item {
    var name = "?"
}
class Pair<T>: Equatable {
    var both: (T, T)
    init(_ a: T, _ b: T) { both = (a, b) }
    static func == (a: Pair<T>, b: Pair<T>) -> Bool { true }
}
class Words: Pair<String> {}
let a = Named(rank: 1)
let b = Named(rank: 2)
print(a == b, a != b, a < b, a > b, a <= b, a >= b, a == Item(rank: 1))
let all = [b, a]
print(all.contains(a), all == [b, a], all == [a, b], all.map { $0.rank })
let maybe: Named? = a
print(maybe == a, maybe == nil)
print(Words("a", "b") == Words("c", "d"), [Words("x", "y")] == [Words("x", "z")])
func smaller<T: Comparable>(_ x: T, _ y: T) -> T { y < x ? y : x }
print(smaller(a, b).name, smaller(b, a).rank)
