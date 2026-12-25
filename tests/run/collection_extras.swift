// zip, flatMap, lastIndex/last(where:), max/min of Comparable values and
// CaseIterable enums.

struct P: Comparable {
    let v: Int
    static func < (a: P, b: P) -> Bool {
        return a.v < b.v
    }
}
print([P(v: 2), P(v: 1)].sorted().map { $0.v }, max(P(v: 1), P(v: 3)).v, min(P(v: 1), P(v: 3)).v)
print(max("apple", "banana"), min("apple", "banana"))
var a = [1, 2, 3, 2]
a.swapAt(0, 2)
print(a, a.lastIndex(of: 2)!, a.lastIndex(where: { $0 > 2 })!, a.last(where: { $0 < 3 })!)
for (n, s) in zip([1, 2, 3], ["x", "y"]) {
    print(n, s)
}
let pairs = zip(["a", "b"], [10, 20]).map { "\($0.0)=\($0.1)" }
print(pairs)
print([[1], [2, 3]].flatMap { $0 }, ["ab", "c"].flatMap { Array($0) })
enum Suit: CaseIterable {
    case hearts, spades
}
print(Suit.allCases.count, Suit.allCases.map { "\($0)" })
for s in Suit.allCases {
    print(s)
}
struct Deck {
    enum Rank: Int, CaseIterable {
        case one = 1, two
    }
}
print(Deck.Rank.allCases.map { $0.rawValue })
