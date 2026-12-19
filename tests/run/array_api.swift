// The array API through tinyIR: searching, inserting, removing, sorting.
struct Card: Comparable, CustomStringConvertible {
    var rank: Int
    var tag: String
    static func < (a: Card, b: Card) -> Bool { a.rank < b.rank }
    var description: String { "\(rank)\(tag)" }
}

final class Token {
    let id: Int
    init(id: Int) { self.id = id }
}

// A deterministic pseudo-random sequence.
var seed = 12345
func next() -> Int {
    seed = (seed &* 1103515245 &+ 12345) % 2147483648
    return seed / 65536 % 1000
}

var xs: [Int] = []
for _ in 0..<3000 {
    xs.append(next())
}
let sorted = xs.sorted()
var ok = sorted.count == xs.count
for i in 1..<sorted.count where sorted[i - 1] > sorted[i] {
    ok = false
}
print("sorted 3000:", ok, sorted.first ?? -1, sorted.last ?? -1, xs.min() ?? -1, xs.max() ?? -1)

// Stability: equal ranks keep their order.
var cards: [Card] = []
for i in 0..<12 {
    cards.append(Card(rank: i % 3, tag: "#\(i)"))
}
cards.sort()
print(cards)
print(cards.min() ?? Card(rank: -1, tag: "none"), cards.max() ?? Card(rank: -1, tag: "none"))

// Searching.
let words = ["pear", "fig", "apple", "fig"]
print(words.contains("fig"), words.contains("kiwi"), words.firstIndex(of: "fig") ?? -1, words.firstIndex(of: "kiwi") ?? -1)
print(words.sorted(), words.reversed() as [String], words.joined(separator: "+"))

// Inserting and removing keep values independent.
var a = [1, 2, 3]
let before = a
a.insert(0, at: 0)
a.insert(9, at: a.count)
a.insert(5, at: 2)
print(a, before)
print(a.remove(at: 2), a.removeFirst(), a)
a.swapAt(0, a.count - 1)
print(a)
a += a
a = a + [7] + []
print(a, a.count)
var empty: [Int] = []
empty += []
empty.append(contentsOf: [])
print(empty, empty.isEmpty, empty.sorted(), empty.min() ?? -1)

// Arrays of objects are retained and released as they move.
var tokens = [Token(id: 3), Token(id: 1), Token(id: 2)]
tokens.insert(Token(id: 0), at: 1)
let removed = tokens.remove(at: 0)
tokens.swapAt(0, 2)
tokens.append(contentsOf: tokens)
print(removed.id, [tokens[0].id, tokens[1].id, tokens[2].id], tokens.count)
for (i, t) in tokens.enumerated() where i % 2 == 0 {
    print(i, t.id, terminator: "; ")
}
print()

// Labeled loops over arrays.
outer: for row in [[1, 2], [3, 4], [5, 6]] {
    for x in row {
        if x == 4 { continue outer }
        if x == 6 { break outer }
        print(x, terminator: " ")
    }
}
print()
