// expect-error: 2:8: type 'Card' does not conform to protocol 'Comparable'
struct Card: Comparable {
    let rank: Int
    static func < (a: Card, b: Card) { print(a.rank < b.rank) }
}
