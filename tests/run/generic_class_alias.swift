// A type alias for an instance of a generic class.
class Pair<A, B> {
    var first: A
    var second: B
    init(_ first: A, _ second: B) {
        self.first = first
        self.second = second
    }
    func swapped() -> Pair<B, A> {
        return Pair<B, A>(second, first)
    }
}
typealias Flag = Bool
typealias FlagPair = Pair<Flag, Int>

class Named {
    var pair: FlagPair?
}

func show(_ p: FlagPair?) {
    if let p {
        print(p.first, p.second)
    } else {
        print("none")
    }
}

show(nil)
show(Pair(true, 2))
let named = Named()
named.pair = Pair(3, false).swapped()
show(named.pair)
