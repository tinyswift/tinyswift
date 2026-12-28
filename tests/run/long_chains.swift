// Destroying a chain of a million objects must not need a stack that deep.
class Node {
    var next: Node?
    let number: Int
    init(_ number: Int, _ next: Node?) {
        self.number = number
        self.next = next
    }
    deinit {
        if number % 25_000 == 0 {
            print("deinit \(number)")
        }
    }
}

func makeList(_ n: Int) -> Node? {
    var first: Node? = nil
    for i in 1...n {
        first = Node(i, first)
    }
    return first
}

var list = makeList(100_000)
list = nil
print("list")

indirect enum Chain {
    case end
    case link(Int, Chain)
}

func makeChain(_ n: Int) -> Int {
    var chain = Chain.end
    for i in 1...n {
        chain = .link(i, chain)
    }
    if case .link(let i, _) = chain {
        return i
    }
    return 0
}
print("chain \(makeChain(100_000))")

func makeClosure(_ n: Int) -> () -> Int {
    var f: () -> Int = { 0 }
    for i in 1...n {
        let inner = f
        f = { i > 0 ? i : inner() }
    }
    return f
}
print("closure \(makeClosure(50_000)())")

// Each deinitializer runs before what the object holds is destroyed.
final class Link {
    var next: Link?
    weak var end: Link?
    let watched: Bool
    init(_ next: Link?, watched: Bool) {
        self.next = next
        self.watched = watched
    }
    deinit {
        if watched {
            print("end is \(end == nil ? "gone" : "alive")")
        }
    }
}

func weakChain() {
    let last = Link(nil, watched: false)
    var first = last
    for i in 1...2_000 {
        first = Link(first, watched: i % 500 == 0)
        first.end = last
    }
}
weakChain()
