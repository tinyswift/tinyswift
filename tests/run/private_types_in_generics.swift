// A generic type with a private type in it.
final class LRU<Key: Hashable> {
    private struct Node { let key: Key; }
    private var head: [Node]
    init(_ k: Key) { head = [Node(key: k)] }
    var first: Key? { head.first?.key }
}
let c = LRU("a")
print(c.first ?? "")

struct Counter<Key: Hashable> {
    private enum State { case empty, full(Int) }
    private final class Shared { var state = State.empty }
    private let shared = Shared()

    mutating func add() {
        if case .full(let n) = shared.state {
            shared.state = .full(n + 1)
        } else {
            shared.state = .full(1)
        }
    }

    var count: Int {
        if case .full(let n) = shared.state { n } else { 0 }
    }
}
var counter = Counter<String>()
counter.add()
counter.add()
print(counter.count)
