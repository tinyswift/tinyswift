// expect-trap: Fatal error: Object of class Node deallocated with non-zero retain count
// The deinitializer keeps a reference to an object that is about to be freed.
final class Node {
    let name: String
    init(_ name: String) {
        self.name = name
    }
    deinit {
        print("end of \(name)")
        kept.append(self)
    }
}

nonisolated(unsafe) var kept: [Node] = []

func use() {
    let n = Node("a")
    print(n.name)
}

use()
print(kept.count)
