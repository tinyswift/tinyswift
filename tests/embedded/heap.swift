// Objects, strings, dictionaries and arrays on a microcontroller, in the
// memory that the C back end sets aside (see scripts/embedded.sh).
final class Node {
    let name: String
    var next: Node?
    init(_ name: String, _ next: Node?) {
        self.name = name
        self.next = next
    }
    deinit { print("bye \(name)") }
}

func countNames() {
    var list: Node? = nil
    for i in 1...3 {
        list = Node("node \(i)", list)
    }
    var n = 0
    while let node = list {
        n += node.name.count
        list = node.next
    }
    print(n, 1.5 * Double(n), "é".count)
}

var counts: [String: Int] = [:]
for word in "the cat and the dog and the bird".split(separator: " ") {
    counts[String(word), default: 0] += 1
}
for word in counts.keys.sorted() {
    print(word, counts[word]!)
}
countNames()

// More than the memory holds, unless what is freed is used again.
var total = 0
for round in 0..<20 {
    var numbers: [Int] = []
    for i in 0..<10000 {
        numbers.append(i + round)
    }
    total += numbers.reduce(0, +)
}
print(total)
