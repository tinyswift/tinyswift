func greet(_ name: String, greeting: String = "Hello", punctuation: String = "!") -> String {
    return greeting + ", " + name + punctuation
}

struct Counter {
    var value = 0

    mutating func bump(by step: Int = 1) {
        value += step
    }

    func describe(prefix: String = "count") -> String {
        return "\(prefix): \(value)"
    }
}

final class Node<T> {
    var value: T
    var next: Node<T>?

    init(_ value: T, next: Node<T>? = nil) {
        self.value = value
        self.next = next
    }
}

func sum(_ xs: [Int], from start: Int = 0, scale: Int = 1) -> Int {
    var total = start
    for x in xs {
        total += x * scale
    }
    return total
}

func pick<T>(_ xs: [T], at i: Int = 0) -> T {
    return xs[i]
}

print(greet("Ann"))
print(greet("Bo", greeting: "Hi"))
print(greet("Cy", punctuation: "?"))
print(greet("Di", greeting: "Yo", punctuation: "."))
var c = Counter()
c.bump()
c.bump(by: 5)
print(c.describe(), c.describe(prefix: "n"))
let list = Node(1, next: Node(2))
print(list.value, list.next?.value ?? 0, list.next?.next == nil)
print(sum([1, 2, 3]), sum([1, 2, 3], from: 10), sum([1, 2], scale: 3), sum([1], from: 1, scale: 2))
print(pick(["a", "b"]), pick([7, 8], at: 1))
