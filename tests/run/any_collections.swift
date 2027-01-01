// `any Sequence<T>`, `any Collection<T>` and `any Collection`.

func total(_ xs: any Sequence<Int>) -> Int {
    var sum = 0
    for x in xs {
        sum += x
    }
    return sum
}
print(total([1, 2, 3]), total(1...4), total(Set([5])), total([1, 2, 3].lazy.map { $0 * 2 }))

struct Countdown: Sequence, IteratorProtocol {
    var n: Int

    mutating func next() -> Int? {
        if n == 0 {
            return nil
        }
        n -= 1
        return n + 1
    }
}
print(total(Countdown(n: 3)))

let words: any Collection<String> = ["one", "two", "three"]
print(words.count, words.isEmpty, words.first!, words.map { $0.count }, words.contains("two"))
print(words)

var anything: any Collection = [1, 2]
print(anything.count)
anything = "héllo"
print(anything.count, anything.first!)
anything = ["a": 1]
print(anything.count, anything.isEmpty)

let several: [any Collection] = [[1, 2, 3], "ab", Set<Int>(), 0..<10]
for c in several {
    print(c.count, c.isEmpty)
}

func longest(_ all: [any Collection<Int>]) -> (any Collection<Int>)? {
    return all.max { $0.count < $1.count }
}
if let most = longest([[1], [1, 2], 5..<9]) {
    print(most.count, most.reduce(0, +), Array(most))
}
print(longest([]) == nil)

// Opened by a generic function.
func describe<C: Collection>(_ c: C) -> String {
    return "\(c.count) elements"
}
print(describe(words), several.map { describe($0) })

var steps: any IteratorProtocol<Int> = [7, 8].makeIterator()
while let x = steps.next() {
    print(x)
}

class Box {
    let items: any Sequence<String>

    init(_ items: any Sequence<String>) {
        self.items = items
    }
}
print(Box(["x", "y"]).items.sorted().joined(separator: "-"))
