// A closure given one tuple may name its parts.
let ages = ["ann": 31]
ages.forEach { name, age in print(name, age) }
ages.forEach { print($0, $1) }
print(ages.map { name, age in "\(name) is \(age)" })
print(ages.filter { _, age in age > 30 }.count)
print(ages.mapValues { $0 + 1 }["ann"]!)

let sums = zip([1, 2, 3], [10, 20, 30]).map { a, b in a + b }
print(sums, zip([1, 2], [3, 4]).map { $0 * $1 })

let words = ["b", "a"]
for line in words.enumerated().map({ i, w in "\(i)\(w)" }) {
    print(line)
}
print(words.enumerated().map { $0.offset })

func apply(_ body: ((x: Int, y: String, z: [Int])) -> Int) -> Int {
    return body((2, "two", [2, 2]))
}

print(apply { x, y, z in
    let n = z.count
    let inner = { x + n }
    return inner() + y.count
})

func totals<K, V: Numeric>(_ d: [K: V]) -> V {
    var sum = V.zero
    d.forEach { _, v in
        sum += v
    }
    return sum
}

print(totals([1: 2.5]), totals(ages))

final class Item {
    let name: String

    init(_ name: String) {
        self.name = name
    }

    deinit {
        print("bye", name)
    }
}

func pairs() {
    let items = [(1, Item("a")), (2, Item("b"))]
    let kept = items.filter { n, item in n > 1 && item.name == "b" }
    print(kept.count, items.map { n, item in { item.name + "\(n)" } }[1]())
}

pairs()
