func apply(_ f: (Int) -> Int, _ x: Int) -> Int {
    return f(x)
}
func double(_ x: Int) -> Int { x * 2 }
func makeCounter() -> () -> Int {
    var count = 0
    return {
        count += 1
        return count
    }
}
func makeAdder(_ n: Int) -> (Int) -> Int {
    return { x in x + n }
}
func run() {
    print(apply(double, 21), apply({ $0 + 1 }, 1))
    let c = makeCounter()
    print(c(), c(), c())
    let c2 = makeCounter()
    print(c2(), c())
    let add5 = makeAdder(5)
    print(add5(10), apply(add5, 1))
    var total = 0
    let addTo = { (x: Int) in total += x }
    addTo(3)
    addTo(4)
    print(total)
    total = 100
    addTo(1)
    print(total)
    let name = "tiny"
    let greet: (String) -> String = { s in "\(s), \(name)!" }
    print(greet("hi"), greet)
    var fs: [() -> Int] = []
    for i in 0..<3 {
        fs.append({ i * 10 })
    }
    print(fs.count, fs[2](), fs[0]())
}
run()

// Closure-taking array methods.
struct Item {
    var name: String
    var price: Int
}
final class Ledger {
    var entries: [Int] = []
    var onAdd: ((Int) -> Void)?
    func add(_ x: Int) {
        entries.append(x)
        if let f = onAdd {
            f(x)
        }
    }
}
func methods() {
    let xs = [5, 3, 8, 1, 9, 2]
    print(xs.map { $0 * $0 }, xs.filter { $0 % 2 == 1 }, xs.reduce(0) { $0 + $1 }, xs.reduce(1) { $0 * $1 })
    print(xs.compactMap { $0 > 4 ? "\($0)" : nil }, xs.contains { $0 > 8 }, xs.contains(where: { $0 > 9 }))
    print(xs.firstIndex { $0 > 5 } ?? -1, xs.first { $0 < 3 } ?? -1, xs.allSatisfy { $0 > 0 }, xs.allSatisfy { $0 > 1 })
    print(xs.sorted(by: { $0 > $1 }), xs.sorted { $0 % 3 < $1 % 3 })
    var ys = xs
    ys.sort { $0 > $1 }
    ys.removeAll { $0 % 3 == 0 }
    print(ys, xs)
    let items = [Item(name: "pen", price: 3), Item(name: "book", price: 12), Item(name: "cup", price: 5)]
    let names = items.filter { $0.price > 4 }.map { $0.name.uppercased() }
    print(names, items.map { $0.price }.reduce(0) { $0 + $1 })
    let byPrice = items.sorted { $0.price > $1.price }
    print(byPrice.map { "\($0.name)=\($0.price)" }.joined(separator: " "))
    var seen: [String] = []
    items.forEach { seen.append($0.name) }
    print(seen)
    // Nested closures share a captured variable.
    var hits = 0
    let outer = { () -> () -> Int in
        return {
            hits += 1
            return hits
        }
    }
    let inner = outer()
    _ = inner()
    _ = inner()
    print(hits, inner())
    // A closure stored in an object.
    let ledger = Ledger()
    var sum = 0
    ledger.onAdd = { sum += $0 }
    ledger.add(4)
    ledger.add(6)
    ledger.onAdd = nil
    ledger.add(100)
    print(sum, ledger.entries)
}
methods()
