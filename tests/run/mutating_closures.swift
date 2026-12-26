// Non-escaping closures in a mutating method may use `self`, and string
// interpolation of arrays (also nested in structs and enums).
struct Tally {
    var total = 0
    var log: [String] = []

    mutating func add(_ xs: [Int]) {
        xs.forEach { total += $0 }
        log.append("added \(xs.count)")
    }

    mutating func addScaled(_ xs: [Int], by k: Int) {
        xs.forEach { x in
            self.total += x * k
            note("x\(x)")
        }
    }

    mutating func note(_ s: String) {
        log.append(s)
    }

    mutating func keep(where pred: (Int) -> Bool) -> [Int] {
        let kept = [1, 2, 3, 4].filter { pred($0) && $0 <= total }
        total = kept.count
        return kept
    }

    func describe() -> String {
        "\(total) \(log)"
    }
}

enum Shape {
    case points([Int])
    case empty
}

var t = Tally()
t.add([1, 2, 3])
t.addScaled([4], by: 10)
print(t.describe())
print(t.keep(where: { $0 % 2 == 0 }))
print("\(t)")
let nested = [[1, 2], [3]]
let shapes: [Shape] = [.points([5, 6]), .empty]
print("nested: \(nested), shapes: \(shapes)")

// Generic functions' non-escaping closures too.
func each<T>(_ xs: [T], _ body: (T) -> Void) {
    for x in xs {
        body(x)
    }
}

struct Sum {
    var total = 0

    mutating func add(_ xs: [Int]) {
        each(xs) { total += $0 }
    }
}

var sum = Sum()
sum.add([1, 2, 3])
print(sum.total)
