// A program's own `min`, `max`, `abs` and `print` are overloads of Swift's.
func min(_ s: String) -> String {
    "least of " + s
}

func max<T>(_ items: [T], by key: (T) -> Int) -> T? {
    var best = items.first
    for item in items {
        if let b = best, key(item) > key(b) {
            best = item
        }
    }
    return best
}

struct Vector {
    var x: Int
    var y: Int
}

func abs(_ v: Vector) -> Vector {
    Vector(x: abs(v.x), y: abs(v.y))
}

func print(_ v: Vector) {
    print("<\(v.x), \(v.y)>")
}

func apply(_ f: (Int, Int) -> Int, _ a: Int, _ b: Int) -> Int {
    f(a, b)
}

print(min("words"), min(3, 2), min(4, 1, 7), max(2.5, 1))
print(max(["a", "ccc", "bb"], by: { $0.count }) ?? "none")
print(abs(Vector(x: -3, y: 4)))
print(abs(-5), abs(-2.5))
print(apply(max, 4, 9), apply(min, 4, 9))
print([3, 1, 2].reduce(0, max), [3, 1, 2].map(abs))
let least: (String) -> String = min
print(least("all"), separator: "", terminator: "!\n")

enum Level {
    static func print(_ n: Int) {
        Swift.print("level", n)
    }
}
Level.print(max(1, 2))
