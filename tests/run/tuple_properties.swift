// Names and values of a tuple as properties of types.
struct Size {
    let (width, height) = (3, 4)
    private var (scale, name): (Double, String) = (1.5, "size")
    static let (small, large) = (1, 100)
    var (a, b, c): (Int, Int, Int)

    func text() -> String {
        "\(name) \(Double(width * height) * scale) \(a + b + c)"
    }

    mutating func grow() {
        scale *= 2
        a = b
    }

    init(_ a: Int) {
        self.a = a
        b = 20
        c = 30
    }
}

var size = Size(10)
print(size.width, size.height, size.text())
size.grow()
print(size.text(), Size.small + Size.large)

final class Counter {
    var (hits, misses) = (0, 0)
    let (first, second) = ([1, 2], max(3, 4))

    func count(_ hit: Bool) {
        let (a, b) = hit ? (1, 0) : (0, 1)
        hits += a
        misses += b
    }
}

let counter = Counter()
counter.count(true)
counter.count(true)
counter.count(false)
print(counter.hits, counter.misses, counter.first, counter.second)

enum Limits {
    static var (low, high) = (low: 0, high: 10)
}

Limits.low = 5
print(Limits.low..<Limits.high)
