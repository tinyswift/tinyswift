let a = Array(0..<4)
print(a, (1...3).map { $0 * 10 })
for i in (0..<3).reversed() {
    print(i, terminator: " ")
}
print()
let r: Range<Int> = 2..<5
print(r, r.count, r.contains(4), r.contains(5), r.isEmpty, r.lowerBound, r.upperBound)
let c = 1...3
print(c, c.count, c.contains(3))
var sum = 0
for x in r {
    sum += x
}
print(sum, r == 2..<5, (0..<0).isEmpty)
for i in stride(from: 0, to: 10, by: 3) {
    print(i, terminator: " ")
}
for i in stride(from: 5, through: 1, by: -2) {
    print(i, terminator: " ")
}
print()
print(Array(stride(from: 0, through: 6, by: 2)), (0..<5).filter { $0 % 2 == 0 }, (1...4).reduce(0) { $0 + $1 })
let xs = [10, 20, 30, 40]
print(Array(xs[1..<3]), Array(xs[1...2]))
var s = "ab"
s.append(contentsOf: "cd")
print(s)
struct P: Sequence {
    func makeIterator() -> I { I() }
}
struct I: IteratorProtocol {
    var n = 0
    mutating func next() -> Int? {
        n += 1
        return n < 4 ? n : nil
    }
}
func collect<S: Sequence>(_ s: S) -> [S.Element] {
    var r: [S.Element] = []
    for x in s { r.append(x) }
    return r
}
print(P().map { $0 * 2 }, collect(P()), Array(P()), P().contains(2))
let window = 1..<4
print(window.map { $0 * $0 }, Array(window), Array(window.reversed()), window.contains(0))
