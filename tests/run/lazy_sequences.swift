// What `lazy` puts off, and when it works out what.
struct Fib: Sequence {
    func makeIterator() -> AnyIterator<Int> {
        var s = (0, 1)
        return AnyIterator {
            defer { s = (s.1, s.0 &+ s.1) }
            return s.0
        }
    }
}
let f = Fib()
var calls = 0
let xs = [1, 2, 3, 4, 5, 6]
let squares = xs.lazy.map { (x: Int) -> Int in
    calls += 1
    return x * x
}
print(calls)
for s in squares {
    if s > 4 {
        break
    }
    print(s)
}
print(calls)
print(f.lazy.filter { $0 % 2 == 0 }.prefix(5).map { $0 * 10 }.reduce(0, +))
print(f.lazy.compactMap { $0 > 3 ? "\($0)" : nil }.first { $0.count > 1 }!)
for x in f.lazy.map({ $0 * 2 }).dropFirst(2).prefix(while: { $0 < 40 }) {
    print(x, terminator: " ")
}
print()
print("hello".lazy.map { $0.uppercased() }.joined(), (1...5).lazy.map { $0 + 1 }.count)
print(["b": 2].lazy.map { $0.key }.first!, Set([3]).lazy.filter { $0 > 1 }.isEmpty)
print(Array(xs.lazy.flatMap { [$0, -$0] }.prefix(3)), xs.lazy.contains { $0 == 3 }, xs.lazy.sorted(by: >))
print((1...).lazy.map { $0 * 3 }.first { $0 > 10 }!)
struct P {
    let x: Int
    let lazy: Bool
}
print(P(x: 1, lazy: true).lazy, xs.lazy.enumerated().map { $0.offset }.count, xs.lazy.min()!)
