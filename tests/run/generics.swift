func identity<T>(_ x: T) -> T {
    return x
}

func largest<T: Comparable>(_ items: [T]) -> T? {
    guard var best = items.first else { return nil }
    for x in items where x > best {
        best = x
    }
    return best
}

func swapPair<A, B>(_ p: (A, B)) -> (B, A) {
    return (p.1, p.0)
}

func mapAll<T, U>(_ xs: [T], _ f: (T) -> U) -> [U] {
    var out: [U] = []
    for x in xs {
        out.append(f(x))
    }
    return out
}

func count<T>(of value: T, in xs: [T]) -> Int where T: Equatable {
    var n = 0
    for x in xs where x == value {
        n += 1
    }
    return n
}

func repeated<T>(_ x: T, times: Int) -> [T] {
    return Array(repeating: x, count: times)
}

func firstOr<T>(_ xs: [T], _ fallback: T) -> T {
    if let f = xs.first {
        return f
    }
    return fallback
}

struct Point {
    var x: Int
    var y: Int
}

func describe<K: Hashable, V>(_ d: [K: V], _ key: K) -> String {
    if let v = d[key] {
        return "\(key) -> \(v)"
    }
    return "\(key) missing"
}

print(identity(42), identity("hi"), identity(2.5))
print(identity(Point(x: 1, y: 2)).y)
print(largest([3, 9, 2]) ?? -1, largest(["pear", "apple"]) ?? "", largest([Double]()) == nil)
let sp = swapPair((1, "one"))
print(sp.0, sp.1)
print(mapAll([1, 2, 3]) { $0 * 10 })
print(mapAll(["a", "bb"]) { s in s.count })
print(count(of: 2, in: [1, 2, 2, 3]), count(of: "x", in: ["x", "y"]))
print(repeated("ab", times: 3))
let empty: [Int] = []
print(firstOr(empty, 7), firstOr([5], 7))
print(describe(["a": 1], "a"), describe([1: true], 2))
let n: Int = identity(5)
print(n)

func maxOf<T: Comparable>(_ a: T, _ b: T) -> T {
    a > b ? a : b
}

func maxOf3<T: Comparable>(_ a: T, _ b: T, _ c: T) -> T {
    return maxOf(maxOf(a, b), c)
}

func twice<T>(_ x: T, _ f: (T) -> T) -> T {
    return f(f(x))
}

func sumDown<T>(_ tag: T, _ n: Int) -> Int {
    if n == 0 {
        return 0
    }
    return n + sumDown(tag, n - 1)
}

print(maxOf3(4, 11, 7), maxOf3("b", "c", "a"), maxOf(1.5, 0.5))
print(twice(3) { $0 * $0 }, twice("ab") { $0 + "!" })
print(sumDown("x", 4), sumDown(true, 3))
let maybe: Int? = 3
print(identity(maybe) ?? 0)
