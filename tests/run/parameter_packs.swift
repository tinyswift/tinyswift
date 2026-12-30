func tuplify<each T>(_ t: repeat each T) -> (repeat each T) {
    return (repeat each t)
}
func prepend<First, each Rest>(value: First, to rest: repeat each Rest) -> (First, repeat each Rest) {
    return (value, repeat each rest)
}
func zip<each T, each U>(_ first: repeat each T, with second: repeat each U) -> (repeat (each T, each U)) {
    return (repeat (each first, each second))
}
func forward<each U>(_ u: repeat each U) -> (repeat each U) { return tuplify(repeat each u) }
func variadicMap<each T, each Result>(_ t: repeat each T, transform: repeat (each T) -> each Result) -> (repeat each Result) {
    return (repeat (each transform)(each t))
}
func show<each T: CustomStringConvertible>(_ x: repeat each T) {
    repeat print((each x).description, terminator: " ")
    print()
}
func equal<each T: Equatable>(_ a: (repeat each T), _ b: (repeat each T)) -> Bool {
    for (l, r) in repeat (each a, each b) { if l != r { return false } }
    return true
}
func count<each T>(_ x: repeat each T) -> Int {
    var n = 0
    for _ in repeat each x { n += 1 }
    return n
}
func firstBig<each T: BinaryInteger>(_ x: repeat each T) -> Int {
    var r = 0
    for v in repeat each x { if v < 5 { continue }; r = Int(v); break }
    return r
}
print(tuplify(1, "a", 2.5), tuplify(3), tuplify())
print(prepend(value: 1, to: "x", true), prepend(value: 2))
print(zip(1, "b", with: 2.0, false))
print(forward(1, 2))
let m = variadicMap(1, "ab", transform: { $0 + 1 }, { $0.count })
print(m)
show(1, "two", 3.5)
print(count(1, 2, 3, "x"), count(), firstBig(1, UInt8(9), 7))
struct V { static func make<each T>(_ x: repeat each T) -> String { "\((repeat each x))" }
    func both<each T: Sequence>(_ x: repeat each T) -> (repeat [(each T).Element]) { (repeat Array(each x)) } }
print(V.make(1, 2), V().both([1], "ab"))
func sum<each T>(_ x: repeat each T) -> Int where repeat each T: BinaryInteger {
    let all = (repeat Int(each x)); var s = 0
    repeat s += each all
    return s
}
print(sum(1, UInt8(2)), sum(5))

// Loops inside loops, which `break` and `continue` leave.
func pairs<each T>(_ xs: repeat each T) -> [String] {
    var out: [String] = []
    for x in repeat each xs {
        for k in 0..<4 {
            if k == 1 { continue }
            if k == 3 { break }
            out.append("\(x)\(k)")
        }
        if out.count >= 4 { break }
    }
    return out
}
print(pairs("a", 2, true))

// One pack function that calls another with more, and with fewer.
func more<each T>(_ xs: repeat each T) -> Int { count(repeat each xs, 1, 2) }
func first<First, each Rest>(_ x: First, _ rest: repeat each Rest) -> First { x }
print(more(), more("a"), first(1, "b", true))

// Closures, optionals and arrays of the elements.
func optionals<each T>(_ xs: repeat (each T)?) -> Int {
    var n = 0
    for x in repeat each xs {
        if x != nil { n += 1 }
    }
    return n
}
print(optionals(1, nil as String?, "a"))
func lazily<each T>(_ xs: repeat () -> each T) -> (repeat each T) { (repeat (each xs)()) }
print(lazily({ 1 }, { "b" }))
func equal<each T: Equatable>(_ a: repeat each T, to b: (repeat each T)) -> Bool {
    for (l, r) in repeat (each a, each b) {
        guard l == r else { return false }
    }
    return true
}
print(equal(1, "a", to: (1, "a")), equal(1, "a", to: (1, "b")))
