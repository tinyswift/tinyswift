// Initializers in extensions of Array, Dictionary and Optional.
extension Array {
    init(twice x: Element) { self.init(); append(x); append(x) }
    init(_ n: Int, make: (Int) -> Element) {
        self = []
        for i in 0..<n { self.append(make(i)) }
    }
    func same() -> Self { Self(twice: self[0]) }
}
extension Array where Element == Int {
    init(upTo n: Int, step: Int = 1) {
        self.init()
        var i = 0
        while i < n { append(i); i += step }
    }
}
extension Dictionary {
    init(keys: [Key], value: Value) {
        self.init()
        for k in keys { self[k] = value }
    }
}
extension Dictionary where Value == Int {
    init(counting xs: [Key]) {
        self = [:]
        for x in xs { self[x] = (self[x] ?? 0) + 1 }
    }
}
extension Optional {
    init(_ x: Wrapped, if ok: Bool) { if ok { self = x } else { self = nil } }
}
extension Array where Element: Comparable {
    init(sorting a: Element, _ b: Element) { self = a < b ? [a, b] : [b, a] }
}
print(Array(twice: 3), [Int](twice: 4), Array<String>(twice: "a"))
print([Int](3, make: { $0 * $0 }), [String](2) { "s\($0)" })
print(Array(upTo: 4), [Int](upTo: 10, step: 3), [7, 8].same())
let d = Dictionary(keys: ["a", "b"], value: 1)
print(d["a"] ?? 0, d.count)
let c = Dictionary(counting: [1, 2, 1])
print(c[1] ?? 0, c[2] ?? 0, [String: Int](counting: ["x"]).count)
let o = Optional(5, if: true)
let p: Int? = Optional(5, if: false)
print(o ?? 0, p ?? 0)
print(Array(sorting: "z", "b"), Array("hey").count, Array(repeating: 1, count: 2), Array([1, 2]))
let e: [Double] = Array(twice: 1)
print(e)
extension Array {
    init(pair x: Element) where Element: Equatable { self = [x, x] }
}
print([Int](pair: 5), Array(pair: "p"))
