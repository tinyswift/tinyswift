// Extensions of generic types with constraints, as in
// `extension Array where Element: Comparable` and `extension [Int]`.
extension Array where Element: Comparable {
    func largest() -> Element? {
        var best = first
        for x in self {
            if let b = best, x > b { best = x }
        }
        return best
    }
    var isSorted: Bool {
        var i = 1
        while i < count {
            if self[i] < self[i - 1] { return false }
            i += 1
        }
        return true
    }
    mutating func insertSorted(_ x: Element) {
        var i = 0
        while i < count && self[i] < x { i += 1 }
        insert(x, at: i)
    }
}
extension Array where Element == Int {
    func sum() -> Int {
        var t = 0
        for x in self { t += x }
        return t
    }
}
extension [String] {
    func shout() -> String { joined(separator: " ").uppercased() }
}
extension Array<Double> {
    var mean: Double {
        var t = 0.0
        for x in self { t += x }
        return isEmpty ? 0 : t / Double(count)
    }
}
extension Array where Element: Numeric {
    func total() -> Element {
        var t: Element = 0
        for x in self { t += x }
        return t
    }
}
extension Array where Element: Equatable {
    func uniqued() -> [Element] {
        var out: [Element] = []
        for x in self where !out.contains(x) { out.append(x) }
        return out
    }
}
extension Dictionary where Value: Comparable {
    func bestKey() -> Key? {
        var best: (Key, Value)? = nil
        for (k, v) in self {
            if let b = best { if v > b.1 { best = (k, v) } } else { best = (k, v) }
        }
        return best?.0
    }
}
extension Dictionary where Key == String, Value == Int {
    func value(_ k: String) -> Int { self[k] ?? 0 }
}
extension Optional where Wrapped == String {
    var orEmpty: String { self ?? "" }
}
extension Int? {
    var orZero: Int { self ?? 0 }
}
extension [String: [Int]] {
    func all(_ k: String) -> Int { (self[k] ?? []).sum() }
}
var xs = [3, 1, 2]
print(xs.largest() ?? -1, xs.isSorted, xs.sum(), xs.total())
xs = [1, 3, 5]
xs.insertSorted(4)
print(xs, xs.isSorted)
print(["b", "c", "a"].largest() ?? "", ["hi", "you"].shout())
print([1.5, 2.5].mean, [1.5, 2.5].total())
print([1, 1, 2, 3, 2].uniqued(), ["a", "a"].uniqued())
print(["a": 1, "b": 5, "c": 3].bestKey() ?? "?")
print(["a": 1].value("a"), ["a": 1].value("z"))
let s: String? = nil
print(s.orEmpty.isEmpty, ("x" as String?).orEmpty)
let n: Int? = 4
print(n.orZero)
print(["q": [1, 2, 3]].all("q"))
let bytes: [UInt8] = [1, 2]
let sum: UInt8 = bytes.reduce(0, +)
print(sum, bytes.reduce(0) { $0 + Int($1) }, ([1, 2.5] as [Float]).reduce(0, +))
