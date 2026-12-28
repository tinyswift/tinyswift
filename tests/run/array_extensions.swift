// Extensions of `Array`: members with the element type, and what they are
// used on.
extension Array {
    var second: Element? { return count > 1 ? self[1] : nil }
    var middle: Element {
        get { return self[count / 2] }
        set { self[count / 2] = newValue }
    }
    static var nothing: [Element] { return [] }

    static func twice(_ x: Element) -> [Element] { return [x, x] }
    static func + (a: [Element], b: Int) -> Int { return a.count + b }

    subscript(safe i: Int) -> Element? {
        get { return i >= 0 && i < count ? self[i] : nil }
        set {
            if let x = newValue, i < count { self[i] = x }
        }
    }
    subscript(from a: Int, to b: Int) -> [Element] { return Array(self[a..<b]) }

    func chunked(into size: Int) -> [[Element]] {
        var out: [[Element]] = []
        var start = 0
        while start < count {
            var part: [Element] = []
            for k in start..<(start + size < count ? start + size : count) { part.append(self[k]) }
            out.append(part)
            start += size
        }
        return out
    }
    func grouped<K: Hashable>(by key: (Element) -> K) -> [K: [Element]] {
        var out: [K: [Element]] = [:]
        for x in self { out[key(x), default: []].append(x) }
        return out
    }
    func converted<T>(_ f: (Element) -> T) -> [T] { return map { f($0) } }
    func zipped<B>(_ other: [B]) -> [(Element, B)] {
        var out: [(Element, B)] = []
        for i in 0..<(count < other.count ? count : other.count) { out.append((self[i], other[i])) }
        return out
    }
    func total(_ f: (Element) -> Int) -> Int {
        var sum = 0
        for x in self { sum += f(x) }
        return sum
    }
    func same() -> Array { return self }
    func doubled() -> Self { return self + self }
    func counter() -> () -> Int { return { self.count } }
    func describe() -> String { return "\(count): " + description }

    mutating func rotate() {
        if isEmpty { return }
        let x = removeFirst()
        append(x)
    }
    mutating func reset(to x: Element) {
        self = [x]
        append(x)
    }
}

let numbers = [1, 2, 3, 4, 5]
print(numbers.second ?? 0, numbers.middle, numbers.chunked(into: 2), numbers + 10, numbers + [6])
print(numbers[safe: 9] ?? -1, numbers[safe: 0]!, numbers[from: 1, to: 3], numbers[4])
print([Int]().second == nil, [[1], [2, 3]].second!, "abc".map { $0 }.second!, Array<Double>.nothing.count)
print(Array<Int>.twice(3), [true].doubled(), ["x"].same(), ["a", "b"].counter()(), numbers.describe())

var words = ["a", "b", "c"]
words.rotate()
print(words, words.middle)
words.middle = "z"
words[safe: 0] = "y"
words[safe: 7] = "never"
print(words)
words.reset(to: "q")
print(words)

let groups = numbers.grouped(by: { $0 % 2 == 0 })
print(groups[true]!, groups[false]!, numbers.converted { "\($0)" }, numbers.total { $0 * $0 })
for (n, w) in numbers.zipped(["one", "two"]) { print(n, w) }

struct Grid {
    var rows = [[1, 2], [3, 4, 5]]
    mutating func turn() {
        for i in 0..<rows.count { rows[i].rotate() }
    }
}
var grid = Grid()
grid.turn()
grid.rows[0].middle = 9
grid.rows.rotate()
print(grid.rows)

final class Node {
    let name: String
    init(_ name: String) { self.name = name }
}
var nodes = [Node("a"), Node("b"), Node("c")]
nodes.rotate()
print(nodes.converted { $0.name }, nodes.second!.name)

func report<T>(_ xs: [T]) -> Int { return xs.chunked(into: 2).count + xs.doubled().count }
print(report([1, 2, 3]), report(["x"]))
let empty: [Int] = .nothing
print(empty.isEmpty)
