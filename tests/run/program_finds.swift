// What realistic programs use: methods of their own next to the library's,
// generic methods as values, casts of what an `Any` holds.

extension Sequence {
    func sorted<V: Comparable>(by path: KeyPath<Element, V>) -> [Element] {
        sorted { $0[keyPath: path] < $1[keyPath: path] }
    }
    func map(_ n: Int) -> Int { n }
    func first(_ n: Int) -> Int { n }
}

let numbers: Set<Int> = [2, 1, 3]
print(numbers.sorted(), numbers.sorted(by: >), numbers.sorted(by: \.magnitude))
print(numbers.map { $0 * 2 }.count, numbers.map(7), numbers.first { $0 > 2 }!, numbers.first(4))

final class Trie {
    var next: [Character: Trie] = [:]
    var ends = false
    func insert<S: StringProtocol>(_ s: S) {
        var node = self
        for c in s {
            if node.next[c] == nil { node.next[c] = Trie() }
            node = node.next[c]!
        }
        node.ends = true
    }
    func words(_ start: String = "") -> [String] {
        (ends ? [start] : []) + next.sorted { $0.key < $1.key }.flatMap { $1.words(start + String($0)) }
    }
    func pair<A, B>(_ a: A, _ b: B) -> String { "\(a) and \(b)" }
    static func twice<T>(_ x: T) -> [T] { [x, x] }
}

let trie = Trie()
["car", "cart", "do"].forEach(trie.insert)
"dot cat".split(separator: " ").forEach(trie.insert)
print(trie.words())
let pair: (Int, String) -> String = trie.pair
print(pair(1, "x"), [1, 2].map(Trie.twice))

extension Array where Element: BinaryInteger {
    var average: Double { isEmpty ? 0 : Double(reduce(0, +)) / Double(count) }
}
print([1, 2, 4, 5].average, [UInt8(3), 4].average)

extension String {
    init(_ value: Double, radix: Int) { self = "\(value) in \(radix)" }
}
print(String(1.5, radix: 2), String(255, radix: 16))

var handlers: [(Any) -> Void] = []
func on<T>(_ type: T.Type, _ body: @escaping (T) -> Void) {
    handlers.append { body($0 as! T) }
}
on(Int.self) { print("number", $0) }
let held: Int? = 5
for handler in handlers {
    handler(4)
    handler(held as Any)
}
