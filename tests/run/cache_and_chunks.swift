// A cache of the last used values, chunks of collections and versions.

// LRU cache, linked list with weak refs, iterator adaptors, Comparable tuples, subscripts, custom sequences
final class Node<K: Hashable, V> { let key: K; var value: V; var next: Node?; weak var previous: Node?
    init(_ key: K, _ value: V) { (self.key, self.value) = (key, value) } }
final class LRU<K: Hashable, V>: Sequence {
    private var table: [K: Node<K, V>] = [:]
    private var head: Node<K, V>?, tail: Node<K, V>?
    let capacity: Int
    private(set) var evicted: [K] = []
    init(capacity: Int) { self.capacity = capacity }
    private func unlink(_ n: Node<K, V>) {
        if let p = n.previous { p.next = n.next } else { head = n.next }
        if let x = n.next { x.previous = n.previous } else { tail = n.previous }
        n.next = nil; n.previous = nil
    }
    private func push(_ n: Node<K, V>) { n.next = head; head?.previous = n; head = n; tail = tail ?? n }
    subscript(key: K) -> V? {
        get { guard let n = table[key] else { return nil }; if n !== head { unlink(n); push(n) }; return n.value }
        set {
            switch (table[key], newValue) {
            case let (n?, v?): n.value = v; unlink(n); push(n)
            case let (nil, v?):
                let n = Node(key, v); table[key] = n; push(n)
                if table.count > capacity, let last = tail { unlink(last); table[last.key] = nil; evicted.append(last.key) }
            case let (n?, nil): unlink(n); table.removeValue(forKey: key)
            case (nil, nil): break
            }
        }
    }
    func makeIterator() -> AnyIterator<(key: K, value: V)> { var at = head; return AnyIterator { defer { at = at?.next }; return at.map { ($0.key, $0.value) } } }
}
let cache = LRU<String, Int>(capacity: 3)
for (i, w) in "a b c a d b e".split(separator: " ").map(String.init).enumerated() { cache[w] = (cache[w] ?? 0) + i }
print(cache.map { "\($0.key)=\($0.value)" }, cache.evicted, cache["zz"] as Any)
cache["d"] = nil; cache["b"]? += 100
print(cache.map(\.key), cache["b"]!, cache.contains { $0.value > 100 })

struct Chunks<Base: Collection>: Sequence { let base: Base, size: Int
    struct Iterator: IteratorProtocol { let base: Base, size: Int; var at: Base.Index
        mutating func next() -> Base.SubSequence? {
            guard at < base.endIndex else { return nil }
            let end = base.index(at, offsetBy: size, limitedBy: base.endIndex) ?? base.endIndex
            defer { at = end }
            return base[at..<end]
    } }
    func makeIterator() -> Iterator { Iterator(base: base, size: size, at: base.startIndex) } }
extension Collection { func chunked(_ n: Int) -> Chunks<Self> { Chunks(base: self, size: n) } }
print([1, 2, 3, 4, 5].chunked(2).map(Array.init), "swiftly".chunked(3).map(String.init), Array((1...7).chunked(3)).count)
struct Version: Comparable, LosslessStringConvertible, Hashable { let parts: [Int]
    init?(_ s: String) { let p = s.split(separator: ".", omittingEmptySubsequences: false).map { Int($0) }; guard !p.contains(nil), p.count <= 3 else { return nil }; parts = p.map { $0! } + Array(repeating: 0, count: 3 - p.count) }
    var description: String { parts.map(String.init).joined(separator: ".") }
    static func < (a: Version, b: Version) -> Bool { a.parts.lexicographicallyPrecedes(b.parts) } }
print(["1.2", "1.10.1", "x", "1.2.0", "0.9", "1..2"].compactMap(Version.init).sorted().map(\.description), Version("1.2") == Version("1.2.0"), Set(["1", "1.0"].compactMap { Version($0) }).count)
struct Person { var name: String, age: Int, city: String? }
let people = [Person(name: "Ann", age: 30, city: "Rome"), Person(name: "Bob", age: 25, city: nil), Person(name: "Cid", age: 30, city: "Oslo"), Person(name: "Dee", age: 25, city: "Rome")]
print(people.sorted { ($0.age, $1.name) < ($1.age, $0.name) }.map(\.name), Dictionary(grouping: people, by: \.city).map { ($0.key ?? "-", $0.value.count) }.sorted { $0.0 < $1.0 }.map { "\($0.0)\($0.1)" })
