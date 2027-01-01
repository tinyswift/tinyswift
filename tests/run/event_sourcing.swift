import Foundation
// Event sourcing + undo stack + LRU cache + matrix.
struct LRU<K: Hashable, V> {
    private final class Node { let key: K; var value: V; var next: Node?; weak var prev: Node?; init(_ k: K, _ v: V) { key = k; value = v } }
    private var map: [K: Node] = [:]; private var head: Node?; private var tail: Node?; let capacity: Int
    init(capacity: Int) { precondition(capacity > 0); self.capacity = capacity }
    var count: Int { map.count }
    var keys: AnySequence<K> { AnySequence(sequence(first: head, next: { $0?.next }).lazy.prefix { $0 != nil }.map { $0!.key }) }
    private mutating func unlink(_ n: Node) { if let p = n.prev { p.next = n.next } else { head = n.next }; if let x = n.next { x.prev = n.prev } else { tail = n.prev }; n.next = nil; n.prev = nil }
    private mutating func push(_ n: Node) { n.next = head; head?.prev = n; head = n; tail = tail ?? n }
    subscript(k: K) -> V? {
        mutating get { guard let n = map[k] else { return nil }; unlink(n); push(n); return n.value }
        set {
            if let n = map[k] { unlink(n); map[k] = nil }
            guard let v = newValue else { return }
            let n = Node(k, v); push(n); map[k] = n
            if map.count > capacity, let t = tail { unlink(t); map.removeValue(forKey: t.key) }
        }
    }
}
var c = LRU<String, Int>(capacity: 2); c["a"] = 1; c["b"] = 2; _ = c["a"]; c["c"] = 3
print(c["b"] as Any, c["a"] ?? 0, Array(c.keys), c.count); c["a"] = nil; print(Array(c.keys))
enum Event: Codable, Equatable { case deposited(Int, note: String?), withdrawn(amount: Int), closed }
struct Account { private(set) var balance = 0; private(set) var isOpen = true
    enum Failure: Error, Equatable { case insufficient(needed: Int), closed }
    mutating func apply(_ e: Event) throws(Failure) { guard isOpen else { throw .closed }
        switch e { case .deposited(let n, _): balance += n
        case .withdrawn(let n) where n > balance: throw .insufficient(needed: n - balance)
        case .withdrawn(let n): balance -= n
        case .closed: isOpen = false } } }
let evs: [Event] = [.deposited(100, note: "x"), .withdrawn(amount: 30), .withdrawn(amount: 100), .closed, .deposited(1, note: nil)]
var acc = Account(); for (i, e) in evs.enumerated() { do { try acc.apply(e); print(i, acc.balance) } catch .insufficient(let n) { print(i, "short", n) } catch { print(i, error) } }
let j = JSONEncoder(); j.outputFormatting = .sortedKeys; let data = try j.encode(evs); print(String(data: data, encoding: .utf8)!); print(try JSONDecoder().decode([Event].self, from: data) == evs)
struct Matrix<T: Numeric & CustomStringConvertible>: CustomStringConvertible { let r: Int, c: Int; var g: [T]
    init(_ rows: [[T]]) { r = rows.count; c = rows.first?.count ?? 0; g = rows.flatMap { $0 } }
    init(r: Int, c: Int, fill: T = .zero) { (self.r, self.c) = (r, c); g = .init(repeating: fill, count: r * c) }
    subscript(_ i: Int, _ j: Int) -> T { get { g[i * c + j] } set { g[i * c + j] = newValue } }
    static func * (a: Self, b: Self) -> Self { precondition(a.c == b.r); var m = Self(r: a.r, c: b.c); for i in 0..<a.r { for j in 0..<b.c { for k in 0..<a.c { m[i, j] += a[i, k] * b[k, j] } } }; return m }
    var transposed: Self { var m = Self(r: c, c: r); for i in 0..<r { for j in 0..<c { m[j, i] = self[i, j] } }; return m }
    var description: String { stride(from: 0, to: g.count, by: c).map { g[$0..<($0 + c)].map(\.description).joined(separator: " ") }.joined(separator: "\n") } }
let m = Matrix([[1, 2, 3], [4, 5, 6]]); print(m * m.transposed); print(m.transposed); print(Matrix([[0.5]]) * Matrix([[4]]))
@propertyWrapper struct Undoable<Value> { private var past: [Value] = []; private var value: Value; init(wrappedValue: Value) { value = wrappedValue }
    var wrappedValue: Value { get { value } set { past.append(value); value = newValue } }
    var projectedValue: Self { get { self } set { self = newValue } }
    mutating func undo() -> Bool { guard let p = past.popLast() else { return false }; value = p; return true } }
struct Doc { @Undoable var text = "a"; @Undoable var size: Double = 12 }
var doc = Doc(); doc.text = "b"; doc.text += "c"; doc.size = 14; print(doc.text, doc.$text.undo(), doc.text, doc.$text.undo(), doc.$text.undo(), doc.text, doc.size)
let text = """
name: Ada; age: 36
name: Bob; age: x
name: ; age: 5
"""
let people = text.split(separator: "\n").compactMap { line -> (name: String, age: Int)? in
    let kv = Dictionary(uniqueKeysWithValues: line.split(separator: "; ").compactMap { p -> (String, String)? in let q = p.split(separator: ":", maxSplits: 1).map { $0.trimmingCharacters(in: .whitespaces) }; return q.count == 2 ? (q[0], q[1]) : nil })
    guard let n = kv["name"], !n.isEmpty, let a = kv["age"].flatMap(Int.init) else { return nil }
    return (n, a) }
print(people, people.map(\.age).max() as Any)
