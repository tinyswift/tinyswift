// A generic cache with several policies, associated types and conditional conformance.
protocol EvictionPolicy { associatedtype Key: Hashable; init(); mutating func touched(_ k: Key); mutating func removed(_ k: Key); mutating func victim() -> Key? }
struct LRU<Key: Hashable>: EvictionPolicy { private var order: [Key] = []; init() {}; mutating func touched(_ k: Key) { removed(k); order.append(k) }; mutating func removed(_ k: Key) { order.removeAll { $0 == k } }; mutating func victim() -> Key? { order.first } }
struct LFU<Key: Hashable>: EvictionPolicy { private var uses: [Key: (count: Int, stamp: Int)] = [:]; private var clock = 0; init() {}
    mutating func touched(_ k: Key) { clock += 1; uses[k, default: (0, 0)].count += 1; uses[k]!.stamp = clock }; mutating func removed(_ k: Key) { uses[k] = nil }
    mutating func victim() -> Key? { uses.min { ($0.value.count, $0.value.stamp) < ($1.value.count, $1.value.stamp) }?.key } }
struct Cache<Value, Policy: EvictionPolicy> { typealias Key = Policy.Key; private var store: [Key: Value] = [:]; private var policy = Policy(); let capacity: Int; private(set) var stats = (hits: 0, misses: 0)
    init(capacity: Int, policy: Policy.Type = Policy.self) { precondition(capacity > 0); self.capacity = capacity }
    var count: Int { store.count }
    mutating func value(for k: Key, orInsert make: @autoclosure () throws -> Value) rethrows -> Value {
        if let v = store[k] { stats.hits += 1; policy.touched(k); return v }; stats.misses += 1; let v = try make()
        if store.count == capacity, let old = policy.victim() { store[old] = nil; policy.removed(old) }; store[k] = v; policy.touched(k); return v }
    func contains(_ k: Key) -> Bool { store.keys.contains(k) } }
extension Cache: Sequence { func makeIterator() -> Dictionary<Key, Value>.Iterator { store.makeIterator() } }
extension Cache where Value: AdditiveArithmetic { var total: Value { store.values.reduce(.zero, +) } }
func run<P: EvictionPolicy>(_ p: P.Type, _ keys: [P.Key]) -> (hits: Int, kept: Set<P.Key>) { var c = Cache<Int, P>(capacity: 2); for (i, k) in keys.enumerated() { _ = c.value(for: k, orInsert: i * 10) }; return (c.stats.hits, Set(c.map(\.key))) }
let keys = ["a", "b", "a", "a", "c", "b", "b", "a"]
let (h1, k1) = run(LRU<String>.self, keys); print(h1, k1.sorted()); let r2 = run(LFU<String>.self, keys); print(r2.hits, r2.kept.sorted())
var c = Cache<Double, LRU<Int>>(capacity: 3); for i in 1...4 { _ = c.value(for: i, orInsert: Double(i) / 2) }; print(c.total, c.count, c.contains(1), c.stats)
struct Oops: Error {}; do { _ = try c.value(for: 9, orInsert: try { () throws -> Double in throw Oops() }()) } catch { print("failed", error, c.count) }
print(c.sorted { $0.key < $1.key }.map { "\($0.key):\($0.value)" }.joined(separator: ","))
