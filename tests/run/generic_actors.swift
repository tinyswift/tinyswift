// Generic actors.
actor Cache<Key: Hashable & Sendable, Value: Sendable> {
    private var items: [Key: Value] = [:]
    private(set) var hits = 0
    private(set) var misses = 0
    func value(for key: Key, orLoad load: @Sendable (Key) async throws -> Value) async rethrows -> Value {
        if let v = items[key] { hits += 1; return v }
        misses += 1
        let v = try await load(key)
        items[key] = v
        return v
    }
}
let cache = Cache<String, Int>()
var total = 0
for w in ["a", "bb", "a", "ccc", "bb", "a"] {
    total += await cache.value(for: w) { $0.count }
}
print(total, await cache.hits, await cache.misses)
