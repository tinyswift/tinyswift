import Foundation

// Foundation's `NSLock` around what several tasks change.
final class Counter: @unchecked Sendable {
    private let lock = NSLock()
    private var counts: [String: Int] = [:]
    func add(_ name: String) {
        lock.lock()
        defer { lock.unlock() }
        counts[name, default: 0] += 1
    }
    var total: Int { lock.withLock { counts.values.reduce(0, +) } }
    func half(_ name: String) throws -> Int {
        try lock.withLock {
            guard let n = counts[name] else { throw Missing(name: name) }
            return n / 2
        }
    }
}
struct Missing: Error {
    let name: String
}
let counter = Counter()
await withTaskGroup(of: Void.self) { group in
    for i in 0..<8 {
        group.addTask {
            for _ in 0..<100 { counter.add(i % 2 == 0 ? "even" : "odd") }
        }
    }
}
print(counter.total, try counter.half("odd"))
do {
    print(try counter.half("none"))
} catch let e as Missing {
    print("missing", e.name)
}
