// `Mutex`: a value that tasks on several threads take turns with.
import Synchronization

struct Failure: Error {}

struct Stats {
    var count = 0
    var names: [String] = []
}

final class Cache: Sendable {
    let table = Mutex<[Int: Int]>([:])

    func square(_ n: Int) -> Int {
        return table.withLock { table in
            if let known = table[n] {
                return known
            }
            table[n] = n * n
            return n * n
        }
    }
}

let counter = Mutex(0)
let stats = Mutex(Stats())
let cache = Cache()

let total = await withTaskGroup(of: Int.self) { group in
    for i in 0..<200 {
        group.addTask {
            for _ in 0..<500 {
                counter.withLock { $0 += 1 }
            }
            stats.withLock { s in
                s.count += 1
                if i % 50 == 0 {
                    s.names.append("task \(i)")
                }
            }
            return cache.square(i % 10)
        }
    }
    var sum = 0
    for await n in group {
        sum += n
    }
    return sum
}
print(total, counter.withLock { $0 })
print(stats.withLock { $0.count }, stats.withLock { $0.names.sorted() })
print(cache.table.withLock { $0.count })

// The lock is free again after an error.
func take(_ n: Int) throws -> Int {
    return try counter.withLock { value in
        if n > value {
            throw Failure()
        }
        value -= n
        return value
    }
}
do {
    print(try take(99_000))
    print(try take(99_000))
} catch {
    print("not enough:", counter.withLock { $0 })
}

// A task started while the lock is held can take it afterwards.
let nested = Mutex(0)
func startLocked() async -> Int {
    return await withTaskGroup(of: Int.self) { group in
        nested.withLock { value in
            for i in 0..<20 {
                group.addTask {
                    return nested.withLock { value in
                        value += 1
                        return i
                    }
                }
            }
            value += 100
        }
        var sum = 0
        for await i in group {
            sum += i
        }
        return sum
    }
}
print(await startLocked(), nested.withLock { $0 })
let later = nested.withLock { value in
    let task = Task { nested.withLock { $0 += 1 } }
    value += 1
    return task
}
await later.value
print(nested.withLock { $0 })
