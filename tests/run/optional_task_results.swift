// Task groups, streams and raw memory of types written with `?`.

func first(_ values: [Int?]) async -> [Int] {
    await withTaskGroup(of: Int?.self) { group in
        for v in values {
            group.addTask { v }
        }
        var found: [Int] = []
        for await v in group {
            if let v {
                found.append(v)
            }
        }
        return found.sorted()
    }
}

print(await first([3, nil, 1, nil, 2]))

struct Late: Error {}

func timeout<T: Sendable>(_ limit: Duration, _ work: @escaping @Sendable () async throws -> T) async throws -> T? {
    try await withThrowingTaskGroup(of: T?.self) { group in
        group.addTask { try await work() }
        group.addTask {
            try await Task.sleep(for: limit)
            return nil
        }
        defer { group.cancelAll() }
        return try await group.next()!
    }
}

let quick = try await timeout(.seconds(5)) { "done" }
print(quick ?? "late")
let slow = try await timeout(.milliseconds(5)) { () async throws -> Int in
    try await Task.sleep(for: .seconds(5))
    return 1
}
print(slow ?? -1)
do {
    _ = try await timeout(.seconds(5)) { () async throws -> Int in throw Late() }
} catch {
    print("failed", error is Late)
}

let pairs = await withTaskGroup(of: [String: Int].self, returning: [String]?.self) { group in
    group.addTask { ["a": 1] }
    group.addTask { ["b": 2] }
    var keys: [String] = []
    for await part in group {
        keys += part.keys
    }
    return keys.isEmpty ? nil : keys.sorted()
}
print(pairs ?? [])

let (stream, feed) = AsyncStream.makeStream(of: String?.self)
feed.yield("x")
feed.yield(nil)
feed.finish()
var seen = 0
for await item in stream {
    seen += 1
    print(item ?? "nothing")
}
print(seen)

// `reduce(0, +)` of a group: the literal has the type of its elements.
func sum(_ values: [Double]) async -> Double {
    await withTaskGroup(of: Double.self) { group in
        for v in values {
            group.addTask { v * 2 }
        }
        return await group.reduce(0, +)
    }
}

print(await sum([1.5, 2]))

struct Bag<E> {
    var items: [E]

    func combined<R>(_ start: R, _ step: (R, E) -> R) -> R {
        var r = start
        for x in items {
            r = step(r, x)
        }
        return r
    }
}

print(Bag(items: [0.5, 2]).combined(0, +), Bag(items: [3, 4]).combined(1, *), Bag(items: ["a", "b"]).combined("", +))
