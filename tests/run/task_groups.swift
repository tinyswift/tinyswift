// Task groups, async sequences and async function types (child tasks run
// eagerly; the output does not depend on the order they finish in).
func square(_ i: Int) async -> Int {
    return i * i
}

struct Fail: Error {}

func check(_ i: Int) async throws -> Int {
    if i == 3 {
        throw Fail()
    }
    return i
}

actor Counter {
    var count = 0
    func increment() {
        count += 1
    }
}

let total = await withTaskGroup(of: Int.self) { group in
    for i in 1...4 {
        group.addTask { await square(i) }
    }
    var sum = 0
    for await v in group {
        sum += v
    }
    return sum
}
print(total)

let names = await withTaskGroup(of: String.self, returning: [String].self) { group in
    for n in ["b", "c", "a"] {
        group.addTask { n.uppercased() }
    }
    var out: [String] = []
    while let n = await group.next() {
        out.append(n)
    }
    return out.sorted()
}
print(names)

let counter = Counter()
await withTaskGroup(of: Void.self) { group in
    for _ in 0..<5 {
        group.addTask { await counter.increment() }
    }
    await group.waitForAll()
}
print(await counter.count)

do {
    let s = try await withThrowingTaskGroup(of: Int.self) { group in
        for i in 1...2 {
            group.addTask { try await check(i) }
        }
        var s = 0
        for try await v in group {
            s += v
        }
        return s
    }
    print("ok", s)
    let t = try await withThrowingTaskGroup(of: Int.self) { group in
        for i in 1...4 {
            group.addTask { try await check(i) }
        }
        var s = 0
        for try await v in group {
            s += v
        }
        return s
    }
    print("ok", t)
} catch {
    print("failed")
}

struct Countdown: AsyncSequence {
    typealias Element = Int
    let start: Int

    struct AsyncIterator: AsyncIteratorProtocol {
        var current: Int
        mutating func next() async -> Int? {
            if current == 0 {
                return nil
            }
            current -= 1
            return current + 1
        }
    }

    func makeAsyncIterator() -> AsyncIterator {
        return AsyncIterator(current: start)
    }
}

outer: for await n in Countdown(start: 5) {
    for await m in Countdown(start: 2) where m == 1 {
        if n == 2 {
            break outer
        }
        print(n, m)
    }
}

func twice(_ f: (Int) async -> Int, _ x: Int) async -> Int {
    return await f(await f(x))
}

print(await twice({ x in await square(x) }, 3))
let add: (Int, Int) async throws -> Int = { a, b in
    try await check(a) + b
}
print(try await add(1, 2))
