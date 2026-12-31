// What `AsyncSequence` gives: methods that make other asynchronous
// sequences, and those that wait for all elements.
struct Counter: AsyncSequence {
    typealias Element = Int
    let limit: Int
    struct AsyncIterator: AsyncIteratorProtocol {
        var i = 0
        let limit: Int
        mutating func next() async -> Int? {
            if i == limit {
                return nil
            }
            i += 1
            await Task.yield()
            return i
        }
    }
    func makeAsyncIterator() -> AsyncIterator {
        return AsyncIterator(limit: limit)
    }
}

struct Failing: AsyncSequence, AsyncIteratorProtocol {
    typealias Element = String
    struct Broken: Error {}
    var left = 2
    mutating func next() async throws -> String? {
        if left == 0 {
            throw Broken()
        }
        left -= 1
        return "item \(left)"
    }
    func makeAsyncIterator() -> Failing {
        return self
    }
}

struct TooBig: Error {
    let value: Int
}

func numbers(_ n: Int) -> AsyncStream<Int> {
    return AsyncStream { c in
        for i in 1...n {
            c.yield(i)
        }
        c.finish()
    }
}

func isPrime(_ n: Int) async -> Bool {
    await Task.yield()
    return n > 1 && !(2..<n).contains { n % $0 == 0 }
}

func total<S: AsyncSequence>(_ s: S) async throws -> Int where S.Element == Int {
    var sum = 0
    for try await x in s {
        sum += x
    }
    return sum
}

// Making others.
for await x in Counter(limit: 3).map({ "#\($0)" }) {
    print(x)
}
let sum = await numbers(5).map { $0 * 2 }.filter { $0 > 4 }.reduce(0, +)
print(sum)
for await p in Counter(limit: 20).filter({ await isPrime($0) }) {
    print(p, terminator: " ")
}
print()
for await x in numbers(6).compactMap({ $0 % 2 == 0 ? "even \($0)" : nil }) {
    print(x)
}
for await x in Counter(limit: 3).flatMap({ numbers($0) }) {
    print(x, terminator: " ")
}
print()

// Parts.
for await x in numbers(9).dropFirst(2).prefix(3) {
    print(x, terminator: " ")
}
for await x in numbers(9).drop(while: { $0 < 7 }) {
    print(x, terminator: " ")
}
for await x in Counter(limit: 9).prefix(while: { $0 < 4 }) {
    print(x, terminator: " ")
}
print()

// Those that wait.
print(await numbers(5).first { $0 > 2 } ?? 0, await numbers(5).first(where: { $0 > 9 }) ?? 0)
print(await numbers(5).contains(3), await numbers(5).contains { $0 > 5 })
print(await numbers(5).allSatisfy { $0 < 6 })
print(await Counter(limit: 4).max() ?? 0, await Counter(limit: 4).min() ?? 0)
print(await Counter(limit: 4).max(by: { $0 % 3 < $1 % 3 }) ?? 0)
let squares = await Counter(limit: 3).reduce(into: [:]) { $0[$1] = $1 * $1 }
print(squares.count, squares[3]!)

// Those that throw.
do {
    for try await x in Failing().map({ $0 + "!" }) {
        print(x)
    }
} catch {
    print("failed:", error)
}
do {
    let all = try await numbers(5).map { n -> Int in
        if n > 3 {
            throw TooBig(value: n)
        }
        return n
    }.reduce(0, +)
    print(all)
} catch let e as TooBig {
    print("too big:", e.value)
}
do {
    print(try await Failing().contains("item 0"))
    print(try await total(numbers(4)), try await total(Counter(limit: 5).map { $0 * 10 }))
}

// The results of a group.
let grouped = await withTaskGroup(of: Int.self) { group in
    for i in 1...4 {
        group.addTask { i * i }
    }
    return await group.reduce(0, +)
}
print(grouped)
let names = await withTaskGroup(of: (Int, String).self, returning: [Int: String].self) { group in
    for i in 1...3 {
        group.addTask { (i, "n\(i)") }
    }
    return await group.reduce(into: [:]) { $0[$1.0] = $1.1 }
}
print(names.count, names[2]!)

// Those of an extension.
extension AsyncSequence {
    func collect() async rethrows -> [Element] {
        return try await reduce(into: []) { $0.append($1) }
    }
    func count(where matches: (Element) -> Bool) async rethrows -> Int {
        var n = 0
        for try await x in self where matches(x) {
            n += 1
        }
        return n
    }
}
print(await Counter(limit: 3).collect(), await numbers(4).map { "\($0)" }.collect())
print(await numbers(9).count { $0 % 2 == 1 })
do {
    print(try await Failing().collect())
} catch {
    print("failed:", error)
}

func evens(_ s: some AsyncSequence<Int, Never>) async -> [Int] {
    var all: [Int] = []
    for await x in s where x % 2 == 0 {
        all.append(x)
    }
    return all
}
print(await evens(numbers(6)), await evens(Counter(limit: 3)))
