// How many elements a stream keeps for its consumer.
func show(_ s: AsyncStream<Int>) async {
    var all: [Int] = []
    for await x in s {
        all.append(x)
    }
    print(all)
}

func text(_ r: AsyncStream<Int>.Continuation.YieldResult) -> String {
    switch r {
    case .enqueued(let left):
        return left == Int.max ? "enqueued" : "enqueued, room for \(left)"
    case .dropped(let x):
        return "dropped \(x)"
    case .terminated:
        return "terminated"
        @unknown default:
        return "?"
    }
}

let (newest, c1) = AsyncStream.makeStream(of: Int.self, bufferingPolicy: .bufferingNewest(2))
for i in 1...4 {
    print(text(c1.yield(i)))
}
c1.finish()
print(text(c1.yield(5)))
await show(newest)

let oldest = AsyncStream<Int>(bufferingPolicy: .bufferingOldest(2)) { c in
    for i in 1...4 {
        print(text(c.yield(i)))
    }
    c.finish()
}
await show(oldest)

let all = AsyncStream(Int.self, bufferingPolicy: .unbounded) { c in
    for i in 1...4 {
        c.yield(i)
    }
    c.yield(with: .success(9))
    c.finish()
}
await show(all)

// Values made when they are asked for.
final class Counter: @unchecked Sendable {
    var n = 0
    func next() -> Int {
        n += 1
        return n
    }
}
let up = Counter()
let made = AsyncStream<Int>(unfolding: {
    let n = up.next()
    return n > 3 ? nil : n
})
await show(made)

struct Stop: Error {}
let tries = Counter()
let failing = AsyncThrowingStream<Int, Error>(unfolding: {
    let n = tries.next()
    if n == 3 {
        throw Stop()
    }
    return n
})
do {
    for try await x in failing {
        print("got", x)
    }
} catch {
    print("stopped:", error)
}

let throwing = AsyncThrowingStream<Int, Error>(bufferingPolicy: .bufferingNewest(1)) { c in
    c.yield(1)
    c.yield(2)
    c.finish(throwing: Stop())
}
do {
    for try await x in throwing {
        print("got", x)
    }
} catch {
    print("stopped:", error)
}
