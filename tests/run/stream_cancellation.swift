let (numbers, feed) = AsyncStream<Int>.makeStream()
feed.onTermination = { how in
    switch how {
    case .finished: print("finished")
    case .cancelled: print("cancelled")
        @unknown default: print("other")
    }
}
let reader = Task { () -> Int in
    var sum = 0
    for await n in numbers { sum += n }
    print("reader ends", Task.isCancelled)
    return sum
}
feed.yield(1)
feed.yield(2)
await Task.yield()
await Task.yield()
reader.cancel()
print(await reader.value)
struct Bad: Error {}
let failing = AsyncThrowingStream<Int, any Error> { c in
    c.onTermination = { how in
        if case .finished(let e) = how { print("ended", e != nil) }
    }
    c.yield(1)
    c.finish(throwing: Bad())
}
do { for try await n in failing { print(n) } } catch { print(error) }
let (more, moreFeed) = AsyncThrowingStream.makeStream(of: Int.self, throwing: (any Error).self)
moreFeed.yield(8); moreFeed.finish()
for try await n in more { print(n) }
let waiting = AsyncThrowingStream<Int, any Error> { c in
    c.onTermination = { how in if case .cancelled = how { print("gone") } }
}
let w = Task { () -> Bool in
    for try await _ in waiting { return false }
    return true
}
await Task.yield()
w.cancel()
print(try await w.value)
// A handler that resumes what the task waits for.
final class Gate: @unchecked Sendable {
    var c: CheckedContinuation<Int, Never>?
    func open(_ n: Int) { let k = c; c = nil; k?.resume(returning: n) }
}
let gate = Gate()
let v = Task { () -> Int in
    await withTaskCancellationHandler {
        await withCheckedContinuation { (k: CheckedContinuation<Int, Never>) in gate.c = k }
    } onCancel: { gate.open(-1) }
}
while gate.c == nil { await Task.yield() }
v.cancel()
print(await v.value)
