// AsyncStream and AsyncThrowingStream: producers yield into a stream
// that `for await` drains.

let numbers = AsyncStream<Int> { continuation in
    for i in 1...3 {
        continuation.yield(i * 10)
    }
    continuation.finish()
}
var total = 0
for await n in numbers {
    total += n
}
print(total)
let (stream, continuation) = AsyncStream.makeStream(of: String.self)
Task {
    continuation.yield("a")
    continuation.yield("b")
    continuation.finish()
}
for await s in stream {
    print(s)
}

enum SensorError: Error {
    case offline
}

func readings(count: Int) -> AsyncStream<Double> {
    return AsyncStream(Double.self) { continuation in
        continuation.onTermination = { termination in
            print("stream ended: \(termination == .finished)")
        }
        for i in 0..<count {
            continuation.yield(Double(i) * 1.5)
        }
        continuation.finish()
    }
}

func flaky() -> AsyncThrowingStream<Int, Error> {
    return AsyncThrowingStream { continuation in
        continuation.yield(1)
        continuation.yield(2)
        continuation.finish(throwing: SensorError.offline)
    }
}

func run() async {
    var sum = 0.0
    for await r in readings(count: 4) {
        sum += r
    }
    print(sum)
    do {
        for try await v in flaky() {
            print("got", v)
        }
    } catch {
        print("failed:", error)
    }
}

await run()
let letters = AsyncThrowingStream(Character.self) { c in
    for ch in "hey" {
        c.yield(ch)
    }
    c.finish()
}
do {
    for try await ch in letters {
        print(ch, terminator: "")
    }
    print()
} catch {
    print(error)
}
