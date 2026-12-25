// A consumer waits for each element its producer yields, so the two take
// turns.
func run() async {
    let (stream, continuation) = AsyncStream.makeStream(of: Int.self)
    Task {
        for i in 1...3 {
            print("send \(i)")
            continuation.yield(i)
            await Task.yield()
        }
        continuation.finish()
    }
    for await v in stream {
        print("recv \(v)")
    }
    print("end")
}
let t = Task { await run() }
await t.value
