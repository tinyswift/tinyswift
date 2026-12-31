// Cancelling from other threads, many times.
func spin(_ n: Int) -> Int { var x = n; for i in 0..<500 { x = x &* 31 &+ i }; return x & 1 }
func worker(_ i: Int) async -> Int {
    async let a = child(i)
    async let b = child(i + 1)
    return await a + b
}
func child(_ i: Int) async -> Int {
    do {
        try await Task.sleep(for: .microseconds(i % 7 * 50))
        try await Task.sleep(for: .seconds(i % 3 == 0 ? 0 : 60))
        return spin(i) * 0
    } catch { return 1 }
}
var total = 0
for round in 0..<40 {
    let tasks = (0..<8).map { i in Task.detached { await worker(i + round) } }
    let killer = Task.detached { () -> Int in
        let n = spin(round)
        for t in tasks { t.cancel() }
        return n * 0
    }
    total += await killer.value
    for t in tasks { let v = await t.value; if v < 0 || v > 2 { print("bad", v) } }
}
print("rounds done", total)
let count = await withTaskGroup(of: Int.self) { g in
    for i in 0..<100 { g.addTask { while !Task.isCancelled { _ = spin(i); await Task.yield() }; return 1 } }
    g.addTask { try? await Task.sleep(for: .milliseconds(5)); return 100 }
    var n = 0
    for await x in g { n += x; if x == 100 { g.cancelAll() } }
    return n
}
print(count)
