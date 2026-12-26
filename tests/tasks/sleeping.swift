// Sleeping and waiting tasks are parked, not polled: they finish in the
// order their times come, and a thousand of them waiting cost nothing.
actor Gate {
    var open = false
    var waiting: [CheckedContinuation<Void, Never>] = []

    func wait() async {
        if open {
            return
        }
        await withCheckedContinuation { (c: CheckedContinuation<Void, Never>) in
            waiting.append(c)
        }
    }

    func release() -> Int {
        open = true
        let n = waiting.count
        for c in waiting {
            c.resume()
        }
        waiting = []
        return n
    }
}

// On the main actor: across threads, a late wake-up of one thread could
// change the order.
@MainActor
func nap(_ ms: UInt64) async -> UInt64 {
    try? await Task.sleep(nanoseconds: ms * 1_000_000)
    return ms
}

let times: [UInt64] = [60, 20, 80, 40]
let order = Task { () -> [UInt64] in
    await withTaskGroup(of: UInt64.self) { group in
        for ms in times {
            group.addTask { await nap(ms) }
        }
        var done: [UInt64] = []
        for await ms in group {
            done.append(ms)
        }
        return done
    }
}
print(await order.value)

let gate = Gate()
let crowd = Task { () -> Int in
    await withTaskGroup(of: Int.self) { group in
        for i in 0..<1000 {
            group.addTask {
                await gate.wait()
                return i
            }
        }
        group.addTask {
            // Until everyone waits.
            while await gate.waiting.count < 1000 {
                _ = await nap(1)
            }
            print("released", await gate.release())
            return 0
        }
        var sum = 0
        for await v in group {
            sum += v
        }
        return sum
    }
}
print("sum", await crowd.value)
print("slept", await nap(5), "at the top level")
