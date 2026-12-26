// `Task.detached`: a task that belongs to no actor, on another thread if it
// shares nothing with the rest of the program.
struct Oops: Error {}

func collatz(_ start: Int) -> Int {
    var n = start
    var steps = 0
    while n != 1 {
        n = n % 2 == 0 ? n / 2 : 3 * n + 1
        steps += 1
    }
    return steps
}

func longest(below limit: Int) async -> Int {
    var parts: [Task<Int, Never>] = []
    for part in 0..<8 {
        parts.append(
            Task.detached {
                var best = 0
                var n = part + 1
                while n < limit {
                    best = max(best, collatz(n))
                    n += 8
                }
                return best
        })
    }
    var best = 0
    for p in parts {
        best = max(best, await p.value)
    }
    return best
}

actor Ledger {
    var entries: [String] = []
    func write(_ s: String) {
        entries.append(s)
    }
    func fill() async -> Int {
        let ledger = self
        let first = Task.detached(priority: .background) {
            await ledger.write("detached")
        }
        await first.value
        return entries.count
    }
}

print(await longest(below: 20_000))
let ledger = Ledger()
print(await ledger.fill(), await ledger.entries)

let failing = Task.detached { () throws -> Int in
    throw Oops()
}
do {
    print(try await failing.value)
} catch {
    print("failed")
}

// A task that uses a global variable stays on the main thread.
var hits = 0
let main = Task.detached {
    hits += 1
}
await main.value
print(hits)
