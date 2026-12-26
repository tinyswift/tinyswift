// Actors used from tasks on several threads: one task at a time runs on an
// actor, and lets others in while it waits.
actor Counter {
    var count = 0
    var history: [String] = []
    let name: String

    init(name: String) {
        self.name = name
    }

    func add(_ n: Int) -> Int {
        let before = count
        history.append("\(name) \(n)")
        count = before + n
        return count
    }

    // Holds the actor only while it isn't asleep.
    func addSlowly(_ n: Int) async {
        let before = count
        try? await Task.sleep(nanoseconds: 1000)
        if count != before {
            changedWhileAsleep += 1
        }
        count += n
    }

    var changedWhileAsleep = 0

    var entries: Int {
        return history.count
    }

    // The task stays on the actor.
    func addLater(_ n: Int) -> Task<Int, Never> {
        return Task {
            await Task.yield()
            count += n
            return count
        }
    }
}

actor Bank {
    let vault = Counter(name: "vault")
    var balance = 1000

    func move(_ n: Int) async -> Bool {
        if balance < n {
            return false
        }
        balance -= n
        _ = await vault.add(n)
        return balance >= 0
    }
}

// Opens once; until then tasks wait for it.
actor Gate {
    var open = false
    var waiting: [CheckedContinuation<Void, Never>] = []
    var passed = 0

    func pass() async {
        if !open {
            await withCheckedContinuation { (c: CheckedContinuation<Void, Never>) in
                waiting.append(c)
            }
        }
        passed += 1
    }

    func unlock() {
        open = true
        for c in waiting {
            c.resume()
        }
        waiting = []
    }
}

struct Table {
    // Made once, by whichever task needs it first.
    static let squares: [Int] = {
        print("making the table")
        var squares: [Int] = []
        for i in 0..<100 {
            squares.append(i * i)
        }
        return squares
    }()
    static let last = squares[99]
}

func run() async {
    let counter = Counter(name: "hits")
    await withTaskGroup(of: Void.self) { group in
        for task in 0..<16 {
            group.addTask {
                for i in 0..<200 {
                    _ = await counter.add(i % 2)
                }
                await counter.addSlowly(task)
            }
        }
    }
    print(counter.name, await counter.count, await counter.history.count, await counter.entries)

    let bank = Bank()
    let moved = await withTaskGroup(of: Int.self) { group in
        for _ in 0..<8 {
            group.addTask {
                var moved = 0
                while await bank.move(3) {
                    moved += 1
                }
                return moved
            }
        }
        var sum = 0
        for await n in group {
            sum += n
        }
        return sum
    }
    print("moved", moved, "left", await bank.balance, "vault", await bank.vault.count)

    let gate = Gate()
    await withTaskGroup(of: Void.self) { group in
        for _ in 0..<500 {
            group.addTask { await gate.pass() }
        }
        group.addTask {
            await Task.yield()
            await gate.unlock()
        }
    }
    print("passed", await gate.passed)

    let sum = await withTaskGroup(of: Int.self) { group in
        for i in 0..<100 {
            group.addTask { Table.squares[i] + Table.last }
        }
        var sum = 0
        for await n in group {
            sum += n
        }
        return sum
    }
    print("squares", sum)

    let later = Counter(name: "later")
    await withTaskGroup(of: Void.self) { group in
        for _ in 0..<50 {
            group.addTask {
                let task = await later.addLater(2)
                _ = await task.value
            }
        }
    }
    print("later", await later.count)
}

await run()
