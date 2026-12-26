// Child tasks that share nothing with the rest of the program run on
// several threads. Results are added up, so their order doesn't matter.
struct Bounds: Sendable {
    let from: Int
    let to: Int
}

final class Tree {
    let left: Tree?
    let right: Tree?

    init(depth: Int) {
        left = depth > 0 ? Tree(depth: depth - 1) : nil
        right = depth > 0 ? Tree(depth: depth - 1) : nil
    }

    var count: Int {
        return 1 + (left?.count ?? 0) + (right?.count ?? 0)
    }
}

final class Config: Sendable {
    let name: String
    let factors: [Int]

    init(name: String, factors: [Int]) {
        self.name = name
        self.factors = factors
    }
}

struct Unlucky: Error {
    let number: Int
}

func primes(in bounds: Bounds) -> Int {
    var found = 0
    for n in bounds.from..<bounds.to {
        var prime = n > 1
        var d = 2
        while d * d <= n {
            if n % d == 0 {
                prime = false
                break
            }
            d += 1
        }
        if prime {
            found += 1
        }
    }
    return found
}

// Tasks that start tasks and wait for them.
func fibonacci(_ n: Int) async -> Int {
    if n < 12 {
        return n < 2 ? n : await fibonacci(n - 1) + fibonacci(n - 2)
    }
    return await withTaskGroup(of: Int.self) { group in
        group.addTask { await fibonacci(n - 1) }
        group.addTask { await fibonacci(n - 2) }
        var sum = 0
        for await part in group {
            sum += part
        }
        return sum
    }
}

func lucky(_ n: Int) async throws -> Int {
    await Task.yield()
    if n == 13 {
        throw Unlucky(number: n)
    }
    return n
}

let words = ["red", "green", "blue"]

func run() async {
    let count = await withTaskGroup(of: Int.self) { group in
        for i in 0..<50 {
            let bounds = Bounds(from: i * 1000, to: (i + 1) * 1000)
            group.addTask { primes(in: bounds) }
        }
        var sum = 0
        for await n in group {
            sum += n
        }
        return sum
    }
    print("primes", count)
    print("fibonacci", await fibonacci(22))

    // Memory from one thread is freed on another.
    let config = Config(name: "shared", factors: [1, 2, 3])
    let table = await withTaskGroup(of: [String].self) { group in
        for i in 0..<20 {
            group.addTask {
                var out: [String] = []
                for k in 0..<300 {
                    out.append("\(words[k % 3]) \(config.name) \(i % 4) \(config.factors[k % 3])")
                }
                return out
            }
        }
        var table: [String: Int] = [:]
        for await lines in group {
            for line in lines {
                table[line, default: 0] += 1
            }
        }
        return table
    }
    print(table.count, table["green shared 2 2", default: 0])

    let nodes = await withTaskGroup(of: Int.self) { group in
        for depth in 0..<12 {
            group.addTask { Tree(depth: depth).count }
        }
        var sum = 0
        for await n in group {
            sum += n
        }
        return sum
    }
    print("nodes", nodes)

    // Sleeping, yielding and failing on other threads.
    for limit in [10, 20] {
        do {
            let sum = try await withThrowingTaskGroup(of: Int.self) { group in
                for n in 0..<limit {
                    group.addTask {
                        try await Task.sleep(nanoseconds: UInt64(n % 3) * 1_000_000)
                        return try await lucky(n)
                    }
                }
                var sum = 0
                for try await n in group {
                    sum += n
                }
                return sum
            }
            print("sum", sum)
        } catch let e as Unlucky {
            print("unlucky", e.number)
        } catch {
            print("other error")
        }
    }

    // Lines are printed whole.
    await withTaskGroup(of: Void.self) { group in
        for _ in 0..<100 {
            group.addTask { print("a", "whole", "line") }
        }
    }
}

await run()
