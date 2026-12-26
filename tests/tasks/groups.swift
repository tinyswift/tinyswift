// Child tasks of a group run as tasks: they take turns at each `await`,
// and the group hands back their results in the order they finish. On the
// main actor they share one thread.
struct Failure: Error {
    let code: Int
}

@MainActor
func work(_ n: Int) async -> Int {
    for _ in 0..<n {
        await Task.yield()
    }
    print("done \(n)")
    return n * 10
}

func check(_ n: Int) async throws -> Int {
    await Task.yield()
    if n < 0 {
        throw Failure(code: n)
    }
    return n
}

func run() async {
    let total = await withTaskGroup(of: Int.self) { group in
        group.addTask { await work(3) }
        group.addTask { await work(1) }
        group.addTask { await work(2) }
        var sum = 0
        for await v in group {
            print("got \(v)")
            sum += v
        }
        return sum
    }
    print("total \(total)")
    // The group's scope ends once its children have finished.
    await withTaskGroup(of: Void.self) { group in
        group.addTask { print("child \(await work(2))") }
        group.addTask { print("child \(await work(0))") }
    }
    print("void group done")
    do {
        let found = try await withThrowingTaskGroup(of: Int.self) { group in
            group.addTask { try await check(4) }
            group.addTask { try await check(-1) }
            var sum = 0
            for try await v in group {
                sum += v
            }
            return sum
        }
        print("found \(found)")
    } catch let e as Failure {
        print("failed with \(e.code)")
    } catch {
        print("other error")
    }
}

let t = Task { await run() }
await t.value

// Results that nobody takes end with the group.
final class Part: Sendable {
    let n: Int
    init(_ n: Int) {
        self.n = n
    }
    deinit {
        print("part", n, "gone")
    }
}
for i in 0..<3 {
    await withTaskGroup(of: Part.self) { group in
        group.addTask { Part(i) }
    }
    print("group over", i)
}
