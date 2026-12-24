// Global actors, `nonisolated` members, `sending` parameters, sleeping
// tasks and tasks without a result. Everything runs on one thread, so
// `@MainActor` code needs no hops; `nonisolated` actor members are used
// without `await`.

@MainActor
final class Model {
    var count = 0
    func bump() {
        count += 1
    }
}

actor Counter {
    var hits = 0
    nonisolated let name: String
    init(name: String) {
        self.name = name
    }
    func hit() {
        hits += 1
    }
    nonisolated func label() -> String {
        return "counter \(name)"
    }
}

@discardableResult
func total(_ xs: sending [Int]) async -> Int {
    try? await Task.sleep(for: .milliseconds(2))
    var sum = 0
    for x in xs {
        sum += x
    }
    return sum
}

enum Failure: Error {
    case stopped
}

func step(_ n: Int) async throws {
    try await Task.sleep(nanoseconds: 1_000)
    if n > 2 {
        throw Failure.stopped
    }
}

@MainActor
func run() async {
    let model = Model()
    model.bump()
    model.bump()
    print("count", model.count)

    let counter = Counter(name: "a")
    await counter.hit()
    await counter.hit()
    print(counter.label(), await counter.hits)

    let clock = ContinuousClock()
    let start = clock.now
    let sum = await total([1, 2, 3])
    print("sum", sum, clock.now - start >= .milliseconds(2))
    await total([4])

    try? await step(5)
    do {
        try await step(1)
        try await step(3)
    } catch {
        print("caught", error)
    }

    let task = Task {
        print("in a task")
    }
    await task.value
    let bump = Task { @MainActor in
        model.bump()
    }
    await bump.value
    print("count", model.count, Task.isCancelled)
}

await run()
