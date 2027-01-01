// Tests that wait.
import Testing

enum Oops: Error {
    case late
}

func later(_ n: Int) async throws -> Int {
    try await Task.sleep(for: .milliseconds(1))
    if n < 0 {
        throw Oops.late
    }
    return n + 1
}

actor Counter {
    var n = 0

    func add() -> Int {
        n += 1
        return n
    }
}

@Test func sums() async throws {
    let counter = Counter()
    #expect(await counter.add() == 1)
    #expect(try await later(1) == 2)
    let n = try #require(try await later(4))
    #expect(n == 5)
}

@Test func plain() {
    #expect(1 == 1)
}

@Test(arguments: [1, -1]) func each(n: Int) async throws {
    #expect(try await later(n) == n + 1)
}

@Test func errors() async {
    await #expect(throws: Oops.late) { try await later(-1) }
    await #expect(throws: Oops.self) { try await later(1) }
}

@Test func confirms() async {
    await confirmation { done in
        done()
    }
    await confirmation("twice", expectedCount: 2) { done in
        done()
    }
}

@MainActor struct OnMain {
    let n: Int

    init() async throws {
        n = try await later(1)
    }

    @Test func ready() {
        #expect(n == 2)
    }
}
