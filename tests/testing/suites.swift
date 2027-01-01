// Types of tests, traits, and arguments.
import Testing

extension Tag {
    @Tag static var fast: Self
    @Tag static var slow: Self
}

@Suite("Numbers", .tags(.fast)) struct Numbers {
    let base: Int
    var changed = 0

    init() {
        base = 2
    }

    @Test func adds() {
        #expect(base + 2 == 4)
    }

    @Test("changes itself", .tags(.slow), .bug("https://example.com/1")) mutating func changes() {
        changed += base
        #expect(changed == 2)
    }

    @Test(arguments: [1, 2, 3]) func squares(n: Int) {
        #expect(n * n >= n)
    }

    @Test(arguments: [3, 4, 5]) func small(_ n: Int) {
        #expect(n < 4)
    }

    @Test(arguments: zip(["a", "bb"], [1, 2])) func lengths(text: String, count: Int) {
        #expect(text.count == count)
    }

    @Test(arguments: [("a", 1), ("bb", 3)]) func pairs(text: String, count: Int) {
        #expect(text.count == count, "\(text) has \(text.count)")
    }

    @Test(arguments: ["x", "y"], 1...2) func product(text: String, n: Int) {
        #expect(!text.isEmpty && n < 3)
    }

    @Test(.disabled("not now")) func off() {
        Issue.record("never")
    }

    @Test(.enabled(if: 1 > 2)) func alsoOff() {
        #expect(Bool(false))
    }

    @Suite struct Inner {
        @Test static func deep() {
            #expect([1, 2].contains(2))
        }
    }
}

final class Counted {
    nonisolated(unsafe) static var alive = 0

    init() {
        Counted.alive += 1
    }

    deinit {
        Counted.alive -= 1
    }

    @Test func one() {
        #expect(Counted.alive == 1)
    }
}

private struct Hidden {
    let n: Int? = nil
}

extension Hidden {
    @Test func inside() throws {
        #expect(n == 1)
        _ = try #require(n)
    }
}

@Test(.timeLimit(.minutes(1))) func alone() {
    #expect(Bool(true))
}
