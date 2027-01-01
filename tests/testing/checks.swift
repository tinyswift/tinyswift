// `#expect` and `#require` with conditions and errors.
import Testing

enum Oops: Error, Equatable {
    case small
    case big(Int)
}

func halve(_ n: Int) throws -> Int {
    if n % 2 != 0 {
        throw n > 10 ? Oops.big(n) : Oops.small
    }
    return n / 2
}

@Test func passes() throws {
    let names = ["a", "b"]
    #expect(names.count == 2)
    #expect(names.contains("a") && !names.isEmpty)
    #expect(try halve(4) == 2, "half of four")
    let first = try #require(names.first)
    #expect(first == "a")
    try #require(names.count > 1)
}

@Test func fails() {
    let (a, b) = (3, [1, 2])
    #expect(a == 4)
    #expect(b.count > a, "too few: \(b)")
    #expect(b == [1, 3])
    #expect(a > 4 || b.isEmpty)
    #expect(Bool(false), "never")
    Issue.record("something else")
}

@Test func stops() throws {
    let none: Int? = nil
    let n = try #require(none, "needs a number")
    print("not reached", n)
}

@Test("throws what it should") func errors() throws {
    #expect(throws: Oops.small) { try halve(3) }
    #expect(throws: Oops.self) { try halve(13) }
    #expect(throws: (any Error).self) { try halve(1) }
    #expect(throws: Never.self) { try halve(2) }
    let error = #expect(throws: Oops.self) { try halve(15) }
    #expect(error == .big(15))
    let other = try #require(throws: Oops.self) { try halve(1) }
    #expect(other == .small)
    #expect {
        try halve(99)
    } throws: { error in
        error as? Oops == .big(99)
    }
}

@Test("throws \"other\" things") func wrongErrors() {
    #expect(throws: Oops.small) { try halve(13) }
    #expect(throws: Oops.self) { try halve(2) }
    #expect(throws: Never.self) { try halve(1) }
}

@Test func leaves() throws {
    _ = try halve(7)
}

@Test func known() {
    withKnownIssue {
        #expect(1 + 1 == 3)
    }
    withKnownIssue("sometimes", isIntermittent: true) {
        #expect(1 + 1 == 2)
    }
}

@Test func `a name with spaces`() {
    #expect(true)
}
