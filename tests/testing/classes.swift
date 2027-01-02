// Classes of XCTest.
import Foundation
import XCTest

enum Oops: Error, Equatable {
    case small
}

func halve(_ n: Int) throws -> Int {
    if n % 2 != 0 {
        throw Oops.small
    }
    return n / 2
}

class Prepared: XCTestCase {
    var steps: [String] = []

    override func setUpWithError() throws {
        steps.append("with error")
    }

    override func setUp() {
        super.setUp()
        steps.append("set up")
    }
}

final class NumberTests: Prepared {
    func testSteps() {
        XCTAssertEqual(steps, ["with error", "set up"])
    }

    func testEqual() {
        XCTAssertEqual(1 + 1, 2)
        XCTAssertNotEqual(1, 2, "different")
        XCTAssertEqual(0.1 + 0.2, 0.3, accuracy: 0.001)
        XCTAssertTrue(steps.count == 2)
        XCTAssertFalse(steps.isEmpty)
        XCTAssertNil(Int("x"))
        XCTAssertNotNil(Int("1"))
        XCTAssertLessThan(1, 2)
        XCTAssertGreaterThanOrEqual(2, 2)
    }

    func testErrors() throws {
        XCTAssertThrowsError(try halve(1)) { XCTAssertEqual($0 as? Oops, .small) }
        XCTAssertNoThrow(try halve(2))
        XCTAssertEqual(try XCTUnwrap([4, 5].first), 4)
    }

    func testFails() {
        XCTAssertEqual(1 + 1, 3, "sums")
        XCTAssertTrue(steps.isEmpty)
        XCTFail("on purpose")
    }

    func testStops() throws {
        let n = try XCTUnwrap(Int("x"), "no number")
        print("not reached", n)
    }

    func testThrows() throws {
        _ = try halve(3)
    }

    func testSkips() throws {
        try XCTSkipIf(steps.count == 2, "not here")
        XCTFail("not reached")
    }

    func helper() {}
}

final class WaitingTests: XCTestCase {
    func testLater() async throws {
        try await Task.sleep(nanoseconds: 1_000_000)
        XCTAssertEqual(try halve(4), 2)
    }

    func testExpectation() {
        let done = expectation(description: "done")
        done.expectedFulfillmentCount = 2
        DispatchQueue.main.async { done.fulfill() }
        DispatchQueue.global().async { done.fulfill() }
        wait(for: [done], timeout: 60)
    }

    func testTooLate() {
        let never = expectation(description: "never")
        wait(for: [never], timeout: 0.01)
    }
}
