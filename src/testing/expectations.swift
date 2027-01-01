final class XCTestExpectation: @unchecked Sendable {
    let expectationDescription: String
    var expectedFulfillmentCount = 1
    var isInverted = false
    var assertForOverFulfill = true
    var __count = 0
    init(description: String = "") {
        expectationDescription = description
    }
    func fulfill() {
        __count += 1
    }
    var __isMet: Bool {
        return __count >= expectedFulfillmentCount
    }
}
func __tsCheckExpectations(_ all: [XCTestExpectation], _ file: StaticString, _ line: UInt) {
    let missing = all.filter { !$0.isInverted && !$0.__isMet }.map { "\"\($0.expectationDescription)\"" }
    if !missing.isEmpty {
        __tsIssue(
            "Asynchronous wait failed: Exceeded timeout with unfulfilled expectations: \(missing.joined(separator: ", ")).",
            "\(file):\(line)")
    }
    for e in all where e.isInverted && e.__isMet {
        __tsIssue("Asynchronous wait failed: Fulfilled inverted expectation \"\(e.expectationDescription)\".", "\(file):\(line)")
    }
}
func __tsWaits(_ all: [XCTestExpectation], _ end: Date) -> Bool {
    return all.contains { $0.isInverted || !$0.__isMet } && Date() < end
}
extension XCTestCase {
    func expectation(description: String) -> XCTestExpectation {
        return XCTestExpectation(description: description)
    }
    func wait(
        for all: [XCTestExpectation], timeout: TimeInterval = 60, enforceOrder: Bool = false,
        file: StaticString = #filePath, line: UInt = #line
    ) {
        let end = Date() + timeout
        while __tsWaits(all, end) {
            RunLoop.current.run(until: Date() + 0.001)
        }
        __tsCheckExpectations(all, file, line)
    }
//async     func fulfillment(
//async         of all: [XCTestExpectation], timeout: TimeInterval = 60, enforceOrder: Bool = false,
//async         file: StaticString = #filePath, line: UInt = #line
//async     ) async {
//async         let end = Date() + timeout
//async         while __tsWaits(all, end) {
//async             try? await Task.sleep(nanoseconds: 1_000_000)
//async         }
//async         __tsCheckExpectations(all, file, line)
//async     }
}
