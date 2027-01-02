class XCTestCase {
    var continueAfterFailure = true
    var __teardowns: [() throws -> Void] = []
    required init() {}
    class func setUp() {}
    class func tearDown() {}
    func setUp() {}
    func setUpWithError() throws {}
    func tearDown() {}
    func tearDownWithError() throws {}
    var name: String {
        return __tsCurrent
    }
    func addTeardownBlock(_ block: @escaping () throws -> Void) {
        __teardowns.append(block)
    }
    func measure(_ block: () -> Void) {
        block()
    }
    func __runTeardowns() throws {
        while let block = __teardowns.popLast() {
            try block()
        }
    }
//async     func __setUpAsync() async throws {}
//async     func __tearDownAsync() async throws {}
}
var __tsClassEnd: (name: String, run: () -> Void)?
func __tsEnterClass(_ name: String, _ start: () -> Void, _ end: @escaping () -> Void) {
    if let last = __tsClassEnd {
        if last.name == name {
            return
        }
        last.run()
    }
    start()
    __tsClassEnd = (name, end)
}
func __tsLeaveClasses() {
    __tsClassEnd?.run()
    __tsClassEnd = nil
}
func __tsXCTest<T: XCTestCase>(_ suite: String, _ name: String, _ test: T, _ body: (T) throws -> Void) {
    __tsEnterClass(suite, { T.setUp() }, { T.tearDown() })
    __tsTest(name, [suite], []) {
        var skip: __TsSkip?
        do {
            try test.setUpWithError()
            test.setUp()
            try body(test)
        } catch let why as __TsSkip {
            skip = why
        } catch {
            __tsCaught(error)
        }
        try test.__runTeardowns()
        test.tearDown()
        try test.tearDownWithError()
        if let skip {
            throw skip
        }
    }
}
//async func __tsXCTestAsync<T: XCTestCase>(
//async     _ suite: String, _ name: String, _ test: T, _ body: (T) async throws -> Void
//async ) async {
//async     __tsEnterClass(suite, { T.setUp() }, { T.tearDown() })
//async     await __tsTestAsync(name, [suite], []) {
//async         var skip: __TsSkip?
//async         do {
//async             try await test.__setUpAsync()
//async             try test.setUpWithError()
//async             test.setUp()
//async             try await body(test)
//async         } catch let why as __TsSkip {
//async             skip = why
//async         } catch {
//async             __tsCaught(error)
//async         }
//async         try test.__runTeardowns()
//async         test.tearDown()
//async         try test.tearDownWithError()
//async         try await test.__tearDownAsync()
//async         if let skip {
//async             throw skip
//async         }
//async     }
//async }
func __tsFailed(_ what: String, _ message: String, _ file: StaticString, _ line: UInt) {
    __tsIssue(message.isEmpty ? what : "\(what) - \(message)", "\(file):\(line)")
}
func __tsThrew(_ name: String, _ error: any Error, _ message: String, _ file: StaticString, _ line: UInt) {
    __tsFailed("\(name) threw error \"\(error)\"", message, file, line)
}
func XCTSkip(_ message: @autoclosure () -> String? = nil, file: StaticString = #filePath, line: UInt = #line) -> __TsSkip {
    return __TsSkip(why: message() ?? "")
}
func XCTSkipIf(
    _ condition: @autoclosure () throws -> Bool, _ message: @autoclosure () -> String? = nil,
    file: StaticString = #filePath, line: UInt = #line
) throws {
    if try condition() {
        throw __TsSkip(why: message() ?? "")
    }
}
func XCTSkipUnless(
    _ condition: @autoclosure () throws -> Bool, _ message: @autoclosure () -> String? = nil,
    file: StaticString = #filePath, line: UInt = #line
) throws {
    if try !condition() {
        throw __TsSkip(why: message() ?? "")
    }
}
func XCTFail(_ message: String = "", file: StaticString = #filePath, line: UInt = #line) {
    __tsFailed("failed", message, file, line)
}
func XCTAssert(
    _ condition: @autoclosure () throws -> Bool, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    XCTAssertTrue(try condition(), message(), file: file, line: line)
}
func XCTAssertTrue(
    _ condition: @autoclosure () throws -> Bool, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if try !condition() {
            __tsFailed("XCTAssertTrue failed", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertTrue", error, message(), file, line)
    }
}
func XCTAssertFalse(
    _ condition: @autoclosure () throws -> Bool, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if try condition() {
            __tsFailed("XCTAssertFalse failed", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertFalse", error, message(), file, line)
    }
}
func XCTAssertNil(
    _ value: @autoclosure () throws -> Any?, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if let value = try value() {
            __tsFailed("XCTAssertNil failed: \"\(value)\"", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertNil", error, message(), file, line)
    }
}
func XCTAssertNotNil(
    _ value: @autoclosure () throws -> Any?, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if try value() == nil {
            __tsFailed("XCTAssertNotNil failed", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertNotNil", error, message(), file, line)
    }
}
func XCTUnwrap<T>(
    _ value: @autoclosure () throws -> T?, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) throws -> T {
    guard let value = try value() else {
        __tsFailed("XCTUnwrap failed: expected non-nil value of type \"\(T.self)\"", message(), file, line)
        throw __TsFailure(description: "XCTUnwrap failed")
    }
    return value
}
func __tsCompare<T>(
    _ name: String, _ a: () throws -> T, _ b: () throws -> T, _ message: () -> String, _ file: StaticString,
    _ line: UInt, _ not: String, _ holds: (T, T) -> Bool
) {
    do {
        let (x, y) = (try a(), try b())
        if !holds(x, y) {
            __tsFailed("\(name) failed: (\"\(x)\") is \(not) (\"\(y)\")", message(), file, line)
        }
    } catch {
        __tsThrew(name, error, message(), file, line)
    }
}
func XCTAssertEqual<T: Equatable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertEqual", a, b, message, file, line, "not equal to") { $0 == $1 }
}
func XCTAssertNotEqual<T: Equatable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertNotEqual", a, b, message, file, line, "equal to") { $0 != $1 }
}
func __tsNear<T: Comparable & SignedNumeric>(_ x: T, _ y: T, _ accuracy: T) -> Bool {
    return x == y || (x > y ? x - y : y - x) <= accuracy
}
func XCTAssertEqual<T: Comparable & SignedNumeric>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, accuracy: T,
    _ message: @autoclosure () -> String = "", file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertEqual", a, b, { "+/- (\"\(accuracy)\") \(message())" }, file, line, "not equal to") {
        __tsNear($0, $1, accuracy)
    }
}
func XCTAssertNotEqual<T: Comparable & SignedNumeric>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, accuracy: T,
    _ message: @autoclosure () -> String = "", file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertNotEqual", a, b, { "+/- (\"\(accuracy)\") \(message())" }, file, line, "equal to") {
        !__tsNear($0, $1, accuracy)
    }
}
func XCTAssertIdentical(
    _ a: @autoclosure () throws -> AnyObject?, _ b: @autoclosure () throws -> AnyObject?,
    _ message: @autoclosure () -> String = "", file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if try a() !== b() {
            __tsFailed("XCTAssertIdentical failed", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertIdentical", error, message(), file, line)
    }
}
func XCTAssertNotIdentical(
    _ a: @autoclosure () throws -> AnyObject?, _ b: @autoclosure () throws -> AnyObject?,
    _ message: @autoclosure () -> String = "", file: StaticString = #filePath, line: UInt = #line
) {
    do {
        if try a() === b() {
            __tsFailed("XCTAssertNotIdentical failed", message(), file, line)
        }
    } catch {
        __tsThrew("XCTAssertNotIdentical", error, message(), file, line)
    }
}
func XCTAssertGreaterThan<T: Comparable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertGreaterThan", a, b, message, file, line, "not greater than") { $0 > $1 }
}
func XCTAssertGreaterThanOrEqual<T: Comparable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertGreaterThanOrEqual", a, b, message, file, line, "less than") { $0 >= $1 }
}
func XCTAssertLessThan<T: Comparable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertLessThan", a, b, message, file, line, "not less than") { $0 < $1 }
}
func XCTAssertLessThanOrEqual<T: Comparable>(
    _ a: @autoclosure () throws -> T, _ b: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "",
    file: StaticString = #filePath, line: UInt = #line
) {
    __tsCompare("XCTAssertLessThanOrEqual", a, b, message, file, line, "greater than") { $0 <= $1 }
}
func XCTAssertThrowsError<T>(
    _ value: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "", file: StaticString = #filePath,
    line: UInt = #line, _ handler: (any Error) -> Void = { _ in }
) {
    do {
        _ = try value()
    } catch {
        handler(error)
        return
    }
    __tsFailed("XCTAssertThrowsError failed: did not throw an error", message(), file, line)
}
func XCTAssertNoThrow<T>(
    _ value: @autoclosure () throws -> T, _ message: @autoclosure () -> String = "", file: StaticString = #filePath,
    line: UInt = #line
) {
    do {
        _ = try value()
    } catch {
        __tsFailed("XCTAssertNoThrow failed: threw error \"\(error)\"", message(), file, line)
    }
}
