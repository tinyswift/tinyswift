func __tsTestAsync(
    _ name: String, _ suites: [String], _ traits: [__TsTrait], _ body: () async throws -> Void
) async {
    if !__tsStart(name, suites, traits) {
        return
    }
    do {
        try await body()
    } catch let skip as __TsSkip {
        __tsSkipped(skip.why)
        return
    } catch {
        __tsCaught(error)
    }
    __tsFinish(suites)
}
func __tsCaseAsync(_ values: [String], _ body: () async throws -> Void) async {
    __tsCases += 1
    let before = __tsTestIssues
    do {
        try await body()
    } catch {
        __tsCaught(error)
    }
    __tsCaseEnd(values, before)
}
@discardableResult
func __tsThrowsTypeAsync<E: Error, R>(
    _ want: E.Type, _ loc: String, _ comment: __TsComment?, _ body: () async throws -> R
) async -> E? {
    do {
        __tsThrownNone("an error was expected", try await body(), loc, comment)
    } catch {
        return __tsCheckError(want, error, loc, comment)
    }
    return nil
}
@discardableResult
func __tsThrowsValueAsync<E: Error & Equatable, R>(
    _ want: E, _ loc: String, _ comment: __TsComment?, _ body: () async throws -> R
) async -> E? {
    do {
        __tsThrownNone("an error was expected", try await body(), loc, comment)
    } catch {
        return __tsCompareError(want, error, loc, comment)
    }
    return nil
}
@discardableResult
func __tsThrowsAnyAsync<R>(
    _ loc: String, _ comment: __TsComment?, _ body: () async throws -> R
) async -> (any Error)? {
    do {
        __tsThrownNone("an error was expected", try await body(), loc, comment)
    } catch {
        return error
    }
    return nil
}
func __tsThrowsNothingAsync<R>(_ loc: String, _ comment: __TsComment?, _ body: () async throws -> R) async {
    do {
        _ = try await body()
    } catch {
        __tsUnexpected(error, loc, comment)
    }
}
@discardableResult
func __tsThrowsWhereAsync<R>(
    _ loc: String, _ comment: __TsComment?, _ body: () async throws -> R, _ matches: (any Error) throws -> Bool
) async -> (any Error)? {
    do {
        __tsThrownNone("an error was expected", try await body(), loc, comment)
    } catch {
        return __tsMatchError(error, loc, comment, matches)
    }
    return nil
}
func __tsKnownIssueAsync(
    _ comment: __TsComment? = nil, isIntermittent: Bool = false, file: StaticString = #filePath, line: Int = #line,
    column: Int = #column, _ body: () async throws -> Void
) async {
    let before = __tsKnown
    __tsKnownDepth += 1
    do {
        try await body()
    } catch {
        __tsCaught(error)
    }
    __tsKnownDepth -= 1
    if __tsKnown == before && !isIntermittent {
        __tsIssue("Known issue was not recorded", "\(file):\(line):\(column)", comment)
    }
}
final class __TsConfirmation: @unchecked Sendable {
    var count = 0
    func confirm(count: Int = 1) {
        self.count += count
    }
    func callAsFunction(count: Int = 1) {
        confirm(count: count)
    }
}
func __tsConfirmation<R>(
    _ comment: __TsComment? = nil, expectedCount: Int = 1, file: StaticString = #filePath, line: Int = #line,
    column: Int = #column, _ body: (__TsConfirmation) async throws -> R
) async rethrows -> R {
    let confirmation = __TsConfirmation()
    defer {
        __tsConfirmed(confirmation.count, expectedCount...expectedCount, "\(file):\(line):\(column)", comment)
    }
    return try await body(confirmation)
}
func __tsConfirmation<R>(
    _ comment: __TsComment? = nil, expectedCount: ClosedRange<Int>, file: StaticString = #filePath, line: Int = #line,
    column: Int = #column, _ body: (__TsConfirmation) async throws -> R
) async rethrows -> R {
    let confirmation = __TsConfirmation()
    defer {
        __tsConfirmed(confirmation.count, expectedCount, "\(file):\(line):\(column)", comment)
    }
    return try await body(confirmation)
}
func __tsConfirmed(_ count: Int, _ want: ClosedRange<Int>, _ loc: String, _ comment: __TsComment?) {
    if want.contains(count) {
        return
    }
    let times = count == 1 ? "1 time" : "\(count) times"
    let wanted = want.lowerBound != want.upperBound
        ? "\(want.lowerBound) to \(want.upperBound) times" : want.lowerBound == 1 ? "1 time" : "\(want.lowerBound) times"
    __tsIssue("Confirmation was confirmed \(times), but expected to be confirmed \(wanted)", loc, comment)
}
