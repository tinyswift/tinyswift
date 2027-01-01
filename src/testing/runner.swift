var __tsIssues = 0
var __tsTestIssues = 0
var __tsKnown = 0
var __tsKnownDepth = 0
var __tsFailed = 0
var __tsRan = 0
var __tsCases = 0
var __tsCurrent = ""
var __tsSuites: [(name: String, failed: Int)] = []
struct __TsSkip: Error {
    let why: String
}
struct __TsFailure: Error, CustomStringConvertible {
    let description: String
}
struct __TsComment: ExpressibleByStringLiteral, ExpressibleByStringInterpolation, CustomStringConvertible, Equatable {
    let rawValue: String
    init(rawValue: String) {
        self.rawValue = rawValue
    }
    init(_ rawValue: String) {
        self.rawValue = rawValue
    }
    init(stringLiteral: String) {
        rawValue = stringLiteral
    }
    var description: String {
        return rawValue
    }
}
struct __TsTag: Hashable {
    let name: String
}
struct __TsTimeLimit {
    static func minutes(_ n: Int) -> __TsTimeLimit {
        return __TsTimeLimit()
    }
    static func seconds(_ n: Int) -> __TsTimeLimit {
        return __TsTimeLimit()
    }
}
struct __TsTrait {
    var skips = false
    var why = ""
    static let serialized = __TsTrait()
    static func tags(_ tags: __TsTag...) -> __TsTrait {
        return __TsTrait()
    }
    static func timeLimit(_ limit: __TsTimeLimit) -> __TsTrait {
        return __TsTrait()
    }
    static func bug(_ url: String, _ title: __TsComment? = nil) -> __TsTrait {
        return __TsTrait()
    }
    static func bug(_ url: String = "", id: String, _ title: __TsComment? = nil) -> __TsTrait {
        return __TsTrait()
    }
    static func bug(_ url: String = "", id: Int, _ title: __TsComment? = nil) -> __TsTrait {
        return __TsTrait()
    }
    static func disabled(_ comment: __TsComment? = nil) -> __TsTrait {
        return __TsTrait(skips: true, why: comment?.rawValue ?? "")
    }
    static func disabled(if condition: Bool, _ comment: __TsComment? = nil) -> __TsTrait {
        return __TsTrait(skips: condition, why: comment?.rawValue ?? "")
    }
    static func disabled(_ comment: __TsComment? = nil, _ condition: () throws -> Bool) -> __TsTrait {
        return __TsTrait(skips: (try? condition()) ?? false, why: comment?.rawValue ?? "")
    }
    static func enabled(if condition: Bool, _ comment: __TsComment? = nil) -> __TsTrait {
        return __TsTrait(skips: !condition, why: comment?.rawValue ?? "")
    }
    static func enabled(_ comment: __TsComment? = nil, _ condition: () throws -> Bool) -> __TsTrait {
        return __TsTrait(skips: !((try? condition()) ?? true), why: comment?.rawValue ?? "")
    }
}
enum __TsTest {
    struct Info {
        let name: String
        let displayName: String?
    }
    static var current: Info? {
        if __tsCurrent.isEmpty {
            return nil
        }
        let quoted = __tsCurrent.hasPrefix("\"")
        return Info(name: __tsCurrent, displayName: quoted ? String(__tsCurrent.dropFirst().dropLast()) : nil)
    }
}
func __tsShow<T>(_ x: T) -> String {
    return String(reflecting: x)
}
func __tsIssue(_ what: String, _ loc: String, _ comment: __TsComment? = nil) {
    let at = loc.isEmpty ? "" : " at \(loc)"
    if __tsKnownDepth > 0 {
        __tsKnown += 1
        print("✘ Test \(__tsCurrent) recorded a known issue\(at): \(what)")
    } else {
        __tsIssues += 1
        __tsTestIssues += 1
        print("✘ Test \(__tsCurrent) recorded an issue\(at): \(what)")
    }
    if let comment {
        print("↳ \(comment)")
    }
}
enum __TsIssue {
    static func record(
        _ comment: __TsComment? = nil, file: StaticString = #filePath, line: Int = #line, column: Int = #column
    ) {
        __tsIssue("Issue recorded", "\(file):\(line):\(column)", comment)
    }
    static func record(
        _ error: any Error, _ comment: __TsComment? = nil, file: StaticString = #filePath, line: Int = #line,
        column: Int = #column
    ) {
        __tsIssue("Caught error: \(error)", "\(file):\(line):\(column)", comment)
    }
}
func __tsExpect(
    _ ok: Bool, _ text: String, _ loc: String, _ values: () -> String = { "" },
    _ comment: @autoclosure () -> __TsComment? = nil
) {
    if !ok {
        let shown = values()
        __tsIssue("Expectation failed: \(shown.isEmpty ? text : shown)", loc, comment())
    }
}
func __tsRequire(
    _ ok: Bool, _ text: String, _ loc: String, _ values: () -> String = { "" },
    _ comment: @autoclosure () -> __TsComment? = nil
) throws {
    if !ok {
        __tsExpect(ok, text, loc, values, comment())
        throw __TsFailure(description: "Expectation failed: \(text)")
    }
}
func __tsRequire<T>(
    _ value: T?, _ text: String, _ loc: String, _ values: () -> String = { "" },
    _ comment: @autoclosure () -> __TsComment? = nil
) throws -> T {
    if let value {
        return value
    }
    __tsIssue("Expectation failed: (\(text) → nil)", loc, comment())
    throw __TsFailure(description: "Expectation failed: (\(text) → nil)")
}
func __tsNeeded<E>(_ error: E?) throws -> E {
    guard let error else {
        throw __TsFailure(description: "Expectation failed: the expected error was not thrown")
    }
    return error
}
func __tsThrownNone<R>(_ want: String, _ result: R, _ loc: String, _ comment: __TsComment?) {
    let shown = R.self == Void.self ? "" : " and \"\(result)\" was returned"
    __tsIssue("Expectation failed: \(want) but none was thrown\(shown)", loc, comment)
}
@discardableResult
func __tsThrowsType<E: Error, R>(_ want: E.Type, _ loc: String, _ comment: __TsComment?, _ body: () throws -> R) -> E? {
    do {
        __tsThrownNone("an error was expected", try body(), loc, comment)
    } catch {
        return __tsCheckError(want, error, loc, comment)
    }
    return nil
}
func __tsCheckError<E: Error>(_ want: E.Type, _ error: any Error, _ loc: String, _ comment: __TsComment?) -> E? {
    if let error = error as? E {
        return error
    }
    __tsIssue(
        "Expectation failed: expected error of type \(E.self), but \"\(error)\" of type \(type(of: error)) was thrown instead",
        loc, comment)
    return nil
}
@discardableResult
func __tsThrowsValue<E: Error & Equatable, R>(
    _ want: E, _ loc: String, _ comment: __TsComment?, _ body: () throws -> R
) -> E? {
    do {
        __tsThrownNone("an error was expected", try body(), loc, comment)
    } catch {
        return __tsCompareError(want, error, loc, comment)
    }
    return nil
}
func __tsCompareError<E: Error & Equatable>(
    _ want: E, _ error: any Error, _ loc: String, _ comment: __TsComment?
) -> E? {
    if let error = error as? E, error == want {
        return error
    }
    __tsIssue(
        "Expectation failed: expected error \"\(want)\" of type \(E.self), but \"\(error)\" of type \(type(of: error)) was thrown instead",
        loc, comment)
    return nil
}
@discardableResult
func __tsThrowsAny<R>(_ loc: String, _ comment: __TsComment?, _ body: () throws -> R) -> (any Error)? {
    do {
        __tsThrownNone("an error was expected", try body(), loc, comment)
    } catch {
        return error
    }
    return nil
}
func __tsThrowsNothing<R>(_ loc: String, _ comment: __TsComment?, _ body: () throws -> R) {
    do {
        _ = try body()
    } catch {
        __tsUnexpected(error, loc, comment)
    }
}
func __tsUnexpected(_ error: any Error, _ loc: String, _ comment: __TsComment?) {
    __tsIssue(
        "Expectation failed: an error was not expected but \"\(error)\" of type \(type(of: error)) was thrown",
        loc, comment)
}
@discardableResult
func __tsThrowsWhere<R>(
    _ loc: String, _ comment: __TsComment?, _ body: () throws -> R, _ matches: (any Error) throws -> Bool
) -> (any Error)? {
    do {
        __tsThrownNone("an error was expected", try body(), loc, comment)
    } catch {
        return __tsMatchError(error, loc, comment, matches)
    }
    return nil
}
func __tsMatchError(
    _ error: any Error, _ loc: String, _ comment: __TsComment?, _ matches: (any Error) throws -> Bool
) -> (any Error)? {
    if (try? matches(error)) ?? false {
        return error
    }
    __tsIssue("Expectation failed: unexpected error \"\(error)\" of type \(type(of: error)) was thrown", loc, comment)
    return nil
}
func __tsKnownIssue(
    _ comment: __TsComment? = nil, isIntermittent: Bool = false, file: StaticString = #filePath, line: Int = #line,
    column: Int = #column, _ body: () throws -> Void
) {
    let before = __tsKnown
    __tsKnownDepth += 1
    do {
        try body()
    } catch {
        __tsCaught(error)
    }
    __tsKnownDepth -= 1
    if __tsKnown == before && !isIntermittent {
        __tsIssue("Known issue was not recorded", "\(file):\(line):\(column)", comment)
    }
}
func __tsIssueCount(_ n: Int) -> String {
    return n == 1 ? "1 issue" : "\(n) issues"
}
func __tsCaught(_ error: any Error) {
    if error is __TsFailure {
        return
    }
    __tsIssue("Caught error: \(error)", "")
}
func __tsStart(_ name: String, _ suites: [String], _ traits: [__TsTrait]) -> Bool {
    __tsCurrent = name
    __tsTestIssues = 0
    __tsKnown = 0
    __tsCases = 0
    for suite in suites where !__tsSuites.contains(where: { $0.name == suite }) {
        __tsSuites.append((suite, 0))
        print("◇ Suite \(suite) started.")
    }
    __tsRan += 1
    for trait in traits where trait.skips {
        __tsSkipped(trait.why)
        return false
    }
    return true
}
func __tsSkipped(_ why: String) {
    print("➜ Test \(__tsCurrent) skipped\(why.isEmpty ? "." : ": \"\(why)\"")")
}
func __tsFinish(_ suites: [String]) {
    let cases = __tsCases == 0 ? "" : __tsCases == 1 ? " with 1 test case" : " with \(__tsCases) test cases"
    let known = __tsKnown == 0 ? "" : __tsKnown == 1 ? " with 1 known issue" : " with \(__tsKnown) known issues"
    if __tsTestIssues == 0 {
        print("✔ Test \(__tsCurrent)\(cases) passed\(known).")
    } else {
        __tsFailed += 1
        for i in 0..<__tsSuites.count where suites.contains(__tsSuites[i].name) {
            __tsSuites[i].failed += __tsTestIssues
        }
        print("✘ Test \(__tsCurrent)\(cases) failed with \(__tsIssueCount(__tsTestIssues)).")
    }
}
func __tsTest(_ name: String, _ suites: [String], _ traits: [__TsTrait], _ body: () throws -> Void) {
    if !__tsStart(name, suites, traits) {
        return
    }
    do {
        try body()
    } catch let skip as __TsSkip {
        __tsSkipped(skip.why)
        return
    } catch {
        __tsCaught(error)
    }
    __tsFinish(suites)
}
func __tsCase(_ values: [String], _ body: () throws -> Void) {
    __tsCases += 1
    let before = __tsTestIssues
    do {
        try body()
    } catch {
        __tsCaught(error)
    }
    __tsCaseEnd(values, before)
}
func __tsCaseEnd(_ values: [String], _ before: Int) {
    if __tsTestIssues > before {
        print("↳ with \(values.joined(separator: ", "))")
    }
}
func __tsEnd() {
    for suite in __tsSuites {
        if suite.failed == 0 {
            print("✔ Suite \(suite.name) passed.")
        } else {
            print("✘ Suite \(suite.name) failed with \(__tsIssueCount(suite.failed)).")
        }
    }
    let tests = __tsRan == 1 ? "1 test" : "\(__tsRan) tests"
    let n = __tsSuites.count
    let with = n == 0 ? tests : "\(tests) in \(n) suite\(n == 1 ? "" : "s")"
    if __tsFailed == 0 {
        print("✔ Test run with \(with) passed.")
    } else {
        print("✘ Test run with \(with) failed with \(__tsIssueCount(__tsIssues)).")
    }
}
print("◇ Test run started.")
