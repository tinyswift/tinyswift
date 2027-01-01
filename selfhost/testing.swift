// Swift Testing and XCTest for `tinyswift test`. What marks tests in the
// source becomes plain code on tokens, before parsing:
//
//     @Test(arguments: [1, 2]) func small(n: Int) { #expect(n < 3) }
//
// gets a function that runs the test with what src/testing/runner.swift has,
// and the main file of a test run calls these functions. As src/testing.rs.

// The function `name()` that runs a test.
struct TestDecl {
    let name: String
    // It is `async`.
    let waits: Bool
}

// The tests of a module, and which parts of the runner they need.
struct ModuleTests {
    var all: [TestDecl] = []
    var waits = false
    var xctest = false
    var expectations = false
}

// The names of Swift Testing that stand for others here, unless the program
// has its own.
let testNames = [
    ("Tag", "__TsTag"), ("Comment", "__TsComment"), ("Issue", "__TsIssue"), ("Test", "__TsTest"),
    ("Confirmation", "__TsConfirmation"), ("confirmation", "__tsConfirmation"), ("withKnownIssue", "__tsKnownIssue"),
]

// The name that the program has for the function `name`.
func writtenName(_ name: String) -> String {
    if name == "__tsKnownIssueAsync" {
        return "withKnownIssue"
    }
    return testNames.first(where: { $0.1 == name })?.0 ?? name
}

// What may stand between an attribute and the declaration's keyword.
let testModifiers = ["public", "package", "internal", "fileprivate", "private", "open", "final", "static", "nonisolated"]

// `@Test(...)` or `@Suite(...)` as written.
struct TestAttribute {
    // Where what follows it starts.
    var end = 0
    var display: String? = nil
    var traits: [[Token]] = []
    var collections: [[Token]] = []

    init(_ tokens: [Token], _ k: Int) {
        end = k + 1
        if !isPunctIn(tokens, k + 1, "(") || tokens[k + 1].spaceBefore {
            return
        }
        let last = closingBracket(tokens, k + 1)
        end = last + 1
        for (i, arg) in splitTokens(Array(tokens[k + 2..<max(last, k + 2)])).enumerated() where !arg.isEmpty {
            if i == 0 && arg.count == 1, case .str(let parts) = arg[0].tok {
                var shown = ""
                for p in parts {
                    if case .lit(let s) = p {
                        shown += s
                    }
                }
                display = shown
            } else if wordText(arg, 0) == "arguments" && arg.count > 2 && isPunctIn(arg, 1, ":") {
                collections.append(Array(arg[2...]))
            } else if collections.isEmpty {
                traits.append(arg)
            } else {
                collections.append(arg)
            }
        }
    }
}

// The declaration of a type, or an extension of one.
struct TestScope {
    // Where its keyword is, and its braces.
    let at: Int
    let open: Int
    let close: Int
    // Where its last brace is in the source.
    let end: Int
    // Its name as written (`A.B` in an extension).
    let name: [Token]
    // What it inherits from first.
    let parent: String
    // An actor, or marked `@MainActor`.
    let isolated: Bool
}

// Tokens to put in the place of others.
struct TestEdit {
    let from: Int
    let to: Int
    let new: [Token]
}

// Where the attributes and modifiers of the declaration at `k` start.
func firstMark(_ tokens: [Token], _ k: Int) -> Int {
    var i = k
    while i > 0 {
        let before = wordText(tokens, i - 1)
        if before.hasPrefix("@") || testModifiers.contains(before) || isPunctToken(tokens[i - 1], "mutating") {
            i -= 1
        } else if isPunctToken(tokens[i - 1], ")") {
            var depth = 0
            var j = i - 1
            while true {
                if isPunctToken(tokens[j], ")") {
                    depth += 1
                } else if isPunctToken(tokens[j], "(") {
                    depth -= 1
                }
                if depth == 0 || j == 0 {
                    break
                }
                j -= 1
            }
            if j == 0 || !wordText(tokens, j - 1).hasPrefix("@") || tokens[j].spaceBefore {
                break
            }
            i = j - 1
        } else {
            break
        }
    }
    return i
}

func hasMark(_ tokens: [Token], _ k: Int, _ mark: String) -> Bool {
    return (firstMark(tokens, k)..<k).contains { wordText(tokens, $0) == mark || isPunctToken(tokens[$0], mark) }
}

// The types and extensions in `tokens`, the outer ones first.
func testScopes(_ tokens: [Token]) -> [TestScope] {
    var out: [TestScope] = []
    for k in 0..<tokens.count {
        let w = wordText(tokens, k)
        let keyword = isPunctToken(tokens[k], "struct") || isPunctToken(tokens[k], "enum") || ["class", "actor", "extension"].contains(w)
        if !keyword || wordText(tokens, k + 1).isEmpty || isPunctIn(tokens, k - 1, ".") {
            continue
        }
        var i = k + 2
        while w == "extension" && isPunctIn(tokens, i, ".") {
            i += 2
        }
        let name = Array(tokens[k + 1..<min(i, tokens.count)])
        if isPunctIn(tokens, i, "<") {
            i = closingAngle(tokens, i) + 1
        }
        let parent = isPunctIn(tokens, i, ":") ? wordText(tokens, i + 1) : ""
        while i < tokens.count && !isPunctToken(tokens[i], "{") {
            i += 1
        }
        if i >= tokens.count {
            continue
        }
        // (An actor's members wait for it.)
        out.append(
            TestScope(
                at: k, open: i, close: closingBracket(tokens, i), end: tokens[closingBracket(tokens, i)].at, name: name, parent: parent,
                isolated: w == "actor" || hasMark(tokens, k, "@MainActor")))
    }
    return out
}

// `A.B` for the type `B` in `A`.
func scopePath(_ scopes: [TestScope], _ s: TestScope) -> String {
    var names: [String] = []
    for o in scopes where o.open <= s.open && s.close <= o.close {
        for t in o.name where !identText(t).isEmpty {
            names.append(identText(t))
        }
    }
    return names.joined(separator: ".")
}

// Whether the function whose parameters open at `open` says `async`.
func testWaits(_ tokens: [Token], _ open: Int) -> Bool {
    var i = closingBracket(tokens, open) + 1
    while i < tokens.count && !isPunctToken(tokens[i], "{") && !isPunctToken(tokens[i], "->") {
        if wordText(tokens, i) == "async" {
            return true
        }
        i += 1
    }
    return false
}

// Whether `list` only reads variables and properties, so that it can be
// worked out again for a message.
func isPlainValue(_ list: [Token]) -> Bool {
    guard let head = list.first else {
        return false
    }
    let n = identText(head)
    if isPunctToken(head, "self") {
        if list.count == 1 {
            return false
        }
    } else {
        guard let c = n.first, c.isLowercase, n != "await", n != "try" else {
            return false
        }
    }
    var i = 1
    while i < list.count {
        if i + 1 >= list.count || !isPunctToken(list[i], ".") {
            return false
        }
        if case .int = list[i + 1].tok {
        } else if identText(list[i + 1]).isEmpty {
            return false
        }
        i += 2
    }
    return true
}

// Makes plain code of the tests in the files `all`, which start at `starts`
// in `chars`, and says which there are.
func expandTests(_ all: inout [[Token]], _ names: [String], _ chars: [Character], _ starts: [Int]) throws -> ModuleTests {
    var tests = ModuleTests()
    let marks = ["@Test", "@Suite", "#expect", "#require", "@Tag", "XCTestCase"]
    if !all.contains(where: { $0.contains { marks.contains(identText($0)) } }) {
        return tests
    }
    nameTests(&all)
    var passes: [TestPass] = []
    for f in 0..<all.count {
        let pass = TestPass(source: f < names.count ? SourceText(names[f], chars, starts[f]) : nil)
        for k in (0..<all[f].count).reversed() {
            let w = identText(all[f][k])
            if w == "#expect" || w == "#require" {
                try pass.checkMacro(&all[f], k)
            } else if w == "@Tag" {
                giveTag(&all[f], k)
            }
        }
        passes.append(pass)
    }
    let cases = testClasses(all)
    let allWait = awaitsSetUp(all, cases)
    for f in 0..<all.count {
        var pass = passes[f]
        pass.cases = cases
        pass.allWait = allWait
        try pass.declarations(&all[f])
        tests.all += pass.tests
    }
    for file in all {
        for (k, t) in file.enumerated() {
            let n = identText(t)
            tests.waits = tests.waits || (n.hasPrefix("__ts") && (n.hasSuffix("Async") || n == "__tsConfirmation"))
            tests.expectations = tests.expectations || ["XCTestExpectation", "expectation", "fulfillment"].contains(n)
            tests.xctest = tests.xctest || (n == "XCTest" && wordText(file, k - 1) == "import")
        }
    }
    tests.waits = tests.waits || tests.all.contains { $0.waits }
    tests.expectations = tests.expectations && tests.xctest
    return tests
}

// Gives what Swift Testing declares its name here, and `await
// withKnownIssue` that of the one that waits.
func nameTests(_ all: inout [[Token]]) {
    var used: [(String, String)] = []
    for (name, new) in testNames {
        let own = all.contains { tokens in
            (1..<max(1, tokens.count)).contains { k in
                identText(tokens[k]) == name
                    && (["struct", "enum", "func"].contains { isPunctToken(tokens[k - 1], $0) }
                        || ["class", "actor", "protocol", "typealias"].contains(identText(tokens[k - 1])))
            }
        }
        if !own {
            used.append((name, new))
        }
    }
    for f in 0..<all.count {
        for k in 0..<all[f].count {
            guard let (_, new) = used.first(where: { $0.0 == identText(all[f][k]) }), !isPunctIn(all[f], k - 1, "."),
                !isPunctIn(all[f], k + 1, ":")
            else {
                continue
            }
            let waits = wordText(all[f], k - 1) == "await" && new == "__tsKnownIssue"
            all[f][k] = renamed(all[f][k], .ident(new + (waits ? "Async" : "")))
        }
    }
}

// `@Tag static var fast: Self` gets its value.
func giveTag(_ tokens: inout [Token], _ k: Int) {
    let newline = tokens[k].newlineBefore
    tokens.remove(at: k)
    tokens[k].newlineBefore = tokens[k].newlineBefore || newline
    var colon = k
    while colon < tokens.count && !isPunctToken(tokens[colon], ":") {
        colon += 1
    }
    if colon >= tokens.count {
        return
    }
    let name = tokens[colon - 1]
    var end = colon + 2
    while end < tokens.count - 1 && !tokens[end].newlineBefore && !isPunctToken(tokens[end], "}") {
        end += 1
    }
    let value = quotedTokens("{ __TsTag(name:", name.at, name.end) + [textToken(identText(name), name.at, name.end)]
    tokens.insert(contentsOf: value + quotedTokens(") }", name.at, name.end), at: min(end, tokens.count - 1))
}

// A string literal from `at` to `end`.
func textToken(_ s: String, _ at: Int, _ end: Int) -> Token {
    return Token(tok: .str(s.isEmpty ? [] : [.lit(s)]), newlineBefore: false, spaceBefore: true, at: at, end: end)
}

// `+` between two operands.
func plusToken(_ mark: Token) -> [Token] {
    let plus = quotedTokens("+", mark.at, mark.end)[0]
    return [Token(tok: plus.tok, newlineBefore: false, spaceBefore: true, at: mark.at, end: mark.end)]
}

// The classes of XCTest in `all`, by the names after which they are found.
func testClasses(_ all: [[Token]]) -> [String] {
    var cases = ["XCTestCase"]
    let files = all.map { testScopes($0) }
    var found = true
    while found {
        found = false
        for scopes in files {
            for s in scopes where cases.contains(s.parent) && !cases.contains(scopePath(scopes, s)) {
                cases.append(scopePath(scopes, s))
                found = true
            }
        }
    }
    return cases
}

// Whether `n` at `i` is `setUp` or `tearDown` of the kind that waits, which
// is another method than the plain one.
func isWaitingSetUp(_ tokens: [Token], _ i: Int) -> Bool {
    let n = wordText(tokens, i)
    if n != "setUp" && n != "tearDown" {
        return false
    }
    return (isPunctIn(tokens, i - 1, "func") && testWaits(tokens, i + 1))
        || (wordText(tokens, i - 2) == "super" && wordText(tokens, i - 3) == "await")
}

func awaitsSetUp(_ all: [[Token]], _ cases: [String]) -> Bool {
    for tokens in all {
        let scopes = testScopes(tokens)
        for s in scopes where cases.contains(scopePath(scopes, s)) {
            for i in s.open..<s.close where isWaitingSetUp(tokens, i) {
                return true
            }
        }
    }
    return false
}

// The name of the function that runs the test `name` at `location`.
func testSymbol(_ location: String, _ name: String) -> String {
    var out = "__tsTest_"
    for c in location.isEmpty ? name : location {
        let plain = c.isASCII && (c.isLetter || c.isNumber)
        out.append(plain ? c : "_")
    }
    return out
}

struct TestPass {
    let source: SourceText?
    // The classes of XCTest, and whether what is set up for any test waits.
    var cases: [String] = []
    var allWait = false
    var tests: [TestDecl] = []

    init(source: SourceText?) {
        self.source = source
    }

    func location(_ at: Int) -> String {
        guard let s = source else {
            return ""
        }
        let (line, column) = lineColumn(s.chars, s.start, at)
        return "\(s.name):\(line):\(column)"
    }

    // `list` as written.
    func written(_ list: [Token]) -> String {
        guard let s = source, let first = list.first else {
            return ""
        }
        var end = first.end
        for t in list {
            end = max(end, t.end)
        }
        return String(s.chars[first.at..<end])
    }

    // `#expect(...)` and `#require(...)` at `k` as calls of the runner.
    func checkMacro(_ tokens: inout [Token], _ k: Int) throws {
        let mark = tokens[k]
        func q(_ text: String) -> [Token] {
            return quotedTokens(text, mark.at, mark.end)
        }
        func labelled(_ a: [Token], _ label: String) -> Bool {
            return wordText(a, 0) == label && isPunctIn(a, 1, ":")
        }
        let needs = identText(mark) == "#require"
        var i = k + 1
        var args: [[Token]] = []
        let parens = isPunctIn(tokens, i, "(")
        if parens {
            let end = closingBracket(tokens, i)
            if !isPunctToken(tokens[end], ")") {
                // (The parser says what is wrong.)
                return
            }
            args = splitTokens(Array(tokens[i + 1..<end])).filter { !labelled($0, "sourceLocation") }
            i = end + 1
        }
        let throwing = !args.isEmpty && labelled(args[0], "throws")
        var body: [Token] = []
        var matches: [Token] = []
        if let p = args.firstIndex(where: { labelled($0, "performing") }) {
            body = Array(args[p][2...])
            args.remove(at: p)
        } else if (throwing || !parens) && isPunctIn(tokens, i, "{") {
            let end = closingBracket(tokens, i)
            body = Array(tokens[i...end])
            i = end + 1
            if wordText(tokens, i) == "throws" && isPunctIn(tokens, i + 1, ":") && isPunctIn(tokens, i + 2, "{") {
                let last = closingBracket(tokens, i + 2)
                matches = Array(tokens[i + 2...last])
                i = last + 1
            }
        }
        if args.isEmpty && body.isEmpty {
            throw ParseError(message: "expected a condition in '\(identText(mark))'", at: mark.at, end: mark.end)
        }
        let comment = args.dropFirst().first(where: { !isPunctIn($0, 1, ":") })
        let place = textToken(location(mark.at), mark.at, mark.end)
        var out: [Token] = []
        if body.isEmpty {
            let cond = args[0]
            out = q(needs ? "__tsRequire(" : "__tsExpect(") + cond + q(",") + [textToken(written(cond), mark.at, mark.end)]
            out += q(",") + [place] + q(",") + values(cond, mark)
            if let comment {
                out += q(",") + comment
            }
            out += q(")")
        } else {
            let waits = body.contains { identText($0) == "await" }
            var kind = "Where"
            var want: [Token] = []
            if throwing {
                want = Array(args[0][2...])
                let n = want.count - 2
                if n > 0 && isPunctToken(want[n], ".") && isPunctToken(want[n + 1], "self") {
                    let (first, last) = (wordText(want, 0), wordText(want, n - 1))
                    if first == "Never" && n == 1 {
                        kind = "Nothing"
                    } else if (first == "Error" && n == 1) || (n == 4 && wordText(want, 1) == "any") || (first == "any" && n == 2 && last == "Error") {
                        kind = "Any"
                    } else {
                        kind = "Type"
                    }
                } else {
                    kind = "Value"
                }
                if kind == "Any" || kind == "Nothing" {
                    want = []
                }
            }
            if needs {
                out += q("__tsNeeded(")
            }
            out += q("__tsThrows\(kind)\(waits ? "Async" : "")(")
            if !want.isEmpty {
                out += want + q(",")
            }
            out += [place] + q(",") + (comment ?? q("nil")) + q(",") + body
            if !matches.isEmpty {
                out += q(",") + matches
            }
            out += q(needs ? "))" : ")")
        }
        let first = out[0]
        out[0] = Token(tok: first.tok, newlineBefore: mark.newlineBefore, spaceBefore: mark.spaceBefore, at: first.at, end: first.end)
        tokens.replaceSubrange(k..<i, with: out)
    }

    // A closure that gives the text of the comparison `cond` with the values
    // of its variables; an empty text if there is nothing to add.
    func values(_ cond: [Token], _ mark: Token) -> [Token] {
        let none = quotedTokens("{ \"\" }", mark.at, mark.end)
        var depth = 0
        var places: [Int] = []
        for (k, t) in cond.enumerated() {
            depth += bracketStep(t)
            if depth != 0 {
                continue
            }
            guard case .punct(let p) = t.tok else {
                continue
            }
            if ["&&", "||", "?", "??"].contains(p) {
                return none
            }
            if ["==", "!=", "<", "<=", ">", ">="].contains(p) {
                places.append(k)
            }
        }
        if places.count != 1 {
            return none
        }
        let left = Array(cond[..<places[0]])
        let right = Array(cond[(places[0] + 1)...])
        if !isPlainValue(left) && !isPlainValue(right) {
            return none
        }
        func q(_ text: String) -> [Token] {
            return quotedTokens(text, mark.at, mark.end)
        }
        let op = textToken(" \(written([cond[places[0]]])) ", mark.at, mark.end)
        return q("{") + side(left, mark) + plusToken(mark) + [op] + plusToken(mark) + side(right, mark) + q("}")
    }

    // The text of one side of a comparison.
    func side(_ list: [Token], _ mark: Token) -> [Token] {
        let shown = written(list)
        if !isPlainValue(list) {
            return [textToken(shown, mark.at, mark.end)]
        }
        return [textToken("(\(shown) → ", mark.at, mark.end)] + plusToken(mark) + quotedTokens("__tsShow(", mark.at, mark.end) + list
            + quotedTokens(") + \")\"", mark.at, mark.end)
    }

    // `@Test`, `@Suite` and classes of XCTest: notes the tests and gives each
    // a function that runs it.
    mutating func declarations(_ tokens: inout [Token]) throws {
        let scopes = testScopes(tokens)
        var edits: [TestEdit] = []
        var suites: [String: TestAttribute] = [:]
        for k in 0..<tokens.count where wordText(tokens, k) == "@Suite" {
            let attribute = TestAttribute(tokens, k)
            guard let s = scopes.first(where: { $0.at >= k && firstMark(tokens, $0.at) <= k }) else {
                throw ParseError(message: "'@Suite' can only be applied to a type", at: tokens[k].at, end: tokens[k].end)
            }
            edits.append(TestEdit(from: k, to: attribute.end, new: []))
            suites[scopePath(scopes, s)] = attribute
        }
        var found: [(Int, TestDecl)] = []
        for k in 0..<tokens.count where wordText(tokens, k) == "@Test" {
            let attribute = TestAttribute(tokens, k)
            let (test, new) = try testFunction(tokens, scopes, suites, k, attribute)
            edits += new
            found.append((k, test))
        }
        classes(&tokens, scopes, &edits, &found)
        let order = Array(edits.enumerated()).sorted {
            ($0.element.from, $0.element.to, $0.offset) < ($1.element.from, $1.element.to, $1.offset)
        }
        for (_, e) in order.reversed() {
            let newline = e.from < tokens.count && tokens[e.from].newlineBefore
            if e.to < tokens.count {
                // (What follows is a declaration of its own.)
                tokens[e.to].newlineBefore = tokens[e.to].newlineBefore || newline || !e.new.isEmpty
            }
            tokens.replaceSubrange(e.from..<e.to, with: e.new)
        }
        tests = found.sorted { $0.0 < $1.0 }.map { $0.1 }
    }

    // A function outside of all types that calls the one in the type that
    // `around` are, the outer ones first.
    func outside(_ symbol: String, _ around: [TestScope], _ waits: Bool) -> TestEdit {
        // (It is where the type ends, for what may use it.)
        let (at, end) = (around[0].end, around[0].end)
        var out = quotedTokens("func \(symbol)()\(waits ? " async" : "") { \(waits ? "await " : "")", at, end)
        for s in around {
            out += s.name + quotedTokens(".", at, end)
        }
        out += quotedTokens("\(symbol)() }", at, end)
        out[0].newlineBefore = true
        return TestEdit(from: around[0].close + 1, to: around[0].close + 1, new: out)
    }

    // The test at the attribute `@Test` at `k`; what goes in for it is the
    // function that runs it, and if it is a member of a type, one outside
    // that calls that.
    func testFunction(
        _ tokens: [Token], _ scopes: [TestScope], _ suites: [String: TestAttribute], _ k: Int, _ attribute: TestAttribute
    ) throws -> (TestDecl, [TestEdit]) {
        let mark = tokens[k]
        func q(_ text: String) -> [Token] {
            return quotedTokens(text, mark.at, mark.end)
        }
        var place = attribute.end
        while true {
            let w = wordText(tokens, place)
            if testModifiers.contains(w) || isPunctIn(tokens, place, "mutating") {
                place += 1
            } else if w.hasPrefix("@") {
                let args = isPunctIn(tokens, place + 1, "(") && !tokens[place + 1].spaceBefore
                place = args ? closingBracket(tokens, place + 1) + 1 : place + 1
            } else {
                break
            }
        }
        if !isPunctIn(tokens, place, "func") || place + 1 == tokens.count {
            throw ParseError(message: "'@Test' can only be applied to a function", at: mark.at, end: mark.end)
        }
        let name = tokens[place + 1]
        var open = place
        while open < tokens.count && !isPunctToken(tokens[open], "(") {
            open += 1
        }
        if open == tokens.count {
            throw ParseError(message: "expected '(' after the function's name", at: name.at, end: name.end)
        }
        let inside = Array(tokens[open + 1..<max(closingBracket(tokens, open), open + 1)])
        let params = splitTokens(inside).filter { !$0.isEmpty }
        let around = scopes.filter { $0.open < k && k < $0.close }
        var waits = testWaits(tokens, open) || hasMark(tokens, place, "@MainActor") || around.contains { $0.isolated }
        if let inner = around.last {
            let path = scopePath(scopes, inner)
            for s in scopes where scopePath(scopes, s) == path {
                for i in s.open..<s.close where isPunctToken(tokens[i], "init") && isPunctIn(tokens, i + 1, "(") {
                    waits = waits || testWaits(tokens, i + 1)
                }
            }
        }
        let suffix = waits ? "Async" : ""
        let wait = waits ? "await " : ""

        // What a call of it needs, for each parameter.
        let collections = attribute.collections
        if params.isEmpty != collections.isEmpty {
            throw ParseError(
                message: params.isEmpty
                    ? "a test function without parameters cannot have 'arguments:'"
                    : "a test function with parameters needs 'arguments:' in '@Test'", at: name.at, end: name.end)
        }
        if collections.count > 1 && collections.count != params.count {
            throw ParseError(
                message: "a test function needs one parameter for each collection", at: name.at, end: name.end)
        }
        let held = ["__tsA", "__tsB", "__tsC"]
        var labels = ""
        var call = [name] + q("(")
        var shownValues: [Token] = []
        var types: [[Token]] = []
        for (i, p) in params.enumerated() {
            let label = isPunctToken(p[0], "_") ? "_" : wordText(p, 0)
            labels += label + ":"
            let value = collections.count == 1 && params.count > 1 ? "__tsA.\(i)" : held[min(i, 2)]
            if i > 0 {
                call += q(",")
                shownValues += q(",")
            }
            if label != "_" {
                call += [p[0]] + q(":")
            }
            call += q(value)
            shownValues += q("__tsShow(\(value))")
            var type: [Token] = []
            let colon = p.firstIndex(where: { isPunctToken($0, ":") }) ?? 0
            for t in p[(colon + 1)...] {
                if isPunctToken(t, "=") {
                    break
                }
                type.append(t)
            }
            types.append(type)
        }
        call += q(")")
        var shown = "\(identText(name))(\(labels))"
        // (`a name with spaces` is shown as one that '@Test' gives.)
        let isRaw = identText(name).contains { !$0.isLetter && !$0.isNumber && $0 != "_" }
        if let d = attribute.display ?? (isRaw ? identText(name) : nil) {
            shown = "\"\(d)\""
        }

        let symbol = testSymbol(location(mark.at), identText(name))
        var out = q("\(around.isEmpty ? "" : "static ")func \(symbol)()\(waits ? " async" : "") { \(wait)__tsTest\(suffix)(")
        out += [textToken(shown, mark.at, mark.end)] + q(", [")
        var traits: [Token] = []
        for (i, s) in around.enumerated() {
            let path = scopePath(scopes, s)
            var suite = ""
            for c in path {
                suite = c == "." ? "" : suite + String(c)
            }
            if let known = suites[path] {
                if let d = known.display {
                    suite = "\"\(d)\""
                }
                for t in known.traits {
                    traits += t + q(",")
                }
            }
            if i > 0 {
                out += q(",")
            }
            out.append(textToken(suite, mark.at, mark.end))
        }
        for t in attribute.traits {
            traits += t + q(",")
        }
        _ = traits.popLast()
        out += q("], [") + traits + q("], {")
        for (i, c) in collections.enumerated() {
            // A literal is one of what the parameters take.
            var type: [Token] = []
            let literal = !c.isEmpty && isPunctToken(c[0], "[") && closingBracket(c, 0) == c.count - 1
            if literal && collections.count == params.count {
                type = q(": [") + types[i] + q("]")
            } else if literal {
                let items = splitTokens(Array(c[1..<(c.count - 1)]))
                let pairs = !items.isEmpty && items[0].contains { isPunctToken($0, ":") }
                type = q(pairs ? ": KeyValuePairs<" : ": [(")
                for (j, t) in types.enumerated() {
                    type += (j > 0 ? q(",") : []) + t
                }
                type += q(pairs ? ">" : ")]")
            }
            out += q("let __tsX\(i)") + type + q("=") + c + q(";")
        }
        for i in 0..<collections.count {
            out += q("for \(held[min(i, 2)]) in __tsX\(i) {")
        }
        if !collections.isEmpty {
            out += q("\(wait)__tsCase\(suffix)([") + shownValues + q("], {")
        }
        if let s = around.last, !hasMark(tokens, place, "static") {
            let hold = hasMark(tokens, place, "mutating") ? "var" : "let"
            out += q("\(hold) __tsS = try \(wait)") + s.name + q("(); _ = try \(wait)__tsS.")
        } else {
            out += q("_ = try \(wait)")
        }
        out += call
        if !collections.isEmpty {
            out += q("})")
            for _ in collections {
                out += q("}")
            }
        }
        out += q("}) }")
        out[0].newlineBefore = true
        var edits = [TestEdit(from: k, to: attribute.end, new: out)]
        if !around.isEmpty {
            edits.append(outside(symbol, around, waits))
        }
        return (TestDecl(name: symbol, waits: waits), edits)
    }

    // The classes of XCTest: their methods `test...()`.
    func classes(
        _ tokens: inout [Token], _ scopes: [TestScope], _ edits: inout [TestEdit], _ found: inout [(Int, TestDecl)]
    ) {
        let classes = scopes.filter { cases.contains(scopePath(scopes, $0)) }
        for s in classes {
            for i in s.open..<s.close where isWaitingSetUp(tokens, i) {
                tokens[i] = renamed(tokens[i], .ident("__\(identText(tokens[i]))Async"))
            }
        }
        for s in classes {
            let around = scopes.filter { $0.open <= s.open && s.close <= $0.close }
            let type = identText(s.name[s.name.count - 1])
            var i = s.open + 1
            while i < s.close {
                if bracketStep(tokens[i]) > 0 {
                    i = closingBracket(tokens, i) + 1
                    continue
                }
                let name = wordText(tokens, i + 1)
                let hidden = ["static", "private", "class"].contains { hasMark(tokens, i, $0) } || wordText(tokens, i - 1) == "class"
                if isPunctToken(tokens[i], "func"), name.hasPrefix("test"), isPunctIn(tokens, i + 2, "("), isPunctIn(tokens, i + 3, ")"),
                    !hidden
                {
                    let mark = tokens[i + 1]
                    let waits = allWait || testWaits(tokens, i + 2) || around.contains { $0.isolated } || hasMark(tokens, i, "@MainActor")
                    let wait = waits ? "await " : ""
                    let symbol = testSymbol(location(mark.at), name)
                    func q(_ text: String) -> [Token] {
                        return quotedTokens(text, mark.at + 2, mark.end)
                    }
                    var out = q("static func \(symbol)()\(waits ? " async" : "") { \(wait)__tsXCTest\(waits ? "Async" : "")(")
                    out += [textToken(type, mark.at, mark.end)] + q(",")
                    out += [textToken("\(type).\(name)()", mark.at, mark.end)] + q(",") + s.name
                    out += q("(), { __tsT in _ = try \(wait)__tsT.") + [mark] + q("() }) }")
                    out[0].newlineBefore = true
                    edits.append(TestEdit(from: s.close, to: s.close, new: out))
                    edits.append(outside(symbol, around, waits))
                    found.append((i, TestDecl(name: symbol, waits: waits)))
                }
                i += 1
            }
        }
    }
}
