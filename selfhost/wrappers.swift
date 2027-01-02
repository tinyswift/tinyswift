// Property wrappers. `@Clamped(0...9) var x: Int = 3` is read as
//
//     var _x: Clamped<Int> = Clamped<Int>(wrappedValue: 3, 0...9)
//     var x: Int { get { _x.wrappedValue } set { _x.wrappedValue = newValue } }
//
// and a property `$x` for `_x.projectedValue` if there is one. An initializer
// that gives `x` its first value starts `_x` with it. As src/wrappers.rs.

// The type of a value that is only the token `t`.
func literalKind(_ t: Token) -> String? {
    switch t.tok {
    case .punct("true"), .punct("false"):
        return "Bool"
    case .int:
        return "Int"
    case .float:
        return "Double"
    case .str:
        return "String"
    default:
        return nil
    }
}

// `wrappedValue` or `projectedValue` of a wrapper.
struct WrapperValue {
    var found = false
    // Its type as written; empty if it is not.
    var type: [Token] = []
    var settable = false
    // Setting it does not change the wrapper.
    var nonmutating = false
    // Reading it may change the wrapper.
    var mutates = false
    // Where its getter says that it throws or waits.
    var effect = noPlace
    var effectEnd = noPlace
}

// What may stand before the declaration of a type.
let beforeType = [
    "public", "package", "internal", "fileprivate", "private", "open", "final", "indirect", "nonisolated",
]

// A type marked `@propertyWrapper`.
struct Wrapper {
    var name = ""
    var generics: [String] = []
    var value = WrapperValue()
    var projected = WrapperValue()
    // The labels of its initializers, each with whether there is a default.
    var inits: [[(String, Bool)]] = []
}

// How the variable of a wrapper starts: with the value given to the variable,
// as the attribute or the wrapper says, or with the first value that an
// initializer gives it.
enum WrapperStart {
    case value, own, later
}

// A variable that has a wrapper, as written.
struct WrappedVar {
    var name = ""
    var nameAt = noPlace
    var nameEnd = noPlace
    // Where the attribute is.
    var at = noPlace
    var end = noPlace
    var modifiers: [Token] = []
    // `<Int>` and `(0...9)` after the attribute's name, without brackets.
    var typeArgs: [Token]? = nil
    var args: [Token] = []
    var type: [Token] = []
    var initial: [Token]? = nil
    // The getter and setter that its observers make, where the value is
    // called as `wrappedMarker` says.
    var observers: [Token] = []
    // The wrappers after the first: `@B(1)` in `@A @B(1) var x: Int`, which
    // is in an `A<B<Int>>`.
    var inner: [InnerWrapper] = []
}

// One more wrapper of a variable, as written.
struct InnerWrapper {
    let wrapper: Wrapper
    let typeArgs: [Token]?
    let args: [Token]
}

// What the generic names of a wrapper stand for, and its type with them, as
// far as they are known.
struct WrapperType {
    let bound: [String: [Token]]
    let own: [Token]
    let known: Bool
}

// Adds `t`, where `wrappedMarker` stands for the value in `name`'s wrapper,
// `layers` deep.
func storedValue(_ t: Token, _ name: String, _ layers: Int, _ out: inout [Token]) {
    switch t.tok {
    case .ident(let n) where n == wrappedMarker(name):
        out.append(renamed(t, .ident("_" + name)))
        for _ in 0..<layers {
            out.append(Token(tok: .punct("."), newlineBefore: false, spaceBefore: false, at: t.at, end: t.end))
            out.append(Token(tok: .ident("wrappedValue"), newlineBefore: false, spaceBefore: false, at: t.at, end: t.end))
        }
    case .str(let parts):
        var new: [Part] = []
        for p in parts {
            if case .interp(let inner) = p {
                var tokens: [Token] = []
                for x in inner {
                    storedValue(x, name, layers, &tokens)
                }
                new.append(.interp(tokens))
            } else {
                new.append(p)
            }
        }
        out.append(renamed(t, .str(new)))
    default:
        out.append(t)
    }
}

struct WrappedMember {
    let name: String
    let start: WrapperStart
    // `Clamped<Int>(wrappedValue: $value, 0...9)`
    let fromValue: [Token]
}

func wordText(_ tokens: [Token], _ i: Int) -> String {
    if i < 0 || i >= tokens.count {
        return ""
    }
    return identText(tokens[i])
}

func isPunctIn(_ tokens: [Token], _ i: Int, _ p: String) -> Bool {
    return i >= 0 && i < tokens.count && isPunctToken(tokens[i], p)
}

// How much deeper `t` goes into brackets.
func bracketStep(_ t: Token) -> Int {
    guard case .punct(let p) = t.tok else {
        return 0
    }
    switch p {
    case "(", "[", "{":
        return 1
    case ")", "]", "}":
        return -1
    default:
        return 0
    }
}

// Where the bracket that is open at `from` closes.
func closingBracket(_ tokens: [Token], _ from: Int) -> Int {
    var depth = 0
    for k in from..<tokens.count {
        depth += bracketStep(tokens[k])
        if depth == 0 {
            return k
        }
    }
    return tokens.count - 1
}

// Where the `<` at `from` closes.
func closingAngle(_ tokens: [Token], _ from: Int) -> Int {
    var depth = 0
    for k in from..<tokens.count {
        if isPunctToken(tokens[k], "<") {
            depth += 1
        } else if isPunctToken(tokens[k], ">") {
            depth -= 1
        } else if isPunctToken(tokens[k], ">>") {
            depth -= 2
        }
        if depth <= 0 {
            return k
        }
    }
    return tokens.count - 1
}

// `text` as tokens that stand from `at` to `end`.
func quotedTokens(_ text: String, _ at: Int, _ end: Int) -> [Token] {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var out: [Token] = []
    for t in (try? lexer.run()) ?? [] {
        var tok = t.tok
        switch t.tok {
        case .eof:
            continue
        case .ident(let n):
            // (Names with `$` are for the compiler and the properties here.)
            if n.hasPrefix("ts__") {
                tok = .ident("$" + n.dropFirst(4))
            }
        default:
            break
        }
        // (The start of a text counts as after a new line.)
        let first = out.isEmpty
        out.append(
            Token(
                tok: tok, newlineBefore: !first && t.newlineBefore, spaceBefore: !first && t.spaceBefore, at: at, end: end))
    }
    return out
}

func tokenTexts(_ tokens: [Token]) -> [String] {
    return tokens.map { t in
        if case .punct(let p) = t.tok {
            return p
        }
        return identText(t)
    }
}

func nameToken(_ name: String, _ at: Int, _ end: Int, space: Bool) -> Token {
    return Token(tok: .ident(name), newlineBefore: false, spaceBefore: space, at: at, end: end)
}

// `list` at its commas.
func splitTokens(_ list: [Token]) -> [[Token]] {
    var out: [[Token]] = []
    var one: [Token] = []
    var depth = 0
    for t in list {
        depth += bracketStep(t)
        if depth == 0 && isPunctToken(t, ",") {
            out.append(one)
            one = []
        } else {
            one.append(t)
        }
    }
    if !one.isEmpty {
        out.append(one)
    }
    return out
}

// The labels of `list`, the parameters or arguments between two parentheses,
// each with whether it has a default.
func labelsOf(_ list: [Token]) -> [(String, Bool)] {
    return splitTokens(list).map { p in
        var label = ""
        for k in 0..<min(3, p.count) where isPunctToken(p[k], ":") {
            label = wordText(p, 0)
        }
        var given = false
        var depth = 0
        for t in p {
            depth += bracketStep(t)
            given = given || depth == 0 && isPunctToken(t, "=")
        }
        return (label, given)
    }
}

let taskLocal =
    "@propertyWrapper final class TaskLocal<Value> { init(wrappedValue: Value) {}; var wrappedValue: Value { x }; var projectedValue: TaskLocal<Value> { self } }"

let weakWrapper =
    "@propertyWrapper struct __Weakly<T> { init(wrappedValue: T?) {}; var wrappedValue: T? { get { x } set { } } }"

let unownedWrapper =
    "@propertyWrapper struct __Unownedly<T> { init(wrappedValue: T) {}; var wrappedValue: T { get { x } set { } } }"

// What braces are around.
enum Inside: Equatable {
    case ofStruct, ofOtherType, ofCode
}

// The type of the object `name`, where it is plain to see in what comes
// before `end`: `let name: C`, `(name: C)` or `let name = C(...)`.
func plainTypeOf(_ tokens: [Token], _ name: String, _ end: Int) -> [Token] {
    var k = end - 2
    while k > 1 {
        k -= 1
        if identText(tokens[k]) != name {
            continue
        }
        let variable = isPunctIn(tokens, k - 1, "let") || isPunctIn(tokens, k - 1, "var")
        let parameter = isPunctIn(tokens, k - 1, "(") || isPunctIn(tokens, k - 1, ",") || isPunctIn(tokens, k - 1, "_") || !identText(tokens[k - 1]).isEmpty
        let value = variable && isPunctIn(tokens, k + 1, "=")
        guard let c = identText(tokens[k + 2]).first, c.isUppercase,
            value || ((variable || parameter) && isPunctIn(tokens, k + 1, ":"))
        else {
            continue
        }
        var last = k + 3
        if isPunctIn(tokens, last, "<") {
            while last < end && !isPunctIn(tokens, last, ">") {
                last += 1
            }
            last += 1
        }
        if last < end && (!value || isPunctIn(tokens, last, "(")) {
            return Array(tokens[k + 2..<last])
        }
    }
    return []
}

// Makes `weak var x: C?` that is no property of a class
// `@__Weakly var x: C? = nil`, a wrapper of the library (in
// src/sema/more.swift), and `unowned let y: C` `@__Unownedly var y: C`.
// Whether there are some of each.
func weakVariables(_ tokens: inout [Token]) -> (Bool, Bool) {
    var open: [Inside] = []
    var next = Inside.ofCode
    var found: [(Int, Int)] = []
    var (weaks, unowneds) = (false, false)
    for k in 0..<tokens.count {
        if isPunctToken(tokens[k], "struct") {
            next = .ofStruct
        } else if isPunctToken(tokens[k], "enum") || ["class", "actor", "protocol", "extension"].contains(identText(tokens[k])) {
            next = .ofOtherType
        } else if isPunctToken(tokens[k], "func") || isPunctToken(tokens[k], "var") || isPunctToken(tokens[k], "let")
            || isPunctToken(tokens[k], "init") || ["init", "subscript", "deinit"].contains(identText(tokens[k]))
        {
            next = .ofCode
        } else if isPunctToken(tokens[k], "{") {
            open.append(next)
            next = .ofCode
        } else if isPunctToken(tokens[k], "}") {
            _ = open.popLast()
        } else if open.isEmpty || open[open.count - 1] != .ofOtherType, ["weak", "unowned"].contains(identText(tokens[k])),
            !isPunctIn(tokens, k - 1, "static"), wordText(tokens, k - 1) != "static"
        {
            // (`weak private(set) var`, too.)
            var i = k + 1
            while beforeType.contains(wordText(tokens, i)) {
                i += isPunctIn(tokens, i + 1, "(") ? 4 : 1
            }
            let weak = identText(tokens[k]) == "weak"
            if isPunctIn(tokens, i, "var") || (!weak && isPunctIn(tokens, i, "let")) {
                found.append((k, i))
                weaks = weaks || weak
                unowneds = unowneds || !weak
            }
        }
    }
    for (k, place) in found.reversed() {
        let weak = identText(tokens[k]) == "weak"
        let word = tokens[place]
        tokens[place] = Token(
            tok: .punct("var"), newlineBefore: word.newlineBefore, spaceBefore: word.spaceBefore, at: word.at, end: word.end)
        // `= nil`, unless it has a value.
        var end = place + 1
        var depth = 0
        while end < tokens.count - 1 {
            let t = tokens[end]
            if isPunctToken(t, "(") || isPunctToken(t, "[") || isPunctToken(t, "<") {
                depth += 1
            } else if isPunctToken(t, ")") || isPunctToken(t, "]") || isPunctToken(t, ">") {
                depth -= 1
            }
            if depth == 0 && (t.newlineBefore || ["=", ";", "}", "{"].contains(where: { isPunctToken(t, $0) })) {
                break
            }
            end += 1
        }
        if weak && !isPunctIn(tokens, end, "=") {
            let last = tokens[end - 1]
            tokens.insert(contentsOf: quotedTokens("= nil", last.at, last.end), at: end)
        }
        // `weak var x = y`
        if end == place + 2 && isPunctIn(tokens, end, "=") {
            let after = end + 2
            let ends =
                after >= tokens.count || tokens[after].newlineBefore || isPunctIn(tokens, after, ";")
                || isPunctIn(tokens, after, "}")
            let n = identText(tokens[end + 1])
            let of = ends && !n.isEmpty ? plainTypeOf(tokens, n, k) : []
            if !of.isEmpty {
                let last = tokens[end - 1]
                var all = quotedTokens(":", last.at, last.end)
                for t in of {
                    all.append(
                        Token(tok: t.tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: last.at, end: last.end))
                }
                if weak {
                    all += quotedTokens("?", last.at, last.end)
                }
                tokens.insert(contentsOf: all, at: end)
            }
        }
        // Before `private` and the like.
        var first = k
        while first > 0 && !tokens[first].newlineBefore {
            if beforeType.contains(wordText(tokens, first - 1)) {
                first -= 1
            } else if first > 3 && isPunctIn(tokens, first - 1, ")") && wordText(tokens, first - 2) == "set" {
                first -= 4
            } else {
                break
            }
        }
        let mark = Token(
            tok: .ident(weak ? "@__Weakly" : "@__Unownedly"), newlineBefore: tokens[first].newlineBefore, spaceBefore: true, at: tokens[k].at,
            end: tokens[k].end)
        tokens.remove(at: k)
        tokens[first].newlineBefore = false
        tokens.insert(mark, at: first)
    }
    return (weaks, unowneds)
}

// Whether `tokens` have variables marked with the library's `@TaskLocal`.
func usesTaskLocals(_ tokens: [Token]) -> Bool {
    var uses = false
    for i in 0..<tokens.count {
        let n = identText(tokens[i])
        uses = uses || n == "@TaskLocal"
        if n == "TaskLocal" && i > 0 && ["struct", "enum", "class"].contains(word(tokens[i - 1])) {
            return false
        }
    }
    return uses
}

// The type of the value `value` where it is plain to see: a literal, or a
// call of the type's initializer.
func plainType(_ value: [Token]) -> [Token] {
    guard let first = value.first else {
        return []
    }
    var name = ""
    switch first.tok {
    case .int:
        name = "Int"
    case .float:
        name = "Double"
    case .str:
        name = "String"
    case .punct("true"), .punct("false"):
        name = "Bool"
    case .ident(let n):
        if let c = n.first, c.isUppercase, isPunctIn(value, 1, "("), closingBracket(value, 1) == value.count - 1 {
            return [first]
        }
    default:
        break
    }
    return name.isEmpty || value.count != 1 ? [] : [nameToken(name, first.at, first.end, space: true)]
}

// Takes the marks `@propertyWrapper` out of `files` and says what the types
// that have them are like, by name.
func findWrappers(_ files: inout [[Token]]) throws -> [String: Wrapper] {
    var found: [String: Wrapper] = [:]
    if files.contains(where: { usesTaskLocals($0) }) {
        // (The library's, in `src/sema/task_locals.swift`.)
        var library = [quotedTokens(taskLocal, noPlace, noPlace)]
        found = try findWrappers(&library)
    }
    var (weak, unowned) = (false, false)
    for f in 0..<files.count {
        let (some, others) = weakVariables(&files[f])
        weak = weak || some
        unowned = unowned || others
    }
    for text in (weak ? [weakWrapper] : []) + (unowned ? [unownedWrapper] : []) {
        var library = [quotedTokens(text, noPlace, noPlace)]
        for (name, w) in try findWrappers(&library) {
            found[name] = w
        }
    }
    var marks: [(Int, Int, Int)] = []
    for tokens in files {
        for k in 1..<max(1, tokens.count) {
            let n = identText(tokens[k])
            if n.hasPrefix("$"), let c = n.dropFirst().first, !c.isNumber,
                ["var", "let", "func", "struct", "enum"].contains(where: { isPunctIn(tokens, k - 1, $0) })
                || wordText(tokens, k - 1) == "class"
            {
                throw ParseError(message: "cannot declare entity named '\(n)'", at: tokens[k].at, end: tokens[k].end)
            }
        }
    }
    for f in 0..<files.count where files[f].contains(where: { identText($0) == "@propertyWrapper" }) {
        var kept: [Token] = []
        var newline = false
        for t in files[f] {
            if identText(t) == "@propertyWrapper" {
                marks.append((f, kept.count, t.at))
                newline = newline || t.newlineBefore
                continue
            }
            if newline {
                kept.append(Token(tok: t.tok, newlineBefore: true, spaceBefore: t.spaceBefore, at: t.at, end: t.end))
                newline = false
            } else {
                kept.append(t)
            }
        }
        files[f] = kept
    }
    for (f, place, mark) in marks {
        let tokens = files[f]
        var i = place
        // Other attributes, `public` and `final`.
        while true {
            let attribute = wordText(tokens, i).hasPrefix("@")
            if attribute && isPunctIn(tokens, i + 1, "(") && !tokens[i + 1].spaceBefore {
                i = closingBracket(tokens, i + 1)
            } else if !attribute && !beforeType.contains(wordText(tokens, i)) {
                break
            }
            i += 1
        }
        let inClass = wordText(tokens, i) == "class"
        let name = wordText(tokens, i + 1)
        if !(isPunctIn(tokens, i, "struct") || isPunctIn(tokens, i, "enum") || inClass) || name.isEmpty {
            throw ParseError(
                message: "'@propertyWrapper' attribute cannot be applied to this declaration", at: mark, end: mark + 16)
        }
        var wrapper = Wrapper()
        wrapper.name = name
        let at = tokens[i + 1].at
        let end = tokens[i + 1].end
        i += 2
        if isPunctIn(tokens, i, "<") {
            let last = closingAngle(tokens, i)
            var k = i + 1
            while k < last {
                wrapper.generics.append(wordText(tokens, k))
                while k < last && !isPunctToken(tokens[k], ",") {
                    k += 1
                }
                k += 1
            }
            i = last
        }
        while i < tokens.count - 1 && !isPunctToken(tokens[i], "{") {
            i += 1
        }
        let stored = wrapperMembers(tokens, i, inClass, &wrapper)
        if wrapper.inits.isEmpty {
            wrapper.inits.append(stored)
        }
        for other in files {
            for k in 0..<other.count where wordText(other, k) == "extension" && wordText(other, k + 1) == name {
                var open = k
                while open < other.count - 1 && !isPunctToken(other[open], "{") {
                    open += 1
                }
                _ = wrapperMembers(other, open, inClass, &wrapper)
            }
        }
        if !wrapper.value.found {
            throw ParseError(
                message:
                "property wrapper type '\(plain(name))' does not contain a non-static property named 'wrappedValue'", at: at, end: end)
        }
        if wrapper.value.type.isEmpty {
            throw ParseError(
                message: "'wrappedValue' of a property wrapper needs a type annotation here", at: at, end: end)
        }
        if wrapper.value.effect != noPlace {
            throw ParseError(
                message: "property wrapper's 'wrappedValue' property cannot define an 'async' or 'throws' getter",
                at: wrapper.value.effect, end: wrapper.value.effectEnd)
        }
        if found[plain(name)] != nil {
            throw ParseError(message: "two property wrappers of the same name are not supported yet", at: at, end: end)
        }
        found[plain(name)] = wrapper
    }
    if !found.isEmpty {
        for f in 0..<files.count {
            wrappedParameters(&files[f], found)
        }
    }
    return found
}

// Wrappers of parameters: `func f(@Clamped(9) n: Int) { ... }` is read as
// `func f(n __w_n: Int) { @Clamped(9) var n: Int = __w_n; ... }`.
func wrappedParameters(_ tokens: inout [Token], _ wrappers: [String: Wrapper]) {
    var i = 0
    while i < tokens.count {
        defer { i += 1 }
        if !isPunctToken(tokens[i], "(") {
            continue
        }
        let end = closingBracket(tokens, i)
        if end <= i + 1 {
            continue
        }
        var starts: [(Int, Int)] = []
        var at = i + 1
        for list in splitTokens(Array(tokens[(i + 1)..<end])) {
            let word = list.isEmpty ? "" : identText(list[0])
            if word.hasPrefix("@") && wrappers[String(word.dropFirst())] != nil {
                starts.append((at, at + list.count))
            }
            at += list.count + 1
        }
        if starts.isEmpty {
            continue
        }
        var open = end
        while open < tokens.count && !isPunctToken(tokens[open], "{") {
            open += 1
        }
        if open == tokens.count {
            continue
        }
        var inner: [Token] = []
        var edits: [(Int, Int, [Token])] = []
        for (from, to) in starts {
            var after = from + 1
            if isPunctIn(tokens, after, "<") {
                after = closingAngle(tokens, after) + 1
            }
            if isPunctIn(tokens, after, "(") && !tokens[after].spaceBefore {
                after = closingBracket(tokens, after) + 1
            }
            var colon = after + 1
            while colon < to && !isPunctToken(tokens[colon], ":") {
                colon += 1
            }
            if colon >= to {
                continue
            }
            let name = tokens[colon - 1]
            let hidden = "__w_" + identText(name)
            inner += Array(tokens[from..<after])
            inner += quotedTokens("var", name.at, name.end)
            inner.append(name)
            inner += quotedTokens(":", name.at, name.end)
            var depth = 0
            for k in (colon + 1)..<to {
                depth += bracketStep(tokens[k])
                if depth == 0 && isPunctToken(tokens[k], "=") {
                    break
                }
                inner.append(tokens[k])
            }
            inner += quotedTokens("= " + hidden + " ;", name.at, name.end)
            edits.append((from, colon, [tokens[after], nameToken(hidden, name.at, name.end, space: true)]))
        }
        tokens.insert(contentsOf: inner, at: open + 1)
        for (from, to, new) in edits.reversed() {
            tokens.replaceSubrange(from..<to, with: new)
        }
    }
}

// Reads the members of `wrapper` in the braces that open at `open`; returns
// the stored ones as parameters.
func wrapperMembers(_ tokens: [Token], _ open: Int, _ inClass: Bool, _ wrapper: inout Wrapper) -> [(String, Bool)] {
    let end = closingBracket(tokens, open)
    var stored: [(String, Bool)] = []
    var i = open + 1
    var isStatic = false
    while i < end {
        if bracketStep(tokens[i]) > 0 {
            i = closingBracket(tokens, i)
        } else if wordText(tokens, i) == "static" {
            isStatic = true
            i += 1
            continue
        } else if (isPunctToken(tokens[i], "var") || isPunctToken(tokens[i], "let")) && !isStatic {
            let isLet = isPunctToken(tokens[i], "let")
            let name = wordText(tokens, i + 1)
            var k = i + 2
            var value = WrapperValue()
            value.found = true
            value.nonmutating = inClass
            if isPunctIn(tokens, k, ":") {
                k += 1
                let from = k
                while k < end && !isPunctToken(tokens[k], "=") && !isPunctToken(tokens[k], "{") && !isPunctToken(tokens[k], ";") {
                    if k > from && tokens[k].newlineBefore && !isPunctToken(tokens[k - 1], "->") && !isPunctToken(tokens[k - 1], ",") {
                        break
                    }
                    k = (bracketStep(tokens[k]) > 0 ? closingBracket(tokens, k) : k) + 1
                }
                value.type = Array(tokens[from..<k])
            }
            let given = isPunctIn(tokens, k, "=")
            // `var projectedValue = false`
            if given, value.type.isEmpty, k + 2 >= end || tokens[k + 2].newlineBefore || isPunctToken(tokens[k + 2], ";") {
                if let kind = literalKind(tokens[k + 1]) {
                    value.type = [renamed(tokens[k + 1], .ident(kind))]
                }
            }
            let ownSetter = i >= 4 && isPunctIn(tokens, i - 1, ")") && wordText(tokens, i - 2) == "set"
                && (wordText(tokens, i - 4) == "private" || wordText(tokens, i - 4) == "fileprivate")
            value.settable = !isLet && !ownSetter
            var computed = false
            if isPunctIn(tokens, k, "{") {
                let last = closingBracket(tokens, k)
                let first = wordText(tokens, k + 1)
                computed = first != "willSet" && first != "didSet"
                if computed {
                    value.settable = false
                    if first == "get", ["async", "throws"].contains(where: { $0 == wordText(tokens, k + 2) || isPunctIn(tokens, k + 2, $0) }) {
                        value.effect = tokens[k + 2].at
                        value.effectEnd = tokens[k + 2].end
                    }
                    var j = k + 1
                    while j < last {
                        if wordText(tokens, j) == "set" && (isPunctIn(tokens, j + 1, "{") || isPunctIn(tokens, j + 1, "(")) {
                            value.settable = true
                            value.nonmutating = value.nonmutating || wordText(tokens, j - 1) == "nonmutating"
                        }
                        if isPunctIn(tokens, j, "mutating") && wordText(tokens, j + 1) == "get" {
                            value.mutates = true
                        }
                        j = (isPunctToken(tokens[j], "{") ? closingBracket(tokens, j) : j) + 1
                    }
                }
                k = last
            }
            if !computed && !(isLet && given) {
                stored.append((name, given))
            }
            if name == "wrappedValue" {
                wrapper.value = value
            } else if name == "projectedValue" {
                wrapper.projected = value
            }
            i = k
            if !isPunctIn(tokens, k, "}") {
                continue
            }
        } else if isPunctToken(tokens[i], "init") && !isPunctIn(tokens, i - 1, ".") {
            var k = i + 1
            while k < end && !isPunctToken(tokens[k], "(") {
                k += 1
            }
            let last = closingBracket(tokens, k)
            wrapper.inits.append(k + 1 <= last ? labelsOf(Array(tokens[(k + 1)..<last])) : [])
            i = last
        }
        if wordText(tokens, i).isEmpty {
            isStatic = false
        }
        i += 1
    }
    return stored
}

extension Wrapper {
    // Whether an initializer takes arguments with these labels.
    func accepts(_ labels: [String]) -> Bool {
        for params in inits {
            var k = 0
            var fits = true
            for (label, hasDefault) in params {
                if k < labels.count && labels[k] == label {
                    k += 1
                } else if !hasDefault {
                    fits = false
                }
            }
            if fits && k == labels.count {
                return true
            }
        }
        return false
    }

    // What the generic names in the type of `wrappedValue` stand for in `ty`,
    // which is written in the same way.
    func bind(_ ty: [Token]) -> [String: [Token]] {
        let pattern = value.type
        var bound: [String: [Token]] = [:]
        var at = 0
        for k in 0..<pattern.count {
            let name = identText(pattern[k])
            if !generics.contains(name) {
                at += 1
                continue
            }
            let rest = Array(pattern[(k + 1)...])
            var end = ty.count - rest.count
            if rest.contains(where: { generics.contains(identText($0)) }) {
                // Up to what comes next.
                var next = ""
                if case .punct(let p) = rest[0].tok {
                    next = p
                }
                end = at
                while end < ty.count && !(end > at && isPunctToken(ty[end], next)) {
                    if isPunctToken(ty[end], "<") {
                        end = closingAngle(ty, end) + 1
                    } else {
                        end = (bracketStep(ty[end]) > 0 ? closingBracket(ty, end) : end) + 1
                    }
                }
            }
            if end <= at {
                return bound
            }
            if bound[name] == nil {
                bound[name] = Array(ty[at..<end])
            }
            at = end
        }
        return bound
    }

    // `ty` with the type arguments `bound`; nil if one is not known.
    func filled(_ ty: [Token], _ bound: [String: [Token]], _ own: [Token]) -> [Token]? {
        var out: [Token] = []
        for k in 0..<ty.count {
            let n = identText(ty[k])
            if isPunctIn(ty, k - 1, ".") || n.isEmpty {
                out.append(ty[k])
            } else if generics.contains(n) {
                guard let t = bound[n] else {
                    return nil
                }
                out += t
            } else if n == "Self" || (n == name && !isPunctIn(ty, k + 1, "<")) {
                out += own
            } else {
                out.append(ty[k])
            }
        }
        return out
    }

    // This type around a value of the type `ty`.
    func of(_ ty: [Token], _ typeArgs: [Token]?, _ at: Int, _ end: Int) -> WrapperType {
        var bound: [String: [Token]] = [:]
        if let args = typeArgs {
            let all = splitTokens(args)
            for k in 0..<min(all.count, generics.count) {
                bound[generics[k]] = all[k]
            }
        } else {
            bound = bind(ty)
        }
        var own = [nameToken(name, at, end, space: true)]
        let known = generics.allSatisfy { bound[$0] != nil }
        if known && !generics.isEmpty {
            for k in 0..<generics.count {
                own += quotedTokens(k == 0 ? "<" : ",", at, end)
                own += bound[generics[k]]!
            }
            own += quotedTokens(">", at, end)
        }
        return WrapperType(bound: bound, own: own, known: known)
    }

    // What stands for the variable `v`, which is a member of a type if
    // `member`, a struct's or an enum's if `inValue`.
    func make(_ v: WrappedVar, _ member: Bool, _ inValue: Bool) throws -> ([Token], WrappedMember) {
        func q(_ text: String) -> [Token] {
            return quotedTokens(text, v.at, v.end)
        }
        func around(_ own: [Token], _ value: [Token], _ args: [Token]) -> [Token] {
            var out = own + q("(wrappedValue:") + value
            if !args.isEmpty {
                out += q(",") + args
            }
            return out + q(")")
        }
        // The type of the value, from the wrapper next to it outwards.
        var inside = v.type.isEmpty ? plainType(v.initial ?? []) : v.type
        var ty = v.type
        var fromValue = q("ts__value")
        for w in v.inner.reversed() {
            let of = w.wrapper.of(inside, w.typeArgs, v.at, v.end)
            if ty.isEmpty {
                ty = w.wrapper.filled(w.wrapper.value.type, of.bound, of.own) ?? []
            }
            fromValue = around(of.own, fromValue, w.args)
            inside = of.known ? of.own : []
        }
        let this = of(inside, v.typeArgs, v.at, v.end)
        let (bound, own, known) = (this.bound, this.own, this.known)
        // (Other types may be the same by another name.)
        if generics.isEmpty, v.inner.isEmpty, v.type.allSatisfy({ !identText($0).isEmpty || isPunctToken($0, "?") }),
            tokenTexts(value.type) == tokenTexts(v.type) + ["?"] {
            let shown = plain(tokenTexts(v.type).joined())
            throw ParseError(
                message: "property type '\(shown)' does not match 'wrappedValue' type '\(shown)?'", at: v.nameAt, end: v.nameEnd)
        }
        if ty.isEmpty {
            guard let t = filled(value.type, bound, own) else {
                throw ParseError(
                    message: "a variable with a property wrapper needs a type annotation here", at: v.nameAt, end: v.nameEnd)
            }
            ty = t
        }
        fromValue = around(own, fromValue, v.args)
        // (Only the outermost one may start without the value.)
        var start = WrapperStart.later
        var initial = v.initial
        if initial != nil {
            start = .value
        } else if accepts(labelsOf(v.args).map { $0.0 }) {
            start = .own
        } else if v.type.count > 0 && isPunctToken(v.type[v.type.count - 1], "?") {
            // An optional starts as `nil`.
            initial = q("nil")
            start = .value
        } else if v.args.count > 0 {
            throw ParseError(
                message: "missing argument for parameter 'wrappedValue' in call", at: v.args[0].at, end: v.args[0].end)
        }
        var out: [Token] = []
        func declare(_ n: String, _ at: Int, _ end: Int) {
            var all = v.modifiers + q("var")
            all.append(nameToken(n, at, end, space: true))
            let t = all[0]
            all[0] = Token(tok: t.tok, newlineBefore: true, spaceBefore: true, at: t.at, end: t.end)
            out += all
        }
        declare("_" + v.name, v.at, v.end)
        if known {
            out += q(":") + own
        }
        switch start {
        case .value:
            out += q("=")
            for t in fromValue {
                if identText(t) == "$value" {
                    out += initial!
                } else {
                    out.append(t)
                }
            }
        case .own:
            out += q("=") + own + q("(") + v.args + q(")")
        case .later:
            if !member {
                throw ParseError(
                    message: "a variable with a property wrapper needs an initial value here", at: v.nameAt, end: v.nameEnd)
            }
            if !known {
                throw ParseError(
                    message: "the type arguments of this property wrapper could not be inferred", at: v.at, end: v.end)
            }
        }
        func accessors(_ what: String, _ of: WrapperValue) {
            var set = ""
            if of.settable {
                set = "set { x.\(what) = newValue }"
                if of.nonmutating && inValue {
                    set = "nonmutating " + set
                }
            }
            let get = of.mutates && inValue ? "mutating get" : "get"
            for t in q("{ \(get) { return x.\(what) } \(set) }") {
                if identText(t) == "x" {
                    out.append(renamed(t, .ident("_" + v.name)))
                } else {
                    out.append(t)
                }
            }
        }
        declare(v.name, v.nameAt, v.nameEnd)
        out += q(":") + ty
        // Setting the value of an inner one sets that of the outer ones, up to
        // one that stays the same.
        var all = value
        var path = "wrappedValue"
        for w in v.inner {
            let inner = w.wrapper.value
            all.settable = inner.settable && (inner.nonmutating || all.settable)
            all.nonmutating = all.nonmutating || inner.nonmutating
            all.mutates = all.mutates || inner.mutates
            path += ".wrappedValue"
        }
        if v.observers.isEmpty {
            accessors(path, all)
        } else if all.settable {
            var said = !(all.nonmutating && inValue)
            for t in v.observers {
                if !said && identText(t) == "set" {
                    out += q("nonmutating")
                    said = true
                }
                storedValue(t, v.name, 1 + v.inner.count, &out)
            }
        } else {
            throw ParseError(
                message: "a variable whose property wrapper is read-only cannot have observers", at: v.at, end: v.end)
        }
        if projected.found {
            guard let t = filled(projected.type, bound, own), !t.isEmpty else {
                throw ParseError(
                    message: "'projectedValue' of a property wrapper needs a type annotation here", at: v.at, end: v.end)
            }
            // (Its place is its own, for its access level.)
            declare("$" + v.name, v.at + 1, v.end)
            out += q(":") + t
            accessors("projectedValue", projected)
        }
        return (out, WrappedMember(name: v.name, start: start, fromValue: fromValue))
    }
}

extension Parser {
    func atWrapper() -> Bool {
        let n = identAt(0)
        return n.hasPrefix("@") && operators.wrappers[String(n.dropFirst())] != nil
    }

    // `<Int>` and `(0...9)` after the name of a wrapper, without brackets.
    mutating func wrapperArgs() throws -> ([Token]?, [Token]) {
        var typeArgs: [Token]? = nil
        var args: [Token] = []
        if isPunct("<") {
            _ = bump()
            let start = pos
            _ = try typeRef()
            while eat(",") {
                _ = try typeRef()
            }
            typeArgs = Array(toks[start..<pos])
            try closeAngle()
        }
        if isPunct("(") && !token().spaceBefore {
            let end = closingBracket(toks, pos)
            args = Array(toks[(pos + 1)..<end])
            pos = min(end + 1, toks.count - 1)
        }
        return (typeArgs, args)
    }

    // `@Wrapper(...) var x: T = value`, at the attribute: puts what it stands
    // for in its place.
    mutating func wrapped(_ member: Bool, _ inValue: Bool) throws -> WrappedMember {
        let from = pos
        let wrapper = operators.wrappers[String(identAt(0).dropFirst())]!
        var v = WrappedVar()
        v.at = here()
        v.end = token().end
        _ = bump()
        (v.typeArgs, v.args) = try wrapperArgs()
        while atWrapper() {
            let inner = operators.wrappers[String(identAt(0).dropFirst())]!
            _ = bump()
            let (typeArgs, args) = try wrapperArgs()
            v.inner.append(InnerWrapper(wrapper: inner, typeArgs: typeArgs, args: args))
        }
        let modifiers = pos
        while !isPunct("var") && !isPunct("let") {
            let n = identAt(0)
            if n == "lazy" || n == "weak" || n == "unowned" {
                throw ParseError(message: "property wrapper cannot be applied to a '\(n)' property", at: v.at, end: v.end)
            }
            if n != "static" && n != "override" {
                throw ParseError(message: "a property wrapper is only supported on a variable", at: v.at, end: v.end)
            }
            _ = bump()
        }
        v.modifiers = Array(toks[modifiers..<pos])
        if eat("let") {
            throw ParseError(message: "property wrapper can only be applied to a 'var'", at: v.at, end: v.end)
        }
        _ = bump()
        v.nameEnd = token().end
        v.name = try identName("variable name")
        v.nameAt = nameAt
        if eat(":") {
            let start = pos
            _ = try typeRef()
            v.type = Array(toks[start..<pos])
        }
        if eat("=") {
            let start = pos
            let (used, spans, later) = (usedParams, unsafeSpans, after)
            let value = try expr()
            (usedParams, unsafeSpans, after) = (used, spans, later)
            v.initial = Array(toks[start..<pos])
            if v.type.isEmpty, let t = valueType(value) {
                v.type = typeTokens(t, v.at, v.end)
            }
        }
        if isPunct("{") && !token().newlineBefore {
            if !observed() {
                throw ParseError(message: "property wrapper cannot be applied to a computed property", at: v.at, end: v.end)
            }
            try makeAccessors(v.name, v.nameAt, .wrapped)
            let last = closing(pos)
            v.observers = Array(toks[pos...last])
            pos = last + 1
        }
        if isPunct(",") {
            throw ParseError(message: "property wrapper can only apply to a single variable", at: v.at, end: v.end)
        }
        let (tokens, made) = try wrapper.make(v, member, inValue)
        toks.replaceSubrange(from..<pos, with: tokens)
        pos = from
        wrappedAt.append((v.nameAt, v.at))
        return made
    }

    // `t` as tokens, if it is a name or made of arrays of one.
    func typeTokens(_ t: TypeRef, _ at: Int, _ end: Int) -> [Token] {
        switch t.kind {
        case .name(let n):
            return [nameToken(n, at, end, space: true)]
        case .array(let x):
            let inner = typeTokens(x, at, end)
            return inner.isEmpty ? [] : quotedTokens("[", at, end) + inner + quotedTokens("]", at, end)
        default:
            return []
        }
    }

    // Makes the initializers in `body` start the wrappers of `wrapped` when
    // they give the variables a value. A struct without one gets its
    // memberwise initializer here: its parameters are the variables.
    mutating func startWrapped(_ body: inout TypeBody, _ isStruct: Bool, _ wrapped: [WrappedMember]) throws {
        var values: [Expr] = []
        for w in wrapped {
            let at = pos
            toks.insert(contentsOf: w.fromValue, at: at)
            values.append(try expr())
            toks.removeSubrange(at..<(at + w.fromValue.count))
            pos = at
            for k in 0..<body.fields.count where body.fields[k].name == "_" + w.name {
                body.fields[k].wrapped = true
            }
        }
        var hasInit = false
        for i in 0..<body.methods.count where body.methods[i].kind == "init" {
            hasInit = true
            let f = body.methods[i]
            for k in 0..<wrapped.count {
                var done = f.body.contains { isOwnInitCall($0) }
                if case .later = wrapped[k].start {
                } else {
                    done = true
                }
                let hidden = f.params.contains { $0.name == wrapped[k].name }
                body.methods[i].body = startWith(body.methods[i].body, wrapped[k].name, values[k], hidden, &done)
            }
        }
        if !isStruct || hasInit {
            return
        }
        var fields: [Field] = []
        var own: [String] = []
        for f in body.fields {
            guard let n = wrapped.firstIndex(where: { "_" + $0.name == f.name }) else {
                fields.append(retyped(f, f.name, f.type ?? valueType(f.defaultValue), f.defaultValue))
                continue
            }
            let w = wrapped[n]
            var initial: Expr? = nil
            switch w.start {
            case .own:
                own.append(w.name)
                fields.append(f)
                continue
            case .value:
                initial = f.defaultValue
                for _ in 0..<wrapperLayers(values[n]) {
                    if let e = initial, case .call(_, let args) = e.kind {
                        initial = args[0].value
                    }
                }
            case .later:
                break
            }
            let getter = body.methods.first(where: { $0.kind == "getter" && $0.name == w.name })
            fields.append(retyped(f, w.name, getter?.ret, initial))
        }
        var made = memberwiseInit(fields, here())
        for k in 0..<made.params.count {
            if case .function = made.params[k].type.kind {
                made.params[k].escaping = true
            }
            for n in own where made.params[k].name == "_" + n {
                made.params[k].label = n
            }
        }
        for k in 0..<wrapped.count where !own.contains(wrapped[k].name) {
            var done = false
            made.body = startWith(made.body, wrapped[k].name, values[k], true, &done)
        }
        body.methods.append(made)
    }

    func retyped(_ f: Field, _ name: String, _ type: TypeRef?, _ value: Expr?) -> Field {
        return Field(
            mutable: f.mutable, ownership: f.ownership, name: name, type: type, defaultValue: value, at: f.at, end: f.end,
            nameAt: f.nameAt)
    }

    func isOwnInitCall(_ s: Stmt) -> Bool {
        if case .expr(let e) = s.kind, case .call(.method(let x, "init"), _) = e.kind, case .selfRef = x.kind {
            return true
        }
        return false
    }
}

// How many wrappers are around `$value` in `e`, as in
// `A(wrappedValue: B(wrappedValue: $value))`.
func wrapperLayers(_ e: Expr) -> Int {
    if case .call(_, let args) = e.kind, let first = args.first {
        return 1 + wrapperLayers(first.value)
    }
    return 0
}

// `e` with `v` for `$value`.
func wrapperAround(_ e: Expr, _ v: Expr) -> Expr {
    guard case .call(let callee, let args) = e.kind else {
        return v
    }
    var all = args
    all[0] = Arg(label: args[0].label, value: wrapperAround(args[0].value, v))
    return Expr(kind: .call(callee, all), at: e.at, nameAt: e.nameAt, end: e.end)
}

// `stmts` with the first `self.name = v` on each way through them as
// `self._name = value`, where `v` stands for `$value`, and the others as
// `self._name.wrappedValue = v`. `name` alone means something else if
// `hidden`. `done`: whether there was one before.
func startWith(_ stmts: [Stmt], _ name: String, _ value: Expr, _ hidden: Bool, _ done: inout Bool) -> [Stmt] {
    var hidden = hidden
    var out: [Stmt] = []
    for s in stmts {
        var kind = s.kind
        switch s.kind {
        case .varDecl(_, let n, _, _):
            hidden = hidden || n == name
        case .assign(let target, let op, let v):
            var isIt = false
            switch target.kind {
            case .member(let x, let n):
                isIt = n == name && isSelf(x)
            case .name(let n):
                isIt = n == name && !hidden
            default:
                break
            }
            if !isIt {
                break
            }
            let own = Expr.selfRef.placed(target.at, end: target.end)
            let kept = Expr(kind: .member(own, "_" + name), at: target.at, nameAt: target.at, end: target.end)
            if done || op != "=" {
                var whole = kept
                for _ in 0..<wrapperLayers(value) {
                    whole = Expr(kind: .member(whole, "wrappedValue"), at: target.at, nameAt: target.at, end: target.end)
                }
                kind = .assign(whole, op, v)
            } else {
                let new = wrapperAround(value, v)
                kind = .assign(kept, "=", new)
                done = true
            }
        case .ifStmt(let conds, let then, let els):
            var other = done
            let first = startWith(then, name, value, hidden, &done)
            var second = els
            if let e = els {
                second = startWith(e, name, value, hidden, &other)
            }
            kind = .ifStmt(conds, first, second)
            done = done || other
        case .switchStmt(let subject, let cases):
            let before = done
            var all: [SwitchCase] = []
            for c in cases {
                var one = before
                let body = startWith(c.body, name, value, hidden, &one)
                all.append(SwitchCase(patterns: c.patterns, guardExpr: c.guardExpr, body: body, at: c.at, end: c.end))
                done = done || one
            }
            kind = .switchStmt(subject, all)
        case .guardStmt(let conds, let els):
            kind = .guardStmt(conds, startWith(els, name, value, hidden, &done))
        case .block(let b):
            kind = .block(startWith(b, name, value, hidden, &done))
        case .whileStmt(let conds, let b):
            kind = .whileStmt(conds, startWith(b, name, value, hidden, &done))
        case .repeatWhile(let b, let cond):
            kind = .repeatWhile(startWith(b, name, value, hidden, &done), cond)
        case .forRange(let n, let lo, let hi, let inclusive, let b):
            kind = .forRange(n, lo, hi, inclusive, startWith(b, name, value, hidden, &done))
        case .forEach(let names, let tuple, let seq, let b):
            kind = .forEach(names, tuple, seq, startWith(b, name, value, hidden, &done))
        case .doCatch(let b, let catches):
            let before = done
            let first = startWith(b, name, value, hidden, &done)
            var all: [CatchClause] = []
            for c in catches {
                var one = before
                let body = startWith(c.body, name, value, hidden, &one)
                all.append(CatchClause(type: c.type, pattern: c.pattern, guardExpr: c.guardExpr, body: body, at: c.at,
                    thrown: c.thrown))
                done = done || one
            }
            kind = .doCatch(first, all)
        default:
            break
        }
        out.append(Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end, branches: s.branches))
    }
    return out
}
