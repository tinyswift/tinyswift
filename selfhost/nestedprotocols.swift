// Protocols declared in types, ported from src/nested_protocols.rs. Before
// parsing they move out of the type, under a name as a local type has (see
// localtypes.swift), which takes the place of the names that mean them. So do
// the types declared in extensions of `Array`, `Dictionary`, `Optional` and
// `Set`, with the parameters of those if they use them.

// The types that the open braces are of.
struct NestingScopes {
    // The type of each open brace, or nothing.
    var open: [String] = []
    var next = ""
    // The types that have parameters, or are in one that has.
    var generic: [String: Bool] = [:]

    func around() -> String {
        return open.last ?? ""
    }

    mutating func see(_ tokens: [Token], _ i: Int) {
        let word = word(tokens[i])
        if word == "{" {
            open.append(next)
            next = ""
            return
        }
        if word == "}" {
            _ = open.popLast()
            return
        }
        if !["struct", "enum", "class", "actor", "protocol", "extension"].contains(word) || i + 1 >= tokens.count {
            return
        }
        let name = identText(tokens[i + 1])
        if name.isEmpty {
            return
        }
        if word == "extension" {
            next = dottedNames(tokens, i + 1).joined(separator: ".")
            return
        }
        let outer = around()
        let full = outer.isEmpty ? name : "\(outer).\(name)"
        if generic[outer] != nil || (i + 2 < tokens.count && isPunctToken(tokens[i + 2], "<")) {
            generic[full] = true
        }
        next = full
    }
}

// The names of `a.b.c` at `from`.
func dottedNames(_ tokens: [Token], _ from: Int) -> [String] {
    var names: [String] = []
    var i = from
    while i < tokens.count {
        let name = identText(tokens[i])
        if name.isEmpty {
            break
        }
        names.append(name)
        if i + 1 >= tokens.count || !isPunctToken(tokens[i + 1], ".") {
            break
        }
        i += 2
    }
    return names
}

// How the library's generic types declare their parameters; nothing for other
// types.
func libraryParameters(_ of: String) -> [String] {
    switch of {
    case "Array":
        return ["Element"]
    case "Set":
        return ["Element", ":", "Hashable"]
    case "Dictionary":
        return ["Key", ":", "Hashable", ",", "Value"]
    case "Optional":
        return ["Wrapped"]
    default:
        return []
    }
}

func libraryParameterNames(_ of: String) -> [String] {
    return of == "Dictionary" ? ["Key", "Value"] : Array(libraryParameters(of).prefix(1))
}

// A type declared in an extension of one of those.
struct InnerType {
    let name: String
    let of: String
    // The requirements of the extension.
    let requires: [Token]
    let tokens: [Token]
    var generic = false

    var real: String {
        return "\(name)\(renameMark)0t\(tokens[1].at)"
    }
}

func startsInnerType(_ tokens: [Token], _ i: Int) -> Bool {
    return isTypeKeyword(tokens[i]) && i + 1 < tokens.count && !identText(tokens[i + 1]).isEmpty
}

func isTypeKeyword(_ t: Token) -> Bool {
    return ["struct", "enum", "class"].contains(word(t))
}

// The types declared in extensions of the library's generic types.
func innerTypes(_ files: [[Token]]) -> [InnerType] {
    var all: [InnerType] = []
    for tokens in files {
        for i in 0..<tokens.count where identText(tokens[i]) == "extension" && i + 2 < tokens.count {
            let of = identText(tokens[i + 1])
            if libraryParameters(of).isEmpty || isPunctToken(tokens[i + 2], ".") {
                continue
            }
            var open = i
            var requires: [Token] = []
            while open < tokens.count && !isPunctToken(tokens[open], "{") {
                if !requires.isEmpty || word(tokens[open]) == "where" {
                    requires.append(tokens[open])
                }
                open += 1
            }
            if open == tokens.count {
                continue
            }
            if requires.contains(where: { isPunctToken($0, "==") }) {
                requires = []
            }
            let end = closingBracket(tokens, open)
            var k = open + 1
            while k < end {
                if startsInnerType(tokens, k) {
                    var starts = k
                    while starts < end && !isPunctToken(tokens[starts], "{") {
                        starts += 1
                    }
                    if starts < end {
                        let to = closingBracket(tokens, starts)
                        let name = identText(tokens[k + 1])
                        all.append(InnerType(name: name, of: of, requires: requires, tokens: Array(tokens[k...to])))
                        k = to
                    }
                } else if isPunctToken(tokens[k], "{") {
                    k = closingBracket(tokens, k)
                }
                k += 1
            }
        }
    }
    // Those that name a parameter, or another one that does.
    var more = true
    while more {
        more = false
        for k in 0..<all.count where !all[k].generic {
            let of = all[k].of
            var names = libraryParameterNames(of)
            for other in all where other.generic && other.of == of {
                names.append(other.name)
            }
            if all[k].tokens.contains(where: { names.contains(identText($0)) }) {
                all[k].generic = true
                more = true
            }
        }
    }
    return all
}

func startsProtocol(_ tokens: [Token], _ i: Int) -> Bool {
    return identText(tokens[i]) == "protocol" && i + 1 < tokens.count && !identText(tokens[i + 1]).isEmpty
        && (i == 0 || !isPunctToken(tokens[i - 1], "."))
}

func moveNestedProtocols(_ files: [[Token]]) throws -> [[Token]] {
    // The protocols, and their names from now on.
    var found: [String: String] = [:]
    var generic: [String: InnerType] = [:]
    for inner in innerTypes(files) {
        found["\(inner.of).\(inner.name)"] = inner.real
        if inner.generic {
            generic[inner.real] = inner
        }
    }
    for tokens in files {
        var scopes = NestingScopes()
        for i in 0..<tokens.count {
            let around = scopes.around()
            if !around.isEmpty && startsProtocol(tokens, i) {
                let name = identText(tokens[i + 1])
                let at = tokens[i + 1].at
                if scopes.generic[around] != nil {
                    let message = "protocol '\(name)' cannot be nested in a generic context"
                    throw LexError(message: message, at: at, end: tokens[i + 1].end)
                }
                found["\(around).\(name)"] = "\(name)\(renameMark)0t\(at)"
            }
            scopes.see(tokens, i)
        }
    }
    if found.isEmpty {
        return files
    }
    let mover = ProtocolMover(found: found, generic: generic)
    var out: [[Token]] = []
    for tokens in files {
        out.append(mover.hoisted(mover.named(tokens)))
    }
    return out
}

struct ProtocolMover {
    let found: [String: String]
    let new: [String: Bool]
    // The types that take the parameters of the type around them.
    let generic: [String: InnerType]

    init(found: [String: String], generic: [String: InnerType]) {
        self.found = found
        self.generic = generic
        var all: [String: Bool] = [:]
        for name in found.values {
            all[name] = true
        }
        new = all
    }

    // Gives the protocols in `found` their new names.
    func named(_ tokens: [Token]) -> [Token] {
        var out: [Token] = []
        var scopes = NestingScopes()
        // Requirements for the next type.
        var requires: [Token] = []
        var i = 0
        while i < tokens.count {
            scopes.see(tokens, i)
            let t = tokens[i]
            if isPunctToken(t, "{") && !requires.isEmpty {
                var k = out.count - 1
                while k >= 0 && !isTypeKeyword(out[k]) && word(out[k]) != "where" {
                    k -= 1
                }
                if k >= 0 && word(out[k]) == "where" {
                    requires[0] = requires[0].with(.punct(","))
                }
                out += requires
                requires = []
            }
            var before = ""
            if let last = out.last, case .punct(let p) = last.tok {
                before = p
            }
            let isLabel = (before == "(" || before == ",") && i + 1 < tokens.count && isPunctToken(tokens[i + 1], ":")
            if identText(t).isEmpty || isLabel || [".", "func", "let", "var", "case"].contains(before) {
                out.append(t)
                i += 1
                continue
            }
            let names = dottedNames(tokens, i)
            var count = names.count
            var real = ""
            while count > 0 {
                real = meant(names[0..<count].joined(separator: "."), scopes)
                if !real.isEmpty {
                    break
                }
                count -= 1
            }
            if count == 0 {
                out.append(t)
                i += 1
                continue
            }
            let last = i + 2 * count - 2
            var one = t.with(.ident(real))
            one.end = tokens[last].end
            let declares = out.last.map { isTypeKeyword($0) } ?? false
            let extends = out.last.map { identText($0) == "extension" } ?? false
            out.append(one)
            i = last + 1
            guard let inner = generic[real], !extends, declares || isInside(scopes, inner.of) else {
                continue
            }
            // `Chunk` is `Chunk<Element>`, and `Chunk<Int>` has both.
            one = Token(tok: .punct("<"), newlineBefore: false, spaceBefore: false, at: one.at, end: one.end)
            out.append(one)
            if declares {
                requires = inner.requires
            }
            for (k, text) in (declares ? libraryParameters(inner.of) : libraryParameterNames(inner.of)).enumerated() {
                if !declares && k > 0 {
                    out.append(one.with(.punct(",")))
                }
                out.append(one.with([":", ","].contains(text) ? .punct(text) : .ident(text)))
            }
            if i < tokens.count && isPunctToken(tokens[i], "<") {
                out.append(one.with(.punct(",")))
                i += 1
            } else {
                out.append(one.with(.punct(">")))
            }
        }
        return out
    }

    func isInside(_ scopes: NestingScopes, _ of: String) -> Bool {
        return scopes.open.contains(where: { $0 == of || $0.hasPrefix("\(of).") })
    }

    // The new name of the protocol that is called `asked` there, if it is
    // one.
    func meant(_ asked: String, _ scopes: NestingScopes) -> String {
        if let real = found[asked] {
            return real
        }
        for around in scopes.open.reversed() + [scopes.next] where !around.isEmpty {
            // (`Outer.Inner` sees what is in `Outer`, too.)
            var parts = around.split(separator: ".").map { String($0) }
            while !parts.isEmpty {
                if let real = found["\(parts.joined(separator: ".")).\(asked)"] {
                    return real
                }
                parts.removeLast()
            }
        }
        return ""
    }

    // Moves them behind the type that they are in.
    func hoisted(_ tokens: [Token]) -> [Token] {
        var out: [Token] = []
        var moved: [Token] = []
        var depth = 0
        var i = 0
        while i < tokens.count {
            if startsProtocol(tokens, i) || startsInnerType(tokens, i), new[identText(tokens[i + 1])] != nil {
                var open = i
                while open < tokens.count && !isPunctToken(tokens[open], "{") {
                    open += 1
                }
                if open < tokens.count {
                    let end = closingBracket(tokens, open)
                    var levels: [Token] = []
                    while let last = out.last, isLevelWord(identText(last)) || ["indirect", "final"].contains(word(last)) {
                        // (Its members are used in it, which is outside from
                        // now on.)
                        levels.append(identText(last) == "private" ? last.with(.ident("fileprivate")) : last)
                        out.removeLast()
                    }
                    let first = moved.count
                    moved += levels.reversed()
                    moved += tokens[i...end]
                    moved[first].newlineBefore = true
                    i = end + 1
                    continue
                }
            }
            if isPunctToken(tokens[i], "{") {
                depth += 1
            } else if isPunctToken(tokens[i], "}") {
                depth -= 1
            }
            out.append(tokens[i])
            if depth == 0 && isPunctToken(tokens[i], "}") {
                out += moved
                moved = []
            }
            i += 1
        }
        return out
    }
}

func isLevelWord(_ word: String) -> Bool {
    return ["private", "fileprivate", "internal", "package", "public"].contains(word)
}

// `let (width, height) = (3, 4)` in a type, ported from
// src/tuple_properties.rs: before parsing it becomes a property for each
// name, if its value is written as a tuple.

func startsTuple(_ tokens: [Token], _ i: Int) -> Bool {
    return ["let", "var"].contains(word(tokens[i])) && i + 1 < tokens.count && isPunctToken(tokens[i + 1], "(")
}

func splitTupleProperties(_ tokens: [Token]) -> [Token] {
    if !tokens.indices.contains(where: { startsTuple(tokens, $0) }) {
        return tokens
    }
    var out: [Token] = []
    var scopes = NestingScopes()
    var i = 0
    while i < tokens.count {
        scopes.see(tokens, i)
        guard startsTuple(tokens, i), !scopes.around().isEmpty, let (parts, end) = namedValues(tokens, i) else {
            out.append(tokens[i])
            i += 1
            continue
        }
        var before: [Token] = []
        while let t = out.last {
            var count = 0
            if isLevelWord(word(t)) || ["static", "final", "nonisolated"].contains(word(t)) {
                count = 1
            } else if out.count > 3, isPunctToken(t, ")"), word(out[out.count - 2]) == "set" {
                // `private(set)`
                count = 3
            } else {
                break
            }
            for _ in 0..<count {
                if let t = out.popLast() {
                    before.insert(t, at: 0)
                }
            }
        }
        for part in parts {
            let first = out.count
            out += before
            out.append(tokens[i])
            out += part
            out[first] = like(out[first], out[first].tok, true, out[first].spaceBefore)
        }
        i = end
    }
    return out
}

// What is between the parentheses at `open`, and the token after them.
func tupleParts(_ tokens: [Token], _ open: Int) -> ([[Token]], Int)? {
    if open >= tokens.count || !isPunctToken(tokens[open], "(") {
        return nil
    }
    let end = closedAt(tokens, open)
    if end <= open + 1 {
        return nil
    }
    return (splitTokens(Array(tokens[open + 1..<end - 1])), end)
}

// What follows the `let` at `i` for each of the properties, and the token
// after them all.
func namedValues(_ tokens: [Token], _ i: Int) -> ([[Token]], Int)? {
    guard let (names, afterNames) = tupleParts(tokens, i + 1), names.count > 1,
        names.allSatisfy({ $0.count == 1 && !identText($0[0]).isEmpty })
    else {
        return nil
    }
    var out = names
    var at = afterNames
    var given = false
    for sign in [":", "="] where at < tokens.count && isPunctToken(tokens[at], sign) {
        guard let (parts, end) = tupleParts(tokens, at + 1), parts.count == out.count else {
            return nil
        }
        for k in 0..<parts.count {
            // (`(x: 1, y: 2)`)
            let hasLabel = parts[k].count > 1 && isPunctToken(parts[k][1], ":") && !identText(parts[k][0]).isEmpty
            out[k].append(tokens[at])
            out[k] += Array(parts[k].dropFirst(hasLabel ? 2 : 0))
        }
        at = end
        given = true
    }
    var ends = at >= tokens.count || tokens[at].newlineBefore || [";", "}"].contains(word(tokens[at]))
    if !ends, case .eof = tokens[at].tok {
        ends = true
    }
    return given && ends ? (out, at) : nil
}
