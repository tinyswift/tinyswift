// Protocols declared in types, ported from src/nested_protocols.rs. Before
// parsing they move out of the type, under a name as a local type has (see
// localtypes.swift), which takes the place of the names that mean them.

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

func startsProtocol(_ tokens: [Token], _ i: Int) -> Bool {
    return identText(tokens[i]) == "protocol" && i + 1 < tokens.count && !identText(tokens[i + 1]).isEmpty
        && (i == 0 || !isPunctToken(tokens[i - 1], "."))
}

func moveNestedProtocols(_ files: [[Token]]) throws -> [[Token]] {
    // The protocols, and their names from now on.
    var found: [String: String] = [:]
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
    let mover = ProtocolMover(found: found)
    var out: [[Token]] = []
    for tokens in files {
        out.append(mover.hoisted(mover.named(tokens)))
    }
    return out
}

struct ProtocolMover {
    let found: [String: String]
    let new: [String: Bool]

    init(found: [String: String]) {
        self.found = found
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
        var i = 0
        while i < tokens.count {
            scopes.see(tokens, i)
            let t = tokens[i]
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
            out.append(one)
            i = last + 1
        }
        return out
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
            if startsProtocol(tokens, i) && new[identText(tokens[i + 1])] != nil {
                var open = i
                while open < tokens.count && !isPunctToken(tokens[open], "{") {
                    open += 1
                }
                if open < tokens.count {
                    let end = closingBracket(tokens, open)
                    var levels: [Token] = []
                    while let last = out.last, isLevelWord(identText(last)) {
                        levels.append(last)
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
        while let t = out.last, isLevelWord(word(t)) || ["static", "final", "nonisolated"].contains(word(t)) {
            before.insert(t, at: 0)
            _ = out.popLast()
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
