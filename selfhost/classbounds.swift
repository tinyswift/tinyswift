// Protocols that only subclasses of a class can conform to
// (`protocol Screen: View {}`) and values of such types (`any View & P`),
// ported from src/class_bounds.rs and src/sema/super_bounds.rs.
//
// Before parsing, the class gets a hidden protocol that it alone conforms
// to, whose one requirement gives the object as the class. That protocol
// takes the place of the class among protocols.

// How the requirement's name starts.
let superPrefix = "__tsSuper"

struct BoundClass {
    // Where it is named: the file and the token.
    let file: Int
    let at: Int
    let hidden: String
}

// A name that changes: its first and last token, and the class.
struct BoundName {
    let first: Int
    let last: Int
    let name: String
}

func startsNamed(_ tokens: [Token], _ i: Int, _ what: String) -> Bool {
    return identText(tokens[i]) == what && i + 1 < tokens.count && !identText(tokens[i + 1]).isEmpty
        && (i == 0 || !isPunctToken(tokens[i - 1], "."))
}

// What `typealias Both = Base & P` stands for, by name.
func compositions(_ files: [[Token]]) -> [String: [Token]] {
    var out: [String: [Token]] = [:]
    for tokens in files {
        for i in 0..<tokens.count
        where identText(tokens[i]) == "typealias" && i + 3 < tokens.count && isPunctToken(tokens[i + 2], "=") {
            var end = i + 3 + max(2 * dottedNames(tokens, i + 3).count - 1, 0)
            var several = false
            while end < tokens.count && isPunctToken(tokens[end], "&") {
                several = true
                end += 2 * max(dottedNames(tokens, end + 1).count, 1)
            }
            if several {
                out[identText(tokens[i + 1])] = Array(tokens[i + 3..<min(end, tokens.count)])
            }
        }
    }
    return out
}

// `class C: Both` becomes `class C: Base, P`, with the class first.
func spreadCompositions(_ files: [[Token]]) -> [[Token]] {
    let all = compositions(files)
    var names: [String: Bool] = [:]
    for tokens in files {
        for i in 0..<tokens.count where startsNamed(tokens, i, "class") {
            names[identText(tokens[i + 1])] = true
        }
    }
    var out: [[Token]] = []
    for tokens in files {
        var made: [Token] = []
        var done = 0
        for i in 0..<tokens.count where i >= done && startsNamed(tokens, i, "class") {
            var depth = 0
            var colon = -1
            var end = i + 2
            var changes = false
            while end < tokens.count {
                let t = word(tokens[end])
                if ["where", "{", "}"].contains(t) {
                    break
                }
                depth += t == "<" ? 1 : t == ">" ? -1 : 0
                if t == ":" && depth == 0 && colon < 0 {
                    colon = end
                } else if colon >= 0 && (isPunctToken(tokens[end], "&") || all[identText(tokens[end])] != nil) {
                    changes = true
                }
                end += 1
            }
            if !changes || end == tokens.count {
                continue
            }
            var parts: [[Token]] = [[]]
            var leading = -1
            depth = 0
            for k in colon + 1..<end {
                let t = word(tokens[k])
                depth += t == "<" ? 1 : t == ">" ? -1 : 0
                if depth == 0 && isPunctToken(tokens[k], ",") && leading < 0 {
                    // (A class that is not in the first of them is out of
                    // place.)
                    leading = parts.count
                }
                if depth == 0 && (isPunctToken(tokens[k], "&") || isPunctToken(tokens[k], ",")) {
                    parts.append([])
                    continue
                }
                guard let of = all[identText(tokens[k])], depth == 0, !isPunctToken(tokens[k - 1], ".") else {
                    parts[parts.count - 1].append(tokens[k])
                    continue
                }
                for t in of {
                    if isPunctToken(t, "&") {
                        parts.append([])
                    } else {
                        var x = tokens[k].with(t.tok)
                        x.newlineBefore = false
                        parts[parts.count - 1].append(x)
                    }
                }
            }
            var bases: [[Token]] = []
            var others: [[Token]] = []
            for (n, p) in parts.enumerated() {
                let last = p.last(where: { !identText($0).isEmpty })
                if let t = last, leading < 0 || n < leading, names[identText(t)] != nil {
                    bases.append(p)
                } else {
                    others.append(p)
                }
            }
            var comma = tokens[colon].with(.punct(","))
            comma.newlineBefore = false
            made += Array(tokens[done...colon])
            var first = true
            for p in bases + others {
                if !first {
                    made.append(comma)
                }
                made += p
                first = false
            }
            done = end
        }
        out.append(made + Array(tokens[done...]))
    }
    return out
}

func boundClasses(_ given: [[Token]]) -> [[Token]] {
    let files = spreadCompositions(given)
    var classes: [String: BoundClass] = [:]
    for k in 0..<files.count {
        let tokens = files[k]
        var scopes = NestingScopes()
        for i in 0..<tokens.count {
            let around = scopes.around()
            scopes.see(tokens, i)
            let isGeneric = i + 2 < tokens.count && isPunctToken(tokens[i + 2], "<")
            if startsNamed(tokens, i, "class") && !isGeneric && scopes.generic[around] == nil {
                let name = identText(tokens[i + 1])
                let hidden = "\(name)\(renameMark)0tb\(tokens[i + 1].at)"
                classes[around.isEmpty ? name : "\(around).\(name)"] = BoundClass(file: k, at: i + 1, hidden: hidden)
            }
        }
    }
    if classes.isEmpty || !files.contains(where: { $0.contains { identText($0) == "protocol" } }) {
        return files
    }
    let finder = BoundFinder(classes: classes)
    var found: [[BoundName]] = []
    var used: [String: Bool] = [:]
    for tokens in files {
        let names = finder.names(tokens)
        for n in names {
            used[n.name] = true
        }
        found.append(names)
    }
    if used.isEmpty {
        return files
    }
    var out: [[Token]] = []
    for k in 0..<files.count {
        var tokens: [Token] = []
        var i = 0
        var next = 0
        for n in found[k] {
            if n.first < next {
                continue
            }
            tokens += Array(files[k][i..<n.first])
            var t = files[k][n.first].with(.ident(classes[n.name]!.hidden))
            t.end = files[k][n.last].end
            tokens.append(t)
            i = n.last + 1
            next = i
        }
        tokens += Array(files[k][i...])
        var last: Token? = nil
        if let t = tokens.last, case .eof = t.tok {
            last = tokens.popLast()
        }
        for name in used.keys.sorted() where classes[name]!.file == k {
            let c = classes[name]!
            tokens += boundDeclarations(name, c.hidden, files[k][c.at])
        }
        if let t = last {
            tokens.append(t)
        }
        out.append(tokens)
    }
    return out
}

// The hidden protocol of the class `name`, and its conformance, each with a
// name of its own for the property.
func boundDeclarations(_ name: String, _ hidden: String, _ at: Token) -> [Token] {
    let property = "\(superPrefix)\(at.at)"
    let texts = [
        "protocol X: AnyObject { var \(property): \(name) { get } }",
        "extension \(name): X { nonisolated var \(property): \(name) { return self } }",
    ]
    var out: [Token] = []
    for text in texts {
        var first = true
        for t in quotedTokens(text, at.at, at.end) {
            let tok = identText(t) == "X" ? Tok.ident(hidden) : t.tok
            out.append(like(at, tok, first, true))
            first = false
        }
    }
    return out
}

struct BoundFinder {
    let classes: [String: BoundClass]

    // The class that `names` mean in the type `around`.
    func meant(_ names: [String], _ around: String) -> String {
        let name = names.joined(separator: ".")
        var outer = around.split(separator: ".").map { String($0) }
        while true {
            let full = (outer + [name]).joined(separator: ".")
            if classes[full] != nil {
                return full
            }
            if outer.isEmpty {
                return ""
            }
            _ = outer.popLast()
        }
    }

    // The names of classes among protocols, in order.
    func names(_ tokens: [Token]) -> [BoundName] {
        var found: [Int: BoundName] = [:]
        let constraints = constraintTokens(tokens)
        var scopes = NestingScopes()
        func note(_ at: Int, _ around: String) -> Int {
            let names = dottedNames(tokens, at)
            let last = at + max(2 * names.count - 2, 0)
            let name = names.isEmpty ? "" : meant(names, around)
            if !name.isEmpty {
                found[at] = BoundName(first: at, last: last, name: name)
            }
            return last + 1
        }
        for i in 0..<tokens.count {
            let around = scopes.around()
            scopes.see(tokens, i)
            if startsNamed(tokens, i, "protocol") {
                // What it inherits from, and what `Self` does.
                var body = i
                while body < tokens.count && !isPunctToken(tokens[body], "{") {
                    body += 1
                }
                if body == tokens.count {
                    continue
                }
                var depth = 0
                var after = false
                var k = i + 2
                while k < body {
                    let t = word(tokens[k])
                    if t == "<" {
                        depth += 1
                    } else if t == ">" {
                        depth -= 1
                    } else if t == "where" {
                        after = true
                    } else if depth == 0 && [":", ",", "&"].contains(t) {
                        if !after || t != "," && identText(tokens[k - 1]) == "Self" {
                            _ = note(k + 1, around)
                        }
                    }
                    k += 1
                }
                continue
            }
            let before = i > 0 ? word(tokens[i - 1]) : ""
            if identText(tokens[i]).isEmpty || before == "." || before == "&" || constraints[i] {
                continue
            }
            var end = i + 2 * dottedNames(tokens, i).count - 1
            if end >= tokens.count || !isPunctToken(tokens[end], "&") {
                continue
            }
            _ = note(i, around)
            while end + 1 < tokens.count && isPunctToken(tokens[end], "&") && !identText(tokens[end + 1]).isEmpty {
                end = note(end + 1, around)
            }
        }
        return found.keys.sorted().map { found[$0]! }
    }

    // Which tokens are in constraints or say what a type inherits from,
    // where a class is fine.
    func constraintTokens(_ tokens: [Token]) -> [Bool] {
        var out = [Bool](repeating: false, count: tokens.count)
        for i in 0..<tokens.count {
            let w = word(tokens[i])
            let isType = ["struct", "enum", "class", "actor"].contains(w)
            let open = w == "init" || w == "subscript" ? i + 1 : w == "func" || isType ? i + 2 : tokens.count
            var to = -1
            if open < tokens.count && isPunctToken(tokens[open], "<") {
                var depth = 0
                var k = open
                while k < tokens.count {
                    let t = word(tokens[k])
                    depth += t == "<" ? 1 : t == ">" ? -1 : 0
                    if t == "{" || t == ">" && depth == 0 {
                        to = k
                        break
                    }
                    k += 1
                }
            } else if w == "where" {
                var k = i
                while k < tokens.count && !isPunctToken(tokens[k], "{") && !(k > i && tokens[k].newlineBefore) {
                    k += 1
                }
                to = k
            }
            if (isType || w == "extension" || w == "associatedtype") && i + 1 < tokens.count
                && !identText(tokens[i + 1]).isEmpty
            {
                var k = i
                while k < tokens.count && !isPunctToken(tokens[k], "{") && !isPunctToken(tokens[k], "}")
                    && !(w == "associatedtype" && k > i && tokens[k].newlineBefore)
                {
                    k += 1
                }
                to = max(to, k)
            }
            if to < 0 && (w == "some" || w == "extension") {
                to = i + 2
            }
            if to >= i {
                for k in i...min(to, tokens.count - 1) {
                    out[k] = true
                }
            }
        }
        return out
    }
}
