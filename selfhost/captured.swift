// Generic functions in other functions that use the variables around them,
// ported from src/captured.rs. Such a function moves to the top level (see
// localtypes.swift); here it gets what it uses as parameters, before its
// own, and its calls pass them:
//
//     func open<S: Shape>(_ s: S) { out.append(s.name + end) }
//     open(x)
//     // open<__Of_end, __Of_out, S: Shape>(_ end: __Of_end, _ out: inout __Of_out, _ s: S)
//     // open(end, &out, x)

// Such a function.
struct MovedFunction {
    // Its place in the list of local types.
    let local: Int
    // Its name from now on.
    let real: String
    // The variables around it that can change.
    var vars: [String] = []
    // What its own code declares, and whether that is complete.
    var own: [String] = []
    var closed = false
    // The type whose method it is in, and that one's members.
    var owner = ""
    var members: [String: Bool] = [:]
    // What it gets, in order.
    var uses: [String] = []
}

// What the names of the types of these parameters start with.
let capturedType = "__Of_"
// The name of `self` in such a function.
let capturedSelf = "__owner"

// The name at `i`, if that is no member and no label.
func plainName(_ tokens: [Token], _ i: Int) -> String {
    var name = ""
    switch tokens[i].tok {
    case .ident(let n):
        name = n
    case .punct(let p):
        if p == "self" {
            name = p
        }
    default:
        break
    }
    if name.isEmpty || i == 0 {
        return name
    }
    if isPunctToken(tokens[i - 1], ".") {
        return ""
    }
    let label = i + 1 < tokens.count && isPunctToken(tokens[i + 1], ":")
    return label && (isPunctToken(tokens[i - 1], "(") || isPunctToken(tokens[i - 1], ",")) ? "" : name
}

// Adds the names in `tokens`, where those start in `from..<to`.
func plainNames(_ tokens: [Token], _ from: Int, _ to: Int, _ found: inout [String: Bool]) {
    for i in 0..<tokens.count where tokens[i].at >= from && tokens[i].at < to {
        let n = plainName(tokens, i)
        if !n.isEmpty {
            found[n] = true
        }
        if case .str(let parts) = tokens[i].tok {
            for case .interp(let inner) in parts {
                plainNames(inner, 0, Int.max, &found)
            }
        }
    }
}

// The names of the parameters of the function that is declared in
// `from..<to`.
func ownParameters(_ tokens: [Token], _ from: Int, _ to: Int) -> [String] {
    var out: [String] = []
    var open = 0
    while open < tokens.count && (tokens[open].at < from || !isPunctToken(tokens[open], "(")) {
        open += 1
    }
    guard open < tokens.count, tokens[open].at < to else { return out }
    let end = closingBracket(tokens, open)
    guard end > open + 1 else { return out }
    for list in splitTokens(Array(tokens[(open + 1)..<end])) {
        var k = 0
        while k < list.count && !isPunctToken(list[k], ":") {
            k += 1
        }
        if k > 0 && k < list.count {
            out.append(identText(list[k - 1]))
        }
    }
    return out
}

// Whether the function `real` is used other than by calling it.
func isUsedAsValue(_ tokens: [Token], _ real: String) -> Bool {
    for i in 0..<tokens.count {
        switch tokens[i].tok {
        case .ident(let n):
            if n != real {
                continue
            }
            guard i + 1 < tokens.count else {
                return true
            }
            let next = tokens[i + 1]
            if isPunctToken(next, "(") || isPunctToken(next, "{") {
                continue
            }
            if !isPunctToken(next, "<") || i == 0 || !isPunctToken(tokens[i - 1], "func") {
                return true
            }
        case .str(let parts):
            for case .interp(let inner) in parts where isUsedAsValue(inner, real) {
                return true
            }
        default:
            break
        }
    }
    return false
}

// Rewrites tokens for the functions in `moved`.
struct CapturePasser {
    var locals: [LocalType]
    var moved: [MovedFunction]

    // Finds what each function needs.
    mutating func find(_ tokens: [Token]) {
        var code: [[String: Bool]] = []
        for k in 0..<moved.count {
            let m = moved[k]
            let l = locals[m.local]
            var names: [String: Bool] = [:]
            plainNames(tokens, l.at, l.end, &names)
            for p in ownParameters(tokens, l.at, l.end) {
                names[p] = nil
            }
            code.append(names)
            if moved.filter({ $0.real == m.real }).count > 1 || isUsedAsValue(tokens, m.real) {
                continue
            }
            var uses: [String] = []
            for o in l.names where names[o.name] != nil && !uses.contains(o.name) {
                if !l.names.contains(where: { $0.name == o.name && $0.isFunc }) {
                    uses.append(o.name)
                }
            }
            // (`items` is `self.items`.)
            let implied = names.keys.contains { n in m.members[n] != nil && !l.names.contains { $0.name == n } }
            if implied && !uses.contains("self") && l.names.contains(where: { $0.name == "self" }) {
                uses.append("self")
            }
            moved[k].uses = uses.sorted()
        }
        // What the ones that they call need, they need too.
        var more = true
        while more {
            more = false
            for i in 0..<moved.count {
                for j in 0..<moved.count where i != j && code[i][moved[j].real] != nil {
                    let missing = moved[j].uses.filter { !moved[i].uses.contains($0) }
                    if !missing.isEmpty {
                        moved[i].uses = (moved[i].uses + missing).sorted()
                        more = true
                    }
                }
            }
        }
    }

    // The function whose code `place` is in, if that gets `self`.
    func owner(_ place: Int) -> MovedFunction? {
        for m in moved where m.uses.contains("self") && locals[m.local].at <= place && place < locals[m.local].end {
            return m
        }
        return nil
    }

    // `self.` before the names of members, and another name for `self`.
    func withSelf(_ tokens: [Token], _ inside: MovedFunction?) -> [Token] {
        var out: [Token] = []
        for i in 0..<tokens.count {
            let t = tokens[i]
            guard let m = inside ?? owner(t.at) else {
                out.append(t)
                continue
            }
            if case .str(let parts) = t.tok {
                var changed: [Part] = []
                for p in parts {
                    if case .interp(let inner) = p {
                        changed.append(.interp(withSelf(inner, m)))
                    } else {
                        changed.append(p)
                    }
                }
                out.append(t.with(.str(changed)))
                continue
            }
            let n = plainName(tokens, i)
            if n == "self" {
                out.append(t.with(.ident(capturedSelf)))
            } else if !n.isEmpty && m.members[n] != nil && !locals[m.local].names.contains(where: { $0.name == n }) {
                out.append(t.with(.ident(capturedSelf)))
                out.append(Token(tok: .punct("."), newlineBefore: false, spaceBefore: false, at: t.at, end: t.end))
                out.append(Token(tok: t.tok, newlineBefore: false, spaceBefore: false, at: t.at, end: t.end))
            } else {
                out.append(t)
            }
        }
        return out
    }

    // `tokens` with the parameters of the function `m` and the arguments of
    // its calls. (`inside`: in the text of a function that gets `self`.)
    func rewritten(_ tokens: [Token], _ m: MovedFunction, _ inside: Bool) -> [Token] {
        var out: [Token] = []
        var i = 0
        while i < tokens.count {
            let t = tokens[i]
            i += 1
            if case .str(let parts) = t.tok {
                var changed: [Part] = []
                for p in parts {
                    if case .interp(let inner) = p {
                        changed.append(.interp(rewritten(inner, m, inside || owner(t.at) != nil)))
                    } else {
                        changed.append(p)
                    }
                }
                out.append(t.with(.str(changed)))
                continue
            }
            let declared = isPunctToken(out.last ?? t, "func")
            out.append(t)
            guard case .ident(let n) = t.tok, n == m.real else {
                continue
            }
            func new(_ tok: Tok, _ space: Bool = false) -> Token {
                return Token(tok: tok, newlineBefore: false, spaceBefore: space, at: t.at, end: t.end)
            }
            func name(_ n: String) -> Token {
                if n != "self" {
                    return new(.ident(n))
                }
                return new(declared || inside || owner(t.at) != nil ? .ident(capturedSelf) : .punct("self"))
            }
            var added: [Token] = []
            for n in m.uses {
                if !added.isEmpty {
                    added.append(new(.punct(",")))
                }
                let changes = m.vars.contains(n)
                if declared {
                    added += [new(.punct("_")), name(n), new(.punct(":"))]
                    if changes {
                        added.append(new(.ident("inout")))
                    }
                    added.append(new(.ident(capturedType + n)))
                } else {
                    if changes {
                        added.append(new(.punct("&"), true))
                    }
                    added.append(name(n))
                }
            }
            if declared {
                // `<S: Shape>`
                let generic = i < tokens.count && isPunctToken(tokens[i], "<")
                out.append(generic ? tokens[i] : new(.punct("<")))
                for (k, n) in m.uses.enumerated() {
                    if k > 0 {
                        out.append(new(.punct(",")))
                    }
                    out.append(new(.ident(capturedType + n)))
                }
                if generic {
                    out.append(new(.punct(",")))
                    i += 1
                    var depth = 1
                    while depth > 0 && i < tokens.count {
                        if isPunctToken(tokens[i], "<") {
                            depth += 1
                        } else if isPunctToken(tokens[i], ">") {
                            depth -= 1
                        }
                        out.append(tokens[i])
                        i += 1
                    }
                } else {
                    out.append(new(.punct(">")))
                }
            }
            if i < tokens.count && isPunctToken(tokens[i], "(") {
                out.append(tokens[i])
                i += 1
                out += added
                if i < tokens.count && !isPunctToken(tokens[i], ")") {
                    out.append(new(.punct(",")))
                }
            } else {
                out.append(new(.punct("(")))
                out += added
                out.append(new(.punct(")")))
            }
        }
        return out
    }

    // Gives the functions what they use, as far as that is possible; what
    // is left in the `names` of `locals` is reported where it is used.
    mutating func pass(_ tokens: [Token]) -> [Token] {
        find(tokens)
        var out = tokens
        if moved.contains(where: { $0.uses.contains("self") }) {
            out = withSelf(out, nil)
        }
        for m in moved where !m.uses.isEmpty {
            locals[m.local].names = locals[m.local].names.filter { !m.uses.contains($0.name) }
            out = rewritten(out, m, false)
        }
        return out
    }
}
