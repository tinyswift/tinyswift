// Types declared inside functions, ported from src/local_types.rs. Before
// parsing, each gets a name of its own, `Name<mark>0t<place>`, where its
// block names it; the parser then moves its declaration to the top level.
// (As with other marks, messages and output leave it out.) What such a type
// may not use is noted here: the variables around it, and the parameters of
// a generic function. A generic function in another one that is not generic
// is moved the same way.

// Separates a renamed declaration's name from its module, or from what
// else tells it apart.
let renameMark: Character = "\u{E000}"

func isMarked(_ text: String) -> Bool {
    return text.contains(renameMark)
}

// Whether a declaration was renamed here (and not by its module).
func isLocalName(_ text: String) -> Bool {
    return text.contains("\(renameMark)0t")
}

func isNameCharacter(_ c: Character) -> Bool {
    return c.isLetter || c.isNumber || c == "_"
}

// `text` without the modules in renamed declarations' names.
func plain(_ text: String) -> String {
    if !isMarked(text) {
        return text
    }
    var out = ""
    var skipping = false
    for c in text {
        skipping = c == renameMark || (skipping && isNameCharacter(c))
        if !skipping {
            out.append(c)
        }
    }
    return out
}

// A variable or function that is declared around a type.
struct OuterName {
    let name: String
    let isFunc: Bool
}

// A type declared inside a function.
struct LocalType {
    // `struct`, `enum`, ...
    let kind: String
    // Where its name starts, and its body ends.
    let at: Int
    var end: Int
    // What is local around it.
    var names: [OuterName] = []
}

// What is known of an open `{`.
struct OpenBrace {
    let open: Int
    // Whether the members of a type follow, not statements.
    let members: Bool
    // Of a function, how messages name it. Others are parts of the code or
    // closures.
    let function: String
    // Whether it depends on generic parameters.
    let isGeneric: Bool
    // What it declares.
    var names: [OuterName]
    // The local type that it is the body of, or -1.
    let local: Int
    // The ones of `names` that can change.
    var vars: [String] = []
    // The type whose members they are, and whether it is a struct or an
    // enum.
    var owner = ""
    var isValue = false
}

// A block's type.
struct FoundType {
    let name: String
    let real: String
    // The block's tokens.
    let from: Int
    var to: Int
}

// A function's name and labels, whether one of its parameters is a
// `some P`, and their names.
struct Heading {
    var text: String
    var isGeneric = false
    var names: [OuterName] = []
    // Of a generic function in a block.
    var local = -1
}

extension Token {
    // The token with another meaning.
    func with(_ tok: Tok) -> Token {
        var t = Token(tok: tok, newlineBefore: newlineBefore, spaceBefore: spaceBefore, at: at, end: end)
        t.mainActor = mainActor
        return t
    }
}

let bodyModifiers = ["final", "private", "fileprivate", "internal", "public", "nonisolated"]

// Finds the types that the functions of a file declare.
struct LocalTypeFinder {
    var tokens: [Token]
    // The types that depend on generic parameters, or on `Self`.
    let generic: [String: Bool]
    var braces: [OpenBrace] = []
    var found: [FoundType] = []
    var locals: [LocalType] = []
    // The `func` or `init` whose `{` may come next, and the variables that
    // the next `{` declares.
    var function: Heading? = nil
    var names: [OuterName] = []
    var vars: [String] = []
    // The generic functions that move, and the members of types.
    var moved: [MovedFunction] = []
    var declared: [String: [String]] = [:]
    // In the header of a statement, as in `if let x = y {`.
    var header = false

    init(_ tokens: [Token], _ generic: [String: Bool]) {
        self.tokens = tokens
        self.generic = generic
    }

    func word(_ i: Int) -> String {
        if i < tokens.count, case .ident(let n) = tokens[i].tok, !n.hasPrefix("@"), !n.hasPrefix("$") {
            return n
        }
        return ""
    }

    func isPunct(_ i: Int, _ text: String) -> Bool {
        return i < tokens.count && isPunctToken(tokens[i], text)
    }

    // Whether a declaration can start at `i`.
    func isFirst(_ i: Int) -> Bool {
        if i == 0 || tokens[i].newlineBefore {
            return true
        }
        switch tokens[i - 1].tok {
        case .punct(let p):
            return p == "{" || p == "}" || p == ";" || p == ")" || p == ":"
        case .ident(let n):
            return n.hasPrefix("@") || bodyModifiers.contains(n)
        default:
            return false
        }
    }

    // The keyword of the type (or extension) whose declaration starts at
    // `i`.
    func typeKeyword(_ i: Int) -> String {
        switch tokens[i].tok {
        case .punct(let p):
            if (p == "struct" || p == "enum") && !(i > 0 && isPunct(i - 1, ".")) && !word(i + 1).isEmpty {
                return p
            }
        case .ident(let n):
            if n == "class" || n == "actor" || n == "protocol" || n == "extension" || n == "typealias" {
                return !(i > 0 && isPunct(i - 1, ".")) && !word(i + 1).isEmpty && isFirst(i) ? n : ""
            }
        default:
            break
        }
        return ""
    }

    // `f(_:to:)`, for the function whose parameters start at `from`.
    func heading(_ name: String, _ from: Int) -> Heading {
        var i = from
        var angles = 0
        while i < tokens.count && (!isPunct(i, "(") || angles > 0) {
            if isPunct(i, "<") {
                angles += 1
            } else if isPunct(i, ">") {
                angles -= 1
            }
            i += 1
        }
        var out = Heading(text: name + "(")
        out.isGeneric = isPunct(from, "<")
        var depth = 0
        while i < tokens.count {
            if isPunct(i, "(") || isPunct(i, "[") {
                depth += 1
            } else if isPunct(i, ")") || isPunct(i, "]") {
                depth -= 1
            } else if word(i) == "some" {
                out.isGeneric = true
            }
            if depth == 0 {
                break
            }
            if depth == 1 && (isPunct(i, "(") || isPunct(i, ",")) && !isPunct(i + 1, ")") {
                // `name:`, `label name:` or `_ name:`
                let label = word(i + 1)
                out.text += (label.isEmpty ? "_" : label) + ":"
                let name = word(isPunct(i + 2, ":") ? i + 1 : i + 2)
                if !name.isEmpty {
                    out.names.append(OuterName(name: name, isFunc: false))
                }
            }
            i += 1
        }
        out.text += ")"
        return out
    }

    // The parameters of the closure that starts at `i`: `{ a, b in`,
    // `{ (a: Int) in`.
    func closureParams(_ i: Int) -> [OuterName] {
        var out: [OuterName] = []
        for k in i + 1..<tokens.count {
            switch tokens[k].tok {
            case .ident(let n):
                if tokens[k].newlineBefore && !out.isEmpty {
                    return []
                }
                out.append(OuterName(name: n, isFunc: false))
            case .punct(let p):
                if p == "in" {
                    return out
                }
                if ["{", "}", ";", "let", "var", "for", "=", "case"].contains(p) {
                    return []
                }
            case .eof:
                return []
            default:
                break
            }
        }
        return []
    }

    // The error of the type `name`, declared in generic code.
    func notInGeneric(_ kind: String, _ name: String, _ place: Int) -> ParseError {
        let function = braces.last!.function
        var text = "type '\(name)' cannot be nested in generic function '\(function)'"
        if kind == "typealias" {
            text = "type aliases in generic functions are not supported yet"
        } else if kind == "protocol" {
            text = "protocol '\(name)' cannot be nested in a generic context"
        } else if function.isEmpty {
            text = "type '\(name)' cannot be nested in closure in generic context"
        }
        return ParseError(message: text, at: place)
    }

    mutating func run() throws {
        // What the next `{` starts: a type's members, those of a generic
        // type, of a local one.
        var members = false
        var ofGeneric = false
        var local = -1
        var owner = ""
        var isValue = false
        for i in 0..<tokens.count {
            let kind = typeKeyword(i)
            if !kind.isEmpty {
                let name = word(i + 1)
                let place = tokens[i + 1].at
                var type = -1
                if let block = braces.last, !block.members, kind != "extension" {
                    if braces.contains(where: { $0.isGeneric }) {
                        throw notInGeneric(kind, name, place)
                    }
                    // (The type checker reports a second one.)
                    var real = "\(name)\(renameMark)0t\(place)"
                    for f in found where f.from == block.open && f.name == name {
                        real = f.real
                    }
                    found.append(FoundType(name: name, real: real, from: block.open, to: tokens.count))
                    if kind != "typealias" {
                        type = locals.count
                        locals.append(LocalType(kind: kind, at: place, end: place))
                    }
                }
                if kind != "typealias" {
                    members = true
                    ofGeneric = kind == "extension" ? generic[name] != nil : kind == "protocol" || isPunct(i + 2, "<")
                    local = type
                    owner = name
                    isValue = kind == "struct" || kind == "enum"
                }
                continue
            }
            guard case .punct(let p) = tokens[i].tok else {
                continue
            }
            switch p {
            case "{":
                if !members && function == nil && !header {
                    names += closureParams(i)
                }
                let isGeneric = (members && ofGeneric) || function?.isGeneric == true
                braces.append(OpenBrace(
                    open: i, members: members, function: function?.text ?? "", isGeneric: isGeneric, names: names,
                    local: members ? local : function?.local ?? -1, vars: vars, owner: owner, isValue: isValue))
                members = false
                owner = ""
                isValue = false
                vars = []
                function = nil
                names = []
                header = false
            case "}":
                function = nil
                names = []
                vars = []
                header = false
                if let b = braces.popLast() {
                    close(b, i)
                }
            case "func", "init":
                let isFunc = p == "func"
                if i + 1 >= tokens.count || (!isFunc && braces.last?.members != true) {
                    continue
                }
                var name = "init"
                if isFunc {
                    name = word(i + 1).isEmpty ? "operator" : word(i + 1)
                }
                var h = heading(name, isFunc ? i + 2 : i + 1)
                if let b = braces.last, !b.members, h.isGeneric, !braces.contains(where: { $0.isGeneric }) {
                    let place = tokens[i + 1].at
                    // (Two of one name are overloads.)
                    var real = "\(name)\(renameMark)0t\(place)"
                    for f in found where f.from == b.open && f.name == name {
                        real = f.real
                    }
                    found.append(FoundType(name: name, real: real, from: b.open, to: tokens.count))
                    h.local = locals.count
                    moved.append(MovedFunction(local: locals.count, real: real))
                    let method = braces.contains(where: { $0.members })
                    locals.append(LocalType(
                        kind: "func", at: place, end: place, names: method ? [OuterName(name: "self", isFunc: false)] : []))
                } else if !braces.isEmpty {
                    braces[braces.count - 1].names.append(OuterName(name: name, isFunc: true))
                }
                function = h
                names = h.names
                vars = inoutParams(i)
                if changesSelf(i) {
                    vars.append("self")
                }
            case ";":
                // (A requirement of a protocol has no body.)
                function = nil
                header = false
            case "if", "while", "for":
                header = true
                if p == "for" && !word(i + 1).isEmpty {
                    names.append(OuterName(name: word(i + 1), isFunc: false))
                }
            case "guard":
                header = false
            case "let", "var":
                declare(i)
            default:
                break
            }
        }
    }

    // The variables of the `let` or `var` at `i`.
    mutating func declare(_ i: Int) {
        var list: [OuterName] = []
        if isPunct(i + 1, "(") {
            var k = i + 2
            while k < tokens.count && !isPunct(k, ")") {
                if !word(k).isEmpty {
                    list.append(OuterName(name: word(k), isFunc: false))
                }
                k += 1
            }
        }
        if !word(i + 1).isEmpty {
            list.append(OuterName(name: word(i + 1), isFunc: false))
        }
        let changing = isPunct(i, "var") ? list.map { $0.name } : []
        if header {
            names += list
            vars += changing
        } else if !braces.isEmpty {
            braces[braces.count - 1].names += list
            braces[braces.count - 1].vars += changing
        }
    }

    // The `inout` parameters of the function at `i`.
    func inoutParams(_ i: Int) -> [String] {
        var out: [String] = []
        var k = i + 3
        while k < tokens.count && !isPunct(k, "{") {
            if word(k) == "inout" && isPunct(k - 1, ":") && !word(k - 2).isEmpty {
                out.append(word(k - 2))
            }
            k += 1
        }
        return out
    }

    // Whether the method or initializer at `i` can change `self`.
    func changesSelf(_ i: Int) -> Bool {
        guard let b = braces.last, b.members else {
            return false
        }
        if isPunct(i, "init") && b.isValue {
            return true
        }
        var k = i - 1
        while k >= 0 && k >= i - 4 {
            if isPunct(k, "mutating") {
                return true
            }
            if word(k).isEmpty {
                return false
            }
            k -= 1
        }
        return false
    }

    // What is known of the functions that move, where `b` ends.
    mutating func note(_ b: OpenBrace) {
        let from = tokens[b.open].at
        for k in 0..<moved.count {
            if locals[moved[k].local].at < from {
                // (A block in its body, or that.)
                if !moved[k].closed && !b.members {
                    moved[k].own += b.names.map { $0.name }
                }
                if b.local == moved[k].local {
                    moved[k].closed = true
                }
            } else if !b.members {
                moved[k].vars += b.vars
            } else if moved[k].owner.isEmpty {
                moved[k].owner = b.owner
            }
        }
        if b.members {
            declared[b.owner, default: []] += b.names.map { $0.name }
        }
    }

    // `b` ends at token `i`.
    mutating func close(_ b: OpenBrace, _ i: Int) {
        for k in 0..<found.count where found[k].from == b.open {
            found[k].to = i
        }
        // The types in it, and in the blocks in it, cannot use what it
        // declares.
        if !b.members {
            let from = tokens[b.open].at
            for k in 0..<locals.count where locals[k].at > from {
                locals[k].names += b.names
            }
        }
        note(b)
        if b.local >= 0 {
            locals[b.local].end = tokens[i].end
        }
    }
}

// Makes `name` be `real` in some of `tokens`, but for members and labels.
func renameType(_ tokens: inout [Token], _ from: Int, _ to: Int, _ name: String, _ real: String) {
    // Whether each open bracket is a `(`.
    var open: [Bool] = []
    for i in from..<to {
        switch tokens[i].tok {
        case .punct(let p):
            if p == "(" || p == "[" {
                open.append(p == "(")
            } else if p == ")" || p == "]" {
                _ = open.popLast()
            }
        case .ident(let n):
            if n != name || (i > from && isPunctToken(tokens[i - 1], ".")) {
                continue
            }
            if open.last == true && i + 1 < to && isPunctToken(tokens[i + 1], ":")
                && (isPunctToken(tokens[i - 1], "(") || isPunctToken(tokens[i - 1], ","))
            {
                continue
            }
            tokens[i] = tokens[i].with(.ident(real))
        case .str(let parts):
            var changed: [Part] = []
            for p in parts {
                if case .interp(var inner) = p {
                    renameType(&inner, 0, inner.count, name, real)
                    changed.append(.interp(inner))
                } else {
                    changed.append(p)
                }
            }
            tokens[i] = tokens[i].with(.str(changed))
        default:
            break
        }
    }
}

// Gives the types declared inside functions names of their own.
func renameLocalTypes(_ files: [[Token]]) throws -> ([[Token]], [LocalType]) {
    var generic: [String: Bool] = [:]
    for n in ["Array", "Dictionary", "Optional", "Set", "Sequence", "Comparable", "Equatable"] {
        generic[n] = true
    }
    for tokens in files {
        let finder = LocalTypeFinder(tokens, [:])
        for i in 0..<tokens.count {
            let kind = finder.typeKeyword(i)
            if kind == "protocol" || (!kind.isEmpty && finder.isPunct(i + 2, "<")) {
                generic[finder.word(i + 1)] = true
            }
        }
    }
    var out: [[Token]] = []
    var locals: [LocalType] = []
    for tokens in files {
        var finder = LocalTypeFinder(tokens, generic)
        try finder.run()
        var renamed = tokens
        // The innermost blocks first.
        for f in finder.found.sorted(by: { $0.from > $1.from }) {
            renameType(&renamed, f.from, f.to, f.name, f.real)
        }
        if finder.moved.isEmpty {
            out.append(renamed)
            locals += finder.locals
            continue
        }
        for k in 0..<finder.moved.count {
            for n in finder.declared[finder.moved[k].owner] ?? [] where !finder.moved[k].own.contains(n) {
                finder.moved[k].members[n] = true
            }
        }
        var passer = CapturePasser(locals: finder.locals, moved: finder.moved)
        out.append(passer.pass(renamed))
        locals += passer.locals
    }
    return (out, locals)
}
