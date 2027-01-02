// Operators that the program declares: `infix operator +++ : MyGroup`.
//
// The lexer has to know them, for `+++` is three tokens otherwise, so it
// looks for their declarations first (`DeclaredOperators`).
// `resolveOperators` then reads the declarations and drops them. An
// operator is a function of that name; a unary one is named `prefix -` or
// `postfix ++`, which no other function can be. As src/operators.rs.

struct PrecedenceGroup {
    let name: String
    // "left", "right" or "none".
    let assoc: String
    // Its place among the groups: it binds tighter than those below. Two
    // groups may be unrelated, whatever their numbers.
    let level: Int
    // The groups it binds tighter than.
    var above: [Int]
}

// The group of a declaration, before the ones it names are looked up.
struct GroupDecl {
    let name: String
    let at: Int
    var assoc = "none"
    var higher: [(String, Int)] = []
    var lower: [(String, Int)] = []
}

// A `typealias`. Some stand for their text wherever they are used: generic
// ones (`typealias Pair<T> = (T, T)`) and those for several protocols
// (`typealias Both = P & Q`).
struct TypeMacro {
    let several: Bool
    let params: [String]
    // What follows the `=`.
    let body: [Token]
    // It stands for a generic type in a generic type: `Outer.Inner<A, B>`,
    // with the parameters of both, for `Inner<B>` inside `Outer<A>`.
    var nested = false
    // The type that it is a member of (or empty), with the names of that
    // type's parameters and of the types in it.
    var owner = ""
    var outer: [String] = []
    var members: [String] = []
}

// The types around a token, while `findAliases` looks for aliases.
struct TypeScopes {
    // The type that each open brace is of, or nothing.
    var open: [String] = []
    // The type whose brace comes next.
    var next = ""
    var params: [String: [String]] = [:]
    var members: [String: [String]] = [:]
    // Generic types in generic types: name, type around it, parameters.
    var nested: [(String, String, [String])] = []
    // The protocols and superclasses of types.
    var parents: [(String, [String])] = []

    mutating func see(_ tokens: [Token], _ i: Int) {
        var word = ""
        switch tokens[i].tok {
        case .punct("{"):
            open.append(next)
            next = ""
            return
        case .punct("}"):
            _ = open.popLast()
            return
        case .punct(let p):
            word = p
        case .ident(let n):
            word = n
        default:
            return
        }
        let isType = ["struct", "enum", "class", "actor", "protocol", "extension"].contains(word)
        guard isType || word == "typealias" || word == "associatedtype", i + 1 < tokens.count,
            case .ident(let name) = tokens[i + 1].tok
        else {
            return
        }
        let around = open.last ?? ""
        if !around.isEmpty && word != "extension" {
            members[around, default: []].append(name)
        }
        if !isType {
            return
        }
        var full = around.isEmpty ? name : around + "." + name
        var at = i + 2
        if word == "extension" {
            full = name
            while at + 1 < tokens.count, isPunctToken(tokens[at], in: ["."]), case .ident(let n) = tokens[at + 1].tok {
                full += "." + n
                at += 2
            }
        } else {
            let own = genericNames(tokens, &at)
            let outer = params[around] ?? []
            if !own.isEmpty && !outer.isEmpty {
                nested.append((full, around, own))
            }
            params[full] = outer + own
        }
        if at < tokens.count && isPunctToken(tokens[at], in: [":"]) {
            var all: [String] = []
            while at < tokens.count && !isPunctToken(tokens[at], in: ["{", "where"]) {
                if case .ident(let n) = tokens[at].tok {
                    all.append(n)
                }
                at += 1
            }
            parents.append((full, all))
        }
        next = full
    }
}

// The names in the list `<T: P, U>` that starts at `at`, if one does.
func genericNames(_ tokens: [Token], _ at: inout Int) -> [String] {
    var names: [String] = []
    var depth = 0
    while at < tokens.count && (depth > 0 || isPunctToken(tokens[at], in: ["<"])) {
        if isPunctToken(tokens[at], in: ["<"]) {
            depth += 1
        } else if isPunctToken(tokens[at], in: [">"]) {
            depth -= 1
        } else if depth == 1, case .ident(let n) = tokens[at].tok, isPunctToken(tokens[at - 1], in: ["<", ","]) {
            names.append(n)
        }
        at += 1
        if depth == 0 {
            break
        }
    }
    return names
}

func isPunctToken(_ t: Token, in all: [String]) -> Bool {
    if case .punct(let p) = t.tok {
        return all.contains(p)
    }
    return false
}

// The precedence groups, and which one each declared operator is in.
struct OperatorTable {
    // How far apart Swift's own groups are, which leaves room between them.
    static let step = 65536
    // The group of operators declared without one.
    static let byDefault = 11

    var groups: [PrecedenceGroup] = []
    var operators: [String: Int] = libraryOperators
    // The types declared inside functions, of all files.
    var localTypes: [LocalType] = []
    // What `@available(*, unavailable)` declares, in all files.
    var unavailable = UnavailableNames()
    // Where the first `Any` is.
    var any = noPlace
    // The property wrappers, by name.
    var wrappers: [String: Wrapper] = [:]
    // The result builders and what they are for.
    var builders = BuilderTable()
    // The associated types that protocols name in their headers, which are
    // looked for in all files, too: what `P<Int>` is about.
    var primary: [String: [String]] = [
        "RawRepresentable": ["RawValue"], "Identifiable": ["ID"], "Strideable": ["Stride"], "SetAlgebra": ["Element"], "Sequence": ["Element"], "IteratorProtocol": ["Element"], "AsyncSequence": ["Element", "Failure"],
        "AsyncIteratorProtocol": ["Element", "Failure"], "RangeExpression": ["Bound"]]

    // The `typealias` declarations at the top level.
    var typeMacros: [String: TypeMacro] = [:]
    var severalAliases = false

    init() {
        for p in collectionProtocols {
            primary[p] = ["Element"]
        }
        let standard = [
            ("Assignment", "right"), ("Ternary", "right"), ("LogicalDisjunction", "left"),
            ("LogicalConjunction", "left"), ("Comparison", "none"), ("NilCoalescing", "right"), ("Casting", "none"),
            ("RangeFormation", "none"), ("Addition", "left"), ("Multiplication", "left"), ("BitwiseShift", "none"),
        ]
        for (name, assoc) in standard {
            let i = groups.count
            let above = Array(0..<i)
            let level = (i + 1) * OperatorTable.step
            groups.append(PrecedenceGroup(name: name + "Precedence", assoc: assoc, level: level, above: above))
        }
        let level = 2 * OperatorTable.step + OperatorTable.step / 2
        groups.append(PrecedenceGroup(name: "DefaultPrecedence", assoc: "none", level: level, above: [0, 1]))
    }

    // Notes `protocol P<A, B>` in `tokens`.
    mutating func findPrimary(_ tokens: [Token]) {
        func name(_ i: Int) -> String {
            if i < tokens.count, case .ident(let n) = tokens[i].tok {
                return n
            }
            return ""
        }
        func isPunct(_ i: Int, _ text: String) -> Bool {
            if i < tokens.count, case .punct(let p) = tokens[i].tok {
                return p == text
            }
            return false
        }
        for i in 0..<tokens.count where name(i) == "protocol" && !name(i + 1).isEmpty {
            var all: [String] = []
            var at = i + 3
            while isPunct(i + 2, "<") && !name(at).isEmpty {
                all.append(name(at))
                if !isPunct(at + 1, ",") {
                    break
                }
                at += 2
            }
            primary[name(i + 1)] = all
        }
    }

    // Notes the type aliases at the top level of `tokens`, and the generic
    // ones in types, which `Outer.Name` names.
    mutating func findAliases(_ tokens: [Token]) {
        func name(_ i: Int) -> String {
            if i < tokens.count, case .ident(let n) = tokens[i].tok {
                return n
            }
            return ""
        }
        func isPunct(_ i: Int, _ text: String) -> Bool {
            return i < tokens.count && isPunctToken(tokens[i], in: [text])
        }
        var scopes = TypeScopes()
        for i in 0..<tokens.count {
            scopes.see(tokens, i)
            if name(i) != "typealias" || name(i + 1).isEmpty {
                continue
            }
            var at = i + 2
            let params = genericNames(tokens, &at)
            var owner = ""
            if let o = scopes.open.last, !isMarked(name(i + 1)) {
                if o.isEmpty || params.isEmpty {
                    continue
                }
                owner = o
            }
            if isPunct(at, "=") {
                let body = aliasBody(tokens, at + 1)
                let marks = [".", "&", "<", ">", ","]
                // (`typealias Ints = Store<Int>`, a protocol too.)
                var known = false
                if body.count > 1, case .ident(let p) = body[0].tok, primary[p] != nil {
                    known = isPunctToken(body[1], in: ["<"])
                }
                let several = known || body.contains { isPunctToken($0, in: ["&"]) }
                    && body.allSatisfy { isPunctToken($0, in: marks) || isNameToken($0) }
                severalAliases = severalAliases || several && owner.isEmpty
                let last = tokens[tokens.count - 1]
                let end = Token(tok: .eof, newlineBefore: true, spaceBefore: true, at: last.at, end: last.end)
                let full = owner.isEmpty ? name(i + 1) : owner + "." + name(i + 1)
                typeMacros[full] = TypeMacro(
                    several: several && owner.isEmpty, params: params, body: body + [end], owner: owner)
            }
        }
        for (name, owner, params) in scopes.nested {
            typeMacros[name] = TypeMacro(several: false, params: params, body: [], nested: true, owner: owner)
        }
        for (name, given) in typeMacros where !given.owner.isEmpty {
            var m = given
            m.outer = scopes.params[m.owner] ?? []
            m.members = scopes.members[m.owner] ?? []
            typeMacros[name] = m
        }
        // Types have those of what they inherit from.
        var changed = typeMacros.contains { !$0.value.owner.isEmpty }
        while changed {
            changed = false
            for (child, parents) in scopes.parents {
                for (name, given) in typeMacros where !given.owner.isEmpty {
                    guard let parts = splitLastDot(name), parts[0] != child, parents.contains(parts[0]),
                        typeMacros[child + "." + parts[1]] == nil
                    else {
                        continue
                    }
                    var m = given
                    m.owner = child
                    m.outer = []
                    typeMacros[child + "." + parts[1]] = m
                    changed = true
                }
            }
        }
    }

    func isNameToken(_ t: Token) -> Bool {
        if case .ident = t.tok {
            return true
        }
        return false
    }

    // The tokens of the type that starts at `from`.
    func aliasBody(_ tokens: [Token], _ from: Int) -> [Token] {
        var body: [Token] = []
        var depth = 0
        for t in tokens[min(from, tokens.count)...] {
            if (t.newlineBefore && depth == 0 && !body.isEmpty) || isPunctToken(t, in: ["}", ";"]) {
                break
            }
            if case .eof = t.tok {
                break
            }
            if isPunctToken(t, in: ["(", "[", "<"]) {
                depth += 1
            } else if isPunctToken(t, in: [")", "]", ">"]) {
                depth -= 1
            }
            body.append(t)
        }
        return body
    }

    func group(_ op: String) -> Int {
        return operators[op] ?? OperatorTable.byDefault
    }

    // Swift's own group at `level`.
    static func standard(_ level: Int) -> Int {
        return level / step - 1
    }

    // Whether `a` and `b`, two different groups, can stand side by side.
    func related(_ a: Int, _ b: Int) -> Bool {
        return groups[a].above.contains(b) || groups[b].above.contains(a)
    }

    func named(_ name: String, _ at: Int) throws -> Int {
        for i in 0..<groups.count where groups[i].name == name {
            return i
        }
        throw ParseError(message: "unknown precedence group '\(name)'", at: at)
    }

    mutating func add(_ decls: [GroupDecl]) throws {
        // Groups may be declared after those that name them.
        var left = decls
        while !left.isEmpty {
            let known = groups.map { $0.name }
            var ready: [GroupDecl] = []
            var waiting: [GroupDecl] = []
            for d in left {
                if (d.higher + d.lower).contains(where: { !known.contains($0.0) }) {
                    waiting.append(d)
                } else {
                    ready.append(d)
                }
            }
            if ready.isEmpty {
                let own = waiting.map { $0.name }
                for d in waiting {
                    for (n, at) in d.higher + d.lower where !own.contains(n) {
                        _ = try named(n, at)
                    }
                }
                throw ParseError(message: "cycle in 'higherThan' relation", at: waiting[0].at)
            }
            for d in ready {
                if groups.contains(where: { $0.name == d.name }) {
                    throw ParseError(message: "precedence group redeclared", at: d.at)
                }
                try insert(d)
            }
            left = waiting
        }
    }

    mutating func insert(_ d: GroupDecl) throws {
        var above: [Int] = []
        for (n, at) in d.higher {
            let g = try named(n, at)
            above = union(union(above, [g]), groups[g].above)
        }
        var below: [Int] = []
        for (n, at) in d.lower {
            let g = try named(n, at)
            below = union(below, [g])
            for i in 0..<groups.count where groups[i].above.contains(g) {
                below = union(below, [i])
            }
        }
        for b in below {
            groups[b].above = union(union(groups[b].above, above), [groups.count])
        }
        var from = 0
        for g in above {
            from = max(from, groups[g].level)
        }
        var limit = Int.max
        for g in below {
            limit = min(limit, groups[g].level)
        }
        var next = from + 2 * OperatorTable.step
        var found = false
        for g in groups where g.level > from {
            next = found ? min(next, g.level) : g.level
            found = true
        }
        let to = min(limit, next)
        // A group without relations leaves room for groups above it.
        let level = from == 0 ? min(limit, 2147483647) - 1 : from + (max(to, from) - from) / 2
        groups.append(PrecedenceGroup(name: d.name, assoc: d.assoc, level: level, above: above))
    }

    func union(_ a: [Int], _ b: [Int]) -> [Int] {
        return a + b.filter { !a.contains($0) }
    }
}

// An operator's declaration.
struct FoundOperator {
    let fix: Fix
    let name: String
    let group: String
    let groupAt: Int
}

// Reads and drops the declarations of operators and precedence groups, and
// gives the functions of prefix and postfix operators names of their own.
struct OperatorReader {
    let tokens: [Token]
    var groups: [GroupDecl] = []
    var found: [FoundOperator] = []

    init(_ tokens: [Token]) {
        self.tokens = tokens
    }

    func word(_ i: Int) -> String {
        if i >= 0 && i < tokens.count, case .ident(let n) = tokens[i].tok {
            return n
        }
        return ""
    }

    func punct(_ i: Int) -> String {
        if i < tokens.count, case .punct(let p) = tokens[i].tok {
            return p
        }
        return ""
    }

    func custom(_ i: Int) -> String {
        if i < tokens.count, case .custom(_, let op) = tokens[i].tok {
            return op
        }
        return ""
    }

    func isEnd(_ i: Int) -> Bool {
        if i < tokens.count, case .eof = tokens[i].tok {
            return true
        }
        return false
    }

    func error(_ i: Int, _ message: String) -> ParseError {
        let t = tokens[min(i, tokens.count - 1)]
        return ParseError(message: message, at: t.at, end: t.end)
    }

    // Whether the modifier at `i` belongs to a function.
    func modifiesFunction(_ i: Int) -> Bool {
        for k in i + 1..<min(i + 9, tokens.count) {
            let w = word(k)
            if (!w.isEmpty && !w.hasPrefix("@")) || punct(k) == "mutating" {
                continue
            }
            return punct(k) == "func" && !tokens[k].newlineBefore
        }
        return false
    }

    mutating func read(_ others: [FoundOperator]) throws -> [Token] {
        var used = false
        for i in 0..<tokens.count
        where !custom(i).isEmpty || word(i) == "precedencegroup"
            || (Fix.named(word(i)) != nil && punct(i + 1) == "func")
        {
            used = true
            break
        }
        if !used {
            return tokens
        }
        var out: [Token] = []
        var fix: Fix? = nil
        var newline = false
        var depth = 0
        var i = 0
        while i < tokens.count {
            if punct(i) == "{" {
                depth += 1
            } else if punct(i) == "}" {
                depth = max(0, depth - 1)
            }
            let own = Fix.named(word(i))
            if word(i) == "operator" && !custom(i + 1).isEmpty && Fix.named(word(i - 1)) == nil {
                throw error(i, "operator must be declared as 'prefix', 'postfix', or 'infix'")
            }
            if let f = own, word(i + 1) == "operator" {
                if !custom(i + 2).isEmpty {
                    let end = try declaration(f, i, depth, others)
                    newline = newline || tokens[i].newlineBefore
                    i = end
                    continue
                }
                if !tokens[i + 1].newlineBefore && i + 2 < tokens.count && (tokens[i + 2].newlineBefore || isEnd(i + 2)) {
                    throw error(i + 1, "expected operator name in operator declaration")
                }
            }
            if word(i) == "precedencegroup" && !word(i + 1).isEmpty {
                let end = try group(i)
                newline = newline || tokens[i].newlineBefore
                i = end
                continue
            }
            if let f = own, modifiesFunction(i) {
                if let old = fix {
                    throw error(i, "'\(f.word)' contradicts previous modifier '\(old.word)'")
                }
                if f == .infix {
                    throw error(i, "'infix' modifier is not required or allowed on func declarations")
                }
                fix = f
                newline = newline || tokens[i].newlineBefore
                i += 1
                continue
            }
            let t = tokens[i]
            out.append(
                Token(
                    tok: t.tok, newlineBefore: t.newlineBefore || newline, spaceBefore: t.spaceBefore, at: t.at,
                    end: t.end, mainActor: t.mainActor))
            newline = false
            i += 1
            if punct(i - 1) == "func" && i < tokens.count {
                let f = fix
                fix = nil
                let op = custom(i)
                if !op.isEmpty {
                    let n = tokens[i]
                    out.append(
                        Token(
                            tok: .custom(f ?? .infix, op), newlineBefore: n.newlineBefore, spaceBefore: n.spaceBefore,
                            at: n.at, end: n.end, mainActor: n.mainActor))
                    i += 1
                } else if let f {
                    throw error(i, "'\(f.word)' requires a function with an operator identifier")
                }
            }
        }
        return out
    }

    // The operator declared at `i`; returns where its declaration ends.
    mutating func declaration(_ f: Fix, _ i: Int, _ depth: Int, _ others: [FoundOperator]) throws -> Int {
        let op = custom(i + 2)
        var taken = op == "?"
        switch f {
        case .prefix:
            taken = taken || op == "&" || op == "<"
        case .infix:
            taken = taken || op == "=" || op == "->"
        case .postfix:
            taken = taken || op == "!" || op == ">"
        }
        if taken {
            throw error(i + 2, "cannot declare a custom '\(f.word)' '\(op)' operator")
        }
        if f == .postfix && (op.hasPrefix("?") || op.hasPrefix("!")) {
            throw error(
                i + 2,
                "postfix operator names starting with '?' or '!' are disallowed to avoid collisions with built-in unwrapping operators"
            )
        }
        if depth > 0 {
            throw error(i, "'operator' may only be declared at file scope")
        }
        var end = i + 3
        var group = ""
        var groupAt = noPlace
        if punct(end) == ":" {
            if word(end + 1).isEmpty {
                throw error(end, "expected precedence group name after ':' in operator declaration")
            }
            if f != .infix {
                throw error(end, "only infix operators may declare a precedence")
            }
            group = word(end + 1)
            groupAt = tokens[end + 1].at
            end += 2
        }
        if punct(end) == "{" && !tokens[end].newlineBefore {
            throw error(end, "operator should no longer be declared with body")
        }
        if (others + found).contains(where: { $0.fix == f && $0.name == op }) {
            throw error(i, "operator redeclared")
        }
        found.append(FoundOperator(fix: f, name: op, group: group, groupAt: groupAt))
        return end
    }

    // The precedence group declared at `i`; returns where its declaration
    // ends.
    mutating func group(_ i: Int) throws -> Int {
        var d = GroupDecl(name: word(i + 1), at: tokens[i + 1].at)
        if punct(i + 2) != "{" {
            throw error(i + 2, "expected '{' after name of precedence group")
        }
        var at = i + 3
        var seen: [String] = []
        while punct(at) != "}" {
            if punct(at) == ";" {
                at += 1
                continue
            }
            let key = word(at)
            if key.isEmpty {
                throw error(at, "expected operator attribute identifier in precedence group body")
            }
            if !["associativity", "assignment", "higherThan", "lowerThan"].contains(key) {
                throw error(at, "'\(key)' is not a valid precedence group attribute")
            }
            if seen.contains(key) {
                throw error(at, "'\(key)' attribute for precedence group declared multiple times")
            }
            seen.append(key)
            if punct(at + 1) != ":" {
                throw error(at + 1, "expected colon after attribute name in precedence group")
            }
            at += 2
            if key == "associativity" {
                d.assoc = word(at)
                if d.assoc != "left" && d.assoc != "right" && d.assoc != "none" {
                    throw error(at, "expected 'none', 'left', or 'right' after 'associativity'")
                }
                at += 1
            } else if key == "assignment" {
                if punct(at) != "true" && punct(at) != "false" {
                    throw error(at, "expected 'true' or 'false' after 'assignment'")
                }
                at += 1
            } else {
                while true {
                    if word(at).isEmpty {
                        throw error(at, "expected name of related precedence group after '\(key)'")
                    }
                    if key == "higherThan" {
                        d.higher.append((word(at), tokens[at].at))
                    } else {
                        d.lower.append((word(at), tokens[at].at))
                    }
                    at += 1
                    if punct(at) != "," {
                        break
                    }
                    at += 1
                }
            }
        }
        groups.append(d)
        return at + 1
    }
}

// The library's protocols that built-in types conform to.
let protocolsInAny = [
    "Equatable", "Hashable", "Comparable", "CustomStringConvertible", "CustomDebugStringConvertible", "Sendable",
]

// Whether the name of a protocol at `i` stands for `any` of it, as in
// `let x: P`, and not for what something conforms to.
func isTypeName(_ tokens: [Token], _ i: Int) -> Bool {
    if i == 0 {
        return false
    }
    if isPunctToken(tokens[i - 1], in: ["->", "[", "<"]) || ["inout", "as"].contains(identText(tokens[i - 1])) {
        return true
    }
    if i >= 3 && isPunctToken(tokens[i - 1], in: ["="]) {
        return identText(tokens[i - 3]) == "typealias"
    }
    if i < 3 || !isPunctToken(tokens[i - 1], in: [":"]) {
        return false
    }
    if isPunctToken(tokens[i - 3], in: ["let", "var", "(", "[", "_"]) {
        return true
    }
    if !isPunctToken(tokens[i - 3], in: [","]) {
        // `with x: P`, a parameter with a label.
        let before = identText(tokens[i - 3])
        return !["", "class", "actor", "protocol", "extension", "associatedtype", "some"].contains(before)
    }
    // In `(a: A, b: P)`, but not in `<A, B: P>`.
    var open = 0
    for t in tokens[..<(i - 3)].reversed() {
        if isPunctToken(t, in: [")", "]", ">"]) {
            open += 1
        } else if isPunctToken(t, in: ["(", "[", "<"]) && open > 0 {
            open -= 1
        } else if isPunctToken(t, in: ["(", "["]) {
            return true
        } else if isPunctToken(t, in: ["<", "{", "}"]) {
            return false
        }
    }
    return false
}

// Whether the collection literal whose tokens start at `start` has texts next
// to numbers or truth values.
func mixesLiterals(_ tokens: [Token], _ start: Int) -> Bool {
    var depth = 0
    var text = false
    var other = false
    var k = start
    while k < tokens.count {
        let starts = k == start || isPunctToken(tokens[k - 1], ",") || isPunctToken(tokens[k - 1], ":")
        let counts = depth == 0 && starts && !(k + 1 < tokens.count && isPunctToken(tokens[k + 1], ":"))
        switch tokens[k].tok {
        case .str:
            text = text || counts
        case .int, .float:
            other = other || counts
        case .punct(let p):
            if ["(", "[", "{"].contains(p) {
                depth += 1
            } else if [")", "]", "}"].contains(p) {
                if depth == 0 {
                    return text && other
                }
                depth -= 1
            } else if p == "true" || p == "false" {
                other = other || counts
            }
        default:
            break
        }
        k += 1
    }
    return false
}

// Where the first `Any`, `any P` or cast in `tokens` is: what makes a value
// of any type one.
func firstAny(_ tokens: [Token]) -> Int {
    for k in 0..<tokens.count {
        let t = tokens[k]
        switch t.tok {
        case .punct("["):
            if mixesLiterals(tokens, k + 1) {
                return t.at
            }
        case .ident(let n):
            if ["Any", "AnyHashable", "is", "Mirror", "dump", "FileManager", "FileHandle", "Pipe", "executableURL", "JSONSerialization", "NotificationCenter", "Notification", "Timer", "NSObject", "NSNull", "NSError", "CustomNSError", "CocoaError"].contains(n) || keyPathNames.contains(n) {
                return t.at
            }
            if n == "as" && k + 1 < tokens.count {
                let bound = k > 1 && (isPunctToken(tokens[k - 2], "let") || isPunctToken(tokens[k - 2], "var"))
                if bound || isPunctToken(tokens[k + 1], "?") || isPunctToken(tokens[k + 1], "!") {
                    return t.at
                }
            }
            if protocolsInAny.contains(n) && isTypeName(tokens, k) {
                return t.at
            }
            if n == "any" && k + 1 < tokens.count, case .ident(let p) = tokens[k + 1].tok, p != "Error" && p != "AnyObject" {
                return t.at
            }
        case .str(let parts):
            for p in parts {
                if case .interp(let inner) = p {
                    let at = firstAny(inner)
                    if at != noPlace {
                        return at
                    }
                }
            }
        default:
            break
        }
    }
    return noPlace
}

// What is marked with a type that has the mark `@globalActor` belongs to the
// main actor instead: the main thread does that work, too, one after the
// other.
func globalActors(_ files: [[Token]]) -> [[Token]] {
    var actors: [String] = []
    for tokens in files {
        for i in 0..<tokens.count where identText(tokens[i]) == "@globalActor" {
            var k = i
            while k + 1 < tokens.count && !["struct", "enum", "class", "actor"].contains(word(tokens[k])) {
                k += 1
            }
            if k + 1 < tokens.count {
                actors.append("@" + word(tokens[k + 1]))
            }
        }
    }
    if actors.isEmpty {
        return files
    }
    var out: [[Token]] = []
    for tokens in files {
        var kept: [Token] = []
        var newline = false
        for t in tokens {
            let n = identText(t)
            if n == "@globalActor" {
                newline = newline || t.newlineBefore
                continue
            }
            kept.append(
                Token(
                    tok: actors.contains(n) ? .ident("@MainActor") : t.tok, newlineBefore: newline || t.newlineBefore,
                    spaceBefore: t.spaceBefore, at: t.at, end: t.end))
            newline = false
        }
        out.append(kept)
    }
    return out
}

// The tokens of a program's files without the declarations of operators
// and precedence groups, and what those say.
// Also names the types declared inside functions (see localtypes.swift).
func resolveOperators(_ all: [[Token]]) throws -> ([[Token]], OperatorTable) {
    var table = OperatorTable()
    var kept: [[Token]] = []
    let buildsRegexes = all.contains { importsRegexBuilder($0) }
    for tokens in all {
        let expanded = try expandRegexes(buildsRegexes ? builderCalls(tokens) : tokens)
        kept.append(table.unavailable.drop(expanded))
    }
    kept = try expandValueGenerics(kept).map { unmarkBranches($0) }
    kept = globalActors(kept)
    kept = try expandPacks(kept)
    let (named, localTypes) = try renameLocalTypes(kept)
    let files = boundClasses(try moveNestedProtocols(named).map { splitTupleProperties($0) })
    table.localTypes = localTypes
    for tokens in files where table.any == noPlace {
        table.any = firstAny(tokens)
    }
    var out: [[Token]] = []
    var groups: [GroupDecl] = []
    var found: [FoundOperator] = []
    for tokens in files {
        var reader = OperatorReader(tokens)
        out.append(try reader.read(found))
        groups += reader.groups
        found += reader.found
        table.findPrimary(tokens)
        table.findAliases(tokens)
    }
    try table.add(groups)
    for o in found where o.fix == .infix {
        table.operators[o.name] = o.group.isEmpty ? OperatorTable.byDefault : try table.named(o.group, o.groupAt)
    }
    // Every operator function implements a declared operator.
    for tokens in out {
        for i in 1..<max(tokens.count, 1) {
            if case .custom(let fix, let op) = tokens[i].tok, case .punct("func") = tokens[i - 1].tok {
                try checkImplements(fix, op, tokens[i], found)
            }
        }
    }
    for f in 0..<out.count {
        try expandRawValues(&out[f])
    }
    table.wrappers = try findWrappers(&out)
    for f in 0..<out.count {
        expandAnyPatterns(&out[f])
    }
    expandLibraryAliases(&out)
    expandStringViews(&out)
    expandFoundationErrors(&out)
    plainFilters(&out)
    table.builders = try findBuilders(&out)
    return (out, table)
}

func checkImplements(_ fix: Fix, _ op: String, _ name: Token, _ found: [FoundOperator]) throws {
    func known(_ f: Fix) -> Bool {
        return knownOperators(f).contains(op) || (f == .infix && libraryOperators[op] != nil)
            || (f == .prefix && op == ".!")
            || found.contains { $0.fix == f && $0.name == op }
    }
    if op == "=" || op == "->" || op == "." || op == "?" {
        throw ParseError(message: "expected identifier in function declaration", at: name.at, end: name.end)
    }
    if known(fix) {
        return
    }
    let unary = fix == .infix && (known(.prefix) || known(.postfix))
    throw ParseError(
        message: unary
            ? "unary operator implementation must have a 'prefix' or 'postfix' modifier"
            : "operator implementation without matching operator declaration", at: name.at, end: name.end)
}

// `Base.Member` split at its last dot, or nil without one.
func splitLastDot(_ n: String) -> [String]? {
    let cs = Array(n)
    var k = cs.count - 1
    // (Not a dot in the arguments of a generic type.)
    var depth = 0
    while k > 0 {
        if (cs[k] == ">" && cs[k - 1] != "-") || cs[k] == ")" || cs[k] == "]" {
            depth += 1
        } else if cs[k] == "<" || cs[k] == "(" || cs[k] == "[" {
            depth -= 1
        } else if cs[k] == "." && depth == 0 {
            return [String(cs[0..<k]), String(cs[(k + 1)...])]
        }
        k -= 1
    }
    return nil
}

// The name and the arguments of the generic type that `t` names, which may
// be one nested in another: `List.Node` and `T` for `List<T>.Node`.
func genericName(_ t: TypeRef) -> GenericName? {
    switch t.kind {
    case .generic(let n, let args):
        return GenericName(name: n, args: args)
    case .member(let outer, let m):
        if let found = genericName(outer) {
            return GenericName(name: found.name + "." + m, args: found.args)
        }
        return nil
    default:
        return nil
    }
}

struct GenericName {
    let name: String
    let args: [TypeRef]
}
