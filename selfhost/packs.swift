// Parameter packs: `func f<each T>(_ x: repeat each T)`, as in src/packs.rs.
//
// Before parsing, such a function is replaced by one with ordinary type
// parameters for each number of arguments that some call gives, and a type
// likewise, with its extensions. What this makes can ask for more. The copies
// keep the places of the tokens; the numbers in their names are not shown in
// messages.

// More copies than this are taken for a function that never stops.
let mostCopies = 1000
// The number of elements to check what nothing uses with.
let uncalledCount = 2
// Before the number of elements in the name of a pack of the type around.
let outerPack = "0p"

let packModifiers = [
    "static", "class", "public", "internal", "private", "fileprivate", "package", "open", "final", "nonisolated",
    "override", "required", "convenience", "isolated", "nonmutating",
]

struct PackParam {
    var label: String?
    // The packs in its type, if that is `repeat ...`.
    var packs: [Int] = []
    // The pack in its type, if that is `(repeat ...)`.
    var tuple: Int?
}

enum PackKind {
    // A function, an initializer or a subscript.
    case function
    // A type or an alias.
    case type
    // An extension of such a type.
    case extend
}

// What has packs.
struct PackDecl {
    let kind: PackKind
    // Its tokens, from the modifiers to the end of the body.
    let from: Int
    var to: Int
    // `init` for an initializer, which is called by the name of `owner`.
    let name: String
    let nameAt: Int
    let owner: String
    // The brackets around its type parameters and parameters.
    var generics: (Int, Int) = (0, 0)
    var params: (Int, Int) = (0, 0)
    var packs: [String] = []
    // The type parameters that are no packs.
    var others = 0
    var takes: [PackParam] = []
    // What the initializers of a type take.
    var inits: [[PackParam]] = []
}

func tokenIs(_ tokens: [Token], _ i: Int, _ p: String) -> Bool {
    return i >= 0 && i < tokens.count && isPunctToken(tokens[i], p)
}

func tokenIn(_ tokens: [Token], _ i: Int, _ all: [String]) -> Bool {
    return i >= 0 && i < tokens.count && isPunctToken(tokens[i], in: all)
}

func tokenWord(_ tokens: [Token], _ i: Int) -> String {
    return i >= 0 && i < tokens.count ? identText(tokens[i]) : ""
}

func isEnd(_ t: Token) -> Bool {
    if case .eof = t.tok {
        return true
    }
    return false
}

func isIdent(_ tokens: [Token], _ i: Int) -> Bool {
    if i >= 0 && i < tokens.count, case .ident = tokens[i].tok {
        return true
    }
    return false
}

func spaced(_ tokens: [Token], _ i: Int) -> Bool {
    return i < tokens.count && tokens[i].spaceBefore
}

func tokenRange(_ tokens: [Token], _ from: Int, _ to: Int) -> [Token] {
    let end = min(to, tokens.count)
    return from < end ? Array(tokens[from..<end]) : []
}

func closedAt(_ tokens: [Token], _ i: Int) -> Int {
    return UnavailableNames().closedEnd(tokens, i)
}

func declarationAt(_ tokens: [Token], _ i: Int) -> Int {
    return UnavailableNames().declarationEnd(tokens, i)
}

func like(_ t: Token, _ tok: Tok) -> Token {
    return like(t, tok, t.newlineBefore, t.spaceBefore)
}

func like(_ t: Token, _ tok: Tok, _ newline: Bool, _ space: Bool) -> Token {
    return Token(tok: tok, newlineBefore: newline, spaceBefore: space, at: t.at, end: t.end, mainActor: t.mainActor)
}

func numbered(_ t: Token, _ name: String, _ k: Int) -> Token {
    return like(t, .ident("\(name)\(renameMark)\(k)"))
}

// A statement that does nothing: `do {}`.
func nothing(_ t: Token) -> [Token] {
    return [like(t, .ident("do"), true, true), like(t, .punct("{"), false, true), like(t, .punct("}"), false, true)]
}

// The pack of a type around that `name` means, and its number of elements.
func outerPackOf(_ name: String) -> (String, Int)? {
    let parts = name.split(separator: renameMark, omittingEmptySubsequences: false)
    guard parts.count == 2, parts[1].hasPrefix(outerPack), let n = Int(String(parts[1].dropFirst(outerPack.count)))
    else {
        return nil
    }
    return (String(parts[0]), n)
}

// Whether a pack expansion, and not a loop, starts at token `i`.
func expands(_ tokens: [Token], _ i: Int) -> Bool {
    return tokenIs(tokens, i, "repeat") && !tokenIs(tokens, i + 1, "{")
}

// Whether the `<` at token `i` starts type arguments or parameters.
func opensTypes(_ tokens: [Token], _ i: Int) -> Bool {
    return tokenIs(tokens, i, "<") && !tokens[i].spaceBefore && i > 0 && !spaced(tokens, i + 1)
}

// The token after the element of a list that starts at `start`.
func elementEnd(_ tokens: [Token], _ start: Int) -> Int {
    var i = start
    var angles = 0
    while i < tokens.count {
        if tokenIn(tokens, i, ["(", "[", "{"]) {
            i = closedAt(tokens, i)
            continue
        }
        if tokenIs(tokens, i, "<") && opensTypes(tokens, i) {
            angles += 1
        } else if tokenIs(tokens, i, ">") && angles > 0 {
            angles -= 1
        } else if tokenIs(tokens, i, ">") && !tokens[i].spaceBefore || tokenIs(tokens, i, ",") && angles == 0 {
            break
        } else if isEnd(tokens[i]) || tokenIn(tokens, i, [")", "]", "}"]) {
            break
        }
        i += 1
    }
    return i
}

// The elements of the list between the brackets at `list`.
func elementsOf(_ tokens: [Token], _ list: (Int, Int)) -> [(Int, Int)] {
    var out: [(Int, Int)] = []
    var i = list.0 + 1
    while i < list.1 {
        let end = min(max(elementEnd(tokens, i), i), list.1)
        out.append((i, end))
        i = end + 1
    }
    return out
}

// The `>` for the `<` at token `start`.
func angleEnd(_ tokens: [Token], _ start: Int) -> Int? {
    var i = start
    var depth = 0
    while i < tokens.count {
        if tokenIs(tokens, i, "<") {
            depth += 1
        } else if tokenIs(tokens, i, ">") {
            depth -= 1
        } else if isEnd(tokens[i]) || tokenIn(tokens, i, ["{", "}"]) {
            return nil
        }
        if depth == 0 {
            return i
        }
        i += 1
    }
    return nil
}

// `tokens` with what `change` makes of those in string interpolations.
func inInterpolations(_ t: Token, _ change: ([Token]) throws -> [Token]) throws -> Token {
    guard case .str(let parts) = t.tok else {
        return t
    }
    var out: [Part] = []
    for p in parts {
        switch p {
        case .lit(let s):
            out.append(.lit(s))
        case .interp(let inner):
            out.append(.interp(try change(inner)))
        }
    }
    return like(t, .str(out))
}

// Makes two of the `>>` at the end of type arguments.
func splitEnds(_ tokens: [Token]) throws -> [Token] {
    var out: [Token] = []
    var open = 0
    for i in 0..<tokens.count {
        let t = try inInterpolations(tokens[i]) { try splitEnds($0) }
        if opensTypes(tokens, i) {
            open += 1
        } else if tokenIs(tokens, i, ">") && open > 0 {
            open -= 1
        } else if tokenIn(tokens, i, ["{", "}", ";", "="]) {
            open = 0
        } else if tokenIs(tokens, i, ">>") && open > 1 && !t.spaceBefore {
            open -= 2
            out.append(like(t, .punct(">")))
            out.append(like(t, .punct(">"), false, false))
            continue
        }
        out.append(t)
    }
    return out
}

// The names after `each` in `tokens`, but for those in an expansion inside.
func eachNames(_ tokens: [Token]) -> [String] {
    var out: [String] = []
    var i = 0
    while i < tokens.count {
        if expands(tokens, i) {
            i = elementEnd(tokens, i)
            continue
        }
        if tokenWord(tokens, i) == "each" {
            out.append(tokenWord(tokens, i + 1))
        }
        if case .str(let parts) = tokens[i].tok {
            for p in parts {
                if case .interp(let inner) = p {
                    out += eachNames(inner)
                }
            }
        }
        i += 1
    }
    return out
}

// The bracket before the parameters of the function that token `i` declares.
func parametersOf(_ tokens: [Token], _ i: Int) -> Int? {
    var at = i + 1
    if tokenIs(tokens, i, "func") {
        at = i + 2
    } else if tokenIs(tokens, i, "init") {
        if tokenIs(tokens, i - 1, ".") {
            return nil
        }
        at += tokenIs(tokens, i + 1, "?") ? 1 : 0
    } else if tokenWord(tokens, i) != "subscript" {
        return nil
    }
    if tokenIs(tokens, at, "<") {
        guard let end = angleEnd(tokens, at) else {
            return nil
        }
        at = end + 1
    }
    return tokenIs(tokens, at, "(") ? at : nil
}

// Whether `test` holds for a token between `from` and `to`.
func hasToken(_ from: Int, _ to: Int, _ test: (Int) -> Bool) -> Bool {
    var i = from
    while i < to {
        if test(i) {
            return true
        }
        i += 1
    }
    return false
}

// The first token `p` between `from` and `to`.
func firstToken(_ tokens: [Token], _ from: Int, _ to: Int, _ p: String) -> Int? {
    var i = from
    while i < to {
        if tokenIs(tokens, i, p) {
            return i
        }
        i += 1
    }
    return nil
}

func colonOf(_ tokens: [Token], _ from: Int, _ to: Int) -> Int? {
    return firstToken(tokens, from, to, ":")
}

func packTake(_ tokens: [Token], _ from: Int, _ to: Int, _ packs: [String]) -> PackParam {
    func named(_ from: Int, _ to: Int) -> [Int] {
        if !expands(tokens, from) {
            return []
        }
        return eachNames(tokenRange(tokens, from + 1, to)).compactMap { packs.firstIndex(of: $0) }
    }
    let word = tokenWord(tokens, from)
    let colon = colonOf(tokens, from, to) ?? from
    var out = PackParam(label: word.isEmpty ? nil : word)
    out.packs = named(colon + 1, to)
    if tokenIs(tokens, colon + 1, "(") && closedAt(tokens, colon + 1) == to && elementEnd(tokens, colon + 2) + 1 == to {
        out.tuple = named(colon + 2, to - 1).first
    }
    return out
}

// The parameters in the list between the brackets at `params`.
func packTakes(_ tokens: [Token], _ params: (Int, Int), _ packs: [String]) -> [PackParam] {
    return elementsOf(tokens, params).map { packTake(tokens, $0.0, $0.1, packs) }
}

// What the initializers of the type with the body at `open` to `end` take.
func packInits(_ tokens: [Token], _ open: Int, _ end: Int, _ packs: [String]) -> [[PackParam]] {
    var out: [[PackParam]] = []
    var fields: [PackParam] = []
    var i = open + 1
    while i < end {
        if tokenIs(tokens, i, "init") {
            let at = i + 1 + (tokenIs(tokens, i + 1, "?") ? 1 : 0)
            if tokenIs(tokens, at, "(") {
                out.append(packTakes(tokens, (at, closedAt(tokens, at) - 1), packs))
            }
        } else if tokenIn(tokens, i, ["let", "var"]) && tokenIs(tokens, i + 2, ":") {
            var to = i + 3
            while to < end - 1 && !tokens[to].newlineBefore && !tokenIs(tokens, to, ";") {
                to += 1
            }
            if !hasToken(i, to, { tokenIn(tokens, $0, ["{", "="]) }) {
                fields.append(packTake(tokens, i + 1, to, packs))
            }
        } else if tokenIn(tokens, i, ["(", "[", "{"]) {
            i = closedAt(tokens, i)
            continue
        }
        i += 1
    }
    return out.isEmpty ? [fields] : out
}

// Where the modifiers and attributes before token `at` start.
func modifiersStart(_ tokens: [Token], _ at: Int) -> Int {
    var i = at
    while i > 0 {
        let word = tokenWord(tokens, i - 1)
        if !tokenIs(tokens, i - 1, "mutating") && !word.hasPrefix("@") && !packModifiers.contains(word) {
            break
        }
        i -= 1
    }
    return i
}

func packError(_ t: Token, _ message: String) -> ParseError {
    return ParseError(message: message, at: t.at, end: t.end)
}

// What has packs in `tokens`, but for what is inside of such.
func packDecls(_ tokens: [Token]) throws -> [PackDecl] {
    var out: [PackDecl] = []
    // The types around, with where they end.
    var types: [(String, Int)] = []
    var packsOf: [String: [String]] = [:]
    for i in 0..<tokens.count {
        if let last = out.last, last.to > i {
            continue
        }
        while let last = types.last, last.1 <= i {
            types.removeLast()
        }
        let before = tokenWord(tokens, i)
        var at = i + 1
        var kind = PackKind.function
        var name = ""
        if tokenIs(tokens, i, "init") {
            at += tokenIs(tokens, at, "?") ? 1 : 0
            name = "init"
        } else if before == "subscript" {
            name = before
        } else if tokenIs(tokens, i, "func") {
            name = tokenWord(tokens, at)
        } else if tokenIn(tokens, i, ["struct", "enum"]) || ["class", "actor", "typealias"].contains(before) {
            kind = .type
            name = tokenWord(tokens, at)
        } else if before == "extension" {
            kind = .extend
            name = tokenWord(tokens, at)
        }
        if name.isEmpty {
            continue
        }
        var nameAt = i + 1
        if at == i + 1 && (tokenIs(tokens, i, "init") || before == "subscript") {
            nameAt = i
        } else {
            at += 1
        }
        var new = PackDecl(
            kind: kind, from: modifiersStart(tokens, i), to: i, name: name, nameAt: nameAt, owner: types.last?.0 ?? "")
        if kind == .extend {
            // Those of other types are left out later.
            let to = declarationAt(tokens, i)
            if hasToken(i, to, { tokenWord(tokens, $0) == "each" }) || !tokenIs(tokens, at, "<") {
                types.append((name, to))
                out.append(new)
            }
            continue
        }
        let angle = tokenIs(tokens, at, "<") ? angleEnd(tokens, at) : nil
        let end = angle ?? at
        let list = angle != nil ? elementsOf(tokens, (at, end)) : []
        for (from, _) in list where tokenWord(tokens, from) == "each" {
            new.packs.append(tokenWord(tokens, from + 1))
        }
        if new.packs.isEmpty || kind == .function && !tokenIs(tokens, end + 1, "(") {
            if kind == .type && before != "typealias" {
                types.append((name, declarationAt(tokens, i)))
            }
            continue
        }
        if kind == .type && new.packs.count > 1 {
            throw packError(tokens[nameAt], "generic type cannot declare more than one type pack")
        }
        if tokenIs(tokens, i, "enum") {
            throw packError(tokens[nameAt], "enums cannot declare a type pack")
        }
        new.generics = (at, end)
        new.others = list.count - new.packs.count
        new.to = declarationAt(tokens, i)
        if kind == .function {
            new.params = (end + 1, closedAt(tokens, end + 1) - 1)
            if !tokenIs(tokens, new.params.1, ")") {
                // An error for the parser.
                continue
            }
            new.takes = packTakes(tokens, new.params, new.packs)
            out.append(new)
            continue
        }
        new.params = (end, end)
        packsOf[name] = new.packs
        if before == "typealias" {
            let last = elementEnd(tokens, end + 1)
            new.to = end + 2
            while new.to < last && (!tokens[new.to].newlineBefore || tokenIs(tokens, new.to - 1, "=")) {
                new.to += 1
            }
        } else if let open = firstToken(tokens, end, new.to, "{") {
            new.inits = packInits(tokens, open, new.to, new.packs)
        }
        out.append(new)
    }
    var kept: [PackDecl] = []
    for var d in out {
        if d.kind == .extend && packsOf[d.name] == nil {
            continue
        }
        if let last = kept.last, last.to > d.from {
            continue
        }
        if d.kind == .extend {
            d.to = declarationAt(tokens, d.nameAt - 1)
            d.packs = packsOf[d.name] ?? []
            d.params = (d.nameAt, d.nameAt)
        }
        kept.append(d)
    }
    return kept
}

// What the names after `each` stand for in a function.
struct PackNames {
    // The number of elements of each pack.
    let counts: [Int]
    let packs: [String]
    // For each, the first pack that must have as many elements.
    var shapes: [Int] = []
    // Parameters, by a pack whose elements they have.
    var values: [String: Int] = [:]
    // Tuples of a pack's elements, likewise.
    var tuples: [String: Int] = [:]
    // Those of functions inside, which are for later.
    var foreign: [String: Bool] = [:]

    // Whether `pattern` is for a function with packs inside.
    func isForeign(_ pattern: [Token]) -> Bool {
        return !foreign.isEmpty && eachNames(pattern).contains { foreign[$0] != nil }
    }

    // `pattern`, for a function inside, with what is known here about the
    // packs in it.
    func nameKnown(_ pattern: [Token]) -> [Token] {
        var out = pattern
        for i in 1..<max(out.count, 1) where tokenWord(pattern, i - 1) == "each" {
            let name = tokenWord(pattern, i)
            if let p = packs.firstIndex(of: name) ?? values[name], foreign[name] == nil {
                out[i] = like(out[i], .ident("\(name)\(renameMark)\(outerPack)\(counts[p])"))
            }
        }
        return out
    }

    // The packs that `named`, names after `each`, are for.
    func packsOf(_ named: [String]) -> [Int] {
        return named.compactMap { packs.firstIndex(of: $0) ?? values[$0] ?? tuples[$0] }
    }

    // Finds out which packs have as many elements, from the expansions in a
    // signature.
    mutating func compare(_ signature: [Token]) {
        shapes = Array(0..<packs.count)
        for i in 0..<signature.count where expands(signature, i) {
            let all = packsOf(eachNames(tokenRange(signature, i + 1, elementEnd(signature, i + 1))))
            for k in 1..<max(all.count, 1) {
                let a = shapes[all[k - 1]]
                let b = shapes[all[k]]
                shapes = shapes.map { $0 == b ? a : $0 }
            }
        }
    }

    // The number of elements of `repeat` with `pattern`.
    func count(_ pattern: [Token], _ at: Token) throws -> Int {
        let named = eachNames(pattern)
        if named.isEmpty {
            throw packError(at, "pack expansion requires that a pack reference appears in its pattern")
        }
        let all = packsOf(named)
        if let first = all.first {
            if let other = all.first(where: { shapes[$0] != shapes[first] }) {
                throw packError(
                    at,
                    "pack expansion requires that 'each \(packs[first])' and 'each \(packs[other])' have the same shape")
            }
            return counts[first]
        }
        for n in named {
            if let (_, count) = outerPackOf(n) {
                return count
            }
        }
        if packs.count == 1 {
            return counts[0]
        }
        throw packError(at, "the number of elements of this pack expansion is not known: it is not supported yet")
    }

    // The pack of the parameter between `from` and `to`, if its type is an
    // expansion of one that is known.
    func packOf(_ tokens: [Token], _ from: Int, _ to: Int) -> Int? {
        guard let colon = colonOf(tokens, from, to), expands(tokens, colon + 1) else {
            return nil
        }
        let pattern = tokenRange(tokens, colon + 2, to)
        if isForeign(pattern) {
            return nil
        }
        return eachNames(pattern).compactMap { packs.firstIndex(of: $0) }.first
    }

    // Remembers the parameters between the brackets at `params`.
    mutating func declare(_ tokens: [Token], _ params: (Int, Int)) {
        for (from, to) in elementsOf(tokens, params) {
            let colon = colonOf(tokens, from, to) ?? from
            let name = tokenWord(tokens, colon - 1)
            values[name] = nil
            tuples[name] = nil
            if let pack = packOf(tokens, from, to) {
                values[name] = pack
            } else {
                findTuple(name, tokenRange(tokens, colon, to))
            }
        }
    }

    // Writes the parameters between the brackets at `params`, but not the
    // bracket after them.
    func writeParams(_ tokens: [Token], _ params: (Int, Int), _ out: inout [Token]) throws {
        out.append(tokens[params.0])
        var first = true
        for (from, to) in elementsOf(tokens, params) {
            let pack = packOf(tokens, from, to)
            let count = pack.map { counts[$0] } ?? 1
            for k in 0..<count {
                if !first {
                    out.append(like(tokens[from], .punct(",")))
                }
                first = false
                if pack == nil {
                    out += try write(tokenRange(tokens, from, to))
                    continue
                }
                let colon = colonOf(tokens, from, to) ?? from
                let name = tokenWord(tokens, colon - 1)
                out.append(k > 0 ? like(tokens[from], .punct("_")) : tokens[from])
                if !name.isEmpty {
                    let t = numbered(tokens[colon - 1], name, k)
                    out.append(like(t, t.tok, t.newlineBefore, true))
                }
                out.append(tokens[colon])
                out += try write(try pick(tokenRange(tokens, colon + 2, to), k))
            }
        }
    }

    // Element `k` of `pattern`.
    func pick(_ pattern: [Token], _ k: Int) throws -> [Token] {
        var out: [Token] = []
        var i = 0
        while i < pattern.count {
            let t = pattern[i]
            if expands(pattern, i) {
                let end = elementEnd(pattern, i)
                out += tokenRange(pattern, i, end)
                i = end
                continue
            }
            if tokenWord(pattern, i) != "each" || !isIdent(pattern, i + 1) && !tokenIs(pattern, i + 1, "self") {
                out.append(try inInterpolations(t) { try pick($0, k) })
                i += 1
                continue
            }
            let name = tokenWord(pattern, i + 1)
            let from = out.count
            var end = i + 2
            if let (name, count) = outerPackOf(name) {
                out.append(numbered(t, name, min(k, count)))
            } else if let p = packs.firstIndex(of: name) ?? values[name] {
                out.append(numbered(t, name, min(k, counts[p])))
            } else {
                // A tuple: `each self.pair`.
                out.append(like(t, pattern[i + 1].tok))
                while tokenIs(pattern, end, ".") && isIdent(pattern, end + 1) {
                    out += tokenRange(pattern, end, end + 2)
                    end += 2
                }
                let count = tuples[name].map { counts[$0] } ?? counts[0]
                if count != 1 {
                    out.append(like(t, .punct("."), false, false))
                    out.append(like(t, .int("\(k)"), false, false))
                }
            }
            // `(each T).Element`
            if tokenIs(out, from - 1, "(") && tokenIs(pattern, end, ")") {
                let called =
                    from > 1 && !out[from - 1].spaceBefore
                    && (isIdent(out, from - 2) || tokenIn(out, from - 2, [")", "]", ">", "init"]))
                // Not the parameters of a function's type.
                let typed =
                    tokenIs(pattern, end + 1, "->") || ["async", "throws"].contains(tokenWord(pattern, end + 1))
                if !called && !typed {
                    let open = out[from - 1]
                    out.remove(at: from - 1)
                    out[from - 1] = like(out[from - 1], out[from - 1].tok, open.newlineBefore, open.spaceBefore)
                    end += 1
                }
            }
            i = end
        }
        return out
    }

    // Checks where the expansion at token `i` stands: in a list, between the
    // brackets `around` (of a call's arguments if `call`), or not.
    func check(_ tokens: [Token], _ i: Int, _ around: String, _ call: Bool, _ requires: Bool) throws {
        let alone = !["(", "<", "["].contains(around) && !requires
        if alone && tokenIn(tokens, i - 1, [":", "->"]) {
            throw packError(
                tokens[i],
                "pack expansion can only appear in a function parameter list, tuple element, or generic argument of a variadic type"
            )
        }
        if around == "[" && !call || alone && tokenIs(tokens, i - 1, "=") {
            throw packError(
                tokens[i],
                "value pack expansion can only appear inside a function argument list, tuple element, or as the expression of a for-in loop"
            )
        }
        if tokenIs(tokens, i - 1, ":") && around == "(" && !call {
            throw packError(tokens[i], "cannot use label with pack expansion tuple element")
        }
    }

    // Writes the expansion at token `i`, and gives where it ends.
    func writeExpansion(_ tokens: [Token], _ i: Int, _ list: Bool, _ requires: Bool, _ out: inout [Token]) throws
        -> Int
    {
        let t = tokens[i]
        var end = i + 1
        if list {
            let last = elementEnd(tokens, end)
            while end < last && !(requires && tokenIs(tokens, end, "{")) {
                end += 1
            }
        } else {
            while end < tokens.count && (end == i + 1 || !tokens[end].newlineBefore || tokenIs(tokens, end, "."))
                && !tokenIn(tokens, end, [";", "}"]) && !isEnd(tokens[end])
            {
                end = tokenIn(tokens, end, ["(", "[", "{"]) ? closedAt(tokens, end) : end + 1
            }
        }
        let pattern = tokenRange(tokens, i + 1, end)
        let count = try count(pattern, t)
        for k in 0..<count {
            if k > 0 {
                out.append(like(t, .punct(list ? "," : ";")))
            }
            var made = try write(try pick(pattern, k))
            if k == 0 && !made.isEmpty {
                made[0] = like(made[0], made[0].tok, t.newlineBefore, t.spaceBefore)
            }
            out += made
        }
        if count == 0 && !list {
            out += nothing(t)
        } else if count == 0 {
            // Its label goes, too, and one comma.
            if tokenIs(out, out.count - 1, ":") && !requires {
                out.removeLast()
                out.removeLast()
            }
            if tokenIs(tokens, end, ",") {
                end += 1
            } else if tokenIn(out, out.count - 1, [",", "where"]) {
                out.removeLast()
            }
        }
        return end
    }

    // `tokens` with every expansion in them written out.
    func write(_ tokens: [Token]) throws -> [Token] {
        var out: [Token] = []
        // The brackets around, and whether they hold the arguments of a call.
        var around: [(String, Bool)] = []
        var requires = false
        var i = 0
        while i < tokens.count {
            let t = tokens[i]
            if tokenIs(tokens, i, "repeat") {
                let end = elementEnd(tokens, i + 1)
                let pattern = tokenRange(tokens, i + 1, end)
                if isForeign(pattern) {
                    out.append(t)
                    out += nameKnown(pattern)
                    i = end
                    continue
                }
            }
            if let open = parametersOf(tokens, i) {
                let close = closedAt(tokens, open) - 1
                let end = max(declarationAt(tokens, i), close + 1)
                var inside = self
                inside.declare(tokens, (open, close))
                inside.findTuples(tokenRange(tokens, close, end))
                out += tokenRange(tokens, i, open)
                try inside.writeParams(tokens, (open, close), &out)
                out += try inside.write(tokenRange(tokens, close, end))
                i = end
                continue
            }
            if requires && tokenIs(tokens, i, "(") && expands(tokens, i + 1)
                && tokenIs(tokens, closedAt(tokens, i), ":")
            {
                // `(repeat (each T, each U)): Any`: as many of each.
                i = closedAt(tokens, i) + 2
                if tokenIs(tokens, i, ",") {
                    i += 1
                } else if tokenIn(out, out.count - 1, [",", "where"]) {
                    out.removeLast()
                }
                continue
            }
            if case .punct(let p) = t.tok {
                switch p {
                case "(", "[", "{":
                    let after = isIdent(tokens, i - 1) || tokenIn(tokens, i - 1, [")", "]", ">", "init", "self"])
                    around.append((p, !t.spaceBefore && after))
                    requires = false
                case "<":
                    if opensTypes(tokens, i) && angleEnd(tokens, i) != nil {
                        around.append((p, false))
                    }
                case ">":
                    if let last = around.last, last.0 == "<" {
                        around.removeLast()
                    }
                case ")", "]", "}":
                    while let last = around.last, last.0 == "<" {
                        around.removeLast()
                    }
                    _ = around.popLast()
                case "where":
                    requires = true
                case "for":
                    let from = out.count
                    if let end = try unroll(tokens, i, &out) {
                        if from == out.count {
                            out += nothing(t)
                        }
                        i = end
                        continue
                    }
                case "repeat":
                    if expands(tokens, i) {
                        let (bracket, call) = around.last ?? ("", false)
                        try check(tokens, i, bracket, call, requires)
                        let list = requires || ["(", "[", "<"].contains(bracket)
                        i = try writeExpansion(tokens, i, list, requires, &out)
                        continue
                    }
                default:
                    break
                }
            }
            out.append(try inInterpolations(t) { try write($0) })
            i += 1
        }
        return out
    }

    // `for x in repeat each xs { ... }` at token `i`: the body, once for
    // each element. Gives where it ends.
    func unroll(_ tokens: [Token], _ i: Int, _ out: inout [Token]) throws -> Int? {
        var within = i + 1
        while within < tokens.count && !tokenIn(tokens, within, ["in", "{"]) {
            within += 1
        }
        if !tokenIs(tokens, within, "in") || !expands(tokens, within + 1) {
            return nil
        }
        var open = within + 2
        while open < tokens.count && !tokenIs(tokens, open, "{") && !isEnd(tokens[open]) {
            open = tokenIn(tokens, open, ["(", "["]) ? closedAt(tokens, open) : open + 1
        }
        let end = closedAt(tokens, open)
        let pattern = tokenRange(tokens, within + 2, open)
        if isForeign(pattern) {
            return nil
        }
        let t = tokens[i]
        let body = tokenRange(tokens, open + 1, end - 1)
        let jumps = hasToken(0, body.count, { tokenIn(body, $0, ["break", "continue"]) })
        let count = try count(pattern, t)
        let all = "all\(renameMark)\(t.at)"
        let one = "one\(renameMark)\(t.at)"
        func labeled(_ label: String) -> [Token] {
            return [
                like(t, .ident(label), true, true), like(t, .punct(":"), false, true),
                like(t, .ident("do"), false, true), like(t, .punct("{"), false, true),
            ]
        }
        if jumps {
            out += labeled(all)
        }
        for k in 0..<count {
            if jumps {
                out += labeled(one)
            } else {
                out.append(like(t, .ident("do"), true, true))
                out.append(like(t, .punct("{"), false, true))
            }
            out.append(like(t, .punct("let"), true, true))
            out += tokenRange(tokens, i + 1, within)
            out.append(like(t, .punct("="), false, true))
            out += try write(try pick(pattern, k))
            out.append(like(t, .punct(";"), false, true))
            let made = try write(body)
            out += jumps ? jumpsOut(made, all, one) : made
            out.append(like(t, .punct("}"), true, true))
        }
        if jumps {
            out.append(like(t, .punct("}"), true, true))
        }
        return end
    }

    // Remembers the variables of `body` that hold tuples of a pack's elements.
    mutating func findTuples(_ body: [Token]) {
        for i in 0..<body.count where tokenIn(body, i, ["let", "var"]) && isIdent(body, i + 1) {
            var end = i + 2
            while end < body.count && !body[end].newlineBefore && !tokenIn(body, end, [";", "}"]) {
                end += 1
            }
            findTuple(tokenWord(body, i + 1), tokenRange(body, i + 2, end))
        }
    }

    mutating func findTuple(_ name: String, _ tokens: [Token]) {
        for i in 0..<tokens.count where tokenWord(tokens, i) == "each" && i + 1 < tokens.count {
            if let p = packsOf([tokenWord(tokens, i + 1)]).first {
                tuples[name] = p
                return
            }
        }
    }
}

// `body` with the `break` and `continue` that leave the loop around it
// leaving what is labeled `all` and `one`.
func jumpsOut(_ body: [Token], _ all: String, _ one: String) -> [Token] {
    var out: [Token] = []
    var i = 0
    while i < body.count {
        let t = body[i]
        if tokenIn(body, i, ["for", "while", "repeat", "switch"]) {
            // They have their own.
            let open = firstToken(body, i, body.count, "{") ?? i
            let end = open == i ? i + 1 : closedAt(body, open)
            out += tokenRange(body, i, end)
            i = end
            continue
        }
        let labeled = isIdent(body, i + 1) && !body[i + 1].newlineBefore
        if tokenIn(body, i, ["break", "continue"]) && !labeled {
            out.append(like(t, .punct("break")))
            out.append(like(t, .ident(tokenIs(body, i, "break") ? all : one), false, true))
        } else {
            out.append(t)
        }
        i += 1
    }
    return out
}

extension PackDecl {
    // Its type parameters, `<First, each T: P>`.
    func parameters(_ tokens: [Token], _ counts: [Int]) -> [Token] {
        var made: [Token] = []
        for (from, to) in elementsOf(tokens, generics) {
            let isPack = tokenWord(tokens, from) == "each"
            let pack = isPack ? packs.firstIndex(of: tokenWord(tokens, from + 1)) : nil
            let count = pack.map { counts[$0] } ?? 1
            for k in 0..<count {
                if !made.isEmpty {
                    made.append(like(tokens[from], .punct(",")))
                }
                if pack != nil {
                    made.append(numbered(tokens[from + 1], tokenWord(tokens, from + 1), k))
                    made += tokenRange(tokens, from + 2, to)
                } else {
                    made += tokenRange(tokens, from, to)
                }
            }
        }
        return made.isEmpty ? [] : [tokens[generics.0]] + made + [tokens[generics.1]]
    }

    // The name of the copy of a type.
    func copied(_ counts: [Int]) -> String {
        return "\(name)\(renameMark)\(counts[0])"
    }

    // Its copy for packs with `counts` elements.
    func copy(_ tokens: [Token], _ counts: [Int]) throws -> [Token] {
        var names = PackNames(counts: counts, packs: packs)
        names.declare(tokens, params)
        let body = firstToken(tokens, params.1, to, "{") ?? to
        names.compare(tokenRange(tokens, generics.0, body))
        names.findTuples(tokenRange(tokens, params.1, to))
        let inside = tokenRange(tokens, params.1 + 1, to)
        for d in try packDecls(inside) where d.kind != .extend {
            for p in d.packs {
                names.foreign[p] = true
            }
            for (from, to) in elementsOf(inside, d.params) {
                let colon = colonOf(inside, from, to) ?? from
                let type = tokenRange(inside, colon, to)
                if hasToken(0, type.count, {
                    tokenWord(type, $0) == "each" && d.packs.contains(tokenWord(type, $0 + 1))
                }) {
                    names.foreign[tokenWord(inside, colon - 1)] = true
                }
            }
        }
        if kind == .function {
            var out = tokenRange(tokens, from, generics.0)
            out[0].newlineBefore = true
            out += parameters(tokens, counts)
            try names.writeParams(tokens, params, &out)
            return out + (try names.write(tokenRange(tokens, params.1, to)))
        }
        let new = copied(counts)
        var out = tokenRange(tokens, from, nameAt)
        out[0].newlineBefore = true
        out.append(like(tokens[nameAt], .ident(new)))
        if kind == .type {
            out += parameters(tokens, counts)
        }
        return out + (try renamedBare(try names.write(inside), name, new))
    }

    // The numbers of elements that the call whose `(` is at `open` gives.
    func counts(_ tokens: [Token], _ open: Int) -> [Int]? {
        if kind == .type {
            for takes in inits {
                if let counts = givenCounts(takes, 1, tokens, open) {
                    return counts
                }
            }
            return nil
        }
        return givenCounts(takes, packs.count, tokens, open)
    }

    // Whether a call of `n`, after a `.` or not, can mean it.
    func answers(_ n: String) -> Bool {
        return n == name || name == "init" && n == owner
    }

    // Where it was declared, and in which type.
    func place(_ tokens: [Token]) -> String {
        return "\(tokens[nameAt].at) \(owner)"
    }

    func key(_ tokens: [Token], _ counts: [Int]) -> String {
        return "\(place(tokens)) \(counts)"
    }
}

// The numbers of elements of `packs` packs that a call with the `(` at `open`
// gives what takes `takes`.
func givenCounts(_ takes: [PackParam], _ packs: Int, _ tokens: [Token], _ open: Int) -> [Int]? {
    let args = elementsOf(tokens, (open, closedAt(tokens, open) - 1))
    if args.contains(where: { expands(tokens, $0.0) }) {
        return nil
    }
    let labels: [String] = args.map { tokenIs(tokens, $0.0 + 1, ":") && $0.0 + 1 < $0.1 ? tokenWord(tokens, $0.0) : "" }
    var counts: [Int?] = Array(repeating: nil, count: packs)
    var at = 0
    for p in takes {
        let given = at < args.count && labels[at] == (p.label ?? "")
        if let k = p.tuple, given {
            let from = args[at].0 + (p.label == nil ? 0 : 2)
            if tokenIs(tokens, from, "(") && closedAt(tokens, from) == args[at].1 {
                counts[k] = elementsOf(tokens, (from, args[at].1 - 1)).count
            } else {
                switch tokens[from].tok {
                case .int, .str:
                    counts[k] = 1
                default:
                    break
                }
            }
        }
        at += given ? 1 : 0
        if p.packs.isEmpty {
            continue
        }
        let from = at
        while given && at < args.count && labels[at].isEmpty {
            at += 1
        }
        let count = (given ? 1 : 0) + at - from
        for k in p.packs {
            if let n = counts[k], n != count {
                return nil
            }
            counts[k] = count
        }
    }
    if at != args.count {
        return nil
    }
    let known = counts.compactMap { $0 }
    return known.count == packs ? known : nil
}

// `tokens` with `new` for `old` without type arguments.
func renamedBare(_ tokens: [Token], _ old: String, _ new: String) throws -> [Token] {
    var out: [Token] = []
    for i in 0..<tokens.count {
        let bare = (!tokenIs(tokens, i + 1, "<") || tokens[i + 1].spaceBefore) && !tokenIs(tokens, i - 1, ".")
        if bare && tokenWord(tokens, i) == old {
            out.append(like(tokens[i], .ident(new)))
        } else {
            out.append(try inInterpolations(tokens[i]) { try renamedBare($0, old, new) })
        }
    }
    return out
}

// A copy that something asks for: the number of a declaration, and those of
// the elements.
struct WantedCopy {
    let decl: Int
    let counts: [Int]
}

// The number of elements that the use of the type `d` at token `i` asks for,
// nil if that has to be found out later.
func typeCounts(_ tokens: inout [Token], _ i: Int, _ d: PackDecl) throws -> [Int]? {
    if tokenIs(tokens, i + 1, "<") && !tokens[i + 1].spaceBefore, let end = angleEnd(tokens, i + 1) {
        let list = elementsOf(tokens, (i + 1, end))
        if list.contains(where: { expands(tokens, $0.0) }) || list.count < d.others {
            return nil
        }
        if list.isEmpty {
            tokens = tokenRange(tokens, 0, i + 1) + tokenRange(tokens, end + 1, tokens.count)
        }
        return [list.count - d.others]
    }
    var open = i + 1
    if tokenIs(tokens, i + 1, ".") && tokenIs(tokens, i + 2, "init") {
        open = i + 3
    }
    if tokenIs(tokens, open, "(") && !tokenIs(tokens, i - 1, "func"), let counts = d.counts(tokens, open) {
        return counts
    }
    if tokenIs(tokens, i + 1, ":") && !tokens[i + 1].spaceBefore {
        // A label.
        return nil
    }
    throw packError(tokens[i], "'\(d.name)' without its type arguments is not supported yet here")
}

// Names the copies that `tokens` use, and adds them to `wanted`.
func findUses(_ given: [Token], _ decls: [PackDecl], _ wanted: inout [WantedCopy]) throws -> [Token] {
    var tokens = given
    var i = 0
    while i < tokens.count {
        if case .str(let parts) = tokens[i].tok {
            var out: [Part] = []
            for p in parts {
                if case .interp(let inner) = p {
                    out.append(.interp(try findUses(inner, decls, &wanted)))
                } else {
                    out.append(p)
                }
            }
            tokens[i] = like(tokens[i], .str(out))
        }
        var name = tokenWord(tokens, i)
        var open = i + 1
        if tokenIs(tokens, i, "init") && tokenIs(tokens, i - 1, ".") {
            name = "init"
        } else if tokenIs(tokens, i, "[") && i > 0 && !tokens[i].spaceBefore {
            name = "subscript"
            open = i
        }
        if name.isEmpty {
            i += 1
            continue
        }
        let call = open == i || tokenIs(tokens, open, "(") && !tokenIs(tokens, i - 1, "func")
        let member = tokenIs(tokens, i - 1, ".")
        for k in 0..<decls.count where decls[k].answers(name) {
            let d = decls[k]
            if d.kind == .function && call {
                if let counts = d.counts(tokens, open) {
                    wanted.append(WantedCopy(decl: k, counts: counts))
                }
            } else if d.kind == .type && (!member || !d.owner.isEmpty) {
                if let counts = try typeCounts(&tokens, i, d) {
                    tokens[i] = like(tokens[i], .ident(d.copied(counts)))
                    wanted.append(WantedCopy(decl: k, counts: counts))
                }
            }
        }
        i += 1
    }
    return tokens
}

// The copies of the extensions of the types among `wanted`.
func ofExtensions(_ wanted: [WantedCopy], _ decls: [PackDecl]) -> [WantedCopy] {
    var out: [WantedCopy] = []
    for w in wanted where decls[w.decl].kind == .type {
        for k in 0..<decls.count where decls[k].kind == .extend && decls[k].name == decls[w.decl].name {
            out.append(WantedCopy(decl: k, counts: w.counts))
        }
    }
    return out
}

// Replaces what has packs in `given`.
func expandPacks(_ given: [Token]) throws -> [Token] {
    if !hasToken(0, given.count, { tokenWord(given, $0) == "each" }) {
        return given
    }
    var tokens = try splitEnds(given)
    var made: [String: Bool] = [:]
    // What there is one copy of at least.
    var used: [String: Bool] = [:]
    while true {
        let decls = try packDecls(tokens)
        if decls.isEmpty {
            return tokens
        }
        var wanted: [WantedCopy] = []
        // What is between them.
        var between: [[Token]] = []
        var at = 0
        for d in decls {
            between.append(try findUses(tokenRange(tokens, at, d.from), decls, &wanted))
            at = d.to
        }
        between.append(try findUses(tokenRange(tokens, at, tokens.count), decls, &wanted))
        wanted += ofExtensions(wanted, decls)
        var new: [WantedCopy] = []
        for w in wanted {
            let key = decls[w.decl].key(tokens, w.counts)
            if made[key] == nil {
                made[key] = true
                new.append(w)
            }
        }
        if new.isEmpty {
            // What nothing uses is checked, too.
            for k in 0..<decls.count
            where new.isEmpty && decls[k].kind != .extend && used[decls[k].place(tokens)] == nil {
                let counts = decls[k].packs.map { _ in uncalledCount }
                new.append(WantedCopy(decl: k, counts: counts))
                new += ofExtensions(new, decls)
                made[decls[k].key(tokens, counts)] = true
            }
        }
        if made.count > mostCopies {
            let d = decls[new[0].decl]
            throw packError(
                tokens[d.nameAt], "'\(d.name)' uses itself with ever more arguments, which is not supported")
        }
        var copies: [[Token]] = Array(repeating: [], count: decls.count)
        for w in new {
            used[decls[w.decl].place(tokens)] = true
            copies[w.decl] += try decls[w.decl].copy(tokens, w.counts)
        }
        var out: [Token] = []
        for k in 0..<between.count {
            var part = between[k]
            if k > 0 {
                if !new.isEmpty {
                    out += tokenRange(tokens, decls[k - 1].from, decls[k - 1].to)
                }
                out += copies[k - 1]
                if !part.isEmpty {
                    part[0].newlineBefore = true
                }
            }
            out += part
        }
        tokens = out
        if new.isEmpty {
            return tokens
        }
    }
}

// The same for a program of several files.
func expandPacks(_ files: [[Token]]) throws -> [[Token]] {
    var out: [[Token]] = []
    var one: [Token] = []
    // (Each ends with its `.eof`.)
    for t in try expandPacks(files.flatMap { $0 }) {
        one.append(t)
        if isEnd(t) {
            out.append(one)
            one = []
        }
    }
    return out
}
