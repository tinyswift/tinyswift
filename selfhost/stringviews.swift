// `s.utf8`, `s.utf16` and `s.unicodeScalars` are arrays, which is fast and
// makes no difference to most programs. Where a program may use the view's
// indices or its type, as in `s.utf8[i]` and `let bytes = s.utf8`, they
// become the views of the library before parsing. As src/string_views.rs.
let stringViews = [("utf8", "__utf8View"), ("utf16", "__utf16View"), ("unicodeScalars", "__scalarView")]

let stringViewTypes = [
    ("String", "UTF8View", "__UTF8View"), ("String", "UTF16View", "__UTF16View"),
    ("String", "UnicodeScalarView", "__ScalarView"), ("Substring", "UTF8View", "__UTF8Part"),
    ("Substring", "UTF16View", "__UTF16View"), ("Substring", "UnicodeScalarView", "__ScalarPart"),
]

// Members that give the same for an array and for a view.
let sameInViews = [
    "span", "count", "isEmpty", "map", "flatMap", "compactMap", "reduce", "forEach", "contains", "allSatisfy",
    "elementsEqual", "enumerated", "reversed", "sorted", "min", "max", "first", "last", "starts",
    "lexicographicallyPrecedes", "randomElement", "shuffled", "filter", "withContiguousStorageIfAvailable",
    "underestimatedCount",
]

// Functions and labels whose argument can be either.
let viewTakers = ["Array", "Data", "Set", "ContiguousArray", "ArraySlice", "zip"]
let viewLabels = ["decoding", "contentsOf", "elementsEqual", "with"]

// Whether the argument that `.utf8` at `dot` ends goes to something that
// takes arrays and views alike.
func goesToEither(_ tokens: [Token], _ dot: Int) -> Bool {
    var depth = 0
    var start = -1
    var open = dot - 1
    while open >= 0 {
        let t = tokens[open]
        if isPunctToken(t, in: [")", "]", "}"]) {
            depth += 1
        } else if isPunctToken(t, in: ["(", "[", "{"]) {
            if depth == 0 {
                break
            }
            depth -= 1
        } else if depth == 0 && start < 0 && isPunctToken(t, ",") {
            start = open + 1
        }
        open -= 1
    }
    if open <= 0 || !isPunctToken(tokens[open], "(") {
        return false
    }
    if start < 0 {
        start = open + 1
    }
    if start + 1 < tokens.count && isPunctToken(tokens[start + 1], ":") {
        return viewLabels.contains(identText(tokens[start]))
    }
    if tokens[open].newlineBefore {
        return false
    }
    // `[UInt8](s.utf8)`
    if isPunctToken(tokens[open - 1], "]") && open >= 4 && isPunctToken(tokens[open - 3], "[") {
        return true
    }
    return viewTakers.contains(identText(tokens[open - 1])) && !(open > 1 && isPunctToken(tokens[open - 2], "."))
}

// Whether the view that `.utf8` at `dot` asks for can be an array.
func canBeArray(_ tokens: [Token], _ dot: Int, _ scalars: Bool) -> Bool {
    if dot + 2 >= tokens.count {
        return false
    }
    let next = tokens[dot + 2]
    if isPunctToken(next, ".") {
        let member = dot + 3 < tokens.count ? identText(tokens[dot + 3]) : ""
        return sameInViews.contains(member) && !(scalars && member == "filter")
    }
    if isPunctToken(next, "{") {
        return !next.newlineBefore
    }
    if isPunctToken(next, in: [")", ","]) {
        return goesToEither(tokens, dot)
    }
    return isPunctToken(next, "where")
}

// Whether `.name` after `t` asks a value for a member.
func isValueToken(_ t: Token) -> Bool {
    switch t.tok {
    case .ident(let n):
        return n != "await" && n != "try" && !(n.first { $0 != "_" } ?? "a").isUppercase
    case .str:
        return true
    default:
        return isPunctToken(t, in: ["self", ")", "]", "}", "!", "?", "\\"])
    }
}

// The names of `stringViews` that are members or cases of the types in
// `tokens`.
func ownViewNames(_ tokens: [Token]) -> [String] {
    var found: [String] = []
    // Whether the braces around a token are those of a type.
    var types = [false]
    var isType = false
    for i in tokens.indices {
        let t = tokens[i]
        if isPunctToken(t, in: ["struct", "enum"]) || ["class", "extension", "protocol", "actor"].contains(identText(t)) {
            isType = true
        } else if isPunctToken(t, "{") {
            types.append(isType)
            isType = false
        } else if isPunctToken(t, "}") {
            if types.count > 1 {
                types.removeLast()
            }
        } else if types[types.count - 1] && i + 1 < tokens.count && isPunctToken(t, in: ["let", "var", "case", ","]) {
            let name = identText(tokens[i + 1])
            if name == "utf8" || name == "utf16" || name == "unicodeScalars" {
                found.append(name)
            }
        }
    }
    return found
}

// The names that `tokens` declare as strings: `name: String`, `name = "..."`.
func stringNames(_ tokens: [Token]) -> [String] {
    let text = ["String", "Substring", "StringProtocol"]
    var found: [String] = []
    for i in 1..<Swift.max(tokens.count - 2, 1) {
        var declares = false
        if isPunctToken(tokens[i], ":") {
            let type = identText(tokens[i + 1])
            declares = text.contains(type) || (type == "inout" && text.contains(identText(tokens[i + 2])))
        } else if isPunctToken(tokens[i], "="), case .str = tokens[i + 1].tok {
            declares = true
        }
        let name = identText(tokens[i - 1])
        if declares && !name.isEmpty {
            found.append(name)
        }
    }
    return found
}

struct ViewNames {
    // Those of `stringViews` that are members of the program's types, too.
    // They ask for a view only where the name before them is one of `strings`.
    let own: [String]
    let strings: [String]
    // Whether the program names the type of `s.unicodeScalars`.
    let typed: Bool
}

// Replaces them.
func expandStringViews(_ files: inout [[Token]]) {
    for f in files.indices {
        var used = false
        for name in ["utf8", "utf16", "unicodeScalars", "UTF8View", "UTF16View", "UnicodeScalarView"] {
            used = used || hasWord([files[f]], name, [])
        }
        if used {
            let own = ownViewNames(files[f])
            let names = ViewNames(
                own: own, strings: own.isEmpty ? [] : stringNames(files[f]),
                typed: hasWord([files[f]], "UnicodeScalarView", []))
            expandViewsIn(&files[f], names)
        }
    }
}

func expandViewsIn(_ tokens: inout [Token], _ names: ViewNames) {
    var i = 0
    while i < tokens.count {
        if case .str(let parts) = tokens[i].tok {
            var new: [Part] = []
            var nested = false
            for p in parts {
                if case .interp(var inner) = p {
                    nested = true
                    expandViewsIn(&inner, names)
                    new.append(.interp(inner))
                } else {
                    new.append(p)
                }
            }
            if nested {
                tokens[i] = tokens[i].given(.str(new))
            }
        }
        if i > 0 && i + 1 < tokens.count && isPunctToken(tokens[i], ".") {
            let name = identText(tokens[i + 1])
            let before = tokens[i - 1]
            for (n, view) in stringViews where n == name {
                var isText = !names.own.contains(name) || names.strings.contains(identText(before))
                if case .str = before.tok {
                    isText = true
                }
                if isText && isValueToken(before) && !canBeArray(tokens, i, names.typed && name == "unicodeScalars") {
                    tokens[i + 1] = tokens[i + 1].given(.ident(view))
                }
            }
            var type = ""
            let of = identText(before)
            for (t, n, view) in stringViewTypes where n == name && t == of && !(i > 1 && isPunctToken(tokens[i - 2], ".")) {
                type = view
            }
            if !type.isEmpty {
                let end = tokens[i + 1].end
                tokens[i - 1] = before.given(.ident(type))
                tokens[i - 1].end = end
                tokens.removeSubrange(i...(i + 1))
                continue
            }
        }
        i += 1
    }
}

extension Token {
    // The token `tok` in this one's place.
    func given(_ tok: Tok) -> Token {
        var t = Token(tok: tok, newlineBefore: newlineBefore, spaceBefore: spaceBefore, at: at, end: end)
        t.mainActor = mainActor
        return t
    }
}
