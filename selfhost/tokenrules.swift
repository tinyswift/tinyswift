// What Swift rejects that shows in a program's tokens alone, ported from
// src/token_rules.rs: words that cannot be names, stray semicolons, and
// modifiers and attributes that do not go with what follows them. The
// parser is lenient about these.

// Words that name something only in backquotes. (The others are keywords
// of the lexer's.)
let reservedWords = [
    "Any", "Self", "associatedtype", "class", "deinit", "extension", "fileprivate", "internal", "operator",
    "precedencegroup", "private", "protocol", "public", "typealias",
]

// The attributes of types that Swift knows and that say nothing here, or
// that the parser reads.
let typeAttributes = [
    "@escaping", "@autoclosure", "@Sendable", "@MainActor", "@convention", "@concurrent", "@preconcurrency", "@safe",
]

// The modifiers that can follow another one.
let ruledModifiers = [
    "final", "override", "static", "lazy", "weak", "unowned", "nonisolated", "required", "convenience", "public",
    "private", "fileprivate", "internal", "package", "nonmutating", "open",
]

// `tokens` without the `try` and `await` in front of an `if` or `switch`:
// they mean nothing there.
func unmarkBranches(_ tokens: [Token]) -> [Token] {
    var kept: [Token] = []
    var marks: [Token] = []
    for t in tokens {
        if case .ident(let n) = t.tok, n == "try" || n == "await" {
            if marks.isEmpty, let last = kept.last, isPunctToken(last, ".") {
                kept.append(t)
            } else {
                marks.append(t)
            }
            continue
        }
        if let first = marks.first {
            let before = marks
            marks.removeAll()
            if isPunctToken(t, "if") || isPunctToken(t, "switch") {
                var moved = Token(
                    tok: t.tok, newlineBefore: t.newlineBefore || first.newlineBefore,
                    spaceBefore: t.spaceBefore || first.spaceBefore, at: t.at, end: t.end)
                moved.mainActor = t.mainActor
                kept.append(moved)
                continue
            }
            kept += before
        }
        kept.append(t)
    }
    return kept + marks
}

struct TokenRules {
    let tokens: [Token]

    func word(_ i: Int) -> String {
        return i >= 0 && i < tokens.count ? identText(tokens[i]) : ""
    }

    func isPunct(_ i: Int, _ p: String) -> Bool {
        return i >= 0 && i < tokens.count && isPunctToken(tokens[i], p)
    }

    func error(_ i: Int, _ message: String) -> ParseError {
        return ParseError(message: message, at: tokens[i].at, end: tokens[i].end)
    }

    // Whether the word at `i` is in backquotes.
    func quoted(_ i: Int) -> Bool {
        return tokens[i].end - tokens[i].at > word(i).count
    }

    // The declared name at `i`: an identifier that is not a reserved word,
    // nor an operator in backquotes.
    func name(_ i: Int) throws {
        let n = word(i)
        if n.isEmpty {
            return
        }
        if !quoted(i) && reservedWords.contains(n) {
            throw error(i, "keyword '\(n)' cannot be used as an identifier here")
        }
        if quoted(i) {
            for c in n where !"/=-+!*%<>&|^~?.".contains(c) {
                return
            }
            throw error(i, "expected pattern")
        }
    }

    func check() throws {
        // For each open brace: whether an enum's body, in which `case`
        // declares.
        var enums = [false]
        var enumNext = false
        for i in 0..<tokens.count {
            switch tokens[i].tok {
            case .punct(let p):
                switch p {
                case "{":
                    enums.append(enumNext)
                    enumNext = false
                case "}":
                    if enums.count > 1 {
                        _ = enums.removeLast()
                    }
                case ";":
                    if i == 0 || isPunct(i - 1, "{") || isPunct(i - 1, ";") || isEnd(i - 1) {
                        throw error(i, "';' statements are not allowed")
                    }
                case "enum":
                    enumNext = true
                    try name(i + 1)
                case "struct", "func", "let", "var":
                    try name(i + 1)
                case "case":
                    if enums[enums.count - 1] {
                        try name(i + 1)
                    }
                default:
                    break
                }
            case .ident(let w):
                try wordAt(i, w)
            default:
                break
            }
        }
    }

    func isEnd(_ i: Int) -> Bool {
        if case .eof = tokens[i].tok {
            return true
        }
        return false
    }

    func wordAt(_ i: Int, _ w: String) throws {
        switch w {
        case "#error":
            if isPunct(i + 1, "(") {
                var message = "expected a string"
                if case .str(let parts) = tokens[i + 2].tok {
                    message = "expected a string without interpolation"
                    if parts.count == 1, case .lit(let s) = parts[0] {
                        message = s
                    }
                }
                throw error(i, message)
            }
        case "protocol", "typealias", "associatedtype":
            if !isPunct(i - 1, ".") {
                try name(i + 1)
            }
        case "open":
            try open(i)
        case "final":
            try final_(i)
        case "inout":
            if isPunct(i + 2, ":") && !word(i + 1).isEmpty && !quoted(i) && (isPunct(i - 1, "(") || isPunct(i - 1, ",")) {
                throw error(
                    i,
                    "'inout' before a parameter name is not allowed, place it before the parameter type instead")
            }
        case "indirect":
            if isPunct(i + 1, "case") {
                try indirect_(i)
            }
        default:
            break
        }
    }

    // `open`, the modifier: for classes, and what subclasses can override.
    func open(_ i: Int) throws {
        var isStatic = false
        var j = i + 1
        while j < tokens.count && !tokens[j].newlineBefore {
            let w = word(j)
            if w == "static" {
                isStatic = true
            } else if ruledModifiers.contains(w) {
            } else if isStatic && (isPunct(j, "func") || isPunct(j, "var") || isPunct(j, "let")) {
                throw error(i, "static declarations are implicitly 'final'; use 'public' instead of 'open'")
            } else if isPunct(j, "struct") || isPunct(j, "enum") || isPunct(j, "init") || w == "actor" || w == "protocol" {
                throw error(i, "only classes and overridable class members can be declared 'open'; use 'public'")
            } else {
                return
            }
            j += 1
        }
    }

    // `final`, the modifier: not for initializers.
    func final_(_ i: Int) throws {
        var j = i + 1
        while ruledModifiers.contains(word(j)) {
            j += 1
        }
        if isPunct(j, "init") {
            throw error(i, "'final' modifier cannot be applied to this declaration")
        }
    }

    // `indirect case A(T), B(T)`: every case has something to put elsewhere.
    func indirect_(_ i: Int) throws {
        var j = i + 2
        while !word(j).isEmpty {
            if !isPunct(j + 1, "(") {
                throw error(i, "enum case '\(word(j))' without associated value cannot be 'indirect'")
            }
            var depth = 0
            j += 1
            while j < tokens.count {
                j += 1
                if isPunct(j - 1, "(") {
                    depth += 1
                } else if isPunct(j - 1, ")") {
                    if depth == 1 {
                        break
                    }
                    depth -= 1
                }
            }
            if !isPunct(j, ",") {
                return
            }
            j += 1
        }
    }
}

// `filter { ... }` in `extension Sequence { ... }` gives an array, whatever
// `filter` the type has that the extension is used with: it becomes
// `__tsFiltered(self) { ... }`.
func plainFilters(_ files: inout [[Token]]) {
    if !hasWord(files, "filter", []) || hasWord(files, "filter", ["func"]) {
        return
    }
    for f in files.indices {
        plainFiltersIn(&files[f])
    }
}

func plainFiltersIn(_ tokens: inout [Token]) {
    let sequences = ["Sequence", "Collection", "BidirectionalCollection", "RandomAccessCollection", "MutableCollection"]
    var i = 0
    while i + 2 < tokens.count {
        if wordText(tokens, i) != "extension" || !sequences.contains(wordText(tokens, i + 1)) {
            i += 1
            continue
        }
        var open = i + 2
        while open < tokens.count && !isPunctToken(tokens[open], "{") {
            open += 1
        }
        if open == tokens.count {
            return
        }
        let end = closingBracket(tokens, open)
        var out: [Token] = []
        var k = open
        while k < end {
            let t = tokens[k]
            k += 1
            let closes = isPunctToken(tokens[k], "{")
            let given = (closes || isPunctToken(tokens[k], "(")) && !tokens[k].newlineBefore
            let n = out.count
            let isMember = n > 0 && isPunctToken(out[n - 1], ".")
            let ofSelf = isMember && n > 1 && isPunctToken(out[n - 2], "self") && !(n > 2 && isPunctToken(out[n - 3], "."))
            if identText(t) != "filter" || !given || (isMember && !ofSelf) {
                out.append(t)
                continue
            }
            var first = t
            if ofSelf {
                first = out[n - 2]
                out.removeLast(2)
            }
            // (Its own `(` is the one of the call.)
            if !closes {
                k += 1
            }
            var new = quotedTokens(closes ? "__tsFiltered(self)" : "__tsFiltered(self,", t.at, t.end)
            new[0].newlineBefore = first.newlineBefore
            out += new
        }
        i = open + out.count
        tokens.replaceSubrange(open..<end, with: out)
    }
}
