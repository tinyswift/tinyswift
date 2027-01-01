// Patterns that ask for an `any P`. Before parsing,
//
//     case let s as any Shape where s.area > 2: show(s)
//
// becomes the following, and so do the clauses of a `catch`:
//
//     case let $c where $c is any Shape && { (s: any Shape) -> Bool in s.area > 2 }($c as! any Shape):
//         let s = $c as! any Shape; show(s)
//
// As src/any_patterns.rs.

// Where the pattern or condition that starts at `from` ends: at the first
// token outside brackets that is in `stop`.
func patternEnd(_ tokens: [Token], _ from: Int, _ stop: [String]) -> Int? {
    var depth = 0
    var choices = 0
    for k in from..<tokens.count {
        let t = tokens[k]
        var text = ""
        if case .punct(let p) = t.tok {
            text = p
        }
        if depth == 0 && stop.contains(text) && (choices == 0 || text != ":") {
            return k
        }
        if depth == 0 && text == "?" && t.spaceBefore {
            choices += 1
        } else if depth == 0 && text == ":" {
            choices -= 1
        }
        depth += bracketStep(t)
        if depth < 0 {
            return nil
        }
    }
    return nil
}

// Rewrites the patterns of this kind in `tokens`.
func expandAnyPatterns(_ tokens: inout [Token]) {
    // An `Any` that holds an optional (`x as Any`) matches what that holds,
    // and a number in JSON is of every type of numbers.
    var ofOptionals = tokens.contains { identText($0) == "JSONSerialization" }
    for i in tokens.indices.dropLast() where wordText(tokens, i) == "as" && wordText(tokens, i + 1) == "Any" {
        ofOptionals = true
    }
    var k = 0
    while k + 3 < tokens.count {
        let isCatch = identText(tokens[k]) == "catch"
        if isCatch || isPunctToken(tokens[k], "case") {
            expandAnyPattern(&tokens, k + 1, isCatch ? "{" : ":", ofOptionals)
        }
        k += 1
    }
}

func expandAnyPattern(_ tokens: inout [Token], _ start: Int, _ body: String, _ ofOptionals: Bool) {
    // `let s as any P` or `is any P`, and the same with `[T]`
    let binds = isPunctToken(tokens[start], "let") || isPunctToken(tokens[start], "var")
    var from = start + 1
    if binds && wordText(tokens, start + 2) == "as" {
        from = start + 3
    } else if wordText(tokens, start) != "is" {
        return
    }
    // (An `Any` that holds a `[Int]` matches `[Any]`, too.)
    let isCollection = from < tokens.count && isPunctToken(tokens[from], "[")
    let isPlain = isCollection || wordText(tokens, from) == "any"
    guard isPlain || (ofOptionals && body == ":"), let typeEnd = patternEnd(tokens, from, [body, "where", ",", "="]) else {
        return
    }
    if !isPlain {
        for k in from..<typeEnd where wordText(tokens, k).isEmpty && !isPunctToken(tokens[k], ".") {
            return
        }
    }
    let guarded = isPunctToken(tokens[typeEnd], "where")
    var done = typeEnd
    if guarded {
        guard let end = patternEnd(tokens, typeEnd + 1, [body]) else {
            return
        }
        done = end
    }
    if !isPunctToken(tokens[done], body) {
        return
    }
    let at = tokens[start].at
    let to = tokens[start].end
    let type = Array(tokens[from..<typeEnd])
    var out = quotedTokens("let ts__c where ts__c is", at, to) + type
    if guarded {
        let test = tokens[(typeEnd + 1)..<done]
        out += quotedTokens("&& ", at, to)
        if binds {
            out += quotedTokens("({ (", at, to)
            out.append(tokens[start + 1])
            out += quotedTokens(":", at, to) + type + quotedTokens(") -> Bool in", at, to)
            out += test
            out += quotedTokens("})(ts__c as!", at, to) + type
        } else {
            out += quotedTokens("(", at, to)
            out += test
        }
        out += quotedTokens(")", at, to)
    }
    out.append(tokens[done])
    if binds {
        out.append(tokens[start])
        out.append(tokens[start + 1])
        out += quotedTokens("= ts__c as!", at, to) + type + quotedTokens(";", at, to)
    }
    let first = out[0]
    out[0] = Token(tok: first.tok, newlineBefore: false, spaceBefore: true, at: first.at, end: first.end)
    tokens = Array(tokens[..<start]) + out + Array(tokens[(done + 1)...])
}

// Whether `e` is the variable of a rewritten pattern.
func isNamePattern(_ e: Expr) -> Bool {
    if case .name("$c") = e.kind {
        return true
    }
    return false
}

// The library's other names for built-in types.
let libraryAliases = [
    ("TimeInterval", "Double"), ("IntegerLiteralType", "Int"), ("FloatLiteralType", "Double"),
    ("BooleanLiteralType", "Bool"), ("StringLiteralType", "String"),
]

// Whether `files` have the word `word`; after one of `before`, if there are
// any.
func hasWord(_ files: [[Token]], _ word: String, _ before: [String]) -> Bool {
    for tokens in files {
        for i in tokens.indices where identText(tokens[i]) == word {
            if before.isEmpty {
                return true
            }
            if i > 0 && before.contains(where: { identText(tokens[i - 1]) == $0 || isPunctToken(tokens[i - 1], $0) }) {
                return true
            }
        }
    }
    return false
}

// `IndexingIterator<[Int]>` is written as `[Int].Iterator`.
func expandIterators(_ tokens: inout [Token]) {
    var i = 0
    while i + 1 < tokens.count {
        if identText(tokens[i]) != "IndexingIterator" || !isPunctToken(tokens[i + 1], "<")
            || (i > 0 && isPunctToken(tokens[i - 1], "."))
        {
            i += 1
            continue
        }
        var open = 0
        var end = i + 1
        while end < tokens.count {
            if isPunctToken(tokens[end], "<") {
                open += 1
            } else if isPunctToken(tokens[end], ">") {
                open -= 1
            } else if isPunctToken(tokens[end], ">>") {
                open -= 2
            }
            if open <= 0 {
                break
            }
            end += 1
        }
        if end == tokens.count {
            return
        }
        let last = tokens[end]
        func made(_ tok: Tok) -> Token {
            return Token(tok: tok, newlineBefore: false, spaceBefore: false, at: last.at, end: last.end)
        }
        var new = [made(.punct(".")), made(.ident("Iterator"))]
        if isPunctToken(last, ">>") {
            new.insert(made(.punct(">")), at: 0)
        }
        tokens.replaceSubrange(end...end, with: new)
        let first = tokens[i]
        let next = tokens[i + 2]
        tokens[i + 2] = Token(
            tok: next.tok, newlineBefore: first.newlineBefore, spaceBefore: first.spaceBefore, at: next.at, end: next.end)
        tokens.removeSubrange(i..<i + 2)
    }
}

// `String.UnicodeScalarView` is an array here: `[Unicode.Scalar]`.
func expandScalarViews(_ tokens: inout [Token]) {
    var i = 2
    while i < tokens.count {
        if identText(tokens[i]) == "UnicodeScalarView" && isPunctToken(tokens[i - 1], ".")
            && identText(tokens[i - 2]) == "String" && (i == 2 || !isPunctToken(tokens[i - 3], "."))
        {
            let t = tokens[i - 2]
            var new = quotedTokens("[Unicode.Scalar]", t.at, t.end)
            new[0] = Token(
                tok: new[0].tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end)
            tokens.replaceSubrange((i - 2)...i, with: new)
        }
        i += 1
    }
}

// `TimeInterval(5)`, `IntegerLiteralType.max`: these names become those of
// the types. As src/library_aliases.rs.
func expandLibraryAliases(_ files: inout [[Token]]) {
    if hasWord(files, "UnicodeScalarView", []) {
        for f in files.indices {
            expandScalarViews(&files[f])
        }
    }
    let declaring = ["struct", "enum", "func", "class", "actor", "protocol", "typealias", "associatedtype"]
    if hasWord(files, "IndexingIterator", []) && !hasWord(files, "IndexingIterator", declaring) {
        for f in files.indices {
            expandIterators(&files[f])
        }
    }
    for (alias, name) in libraryAliases {
        if !hasWord(files, alias, []) || hasWord(files, alias, declaring)
            || (alias == "TimeInterval" && !hasWord(files, "Foundation", []))
        {
            continue
        }
        for f in files.indices {
            for i in files[f].indices.dropLast() where identText(files[f][i]) == alias {
                let next = files[f][i + 1]
                // (`TimeInterval` is an alias in the library's source, too.)
                let isCalled = !next.newlineBefore && (isPunctToken(next, "(") || isPunctToken(next, "."))
                if (alias == "TimeInterval" && !isCalled) || (i > 0 && isPunctToken(files[f][i - 1], "."))
                {
                    continue
                }
                let t = files[f][i]
                files[f][i] = Token(
                    tok: .ident(name), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end)
            }
        }
    }
}
