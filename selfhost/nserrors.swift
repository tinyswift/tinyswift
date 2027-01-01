// `catch let e as NSError where e.code == 4 { ... }` catches every error
// that the test holds for: another one than an `NSError` becomes one. As
// src/ns_errors.rs. (For `x as NSError` see `asFoundationError`.)
func expandFoundationErrors(_ files: inout [[Token]]) {
    let name = "NSError"
    if !hasWord(files, name, []) || hasWord(files, name, ["class", "struct", "typealias"]) {
        return
    }
    for f in files.indices {
        expandCaughtErrors(&files[f], name)
    }
}

func expandCaughtErrors(_ tokens: inout [Token], _ type: String) {
    var i = 0
    while i + 5 < tokens.count {
        let caught =
            wordText(tokens, i) == "catch" && isPunctToken(tokens[i + 1], "let") && wordText(tokens, i + 3) == "as"
            && wordText(tokens, i + 4) == type
        let name = wordText(tokens, i + 2)
        if !caught || name.isEmpty {
            i += 1
            continue
        }
        // (A `{` in the condition is a closure's, in parentheses.)
        var depth = 0
        var open = i + 5
        while open < tokens.count && (depth > 0 || !isPunctToken(tokens[open], "{")) {
            if isPunctToken(tokens[open], "(") || isPunctToken(tokens[open], "[") {
                depth += 1
            } else if isPunctToken(tokens[open], ")") || isPunctToken(tokens[open], "]") {
                depth -= 1
            }
            open += 1
        }
        if open == tokens.count {
            return
        }
        let e = tokens[i + 2]
        var new = quotedTokens("ts__ns", e.at, e.end)
        new += caughtAs(Array(tokens[(i + 5)..<open]), name)
        new.append(tokens[open])
        var first = tokens[i + 1]
        first.newlineBefore = true
        new.append(first)
        new.append(e)
        new += quotedTokens("= __tsNSError(ts__ns)", e.at, e.end)
        if open + 1 < tokens.count {
            tokens[open + 1].newlineBefore = true
        }
        tokens.replaceSubrange((i + 2)...open, with: new)
        i += 2 + new.count
    }
}

// `tokens` with the `NSError` of what is caught for `name`.
func caughtAs(_ tokens: [Token], _ name: String) -> [Token] {
    var out: [Token] = []
    for (k, t) in tokens.enumerated() {
        if case .str(let parts) = t.tok {
            var new: [Part] = []
            for p in parts {
                if case .interp(let inner) = p {
                    new.append(.interp(caughtAs(inner, name)))
                } else {
                    new.append(p)
                }
            }
            out.append(
                Token(tok: .str(new), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end))
        } else if identText(t) == name && (k == 0 || !isPunctToken(tokens[k - 1], ".")) {
            out += quotedTokens("__tsNSError(ts__ns)", t.at, t.end)
        } else {
            out.append(t)
        }
    }
    return out
}
