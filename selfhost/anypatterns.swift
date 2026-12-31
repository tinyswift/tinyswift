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
    var k = 0
    while k + 3 < tokens.count {
        let isCatch = identText(tokens[k]) == "catch"
        if isCatch || isPunctToken(tokens[k], "case") {
            expandAnyPattern(&tokens, k + 1, isCatch ? "{" : ":")
        }
        k += 1
    }
}

func expandAnyPattern(_ tokens: inout [Token], _ start: Int, _ body: String) {
    // `let s as any P` or `is any P`
    let binds = isPunctToken(tokens[start], "let") || isPunctToken(tokens[start], "var")
    var from = start + 1
    if binds && wordText(tokens, start + 2) == "as" {
        from = start + 3
    } else if wordText(tokens, start) != "is" {
        return
    }
    guard wordText(tokens, from) == "any", let typeEnd = patternEnd(tokens, from, [body, "where", ",", "="]) else {
        return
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
