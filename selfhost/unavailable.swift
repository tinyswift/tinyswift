// `@available(*, unavailable)`: the declaration after it is dropped before
// anything looks at it, so that nothing can use it. What it declares is
// remembered, for the error where something does (`explained`), as in
// src/unavailable.rs.

struct UnavailableNames {
    // The names of the dropped declarations, with the messages given for them.
    var messages: [String: String] = [:]

    // The message `text` of an error, where it is about one of them.
    func explained(_ text: String) -> String? {
        let scope = " in scope"
        var named = ""
        if text.hasPrefix("cannot find ") && text.hasSuffix(scope) {
            named = lastQuoted(text)
        } else if text.contains(" has no member '") {
            named = lastQuoted(text)
        }
        guard let message = messages[named] else {
            return nil
        }
        return message.isEmpty ? "'\(named)' is unavailable" : "'\(named)' is unavailable: \(message)"
    }

    func lastQuoted(_ text: String) -> String {
        let parts = text.split(separator: "'", omittingEmptySubsequences: false)
        return parts.count > 1 ? String(parts[parts.count - 2]) : ""
    }

    // The name of the enum that `tokens` end in.
    func enumAround(_ tokens: [Token]) -> String {
        var depth = 0
        for i in tokens.indices.reversed() {
            if isPunctToken(tokens[i], "}") {
                depth += 1
            } else if isPunctToken(tokens[i], "{") {
                depth -= 1
            } else if depth < 0 && isPunctToken(tokens[i], "enum") {
                return identText(tokens[i + 1])
            }
        }
        return ""
    }

    // Drops the unavailable declarations from `tokens`.
    mutating func drop(_ tokens: [Token]) -> [Token] {
        var found = false
        for i in 0..<tokens.count where attribute(tokens, i) != nil {
            found = true
        }
        if !found {
            return tokens
        }
        var out: [Token] = []
        var i = 0
        while i < tokens.count {
            guard let (end, message) = attribute(tokens, i) else {
                out.append(tokens[i])
                i += 1
                continue
            }
            let newline = tokens[i].newlineBefore
            guard let at = modifiersEnd(tokens, end) else {
                i = after(tokens, end, newline, &out)
                continue
            }
            // Attributes before it on the same declaration go, too.
            while let last = out.last, identText(last).hasPrefix("@") {
                out.removeLast()
            }
            var name = at + 1 < tokens.count ? identText(tokens[at + 1]) : ""
            if isPunctToken(tokens[at], "init") {
                name = "init"
            } else if identText(tokens[at]) == "subscript" {
                name = "subscript"
            } else if identText(tokens[at]) == "extension" {
                name = ""
            }
            if !name.isEmpty {
                messages[name] = message
            }
            if isPunctToken(tokens[at], "case") {
                messages["case " + enumAround(out)] = ""
            }
            i = declarationEnd(tokens, at)
            if i < tokens.count && isPunctToken(tokens[i], ";") {
                i += 1
            }
            i = after(tokens, i, newline, &out)
        }
        return out
    }

    // Adds token `i` to `out` if it now starts a line, and gives the next one.
    func after(_ tokens: [Token], _ i: Int, _ newline: Bool, _ out: inout [Token]) -> Int {
        if i >= tokens.count || !newline || tokens[i].newlineBefore {
            return i
        }
        var next = tokens[i]
        next.newlineBefore = true
        out.append(next)
        return i + 1
    }

    func has(_ tokens: [Token], _ i: Int, _ p: String) -> Bool {
        return i < tokens.count && isPunctToken(tokens[i], p)
    }

    // The end of `@available(*, unavailable, message: "...")` at token `i`,
    // and its message.
    func attribute(_ tokens: [Token], _ i: Int) -> (Int, String)? {
        if identText(tokens[i]) != "@available" || !has(tokens, i + 1, "(") || !has(tokens, i + 2, "*")
            || !has(tokens, i + 3, ",") || i + 4 >= tokens.count || identText(tokens[i + 4]) != "unavailable"
        {
            return nil
        }
        var at = i + 5
        var message = ""
        while has(tokens, at, ",") && has(tokens, at + 2, ":") {
            guard at + 3 < tokens.count, case .str(let parts) = tokens[at + 3].tok else {
                return nil
            }
            if identText(tokens[at + 1]) == "message" && parts.count == 1, case .lit(let s) = parts[0] {
                message = s
            }
            at += 4
        }
        return has(tokens, at, ")") ? (at + 1, message) : nil
    }

    // The end of the attributes and modifiers at token `i`, unless one of
    // them says that something else asks for the declaration.
    func modifiersEnd(_ tokens: [Token], _ start: Int) -> Int? {
        var i = start
        while i < tokens.count {
            let word = identText(tokens[i])
            if word == "required" || word == "override" {
                return nil
            }
            let onClass = word == "class" && (has(tokens, i + 1, "func") || has(tokens, i + 1, "var"))
            if !onClass
                && ["class", "actor", "protocol", "typealias", "extension", "subscript", ""].contains(word)
            {
                return i
            }
            i += 1
            if has(tokens, i, "(") {
                i = closedEnd(tokens, i)
            }
            while has(tokens, i, "mutating") {
                i += 1
            }
        }
        return nil
    }

    // The token after the bracket that closes the one at `start`.
    func closedEnd(_ tokens: [Token], _ start: Int) -> Int {
        var i = start
        var depth = 0
        while i < tokens.count {
            if isPunctToken(tokens[i], in: ["(", "{", "["]) {
                depth += 1
            } else if isPunctToken(tokens[i], in: [")", "}", "]"]) {
                depth -= 1
            } else if case .eof = tokens[i].tok {
                return i
            }
            i += 1
            if depth == 0 {
                break
            }
        }
        return i
    }

    // The end of the declaration at token `start`: where its body ends, or
    // else a line that does not carry on.
    func declarationEnd(_ tokens: [Token], _ start: Int) -> Int {
        var i = start
        while i < tokens.count {
            let t = tokens[i]
            if case .eof = t.tok {
                break
            }
            if isPunctToken(t, in: [";", "}", ")", "]"]) {
                break
            }
            let carriesOn = isPunctToken(t, in: ["->", ":", "=", ",", ".", "{", "where"])
                || ["throws", "rethrows", "async"].contains(identText(t))
                || (i > start && isPunctToken(tokens[i - 1], in: ["->", ":", "=", ",", ".", "&"]))
            if i > start && t.newlineBefore && !carriesOn {
                break
            }
            if isPunctToken(t, "{") {
                i = closedEnd(tokens, i)
                // `var x: Int = { ... }()`
                if !has(tokens, i, "(") || tokens[i].newlineBefore {
                    break
                }
            } else if isPunctToken(t, "(") || isPunctToken(t, "[") {
                i = closedEnd(tokens, i)
            } else {
                i += 1
            }
        }
        return i
    }
}
