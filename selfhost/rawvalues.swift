// Enums with raw values that are neither `Int` nor `String`. Before parsing,
// `enum Kind: UInt8 { case a = 1, b }` becomes
//
//     enum Kind: RawRepresentable {
//         case a, b
//         typealias RawValue = UInt8
//         var rawValue: UInt8 { switch self { case .a: return 1; case .b: return 2 } }
//         init?(rawValue: UInt8) { if rawValue == 1 { self = .a; return }; ...; return nil }
//     }
//
// As src/raw_values.rs.

// Raw types that cases without a value can have. (Others are raw types if a
// case has a value; without any, they may be protocols.)
let rawNumbers = [
    "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Double", "Float", "Int128",
    "UInt128", "CInt",
]
let rawTexts = ["Substring", "StaticString", "Character", "Unicode.Scalar", "Bool"]

struct RawCase {
    var name: Token
    var value: [Token] = []
    // The value that is written, or the case's name.
    var at: Int
    var end: Int

    // What tells the value from others.
    var key: String {
        var out = ""
        for t in value {
            switch t.tok {
            case .int(let v):
                out += "\(integerLiteral(v) ?? 0)"
            case .float(let v):
                out += plainDecimal(v)
            case .str(let parts):
                out += "\""
                for p in parts {
                    if case .lit(let s) = p {
                        out += s
                    }
                }
            case .punct(let p):
                out += p
            default:
                break
            }
        }
        return out
    }
}

// Rewrites the enums with such raw values in `tokens`.
func expandRawValues(_ tokens: inout [Token]) throws {
    var k = 0
    while k + 4 < tokens.count {
        if isPunctToken(tokens[k], "enum") && isPunctToken(tokens[k + 2], ":") {
            try expandRawEnum(&tokens, k)
        }
        k += 1
    }
}

func expandRawEnum(_ tokens: inout [Token], _ start: Int) throws {
    var end = start + 4
    while isPunctToken(tokens[end], ".") && end + 2 < tokens.count {
        end += 2
    }
    var raw = ""
    for t in tokens[(start + 3)..<end] {
        raw += isPunctToken(t, ".") ? "." : identText(t)
    }
    if ["", "Int", "String", "Swift.Int", "Swift.String"].contains(raw)
        || !(isPunctToken(tokens[end], ",") || isPunctToken(tokens[end], "{"))
    {
        return
    }
    var open = end
    while open < tokens.count && !isPunctToken(tokens[open], "{") {
        open += 1
    }
    if open == tokens.count {
        return
    }
    let shut = closingBracket(tokens, open)
    var cases: [RawCase] = []
    var values: [Range<Int>] = []
    var payload: RawCase? = nil
    var hasValue = false
    var hasInit = false
    var hasAlias = false
    var isKey = false
    var i = open + 1
    while i < shut {
        if bracketStep(tokens[i]) > 0 {
            i = closingBracket(tokens, i)
        } else if isPunctToken(tokens[i], "var") && wordText(tokens, i + 1) == "rawValue" {
            hasValue = true
        } else if isPunctToken(tokens[i], "var") && wordText(tokens, i + 1) == "stringValue" {
            isKey = true
        } else if wordText(tokens, i) == "typealias" && wordText(tokens, i + 1) == "RawValue" {
            hasAlias = true
        } else if isPunctToken(tokens[i], "init") {
            for j in (i + 1)..<(i + 4) where wordText(tokens, j) == "rawValue" {
                hasInit = true
            }
        } else if isPunctToken(tokens[i], "case") {
            if i + 1 >= shut {
                break
            }
            while i + 1 < shut {
                let name = tokens[i + 1]
                var made = RawCase(name: name, at: name.at, end: name.end)
                i += 2
                if isPunctToken(tokens[i], "(") {
                    payload = payload ?? made
                    i = min(closingBracket(tokens, i) + 1, shut)
                }
                // (Else the parser says what is missing.)
                if isPunctToken(tokens[i], "=") && i + 1 < shut {
                    let to = min(i + (isPunctToken(tokens[i + 1], "-") ? 3 : 2), shut)
                    made.value = Array(tokens[(i + 1)..<to])
                    made.at = tokens[i + 1].at
                    made.end = tokens[to - 1].end
                    values.append(i..<to)
                    i = to
                }
                cases.append(made)
                if i >= shut || !isPunctToken(tokens[i], ",") {
                    break
                }
            }
            continue
        }
        i += 1
    }
    let known = rawNumbers.contains(raw) || rawTexts.contains(raw)
    if (!known && values.isEmpty) || cases.isEmpty {
        return
    }
    // (An extension can make it take such literals.)
    let extended = tokens.indices.contains { wordText(tokens, $0) == "extension" && wordText(tokens, $0 + 1) == "Bool" }
    if raw == "Bool" && !extended {
        throw ParseError(
            message: "raw type 'Bool' is not expressible by a string, integer, or floating-point literal",
            at: tokens[start + 3].at, end: tokens[start + 3].end)
    }
    if let c = payload {
        throw ParseError(message: "enum with raw type cannot have cases with arguments", at: c.at, end: c.end)
    }
    try fillRawValues(raw, &cases)
    var seen: [String: Bool] = [:]
    for c in cases {
        if seen[c.key] != nil {
            throw ParseError(message: "raw value for enum case is not unique", at: c.at, end: c.end)
        }
        seen[c.key] = true
    }

    let at = tokens[start + 1].at
    let to = tokens[start + 1].end
    // (Swift writes the members of a `CodingKey` for no other raw types.)
    if !isKey && tokens[end..<open].contains(where: { identText($0) == "CodingKey" }) {
        throw ParseError(
            message: "type '\(wordText(tokens, start + 1))' does not conform to protocol 'CodingKey'", at: at, end: to)
    }
    let type = Array(tokens[(start + 3)..<end])
    var access = ""
    var before = start - 1
    while before >= 0 && beforeType.contains(wordText(tokens, before)) {
        if ["public", "package"].contains(wordText(tokens, before)) {
            access = wordText(tokens, before)
        }
        before -= 1
    }
    var out: [Token] = []
    if !hasAlias {
        out = quotedTokens("; \(access) typealias RawValue = ", at, to) + type
    }
    if !hasValue {
        out += quotedTokens("; \(access) var rawValue: ", at, to) + type + quotedTokens("{ switch self {", at, to)
        for c in cases {
            out += quotedTokens("case .", at, to)
            out.append(joinedToken(c.name))
            out += quotedTokens(": return", at, to) + c.value + quotedTokens(";", at, to)
        }
        out += quotedTokens("} }", at, to)
    }
    if !hasInit {
        out += quotedTokens("; \(access) init?(rawValue: ", at, to) + type + quotedTokens(") {", at, to)
        for c in cases {
            out += quotedTokens("if rawValue == ", at, to) + c.value + quotedTokens("{ self = .", at, to)
            out.append(joinedToken(c.name))
            out += quotedTokens("; return };", at, to)
        }
        out += quotedTokens("return nil }", at, to)
    }
    let name = quotedTokens("RawRepresentable", tokens[start + 3].at, tokens[end - 1].end)
    var kept = Array(tokens[..<(start + 3)]) + name
    var from = end
    for range in values {
        kept += tokens[from..<range.lowerBound]
        from = range.upperBound
    }
    kept += tokens[from..<shut]
    kept += out
    kept += tokens[shut...]
    tokens = kept
}

// `t` right after what stands before it.
func joinedToken(_ t: Token) -> Token {
    return Token(tok: t.tok, newlineBefore: false, spaceBefore: false, at: t.at, end: t.end)
}

// The raw value of a case, which can be any that 64 bits hold.
struct CaseNumber {
    var isNegative: Bool
    var magnitude: UInt64
    var isTooLarge = false

    // The value of the case after it.
    func next() -> CaseNumber {
        var n = self
        if isNegative && magnitude > 0 {
            n.magnitude -= 1
            n.isNegative = n.magnitude > 0
        } else if magnitude == UInt64.max {
            n.isTooLarge = true
        } else {
            n.isNegative = false
            n.magnitude += 1
        }
        return n
    }
}

// Gives the cases without a value theirs: one more than the one before, or
// the case's name if the raw type is a text.
func fillRawValues(_ raw: String, _ cases: inout [RawCase]) throws {
    var texts = ["Substring", "StaticString"].contains(raw)
    if !rawNumbers.contains(raw) {
        for c in cases {
            if let t = c.value.first, case .str = t.tok {
                texts = true
            }
        }
    }
    var next: CaseNumber? = CaseNumber(isNegative: false, magnitude: 0)
    for k in 0..<cases.count {
        let name = cases[k].name
        if cases[k].value.isEmpty {
            if ["Character", "Unicode.Scalar"].contains(raw) {
                throw ParseError(
                    message:
                    "enum cases require explicit raw values when the raw type is not expressible by integer or string literal",
                    at: name.at, end: name.end)
            }
            if texts {
                cases[k].value = quotedTokens("\"\(identText(name))\"", name.at, name.end)
                next = nil
            } else if let n = next {
                if n.isTooLarge {
                    throw ParseError(message: "integer literal is too large", at: name.at, end: name.end)
                }
                cases[k].value = quotedTokens((n.isNegative ? "-" : "") + String(n.magnitude), name.at, name.end)
                next = n.next()
            } else {
                throw ParseError(
                    message: "enum case must declare a raw value when the preceding raw value is not an integer",
                    at: name.at, end: name.end)
            }
        } else if let t = cases[k].value.last, case .int(let v) = t.tok {
            let isNegative = cases[k].value.count > 1
            next = CaseNumber(isNegative: isNegative, magnitude: integerLiteral(v) ?? 0).next()
        } else {
            next = nil
        }
        let first = cases[k].value[0]
        // (Spaced as after `return` and around `{`.)
        cases[k].value[0] = Token(tok: first.tok, newlineBefore: false, spaceBefore: true, at: first.at, end: first.end)
    }
}
