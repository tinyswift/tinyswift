// Literals of a program's own types: where a type that conforms to
// `ExpressibleByIntegerLiteral` (or another of the protocols in
// src/sema/literals.swift) is expected, a literal is a call of its
// initializer.

// What enums with raw values conform to.
let rawProtocol = "RawRepresentable"

// Whether `x` is a part of a literal with labels or several values.
func isLabeled(_ x: Expr) -> Bool {
    if case .call(.name(let n), _) = x.kind {
        return n == interpolateName
    }
    return false
}

// Whether an extension in `items` says how `\(x)` shows some values.
func showsValues(_ items: [Item]) -> Bool {
    for item in items {
        guard case .extensionDecl(let d) = item, d.name == defaultInterpolation || d.name == "StringInterpolationProtocol" else {
            continue
        }
        for m in d.body.methods where m.name == "appendInterpolation" {
            if let first = m.params.first, first.label == nil, m.params.filter({ $0.defaultValue == nil }).count <= 1 {
                return true
            }
        }
    }
    return false
}

// The array that stands for all the arguments of a variadic parameter, if
// `e` is one.
func givenElements(_ e: Expr) -> Expr? {
    if case .tuple(let labels, let parts) = e.kind, labels.count == 1, labels[0] == elementsLabel {
        return parts[0]
    }
    return nil
}

// `pieces` with text, if only `""`, before and after each value: Swift
// appends all of it.
func alternating(_ pieces: [Piece]) -> [Piece] {
    var all: [Piece] = []
    var text = ""
    for p in pieces {
        switch p {
        case .lit(let s):
            text += s
        case .interp:
            all.append(.lit(text))
            all.append(p)
            text = ""
        }
    }
    all.append(.lit(text))
    return all
}

// The upper and lower 64 bits of the decimal number `text`, in two's
// complement.
func halves(_ text: String) -> (String, String) {
    var high: UInt64 = 0
    var low: UInt64 = 0
    for c in text where c != "-" {
        let lower = (low & 0xffff_ffff) * 10 + UInt64(Int(String(c)) ?? 0)
        let upper = (low >> 32) * 10 + lower >> 32
        low = (upper & 0xffff_ffff) << 32 | lower & 0xffff_ffff
        high = high * 10 + upper >> 32
    }
    if text.hasPrefix("-") {
        high = ~high
        low = ~low
        if low == UInt64.max {
            low = 0
            high += 1
        } else {
            low += 1
        }
    }
    return (String(high), String(low))
}

extension Checker {
    // `let w: Weight = 5`: the type of `Weight(integerLiteral: 5)`, which
    // the literal `e` then stands for, if `t` takes such literals.
    mutating func ownLiteral(_ e: Expr, _ t: Ty) throws -> Ty? {
        guard case .named(let n) = t, let label = literalLabel(e, t) else {
            return nil
        }
        // `let x: Int128 = 170141183460469231731687303715884105727`
        if case .bigInt(let v) = e.kind, n == "Int128" || n == "UInt128" && !v.hasPrefix("-") {
            let (high, low) = halves(v)
            return try redirectValue(
                    .name(n),
                [
                    Arg(label: "__high", value: Expr.bigInt(high).placed(like: e)),
                    Arg(label: "__low", value: Expr.bigInt(low).placed(like: e)),
                ], t)
        }
        var value = e
        switch e.kind {
        case .null:
            value = Expr.tuple([], [])
        case .array(let elems):
            let count = inlineCount(n)
            if !count.isEmpty && count != String(elems.count) {
                throw CheckError(
                    message: "expected '\(count)' elements in inline array literal, but got '\(elems.count)'", at: e.at,
                    end: e.end)
            }
            value = Expr.tuple([elementsLabel], [Expr.array(elems).placed(e.at, end: e.end)])
        case .dict(let keys, let values):
            var pairs: [Expr] = []
            for i in 0..<keys.count {
                pairs.append(Expr.tuple(["", ""], [keys[i], values[i]]).placed(keys[i].at, end: values[i].end))
            }
            value = Expr.tuple([elementsLabel], [Expr.array(pairs).placed(e.at, end: e.end)])
        default:
            break
        }
        return try redirectValue(.name(n), [Arg(label: label, value: value.placed(e.at, end: e.end))], t)
    }

    // The literal `"a \(x)"`, where the program says something about
    // interpolation: as calls of that.
    func ownInterpolation(_ e: Expr, _ expected: Ty?) -> Expr? {
        guard case .str(let pieces) = e.kind, structs[defaultInterpolation] != nil, e.at != noPlace, !isStrLiteral(e) else {
            return nil
        }
        if let t = expected, case .named(let n) = t {
            let of = n + ".StringInterpolation"
            if structs[of] == nil {
                return nil
            }
            var length = 0
            var count = 0
            for p in pieces {
                switch p {
                case .lit(let s):
                    length += s.utf8.count
                case .interp:
                    count += 1
                }
            }
            var all = startOf(of, length, count, e)
            for p in alternating(pieces) {
                switch p {
                case .lit(let s):
                    let text = Expr.str([.lit(s)]).placed(like: e)
                    let base = Expr.name(of).placed(like: e)
                    let args = [Arg(label: "", value: all), Arg(label: "", value: text)]
                    all = Expr.call(.method(base, interpolateLiteral), args).placed(like: e)
                case .interp(let x):
                    all = appended(of, all, x)
                }
            }
            return Expr.call(.name(n), [Arg(label: "stringInterpolation", value: all)]).placed(like: e)
        }
        var out: [Piece] = []
        var changed = false
        for p in pieces {
            if case .interp(let x) = p, isLabeled(x) || shownByProgram && !isMade(x) {
                let text = appended(defaultInterpolation, startOf(defaultInterpolation, 0, 1, x), x)
                out.append(.interp(Expr.member(text, "description").placed(like: x)))
                changed = true
            } else {
                out.append(p)
            }
        }
        return changed ? Expr.str(out).placed(like: e) : nil
    }

    // Whether `x` is what `ownInterpolation` made of a part.
    func isMade(_ x: Expr) -> Bool {
        if case .member(let of, _) = x.kind, case .call(.method(_, let n), _) = of.kind {
            return n == interpolateName
        }
        return false
    }

    // `of(literalCapacity: n, interpolationCount: count)`
    func startOf(_ of: String, _ n: Int, _ count: Int, _ e: Expr) -> Expr {
        let args = [
            Arg(label: "literalCapacity", value: Expr.int(n).placed(like: e)),
            Arg(label: "interpolationCount", value: Expr.int(count).placed(like: e)),
        ]
        return Expr.call(.name(of), args).placed(like: e)
    }

    // `into` with the part `x` of a literal.
    func appended(_ of: String, _ into: Expr, _ x: Expr) -> Expr {
        var args = [Arg(label: "", value: into)]
        if case .call(.name(let n), let given) = x.kind, n == interpolateName {
            args += given
        } else {
            args.append(Arg(label: "", value: x))
        }
        return Expr.call(.method(Expr.name(of).placed(like: x), interpolateName), args).placed(like: x)
    }

    // The label of the initializer that makes a `t` from the literal `e`.
    func literalLabel(_ e: Expr, _ t: Ty) -> String? {
        var known: [(String, String)] = []
        switch e.kind {
        case .null:
            known = [("ExpressibleByNilLiteral", "nilLiteral")]
        case .bool:
            known = [("ExpressibleByBooleanLiteral", "booleanLiteral")]
        case .int, .bigInt:
            known = [("ExpressibleByIntegerLiteral", "integerLiteral")]
        case .float:
            known = [("ExpressibleByFloatLiteral", "floatLiteral")]
        case .array:
            known = [("ExpressibleByArrayLiteral", "arrayLiteral")]
        case .dict:
            known = [("ExpressibleByDictionaryLiteral", "dictionaryLiteral")]
        case .str:
            if isStrLiteral(e) {
                known = [
                    ("ExpressibleByStringLiteral", "stringLiteral"),
                    ("ExpressibleByExtendedGraphemeClusterLiteral", "extendedGraphemeClusterLiteral"),
                    ("ExpressibleByUnicodeScalarLiteral", "unicodeScalarLiteral"),
                ]
            } else {
                known = [("ExpressibleByStringInterpolation", "stringLiteral")]
            }
        default:
            return nil
        }
        for (p, label) in known where givenProtocols[p] != nil && conforms(t, p) {
            return label
        }
        return nil
    }

    // Whether values of the type `item`, which conforms to the protocols
    // `all`, are compared by their raw values, as in Swift: it is
    // `RawRepresentable` and stores something else than that.
    func comparesRaw(_ item: Item, _ all: [String]) -> Bool {
        var differs = false
        switch item {
        case .typeDecl(let d):
            differs = d.body.fields.map({ $0.name }) != ["rawValue"]
        case .enumDecl(let d):
            // (The first protocol stands where a raw type would.)
            differs = true
            if let r = d.rawType {
                if case .name(let n) = r.kind, isProtocolName(n) {
                } else {
                    differs = false
                }
            }
        default:
            return false
        }
        return differs && all.contains("Equatable") && all.contains(rawProtocol) && givenProtocols[rawProtocol] != nil
    }

    // Whether the built-in type `t` takes the literals of protocol `p`.
    func builtinLiteral(_ t: Ty, _ p: String) -> Bool {
        if givenProtocols[p] == nil {
            return false
        }
        switch p {
        case "ExpressibleByNilLiteral":
            return optionalInner(t) != nil
        case "ExpressibleByBooleanLiteral":
            return same(t, .bool)
        case "_ExpressibleByBuiltinLiteral":
            return isNumeric(t) || same(t, .bool) || same(t, .string) || same(t, .character)
        case "ExpressibleByIntegerLiteral":
            return isNumeric(t)
        case "ExpressibleByFloatLiteral":
            return isFloat(t)
        case "ExpressibleByStringLiteral", "ExpressibleByStringInterpolation":
            return same(t, .string)
        case "ExpressibleByExtendedGraphemeClusterLiteral", "ExpressibleByUnicodeScalarLiteral":
            return same(t, .string) || same(t, .character)
        case "ExpressibleByArrayLiteral":
            return arrayElem(t) != nil
        case "ExpressibleByDictionaryLiteral":
            if case .dict = t {
                return true
            }
            return false
        default:
            return false
        }
    }
}
