// Literals of a program's own types: where a type that conforms to
// `ExpressibleByIntegerLiteral` (or another of the protocols in
// src/sema/literals.swift) is expected, a literal is a call of its
// initializer.

// Marks all the arguments of a variadic parameter, given as one array.
let elementsLabel = "$elements"

// What enums with raw values conform to.
let rawProtocol = "RawRepresentable"

// The array that stands for all the arguments of a variadic parameter, if
// `e` is one.
func givenElements(_ e: Expr) -> Expr? {
    if case .tuple(let labels, let parts) = e.kind, labels.count == 1, labels[0] == elementsLabel {
        return parts[0]
    }
    return nil
}

extension Checker {
    // `let w: Weight = 5`: the type of `Weight(integerLiteral: 5)`, which
    // the literal `e` then stands for, if `t` takes such literals.
    mutating func ownLiteral(_ e: Expr, _ t: Ty) throws -> Ty? {
        guard case .named(let n) = t, let label = literalLabel(e, t) else {
            return nil
        }
        var value = e
        switch e.kind {
        case .null:
            value = Expr.tuple([], [])
        case .array(let elems):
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
