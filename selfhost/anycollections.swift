// `any Sequence<Int>`, `any Collection` and their like: structs of the
// library that keep the sequence in closures. As src/sema/any_collections.rs.

// The library's struct for `any p`.
func anySequenceName(_ p: String) -> String? {
    switch p {
    case "IteratorProtocol":
        return "__AnyElements"
    case "Sequence":
        return "__AnySequence"
    case "Collection", "BidirectionalCollection", "RandomAccessCollection":
        return "__AnyCollection"
    default:
        return nil
    }
}

extension Checker {
    // The type for `any P<...>`, if `P` is one of them.
    mutating func anySequence(_ ps: [String], _ same: [AssocReq]) throws -> Ty? {
        guard ps.count == 1, let name = anySequenceName(ps[0]), genericStructs[name] != nil else {
            return nil
        }
        if let d = protocols[ps[0]], access.isUser(d.nameAt) {
            return nil
        }
        var element = Ty.existential([])
        if same.count > 1 {
            return nil
        }
        if let first = same.first {
            guard case .same("Element", _, let t) = first else {
                return nil
            }
            element = try resolveValue(t)
        }
        return try genericType(name, [element])
    }

    // The elements of a `want` that holds what fits protocol `p`.
    func anySequenceOf(_ want: Ty) -> (of: Ty, p: String)? {
        guard case .named(let n) = want, n.hasPrefix("__Any"), let of = typeMembers[n]?.params["Element"] else {
            return nil
        }
        switch genericBase(n) {
        case "__AnyElements":
            return (of, "IteratorProtocol")
        case "__AnySequence":
            return (of, "Sequence")
        case "__AnyCollection":
            return (of, "Collection")
        default:
            return nil
        }
    }

    // Whether a `have` can be used as `want`, such an `any` type.
    func fitsAnySequence(_ have: Ty, _ want: Ty) -> Bool {
        guard let (of, p) = anySequenceOf(want), !same(have, want), !same(have, .unknown), conforms(have, p) else {
            return false
        }
        var trial = self
        guard let x = try? trial.memberType(have, "Element") else {
            return false
        }
        return same(x, of) || convertible(x, of)
    }

    // It, made of `value`.
    func asAnySequence(_ value: Expr, _ want: Ty) -> Expr? {
        guard case .named(let n) = want, let (of, _) = anySequenceOf(want) else {
            return nil
        }
        let element = Stmt(kind: .expr(.name("$element")))
        var c = Closure(params: [Param(name: "$element", type: nil)], implicitParams: false, ret: nil, body: [element])
        c.ret = written(of)
        return .call(.name(n), [Arg(label: "__of", value: value), Arg(label: "__as", value: .closure(c))])
    }
}
