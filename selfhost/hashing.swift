// `Hashable`: `hash(into:)`, `hashValue` and types with a `hash(into:)` of
// their own, as in src/sema/hashing.rs. The library's functions for them are
// in src/sema/literals.swift.

extension Checker {
    // Types usable as dictionary keys.
    func isHashable(_ t: Ty) -> Bool {
        switch t {
        case .bool, .string, .character, .pointer:
            return true
        case .optional(let inner):
            return isHashable(inner)
        case .array(let elem):
            return isHashable(elem)
        case .dict(_, let v):
            return isHashable(v)
        case .named(let n):
            return conformsTo(n, "Hashable")
        default:
            return isNumeric(t)
        }
    }

    // Whether type `n` or a superclass says how to hash its values: with
    // `hash(into:)`, or else with `hashValue`.
    func ownHash(_ n: String) -> (into: Bool, value: Bool) {
        var into = false
        var value = false
        var cur: String? = n
        while let c = cur, let info = structs[c] {
            into = into || info.methods.contains(where: { $0.name == "hash" && $0.labels == ["into"] })
            value =
                value || info.getters.contains(where: { $0.name == "hashValue" }) || fieldNamed(info, "hashValue") != nil
            cur = info.superclass
        }
        return (into, value)
    }

    // `x.hash(into: &h)` where `x` has no such method is `h.__combine(x)`,
    // and `x.hashValue` is `__tsHashValue(x)`.
    mutating func hashing(_ e: Expr) throws -> Ty? {
        var recv: Expr
        var hasher: Expr? = nil
        switch e.kind {
        case .member(let x, "hashValue"):
            recv = x
        case .call(.method(let x, "hash"), let args):
            guard args.count == 1, args[0].label == "into", case .inOut(let h) = args[0].value.kind else {
                return nil
            }
            recv = x
            hasher = h
        default:
            return nil
        }
        if case .name("super") = recv.kind {
            return nil
        }
        guard let t = try? expr(recv, nil), isHashable(t) else {
            return nil
        }
        var own = (into: false, value: false)
        if case .named(let n) = t {
            own = ownHash(n)
        }
        if hasher == nil ? own.value : own.into {
            return nil
        }
        guard let h = hasher else {
            return try redirectValue(.name("__tsHashValue"), [unlabeled(recv)], nil)
        }
        if own.value {
            recv = Expr.member(recv, "hashValue").placed(recv.at, end: recv.end)
        }
        return try redirectValue(.method(h, "__combine"), [unlabeled(recv)], nil)
    }
}
