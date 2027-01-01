// Collections where one of other, but fitting, elements is expected:
// `let all: [any Shape] = squares`. A new collection takes its place. As
// src/sema/collection_values.rs.

extension Checker {
    // Whether each element of a `have` can be used as one of a `want`.
    // (Or a `have` is a mutable pointer, and a `want` another: see
    // `slots.swift`.)
    func fittingCollection(_ have: Ty, _ want: Ty) -> Bool {
        if slotsName(want) == "__Slots" {
            guard slotsName(have) == "__MutableSlots", case .named(let x) = have, case .named(let y) = want else {
                return false
            }
            return x == "__Mutable" + y.dropFirst(2)
        }
        if fitsAnySequence(have, want) {
            return true
        }
        var x = Ty.unknown
        var y = Ty.unknown
        switch have {
        case .array(let t):
            guard case .array(let u) = want else {
                return false
            }
            (x, y) = (t, u)
        case .dict(let k, let t):
            guard case .dict(let l, let u) = want, same(k, l) else {
                return false
            }
            (x, y) = (t, u)
        default:
            return false
        }
        if same(x, y) || same(x, .unknown) || same(y, .unknown) || relabeled(x, y) {
            return false
        }
        if case .pointer = x {
            return false
        }
        return convertible(x, y)
    }

    // That collection, a `want`, made of `value`.
    func fittedCollection(_ value: Expr, _ want: Ty) -> Expr {
        if let made = asAnySequence(value, want) {
            return made
        }
        if slotsName(want) != nil {
            return .call(.name("__Slots"), [Arg(label: "__of", value: value)])
        }
        let element = Stmt(kind: .expr(.name("$element")))
        var c = Closure(params: [Param(name: "$element", type: nil)], implicitParams: false, ret: nil, body: [element])
        var name = "__tsValuesAs"
        if case .array(let of) = want {
            name = "__tsElementsAs"
            c.ret = written(of)
        } else if case .dict(_, let of) = want {
            c.ret = written(of)
        }
        return .call(.name(name), [unlabeled(value), unlabeled(.closure(c))])
    }
}
