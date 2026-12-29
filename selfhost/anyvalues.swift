// `Any`, the `any P` with no protocols, and casts of `any P` values.
// (src/sema/existentials.rs in the Rust compiler.)

// The built-in types whose values can become an `Any`.
let builtinsInAny = [
    "Int", "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Float", "Double", "Bool",
    "String", "Character", "Array", "Dictionary", "Optional",
]

// What becomes an `any P` where, and which casts from one need that.
struct Erased {
    // The arrays and dictionaries that become each `any P`.
    var held: [String: [Ty]] = [:]
    // Which `any P & Q` become which `any P`.
    var widened: [(String, String)] = []
    // Where an `Any` is cast to a type of array or dictionary.
    var casts: [CollectionCast] = []
}

struct CollectionCast {
    let from: String
    let to: Ty
    let at: Int
    let end: Int
}

func isArray(_ t: Ty) -> Bool {
    if case .array = t {
        return true
    }
    return false
}

func isCollection(_ t: Ty) -> Bool {
    if case .dict = t {
        return true
    }
    return isArray(t)
}

// The cast `e` of the optional `any P` value `x`: of what that holds, as in
// `x! as! T` and `x? as? T`.
func heldCast(_ x: Expr, _ kind: String, _ type: TypeRef, _ e: Expr) -> Expr {
    if kind == "as!" {
        return Expr(kind: .cast(Expr.force(x).placed(like: e), "as!", type)).placed(like: e)
    }
    let held = Expr(kind: .bind(x)).placed(like: e)
    let cast = Expr(kind: .cast(held, "as?", type)).placed(like: e)
    let some = Expr(kind: .optional(cast)).placed(like: e)
    if kind == "as?" {
        return some
    }
    let none = Expr(kind: .null).placed(like: e)
    return Expr(kind: .binary("!=", some, none)).placed(like: e)
}

extension Checker {
    // Notes that a `have` is used as a `want`.
    mutating func noteErased(_ have: Ty, _ want: Ty) {
        let to = optionalInner(want) ?? want
        guard case .existential = to else {
            return
        }
        if case .existential = have {
            let pair = (display(have), display(to))
            if pair.0 != pair.1 && !erased.widened.contains(where: { $0.0 == pair.0 && $0.1 == pair.1 }) {
                erased.widened.append(pair)
            }
            return
        }
        if isCollection(have) {
            let old = erased.held[display(to)] ?? []
            if !old.contains(where: { same($0, have) }) {
                erased.held[display(to)] = old + [have]
            }
        }
    }

    // Checks that a value of type `from` can be inspected for being a `to`.
    mutating func checkCast(_ from: Ty, _ to: Ty, _ at: Int, _ end: Int) throws {
        try instantiateExtended(to)
        var known = false
        var related = true
        switch from {
        case .existential:
            switch to {
            case .existential, .optional:
                break
            default:
                if memberOwner(to) != nil {
                    known = true
                    related = erasable(to, from)
                    if isCollection(to) && display(from) == "Any" {
                        erased.casts.append(CollectionCast(from: display(from), to: to, at: at, end: end))
                    }
                }
            }
        case .named(let a):
            if case .named(let b) = to, structs[a]!.isClass && structs[b]!.isClass {
                known = true
                related = isSubclass(a, b) || isSubclass(b, a)
            }
        default:
            break
        }
        if !known {
            throw CheckError(
                message:
                "cannot cast from '\(display(from))' to '\(display(to))': only class types can be cast for now", at: at,
                end: end)
        }
        if !related {
            throw CheckError(
                message: "cast from '\(display(from))' to unrelated type '\(display(to))' always fails", at: at, end: end)
        }
    }

    // Reports casts to a type of array where the value could be another
    // array, whose elements Swift would cast.
    mutating func checkCollectionCasts() throws {
        var changed = true
        while changed {
            changed = false
            for (from, to) in erased.widened {
                var all = erased.held[to] ?? []
                for t in erased.held[from] ?? [] where !all.contains(where: { same($0, t) }) {
                    all.append(t)
                    changed = true
                }
                erased.held[to] = all
            }
        }
        for c in erased.casts {
            var others: [String] = []
            for t in erased.held[c.from] ?? [] where !same(t, c.to) && isArray(t) == isArray(c.to) {
                others.append(display(t))
            }
            if let o = others.sorted().first {
                throw CheckError(
                    message:
                    "casting to '\(display(c.to))' is not supported yet when the value may be of type '\(o)'", at: c.at,
                    end: c.end)
            }
        }
    }
}
