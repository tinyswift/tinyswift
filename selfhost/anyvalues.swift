// `Any`, the `any P` with no protocols, and casts of `any P` values.
// (src/sema/existentials.rs in the Rust compiler.)

// The built-in types whose values can become an `Any`.
let builtinsInAny = [
    "Int", "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Float", "Double", "Bool",
    "String", "Character", "Array", "Dictionary", "Optional", otherValue,
]

// What becomes an `any P` where, and which casts from one need that.
struct Erased {
    // The types whose values become each `any P`.
    var held: [String: [Ty]] = [:]
    // Which `any P & Q` become which `any P`.
    var widened: [(String, String)] = []
    // Where an `Any` is cast to a type.
    var casts: [CollectionCast] = []
    // What opening.swift made: which `__cN` does what, those functions, and
    // the requirements `__wN`.
    var calls: [String: Int] = [:]
    var functions: [String: Sig] = [:]
    var opened: [OpenedNeed] = []
    // Whether a protocol requires a property that can be set.
    var hasSetter = false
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

// Whether `patterns` only ask for types.
func onlyCasts(_ patterns: [Pattern]) -> Bool {
    var casts = false
    for p in patterns {
        switch p.kind {
        case .cast(let sub, _):
            // (`Tree<Int>.leaf(let x)` is for a value of just that type.)
            if case .enumCase = sub.kind {
                return false
            }
            casts = true
        case .wildcard, .bind:
            break
        default:
            return false
        }
    }
    return casts
}

func asAny(_ x: Expr) -> Expr {
    return Expr(kind: .cast(x, "as", TypeRef.name("Any").placed(x.at, end: x.end))).placed(like: x)
}

extension Checker {
    // The function for `value as NSString` with a `String`, and the other
    // way around.
    mutating func stringCast(_ value: Expr, _ to: Ty) throws -> String? {
        let text = Ty.named("NSString")
        guard structs["NSString"] != nil, isLibraryType("NSString"), same(to, .string) || same(to, text) else {
            return nil
        }
        let from = try expr(value, nil)
        if same(from, .string) && same(to, text) {
            return "__tsNSString"
        }
        return same(from, text) && same(to, .string) ? "__tsStringOf" : nil
    }

    // Whether the cast from `from` to `to` makes Foundation's `NSError` of
    // another error.
    func becomesFoundationError(_ from: Ty, _ to: Ty) -> Bool {
        guard case .named(let n) = to, n == "NSError", isLibraryType(n), isErrorType(from) else {
            return false
        }
        if case .named(let a) = from, isClass(from), isSubclass(a, n) {
            return false
        }
        return true
    }

    // The cast `e` of the value `x`, of type `from`, to `to`, if it is done
    // by other casts: by way of `Any`, which knows how to tell what a value
    // is, or of what an optional holds.
    func otherCast(_ x: Expr, _ kind: String, _ type: TypeRef, _ from: Ty, _ to: Ty, _ e: Expr) -> Expr? {
        if let made = castPath(x, kind, from, to, e) {
            return made
        }
        // (A value taken out of an `any P` is what it says it is.)
        var source = x
        if case .checked(let k) = x.kind {
            source = checkedSources[k]
        }
        var taken = false
        if case .name(let n) = source.kind {
            taken = n == heldName
        }
        if kind != "is" && !taken && becomesFoundationError(from, to) {
            let made = Expr.call(.name("__tsNSError"), [unlabeled(x)]).placed(like: e)
            return kind == "as?" ? Expr.call(.name("Optional"), [unlabeled(made)]).placed(like: e) : made
        }
        let inner = optionalInner(from)
        let held = inner ?? from
        if case .existential = held {
            if inner != nil {
                return heldCast(x, kind, type, e)
            }
            // In generic code, `to` may be a type that no such value has, and
            // elsewhere a class of which only subclasses conform.
            if case .existential = to {
                return nil
            }
            var above = false
            if isClass(to), case .named(let n) = to, !erasable(to, held) {
                above = (structOrder + typeInstances).contains { $0 != n && isSubclass($0, n) && erasable(.named($0), held) }
            }
            if typeParams.isEmpty && !above || optionalInner(to) != nil || same(held, .existential([])) || erasable(to, held) {
                return nil
            }
            return Expr(kind: .cast(asAny(x), kind, type)).placed(like: e)
        }
        if case .named(let a) = held, case .named(let b) = to, isClass(held), isClass(to) {
            if typeParams.isEmpty || isSubclass(a, b) || isSubclass(b, a) {
                return nil
            }
        }
        if optionalInner(to) != nil || !erasable(held, .existential([])) {
            return nil
        }
        if inner != nil {
            return heldCast(x, kind, type, e)
        }
        if case .named = held, !isClass(held), kind == "is" {
            // Only the type matters, which is known.
            var known: Bool? = same(held, to) ? true : nil
            if case .existential = to {
                known = erasable(held, to)
            }
            if let answer = known {
                let pair = Expr(kind: .tuple(["", ""], [x, Expr(kind: .bool(answer)).placed(like: e)])).placed(like: e)
                return Expr(kind: .field(pair, 1)).placed(like: e)
            }
        }
        return Expr(kind: .cast(asAny(x), kind, type)).placed(like: e)
    }

    // Whether only an `Any` tells what a value of type `t` is.
    func needsAny(_ t: Ty) -> Bool {
        let held = optionalInner(t) ?? t
        if case .existential = held {
            return false
        }
        return (!isClass(held) || !typeParams.isEmpty) && erasable(held, .existential([]))
    }

    // `x`, of type `t`, as an `Any` or `Any?`.
    func boxed(_ x: Expr, _ t: Ty) -> Expr {
        if optionalInner(t) == nil {
            return asAny(x)
        }
        let held = Expr(kind: .bind(x)).placed(like: x)
        return Expr(kind: .optional(asAny(held))).placed(like: x)
    }

    // Notes that a `have` is used as a `want`.
    mutating func noteErased(_ have: Ty, _ want: Ty) {
        var have = have
        var to = want
        if let inner = optionalInner(want) {
            to = inner
            if let x = optionalInner(have) {
                // What an optional holds.
                have = x
            }
        }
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
        if erasable(have, to) {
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
            if let x = typeParams["__X"], same(x, to) {
                // (In what `opened` makes, the type is known.)
                known = true
                break
            }
            switch to {
            case .existential, .optional:
                break
            default:
                if memberOwner(to) != nil {
                    known = true
                    related = erasable(to, from)
                    if display(from) == "Any" {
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
            throw unrelated(from, to, at, end)
        }
    }

    func unrelated(_ from: Ty, _ to: Ty, _ at: Int, _ end: Int) -> CheckError {
        return CheckError(
            message: "cast from '\(display(from))' to unrelated type '\(display(to))' always fails", at: at, end: end)
    }

    func checkRelated(_ from: Ty, _ to: Ty, _ at: Int, _ end: Int) throws {
        if !erasable(to, from) {
            throw unrelated(from, to, at, end)
        }
    }

    // Adds to what each `any P` holds what the `any P & Q` hold that become
    // one.
    mutating func widenHeld() {
        // What the library throws. (Its functions are not checked here.)
        for n in structOrder where isLibraryType(n) && conformsTo(n, "Error") {
            noteErased(.named(n), anyError)
        }
        // What `addObserver` gives.
        if structs["__Observer"] != nil {
            noteErased(.named("__Observer"), .existential(["NSObjectProtocol"]))
        }
        // What `attributesOfItem` gives.
        if structs["FileAttributeType"] != nil {
            noteErased(.named("FileAttributeType"), .existential([]))
            noteErased(.int, .existential([]))
        }
        // What `JSONSerialization` reads.
        if structs["__JSONNumber"] != nil {
            let values: [Ty] = [
                    .named("NSNull"), .named("__JSONNumber"), .bool, .string, .array(.existential([])),
                    .dict(.string, .existential([])),
            ]
            for t in values {
                noteErased(t, .existential([]))
            }
        }
        // What `==` of an `NSObject` gives `isEqual`.
        if structs["NSObject"] != nil && isLibraryType("NSObject") {
            noteErased(.named("NSObject"), .existential([]))
        }
        // The standard input and output of a `Process`.
        if structs["Process"] != nil && structs["Pipe"] != nil {
            noteErased(.named("Pipe"), .existential([]))
            noteErased(.named("FileHandle"), .existential([]))
        }
        // What codes, and its containers.
        if addsCoding {
            for p in codingProtocols {
                for n in structOrder where isLibraryType(n) && conformsTo(n, p) {
                    noteErased(.named(n), .existential([p]))
                }
            }
        }
        // What becomes an `NSError`.
        if structs["NSError"] != nil && isLibraryType("NSError") {
            erased.widened.append((display(anyError), display(.existential([]))))
        }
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
    }

    func isAnyOrClass(_ t: Ty) -> Bool {
        switch t {
        case .existential:
            return true
        case .named(let n):
            return structs[n]?.isClass == true
        default:
            return false
        }
    }

    // Reports casts to a type of array where the value could be another
    // array, whose elements Swift would cast.
    mutating func checkCollectionCasts() throws {
        widenHeld()
        for c in erased.casts {
            var others: [String] = []
            for t in erased.held[c.from] ?? [] where !same(t, c.to) {
                // What an optional holds is cast, too.
                var x = t
                while let inner = optionalInner(x) {
                    x = inner
                }
                let alike = isCollection(x) && isCollection(c.to) && isArray(x) == isArray(c.to)
                var held = false
                if optionalInner(t) != nil {
                    held = same(x, c.to) || isAnyOrClass(x)
                }
                if !alike && !sameShape(x, c.to) && !held {
                    continue
                }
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

extension Checker {
    // Whether Swift may cast a tuple or function of type `from` to the type
    // `to`, which is another.
    func sameShape(_ from: Ty, _ to: Ty) -> Bool {
        switch (from, to) {
        case (.function(let ps, let r, _), .function(let qs, let q, _)):
            return same(.function(ps, r, ""), .function(qs, q, ""))
        case (.tuple(let ls, let xs), .tuple(let ms, let ys)):
            if xs.count != ys.count {
                return false
            }
            for k in 0..<xs.count {
                if ls[k] != ms[k] && !ls[k].isEmpty && !ms[k].isEmpty {
                    return false
                }
                if !same(xs[k], ys[k]) && !mayCast(xs[k], ys[k]) {
                    return false
                }
            }
            return true
        default:
            return false
        }
    }

    // Whether a cast of a tuple may turn an element of type `x` into a `y`,
    // another type.
    func mayCast(_ x: Ty, _ y: Ty) -> Bool {
        switch (x, y) {
        case (.existential, _), (_, .existential), (.optional, _), (_, .optional):
            return true
        default:
            return (isCollection(x) && isCollection(y)) || (isClass(x) && isClass(y))
        }
    }
}
