// Implicitly unwrapped optionals: a variable, property or result declared
// `T!` has the type `T?`, and is unwrapped by force where only a `T` will do.
// As src/sema/implicit_unwrap.rs, except that the syntax tree stays as it is:
// the checker and the lowering to tinyIR ask for `forced` operands.

extension Checker {
    // Notes that something called `name` has the type `t`, if that is a `T!`.
    mutating func noteImplicit(_ name: String, _ t: TypeRef?) -> Bool {
        guard let r = t, r.isForced else {
            return false
        }
        implicitNames[name] = true
        return true
    }

    // The variable `name`, just declared, has the type `t`.
    mutating func implicitVariable(_ name: String, _ t: TypeRef?) {
        if noteImplicit(name, t) {
            scopes[scopes.count - 1][name]?.isImplicit = true
        }
    }

    func implicitMember(of type: String, _ name: String) -> Bool {
        guard let info = structs[type] else {
            return false
        }
        if let f = fieldNamed(info, name) {
            return f.isImplicit
        }
        return getterNamed(type, name)?.isImplicit ?? false
    }

    // Whether `e`, used as a `want`, reads something declared `T!`.
    mutating func isImplicit(_ e: Expr, _ want: Ty? = nil) -> Bool {
        if implicitNames.isEmpty {
            return false
        }
        switch e.kind {
        case .paren(let x), .awaitExpr(let x), .tryExpr("plain", let x), .tryExpr("forced", let x):
            return isImplicit(x, want)
        case .name(let n):
            if implicitNames[n] == nil {
                return false
            }
            switch lookup(n) {
            case .variable(let v):
                return v.isImplicit
            case .selfField:
                return implicitMember(of: selfType ?? "", n)
            default:
                return false
            }
        case .member(let base, let n):
            if implicitNames[n] == nil {
                return false
            }
            if let t = typeNamed(base) {
                return staticMember(t, n)?.isImplicit ?? false
            }
            if case .name("super") = base.kind {
                return implicitMember(of: selfType ?? "", n)
            }
            let t = try? expr(forced(base), nil)
            if case .named(let s) = t ?? .void {
                return implicitMember(of: s, n)
            }
            if case .existential(let ps) = t ?? .void, let sig = try? existentialMember(ps, n, "getter", []) {
                return sig.isImplicit
            }
            return false
        case .call(let callee, _):
            switch callee {
            case .name(let n), .method(_, let n), .implicit(let n):
                if implicitNames[n] == nil && (structs[n] == nil && n != "Self" && n != "init" || implicitNames[failableName] == nil) {
                    return false
                }
            case .type:
                if implicitNames[failableName] == nil {
                    return false
                }
            default:
                return false
            }
            lastCall = nil
            // Whether `try` and `await` are there is checked elsewhere.
            tryDepth += 1
            awaitDepth += 1
            defer {
                tryDepth -= 1
                awaitDepth -= 1
            }
            guard (try? expr(e, want)) != nil, let sig = lastCall?.sig else {
                return false
            }
            return sig.isImplicit
        case .subscriptExpr:
            if implicitNames["subscript"] == nil {
                return false
            }
            lastSubscript = nil
            guard (try? expr(e, nil)) != nil, let sig = lastSubscript?.sig else {
                return false
            }
            return sig.isImplicit
        default:
            return false
        }
    }

    // `e`, unwrapped if it reads something declared `T!`; so are its parts.
    mutating func forced(_ e: Expr) -> Expr {
        if implicitNames.isEmpty {
            return e
        }
        let x = withForced(e)
        return isImplicit(x) ? Expr(kind: .force(x)).placed(e.at, end: e.end) : x
    }

    // `e` with the operands unwrapped that may not be optional.
    mutating func withForced(_ e: Expr) -> Expr {
        if implicitNames.isEmpty {
            return e
        }
        switch e.kind {
        case .member(let base, let n):
            return Expr(kind: .member(forced(base), n)).placed(like: e)
        case .field(let base, let k):
            return Expr(kind: .field(forced(base), k)).placed(like: e)
        case .subscriptExpr(let base, let i):
            return Expr(kind: .subscriptExpr(forced(base), i)).placed(like: e)
        case .subscriptDefault(let base, let i, let other):
            return Expr(kind: .subscriptDefault(forced(base), i, other)).placed(like: e)
        case .unary(let op, let x):
            return Expr(kind: .unary(op, forced(x))).placed(like: e)
        case .binary(let op, let l, let r):
            if ["==", "!=", "===", "!=="].contains(op) {
                return e
            }
            return Expr(kind: .binary(op, forced(l), forced(r))).placed(like: e)
        case .ternary(let c, let a, let b):
            return Expr(kind: .ternary(forced(c), a, b)).placed(like: e)
        case .paren(let x):
            return Expr(kind: .paren(withForced(x))).placed(like: e)
        case .force(let x):
            return Expr(kind: .force(withForced(x))).placed(like: e)
        case .call(let callee, let args):
            return Expr(kind: .call(withForced(callee, args, e), args)).placed(like: e)
        default:
            return e
        }
    }

    mutating func withForced(_ callee: Callee, _ args: [Arg], _ e: Expr) -> Callee {
        switch callee {
        case .name(let n):
            if implicitNames[n] != nil, holdsFunction(.name(n)) {
                let f = Expr.name(n).placed(e.at, end: e.end)
                return .value(Expr(kind: .force(f)).placed(e.at, end: e.end))
            }
            return callee
        case .value(let f):
            return .value(forced(f))
        case .method(let recv, let n):
            if (n == "map" || n == "flatMap") && args.count == 1 && args[0].label.isEmpty && isImplicit(recv) {
                // The optional has these, too, and comes first.
                let f = n == "map" ? "__tsOptionalMap" : "__tsOptionalFlatMap"
                if (try? expr(.call(.name(f), [unlabeled(recv)] + args), nil)) != nil {
                    return callee
                }
            }
            let base = forced(recv)
            if implicitNames[n] != nil {
                let f = Expr(kind: .member(base, n)).placed(e.at, e.nameAt, end: e.end)
                if holdsFunction(f) {
                    return .value(Expr(kind: .force(f)).placed(e.at, end: e.end))
                }
            }
            return .method(base, n)
        default:
            return callee
        }
    }

    // Whether `e` has a function type `T!`.
    mutating func holdsFunction(_ e: Expr) -> Bool {
        if isImplicit(e), let t = try? expr(e, nil), let inner = optionalInner(t), case .function = inner {
            return true
        }
        return false
    }
}
