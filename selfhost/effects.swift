// Getters that throw, wait or change the value (`var x: T { get throws }`),
// and computed local variables, as in src/sema/effects.rs.
//
// The parser makes such a getter a method `$get_x`, and a local variable's
// getter and setter the functions `$get_x` and `$set_x`. Here uses of the
// variables become calls of those.

extension Checker {
    // `x.v` whose getter is a method as `x.$get_v()`, and a computed local
    // variable `v` as `$get_v()`.
    func calledGetter(_ e: Expr) -> Expr {
        switch e.kind {
        case .name(let n):
            let getter = getterPrefix + n
            if isComputedLocal(n) {
                return Expr.call(.name(getter), []).placed(like: e)
            }
            if lookupNear(n) != nil {
                return e
            }
            if let s = selfType, hasGetterMethod(s, n, false) {
                return Expr.call(.method(Expr.selfRef.placed(like: e), getter), []).placed(like: e)
            }
            if let s = staticCtx, hasGetterMethod(s, n, true) {
                return Expr.call(.method(Expr.name("Self").placed(like: e), getter), []).placed(like: e)
            }
        case .member(let recv, let n):
            let getter = getterPrefix + n
            if givesGetter(recv, n) {
                return Expr(kind: .call(.method(recv, getter), []), at: e.at, nameAt: e.nameAt, end: e.end)
            }
        default:
            break
        }
        return e
    }

    // `v.x`, whose getter changes `v` and which has a setter, as the
    // subscript that the parser made of those.
    func placedGetter(_ e: Expr) -> Expr {
        var base = e
        var name = ""
        var owner: String? = nil
        switch e.kind {
        case .name(let n):
            if !placedGetters.contains(n) || isComputedLocal(n) || lookupNear(n) != nil {
                return e
            }
            base = Expr.selfRef.placed(like: e)
            name = n
            if let s = selfType, hasGetterPlace(s, n) {
                owner = s
            }
        case .member(let recv, let n):
            base = recv
            name = n
            if case .name("super") = recv.kind {
                return e
            }
            if !placedGetters.contains(n) || typeNamed(recv) != nil {
                return e
            }
            // (The type may be one that is made here.)
            var trial = self
            if let t = try? trial.expr(recv, nil), let s = trial.memberOwner(t), trial.hasGetterPlace(s, n) {
                owner = s
            }
        default:
            return e
        }
        if owner == nil {
            return e
        }
        let index = Expr(kind: .tuple([getterPrefix + name], [Expr.int(0).placed(like: e)])).placed(like: e)
        return Expr(kind: .subscriptExpr(base, index), at: e.at, nameAt: e.nameAt, end: e.end)
    }

    // Whether the property `n` of the type `s` has a getter that changes the
    // value and a setter.
    func hasGetterPlace(_ s: String, _ n: String) -> Bool {
        return placedGetters.contains(n)
            && structs[s]!.methods.contains { isNamed($0.name, "subscript") && $0.labels == [getterPrefix + n] }
    }

    // Whether the getter of `recv`'s property `n` is a method.
    func givesGetter(_ recv: Expr, _ n: String) -> Bool {
        if case .name("super") = recv.kind {
            guard let s = selfType else {
                return false
            }
            return hasGetterMethod(s, n, false)
        }
        if let s = typeNamed(recv) {
            return hasGetterMethod(s, n, true)
        }
        var trial = self
        guard let t = try? trial.expr(recv, nil) else {
            return false
        }
        if case .existential(let all) = t {
            return protocolClosure(all).contains { p in
                protocols[p]?.funcs.contains(where: { $0.name == getterPrefix + n }) ?? false
            }
        }
        guard let s = trial.memberOwner(t) else {
            return false
        }
        return trial.hasGetterMethod(s, n, false)
    }

    // Whether the getter of the property `n` of the type `s` is a method. (A
    // plain property can have one too, which `forwardGetters` made.)
    func hasGetterMethod(_ s: String, _ n: String, _ isStatic: Bool) -> Bool {
        if !hasFunctionSubscript(s, getterPrefix + n, isStatic) || hasGetterPlace(s, n) {
            return false
        }
        var from: String? = s
        while let t = from {
            let info = structs[t]!
            let plain = isStatic
                ? info.statics[n] != nil || info.staticGetters.contains { $0.name == n }
                : fieldNamed(info, n) != nil || info.getters.contains { $0.name == n }
            if plain {
                return false
            }
            from = info.superclass
        }
        return true
    }

    // Whether the nearest local variable `n` is a computed one.
    func isComputedLocal(_ n: String) -> Bool {
        let getter = "func \(getterPrefix)\(n)("
        var i = scopes.count - 1
        while i >= 1 {
            if scopes[i].contains(where: { $0.key.hasPrefix(getter) }) {
                return true
            }
            if scopes[i][n] != nil {
                return false
            }
            i -= 1
        }
        return false
    }

    // `_x.wrappedValue` for the local variable `x`, if it has a property
    // wrapper (see `localPlace`).
    func wrappedLocal(_ n: String, _ e: Expr) -> Expr? {
        let getter = "func \(getterPrefix)\(n)("
        var i = scopes.count - 1
        while i >= 1 {
            if scopes[i].contains(where: { $0.key.hasPrefix(getter) }) {
                for count in 1..<5 where scopes[i]["func \(localPlace)\(count)_\(n)()"] != nil {
                    var made = Expr.name("_" + n).placed(like: e)
                    for _ in 0..<count {
                        made = Expr.member(made, "wrappedValue").placed(like: e)
                    }
                    return made
                }
                return nil
            }
            if scopes[i][n] != nil {
                return nil
            }
            i -= 1
        }
        return nil
    }

    // `v = value` or `v += value` as a call, if `v` is a computed local
    // variable.
    func setComputedLocal(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        guard case .name(let n) = target.kind, isComputedLocal(n) else {
            return nil
        }
        if localFuncs(localSetter + n).isEmpty {
            throw CheckError(
                message: "cannot assign to value: '\(n)' is a get-only property", at: target.at, end: target.end)
        }
        var new = value
        if op != "=" {
            var binary = op
            _ = binary.removeLast()
            new = Expr.binary(binary, target, value).placed(value.at, end: value.end)
        }
        return Expr.call(.name(localSetter + n), [Arg(label: "", value: new)]).placed(target.at, end: value.end)
    }

    // Gives the type `item`, which conforms to the protocols `all`, the
    // methods `$get_v` they ask for, when it has a plain property `v`.
    func forwardGetters(_ item: Item, _ methods: inout [FuncDecl], _ all: [String], _ at: Int, _ end: Int) {
        for p in all {
            for r in protocols[p]?.funcs ?? [] where r.name.hasPrefix(getterPrefix) {
                let n = String(r.name.dropFirst(getterPrefix.count))
                let plain = methods.contains {
                    ($0.kind == "getter" || $0.kind == "staticGetter") && $0.name == n && $0.params.isEmpty
                }
                let inPlace = methods.contains { $0.name == "subscript" && $0.params.first?.label == r.name }
                if methods.contains(where: { $0.name == r.name }) || !plain && !inPlace && !storesProperty(item, n)
                    || inPlace && !r.isMutating
                {
                    continue
                }
                let base = (r.kind == "static" ? Expr.name("Self") : Expr.selfRef).placed(at, end: end)
                let value = Expr(kind: .member(base, n), at: at, nameAt: at, end: end)
                var f = r
                f.throwing = false
                f.throwsType = nil
                f.isAsync = false
                f.isMutating = inPlace
                f.nameAt = at
                f.at = at
                f.end = end
                f.body = [Stmt.returnStmt(value).placed(at, end: end)]
                methods.append(f)
            }
        }
    }

    // Whether `item` has a stored property `n`, static or not.
    func storesProperty(_ item: Item, _ n: String) -> Bool {
        switch item {
        case .typeDecl(let d):
            return d.body.fields.contains { $0.name == n } || d.body.statics.contains { $0.name == n }
        case .enumDecl(let d):
            return d.body.statics.contains { $0.name == n }
        default:
            return false
        }
    }
}
