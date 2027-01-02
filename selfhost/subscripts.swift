// Static and generic subscripts, and those with default arguments, as in
// src/sema/subscripts.rs. The parser makes such a subscript a function named
// `subscript` and, if it can be set, another one, `$set_subscript`, that takes
// the new value last. Here their uses become calls of those: `S[1]` is
// `S.subscript(1)`, and `x[k] = v` is `x.$set_subscript(k, newValue: v)`.

extension Checker {
    // What `base[i...]` calls on a `Collection` of type `t`, which only has
    // a subscript for `i..<j` (see src/sema/collections.swift).
    func collectionSlice(_ t: Ty, _ base: Expr, _ bounds: [Arg]) -> (String, [Arg])? {
        if givenProtocols["Collection"] == nil || !conforms(t, "Collection") {
            return nil
        }
        var name = "__tsPart"
        if let last = bounds.last {
            if last.label == "from" {
                name = "__tsPartFrom"
            } else if last.label == "through" {
                name = bounds.count == 2 ? "__tsPartThrough" : "__tsPartUpThrough"
            } else if bounds.count == 2 {
                return nil
            } else {
                name = "__tsPartUpTo"
            }
        }
        return (name, [unlabeled(base)] + withoutLabels(bounds))
    }

    // The type of `base[i..<j]`, where `base` has the type `t` of the program
    // or the library: its subscript takes a range.
    mutating func typeSlice(_ t: Ty, _ base: Expr, _ index: Expr, _ bounds: [Arg]) throws -> Ty {
        guard case .named = t, let last = bounds.last else {
            throw CheckError(message: "value of type '\(display(t))' has no subscripts")
        }
        var name = "PartialRangeFrom"
        if bounds.count == 2 {
            name = last.label == "through" ? "__tsClosedRange" : "__tsRange"
        } else if last.label != "from" {
            name = last.label == "through" ? "PartialRangeThrough" : "PartialRangeUpTo"
        }
        let range = Expr.call(.name(name), withoutLabels(bounds)).placed(like: index)
        let whole = Expr.subscriptExpr(base, range).placed(access.at, end: access.place.end)
        // It is not the call around it.
        callDepth += 1
        defer { callDepth -= 1 }
        let found = try expr(whole, nil)
        rewrite = Rewrite(depth: exprDepth, expr: whole, expected: nil)
        return found
    }

    // Whether the type `owner` has a subscript that is a function.
    func hasFunctionSubscript(_ owner: String, _ name: String, _ isStatic: Bool) -> Bool {
        let info = structs[owner]!
        for s in isStatic ? info.staticMethods : info.methods where isNamed(s.name, name) {
            return true
        }
        var from: String? = owner
        while let n = from {
            for g in genericMethods[n] ?? [] where isNamed(g.decl.name, name) && (g.decl.kind == "static") == isStatic {
                return true
            }
            from = structs[n]!.superclass
        }
        return false
    }

    // The type that `base` names, in `base[index]`.
    mutating func subscriptedType(_ base: Expr) -> String? {
        if case .typeExpr(let t) = base.kind {
            guard let bt = try? resolveValue(t) else {
                return nil
            }
            return memberOwner(bt)
        }
        // `t[1]` for a `t: S.Type`
        return typeNamed((try? typeBase(base, base)) ?? base)
    }

    // `S[1]` as a call, if `S` names a type with static subscripts.
    mutating func staticSubscript(_ e: Expr) -> Expr? {
        guard case .subscriptExpr(let base, let index) = e.kind, let owner = subscriptedType(base),
            hasFunctionSubscript(owner, "subscript", true)
        else {
            return nil
        }
        let named = Expr.name(owner).placed(like: base)
        return Expr.call(.method(named, "subscript"), subscriptArgs(index)).placed(like: e)
    }

    // Whether `x[index]`, for an `x` whose members `owner` has, means a
    // subscript that is a function.
    func takesFunctionSubscript(_ owner: String, _ index: Expr) -> Bool {
        if !functionSubscripts || !hasFunctionSubscript(owner, "subscript", false) {
            return false
        }
        let labels = subscriptArgs(index).map { $0.label }
        let name = memberName(owner, false, "subscript", labels, access.at)
        if structs[owner]!.getters.contains(where: { $0.name == name && $0.labels == labels }) {
            // Swift prefers one that is not generic.
            var trial = self
            if (try? trial.userSubscript(owner, index)) != nil {
                return false
            }
        }
        return true
    }

    // The type of `base[index]`, where `base` has the type `t`, if it means a
    // subscript that is a function.
    mutating func functionSubscript(_ t: Ty, _ base: Expr, _ index: Expr, _ expected: Ty?) throws -> Ty? {
        guard let owner = memberOwner(t), takesFunctionSubscript(owner, index) else {
            return nil
        }
        let args = subscriptArgs(index)
        let isProperty = args[0].label.hasPrefix(getterPrefix)
        let call = Expr.call(.method(base, "subscript"), args)
            .placed(access.at, isProperty ? access.nameAt : noPlace, end: access.place.end)
        if builtinSelf(owner) != nil {
            // A built-in type has subscripts of its own.
            var trial = self
            if (try? trial.expr(call, expected)) == nil {
                return nil
            }
        }
        // It is not the call around it.
        callDepth += 1
        defer { callDepth -= 1 }
        let t = try expr(call, expected)
        rewrite = Rewrite(depth: exprDepth, expr: call, expected: expected)
        return t
    }

    // Whether `e` is such a subscript that can be set; nil if it is something
    // else.
    func settableSubscript(_ e: Expr) -> Bool? {
        guard let call = subscriptCall(e), case .call(.method(let base, _), _) = call.kind else {
            return nil
        }
        var trial = self
        if let owner = trial.subscriptedType(base) {
            return trial.hasFunctionSubscript(owner, subscriptSetter, true)
        }
        guard let t = try? trial.expr(base, nil), let owner = trial.memberOwner(t) else {
            return nil
        }
        return trial.hasFunctionSubscript(owner, subscriptSetter, false)
    }

    // `x[k]` as a call, if it means a subscript that is a function.
    func subscriptCall(_ e: Expr) -> Expr? {
        var trial = self
        guard functionSubscripts, let e = try? trial.withTypes(placedGetter(e)), case .subscriptExpr(let base, let index) = e.kind else {
            return nil
        }
        if let call = trial.staticSubscript(e) {
            return call
        }
        guard trial.subscriptedType(base) == nil, let t = try? trial.expr(base, nil),
            let owner = trial.memberOwner(t), trial.takesFunctionSubscript(owner, index)
        else {
            return nil
        }
        let call = Expr.call(.method(base, "subscript"), subscriptArgs(index)).placed(like: e)
        if builtinSelf(owner) != nil, (try? trial.expr(call, nil)) == nil {
            return nil
        }
        return call
    }

    // What `target op value` calls if `target` is a subscript that is a
    // function.
    mutating func setFunctionSubscript(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        let target = try withTypes(placedGetter(target))
        guard let settable = settableSubscript(target) else {
            return nil
        }
        _ = try expr(target, nil)
        if !settable {
            throw CheckError(
                message: "cannot assign through subscript: subscript is get-only", at: target.at, end: target.end)
        }
        if op != "=" {
            // It is changed in place.
            return nil
        }
        return try subscriptSet(target, value)
    }

    // The call that gives such a subscript, `target`, the value `new`.
    mutating func subscriptSet(_ target: Expr, _ new: Expr) throws -> Expr {
        guard case .subscriptExpr(let base, let index) = try withTypes(placedGetter(target)).kind else {
            return target
        }
        var args = subscriptArgs(index)
        args.append(Arg(label: "newValue", value: new))
        let receiver = subscriptedType(base).map { Expr.name($0).placed(like: base) } ?? base
        return Expr.call(.method(receiver, subscriptSetter), args)
            .placed(target.at, args[0].label.hasPrefix(getterPrefix) ? target.nameAt : noPlace, end: target.end)
    }
}
