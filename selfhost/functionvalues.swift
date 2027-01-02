// Function values where a function with other, but fitting, types is
// expected: `let make: () -> Animal = makeDog`. The closure
// `{ [$function = makeDog] in $function() }` takes its place. As
// src/sema/function_values.rs.

extension Checker {
    // Whether a function of type `have` can stand in a closure for a `want`,
    // which has other types.
    func fittingFunction(_ have: Ty, _ want: Ty) -> Bool {
        guard case .function(let given, let result, let has) = have, case .function(let wanted, let needed, let may) = want else {
            return false
        }
        if given.count != wanted.count || (sameTypes(given, wanted) && same(result, needed)) {
            return false
        }
        if throwsIn(has) && (!throwsIn(may) || errorIn(may) != nil) {
            return false
        }
        if has.hasPrefix("async") && !may.hasPrefix("async") {
            return false
        }
        if !convertible(result, needed) {
            return false
        }
        for (k, w) in wanted.enumerated() {
            if case .inoutOf = w {
                return false
            }
            if case .inoutOf = given[k] {
                return false
            }
            if !convertible(w, given[k]) {
                return false
            }
        }
        return true
    }

    // That closure for `value`, a `have`.
    func fittedFunction(_ value: Expr, _ have: Ty) -> Expr {
        guard case .function(let given, _, let has) = have else {
            return value
        }
        var params: [Param] = []
        var args: [Arg] = []
        for k in 0..<given.count {
            params.append(Param(name: "$given\(k)", type: nil))
            args.append(unlabeled(.name("$given\(k)")))
        }
        var call = Expr.call(.name("$function"), args)
        if has.hasPrefix("async") {
            call = Expr(kind: .awaitExpr(call))
        }
        if throwsIn(has) {
            call = Expr(kind: .tryExpr("plain", call))
        }
        var c = Closure(params: params, implicitParams: false, ret: nil, body: [Stmt(kind: .expr(call))])
        c.captureNames = ["$function"]
        c.captureValues = [value]
        return Expr.closure(c)
    }

    // Whether a tuple of type `have` can be taken apart to make a `want`,
    // some of whose parts have other, but fitting, types.
    func fittingTuple(_ have: Ty, _ want: Ty) -> Bool {
        guard case .tuple(let ls, let xs) = have, case .tuple(let ms, let ys) = want, xs.count == ys.count else {
            return false
        }
        var differs = false
        for k in 0..<xs.count {
            if ls[k] != ms[k] && !ls[k].isEmpty && !ms[k].isEmpty {
                return false
            }
            if !same(xs[k], ys[k]) {
                differs = true
                if !convertible(xs[k], ys[k]) {
                    return false
                }
            }
        }
        return differs
    }

    // That tuple, of `value`, a `have`:
    // `{ $tuple in ($tuple.0, $tuple.1) }(value)`.
    func fittedTuple(_ value: Expr, _ have: Ty, _ want: Ty) -> Expr {
        guard case .tuple(let labels, _) = want else {
            return value
        }
        var parts: [Expr] = []
        for k in 0..<labels.count {
            parts.append(.field(.name("$tuple"), k))
        }
        let body = Stmt(kind: .expr(Expr(kind: .tuple(labels, parts))))
        let params = [Param(name: "$tuple", type: written(have))]
        let c = Closure(params: params, implicitParams: false, ret: written(want), body: [body])
        return Expr.call(.value(Expr.closure(c)), [unlabeled(value)])
    }
}
