// `x(1)` for a value whose type has methods `callAsFunction`, or is marked
// `@dynamicCallable`, as in src/sema/callable.rs.

let callAsFunction = "callAsFunction"
let dynamicallyCall = "dynamicallyCall"
let dynamicArguments = "withArguments"
let dynamicKeywords = "withKeywordArguments"

// Whether a method of this name can make its type's values callable.
func makesCallable(_ name: String) -> Bool {
    return isNamed(name, callAsFunction) || isNamed(name, dynamicallyCall)
}

extension Checker {
    // `x(...)` as `x.callAsFunction(...)`, unless `x` is a function.
    func calledValue(_ e: Expr) throws -> Expr {
        guard case .call(let callee, let args) = e.kind else {
            return e
        }
        var value: Expr
        switch callee {
        case .name(let n):
            value = Expr.name(n).placed(like: e)
            if case .none = lookup(n) {
                // (One that a getter gives which is a method.)
                if !getterMethods {
                    return e
                }
                if case .name = calledGetter(withDynamicMember(value)).kind {
                    return e
                }
            }
        case .method(let recv, let n):
            if n == callAsFunction || n == dynamicallyCall || n == "init" {
                return e
            }
            value = Expr(kind: .member(recv, n), at: e.at, nameAt: e.nameAt, end: e.end)
        case .value(let f):
            value = f
        default:
            return e
        }
        var trial = self
        // (Not `expr`, which makes a function of a method that is called here.)
        guard let t = try? trial.exprType(value, nil) else {
            return e
        }
        var callable = false
        if case .existential(let all) = t {
            callable = protocolClosure(all).contains { p in
                protocols[p]?.funcs.contains(where: { $0.name == callAsFunction }) ?? false
            }
        } else if let s = trial.memberOwner(t) {
            callable = trial.hasFunctionSubscript(s, callAsFunction, false)
        }
        if callable {
            noteCalled(value, t)
            return Expr(kind: .call(.method(value, callAsFunction), args), at: e.at, nameAt: e.nameAt, end: e.end)
        }
        if case .existential = t {
            // (An extension of the protocol may give it.)
        } else if let s = trial.memberOwner(t), trial.hasFunctionSubscript(s, dynamicallyCall, false) {
            // One of its own.
        } else {
            return e
        }
        noteCalled(value, t)
        return try trial.dynamicCall(e, value, args, t)
    }

    // Notes the type of `value`, which is called. (It has the place of the call.)
    func noteCalled(_ value: Expr, _ t: Ty) {
        switch value.kind {
        case .name(let n):
            recorder?.add(n, t, value.at, value.at + n.count)
        case .member(_, let n):
            recorder?.add(n, t, value.at, value.nameAt + n.count)
        default:
            break
        }
    }

    // `e`, a call of `value`, if that is `@dynamicCallable`.
    func dynamicCall(_ e: Expr, _ value: Expr, _ args: [Arg], _ t: Ty) throws -> Expr {
        let labeled = args.contains { !$0.label.isEmpty }
        let place = e.nameAt
        for label in labeled ? [dynamicKeywords] : [dynamicArguments, dynamicKeywords] {
            if !hasDynamicCall(t, value, label, place) {
                continue
            }
            var values: [Expr] = []
            var keys: [Expr] = []
            for a in args {
                values.append(a.value)
                keys.append(Expr.str([.lit(a.label)]).placed(like: a.value))
            }
            let list = label == dynamicArguments ? Expr.array(values) : Expr.dict(keys, values)
            let made = [Arg(label: label, value: list.placed(place, end: e.end))]
            return Expr(kind: .call(.method(value, dynamicallyCall), made), at: e.at, nameAt: e.nameAt, end: e.end)
        }
        if labeled && hasDynamicCall(t, value, dynamicArguments, place) {
            let missing = "missing 'dynamicCall(\(dynamicKeywords):)' method"
            throw CheckError(
                message: "'@dynamicCallable' type '\(display(t))' cannot be applied with keyword arguments; \(missing)", at: place)
        }
        return e
    }

    // Whether `value.dynamicallyCall(label:)` exists.
    func hasDynamicCall(_ t: Ty, _ value: Expr, _ label: String, _ place: Int) -> Bool {
        if case .existential = t {
            let list = label == dynamicArguments ? Expr.array([]) : Expr.dict([], [])
            let args = [Arg(label: label, value: list.placed(place, end: place))]
            var trial = self
            let call = Expr.call(.method(value, dynamicallyCall), args).placed(place, end: place)
            return (try? trial.exprType(call, nil)) != nil
        }
        var from = memberOwner(t)
        while let n = from {
            for s in structs[n]!.methods where isNamed(s.name, dynamicallyCall) && s.labels == [label] {
                return true
            }
            for g in genericMethods[n] ?? [] where isNamed(g.decl.name, dynamicallyCall) && g.decl.params.first?.label == label {
                return true
            }
            from = structs[n]!.superclass
        }
        return false
    }
}
