// `let x: Box = .init(1)`, `let xs: Array = [1, 2]`: a type written without
// its type arguments, which come from the value, as in src/sema/unbound.rs.

// The unknowns that stand for missing type arguments, and the generic
// parameters that these are.
struct Unbound {
    var names: [String] = []
    var parameters: [String] = []
}

func isOpenType(_ t: TypeRef) -> Bool {
    if case .name(placeholderType) = t.kind {
        return true
    }
    return false
}

// Whether `t` has `_` for one of its type arguments.
func isPartlyGiven(_ t: TypeRef) -> Bool {
    if case .generic(_, let args) = t.kind {
        return args.contains(where: isOpenType)
    }
    return false
}

extension Checker {
    // The names of the generic parameters of `name`, if that is a generic
    // type which needs its type arguments here.
    func unboundParameters(_ name: String) -> [String] {
        // Inside the type itself its name is that of the instance.
        if param(name) != nil || aliases[name] != nil || structs[name] != nil || nestedTypeName(name) != nil {
            return []
        }
        if let d = genericStructs[name] {
            return d.generics.map { $0.name }
        }
        if let d = genericEnums[name] {
            return d.generics.map { $0.name }
        }
        return ["Array", "Optional", "Dictionary"].contains(name) ? genericParameters(name) : []
    }

    // `t` with every missing type argument as an unknown of its own.
    func opened(_ t: TypeRef, _ out: inout Unbound) -> TypeRef {
        var kind = t.kind
        switch t.kind {
        case .name(placeholderType):
            let name = "$T\(out.names.count)"
            out.names.append(name)
            out.parameters.append("_")
            return TypeRef.name(name).placed(t.at, end: t.end)
        case .name(let n):
            var args: [TypeRef] = []
            for p in unboundParameters(n) {
                let name = "$T\(out.names.count)"
                out.names.append(name)
                out.parameters.append(p)
                args.append(TypeRef.name(name).placed(t.at, end: t.end))
            }
            return args.isEmpty ? t : genericRef(n, args, t.at)
        case .optional(let a):
            kind = .optional(opened(a, &out))
        case .array(let a):
            kind = .array(opened(a, &out))
        case .dict(let k, let v):
            let key = opened(k, &out)
            kind = .dict(key, opened(v, &out))
        case .tuple(let labels, let ts):
            var all: [TypeRef] = []
            for x in ts {
                all.append(opened(x, &out))
            }
            kind = .tuple(labels, all)
        case .generic(let n, let ts):
            var all: [TypeRef] = []
            for x in ts {
                all.append(opened(x, &out))
            }
            kind = .generic(n, all)
        default:
            return t
        }
        return TypeRef(kind: kind, at: t.at, namesAt: t.namesAt, primary: t.primary, end: t.end, isForced: t.isForced)
    }

    // Whether `t` lacks type arguments.
    func isUnbound(_ t: TypeRef) -> Bool {
        var found = Unbound()
        _ = opened(t, &found)
        return !found.names.isEmpty
    }

    // `t` with the type arguments that it lacks, those of the value `e`, and
    // `e`, whose `.member` becomes one of the type.
    mutating func bindUnbound(_ t: TypeRef, _ e: Expr) throws -> (TypeRef, Expr) {
        var unknowns = Unbound()
        let pattern = opened(t, &unknowns)
        if unknowns.names.isEmpty {
            return (t, e)
        }
        var value = e
        let inner = insideOptional(t)
        if let n = openName(inner) {
            // `.a(1)` is `G.a(1)`, and `[1, 2]` for a set `Set([1, 2])`.
            let base = Expr.name(n).placed(inner.at, end: inner.end)
            switch e.kind {
            case .implicitMember(let m) where isGeneric(n):
                value = Expr(kind: .member(base, m), at: e.at, nameAt: e.nameAt, end: e.end)
            case .call(.implicit(let m), let args) where isGeneric(n):
                value = Expr(kind: .call(.method(base, m), args), at: e.at, nameAt: e.nameAt, end: e.end)
            case .array(let all) where n == "Set" && !all.isEmpty:
                value = Expr.call(.name(n), [unlabeled(e)]).placed(like: e)
            case .array(let all) where !all.isEmpty && isGeneric(n):
                let given = [Arg(label: "arrayLiteral", value: all[0])] + all[1...].map { unlabeled($0) }
                value = Expr.call(.name(n), given).placed(like: e)
            // `let ages: KeyValuePairs = ["Ann": 30]`
            case .dict(let keys, let values) where n != "Dictionary" && !keys.isEmpty && isGeneric(n):
                var given: [Arg] = []
                for (i, k) in keys.enumerated() {
                    let pair = Expr.tuple(["", ""], [k, values[i]]).placed(like: k)
                    given.append(Arg(label: i == 0 ? "dictionaryLiteral" : "", value: pair))
                }
                value = Expr.call(.name(n), given).placed(like: e)
            default:
                break
            }
        }
        // `let x: Pair<Int8, _> = Pair(a: 1, b: "x")`
        if case .generic(let n, _) = inner.kind, openName(inner) == nil, isGeneric(n), isPartlyGiven(inner),
            case .call(.name(n), let args) = e.kind
        {
            value = Expr(kind: .call(.type(inner), args), at: e.at, nameAt: e.nameAt, end: e.end)
        }
        var found = try self.value(value, nil)
        // `let b: Base = Derived()`
        if case .generic(let name, _) = insideOptional(pattern).kind,
            let c = ancestors(optionalInner(found) ?? found).first(where: { genericBase($0) == name })
        {
            found = optionalInner(found) == nil ? .named(c) : .optional(.named(c))
        }
        var bound: [String: Ty] = [:]
        do {
            try unify(pattern, found, unknowns.names, &bound)
        } catch let error as CheckError {
            throw error.within(e.at, end: e.end)
        }
        var map: Chosen = []
        for (k, n) in unknowns.names.enumerated() {
            guard let t = bound[n] else {
                throw CheckError(
                    message: "generic parameter '\(unknowns.parameters[k])' could not be inferred", at: e.at, end: e.end)
            }
            map.append((n, written(t)))
        }
        return (replacedNames(pattern, map), value)
    }

    // `Pair<Int8, _>(a: 1, b: "x")` as `Pair(a: 1, b: "x")`, which finds the
    // type arguments that are given in `toldArguments`. What is not of the
    // program, `Dictionary<String, _>(...)`, is cast to the type.
    mutating func partlyGiven(_ t: TypeRef, _ args: [Arg], _ expected: Ty?) throws -> Ty? {
        let name: String
        let types: [TypeRef]
        switch t.kind {
        case .generic(let n, let all):
            name = n
            types = all
        case .dict(let k, let v):
            name = "Dictionary"
            types = [k, v]
        default:
            return nil
        }
        if !types.contains(where: isOpenType) {
            return nil
        }
        if !isGeneric(name) {
            let made = Expr.call(.name(name), args).placed(t.at, end: t.end)
            return try replaced(.cast(made, "as", t), expected)
        }
        var known: [Ty?] = []
        for a in types {
            let given: Ty? = isOpenType(a) ? nil : try resolveValue(a)
            known.append(given)
        }
        toldArguments = (name, known)
        // (On the side: what it notes is of this call, not of the one made.)
        var trial = self
        let made = try trial.inferGenericInit(name, args, args.map { $0.label }, nil)
        let given = trial.typeMembers[made]?.params ?? [:]
        let all = (genericDecl(name)?.generics ?? []).map { written(given[$0.name] ?? .unknown) }
        return try redirect(.type(TypeRef.generic(name, all).placed(t.at, end: t.end)), args, expected)
    }

    // The generic type that `t` is, if it says none of its type arguments.
    func openName(_ t: TypeRef) -> String? {
        switch t.kind {
        case .name(let n):
            return n
        case .generic(let n, let args):
            for a in args {
                guard case .name(placeholderType) = a.kind else {
                    return nil
                }
            }
            return n
        default:
            return nil
        }
    }

    func insideOptional(_ t: TypeRef) -> TypeRef {
        if case .optional(let x) = t.kind {
            return insideOptional(x)
        }
        return t
    }
}
