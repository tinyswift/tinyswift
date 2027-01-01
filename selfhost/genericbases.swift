// `Result.success(1)`: a generic type written without its type arguments,
// which come from what is expected or from what the member is given, as in
// src/sema/generic_bases.rs.

extension Checker {
    // `e`, which is `G.member` or `G.member(...)`, with the name of the
    // instance that `G` stands for. Nil if it is something else.
    mutating func withInstance(_ e: Expr, _ expected: Ty?) throws -> Expr? {
        var base: Expr
        var member = ""
        var args: [Arg] = []
        var isCall = false
        switch e.kind {
        case .member(let b, let m):
            (base, member) = (b, m)
        case .call(.method(let b, let m), let all):
            (base, member, args) = (b, m, all)
            isCall = true
        default:
            return nil
        }
        // Inside the type itself its name is that of the instance.
        guard case .name(let name) = base.kind, member != "self", isGenericName(base), param(name) == nil else {
            return nil
        }
        // `Task.sleep` and the like are about no instance;
        // `AsyncStream.makeStream(of:)` says which.
        if name == "Task" || (member == "makeStream" && name.hasPrefix("Async")), !userTask {
            return nil
        }
        var inst = expectedInstance(name, expected) ?? ""
        if inst.isEmpty {
            if isCall && member == "init" {
                inst = try inferGenericInit(name, args, args.map { $0.label }, nil)
            } else {
                inst = try inferMemberBase(name, member, args, expected)
            }
        }
        let named = Expr.name(inst).placed(like: base)
        return Expr(
            kind: isCall ? .call(.method(named, member), args) : .member(named, member), at: e.at, nameAt: e.nameAt, end: e.end)
    }

    // `d[k, default: object].change()`, where a protocol's extension has the
    // mutating method `change`: the object goes into the dictionary, although
    // calling its method doesn't change what `d[k]` is.
    mutating func touchingDefault(_ e: Expr) -> Expr? {
        guard case .call(.method(let base, let name), let args) = e.kind, case .subscriptDefault = base.kind,
            let t = try? expr(base, nil), isClass(t), case .named(let n) = t
        else {
            return nil
        }
        var from: String? = n
        while let c = from {
            if structs[c]!.methods.contains(where: { $0.name == name && $0.kind == "normal" && $0.isMutating }) {
                let place = Expr.inOut(base).placed(like: base)
                let held = Expr.call(.name("__tsTouched"), [unlabeled(place)]).placed(like: base)
                return Expr(kind: .call(.method(held, name), args), at: e.at, nameAt: e.nameAt, end: e.end)
            }
            from = structs[c]!.superclass
        }
        return nil
    }

    // `zip(xs, 1...)`, whose second sequence has no end, has a function of
    // its own.
    func isEndlessZip(_ callee: Callee, _ args: [Arg]) -> Bool {
        if case .name("zip") = callee, args.count == 2, case .call(.name("PartialRangeFrom"), _) = args[1].value.kind,
            case .none = lookup("zip")
        {
            return true
        }
        return false
    }

    func isGenericName(_ e: Expr) -> Bool {
        guard case .name(let n) = e.kind, isGeneric(n), case .none = lookup(n) else {
            return false
        }
        return true
    }

    // Whether what `e` means may depend on what is expected of it: `.a` and
    // `Result.failure(.a)`.
    func wantsContext(_ e: Expr) -> Bool {
        switch e.kind {
        case .paren(let x):
            return wantsContext(x)
        case .member(let base, _), .call(.method(let base, _), _):
            if case .name("Task") = base.kind {
                return false
            }
            return isGenericName(base) || isImplicitMember(base)
        case .call(.name(keyPathName), _):
            return !hasRoot(e)
        case .call(.name(let n), let args):
            return differInResults(n, args)
        default:
            return isImplicitMember(e)
        }
    }

    // The instance of the generic type `name` that `expected` is.
    func expectedInstance(_ name: String, _ expected: Ty?) -> String? {
        guard let e = expected, case .named(let n) = optionalInner(e) ?? e else {
            return nil
        }
        let start = name + "<"
        return n.hasPrefix(start) ? n : nil
    }

    // The bounds `a` and `b` of `a..<b` with one type where one is written
    // out: that of the other, or of the range that is `expected`. Nil if they
    // are fine as they are.
    mutating func rangeBounds(_ args: [Arg], _ expected: Ty?) -> [Arg]? {
        // (`"a"..."z"` can be of characters.)
        let text = args.contains { isStrLiteral($0.value) }
        let literals = args.map { text ? isStrLiteral($0.value) : isNumber($0.value) }
        if !literals.contains(true) {
            return nil
        }
        var bound: Ty? = nil
        if let n = expectedInstance("Range", expected) ?? expectedInstance("ClosedRange", expected) {
            bound = typeMembers[n]?.params["Bound"]
        }
        if bound == nil, let k = literals.firstIndex(of: false), plainExpr(args[k].value) {
            bound = try? expr(args[k].value, nil)
        }
        if bound == nil, args.contains(where: { isDouble($0.value) }) {
            bound = .double
        }
        guard let t = bound, text ? !same(t, .string) : isNumeric(t) && !same(t, .int) else {
            return nil
        }
        return args.map { a in
            guard text ? isStrLiteral(a.value) : isNumber(a.value) else {
                return a
            }
            let e = a.value
            return Arg(label: a.label, value: Expr(kind: .cast(e, "as", written(t)), at: e.at, nameAt: e.nameAt, end: e.end))
        }
    }

    // The generic type `name` as a declaration with a body, also an enum.
    func genericDecl(_ name: String) -> TypeDecl? {
        if let e = genericEnums[name] {
            return TypeDecl(
                kind: "enum", name: name, generics: e.generics, superclass: nil, conforms: e.conforms, noncopyable: e.noncopyable,
                body: e.body, nameAt: e.nameAt)
        }
        return genericStructs[name] ?? extendedGenerics[name]
    }

    // The instance of `name` whose static method or case `member` takes
    // `args`.
    mutating func inferMemberBase(_ name: String, _ member: String, _ args: [Arg], _ expected: Ty?) throws -> String {
        let d = genericDecl(name)!
        var failed: CheckError? = nil
        for c in d.body.cases where c.name == member && c.payload.count == args.count {
            do {
                return try inferArguments(name, d.generics, [], c.payload.map { Optional($0) }, [], args)
            } catch let error as CheckError {
                failed = failed ?? error
            }
        }
        // Those that say more about what they take come first.
        let named = d.body.methods.filter { $0.kind == "static" && $0.name == member }
        var ordered: [FuncDecl] = []
        for k in 0...(named.map { $0.params.count }.max() ?? 0) {
            ordered += named.filter { m in m.params.filter { !hasParts($0.type) }.count == k }
        }
        for m in ordered {
            var sig = Sig(name: member, labels: methodLabels(m), params: [], ret: .void)
            sig.defaults = paramDefaults(m)
            sig.passing = paramPassing(m)
            noteDelaying(m.name, sig.passing)
            let (filled, labels) = withDefaults([sig], args, args.map { $0.label })
            if labels != sig.labels {
                continue
            }
            do {
                return try inferArguments(name, d.generics, m.generics, m.params.map { Optional($0.type) }, m.requires, filled)
            } catch let error as CheckError {
                failed = failed ?? error
            }
            // `let xs: [Row<Int>] = Rows.none()`: what it gives says more.
            if let want = expected, !hasUnknown(want), let ret = m.ret {
                let value = checked(want, .null)
                var params: [TypeRef?] = [ret]
                params += m.params.map { Optional($0.type) }
                if let t = try? inferArguments(
                    name, d.generics, m.generics, params, m.requires, [Arg(label: "", value: value)] + filled)
                {
                    return t
                }
            }
        }
        throw failed
            ?? CheckError(message: "generic parameter '\(d.generics[0].name)' could not be inferred", at: calleePlace)
            .noted("write the type arguments, as in '\(name)<Int>.\(member)'")
    }
}

// Whether `t` is made of other types, as `[T]` is.
func hasParts(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .array, .dict, .generic, .tuple, .function:
        return true
    default:
        return false
    }
}

// Whether `e` is what `touchingDefault` makes of an object in a dictionary.
func isTouched(_ e: Expr) -> Bool {
    if case .call(.name("__tsTouched"), _) = e.kind {
        return true
    }
    return false
}

// Whether `e` is a number that is written out, with a fraction.
func isDouble(_ e: Expr) -> Bool {
    switch e.kind {
    case .float:
        return true
    case .paren(let x):
        return isDouble(x)
    case .unary(_, let x):
        return isDouble(x)
    default:
        return false
    }
}

// Whether `e` is a number that is written out.
func isNumber(_ e: Expr) -> Bool {
    switch e.kind {
    case .int, .float:
        return true
    case .paren(let x):
        return isNumber(x)
    case .unary(_, let x):
        return isNumber(x)
    default:
        return false
    }
}
