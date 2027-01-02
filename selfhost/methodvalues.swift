// Methods and initializers used as values: `P.init`, `p.add`, `P.add` and
// `P.make` stand for closures that call them, as do built-in and generic
// functions where a function type is expected. As src/sema/method_values.rs.

// What a function value calls.
enum Called {
    // `Type(...)`, `Type.name(...)` or `name(...)`.
    case plain(Callee)
    // The method of a value, worked out when the closure is made.
    case bound(Expr, String)
    // The method of the first argument: `P.add(p)(1)`.
    case unbound(Ty, String)
}

// What the value needs to know of the function.
struct Meant {
    let labels: [String]
    let params: [Ty]
    var throwing = false
    var isAsync = false
}

// `String.init(cString:)`, whose declaration the library doesn't have: a
// function with these labels that takes what is wanted.
func asWritten(_ labels: [String]?, _ want: ([Ty], Ty)?) -> Meant? {
    guard let labels, let (params, _) = want, labels.count == params.count else {
        return nil
    }
    return Meant(labels: labels, params: params)
}

func meant(_ s: Sig) -> Meant {
    return Meant(labels: s.labels, params: s.valueParams, throwing: s.throwsType != nil, isAsync: s.isAsync)
}

// `f(x:_:)`: the name and the labels ("" for none).
func nameParts(_ written: String) -> (String, [String]?) {
    if !written.hasSuffix(")") {
        return (written, nil)
    }
    var name = ""
    var labels: [String] = []
    var part = ""
    var inside = false
    for c in written {
        if c == "(" {
            inside = true
        } else if !inside {
            name.append(c)
        } else if c == ":" {
            labels.append(part == "_" ? "" : part)
            part = ""
        } else {
            part.append(c)
        }
    }
    return (name, labels)
}

// Whether a function with the parameters `own` can be given values of the
// types `ps`, or a tuple of them.
func fits(_ own: [Ty], _ ps: [Ty]) -> Bool {
    if own.count > 1 && ps.count == 1, case .tuple(_, let elems) = ps[0] {
        return sameTypes(own, elems)
    }
    return sameTypes(own, ps)
}

// What `memberNames` has if a type of the program has a subscript with
// `default:`.
let ownDefault = "subscript(_:default:)"

// What the methods and enum cases of `items` are called.
func memberNames(_ items: [Item]) -> [String: Bool] {
    var out: [String: Bool] = [:]
    func add(_ methods: [FuncDecl]) {
        for m in methods where m.kind == "normal" || m.kind == "static" {
            out[m.name] = true
        }
        // `subscript(k: K, default d: V) -> V`: not only dictionaries have it.
        if methods.contains(where: { $0.params.contains(where: { $0.label == "default" }) }) {
            out[ownDefault] = true
        }
    }
    for item in items {
        switch item {
        case .typeDecl(let d), .extensionDecl(let d):
            add(d.body.methods)
        case .enumDecl(let d):
            add(d.body.methods)
            for c in d.body.cases where !c.payload.isEmpty {
                out[c.name] = true
            }
        default:
            break
        }
    }
    return out
}

extension Checker {
    // The parameters and result of the function type `t`, if it is one.
    func functionParts(_ t: Ty?) -> ([Ty], Ty)? {
        if let w = withoutOptionals(t), case .function(let ps, let r, _) = w {
            return (ps, r)
        }
        return nil
    }

    // Whether `e`, which has been refused as something else, is worth a
    // second look.
    func mayBeMethod(_ e: Expr, _ expected: Ty?) -> Bool {
        if !access.isUser(e.at) {
            return false
        }
        switch e.kind {
        case .member(_, let name):
            return name == "init" || name.hasSuffix(")") || ownMembers[name] != nil || functionParts(expected) != nil
        case .name(let name):
            if name.hasSuffix(")") {
                return true
            }
            if isVariable(name) {
                return false
            }
            return functionParts(expected) != nil || (selfType != nil || staticCtx != nil) && ownMembers[name] != nil
        default:
            return false
        }
    }

    // `zip(a, b).map(add)`: the closure that gives the parts of one tuple to
    // a function with several parameters.
    mutating func spreadFunction(_ e: Expr, _ expected: Ty?) -> Expr? {
        guard let want = functionParts(expected), want.0.count == 1, case .tuple(_, let elems) = want.0[0],
            elems.count > 1, case .name(let name) = e.kind
        else {
            return nil
        }
        let count = elems.count
        if case .none = lookup(name) {
            let names = functionNames(name)
            var found = funcs.filter { names.contains($0.name) && $0.params.count == count && asWritten($0.passing) }
            if found.count > 1 {
                found = found.filter { fits($0.valueParams, want.0) }
            }
            if let sig = found.last {
                return calling(.plain(.name(name)), meant(sig), want, e)
            }
        }
        guard let t = try? exprType(e, nil), case .function(let ps, _, let effects) = t, ps.count == count else {
            return nil
        }
        let m = Meant(labels: ps.map { _ in "" }, params: ps, throwing: throwsIn(effects), isAsync: effects.contains("async"))
        return calling(.plain(.name(name)), m, want, e)
    }

    // The closure that the method or function named by `e` stands for.
    mutating func methodValue(_ e: Expr, _ expected: Ty?) throws -> Expr? {
        let want = functionParts(expected)
        switch e.kind {
        case .member(let base, let written):
            let (name, labels) = nameParts(written)
            // `Box.init` of a `Box<T>`: the arguments say what `T` is.
            if name == "init", case .name(let n) = base.kind, let m = genericInitializer(n, labels, want) {
                return calling(.plain(.name(n)), m, want, e)
            }
            if mayNameType(base) {
                guard let ref = namedType(base), let t = try? resolveValue(ref) else {
                    return nil
                }
                if name == "init" {
                    let sig = try initializerMeant(t, labels, want) ?? asWritten(labels, want)
                    // (What is made with labels goes by the name.)
                    let simple = isNumeric(t) || same(t, .string) || same(t, .character) || same(t, .bool)
                    return calling(.plain(simple ? .name(display(t)) : .type(self.written(t))), sig, want, e)
                }
                if let sig = try choose(t, "static", name, labels, want) {
                    return calling(.plain(.method(base, name)), sig, want, e)
                }
                if case .named(let n) = t, let c = caseNamed(structs[n]!, name), !c.payload.isEmpty,
                    labels == nil || labels! == c.labels {
                    let m = Meant(labels: c.labels, params: c.payload)
                    return calling(.plain(.method(base, name)), m, want, e)
                }
                // `P.add`: a function of the `P` that gives one of the rest.
                let rest = want == nil ? nil : functionParts(want!.1)
                guard let sig = try choose(t, "normal", name, labels, rest) else {
                    return nil
                }
                return calling(.unbound(t, name), sig, rest, e)
            }
            guard let t = try? expr(base, nil) else {
                return nil
            }
            let sig = try choose(t, "normal", name, labels, want)
            if sig == nil {
                if case .named = t {
                    return nil
                }
                if want == nil {
                    return nil
                }
            }
            return calling(.bound(base, name), sig ?? asWritten(labels, want), want, e)
        case .name(let written):
            let (name, labels) = nameParts(written)
            // The methods of `self` first.
            if let s = selfType, let sig = try choose(selfTypeOf(s), "normal", name, labels, want) {
                return calling(.bound(.selfRef, name), sig, want, e)
            }
            if selfType == nil, let s = staticCtx, let sig = try choose(selfTypeOf(s), "static", name, labels, want) {
                return calling(.plain(.method(.name("Self"), name)), sig, want, e)
            }
            let names = functionNames(name)
            if let ls = labels {
                let all = funcs.filter { names.contains($0.name) && $0.labels == ls }
                if all.count == 1 && asWritten(all[0].passing) {
                    return calling(.plain(.name(name)), meant(all[0]), want, e)
                }
            }
            guard let (ps, _) = want else {
                return nil
            }
            // `zip(a, b).map(max)`: one tuple for all parameters.
            var parts: [Ty] = []
            if ps.count == 1, case .tuple(_, let elems) = ps[0] {
                parts = elems
            }
            var known: Meant? = nil
            for g in genericFuncs where known == nil && names.contains(g.name) {
                let own = paramLabels(g)
                if (own.count == ps.count || own.count == parts.count) && (labels == nil || own == labels!) {
                    known = Meant(labels: own, params: own.count == ps.count ? ps : parts)
                }
            }
            if known == nil && (name == "max" || name == "min") && parts.count == 2 {
                known = Meant(labels: ["", ""], params: parts)
            }
            if known == nil && !isBuiltinFuncName(name) {
                return nil
            }
            return calling(.plain(.name(name)), known, want, e)
        default:
            return nil
        }
    }

    // Whether `e` names a generic function, or one that the checker knows.
    func isGenericFunction(_ e: Expr) -> Bool {
        guard case .name(let written) = e.kind else {
            return false
        }
        let (name, _) = nameParts(written)
        guard case .none = lookup(name) else {
            return false
        }
        let names = functionNames(name)
        if funcs.contains(where: { names.contains($0.name) }) {
            return false
        }
        return isBuiltinFuncName(name) || genericFuncs.contains { names.contains($0.name) }
    }

    // The method `name` of `t` that is meant.
    func choose(_ t: Ty, _ kind: String, _ name: String, _ labels: [String]?, _ want: ([Ty], Ty)?) throws -> Meant? {
        var found: [Sig] = []
        var owner = memberOwner(t)
        while let o = owner, let info = structs[o] {
            let all = kind == "init" ? info.inits : kind == "static" ? info.staticMethods : info.methods
            for s in all where kind == "init" || isNamed(s.name, name) {
                // (Overridden ones of a superclass come later.)
                if !found.contains(where: { $0.labels == s.labels && sameTypes($0.params, s.params) }) {
                    found.append(s)
                }
            }
            owner = kind == "init" ? nil : info.superclass
        }
        if let ls = labels {
            found = found.filter { $0.labels == ls }
        }
        if let (ps, r) = want {
            if found.count > 1 {
                found = found.filter { fits($0.valueParams, ps) }
            }
            if found.count > 1 && !hasUnknown(r) {
                found = found.filter { same($0.ret, r) }
            }
        }
        if found.count > 1 {
            throw CheckError(message: "ambiguous use of '\(name)'", at: access.nameAt)
        }
        guard let sig = found.first else {
            return try genericMethodMeant(t, kind, name, labels, want)
        }
        if kind == "normal" && sig.isMutating {
            throw CheckError(message: "cannot reference 'mutating' method as function value", at: access.nameAt)
        }
        if !asWritten(sig.passing) {
            throw CheckError(
                message: "using '\(name)' as a value is not supported yet, for its default or variadic arguments",
                at: access.nameAt)
        }
        return meant(sig)
    }

    // The generic method `name` of `t` that is meant for the parameters that
    // are wanted.
    func genericMethodMeant(_ t: Ty, _ kind: String, _ name: String, _ labels: [String]?, _ want: ([Ty], Ty)?) throws -> Meant? {
        guard let (ps, _) = want, kind != "init" else {
            return nil
        }
        var parts: [Ty] = []
        if ps.count == 1, case .tuple(_, let elems) = ps[0] {
            parts = elems
        }
        var owner = memberOwner(t)
        while let o = owner, let info = structs[o] {
            for types in [ps, parts] {
                var own: [FuncDecl] = []
                for m in genericMethods[o] ?? [] where m.decl.name == name && m.decl.kind == kind && !types.isEmpty {
                    let f = m.decl
                    if f.params.count == types.count && (labels == nil || labels! == f.params.map { $0.label ?? "" }) {
                        own.append(f)
                    }
                }
                guard let f = own.first else {
                    continue
                }
                if own.count > 1 {
                    throw CheckError(message: "ambiguous use of '\(name)'", at: access.nameAt)
                }
                if f.isMutating && !info.isClass {
                    throw CheckError(message: "cannot reference 'mutating' method as function value", at: access.nameAt)
                }
                return Meant(labels: f.params.map { $0.label ?? "" }, params: types, throwing: f.throwing, isAsync: f.isAsync)
            }
            owner = info.superclass
        }
        return nil
    }

    // The initializer of `t` that `T.init` means, if its parameters are
    // known: a built-in type's are not.
    func initializerMeant(_ t: Ty, _ labels: [String]?, _ want: ([Ty], Ty)?) throws -> Meant? {
        guard let n = memberOwner(t), builtinSelf(n) == nil, let info = structs[n] else {
            return nil
        }
        if !info.isClass && !info.isEnum && !ownInit.contains(genericBase(n)) {
            let names = info.fields.map { $0.name }
            let types = info.fields.map { $0.ty! }
            if (want == nil || fits(types, want!.0)) && (labels == nil || labels! == names) {
                return Meant(labels: names, params: types)
            }
        }
        var chosen = try choose(t, "init", "init", labels, want)
        // (An `init?` itself throws where it returns `nil`.)
        if let m = chosen, let f = failables(n).first(where: { $0.labels == m.labels && sameTypes($0.params, m.params) }) {
            chosen!.throwing = f.throwsType != nil
        }
        return chosen
    }

    // The initializer that `n.init` means for the parameters that are
    // wanted, if `n` is a generic type.
    func genericInitializer(_ n: String, _ labels: [String]?, _ want: ([Ty], Ty)?) -> Meant? {
        guard let (ps, _) = want else {
            return nil
        }
        var parts: [Ty] = []
        if ps.count == 1, case .tuple(_, let elems) = ps[0] {
            parts = elems
        }
        var all: [[String]] = []
        if let d = genericStructs[n] {
            for m in d.body.methods where m.kind == "init" {
                all.append(m.params.map { $0.label ?? "" })
            }
            if all.isEmpty && d.kind == "struct" {
                all.append(d.body.fields.map { $0.name })
            }
        } else if let d = genericEnums[n] {
            for m in d.body.methods where m.kind == "init" {
                all.append(m.params.map { $0.label ?? "" })
            }
        } else {
            return (n == "Array" || n == "Set") && ps.count == 1 && labels == nil ? Meant(labels: [""], params: ps) : nil
        }
        for types in [ps, parts] {
            for l in all where !l.isEmpty && l.count == types.count && (labels == nil || labels! == l) {
                return Meant(labels: l, params: types)
            }
        }
        return nil
    }

    // `{ $a, $b in called($a, label: $b) }`.
    func calling(_ called: Called, _ known: Meant?, _ want: ([Ty], Ty)?, _ e: Expr) -> Expr? {
        var plain = known
        if plain == nil, let (ps, _) = want {
            plain = Meant(labels: ps.map { _ in "" }, params: ps)
        }
        guard let m = plain else {
            return nil
        }
        var params: [Param] = []
        var args: [Arg] = []
        // `zip(a, b).map(P.init)`: one tuple for all parameters.
        var spread = false
        if let (ps, _) = want, ps.count == 1, case .tuple(_, let elems) = ps[0], elems.count == m.params.count {
            spread = true
            params.append(Param(name: "$arg0", type: hasUnknown(ps[0]) ? nil : written(ps[0]), at: e.at))
        }
        for k in 0..<m.params.count {
            if spread {
                let value = Expr.field(Expr.name("$arg0").placed(like: e), k).placed(like: e)
                args.append(Arg(label: m.labels[k], value: value))
                continue
            }
            let name = "$arg\(k)"
            var value = Expr.name(name).placed(like: e)
            if case .inoutOf = m.params[k] {
                value = Expr.inOut(value).placed(like: e)
            }
            args.append(Arg(label: m.labels[k], value: value))
            params.append(Param(name: name, type: hasUnknown(m.params[k]) ? nil : written(m.params[k]), at: e.at))
        }
        let base = "$base"
        var call = Expr.null
        switch called {
        case .plain(let callee):
            call = .call(callee, args)
        case .bound(_, let name), .unbound(_, let name):
            call = .call(.method(Expr.name(base).placed(like: e), name), args)
        }
        call = call.placed(like: e)
        if m.isAsync {
            call = Expr.awaitExpr(call).placed(like: e)
        }
        if m.throwing {
            call = Expr.tryExpr("plain", call).placed(like: e)
        }
        var closure = Closure(
            params: params, implicitParams: false, ret: nil, body: [Stmt(kind: .expr(call), at: e.at, end: e.end)])
        closure.throws = m.throwing
        closure.isAsync = m.isAsync
        closure.endAt = e.end
        switch called {
        case .plain:
            break
        case .bound(let value, _):
            closure.captureNames = [base]
            closure.captureValues = [access.isUser(value.at) ? value : value.placed(like: e)]
        case .unbound(let t, _):
            let inner = Expr.closure(closure).placed(like: e)
            closure = Closure(
                params: [Param(name: base, type: written(t), at: e.at)], implicitParams: false, ret: nil,
                body: [Stmt(kind: .expr(inner), at: e.at, end: e.end)])
            closure.endAt = e.end
        }
        return Expr.closure(closure).placed(like: e)
    }
}

extension Checker {
    // A program's own `max` next to Swift's: where its functions take the
    // arguments they are meant, and otherwise the one that the checker
    // itself knows (see `Resolver`, which finds the uses).
    mutating func ownOrBuiltin(_ e: Expr, _ expected: Ty?) throws -> Ty? {
        let name: String
        var args: [Arg]? = nil
        switch e.kind {
        case .name(let n):
            name = n
        case .call(.name(let n), let given):
            name = n
            args = given
        default:
            return nil
        }
        guard let last = access.overloads[name]?.last, isBuiltinFuncName(last.name) else {
            return nil
        }
        func named(_ n: String) -> Expr {
            let kind: ExprKind = args.map { .call(.name(n), $0) } ?? .name(n)
            return Expr(kind: kind, at: e.at, nameAt: e.nameAt, end: e.end)
        }
        var failed: CheckError? = nil
        do {
            guard args == nil, let want = withoutOptionals(expected), case .function(let wanted, _, _) = want else {
                return try replaced(named(name + ownFunctions), expected)
            }
            // (On the side, so that no instance stays of what is not meant.)
            var trial = self
            if case .function(let have, _, _) = try trial.exprType(named(name + ownFunctions), expected), sameTypes(wanted, have) {
                return try replaced(named(name + ownFunctions), expected)
            }
            // (A function of other parameters is not the one meant.)
        } catch let error as CheckError {
            failed = error
        }
        do {
            return try replaced(named(last.name), expected)
        } catch let error as CheckError {
            if let first = failed {
                throw first
            }
            return try replaced(named(name + ownFunctions), expected)
        }
    }
}
