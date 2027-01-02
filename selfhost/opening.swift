// What an `any P` value does with the value it holds, beyond the calls that
// every value of the type answers alike: `p.move()` that changes it,
// `p.count = 1`, requirements that give a `Self` or an associated type, casts
// to another `any Q`, and generic functions that take it as their `T: P`.
// (src/sema/opening.rs in the Rust compiler.)
//
// Each is a function `__cN(p, ...)` that asks `p` for a function that does it
// for the type of the value it holds, and calls that:
//
//     func __wN<X>(_ x: X) -> (inout any P, Int) -> R {
//         return { (b: inout any P, a0: Int) in
//             var c = b as! X
//             b = nothing
//             defer { b = c }
//             return c.move(by: a0)
//         }
//     }
//     func __cN(_ p: inout any P, _ a0: Int) -> R { return p.__wN()(&p, a0) }
//
// `__wN` is one more requirement of `P`, which `fillWitnesses` meets once all
// types whose values become an `any P` are known.

// The variable that holds the `any P` in such a function.
let heldName = "__held"

// The `any P` that holds nothing, which is in `heldName` while its value is
// changed: so nothing else holds the value, and changing it copies nothing.
let nothingName = "__nothing"

// See `asAny`.
let asAnyName = "__asAny"

// A requirement `__wN`, and the instances of it for the types that need one.
struct OpenedNeed {
    let any: Ty
    let decl: FuncDecl
    // The types that it names.
    let names: [String: Ty]
    let ret: Ty
    // What asked for it first.
    let at: Int
    let end: Int
    var done: [(type: Ty, symbol: String)] = []
}

// What to do with the value in an `any P`.
struct Doing {
    // The parameters: the first is the `any P`, unless `me` is another.
    var params: [Ty]
    var inouts: [Bool]
    // Which of them is the `any P`.
    var me = 0
    var ret: Ty
    var throwsType: Ty? = nil
    var isAsync = false
    // The expression (or an assignment), in which `__c` is the value and
    // `__a1` the parameter with that index.
    var body: String
    // The function that `__callee` in `body` calls.
    var callee = ""
    // The type whose method or static method `__cN` is to be. A method's
    // `self` is the first parameter.
    var owner: String? = nil
    var isMethod = false
    // For errors about its arguments.
    var standsFor = ""
}

// `text` as declarations of functions, with `callee` for the name `__callee`.
// Starts what that takes for the hidden name of a `lazy` property.
let lazyName = "__lazy_name_"

func openedFunctions(_ text: String, _ callee: String) throws -> [FuncDecl] {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false, library: true)
    var tokens = try lexer.run()
    for k in 0..<tokens.count {
        if case .ident("__callee") = tokens[k].tok {
            tokens[k] = renamed(tokens[k], .ident(callee))
        } else if case .ident(let n) = tokens[k].tok, n.hasPrefix(lazyName) {
            tokens[k] = renamed(tokens[k], .ident(lazyPrefix + n.dropFirst(lazyName.count)))
        }
    }
    var parser = Parser(toks: try parserTokens(tokens), pos: 0)
    var out: [FuncDecl] = []
    for item in try parser.file().items {
        if case .function(let f) = item {
            out.append(f)
        }
    }
    return out
}

// The arguments `a: __a1, __a2`.
func argumentsText(_ labels: [String], _ inouts: [Bool]) -> String {
    var out: [String] = []
    for k in 0..<labels.count {
        out.append("\(labels[k].isEmpty ? "" : labels[k] + ": ")\(inouts[k] ? "&" : "")__a\(k + 1)")
    }
    return out.joined(separator: ", ")
}

extension Checker {
    // Whether the values of the `any P` type `t` are objects.
    func holdsObjects(_ t: Ty) -> Bool {
        guard case .existential(let ps) = t else {
            return false
        }
        return protocolClosure(ps).contains { $0 == "AnyObject" || constraints.userClasses[$0] != nil }
    }

    // Whether `t`, or what it holds as an optional, is a reference.
    func isReference(_ t: Ty) -> Bool {
        let t = optionalInner(t) ?? t
        return isClass(t) || holdsObjects(t)
    }

    // The function `__cN` that does `doing`, which `key` names among those
    // of the `any P` type.
    mutating func opened(_ key: String, _ doing: Doing, _ at: Int, _ end: Int) throws -> Sig {
        let any = doing.params[doing.me]
        let key = display(any) + " " + key
        if let n = erased.calls[key] {
            return erased.functions["__c\(n)"]!
        }
        let n = erased.opened.count
        var names = ["__R": doing.ret]
        if let t = optionalInner(doing.ret) {
            names["__T"] = t
        }
        if let o = doing.owner {
            names["__S"] = selfTypeOf(o)
        }
        var types: [String] = []
        var closure: [String] = []
        var own: [String] = []
        var args: [String] = []
        for i in 0..<doing.params.count {
            names["__A\(i)"] = doing.params[i]
            let name = i == doing.me ? heldName : "__a\(i)"
            let written = "\(doing.inouts[i] ? "inout " : "")__A\(i)"
            closure.append("\(name): \(written)")
            let isSelf = i == 0 && doing.isMethod
            if !isSelf {
                own.append("_ \(name): \(written)")
            }
            args.append((doing.inouts[i] ? "&" : "") + (isSelf ? "self" : name))
            types.append(written)
        }
        var void = false
        if case .void = doing.ret {
            void = true
        }
        var effects = ""
        var before = void ? "" : "return "
        if doing.isAsync {
            effects += "async "
        }
        if doing.throwsType != nil {
            effects += "throws "
            before += "try "
        }
        if doing.isAsync {
            before += "await "
        }
        let result = void ? "" : "-> __R "
        let take =
            doing.inouts[doing.me]
            ? "var __c = \(heldName) as! __X\n\(heldName) = \(nothingName)\ndefer {\n\(heldName) = __c\n}"
            : "let __c = \(heldName) as! __X"
        let source = [
            "func __w\(n)<__X>(_ __x: __X) -> (\(types.joined(separator: ", "))) \(effects)-> \(void ? "Void" : "__R") {",
            "return { (\(closure.joined(separator: ", "))) \(effects)\(result)in", take, before + doing.body, "}", "}",
            "func __c\(n)(\(own.joined(separator: ", "))) \(effects)\(result){",
            "\(before)\(heldName).__w\(n)()(\(args.joined(separator: ", ")))", "}", "",
        ].joined(separator: "\n")
        let made = try openedFunctions(source, doing.callee)
        var call = made[1]
        if doing.owner != nil {
            call.kind = doing.isMethod ? "normal" : "static"
            call.isMutating = doing.isMethod && doing.inouts[0]
        }
        let saved = (typeParams, genericsOK)
        for (k, v) in names {
            typeParams[k] = v
        }
        genericsOK = true
        defer { (typeParams, genericsOK) = saved }
        let types2 = typeParams
        var declared = try signature(call, doing.owner)
        if let o = doing.owner {
            declared.owner = o
            declared.kind = call.kind
            declared.isInstance = true
        }
        var sig = keep(call, declared, doing.owner)
        sig.standsFor = doing.standsFor
        let ret = try resolve(made[0].ret!)
        pending.append(PendingBody(decl: call, sig: sig, types: types2, owner: doing.owner))
        erased.calls[key] = n
        erased.functions["__c\(n)"] = sig
        erased.opened.append(OpenedNeed(any: any, decl: made[0], names: names, ret: ret, at: at, end: end))
        return sig
    }

    // Meets the requirements `__wN` for the types whose values became an
    // `any P` so far. Whether that made any function.
    mutating func fillWitnesses() throws -> Bool {
        widenHeld()
        try askForMirrors()
        var some = false
        for n in 0..<erased.opened.count {
            let o = erased.opened[n]
            for t in erased.held[display(o.any)] ?? [] where !o.done.contains(where: { same($0.type, t) }) {
                var bound = o.names
                bound["__X"] = t
                try instantiateExtended(t)
                if erased.calls[display(o.any) + " " + mirrorOf] == n {
                    _ = try mirrorFunction(t)
                }
                let sig = try instance(o.decl, bound, nil, noPlace)
                erased.opened[n].done.append((t, sig.symbol))
                some = true
            }
        }
        return some
    }

    // Meets the requirement `name`, a `__wN`, for the type `t` after the
    // check: for a cast in a method of the library, which is not checked.
    mutating func lateWitness(_ name: String, _ t: Ty) throws {
        guard name.hasPrefix("__w"), let n = Int(name.dropFirst(3)), n < erased.opened.count, openedWitness(name, t) == nil
        else {
            return
        }
        let o = erased.opened[n]
        guard (erased.held[display(o.any)] ?? []).contains(where: { same($0, t) }) else {
            return
        }
        var bound = o.names
        bound["__X"] = t
        try instantiateExtended(t)
        let sig = try instance(o.decl, bound, nil, noPlace)
        erased.opened[n].done.append((t, sig.symbol))
    }

    // The function that meets the requirement `name`, a `__wN`, for a value
    // of the type `t` or a superclass of it.
    func openedWitness(_ name: String, _ t: Ty) -> String? {
        guard name.hasPrefix("__w"), let n = Int(name.dropFirst(3)), n < erased.opened.count else {
            return nil
        }
        var from: Ty? = t
        while let t = from {
            for d in erased.opened[n].done where same(d.type, t) {
                return d.symbol
            }
            from = nil
            if case .named(let c) = t, let s = structs[c]?.superclass {
                from = .named(s)
            }
        }
        return nil
    }

    // Whether the type `t` in a member of the protocols of `any` has `Self`
    // or an associated type in it.
    func isOfSelf(_ t: TypeRef, _ any: [String]) -> Bool {
        let t = replacedNames(t, writtenBounds(any))
        if mentionsSelf(t) {
            return true
        }
        if case .opaque = t.kind {
            // Another type for each `Self`.
            return true
        }
        for p in protocolClosure(any) {
            for a in protocols[p]?.assoc ?? [] where mentionsName(t, a.name) {
                return true
            }
        }
        return false
    }

    // `t`, a type in the declaration of a member of the protocols of `any`,
    // as `any` gives it: `Self` is `any` and an associated type the `any Q`
    // of what it conforms to. Nil for one of another type made of those.
    mutating func covariant(_ t: TypeRef, _ any: [String]) -> Ty? {
        switch t.kind {
        case .name("Self"):
            return classHeld(any) ?? .existential(any)
        case .name(let n):
            let plain = n.hasPrefix("Self.") ? String(n.dropFirst(5)) : n
            if let q = assocBound(plain, any) {
                return q
            }
        case .member(let base, let n):
            if case .name("Self") = base.kind {
                return assocBound(n, any)
            }
        case .optional(let inner):
            if let q = covariant(inner, any) {
                return .optional(q)
            }
            return nil
        case .opaque(let protos):
            return try? constrainedType(protos, [], t.primary)
        default:
            break
        }
        return isOfSelf(t, any) ? nil : try? resolve(replacedNames(t, writtenBounds(any)))
    }

    // The `any Q` that the associated type `name` of `any` is known to be.
    mutating func assocBound(_ name: String, _ any: [String]) -> Ty? {
        for (n, t) in bounds(any) where n == name {
            return t
        }
        var found = false
        var all: [String] = []
        for p in protocolClosure(any) {
            for a in protocols[p]?.assoc ?? [] where a.name == name {
                found = true
                all += a.constraints.filter { $0 != "Sendable" }
            }
        }
        return found ? try? existentialType(all, []) : nil
    }

    // The members named `name` that the protocols of `any` require or have
    // from an extension.
    func protocolMembers(_ any: [String], _ name: String) -> [FuncDecl] {
        let ps = protocolClosure(any)
        var out: [FuncDecl] = []
        for p in ps {
            out += (protocols[p]?.funcs ?? []).filter { isNamed($0.name, name) }
        }
        for p in ps {
            out += (protoMembers[p] ?? []).filter { isNamed($0.name, name) } + classTypeMembers(p, name)
        }
        let bounds = writtenBounds(any)
        return bounds.isEmpty ? out : out.map { withBounds($0, bounds) }
    }

    // The property `name` that the protocols of `any` require.
    func requiredProperty(_ any: [String], _ name: String, ofType: Bool = false) -> PropReq? {
        var first: PropReq? = nil
        let bounds = writtenBounds(any)
        for p in protocolClosure(any) {
            for given in protocols[p]?.props ?? [] where given.name == name && given.isStatic == ofType {
                var r = given
                r.type = replacedNames(r.type, bounds)
                if r.settable {
                    return r
                }
                first = first ?? r
            }
        }
        if first == nil && ofType {
            for p in protocolClosure(any) {
                first = first ?? classTypeProperty(p, name)
            }
        }
        return first
    }

    // The error for a member that needs to know what an `any P` holds.
    func unusable(_ any: [String], _ name: String) -> CheckError {
        return CheckError(
            message:
            "member '\(name)' cannot be used on value of type '\(display(.existential(any)))'; consider using a generic constraint instead",
            at: namePlace)
    }

    // `p.name(...)`, `p[...]` (`name` is `subscript`) or `p.name` (`given`
    // is nil) for what has no entry of its own among the requirements: the
    // function to call with `p` and the arguments. Nil if there is no such
    // member.
    mutating func openedMember(
        _ held: [String], _ name: String, _ given: [String]?, _ args: [Arg] = [], _ expected: Ty? = nil
    ) throws -> Sig? {
        let me = Ty.existential(held)
        // The members of the types that an `any P.Type` holds are static.
        let of = anyOfMetatype(held)
        let ofType = of != nil
        let any = of ?? held
        let getter = ofType ? "staticGetter" : "getter"
        let place = access.place
        let errorAt = place.nameAt
        guard let labels = given else {
            var type: TypeRef
            if name == "hashValue" && !ofType && protocolClosure(any).contains("Hashable") {
                type = .name("Int")
            } else if let p = requiredProperty(any, name, ofType: ofType) {
                type = p.type
            } else if let f = protocolMembers(any, name).first(where: { $0.kind == getter }), f.requires.isEmpty {
                type = f.ret!
            } else {
                return nil
            }
            guard let ret = covariant(type, any) else {
                throw unusable(any, name)
            }
            let doing = Doing(params: [me], inouts: [false], ret: ret, body: "__c.__callee", callee: name)
            return try opened("get \(name)", doing, errorAt, place.nameEnd)
        }
        let isSubscript = name == "subscript"
        var kind = isSubscript ? getter : ofType ? "static" : "normal"
        if ofType && name == "init" {
            kind = "init"
        }
        let all = protocolMembers(any, name).filter {
            $0.kind == kind && $0.requires.isEmpty && paramLabels($0) == labels
        }
        if all.isEmpty {
            // `init?`
            return kind == "init" ? try openedMember(held, failableName, given, args, expected) : nil
        }
        let f = all.count == 1 ? all[0] : try meantMember(all, any, args, expected)
        // A generic one is another function for each types it is called with.
        var instance: Sig? = nil
        if !f.generics.isEmpty {
            if f.params.contains(where: { isOfSelf($0.type, any) }) || (f.ret.map { isOfSelf($0, any) } ?? false) {
                throw unusable(any, name)
            }
            instance = try instantiate(standAlone(f), args, expected)
        }
        var doing = Doing(params: [me], inouts: [f.isMutating && !ofType && !holdsObjects(me)], ret: .void, body: "")
        for k in 0..<f.params.count {
            let p = f.params[k]
            if isOfSelf(p.type, any) || p.variadic {
                throw unusable(any, name)
            }
            doing.params.append(try instance?.params[k] ?? resolveValue(p.type))
            doing.inouts.append(p.isInout)
        }
        if kind == "init" {
            doing.ret = classHeld(any) ?? .existential(any)
        } else if let s = instance {
            doing.ret = s.ret
        } else if let r = f.ret {
            guard let t = covariant(r, any) else {
                throw unusable(any, name)
            }
            doing.ret = asResult(t)
        }
        if let t = f.throwsType, !isOfSelf(t, any) {
            doing.throwsType = try resolve(t)
        } else if f.throwing || f.throwsType != nil {
            doing.throwsType = anyError
        }
        doing.isAsync = f.isAsync
        let args = argumentsText(labels, Array(doing.inouts.dropFirst()))
        doing.body = isSubscript ? "__c[\(args)]" : "__c.__callee(\(args))"
        doing.callee = name
        doing.standsFor = "\(name)(\(labelsText(labels)))"
        let types = doing.params.dropFirst().map { display($0) }.joined(separator: ", ")
        let changing = doing.inouts[0] ? " mutating" : ""
        let key = "\(name)(\(labelsText(labels)))\(changing)(\(types)) -> \(display(doing.ret))"
        return try opened(key, doing, errorAt, place.nameEnd)
    }

    // The generic requirement `f` as a function that isn't in a type, to find
    // out what types a call of it is for.
    func standAlone(_ f: FuncDecl) -> FuncDecl {
        var alone = f
        alone.isMutating = false
        alone.kind = "normal"
        alone.body = trapBody(f.at)
        return alone
    }

    // Which of the members `all` of an `any P`, which have the same labels,
    // a call means.
    mutating func meantMember(_ all: [FuncDecl], _ any: [String], _ args: [Arg], _ expected: Ty?) throws -> FuncDecl {
        var sigs: [Sig] = []
        for (i, f) in all.enumerated() where f.generics.isEmpty {
            if f.params.contains(where: { isOfSelf($0.type, any) }) || (f.ret.map { isOfSelf($0, any) } ?? false) {
                continue
            }
            var sig = try signature(f, nil)
            sig.symbol = String(i)
            // (An extension may give what is required.)
            if !sigs.contains(where: { sameTypes($0.params, sig.params) && same($0.ret, sig.ret) }) {
                sigs.append(sig)
            }
        }
        var failed: CheckError? = nil
        if !sigs.isEmpty {
            do {
                let s = sigs.count == 1 ? sigs[0] : try overload(sigs, sigs[0], args, "", expected)
                if try sigs.count > 1 || accepts([s], args) {
                    return all[Int(s.symbol)!]
                }
                try checkArgs(args, s)
            } catch let e as CheckError {
                failed = e
            }
        }
        for f in all where !f.generics.isEmpty {
            do {
                let s = try instantiate(standAlone(f), args, expected)
                if try accepts([s], args) {
                    return f
                }
            } catch is CheckError {
                continue
            }
        }
        if let failed {
            throw failed
        }
        return all[0]
    }

    // Whether an `any P` has a method `name` beyond those in its table.
    func hasOpened(_ any: [String], _ name: String, _ labels: [String]) -> Bool {
        return protocolMembers(any, name).contains {
            $0.kind == "normal" && paramLabels($0) == labels && ($0.isMutating || !$0.generics.isEmpty)
        }
    }

    // The call of `sig`, a function that `opened` made for `p.name`, with `p`
    // and the other arguments.
    mutating func openedCall(_ sig: Sig, _ p: Expr, _ args: [Arg]) throws -> Expr {
        var first = p
        if !sig.inouts.isEmpty && sig.inouts[0] {
            try checkAssignable(p, "use mutating member on immutable")
            first = Expr(kind: .inOut(p)).placed(like: p)
        }
        return Expr.call(.name(sig.name), [unlabeled(first)] + args.map { unlabeled($0.value) })
    }

    // `openedCall` in place of the expression being checked.
    mutating func redirectOpened(_ sig: Sig, _ p: Expr, _ args: [Arg], _ expected: Ty?) throws -> Ty {
        guard case .call(let callee, let all) = try openedCall(sig, p, args).kind else {
            return sig.ret
        }
        return try redirectValue(callee, all, expected)
    }

    // The setter that a protocol of `any` requires for the subscript with
    // these argument labels.
    func requiredSubscriptSetter(_ any: [String], _ labels: [String]) -> FuncDecl? {
        return protocolMembers(any, "subscript").first {
            $0.kind == "setter" && Array(methodLabels($0).dropLast()) == labels
                && !$0.params.contains { isOfSelf($0.type, any) || $0.variadic }
        }
    }

    // The type of the property `name` that a protocol of `any` or an
    // extension of one says can be set, and whether that changes the value.
    func settableProperty(_ any: [String], _ name: String) -> (type: TypeRef, elsewhere: Bool)? {
        if let r = requiredProperty(any, name) {
            return r.settable ? (r.type, r.setsElsewhere) : nil
        }
        let added = protocolMembers(any, name).first { $0.kind == "setter" && $0.requires.isEmpty }
        guard let f = added, let p = f.params.first else {
            return nil
        }
        return (p.type, !f.isMutating)
    }

    // The `any P` of which `e` is a property or subscript that can be set, and
    // whether that changes it.
    mutating func openedPlace(_ e: Expr) throws -> (base: Expr, changes: Bool)? {
        if !erased.hasSetter {
            return nil
        }
        switch e.kind {
        case .member(let base, let name):
            guard typeNamed(base) == nil, let t = try? expr(base, nil), case .existential(let ps) = t,
                let r = settableProperty(ps, name), !isOfSelf(r.type, ps)
            else {
                return nil
            }
            return (base, !r.elsewhere && !holdsObjects(t))
        case .subscriptExpr(let base, let index):
            guard let t = try? expr(base, nil), case .existential(let ps) = t,
                let f = requiredSubscriptSetter(ps, subscriptArgs(index).map { $0.label })
            else {
                return nil
            }
            return (base, f.isMutating && !holdsObjects(t))
        default:
            return nil
        }
    }

    // `p[i] = value` where a requirement says that the subscript can be set.
    mutating func setOpenedSubscript(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        guard case .subscriptExpr(let base, let index) = target.kind, let t = try? expr(base, nil),
            case .existential(let ps) = t
        else {
            return nil
        }
        let args = subscriptArgs(index)
        let labels = args.map { $0.label }
        guard let f = requiredSubscriptSetter(ps, labels) else {
            return nil
        }
        let ret = asValue(try expr(target, nil))
        var types = [t]
        var places = ""
        for k in 0..<labels.count {
            types.append(try resolveValue(f.params[k].type))
            places += (k == 0 ? "" : ", ") + (labels[k].isEmpty ? "" : labels[k] + ": ") + "__a\(k + 1)"
        }
        types.append(ret)
        var inouts = [Bool](repeating: false, count: types.count)
        inouts[0] = f.isMutating && !holdsObjects(t)
        let doing = Doing(params: types, inouts: inouts, ret: .void, body: "__c[\(places)] = __a\(labels.count + 1)")
        let key = "set [\(places)] " + types.map { display($0) }.joined(separator: " ")
        let sig = try opened(key, doing, target.at, target.end)
        if !sig.inouts.isEmpty && sig.inouts[0] {
            try checkAssignable(base, "assign to", whole: false)
        }
        var new = value
        if op != "=" {
            new = Expr.binary(String(op.dropLast()), target, value).placed(target.at, target.at, end: value.end)
        }
        return try openedCall(sig, base, args + [unlabeled(new)]).placed(target.at, target.at, end: value.end)
    }

    // `p.name = value` where a requirement says that `name` can be set.
    mutating func setOpened(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        if let call = try setOpenedSubscript(target, op, value) {
            return call
        }
        guard case .member(let base, let name) = target.kind, typeNamed(base) == nil, let t = try? expr(base, nil),
            case .existential(let ps) = t, let r = settableProperty(ps, name), !isOfSelf(r.type, ps)
        else {
            return nil
        }
        let ret = try resolveValue(r.type)
        let doing = Doing(params: [t, ret], inouts: [!r.elsewhere && !holdsObjects(t), false], ret: .void, body: "__c.__callee = __a1", callee: name)
        let sig = try opened("set \(name)", doing, target.nameAt, target.end)
        if !sig.inouts.isEmpty && sig.inouts[0] {
            try checkAssignable(base, "assign to", whole: false)
        }
        var new = value
        if op != "=" {
            new = Expr.binary(String(op.dropLast()), target, value).placed(target.at, target.at, end: value.end)
        }
        return try openedCall(sig, base, [unlabeled(new)]).placed(target.at, target.nameAt, end: value.end)
    }

    // The instance of the generic function `g` that takes, as its type
    // parameter `open`, what the `any P` holds to which `bound` binds that: a
    // function that takes the `any P`. Nil if Swift would not open it either,
    // or this can't yet.
    mutating func openedGeneric(_ g: FuncDecl, _ bound: [String: Ty], _ owner: String?, _ open: String, _ place: Int)
    throws -> Sig?
    {
        guard case .existential(let any) = bound[open] ?? .void else {
            return nil
        }
        func isOpen(_ t: TypeRef) -> Bool {
            if case .name(let n) = t.kind {
                return n == open
            }
            return false
        }
        let ofType = g.params.contains { metatypeParam($0.type) == open }
        var at = -1
        for k in 0..<g.params.count where mentionsName(g.params[k].type, open) {
            if at >= 0 || !(ofType ? metatypeParam(g.params[k].type) == open : isOpen(g.params[k].type)) {
                return nil
            }
            at = k
        }
        if at < 0 || g.params.contains(where: { $0.variadic || $0.autoclosure }) || (g.kind != "normal" && g.kind != "static" && !(g.kind == "init" && opensInit)) {
            return nil
        }
        let saved = (typeParams, genericsOK, resolveSelf)
        typeParams = bound
        genericsOK = true
        resolveSelf = owner ?? resolveSelf
        defer { (typeParams, genericsOK, resolveSelf) = saved }
        var ret = Ty.void
        // (`[S.Element]` of an `any Collection<Int>` is an `[Int]`.)
        let known = writtenBounds(any).map { (open + "." + $0.0, $0.1) }
        if g.kind == "init" {
            ret = selfTypeOf(owner!)
        } else if let r = g.ret.map({ replacedNames($0, known) }) {
            var found = false
            switch r.kind {
            case .name(let n):
                if n == open {
                    ret = .existential(any)
                    found = true
                } else if n.hasPrefix(open + ".") {
                    guard let t = assocBound(String(n.dropFirst(open.count + 1)), any) else {
                        return nil
                    }
                    ret = t
                    found = true
                }
            case .optional(let t):
                if isOpen(t) {
                    ret = .optional(.existential(any))
                    found = true
                }
            case .member(let t, let m):
                if isOpen(t) {
                    guard let q = assocBound(m, any) else {
                        return nil
                    }
                    ret = q
                    found = true
                }
            default:
                break
            }
            if !found {
                if mentionsName(r, open) {
                    return nil
                }
                ret = asResult(try resolve(r))
            }
        }
        var doing = Doing(params: [], inouts: [], ret: ret, body: "")
        if let t = g.throwsType {
            doing.throwsType = try resolve(t)
        } else if g.throwing {
            doing.throwsType = anyError
        }
        doing.isAsync = g.isAsync
        doing.owner = owner
        doing.isMethod = owner != nil && g.kind == "normal"
        if let o = owner, doing.isMethod {
            doing.params.append(selfTypeOf(o))
            doing.inouts.append(g.isMutating && !structs[o]!.isClass)
        }
        let first = doing.params.count
        doing.me = first + at
        var args: [String] = []
        for k in 0..<g.params.count {
            let p = g.params[k]
            doing.params.append(try ofType && k == at ? anyMetatype(.existential(any)) : resolveValue(p.type))
            doing.inouts.append(p.isInout)
            let label = p.label.map { $0.isEmpty ? "" : $0 + ": " } ?? ""
            args.append("\(label)\(p.isInout ? "&" : "")\(k == at ? "__c" : "__a\(first + k)")")
        }
        let on = g.kind == "init" ? "__S" : owner == nil ? "__callee" : doing.isMethod ? "__a0.__callee" : "__S.__callee"
        doing.callee = g.name
        doing.body = "\(on)(\(args.joined(separator: ", ")))"
        var types: [String] = []
        for (k, t) in bound {
            types.append("\(k): \(display(t))")
        }
        let labels = paramLabels(g)
        let key = "\(owner ?? "") \(g.kind) \(g.name)(\(labelsText(labels))) \(types.sorted().joined(separator: ", "))"
        typeParams = saved.0
        let made = try opened(key, doing, place, noPlace)
        var sig = Sig(name: g.name, labels: labels, params: made.params, ret: made.ret)
        sig.isMutating = made.isMutating
        sig.isAsync = made.isAsync
        sig.kind = made.kind
        sig.inouts = made.inouts
        sig.escaping = made.escaping
        sig.throwsType = made.throwsType
        sig.owned = made.owned
        sig.symbol = made.symbol
        sig.isInstance = made.isInstance
        sig.owner = made.owner
        return sig
    }

    // `p as? any Q` (or `is`, `as!`), of which the value is a `from`; also
    // of an `Any` that may hold an optional.
    mutating func castBetween(_ e: Expr, _ value: Expr, _ kind: String, _ from: Ty, _ to: Ty) throws -> Ty {
        var doing = Doing(params: [from], inouts: [false], ret: .optional(to), body: "")
        doing.body = "\(asAnyName)(__c, \(erased.opened.count))"
        let sig = try opened("as \(display(to))", doing, e.at, e.end)
        let found = try openedCall(sig, value, []).placed(like: e)
        var new = found
        if kind == "is" {
            new = Expr(kind: .binary("!=", found, Expr(kind: .null).placed(like: e))).placed(like: e)
        } else if kind == "as!" {
            new = Expr.force(found).placed(like: e)
        }
        return try replaced(new, nil)
    }

    // Checks `new`, which the lowering uses for the expression being checked.
    mutating func replaced(_ new: Expr, _ expected: Ty?) throws -> Ty {
        let t = try expr(new, expected)
        rewrite = Rewrite(depth: exprDepth, expr: new, expected: expected)
        return t
    }

    // `__asAny(c, n)` in what `castBetween` makes: the value `c`, whose type
    // is known, as the `any Q` or `nil` that is the result of the `__cn`.
    mutating func asAny(_ value: Expr, _ n: Int) throws -> Ty {
        let some = typeParams["__R"]!
        let any = optionalInner(some)!
        let t = try expr(value, nil)
        if case .named("__JSONNumber") = t, isNumeric(any) {
            // A number that `JSONSerialization` has read: every cast to a
            // number gives it.
            let meta = Expr(kind: .member(Expr(kind: .name(display(any))), "self"))
            return try replaced(.call(.name("__tsJSONNumber"), [unlabeled(value), unlabeled(meta)]), some)
        }
        if same(t, any) || upcastable(t, any) || erasable(t, any) {
            return try replaced(Expr(kind: .cast(value, "as", .name("__R"))), some)
        }
        if case .named(let have) = t, structs[have]!.isClass {
            if case .named(let want) = any {
                if structs[want]!.isClass && isSubclass(want, have) {
                    return try replaced(Expr(kind: .cast(value, "as?", .name("__T"))), some)
                }
            } else {
                // The subclasses that conform, but for those of another one.
                let all = (structOrder + typeInstances).filter { isSubclass($0, have) && erasable(.named($0), any) }
                let firsts = all.filter { s in !all.contains { $0 != s && isSubclass(s, $0) } }
                if !firsts.isEmpty {
                    var made = Expr(kind: .cast(Expr(kind: .null), "as", .name("__R")))
                    for s in firsts {
                        let isOne = Expr(kind: .cast(value, "is", written(.named(s))))
                        let held = Expr(kind: .cast(value, "as!", written(.named(s))))
                        made = Expr(kind: .ternary(isOne, Expr(kind: .cast(.paren(held), "as", .name("__R"))), made))
                    }
                    return try replaced(made, some)
                }
            }
        }
        // What an optional holds.
        if optionalInner(t) != nil {
            let held = unlabeled(Expr(kind: .bind(value)))
            let call = Expr.call(.name(asAnyName), [held, unlabeled(.int(n))])
            return try replaced(Expr(kind: .optional(call)), some)
        }
        // (Which is itself an `Any` in an `Any?`.)
        if case .existential = t {
            let cast = Expr(kind: .cast(.paren(value), "as?", written(any))).placed(like: value)
            return try replaced(cast, some)
        }
        if sameShape(t, any) {
            // Another tuple with these elements, or a function that may throw.
            var other = value
            if case .tuple(_, let haves) = t, case .tuple(let labels, let wants) = any, sameTypes(haves, wants) {
                var parts: [Expr] = []
                for k in 0..<haves.count {
                    parts.append(Expr(kind: .field(value, k)).placed(like: value))
                }
                other = Expr(kind: .tuple(labels, parts)).placed(like: value)
            }
            let have = try expr(other, any)
            if same(have, any) || convertible(have, any) {
                return try replaced(other, some)
            }
        }
        if let all = castElements(value, t, any) {
            return try replaced(Expr(kind: .cast(all, "as", .name("__R"))), some)
        }
        if (isCollection(t) && isCollection(any) && isArray(t) == isArray(any)) || sameShape(t, any) {
            throw CheckError(
                message:
                "casting to '\(display(any))' is not supported yet when the value may be of type '\(display(t))'",
                at: erased.opened[n].at, end: erased.opened[n].end)
        }
        return try replaced(Expr(kind: .cast(Expr(kind: .null), "as", .name("__R"))), some)
    }

    // The elements of the array or dictionary `value`, a `t`, as those of a
    // `want`; `nil` if one of them isn't.
    func castElements(_ value: Expr, _ t: Ty, _ want: Ty) -> Expr? {
        var name = "__tsCastAll"
        var parts: [(Ty, Ty)] = []
        switch (t, want) {
        case (.array(let x), .array(let y)):
            parts = [(x, y)]
        case (.dict(let k, let v), .dict(let l, let w)):
            name = "__tsCastEntries"
            parts = [(k, l), (v, w)]
        default:
            return nil
        }
        var args = [unlabeled(value)]
        for (x, y) in parts {
            let one = Expr.name("$0").placed(like: value)
            var cast = Expr(kind: .cast(one, "as", written(y))).placed(like: value)
            if !same(x, y) && !upcastable(x, y) && !erasable(x, y) {
                let any = Expr(kind: .cast(one, "as", written(.existential([])))).placed(like: value)
                cast = Expr(kind: .cast(.paren(any), "as?", written(y))).placed(like: value)
            }
            var c = Closure(params: [], implicitParams: true, ret: nil, body: [Stmt(kind: .expr(cast), at: value.at, end: value.end)])
            c.usedParams = 1
            args.append(unlabeled(Expr.closure(c).placed(like: value)))
        }
        return Expr.call(.name(name), args).placed(like: value)
    }
}

func isParen(_ e: Expr) -> Bool {
    if case .paren = e.kind {
        return true
    }
    return false
}
