// `-> some P`: the type behind it comes from what the function returns. For a
// generic function or a member of a generic type that is another one for
// each instance.

// A function or method with an opaque result type (`-> some P`) whose
// underlying type is still to infer from its body.
struct OpaqueWork {
    let f: FuncDecl
    let owner: String?
    // What the type parameters around it stand for.
    var params: [String: Ty] = [:]
    // Its body, once those of its type are checked.
    var waiting: PendingBody? = nil
}

// The result type of a `some P` function before its body is inferred. (For
// a member of an instance, its key in `Checker.opaqueMembers` comes second.)
let opaqueUnknown = Ty.existential(["$opaque"])

func isOpaqueRef(_ t: TypeRef) -> Bool {
    if case .opaque = t.kind {
        return true
    }
    return false
}

// The types that `t` has in it, if results may have `some P` there.
func resultParts(_ t: TypeRef) -> [TypeRef] {
    switch t.kind {
    case .optional(let x), .array(let x):
        return [x]
    case .dict(let k, let v):
        return [k, v]
    case .tuple(_, let ts):
        return ts
    default:
        return []
    }
}

// The first `some P` in `t`.
func firstOpaque(_ t: TypeRef) -> TypeRef? {
    if isOpaqueRef(t) {
        return t
    }
    for x in resultParts(t) {
        if let found = firstOpaque(x) {
            return found
        }
    }
    return nil
}

// Whether `f` returns `some P`, or a tuple, array or the like of them.
func isOpaque(_ f: FuncDecl) -> Bool {
    guard let r = f.ret else {
        return false
    }
    return firstOpaque(r) != nil
}

// The type of a result that is written `r` if a value of type `t` is
// returned: for `(some P)?` an optional one.
func shaped(_ r: TypeRef, _ t: Ty) -> Ty {
    switch (r.kind, t) {
    case (.optional, .null):
        return t
    case (.optional(let x), .optional(let inner)):
        return .optional(shaped(x, inner))
    case (.optional(let x), _):
        return .optional(shaped(x, t))
    case (.tuple(let names, let rs), .tuple(let labels, let ts)) where rs.count == ts.count:
        var made: [Ty] = []
        var all: [String] = []
        for k in 0..<rs.count {
            made.append(shaped(rs[k], ts[k]))
            all.append(names[k].isEmpty ? labels[k] : names[k])
        }
        return .tuple(all, made)
    default:
        return t
    }
}

func isOpaqueUnknown(_ t: Ty) -> Bool {
    if case .existential(let ps) = t, ps.first == "$opaque" {
        return true
    }
    return false
}

// The member of an instance whose result type is `t`, if that is not known.
func opaqueMember(_ t: Ty) -> String? {
    if case .existential(let ps) = t, ps.count == 2, ps[0] == "$opaque" {
        return ps[1]
    }
    return nil
}

// `t` with `new` for each `old` in it.
func replacing(_ old: Ty, _ new: Ty, in t: Ty) -> Ty {
    if same(t, old) {
        return new
    }
    switch t {
    case .optional(let x):
        return .optional(replacing(old, new, in: x))
    case .array(let x):
        return .array(replacing(old, new, in: x))
    case .inoutOf(let x):
        return .inoutOf(replacing(old, new, in: x))
    case .pointer(let x, let mutable):
        return .pointer(replacing(old, new, in: x), mutable)
    case .dict(let k, let v):
        return .dict(replacing(old, new, in: k), replacing(old, new, in: v))
    case .tuple(let labels, let ts):
        return .tuple(labels, ts.map { replacing(old, new, in: $0) })
    case .function(let ps, let r, let effects):
        return .function(ps.map { replacing(old, new, in: $0) }, replacing(old, new, in: r), effects)
    default:
        return t
    }
}

// The key of `f` in `Checker.opaque`, for what the type parameters around it
// stand for.
func opaqueKey(_ f: FuncDecl, _ owner: String?, _ params: [String: Ty]) -> String {
    let bound = params.map { "|\($0.key)=\(display($0.value))" }.sorted().joined()
    return bound + (owner ?? "") + "." + f.kind + "." + f.name + "(" + paramLabels(f).joined(separator: ":") + ")"
}

extension Checker {
    // The type behind the opaque result of `f`, `opaqueUnknown` before the
    // body's return statements are known.
    mutating func opaqueResult(_ f: FuncDecl, _ owner: String?) throws -> Ty {
        let key = opaqueKey(f, owner, typeParams)
        if let t = opaque[key] {
            return t
        }
        // (With placeholders only the shape of the signature matters.)
        if typeParams.isEmpty || !placeholders.isEmpty || opaqueOpen.contains(key) {
            return opaqueUnknown
        }
        let work = OpaqueWork(f: f, owner: owner, params: memberParams(f, typeParams))
        if filling > 0 || !opaqueReady {
            opaqueMembers[key] = work
            return .existential(["$opaque", key])
        }
        let (found, failure) = try inferResult(work)
        guard let t = found else {
            throw failure!
        }
        return t
    }

    // `t`, the type of an expression, which is not known if it is the first
    // use of a member of an instance with an opaque result.
    mutating func settled(_ t: Ty) throws -> Ty {
        guard let key = opaqueMember(t), let work = opaqueMembers[key] else {
            return t
        }
        if opaqueOpen.contains(key) {
            // Its own body calls it.
            return opaqueUnknown
        }
        opaqueOpen.append(key)
        defer { opaqueOpen.removeLast() }
        let (found, failure) = try inferResult(work)
        guard let known = found else {
            throw failure!
        }
        opaque[key] = known
        setOpaqueResult(work, known)
        if var body = opaqueMembers.removeValue(forKey: key)?.waiting {
            body.sig.ret = known
            pending.append(body)
        }
        return known
    }

    // The type behind the opaque result of the member `m` of `name`, for an
    // associated type; not known yet before all types are.
    mutating func memberResult(_ m: FuncDecl, _ name: String) throws -> Ty {
        let t = try opaqueResult(m, name)
        if !isOpaqueUnknown(t) || !opaqueReady || filling > 0 || opaqueOpen.contains(opaqueKey(m, name, typeParams)) {
            return t
        }
        let work = OpaqueWork(f: m, owner: name, params: memberParams(m, typeParams))
        guard let found = try inferResult(work).0 else {
            return t
        }
        setOpaqueResult(work, found)
        return found
    }

    // Whether an associated type of `name` is the opaque result of a member
    // whose type is not known yet.
    mutating func awaitsOpaque(_ name: String) throws -> Bool {
        if (conformances[name] ?? []).contains("Sequence"), let t = try assocBinding(name, "Iterator"), isOpaqueUnknown(t) {
            return true
        }
        for p in conformances[name] ?? [] {
            for a in protocols[p]?.assoc ?? [] {
                if let t = try assocBinding(name, a.name), isOpaqueUnknown(t) {
                    return true
                }
            }
        }
        return false
    }

    // Finds the types behind the opaque results that are associated types of
    // the new instance `name`, and what its members' types say with them.
    mutating func settleMembers(_ name: String, _ types: [String: Ty]) throws {
        let mine = opaqueMembers.filter { $0.value.owner == name }
        if mine.isEmpty {
            return
        }
        let saved = typeParams
        typeParams = types
        defer { typeParams = saved }
        if try awaitsOpaque(name) {
            return
        }
        for (key, work) in mine {
            guard let known = opaque[key] else {
                continue
            }
            setOpaqueResult(work, known)
            opaqueMembers[key] = nil
            let vague = Ty.existential(["$opaque", key])
            func complete(_ sigs: inout [Sig]) {
                for k in 0..<sigs.count {
                    sigs[k].ret = replacing(vague, known, in: sigs[k].ret)
                    for n in 0..<sigs[k].params.count {
                        sigs[k].params[n] = replacing(vague, known, in: sigs[k].params[n])
                    }
                }
            }
            var info = structs[name]!
            complete(&info.methods)
            complete(&info.getters)
            complete(&info.staticMethods)
            complete(&info.staticGetters)
            complete(&info.inits)
            structs[name] = info
        }
    }

    // What the type parameters around the member `m` stand for: `params`,
    // without the names that only its type's own members know.
    func memberParams(_ m: FuncDecl, _ params: [String: Ty]) -> [String: Ty] {
        if m.given.isEmpty {
            return params
        }
        // `Pair(self, self)` in a protocol's extension makes another.
        return params.filter { n, t in
            guard case .named(let made) = t else {
                return true
            }
            let base = genericBase(made)
            return base == made || base != n && splitLastDot(base)?[1] != n
        }
    }

    // Infers the underlying types of pending `some P` results by checking
    // their bodies, repeating while that makes progress (one opaque
    // function may return another's result). With `last`, a body that
    // still fails reports its error.
    mutating func inferOpaque(_ last: Bool) throws {
        while true {
            var progress = false
            var firstErr: Error? = nil
            let work = opaquePending
            opaquePending = []
            for w in work {
                let (found, failure) = try inferResult(w)
                if let t = found {
                    setOpaqueResult(w, t)
                    progress = true
                } else {
                    firstErr = firstErr ?? failure
                    opaquePending.append(w)
                }
            }
            if !progress || opaquePending.isEmpty {
                if last, let e = firstErr {
                    throw e
                }
                return
            }
        }
    }

    // The type that the body of `w` returns, noted in `opaque`, or why it is
    // not known; that may go away once more is.
    mutating func inferResult(_ w: OpaqueWork) throws -> (Ty?, Error?) {
        let savedScopes = scopes
        let savedCtx = (throwCtx, tryDepth, asyncCtx, awaitDepth)
        let saved = (selfType, staticCtx, inInit, ret, optDepth)
        let savedPlaces = (typeAt, typeEnd, nonescapingArg, exprDepth)
        let savedParams = (typeParams, genericsOK, filling)
        let savedInferred = (inferring, inferred, inferredAt, inferredEnd)
        let (savedMutating, savedStarting, savedBases) = (selfMutating, starting, closureBases)
        scopes = [scopes[0]]
        (typeParams, filling, nonescapingArg, exprDepth) = (w.params, 0, false, 0)
        inferring = true
        inferred = nil
        let savedShape = inferredShape
        inferredShape = w.f.ret
        defer { inferredShape = savedShape }
        opaqueOpen.append(opaqueKey(w.f, w.owner, w.params))
        var failure: Error? = nil
        do {
            genericsOK = true
            let sig = try signature(w.f, w.owner)
            genericsOK = savedParams.1
            try funcBody(w.f, sig, w.owner)
        } catch let error as CheckError {
            var e = error
            if e.message == mismatchedResults {
                (e.at, e.end) = (w.f.nameAt, noPlace)
            }
            failure = e
        } catch {
            failure = error
        }
        opaqueOpen.removeLast()
        let found = inferred
        let (at, end) = (inferredAt, inferredEnd)
        scopes = savedScopes
        (throwCtx, tryDepth, asyncCtx, awaitDepth) = savedCtx
        (selfType, staticCtx, inInit, ret, optDepth) = saved
        (typeAt, typeEnd, nonescapingArg, exprDepth) = savedPlaces
        (inferring, inferred, inferredAt, inferredEnd) = savedInferred
        (selfMutating, starting, closureBases) = (savedMutating, savedStarting, savedBases)
        defer { (typeParams, genericsOK, filling) = savedParams }
        let (from, to) = (w.f.ret?.at ?? w.f.nameAt, w.f.ret?.end ?? noPlace)
        if failure == nil, found == nil {
            throw CheckError(
                message:
                "function declares an opaque return type, but has no return statements in its body from which to infer an underlying type",
                at: from, end: to)
        }
        guard failure == nil, let t = found, !isOpaqueUnknown(t), !same(t, .null) else {
            return (
                nil,
                failure ?? CheckError(message: "cannot infer the underlying type of this opaque result", at: from, end: to)
            )
        }
        // (`some P<Output>` names the associated types of the owner.)
        let around = resolveSelf
        resolveSelf = w.owner ?? around
        defer { resolveSelf = around }
        try checkOpaque(w.f.name, w.f.ret, t, at, end)
        opaque[opaqueKey(w.f, w.owner, w.params)] = t
        return (t, nil)
    }

    // Checks that each `some P` in `r` names protocols.
    func checkOpaqueNames(_ r: TypeRef) throws {
        guard case .opaque(let protos) = r.kind else {
            for x in resultParts(r) {
                try checkOpaqueNames(x)
            }
            return
        }
        for k in 0..<protos.count where !isProtocolName(protos[k]) {
            let p = protos[k]
            let place = k < r.namesAt.count ? r.namesAt[k] : r.at
            if structs[p] != nil || isBuiltinTypeName(p) {
                throw CheckError(message: "an 'opaque' type must specify only protocols", at: place)
            }
            throw CheckError(
                message: "cannot find type '\(p)' in scope", at: place, end: p.contains(".") ? place + p.count : noPlace)
        }
    }

    // Checks that `t`, what `name` returns or is, is what its `some P`,
    // `type`, says.
    mutating func checkOpaque(_ name: String, _ type: TypeRef?, _ t: Ty, _ from: Int, _ to: Int) throws {
        guard let r = type, firstOpaque(r) != nil else {
            return
        }
        guard case .opaque(let protos) = r.kind else {
            var inner: [Ty] = []
            switch t {
            case .optional(let x), .array(let x):
                inner = [x]
            case .dict(let k, let v):
                inner = [k, v]
            case .tuple(_, let ts):
                inner = ts
            default:
                break
            }
            let parts = resultParts(r)
            if parts.count != inner.count {
                throw CheckError(
                    message: "cannot convert return expression of type '\(display(t))' to the result type of '\(name)'", at: from,
                    end: to)
            }
            for k in 0..<parts.count {
                try checkOpaque(name, parts[k], inner[k], from, to)
            }
            return
        }
        for k in 0..<protos.count where !conforms(t, protos[k]) {
            let p = protos[k]
            throw CheckError(
                message: "return type '\(display(t))' does not conform to protocol '\(p)'", at: from, end: to)
                .noted("the function's result type is opaque ('some')")
        }
        for q in r.primary {
            if case .inherits(_, let at, let parent) = q {
                let want = try superclassConstraint("some", parent)
                if !ancestors(t).contains(want) {
                    throw CheckError(
                        message:
                        "return type of '\(name)' requires that '\(display(t))' inherit from '\(display(.named(want)))'",
                        at: at)
                }
            }
            guard case .same(let m, let at, let tr) = q else {
                continue
            }
            let have = try memberType(t, m, at)
            let want = try resolve(tr)
            if !same(have, want) {
                throw CheckError(
                    message:
                    "return type of '\(name)' requires the types '\(display(have))' and '\(display(want))' be equivalent",
                    at: at)
            }
        }
    }

    // Gives the registered signature of `w` its inferred result type.
    mutating func setOpaqueResult(_ w: OpaqueWork, _ t: Ty) {
        let labels = paramLabels(w.f)
        guard let o = w.owner else {
            for k in 0..<funcs.count where funcs[k].name == w.f.name && funcs[k].labels == labels {
                if isOpaqueUnknown(funcs[k].ret) {
                    funcs[k].ret = t
                }
            }
            return
        }
        var info = structs[o]!
        for k in 0..<info.methods.count where info.methods[k].name == w.f.name && info.methods[k].labels == labels {
            if isOpaqueUnknown(info.methods[k].ret) {
                info.methods[k].ret = t
            }
        }
        for k in 0..<info.getters.count where info.getters[k].name == w.f.name {
            if isOpaqueUnknown(info.getters[k].ret) {
                info.getters[k].ret = t
            }
        }
        for k in 0..<info.staticMethods.count
        where info.staticMethods[k].name == w.f.name && info.staticMethods[k].labels == labels {
            if isOpaqueUnknown(info.staticMethods[k].ret) {
                info.staticMethods[k].ret = t
            }
        }
        for k in 0..<info.staticGetters.count where info.staticGetters[k].name == w.f.name {
            if isOpaqueUnknown(info.staticGetters[k].ret) {
                info.staticGetters[k].ret = t
            }
        }
        structs[o] = info
    }
}
