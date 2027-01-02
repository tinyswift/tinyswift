// Lowers expressions to tinyIR (see lower.swift).

let comparisons = ["==": "eq", "!=": "ne", "<": "lt", "<=": "le", ">": "gt", ">=": "ge"]
let arithmetic = [
    "+": "add", "-": "sub", "*": "mul", "/": "div", "%": "rem", "&+": "wadd", "&-": "wsub", "&*": "wmul", "&": "bitand",
    "|": "bitor", "^": "bitxor", "<<": "shl", ">>": "shr", "&<<": "mshl", "&>>": "mshr",
]

// The bits of `_tsCharProps`.
let characterBits = [
    "isLetter": 1, "isNumber": 2, "isUppercase": 4, "isLowercase": 8, "isPunctuation": 16, "isWhitespace": 32,
    "isNewline": 64,
]

// Whether evaluating `e` runs no code that could change a variable.
func isSimple(_ e: Expr) -> Bool {
    switch e.kind {
    case .int, .bigInt, .float, .bool, .null, .name, .selfRef, .implicitMember, .checked, .closure:
        return true
    case .paren(let x), .member(let x, _), .field(let x, _), .force(let x), .unary(_, let x):
        return isSimple(x)
    case .binary(_, let a, let b), .subscriptExpr(let a, let b):
        return isSimple(a) && isSimple(b)
    case .str(let pieces):
        for p in pieces {
            if case .interp(let x) = p, !isSimple(x) {
                return false
            }
        }
        return true
    default:
        return false
    }
}

extension Lower {
    // The value of `e` as a `want`.
    func value(_ e: Expr, _ want: Ty) throws -> Val {
        let v = try lower(e, want)
        return try coerce(v, want)
    }

    // The value of `e`, also if it has none: that is `()`, or for a chain
    // such as `x?.f()` a `()?`.
    func valued(_ e: Expr, _ expected: Ty?) throws -> Val {
        if isChain(e), case .void = try typeOf(e, expected) {
            return try lower(e, .optional(unitType))
        }
        return asValue(try lower(e, expected))
    }

    // The same (of its own type without `want`), while `holds` wait: they
    // are released if it throws.
    func value(_ e: Expr, _ want: Ty?, after holds: [Val]) throws -> Val {
        let mark = f.pending.count
        f.pending += holds
        var v = try lower(e, want)
        if let t = want {
            v = try coerce(v, t)
        }
        forget(mark)
        return v
    }

    // An expression that stands for `v`, to be used once.
    func held(_ v: Val) -> Expr {
        c.checkedTypes.append(v.ty)
        c.checkedSources.append(.null)
        heldValues[c.checkedTypes.count - 1] = v
        return .checked(c.checkedTypes.count - 1)
    }

    // The type of `e`, which has been checked in its place.
    func typeOf(_ e: Expr, _ expected: Ty?) throws -> Ty {
        return try c.expr(e, expected)
    }

    // The type that `e` names, if it does.
    func typeNamed(_ e: Expr) -> String? {
        if case .typeExpr(let r) = e.kind {
            if let t = try? c.resolveValue(r) {
                return c.memberOwner(t)
            }
            return nil
        }
        return c.typeNamed(e)
    }

    // Calls the library's function `name`.
    func library(_ name: String, _ vals: [Val], _ expected: Ty? = nil) throws -> Val {
        var args: [Arg] = []
        for v in vals {
            args.append(unlabeled(held(v)))
        }
        return try lower(.call(.name(name), args), expected)
    }

    // The library's function `name`, for `types` if it is generic.
    func libraryFunc(_ name: String, _ types: [Ty]) throws -> Sig {
        try c.useLibrary(name)
        for g in c.genericFuncs where g.name == name {
            let saved = (c.typeParams, c.genericsOK, c.resolveSelf, c.selfType, c.staticCtx)
            c.typeParams = [:]
            for k in 0..<types.count {
                c.typeParams[g.generics[k].name] = types[k]
            }
            c.genericsOK = true
            c.resolveSelf = nil
            c.selfType = nil
            c.staticCtx = nil
            let plain = try c.signature(g, nil)
            let sig = c.keep(g, plain, nil)
            (c.typeParams, c.genericsOK, c.resolveSelf, c.selfType, c.staticCtx) = saved
            return sig
        }
        for s in c.funcs where s.name == name {
            return s
        }
        throw missing("the library's \(name)")
    }

    // Calls it with raw values: its results are the function's, then the
    // `inout` arguments.
    func libraryRaw(_ name: String, _ types: [Ty], _ args: [Int]) throws -> [Int] {
        let sig = try libraryFunc(name, types)
        var finals: [Ty] = []
        var ids = args
        for k in 0..<sig.inouts.count where sig.inouts[k] {
            finals.append(sig.params[k])
            ids[k] = handOver(ids[k], sig.params[k])
        }
        return callRaw(need(sig.symbol), ids, resultTypes(sig.ret, finals))
    }

    // `e0` with what it stands for, as the checker sees it.
    func prepared(_ e0: Expr) throws -> Expr {
        var e = try c.withTypes(c.withKeyPaths(c.magic(c.hasNested ? c.qualifyNested(e0) : e0)))
        e = c.withOwnMember(c.withMatchMember(c.withDynamicMember(e)))
        if c.functionSubscripts, let call = c.staticSubscript(e) {
            e = call
        }
        if c.getterMethods {
            e = c.calledGetter(e)
        }
        if c.callableTypes {
            e = try c.calledValue(e)
        }
        e = c.intended(e)
        if !c.implicitNames.isEmpty {
            e = c.withForced(e)
        }
        return e
    }

    func lower(_ e0: Expr, _ expected: Ty?) throws -> Val {
        let around = c.enter(e0)
        defer { c.access.place = around }
        var e = try prepared(e0)
        if let t = withoutOptionals(expected), let chain = c.conformingStatic(e, t) ?? c.implicitChain(e, t) {
            e = chain
        }
        switch e.kind {
        case .paren(let x), .awaitExpr(let x), .tryExpr("plain", let x):
            return try lower(x, expected)
        case .consume(let x):
            let v = try lower(x, expected)
            return v.origin == nil ? v : own(v)
        case .checked(let i):
            if let v = heldValues[i] {
                return v
            }
            if case .member(_, "self") = c.checkedSources[i].kind {
                // `T.self` only gives the type.
                let t = c.checkedTypes[i]
                if let inner = optionalInner(t) {
                    return nilValue(inner)
                }
                return Val(id: zero(t), ty: t, owned: true)
            }
            return try lower(c.checkedSources[i], c.checkedTypes[i])
        case .tryExpr(let kind, let x):
            return try tryValue(kind, x, expected)
        case .optional(let x):
            return try chain(x, expected)
        case .bind(let x):
            let v = borrowed(try lower(x, nil))
            let none = branch(isSome(v))
            f.chains[f.chains.count - 1].append(none)
            return payload(v)
        case .asyncLet:
            throw missing("async let")
        case .closure:
            c.nonescapingArg = true
        case .name(let n):
            if c.isLocalFunction(n) || localNamed(n) == nil && !c.localFuncs(n).isEmpty {
                c.nonescapingArg = true
            }
        default:
            break
        }
        c.rewrite = nil
        c.lastSubscript = nil
        let t = try typeOf(e, expected)
        c.nonescapingArg = false
        if let r = c.rewrite, r.depth == c.exprDepth + 1 {
            c.rewrite = nil
            let v = try lower(r.expr, r.expected)
            if same(t, .string), case .array = v.ty {
                return try library("__strFromCharacters", [v])
            }
            return try coerce(v, t)
        }
        switch e.kind {
        case .int(let n):
            return Val(id: op(irType(t), "const \(n)"), ty: t)
        case .bigInt(let n):
            return Val(id: op(irType(t), "const \(n)"), ty: t)
        case .float(let text):
            let digits = String(text.filter { $0 != "_" })
            return Val(id: op(irType(t), "const " + (text.contains("x") ? hexFloat(digits) : digits)), ty: t)
        case .bool(let b):
            return Val(id: op("Bool", "const \(b)"), ty: .bool)
        case .null:
            if let inner = optionalInner(t) {
                return nilValue(inner)
            }
            return Val(id: int(0), ty: .null)
        case .str(let pieces):
            return try string(pieces, t)
        case .selfRef:
            return read(localNamed("self")!)
        case .name(let n):
            return n == nothingName ? Val(id: int(0), ty: t) : try name(n, t)
        case .unary(let o, let x):
            let v = try value(x, t)
            return Val(id: op(irType(t), "\(o == "-" ? "neg" : o == "!" ? "not" : "bitnot") %\(v.id)"), ty: t)
        case .binary(let o, let l, let r):
            return try binaryValue(o, l, r, t)
        case .ternary(let cond, let a, let b):
            let depth = f.env.count
            let no = try test(cond)
            if case .void = t {
                drop(try lower(a, nil))
                let end = edge()
                _ = join(no, depth)
                drop(try lower(b, nil))
                _ = join([end, edge()], depth)
                return voidVal
            }
            let first = own(try value(a, t))
            let end = edge(first.id)
            _ = join(no, depth)
            let second = own(try value(b, t))
            return Val(id: join([end, edge(second.id)], depth, irType(t)), ty: t, owned: true)
        case .coalesce(let l, let r):
            let depth = f.env.count
            let v = try valued(l, expected.map { .optional($0) })
            let none = branch(isSome(v))
            let first = own(try coerce(payload(v), t))
            let end = edge(first.id)
            resume(none)
            let second = own(try value(r, t))
            return Val(id: join([end, edge(second.id)], depth, irType(t)), ty: t, owned: true)
        case .force(let x):
            var hint: Ty? = nil
            if let w = expected {
                hint = .optional(w)
            }
            let v = try lower(x, hint)
            check(isSome(v), "Unexpectedly found nil while unwrapping an Optional value")
            return payload(v)
        case .array(let elems):
            if case .named(let n) = t {
                return try lower(
                        .call(.method(.name(n), "__fromArrayLiteral"), [unlabeled(.array(elems))]), expected)
            }
            return try arrayLiteral(elems, t)
        case .dict(let keys, let values):
            guard case .dict(let k, let v) = t else {
                throw missing("this dictionary literal")
            }
            var d = int(0)
            for i in 0..<keys.count {
                let mark = f.pending.count
                _ = wait(Val(id: d, ty: t, owned: true))
                let key = wait(hold(try value(keys[i], k)))
                let x = hold(try value(values[i], v))
                forget(mark)
                d = try libraryRaw("__dictAdd", [k, v], [d, key.id, x.id])[0]
                drop(x)
                drop(key)
            }
            return Val(id: d, ty: t, owned: true)
        case .subscriptDefault(let base, let key, let other):
            let depth = f.env.count
            let v = try dictGet(base, key)
            let none = branch(isSome(v))
            let first = own(payload(v))
            let end = edge(first.id)
            resume(none)
            let second = own(try value(other, t))
            return Val(id: join([end, edge(second.id)], depth, irType(t)), ty: t, owned: true)
        case .subscriptExpr(let base, let index):
            return try subscriptValue(base, index, t)
        case .member(let base, let field):
            return try member(base, field, t)
        case .field(let base, let k):
            let v = try lower(base, nil)
            return slot(v, 16 + 8 * k, t, false)
        case .call(let callee, let args):
            // Not a call in the arguments of one of the compiler's functions.
            var record = c.lastCall
            if let r = record, r.depth != c.callDepth + 1 {
                record = nil
            }
            return try call(callee, args, record, t, expected)
        case .cast(let x, let kind, _):
            return try cast(x, kind, t, e)
        case .tuple(_, let elems):
            guard case .tuple(_, let ts) = t else {
                throw missing("this tuple")
            }
            var slots: [Int] = []
            let mark = f.pending.count
            for k in 0..<elems.count {
                slots.append(wait(own(try value(elems[k], ts[k]))).id)
            }
            forget(mark)
            return Val(id: make(t, slots), ty: t, owned: true)
        case .implicitMember(let name):
            if let inner = optionalInner(t), name == "none" {
                return nilValue(inner)
            }
            let number = withoutOptionals(expected) ?? t
            if isNumeric(number), !c.hasStatic(swiftTypeName(number), name) {
                return Val(id: op(irType(t), "const " + numericConstant(number, name)), ty: t)
            }
            guard let n = c.memberOwner(t) else {
                throw missing("this member")
            }
            // A static property's type may differ from the context's.
            var owner = n
            let plain = withoutOptionals(expected)
            if let w = plain, let m = c.memberOwner(w) {
                owner = m
            }
            return try staticMember(owner, name, t)
        case .closure(let x):
            return try closure(x, t)
        default:
            throw missing("this expression \(e.kind)")
        }
    }

    // ---- strings ---------------------------------------------------------

    func text(_ s: String) -> Int {
        let v = s.isEmpty ? int(0) : op("Int", "string " + irString(s))
        if flat {
            literals[v] = irString(s)
        }
        return v
    }

    func string(_ pieces: [Piece], _ t: Ty) throws -> Val {
        if case .named = t, case .lit(let s) = pieces[0] {
            let scalar = op("UInt32", "const \(s.unicodeScalars.first!.value)")
            return Val(id: make(t, [scalar]), ty: t, owned: true)
        }
        var plain = true
        var all = ""
        for p in pieces {
            switch p {
            case .lit(let s):
                all += s
            case .interp:
                plain = false
            }
        }
        if plain {
            return Val(id: text(all), ty: t)
        }
        try allocates("string interpolation")
        var out = int(0)
        for p in pieces {
            switch p {
            case .lit(let s):
                if !s.isEmpty {
                    out = append(out, text(s))
                }
            case .interp(let x):
                let mark = f.pending.count
                _ = wait(Val(id: out, ty: .string, owned: true))
                let v = try valued(x, nil)
                forget(mark)
                out = try show(out, v, false)
                drop(v)
            }
        }
        return Val(id: out, ty: .string, owned: true)
    }

    // The string `s` appended to `buffer`, which is taken over.
    func append(_ buffer: Int, _ s: Int) -> Int {
        if flat {
            // `print` writes each part at once.
            if let literal = literals[s] {
                emit("print " + literal)
            } else {
                _ = callRaw("rt:_tsWriteString", [s], [])
            }
            return buffer
        }
        return callRaw("rt:_tsStrAppend", [buffer, s], ["Int"])[0]
    }

    // Appends what `print` shows for `v`; `nested` values, inside others,
    // are quoted and name their module.
    func show(_ buffer: Int, _ v: Val, _ nested: Bool) throws -> Int {
        if flat {
            switch v.ty {
            case .int, .double, .bool, .sized:
                emit("print %\(v.id)")
                return buffer
            case .string, .character:
                if nested {
                    _ = callRaw("rt:_tsWriteEscaped", [v.id], [])
                    return buffer
                }
                return append(buffer, v.id)
            default:
                break
            }
        }
        switch v.ty {
        case .int:
            return callRaw("rt:_tsStrAppendInt", [buffer, v.id], ["Int"])[0]
        case .double:
            return callRaw("rt:_tsStrAppendDouble", [buffer, v.id], ["Int"])[0]
        case .sized("Float"):
            return callRaw("rt:_tsStrAppendFloat", [buffer, v.id], ["Int"])[0]
        case .sized(let n):
            if n.hasPrefix("U") {
                let wide = n == "UInt64" ? v.id : op("UInt64", "convert %\(v.id)")
                return callRaw("rt:_tsStrAppendUInt", [buffer, wide], ["Int"])[0]
            }
            return callRaw("rt:_tsStrAppendInt", [buffer, op("Int", "convert %\(v.id)")], ["Int"])[0]
        case .string, .character:
            return callRaw(nested ? "rt:_tsStrAppendEscaped" : "rt:_tsStrAppend", [buffer, v.id], ["Int"])[0]
        case .function:
            return append(buffer, text("(Function)"))
        case .void:
            return append(buffer, text("()"))
        case .array(let elem):
            return try libraryRaw("__arrShow", [elem], [buffer, v.id])[0]
        case .dict(let k, let x):
            return try libraryRaw("__dictShow", [k, x], [buffer, v.id])[0]
        case .bool:
            return callRaw(helper("show", v.ty), [handOver(buffer, .string), v.id], ["Int"])[0]
        default:
            return callRaw(helper(nested ? "showNested" : "show", v.ty), [handOver(buffer, .string), v.id], ["Int"])[0]
        }
    }

    // ---- names and members -----------------------------------------------

    func name(_ n: String, _ t: Ty) throws -> Val {
        if !c.asyncTask.isEmpty, case .variable(let v) = c.lookup(n), !v.asyncLet.isEmpty {
            // Waits for the task.
            return try lower(.tryExpr("plain", .call(.method(.name("task of " + n), "__value"), [])), nil)
        }
        if !c.isLocalFunction(n), let uid = localNamed(n) {
            let s = localStorage(uid)
            used(s)
            var v = read(uid)
            if c.isNoncopyable(t) {
                v.storage = s
            }
            return v
        }
        switch c.lookup(n) {
        case .variable:
            return try globalValue(n, t)
        case .selfField:
            return try lower(.member(.selfRef, n), nil)
        case .none:
            break
        }
        for sig in c.localFuncs(n) {
            if case .function(let ps, let r, _) = t, sameTypes(ps, sig.valueParams), same(r, sig.ret),
                let uid = localFuncs[sig.unique]
            {
                if !locals[uid].flat.isEmpty {
                    try allocates("a closure that captures variables")
                }
                var v = read(uid)
                v.ty = t
                return v
            }
        }
        if n == "rawValue" {
            return try lower(.member(.selfRef, n), nil)
        }
        if let sig = c.funcValue(n, t) {
            let code = address(try thunk(sig))
            return Val(id: flat ? code : object(helper("destroy", t), [code]), ty: t, owned: true)
        }
        throw missing("the value '\(n)'")
    }

    // A function that a closure object calls for the function `sig`.
    func thunk(_ sig: Sig) throws -> String {
        let name = "$thunk:" + sig.symbol
        if asked[name] == nil {
            asked[name] = true
            var target = "call "
            if let e = c.bodies[sig.symbol]!.decl.externC {
                target += try cFunction(e, sig)
            } else {
                target += irName(need(sig.symbol))
            }
            var params = ["%0: Int"]
            var types = ["Int"]
            var args: [Int] = []
            for k in 0..<sig.params.count {
                types.append(irType(sig.params[k]))
                params.append("%\(k + 1): \(irType(sig.params[k]))")
                args.append(k + 1)
            }
            var finals: [Ty] = []
            for k in 0..<sig.inouts.count where sig.inouts[k] {
                finals.append(sig.params[k])
            }
            let results = resultTypes(sig.ret, finals)
            var given: [String] = []
            var typed: [String] = []
            for k in 0..<results.count {
                given.append("%\(args.count + 1 + k)")
                typed.append(given[k] + ": " + results[k])
            }
            let result = given.joined(separator: ", ")
            let n = irName(name)
            out.append(
                Code(
                    name: n,
                    lines: [
                        "func \(n)(\(types.joined(separator: ", "))) -> (\(results.joined(separator: ", "))) {",
                        "b0(\(params.joined(separator: ", "))):",
                        "    \(results.isEmpty ? "" : typed.joined(separator: ", ") + " = ")\(target)(\(list(args)))",
                        "    return\(results.isEmpty ? "" : " " + result)", "}\n",
                    ], next: 0, calls: [String(target.dropFirst(5)): true], accesses: [], sites: []))
        }
        return name
    }

    // Where the global or static property `n`, as seen from here, is.
    func globalNamed(_ n: String) throws -> (name: String, mutable: Bool)? {
        if let s = c.staticCtx {
            let holder = c.staticHolder(s, n)
            if let v = c.structs[holder]!.statics[n] {
                return (try staticGlobal(holder, n), v.mutable)
            }
            for g in c.structs[s]!.staticGetters where g.name == n {
                return nil
            }
        }
        if let v = c.scopes[0][n] {
            return (n, v.mutable)
        }
        if let g = c.structs[globalsEnum], let v = g.statics[n] {
            return (try staticGlobal(globalsEnum, n), v.mutable)
        }
        return nil
    }

    func globalValue(_ n: String, _ t: Ty) throws -> Val {
        if let g = try globalNamed(n) {
            return loadGlobal(g.name, g.mutable, t)
        }
        if let s = c.staticCtx, c.staticMember(s, n) != nil {
            return try staticMember(s, n, t)
        }
        return try staticMember(globalsEnum, n, t)
    }

    func loadGlobal(_ name: String, _ mutable: Bool, _ t: Ty) -> Val {
        var v = movable(Val(id: op(irType(t), "load \(irName(name))"), ty: t, risk: mutable ? 2 : 0), .global(name))
        usesGlobal(name, mutable, t)
        if mutable {
            let s = globalStorage(name)
            used(s)
            if c.isNoncopyable(t) {
                v.storage = s
            }
        }
        return v
    }

    // The global that holds the static property `owner.n`, with its value
    // worked out.
    func staticGlobal(_ owner: String, _ n: String) throws -> String {
        let name = owner + "." + n
        let ensure = "$init:" + name
        if asked[ensure] == nil {
            asked[ensure] = true
            globals.append("global \(irName(name)): \(irType(c.structs[owner]!.statics[n]!.ty))")
            globals.append("global \(irName("$done:" + name)): Bool")
            staticNumbers[name] = staticNumbers.count
            staticWork.append(StaticWork(owner: owner, name: n))
        }
        _ = callRaw(ensure, [], [])
        return name
    }

    // `T.name`: a static property or an enum case without values.
    func staticMember(_ type: String, _ name: String, _ t: Ty) throws -> Val {
        let owner = c.staticHolder(type, name)
        if let v = c.structs[owner]!.statics[name] {
            // A literal needs no variable.
            if !v.mutable, let d = c.staticDecls[owner + "." + name], d.type == nil {
                switch d.value.kind {
                case .int, .bool, .float:
                    return try value(d.value, v.ty)
                default:
                    break
                }
            }
            let g = try staticGlobal(owner, name)
            return loadGlobal(g, v.mutable, v.ty)
        }
        for g in c.structs[owner]!.staticGetters where g.name == name {
            return callGetter(need(g.symbol), [], g.ret)
        }
        let number = int(2 + caseIndex(owner, name))
        return Val(id: isFlat(.named(owner)) && flat ? make(.named(owner), [number]) : number, ty: t)
    }

    func caseIndex(_ n: String, _ name: String) -> Int {
        let cases = info(n).cases
        for k in 0..<cases.count where cases[k].name == name {
            return k
        }
        return 0
    }

    // `Int.max`, `Double.pi` and the like.
    func numericConstant(_ t: Ty, _ field: String) -> String {
        if let i = intInfo(t) {
            let (bits, signed) = i
            switch field {
            case "zero":
                return "0"
            case "bitWidth":
                return String(bits)
            case "min":
                return signed ? (bits == 64 ? "-9223372036854775808" : String(-(1 << (bits - 1)))) : "0"
            default:
                if bits == 64 {
                    return signed ? "9223372036854775807" : "18446744073709551615"
                }
                return String((1 << (signed ? bits - 1 : bits)) - 1)
            }
        }
        let float = same(t, .sized("Float"))
        switch field {
        case "zero":
            return "0.0"
        case "pi":
            return float ? "3.1415925" : "3.141592653589793"
        case "infinity":
            return "inf"
        case "nan", "signalingNaN":
            return "nan"
        case "greatestFiniteMagnitude":
            return float ? "3.4028235e38" : "1.7976931348623157e308"
        case "ulpOfOne":
            return float ? "1.1920929e-07" : "2.220446049250313e-16"
        case "leastNormalMagnitude":
            return float ? "1.1754944e-38" : "2.2250738585072014e-308"
        default:
            return float ? "1e-45" : "5e-324"
        }
    }

    func member(_ base: Expr, _ field: String, _ t: Ty) throws -> Val {
        if case .name(let n) = base.kind {
            if !c.isVariable(n), let nt = c.numberNamed(n), !c.hasStatic(swiftTypeName(nt), field) {
                return Val(id: op(irType(t), "const " + numericConstant(nt, field)), ty: t)
            }
            if n == "super" && !c.isVariable(n) {
                return try lower(.member(.selfRef, field), nil)
            }
        }
        if let o = typeNamed(base) {
            return try staticMember(o, field, t)
        }
        if field == "mutableSpan" {
            var place = base
            if case .named = try typeOf(base, nil) {
                place = .member(base, "__items")
            }
            return try lower(.call(.name("__tsMutableSpan"), [unlabeled(.inOut(place))]), nil)
        }
        let v = try lower(base, nil)
        if let g = try c.extensionGetter(v.ty, field) {
            let x = v.risk == 2 ? hold(v) : v
            let r = callRaw(need(g.symbol), [x.id], [irType(t)])[0]
            drop(x)
            return Val(id: r, ty: g.ret, owned: true)
        }
        if field == "description", extendableName(v.ty) != nil {
            switch v.ty {
            case .string, .character:
                return Val(id: v.id, ty: .string, owned: v.owned, risk: v.risk)
            case .double:
                return try library("__tsDoubleDescription", [v])
            default:
                try allocates("'description'")
                return Val(id: try show(int(0), v, false), ty: .string, owned: true)
            }
        }
        switch v.ty {
        case .pointer(let to, _):
            return loadC(to, v.id, 0)
        case .string:
            switch field {
            case "count":
                let n = callRaw("rt:_tsCharCount", [v.id], ["Int"])[0]
                drop(v)
                return Val(id: n, ty: t)
            case "isEmpty":
                let n = callRaw("$count", [v.id], ["Int"])[0]
                drop(v)
                return Val(id: binary("Bool", "eq", n, int(0)), ty: t)
            case "first":
                return try library("__strFirst", [v])
            case "last":
                return try library("__strLast", [v])
            case "utf8":
                return try library("__strUTF8", [v])
            case "unicodeScalars":
                return try library("__tsUnicodeScalars", [v])
            case "startIndex":
                return try library("__tsStrStartIndex", [v])
            case "endIndex":
                return try library("__tsStrEndIndex", [v])
            default:
                return try library("__tsStrCapitalized", [v])
            }
        case .character:
            var s = v
            s.ty = .string
            if let bit = characterBits[field] {
                let bits = callRaw("rt:_tsCharProps", [v.id], ["Int"])[0]
                drop(v)
                return Val(id: binary("Bool", "ne", binary("Int", "bitand", bits, int(bit)), int(0)), ty: .bool)
            }
            switch field {
            case "unicodeScalars":
                return try library("__tsUnicodeScalars", [s])
            case "isASCII":
                return try library("__charIsASCII", [s])
            case "asciiValue":
                return try library("__charASCII", [s])
            default:
                return try library("__charNumber", [s])
            }
        case .array(let elem):
            switch field {
            case "count":
                let n = callRaw("$count", [v.id], ["Int"])[0]
                drop(v)
                return Val(id: n, ty: t)
            case "isEmpty":
                let n = callRaw("$count", [v.id], ["Int"])[0]
                drop(v)
                return Val(id: binary("Bool", "eq", n, int(0)), ty: t)
            case "__capacity":
                let depth = f.env.count
                let none = branch(binary("Bool", "ne", v.id, int(0)))
                let some = edge(load(.int, v.id, 24))
                resume(none)
                let r = join([some, edge(int(0))], depth, "Int")
                drop(v)
                return Val(id: r, ty: t)
            case "span":
                return try library("__tsSpan", [v])
            default:
                let n = callRaw("$count", [v.id], ["Int"])[0]
                let depth = f.env.count
                let none = branch(binary("Bool", "ne", n, int(0)))
                let at = field == "first" ? int(0) : binary("Int", "sub", n, int(1))
                var x = Val(id: load(elem, element(v.id, at, elem), 32), ty: elem, risk: 2)
                x = own(wrap(own(x)))
                let some = edge(x.id)
                resume(none)
                let empty = nilValue(elem)
                let r = join([some, edge(empty.id)], depth, irType(t))
                drop(v)
                return Val(id: r, ty: t, owned: true)
            }
        case .dict(let k, let x):
            var name = "__dictCount"
            switch field {
            case "keys":
                name = "__dictKeys"
            case "values":
                name = "__dictValues"
            default:
                break
            }
            var r = try libraryRaw(name, [k, x], [v.id])[0]
            drop(v)
            if field == "isEmpty" {
                r = binary("Bool", "eq", r, int(0))
            }
            return Val(id: r, ty: t, owned: true)
        case .double:
            let names = [
                "isNaN": "__tsIsNaN", "isInfinite": "__tsIsInfinite", "isFinite": "__tsIsFinite", "isZero": "__tsIsZero",
                "magnitude": "__tsMagnitude", "sign": "__tsSign", "bitPattern": "__tsDoubleBitPattern",
            ]
            if let n = names[field] {
                return try library(n, [v])
            }
        case .int, .sized:
            if let i = intInfo(v.ty) {
                let bits = i.0
                let names = [
                    "leadingZeroBitCount": "__tsLeadingZeroBits", "trailingZeroBitCount": "__tsTrailingZeroBits",
                    "nonzeroBitCount": "__tsNonzeroBits", "bitWidth": "__tsBitWidth",
                ]
                if let n = names[field] {
                    let wide = Val(id: op("UInt64", "truncate %\(v.id)"), ty: .sized("UInt64"))
                    return try library(n, [wide, Val(id: int(bits), ty: .int)])
                }
            }
        case .tuple(let labels, _):
            return slot(v, 16 + 8 * labels.firstIndex(of: field)!, t, false)
        case .existential(let ps):
            let name = dispatcher("getter", .existential(ps), Sig(name: field, labels: [], params: [], ret: t))
            let x = hold(own(v))
            let r = callGetter(name, [x.id], t)
            drop(x)
            return r
        case .named(let n):
            return try property(v, n, field, t, on: base)
        default:
            break
        }
        throw missing("'\(display(v.ty)).\(field)'")
    }

    // The offset of `field` in objects of type `n`.
    func offset(_ n: String, _ field: String) -> Int {
        let fields = info(n).fields
        for k in 0..<fields.count where fields[k].name == field {
            return start(.named(n)) + 8 * k
        }
        return 16
    }

    // `v.field`, with `v` of the nominal type `n`.
    func property(_ v: Val, _ n: String, _ field: String, _ t: Ty, on base: Expr? = nil) throws -> Val {
        if let g = c.getterNamed(n, field, on: base) {
            let x = v.risk == 2 ? hold(v) : v
            if !isSelf(v) {
                outsideCall(n, g)
            }
            var r = callGetter(method(g, "getter", n), [x.id], t)
            drop(x)
            r.ty = g.ret
            return r
        }
        if field == "rawValue" && info(n).rawType != nil {
            return Val(id: callRaw(helper("raw", v.ty), [v.id], [irType(t)])[0], ty: t)
        }
        if ownership(n, field) == "weak" {
            let x = callRaw("$weakRead", [load(.int, v.id, offset(n, field))], ["Int"])[0]
            drop(v)
            return Val(id: x, ty: t, owned: true)
        }
        let changes = info(n).isClass && fieldNamed(info(n), field)!.mutable
        if info(n).isClass {
            usesProperty(v, n, field, t)
            if parallel && changes && isActor(n) && !isSelf(v) {
                return lockedRead(v, n, field, t)
            }
        }
        let s = changes ? propertyStorage(v.id, n, field) : v.storage
        if changes {
            used(s)
        }
        var x = slot(v, offset(n, field), t, changes)
        x.storage = c.isNoncopyable(t) ? s : nil
        return x
    }

    // The function to call for `sig`, a member of kind `kind`, on a value
    // of type `n`: one that picks it by the object's type if a subclass
    // overrides it.
    func method(_ sig: Sig, _ kind: String, _ n: String) -> String {
        if info(n).isClass && !sig.isInstance {
            for other in c.classOrder where c.isSubclass(other, n) {
                if let s = memberSig(other, kind, sig), s.symbol != sig.symbol {
                    return dispatcher(kind, .named(n), sig)
                }
            }
        }
        return need(sig.symbol)
    }

    // The member of `n` that `sig` names.
    func memberSig(_ n: String, _ kind: String, _ sig: Sig) -> Sig? {
        let i = info(n)
        let all = kind == "getter" ? i.getters : kind == "setter" ? i.setters : i.methods
        if let s = c.counterpart(sig, all) {
            return s
        }
        // (`sig` may be what a protocol asks for.)
        let named = all.filter { $0.name == sig.name && $0.labels == sig.labels }
        return named.first { sameTypes($0.params, sig.params) } ?? named.first
    }

    // ---- operators -------------------------------------------------------

    func binaryValue(_ o: String, _ l: Expr, _ r: Expr, _ t: Ty) throws -> Val {
        if o == "&&" || o == "||" {
            let depth = f.env.count
            let first = try value(l, .bool)
            let other = branch(o == "&&" ? first.id : op("Bool", "not %\(first.id)"))
            let second = try value(r, .bool)
            let end = edge(second.id)
            resume(other)
            let short = op("Bool", "const \(o == "||")")
            return Val(id: join([end, edge(short)], depth, "Bool"), ty: .bool)
        }
        if o == "<<" || o == ">>" || o == "&<<" || o == "&>>" {
            let a = try value(l, t)
            let b = try lower(r, nil)
            return Val(id: binary(irType(t), arithmetic[o]!, a.id, shiftAmount(b)), ty: t)
        }
        let (lt, rt) = c.operands
        // `x == nil`
        if (o == "==" || o == "!=") && (isNilLiteral(l) || isNilLiteral(r)) {
            let v = try valued(isNilLiteral(l) ? r : l, nil)
            let some = isSome(v)
            drop(v)
            return Val(id: o == "!=" ? some : op("Bool", "not %\(some)"), ty: .bool)
        }
        var a = try value(l, lt)
        if !isSimple(r) {
            a = hold(a)
        }
        let mark = f.pending.count
        a = wait(a)
        let b = try value(r, rt)
        forget(mark)
        return try operate(o, a, b, t)
    }

    func shiftAmount(_ b: Val) -> Int {
        if case .int = b.ty {
            return b.id
        }
        return op("Int", "convert %\(b.id)")
    }

    // `a o b`, which releases both.
    func operate(_ o: String, _ a: Val, _ b: Val, _ t: Ty) throws -> Val {
        var plain = false
        if case .named(let n) = a.ty {
            plain = isPlainEnum(n)
        }
        if !(plain && (o == "==" || o == "!=")) && c.userOperator(o, a.ty, b.ty) != nil {
            return try userOperator(o, a, b)
        }
        if case .pointer = a.ty, o == "+" || o == "-" {
            return Val(id: moved(a.ty, a.id, b.id, o == "+" ? "wadd" : "wsub"), ty: a.ty)
        }
        switch o {
        case "===":
            let r = binary("Bool", "eq", a.id, b.id)
            drop(a)
            drop(b)
            return Val(id: r, ty: .bool)
        case "!==":
            let r = binary("Bool", "ne", a.id, b.id)
            drop(a)
            drop(b)
            return Val(id: r, ty: .bool)
        case "+":
            switch a.ty {
            case .string:
                let x = own(a)
                let r = append(x.id, b.id)
                drop(b)
                return Val(id: r, ty: t, owned: true)
            case .array(let elem):
                let x = own(a)
                let r = try libraryRaw("__arrAppendAll", [elem], [x.id, b.id])[0]
                drop(b)
                return Val(id: r, ty: t, owned: true)
            default:
                break
            }
        case "==", "!=":
            let r = try equal(a, b)
            drop(a)
            drop(b)
            return Val(id: o == "==" ? r : op("Bool", "not %\(r)"), ty: .bool)
        case "<", "<=", ">", ">=":
            switch a.ty {
            case .string, .character:
                let swapped = o == ">" || o == "<="
                let less = callRaw("rt:_tsStrLess", swapped ? [b.id, a.id] : [a.id, b.id], ["Bool"])[0]
                drop(a)
                drop(b)
                return Val(id: o == "<" || o == ">" ? less : op("Bool", "not %\(less)"), ty: .bool)
            default:
                return Val(id: binary("Bool", comparisons[o]!, a.id, b.id), ty: .bool)
            }
        default:
            break
        }
        return Val(id: binary(irType(t), arithmetic[o]!, a.id, b.id), ty: t)
    }

    func userOperator(_ o: String, _ a: Val, _ b: Val) throws -> Val {
        var name = o
        var sig = c.operatorFunc(o, a.ty, b.ty)
        if sig == nil {
            name = o == "!=" ? "==" : "<"
            sig = c.operatorFunc(name, a.ty, b.ty)
        }
        let s = sig!
        if s.symbol.isEmpty {
            // An `==` that the compiler writes.
            let r = try equal(a, b)
            drop(a)
            drop(b)
            return Val(id: o == "==" ? r : op("Bool", "not %\(r)"), ty: .bool)
        }
        let swapped = name != o && (o == ">" || o == "<=")
        let x = hold(try coerce(a, s.params[swapped ? 1 : 0]))
        let y = hold(try coerce(b, s.params[swapped ? 0 : 1]))
        let r = callRaw(need(s.symbol), swapped ? [y.id, x.id] : [x.id, y.id], [irType(s.ret)])[0]
        drop(x)
        drop(y)
        let negated = name != o && o != ">"
        return Val(id: negated ? op("Bool", "not %\(r)") : r, ty: s.ret, owned: true)
    }

    // Whether two values of one type are equal.
    func equal(_ a: Val, _ b: Val) throws -> Int {
        switch a.ty {
        case .int, .double, .bool, .sized, .pointer:
            return binary("Bool", "eq", a.id, b.id)
        case .string, .character:
            return callRaw("rt:_tsStrEq", [a.id, b.id], ["Bool"])[0]
        case .array(let elem):
            return try libraryRaw("__arrEqual", [elem], [a.id, b.id])[0]
        case .dict(let k, let v):
            return try libraryRaw("__dictEqual", [k, v], [a.id, b.id])[0]
        case .named(let n):
            if isPlainEnum(n) {
                return binary("Bool", "eq", a.id, b.id)
            }
            if let s = c.operatorFunc("==", a.ty), !s.symbol.isEmpty {
                return callRaw(need(s.symbol), [a.id, b.id], ["Bool"])[0]
            }
        default:
            break
        }
        return callRaw(helper("equal", a.ty), [a.id, b.id], ["Bool"])[0]
    }

    // A value's hash.
    func hash(_ v: Val) throws -> Int {
        switch v.ty {
        case .int, .pointer:
            return callRaw("rt:_tsMix", [v.id], ["Int"])[0]
        case .bool, .sized("Float"), .double:
            return callRaw(helper("hash", v.ty), [v.id], ["Int"])[0]
        case .sized:
            return callRaw("rt:_tsMix", [op("Int", "truncate %\(v.id)")], ["Int"])[0]
        case .string, .character:
            return callRaw("rt:_tsStrHash", [v.id], ["Int"])[0]
        case .array(let elem):
            return try libraryRaw("__arrHash", [elem], [v.id])[0]
        case .dict(let k, let value):
            return try libraryRaw("__tsHashedDictionary", [k, value], [v.id])[0]
        case .named(let n):
            let own = c.ownHash(n)
            if own.into || own.value {
                return try libraryRaw("__tsHashed", [v.ty], [v.id])[0]
            }
            if isPlainEnum(n) {
                return callRaw("rt:_tsMix", [v.id], ["Int"])[0]
            }
        default:
            break
        }
        return callRaw(helper("hash", v.ty), [v.id], ["Int"])[0]
    }

    // ---- control flow in expressions -------------------------------------

    // Goes on where `e` is true; the result is where it is false.
    func test(_ e: Expr) throws -> [Edge] {
        switch e.kind {
        case .paren(let x):
            return try test(x)
        case .bool(true):
            return []
        case .binary("&&", let l, let r):
            let first = try test(l)
            let second = try test(r)
            return first + second
        default:
            let v = try value(e, .bool)
            return [branch(v.id)]
        }
    }

    func tryValue(_ kind: String, _ e: Expr, _ expected: Ty?) throws -> Val {
        var want = expected
        if kind == "optional" {
            want = nil
            if let t = expected {
                want = optionalInner(t)
            }
        }
        let depth = f.env.count
        f.handlers.append(Handler(scopes: scopes.count, pending: f.pending.count))
        var v = try kind == "optional" ? valued(e, want) : lower(e, want)
        let h = f.handlers.removeLast()
        if kind != "optional" {
            if !h.edges.isEmpty {
                v = v.id < 0 ? v : own(v)
                let good = edge()
                _ = join(h.edges, depth)
                trap("'try!' expression unexpectedly raised an error")
                resume(good)
            }
            return v
        }
        if optionalInner(v.ty) == nil {
            v = wrap(v)
        }
        v = own(v)
        guard let inner = optionalInner(v.ty) else {
            return v
        }
        let good = edge(v.id)
        if h.edges.isEmpty {
            return v
        }
        _ = join(h.edges, depth)
        dropError()
        let none = nilValue(inner)
        return Val(id: join([good, edge(none.id)], depth, irType(v.ty)), ty: v.ty, owned: true)
    }

    // Takes the thrown error out of `$error`.
    func takeError() -> Val {
        let e = loadError()
        storeError(int(0))
        return Val(id: e, ty: anyError, owned: true)
    }

    func dropError() {
        drop(takeError())
    }

    // `a?.b.c`: nil if an optional on the way is.
    func chain(_ e: Expr, _ want: Ty?) throws -> Val {
        let depth = f.env.count
        f.chains.append([])
        var v = try lower(e, nil)
        if v.id < 0, let w = want, let i = optionalInner(w), case .void = asResult(i) {
            v = asValue(v)
        }
        if v.id < 0 {
            let none = f.chains.removeLast()
            _ = join(none + [edge()], depth)
            return v
        }
        if optionalInner(v.ty) == nil {
            v = wrap(v)
        }
        v = own(v)
        let none = f.chains.removeLast()
        var ends = [edge(v.id)]
        let inner = optionalInner(v.ty)!
        for n in none {
            resume(n)
            let x = nilValue(inner)
            ends.append(edge(x.id))
        }
        return Val(id: join(ends, depth, irType(v.ty)), ty: v.ty, owned: true)
    }

    func cast(_ x: Expr, _ kind: String, _ t: Ty, _ e: Expr) throws -> Val {
        if kind == "as" {
            return try value(x, t)
        }
        guard case .cast(_, _, let ref) = e.kind else {
            throw missing("this cast")
        }
        let target = try c.resolveValue(ref)
        if let other = c.otherCast(x, kind, ref, try typeOf(x, nil), target, e) {
            return try lower(other, nil)
        }
        let v = try lower(x, nil)
        guard c.memberOwner(target) != nil else {
            throw missing("this cast")
        }
        let is_ = callRaw(typeTest(target), [v.id], ["Bool"])[0]
        if kind == "is" {
            drop(v)
            return Val(id: is_, ty: .bool)
        }
        if kind == "as!" {
            let fails = branch(is_)
            let go = edge()
            resume(fails)
            var from = v.ty
            if let inner = optionalInner(from) {
                check(binary("Bool", "ge", v.id, int(4096)), "Unexpectedly found nil while unwrapping an Optional value")
                from = inner
            }
            // The message names the value's dynamic type.
            callRaw(dispatcher("castFails", from, Sig(name: qualifiedName(target), labels: [], params: [], ret: .void)), [v.id], [])
            terminate("unreachable")
            resume(go)
            return unwrapped(v, target)
        }
        let depth = f.env.count
        let held = own(v)
        let no = branch(is_)
        let r = unwrapped(held, target)
        let yes = edge(own(wrap(r)).id)
        resume(no)
        drop(held)
        let none = nilValue(target)
        return Val(id: join([yes, edge(none.id)], depth, irType(none.ty)), ty: none.ty, owned: true)
    }

    // ---- collections -----------------------------------------------------

    // The bytes an array's element takes: numbers and `Bool` are packed.
    func stride(_ elem: Ty) -> Int {
        switch irType(elem) {
        case "Bool", "Int8", "UInt8":
            return 1
        case "Int16", "UInt16":
            return 2
        case "Int32", "UInt32", "Float":
            return 4
        default:
            return 8
        }
    }

    // The address of an array's element, less 32, ...
    func element(_ a: Int, _ i: Int, _ elem: Ty) -> Int {
        return binary("Int", "wadd", a, binary("Int", "wmul", i, int(stride(elem))))
    }

    // ... having checked the index.
    func at(_ a: Int, _ i: Int, _ elem: Ty) -> Int {
        return callRaw("$at", [a, i, int(stride(elem))], ["Int"])[0]
    }

    func arrayLiteral(_ elems: [Expr], _ t: Ty) throws -> Val {
        guard let elem = arrayElem(t) else {
            throw missing("this array literal")
        }
        if elems.isEmpty {
            return Val(id: int(0), ty: t)
        }
        var ids: [Int] = []
        let mark = f.pending.count
        for e in elems {
            ids.append(wait(own(try value(e, elem))).id)
        }
        forget(mark)
        let n = int(ids.count)
        let p = callRaw("rt:_tsAlloc", [int(32 + stride(elem) * ids.count)], ["Int"])[0]
        store(p, 0, int(1))
        store(p, 8, address(helper("destroy", t)))
        store(p, 16, n)
        store(p, 24, n)
        for k in 0..<ids.count {
            store(p, 32 + stride(elem) * k, ids[k])
        }
        return Val(id: p, ty: t, owned: true)
    }

    func dictGet(_ base: Expr, _ key: Expr) throws -> Val {
        var d = try lower(base, nil)
        guard case .dict(let k, let v) = d.ty else {
            throw missing("this dictionary")
        }
        if !isSimple(key) {
            d = hold(d)
        }
        let x = try value(key, k)
        let r = try libraryRaw("__dictGet", [k, v], [d.id, x.id])[0]
        drop(x)
        drop(d)
        return Val(id: r, ty: .optional(v), owned: true)
    }

    func subscriptValue(_ base: Expr, _ index: Expr, _ t: Ty) throws -> Val {
        let user = c.lastSubscript
        if case .call(.name(let m), let bounds) = index.kind, m.hasPrefix("__tsSliceIndex") {
            return try sliceValue(base, bounds)
        }
        let bt = try typeOf(base, nil)
        if c.extendedName(bt) != nil, let r = user, let sig = r.sig {
            return try invoke("call " + irName(need(sig.symbol)), lower(base, nil), nil, sig, r.args)
        }
        switch bt {
        case .dict:
            return try dictGet(base, index)
        case .pointer:
            let p = try pointee(base, index)
            return try readSlot(open(p, 0).slot, t)
        case .string:
            let part = c.stringPart(try typeOf(index, nil)) ?? ""
            return try lower(.call(.name(part), [unlabeled(base), unlabeled(index)]), nil)
        case .array(let elem):
            var a = try lower(base, nil)
            if !isSimple(index) {
                a = hold(a)
            }
            let i = try value(index, .int)
            let p = at(a.id, i.id, elem)
            return slot(Val(id: p, ty: a.ty, owned: false, risk: a.risk), 32, elem, false, a)
        case .named(let n):
            guard let r = user, let sig = r.sig else {
                throw missing("this subscript")
            }
            let v = try lower(base, nil)
            if !isSelf(v) {
                outsideCall(n, sig)
            }
            return try invoke("call " + irName(method(sig, "getter", n)), v, nil, sig, r.args)
        default:
            throw missing("this subscript")
        }
    }

    // `s[i..<j]` on a string (an array's is a call of the library).
    func sliceValue(_ base: Expr, _ bounds: [Arg]) throws -> Val {
        if bounds.isEmpty {
            return try lower(.call(.name("__tsStrSliceAll"), [unlabeled(base)]), nil)
        }
        var labels = ""
        for b in bounds {
            labels += b.label + ":"
        }
        var name = "__tsStrPrefixThrough"
        switch labels {
        case "from:upTo:":
            name = "__tsStrSliceIndex"
        case "from:through:":
            name = "__tsStrSliceThrough"
        case "from:":
            name = "__tsStrSuffixFrom"
        case "upTo:":
            name = "__tsStrPrefixUpTo"
        default:
            break
        }
        let args = bounds.count == 1 ? bounds : bounds.map { unlabeled($0.value) }
        return try lower(.call(.name(name), [unlabeled(base)] + args), nil)
    }

    // ---- closures --------------------------------------------------------

    func closure(_ x: Closure, _ t: Ty) throws -> Val {
        var x = negation(x, t)
        let keeps = !passing
        passing = false
        let task = nextTask
        nextTask = .none
        guard case .function(let params, let ret, _) = t else {
            throw missing("this closure")
        }
        if !x.captureNames.isEmpty {
            // Values worked out when the closure is made.
            push()
            for k in 0..<x.captureNames.count {
                if case .call(.name(let marker), _) = x.captureValues[k].kind, marker.hasPrefix("__ts") {
                    guard case .call(_, let args) = x.captureValues[k].kind else {
                        continue
                    }
                    var v = own(try lower(args[0].value, nil))
                    let weak = marker == "__tsWeakCapture"
                    let t = weak && optionalInner(v.ty) == nil ? Ty.optional(v.ty) : v.ty
                    if weak {
                        let b = callRaw("$weakBox", [v.id], ["Int"])[0]
                        drop(v)
                        v = Val(id: b, ty: t, owned: true)
                    } else {
                        drop(v)
                        v.owned = false
                    }
                    try declare(x.captureNames[k], v, false)
                    locals[locals.count - 1].ownership = weak ? "weak" : "unowned"
                    continue
                }
                let v = own(try valued(x.captureValues[k], nil))
                try declare(x.captureNames[k], v, false)
            }
            x.captureNames = []
            x.captureValues = []
            passing = !keeps
            nextTask = task
            let r = try closure(x, t)
            try pop()
            return r
        }
        var names: [String] = []
        for k in 0..<params.count {
            names.append(k < x.params.count ? x.params[k].name : "$\(k)")
        }
        let name = nextClosure
        f.closures += 1
        if parallel && found.onActor[name] != nil {
            x.body = locked(x.body, ret)
        }
        var single = false
        if !same(ret, .void) {
            x.body = returningBranches(x.body)
        }
        if x.body.count == 1, case .expr(let e) = x.body[0].kind, !c.neverReturns(e) {
            single = true
        }
        if let parts = c.unpacked(x, params) {
            // `{ k, v in ... }`, given one tuple.
            var bound: [String] = []
            for k in 0..<parts.count {
                bound.append(k < x.params.count ? x.params[k].name : "$\(k)")
            }
            names = ["$tuple"]
            if single, case .expr(let e) = x.body[0].kind {
                if case .void = ret {
                } else {
                    x.body = [.returnStmt(e)]
                }
            }
            x.body.insert(.tupleDecl(false, bound, .name("$tuple")), at: 0)
            single = false
        }
        let (types, inouts) = splitInouts(params)
        var error: Ty? = nil
        if case .function(_, _, let effects) = t {
            error = errorIn(effects)
        }
        try closureBody(name, names, types, inouts, ret, x.body, single, -1, x.params.map { $0.type }, error: error)
        if x.mainActor {
            out[out.count - 1].needsMain = true
        }
        noteTask(name, task, stateUsed)
        for uid in lastCaptured where keeps {
            escaped["var \(uid)"] = true
        }
        return closureObject(name, t)
    }

    // The object for the closure whose function was just lowered.
    func closureObject(_ name: String, _ t: Ty) -> Val {
        var slots = [address(name)]
        var counted: [Ty] = []
        for uid in lastCaptured {
            let l = locals[uid]
            let v = raw(uid)
            slots.append(v)
            if l.ownership == "unowned" {
                counted.append(.int)
                continue
            }
            if l.cell || isCounted(l.ty) {
                retain(v)
            }
            counted.append(l.cell ? .string : l.ty)
        }
        if flat {
            return Val(id: slots[0], ty: t)
        }
        let blanks = Array(repeating: "", count: counted.count)
        // Closures destroy alike if they hold alike things.
        return Val(id: object(helper("destroyClosure", .tuple(blanks, counted)), slots), ty: t, owned: true)
    }

    // Lowers a closure's or local function's body. Its first parameter is
    // the closure's object, which `itself` (a local function) is known by.
    func closureBody(
        _ name: String, _ names: [String], _ params: [Ty], _ inouts: [Bool], _ ret: Ty, _ body: [Stmt], _ single: Bool,
        _ itself: Int, _ written: [TypeRef?] = [], error: Ty? = nil
    ) throws {
        let outer = f
        outers.append(outer)
        let savedTags = tags
        begin(name)
        f.closureNames = outer.closureNames
        f.isClosure = true
        f.base = scopes.count
        f.ret = ret
        if let e = error, case .named = e {
            f.errorType = e
        }
        let savedRet = c.ret
        let savedInit = c.inInit
        let savedDirect = c.direct
        let savedThrows = c.throwCtx
        c.throwCtx = [ThrowCtx(kind: "doAll")]
        defer { c.throwCtx = savedThrows }
        c.direct = ""
        c.ret = ret
        c.inInit = false
        _ = fresh()
        if itself >= 0 {
            f.captures[itself] = 0
        }
        var types = ["Int"]
        var values: [Int] = []
        for t in params {
            types.append(irType(t))
            values.append(fresh())
        }
        push()
        scopes[scopes.count - 1].start = 0
        var finals: [Ty] = []
        for k in 0..<params.count {
            let isInout = k < inouts.count && inouts[k]
            let v = Val(id: isInout ? handOver(values[k], params[k]) : values[k], ty: params[k], owned: isInout)
            if isInout {
                c.scopes[c.scopes.count - 1][names[k]] = VarInfo(ty: v.ty, mutable: true)
                let uid = local(names[k], v, true)
                scopes[scopes.count - 1].locals.removeLast()
                f.finals.append(uid)
                finals.append(v.ty)
            } else {
                try declare(names[k], v, false)
            }
            c.implicitVariable(names[k], k < written.count ? written[k] : nil)
        }
        if case .void = ret {
            try statements(body)
        } else if single, case .expr(let e) = body[0].kind {
            try stmt(.returnStmt(e))
        } else {
            try statements(body)
        }
        try leave(voidVal)
        scopes.removeLast()
        c.scopes.removeLast()
        c.ret = savedRet
        c.inInit = savedInit
        c.direct = savedDirect
        if flat && !f.captured.isEmpty {
            types[0] = capturesType(f.captured)
        }
        lastEnvironment = types[0]
        finish(types, resultTypes(ret, finals))
        lastCaptured = f.captured
        stateUsed = f.usesState
        outers.removeLast()
        f = outer
        f.usesState = f.usesState || stateUsed
        tags = savedTags
    }
}

// Whether `e` is a string literal, which the checker has checked to be a
// single character where it must be.
func isPlainString(_ e: Expr) -> Bool {
    if case .str(let pieces) = e.kind {
        for p in pieces {
            if case .interp = p {
                return false
            }
        }
        return true
    }
    return false
}

// The decimal text of a literal such as `0x1.8p3`.
func hexFloat(_ text: String) -> String {
    var value = 0.0
    var scale = 0
    var exponent = 0
    var negative = false
    var part = 0
    for ch in Array(text)[2...] {
        if ch == "." {
            part = 1
        } else if ch == "p" || ch == "P" {
            part = 2
        } else if part == 2 {
            if ch == "-" {
                negative = true
            } else if let d = Int(String(ch)) {
                exponent = exponent * 10 + d
            }
        } else if let d = Int(String(ch), radix: 16) {
            value = value * 16 + Double(d)
            scale -= part == 1 ? 4 : 0
        }
    }
    var shift = scale + (negative ? -exponent : exponent)
    while shift > 0 {
        value *= 2
        shift -= 1
    }
    while shift < 0 {
        value /= 2
        shift += 1
    }
    return "\(value)"
}
