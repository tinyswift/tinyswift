// The functions that lower.swift makes for types: destroying, copying,
// comparing, hashing and printing values, and picking members by the type
// of an object.

extension Lower {
    // The module-qualified name that `print` shows for values inside others.
    func qualifiedName(_ t: Ty) -> String {
        switch t {
        case .named(let n):
            let base = c.genericBase(n)
            let first = splitFirstDot(base).0
            var module = typeModules[first] ?? self.module
            if c.libraryTypes[first] != nil {
                module = ["JSONEncoder", "JSONDecoder", "Data"].contains(first) ? "Foundation" : "Swift"
            }
            if base == n {
                return module + "." + plain(n)
            }
            var generics: [GenericParam] = []
            if let d = c.genericStructs[base] {
                generics = d.generics
            } else if let d = c.genericEnums[base] {
                generics = d.generics
            }
            var args: [String] = []
            for g in generics {
                args.append(qualifiedName(c.typeMembers[n]!.params[g.name]!))
            }
            // `List<Swift.Int>.Node`
            var outer = base
            for (i, ch) in n.enumerated() where ch == "<" {
                outer = String(n.prefix(i))
                break
            }
            let inner = base.hasPrefix(outer) ? String(base.dropFirst(outer.count)) : ""
            return "\(module).\(plain(inner.isEmpty ? base : outer))<\(args.joined(separator: ", "))>\(inner)"
        case .array(let e):
            return "Swift.Array<\(qualifiedName(e))>"
        case .optional(let e):
            return "Swift.Optional<\(qualifiedName(e))>"
        case .dict(let k, let v):
            return "Swift.Dictionary<\(qualifiedName(k)), \(qualifiedName(v))>"
        case .tuple(_, let ts):
            var parts: [String] = []
            for x in ts {
                parts.append(qualifiedName(x))
            }
            return "(\(parts.joined(separator: ", ")))"
        default:
            return "Swift." + display(t)
        }
    }

    // The types in the slots of a struct's, class's or tuple's objects.
    func slotTypes(_ t: Ty) -> [Ty] {
        switch t {
        case .tuple(_, let ts):
            return ts
        case .optional(let inner):
            return [inner]
        case .named(let n):
            var out: [Ty] = []
            for f in info(n).fields {
                // An `unowned` reference is not counted.
                out.append(ownership(n, f.name) == "unowned" ? .int : f.ty!)
            }
            return out
        default:
            return []
        }
    }

    func parameters(_ types: [String]) -> [Int] {
        var out: [Int] = []
        for _ in types {
            out.append(fresh())
        }
        return out
    }

    func free(_ p: Int, _ size: Int) {
        _ = callRaw("rt:_tsFree", [p, int(size)], [])
    }

    func releaseSlots(_ p: Int, _ from: Int, _ types: [Ty]) {
        for k in 0..<types.count where isCounted(types[k]) {
            release(load(types[k], p, from + 8 * k))
        }
    }

    func lowerHelper(_ h: Helper) throws {
        let name = "$\(h.kind):\(display(h.ty))"
        switch h.kind {
        case "destroy":
            begin(name)
            let p = fresh()
            try destroy(p, h.ty)
            terminate("return")
            finish(["Int"], [])
        case "destroyAny", "destroyCell":
            begin(name)
            let p = fresh()
            releaseSlots(p, 16, [h.ty])
            free(p, 24)
            terminate("return")
            finish(["Int"], [])
        case "destroyClosure":
            begin(name)
            let p = fresh()
            let types = slotTypes(h.ty)
            releaseSlots(p, 24, types)
            free(p, 24 + 8 * types.count)
            terminate("return")
            finish(["Int"], [])
        case "own":
            copy(name, h.ty)
        case "copy":
            copyObject(name, h.ty)
        case "new":
            makeObject(name, h.ty)
        case "defaults", "setup":
            try setUp(name, h.kind, h.ty)
        case "equal":
            begin(name)
            let a = Val(id: fresh(), ty: h.ty)
            let b = Val(id: fresh(), ty: h.ty)
            try equality(a, b)
            finish([irType(h.ty), irType(h.ty)], ["Bool"])
        case "hash":
            begin(name)
            let v = Val(id: fresh(), ty: h.ty)
            let r = try hashValue(v)
            terminate("return %\(r)")
            finish([irType(h.ty)], ["Int"])
        case "show", "showNested":
            begin(name)
            let buffer = fresh()
            let v = Val(id: fresh(), ty: h.ty)
            let r = try showValue(buffer, v, h.kind == "showNested")
            terminate("return %\(r)")
            finish(["Int", irType(h.ty)], ["Int"])
        case "raw", "fromRaw":
            try rawValue(name, h)
        default:
            throw missing(h.kind)
        }
    }

    // Releases what the object `p` holds, and its memory.
    func destroy(_ p: Int, _ t: Ty) throws {
        switch t {
        case .array(let elem):
            _ = callRaw("$destroyArray", [p, int(isCounted(elem) ? 1 : 0), int(stride(elem))], [])
            return
        case .function:
            free(p, 24)
            return
        case .named(let n):
            let i = info(n)
            if i.isEnum {
                let tag = op("Int", "load [%\(p) + 16]")
                var ends: [Edge] = []
                for k in 0..<i.cases.count where !i.cases[k].payload.isEmpty {
                    let no = branch(binary("Bool", "eq", tag, int(2 + k)))
                    releaseSlots(p, 24, i.cases[k].payload)
                    free(p, 24 + 8 * i.cases[k].payload.count)
                    ends.append(edge())
                    resume(no)
                }
                _ = join(ends + [edge()], 0)
                return
            }
            if i.isClass {
                _ = callRaw("$clearWeak", [p], [])
            }
            var ends: [String] = []
            var from: String? = n
            while let o = from {
                if c.bodies[o + ".deinit deinit()"] != nil {
                    ends.append(need(o + ".deinit deinit()"))
                }
                from = info(o).superclass
            }
            if !i.isClass {
                for e in ends {
                    _ = callRaw(e, [p], [])
                }
            } else if !ends.isEmpty {
                // Its reference count meanwhile: what they retain they must
                // release again. One that is left would be to freed memory.
                let ending = int(274_877_906_944)
                store(p, 0, ending)
                for e in ends {
                    _ = callRaw(e, [p], [])
                }
                // The weak ones that they made: nobody can use one after this.
                _ = callRaw("$clearWeak", [p], [])
                let left = branch(binary("Bool", "eq", op("Int", "load [%\(p)]"), ending))
                store(p, 0, int(1_099_511_627_776))
                let fine = edge()
                resume(left)
                trap("Object of class \(display(t)) deallocated with non-zero retain count")
                _ = join([fine], 0)
            }
        default:
            break
        }
        let types = slotTypes(t)
        releaseSlots(p, start(t), types)
        free(p, start(t) + 8 * types.count)
    }

    // A function that gives an object that only the caller holds, for one
    // that is to be changed.
    func copy(_ name: String, _ t: Ty) {
        begin(name)
        let p = fresh()
        if case .named(let n) = t, info(n).noncopyable {
            terminate("return %\(p)")
            finish(["Int"], ["Int"])
            return
        }
        let count = callRaw("$references", [p], ["Int"])[0]
        let shared = branch(binary("Bool", "eq", count, int(1)))
        terminate("return %\(p)")
        resume(shared)
        terminate("return %\(callRaw(helper("copy", t), [p], ["Int"])[0])")
        finish(["Int"], ["Int"])
    }

    // The part of it that copies.
    func copyObject(_ name: String, _ t: Ty) {
        begin(name)
        let p = fresh()
        var slots: [Int] = []
        for (k, x) in slotTypes(t).enumerated() {
            slots.append(own(Val(id: load(x, p, 16 + 8 * k), ty: x)).id)
        }
        let r = object(helper("destroy", t), slots)
        release(p)
        terminate("return %\(r)")
        finish(["Int"], ["Int"])
    }

    // A function that makes an object of class `t`, before its initializer
    // runs.
    func makeObject(_ name: String, _ t: Ty) {
        begin(name)
        var slots = [int(0)]
        guard case .named(let n) = t else {
            return
        }
        if start(t) > 24 {
            slots.append(int(0))
        }
        for field in info(n).fields {
            if let inner = optionalInner(field.ty!), !field.weak {
                slots.append(int(nilBits(inner)))
            } else {
                slots.append(zero(field.ty!))
            }
        }
        let p = object(helper("destroy", t), slots)
        terminate("return %\(p)")
        finish([], ["Int"])
    }

    // A function that gives the properties of a new object that class `t`
    // declares their default values; "setup" is an `init()` that does
    // nothing else.
    func setUp(_ name: String, _ kind: String, _ t: Ty) throws {
        guard case .named(let n) = t else {
            return
        }
        enterContext(n, [:])
        begin(name)
        let p = fresh()
        if kind == "setup" {
            _ = callRaw(helper("defaults", t), [p], [])
            if let s = info(n).superclass {
                initialize(s, p)
            }
        } else {
            for d in c.typeMembers[n]?.fields ?? [] where d.defaultValue != nil {
                let v = try defaultValue(n, fieldNamed(info(n), d.name)!)
                storeProperty(p, n, d.name, v)
            }
        }
        terminate("return")
        finish(["Int"], [])
    }

    // Stores `v` (owned) in a property of the class instance `p` without
    // releasing what is there; gives what is stored.
    func storeProperty(_ p: Int, _ n: String, _ field: String, _ v: Val) {
        var x = v.id
        switch ownership(n, field) {
        case "weak":
            x = callRaw("$weakBox", [v.id], ["Int"])[0]
            store(p, offset(n, field), x)
            release(v.id)
        case "unowned":
            store(p, offset(n, field), x)
            release(v.id)
        default:
            store(p, offset(n, field), x)
        }
    }

    // Returns whether two values are equal.
    func equality(_ a: Val, _ b: Val) throws {
        var no: [Edge] = []
        switch a.ty {
        case .optional(let inner):
            let some = isSome(a)
            let empty = branch(some)
            no.append(branch(isSome(b)))
            let r = try equal(payload(a), payload(b))
            terminate("return %\(r)")
            resume(empty)
            let other = isSome(b)
            let r2 = op("Bool", "not %\(other)")
            terminate("return %\(r2)")
            _ = inner
        case .named(let n) where info(n).isEnum:
            let ta = tag(a)
            let tb = tag(b)
            no.append(branch(binary("Bool", "eq", ta, tb)))
            let cases = info(n).cases
            for k in 0..<cases.count where !cases[k].payload.isEmpty {
                let next = branch(binary("Bool", "eq", ta, int(2 + k)))
                no += try sameSlots(a, b, payloadStart(n, cases[k].name), cases[k].payload)
                terminate("return %\(op("Bool", "const true"))")
                resume(next)
            }
            terminate("return %\(op("Bool", "const true"))")
        case .named(let n) where info(n).isClass:
            terminate("return %\(binary("Bool", "eq", a.id, b.id))")
        case .named, .tuple:
            no += try sameSlots(a, b, 16, slotTypes(a.ty))
            terminate("return %\(op("Bool", "const true"))")
        default:
            throw missing("comparing '\(display(a.ty))' values")
        }
        if !no.isEmpty {
            _ = join(no, 0)
            terminate("return %\(op("Bool", "const false"))")
        }
    }

    // Whether the slot `k` of a value of the type `t` stores a `lazy`
    // property, which does not count when values are compared.
    func isLazySlot(_ t: Ty, _ k: Int) -> Bool {
        if case .named(let n) = t, !info(n).isEnum {
            return info(n).fields[k].name.hasPrefix(lazyPrefix)
        }
        return false
    }

    func sameSlots(_ a: Val, _ b: Val, _ from: Int, _ types: [Ty]) throws -> [Edge] {
        var no: [Edge] = []
        for k in 0..<types.count where !isLazySlot(a.ty, k) {
            let x = Val(id: load(types[k], a.id, from + 8 * k), ty: types[k])
            let y = Val(id: load(types[k], b.id, from + 8 * k), ty: types[k])
            no.append(branch(try equal(x, y)))
        }
        return no
    }

    func hashValue(_ v: Val) throws -> Int {
        switch v.ty {
        case .bool:
            let no = branch(v.id)
            let yes = edge(int(1))
            resume(no)
            let r = join([yes, edge(int(0))], 0, "Int")
            return callRaw("rt:_tsMix", [r], ["Int"])[0]
        case .double:
            // 0.0 and -0.0 are equal.
            let x = binary("Double", "add", v.id, op("Double", "const 0.0"))
            return callRaw("rt:_tsMix", [op("Int", "bitcast %\(x)")], ["Int"])[0]
        case .sized("Float"):
            return try hashValue(convertNumber(v, .double, false))
        case .optional:
            let none = branch(isSome(v))
            let some = edge(try hash(payload(v)))
            resume(none)
            return join([some, edge(int(0))], 0, "Int")
        case .named(let n) where info(n).isEnum:
            let tag = tag(v)
            var ends: [Edge] = []
            let cases = info(n).cases
            for k in 0..<cases.count where !cases[k].payload.isEmpty {
                let next = branch(binary("Bool", "eq", tag, int(2 + k)))
                ends.append(edge(try combined(v, payloadStart(n, cases[k].name), cases[k].payload, tag)))
                resume(next)
            }
            ends.append(edge(callRaw("rt:_tsMix", [tag], ["Int"])[0]))
            return join(ends, 0, "Int")
        case .named, .tuple:
            return try combined(v, 16, slotTypes(v.ty), int(0))
        default:
            throw missing("hashing '\(display(v.ty))' values")
        }
    }

    func combined(_ v: Val, _ from: Int, _ types: [Ty], _ first: Int) throws -> Int {
        var h = first
        for k in 0..<types.count where !isLazySlot(v.ty, k) {
            let x = Val(id: load(types[k], v.id, from + 8 * k), ty: types[k])
            h = callRaw("rt:_tsHashCombine", [h, try hash(x)], ["Int"])[0]
        }
        return h
    }

    // `label: value` for each slot, separated by commas.
    func showSlots(_ buffer: Int, _ v: Val, _ from: Int, _ labels: [String], _ types: [Ty]) throws -> Int {
        var out = buffer
        for k in 0..<types.count {
            let prefix = (k == 0 ? "" : ", ") + (labels[k].isEmpty ? "" : labels[k] + ": ")
            if !prefix.isEmpty {
                out = append(out, text(prefix))
            }
            out = try show(out, Val(id: load(types[k], v.id, from + 8 * k), ty: types[k]), true)
        }
        return out
    }

    // How the description of a library type shows inside another value,
    // where Swift prints its `debugDescription`: "quoted", as the argument
    // of a name, or "" (as anywhere else).
    func nestedDescription(_ n: String) -> String {
        if !c.isLibraryType(n) {
            return ""
        }
        switch c.genericBase(n) {
        case "Set":
            return "Set"
        case "ArraySlice":
            return "ArraySlice"
        case "Range":
            return "Range"
        case "ClosedRange":
            return "ClosedRange"
        case "Unicode.Scalar":
            return "quoted"
        default:
            return ""
        }
    }

    func showValue(_ buffer: Int, _ v: Val, _ nested: Bool) throws -> Int {
        switch v.ty {
        case .bool:
            let no = branch(v.id)
            let yes = edge(text("true"))
            resume(no)
            return append(buffer, join([yes, edge(text("false"))], 0, "Int"))
        case .optional:
            let none = branch(isSome(v))
            var s = append(buffer, text("Optional("))
            s = try show(s, payload(v), true)
            let some = edge(append(s, text(")")))
            resume(none)
            return join([some, edge(append(buffer, text("nil")))], 0, "Int")
        case .tuple(let labels, let ts):
            let s = append(buffer, text("("))
            return append(try showSlots(s, v, 16, labels, ts), text(")"))
        case .existential:
            let kind = nested ? "showNested" : "show"
            return callRaw(dispatcher(kind, v.ty, Sig(name: "", labels: [], params: [], ret: .void)), [v.id, buffer], ["Int"])[
                0]
        case .named(let n):
            let i = info(n)
            if nested, let t = c.metatypeOf(v.ty) {
                return append(buffer, text(qualifiedName(t)))
            }
            let plain = c.conformsTo(n, "CustomStringConvertible")
            let debug = c.conformsTo(n, "CustomDebugStringConvertible")
            if plain || debug {
                let usesDebug = debug && (nested || !plain)
                let s = try property(v, n, usesDebug ? "debugDescription" : "description", .string)
                let kind = nested && !usesDebug ? nestedDescription(n) : ""
                var r = buffer
                if kind == "quoted" {
                    r = callRaw("rt:_tsStrAppendEscaped", [r, s.id], ["Int"])[0]
                } else if kind == "" {
                    r = append(r, s.id)
                } else {
                    r = append(append(append(r, text(kind + "(")), s.id), text(")"))
                }
                drop(s)
                return r
            }
            if i.isClass {
                return callRaw(
                    dispatcher("className", v.ty, Sig(name: "", labels: [], params: [], ret: .void)), [v.id, buffer], ["Int"])[
                    0]
            }
            let name = nested ? qualifiedName(v.ty) : plain(unqualified(n))
            if !i.isEnum {
                var labels: [String] = []
                for f in i.fields {
                    labels.append(plain(f.name))
                }
                let s = append(buffer, text(name + "("))
                return append(try showSlots(s, v, 16, labels, slotTypes(v.ty)), text(")"))
            }
            let tag = tag(v)
            var ends: [Edge] = []
            for k in 0..<i.cases.count {
                let next = branch(binary("Bool", "eq", tag, int(2 + k)))
                let x = i.cases[k]
                var s = append(buffer, text((nested ? name + "." : "") + x.name))
                if !x.payload.isEmpty {
                    // (A tuple alone has its own parentheses.)
                    var alone = false
                    if x.payload.count == 1 && x.labels[0].isEmpty {
                        switch x.payload[0] {
                        case .tuple, .void: alone = true
                        default: break
                        }
                    }
                    s = append(s, text(alone ? "" : "("))
                    s = append(try showSlots(s, v, payloadStart(n, x.name), x.labels, x.payload), text(alone ? "" : ")"))
                }
                ends.append(edge(s))
                resume(next)
            }
            ends.append(edge(buffer))
            return join(ends, 0, "Int")
        case .pointer(let of, _):
            let at = same(of, .void) ? v.id : toC(v.id)
            var s = append(buffer, text("0x"))
            for k in 0..<16 {
                let high = binary("Int", "mshr", at, int(60 - 4 * k))
                let digit = binary("Int", "bitand", high, int(15))
                // 39 more from `a` on.
                let letter = binary("Int", "mshr", binary("Int", "wadd", digit, int(6)), int(4))
                let all = binary("Int", "wadd", binary("Int", "wadd", digit, int(48)), binary("Int", "wmul", letter, int(39)))
                s = callRaw("rt:_tsStrAppendByte", [s, op("UInt8", "truncate %\(all)")], ["Int"])[0]
            }
            return s
        default:
            throw missing("printing '\(display(v.ty))' values")
        }
    }

    // `x.rawValue` and `E(rawValue: x)`.
    func rawValue(_ name: String, _ h: Helper) throws {
        guard case .named(let n) = h.ty, let raws = c.rawValues[n], let t = info(n).rawType else {
            throw missing("raw values")
        }
        begin(name)
        let v = Val(id: fresh(), ty: t)
        for k in 0..<raws.count {
            let s = String(raws[k].dropFirst(1))
            let raw = same(t, .string) ? text(s) : op(irType(t), "const " + s)
            if h.kind == "raw" {
                let next = branch(binary("Bool", "eq", v.id, int(2 + k)))
                terminate("return %\(raw)")
                resume(next)
            } else {
                let next = branch(try equal(v, Val(id: raw, ty: t)))
                let made = int(2 + k)
                terminate("return %\(flat ? make(.optional(h.ty), [made]) : made)")
                resume(next)
            }
        }
        if h.kind == "raw" {
            terminate("return %\(zero(t))")
            finish(["Int"], [irType(t)])
            return
        }
        terminate("return %\(flat ? nilValue(h.ty).id : int(0))")
        finish([irType(t)], [flat ? irType(.optional(h.ty)) : "Int"])
    }

    // ---- picking by type -------------------------------------------------

    // The function that does `kind` for `sig` on a value of type `ty`
    // whose own type only the object tells.
    func dispatcher(_ kind: String, _ ty: Ty, _ sig: Sig) -> String {
        var name = "$\(kind):\(display(ty)).\(sig.name)(\(labelsText(sig.labels)))"
        // (There may be others that differ in their types.)
        if kind == "method" || !sig.params.isEmpty {
            name += "(\(sig.params.map { display($0) }.joined(separator: ", "))) -> \(display(sig.ret))"
        }
        if asked[name] == nil {
            asked[name] = true
            dispatchers.append(Dispatcher(name: name, kind: kind, ty: ty, sig: sig))
        }
        return name
    }

    // The function that tells whether an object is a `t`.
    func typeTest(_ t: Ty) -> String {
        return dispatcher("is", t, Sig(name: "", labels: [], params: [], ret: .bool))
    }

    // The types an object with static type `d.ty` can have, as far as the
    // program makes any.
    func dynamicTypes(_ t: Ty) -> [String] {
        var out: [String] = []
        for (n, i) in c.structs {
            let me = c.selfTypeOf(n)
            if asked["$\(isWrapped(me) ? "destroyAny" : "destroy"):" + display(me)] == nil {
                continue
            }
            switch t {
            case .existential:
                if c.erasable(me, t) {
                    out.append(n)
                }
            case .named(let m):
                if n == m || (i.isClass && c.isSubclass(n, m)) {
                    out.append(n)
                }
            default:
                if same(me, t) {
                    out.append(n)
                }
            }
        }
        return out
    }

    func lowerDispatcher(_ d: Dispatcher) throws {
        begin(d.name)
        let p = fresh()
        var types = ["Int"]
        var args: [Int] = []
        for t in d.sig.params {
            types.append(irType(t))
            args.append(fresh())
        }
        // (Final values of `inout` parameters follow the result.)
        var finals: [Ty] = []
        for k in 0..<d.sig.inouts.count where d.sig.inouts[k] {
            finals.append(d.sig.params[k])
        }
        var results = resultTypes(d.sig.ret, finals)
        let shows = d.kind.hasPrefix("show") || d.kind == "className"
        if shows {
            types.append("Int")
            args.append(fresh())
            results = ["Int"]
        }
        var kind = -1
        if d.kind == "is" {
            // `nil` is no object.
            let no = branch(binary("Bool", "ge", p, int(4096)))
            let yes = edge()
            resume(no)
            terminate("return %\(op("Bool", "const false"))")
            resume(yes)
        }
        kind = op("Int", "load [%\(p) + 8]")
        for n in dynamicTypes(d.ty) {
            let t = c.selfTypeOf(n)
            let i = info(n)
            let kinds = self.address(helper(isWrapped(t) ? "destroyAny" : "destroy", t))
            let next = branch(binary("Bool", "eq", kind, kinds))
            var v = Val(id: p, ty: t)
            if isWrapped(t) && d.kind != "is" {
                v.id = load(t, p, 16)
            }
            switch d.kind {
            case "is":
                terminate("return %\(op("Bool", "const true"))")
            case "castFails":
                terminate("trap \(irString("Fatal error: Could not cast value of type '\(qualifiedName(t))' to '\(d.sig.name)'"))")
            case "className":
                terminate("return %\(append(args[0], text(qualifiedName(t))))")
            case "show", "showNested":
                terminate("return %\(try show(args[0], v, d.kind == "showNested"))")
            default:
                try c.lateWitness(d.sig.name, t)
                if let symbol = c.openedWitness(d.sig.name, t) {
                    let r = callRaw(need(symbol), [v.id], results)[0]
                    terminate("return %\(r)")
                    resume(next)
                    continue
                }
                if d.kind == "method" {
                    outsideCall(n, d.sig)
                } else if isActor(n) {
                    leaky[n] = true
                }
                if let s = memberSig(n, d.kind, d.sig), !s.symbol.isEmpty {
                    let r = callRaw(need(s.symbol), [v.id] + args, results)
                    var out = r
                    if r.count > finals.count {
                        out[0] = own(coerced(Val(id: r[0], ty: s.ret, owned: true), d.sig.ret)).id
                    }
                    terminate(out.isEmpty ? "return" : "return \(list(out))")
                } else if fieldNamed(i, d.sig.name) != nil || d.sig.name == "rawValue" {
                    let x = own(coerced(try property(v, n, d.sig.name, d.sig.ret), d.sig.ret))
                    terminate("return %\(x.id)")
                } else if d.sig.name == "description" && extendableName(t) != nil {
                    terminate("return %\(own(try member(held(v), d.sig.name, .string)).id)")
                }
            }
            terminate("unreachable")
            resume(next)
        }
        if d.kind == "is" {
            terminate("return %\(op("Bool", "const false"))")
        }
        terminate("unreachable")
        finish(types, results)
    }

    func coerced(_ v: Val, _ t: Ty) -> Val {
        if let r = try? coerce(v, t) {
            return r
        }
        return v
    }
}
