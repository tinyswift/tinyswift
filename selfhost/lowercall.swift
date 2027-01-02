// Lowers calls, and the places that assignments and `inout` arguments
// change, to tinyIR (see lower.swift).

// Where a value is stored: a variable, or part of one.
struct Place {
    var root: Root
    var steps: [Step] = []
    var ty: Ty
    // What must stay alive while it is used.
    var holds: [Val] = []

    // The type of what is in C memory.
    var holder: Ty {
        if let first = steps.first {
            switch first {
            case .force(let t):
                return .optional(t)
            case .computed(_, _, _, _, let holder):
                return holder
            default:
                break
            }
        }
        return ty
    }
}

enum Root {
    case local(Int)
    case global(String)
    // A reference to an object, or a pointer.
    case value(Val)
    // C memory, and an offset.
    case memory(Int, Int)
    // A computed static property or global variable: its getter and setter.
    // (or those of a static subscript, with its arguments).
    case shared(Sig, Sig, [Val])
    // What a key path leads to: the call that reads it, the variable it is
    // read into, and the call that writes it back.
    indirect case path(Expr, String, Expr)
}

enum Step {
    // A slot of a struct or tuple, or of an object.
    case field(Int, Ty)
    // One of an object also has its class and name.
    case objectField(Int, Ty, String, String)
    // A `weak` or `unowned` property, by its class and name.
    case reference(String, String)
    // An array's element (the array's and element's types).
    case element(Int, Ty)
    // A dictionary's value for a key: `Value?`, or `Value` given one to
    // use where there is none.
    case key(Val, Ty, Ty)
    case keyDefault(Val, Val, Ty, Ty)
    // The value in an optional.
    case force(Ty)
    // A computed property or subscript of a type.
    case computed(Sig, Sig, [Val], String, Ty)
}

// Where a place's value is while it is used.
enum Slot {
    case local(Int)
    case global(String)
    case memory(Int, Int)
    // A slot of the value there, of a type (see flatten.swift).
    indirect case part(Slot, Int, Ty)
    // C memory (see lowerpointers.swift).
    case foreign(Int, Int, Ty)
    // In `Lower.temps`, to be stored back.
    case temp(Int)
}

// What storing a value back takes, in the slot of what holds it.
enum Writeback {
    // The dictionary's, the key, their types, and the value in
    // `Lower.temps`.
    case key(Slot, Val, Ty, Ty, Int)
    case setter(Slot, Sig, [Val], String, Int)
    case sharedSetter(Sig, [Val], Int)
    // (And the global variables that are not needed then.)
    case path(Expr, [String])
}

struct Opened {
    var slot: Slot
    var back: [Writeback] = []
}

extension Lower {
    // ---- places ----------------------------------------------------------

    func readSlot(_ s: Slot, _ t: Ty) -> Val {
        switch s {
        case .local(let uid):
            return read(uid)
        case .global(let n):
            return Val(id: op(irType(t), "load \(irName(n))"), ty: t, risk: 2)
        case .memory(let p, let offset):
            return Val(id: load(t, p, offset), ty: t, risk: 2)
        case .part(let whole, let offset, let holder):
            return Val(id: load(t, readSlot(whole, holder).id, offset), ty: t, risk: 1)
        case .foreign(let p, let offset, _):
            // A struct is a copy, which whoever changes the slot lets go of.
            return loadC(t, p, offset)
        case .temp(let k):
            return Val(id: temps[k], ty: t, risk: 1)
        }
    }

    // Replaces a slot's value, without releasing the old one.
    func writeSlot(_ s: Slot, _ v: Int) {
        switch s {
        case .local(let uid):
            write(uid, v)
        case .global(let n):
            emit("store \(irName(n)), %\(v)")
        case .memory(let p, let offset):
            store(p, offset, v)
        case .part(let whole, let offset, let holder):
            let old = readSlot(whole, holder).id
            writeSlot(whole, op(irType(holder), "flat.with %\(old) \(offset):%\(v)"))
        case .foreign(let p, let offset, let t):
            storeC(t, p, offset, v)
            if isCounted(t) {
                release(v)
            }
        case .temp(let k):
            temps[k] = v
        }
    }

    // Where `e` is. Its indices are worked out, and nothing has changed yet.
    func place(_ e0: Expr) throws -> Place {
        let around = c.enter(e0)
        defer { c.access.place = around }
        var e = c.hasNested ? c.qualifyNested(e0) : e0
        e = c.intended(e)
        if !c.implicitNames.isEmpty {
            e = c.withForced(e)
        }
        e = c.withDynamicMember(e)
        if c.functionSubscripts, let call = c.subscriptCall(e), let p = try functionPlace(e, call) {
            return p
        }
        if let p = try openedPlace(e) {
            return p
        }
        if let found = c.staticComputed(e), let get = info(found.0).staticGetters.first(where: { $0.name == found.1 }),
            let set = info(found.0).staticMethods.first(where: { $0.name == staticSetter + found.1 })
        {
            return Place(root: .shared(get, set, []), ty: get.ret)
        }
        switch e.kind {
        case .paren(let x):
            return try place(x)
        case .selfRef:
            let uid = localNamed("self")!
            return Place(root: .local(uid), ty: locals[uid].ty)
        case .name(let n):
            if let uid = localNamed(n) {
                return Place(root: .local(uid), ty: locals[uid].ty)
            }
            if case .selfField = c.lookup(n) {
                return try place(.member(.selfRef, n))
            }
            let t = try typeOf(e, nil)
            if let g = try globalNamed(n) {
                usesGlobal(g.name, g.mutable, t)
                return Place(root: .global(g.name), ty: t)
            }
        case .checked(let i):
            return try place(c.checkedSources[i])
        case .force(let x):
            var p = try place(x)
            guard let inner = optionalInner(p.ty) else {
                throw missing("this place")
            }
            p.steps.append(.force(inner))
            p.ty = inner
            return p
        case .bind(let x):
            return try boundPlace(x)
        case .field(let base, let k):
            let t = try typeOf(e, nil)
            var p = try place(base)
            if case .memory(let at, let offset) = p.root, p.steps.isEmpty {
                return Place(root: .memory(at, offset + cLayout(p.ty).offsets[k]), ty: t)
            }
            p.steps.append(.field(16 + 8 * k, p.ty))
            p.ty = t
            return p
        case .member(let base, let field):
            if case .name("super") = base.kind {
                return try place(.member(.selfRef, field))
            }
            if let named = typeNamed(base) {
                let o = c.staticHolder(named, field)
                let t = try typeOf(e, nil)
                usesGlobal(o + "." + field, c.structs[o]!.statics[field]?.mutable ?? true, t)
                return Place(root: .global(try staticGlobal(o, field)), ty: t)
            }
            return try memberPlace(base, field)
        case .subscriptDefault(let base, let key, let other):
            var p = try place(base)
            guard case .dict(let k, let v) = p.ty else {
                throw missing("this place")
            }
            let x = own(try value(key, k, after: p.holds))
            let y = own(try value(other, v, after: p.holds + [x]))
            p.steps.append(.keyDefault(x, y, k, v))
            p.holds.append(x)
            p.ty = v
            return p
        case .subscriptExpr(let base, let index):
            return try subscriptPlace(e, base, index)
        default:
            break
        }
        // A value that is changed and forgotten, such as a library call's
        // copy.
        let v = own(try lower(e, nil))
        return Place(root: .local(local("", v, true)), ty: v.ty)
    }

    // `x?` in `x?.append(1)`: leaves the optional chain if `x` is nil.
    func boundPlace(_ x: Expr) throws -> Place {
        if !hasCall(x) {
            // Reading it twice makes no difference, and copies nothing.
            let v = borrowed(try lower(x, nil))
            f.chains[f.chains.count - 1].append(branch(isSome(v)))
            return try place(.force(x))
        }
        var p = try place(x)
        guard let inner = optionalInner(p.ty) else {
            throw missing("this place")
        }
        let o = try open(p, p.steps.count)
        let has = isSome(readSlot(o.slot, p.ty))
        try close(o)
        let none = branch(has)
        let go = edge()
        resume(none)
        releaseHeld(p)
        f.chains[f.chains.count - 1].append(edge())
        resume(go)
        p.steps.append(.force(inner))
        p.ty = inner
        return p
    }

    func memberPlace(_ base: Expr, _ field: String) throws -> Place {
        let bt = try typeOf(base, nil)
        switch bt {
        case .pointer:
            return try pointee(base, nil)
        case .string, .character, .bool, .int, .double, .sized, .array, .dict, .optional:
            guard let get = try c.extensionGetter(bt, field), let n = c.extendedName(bt) else {
                throw missing("this place")
            }
            var p = try place(base)
            let set = info(n).setters.first(where: { $0.name == get.name }) ?? get
            p.steps.append(.computed(get, set, [], n, bt))
            p.ty = get.ret
            return p
        case .tuple(let labels, let ts):
            let k = labels.firstIndex(of: field)!
            var p = try place(base)
            if case .memory(let at, let offset) = p.root, p.steps.isEmpty {
                return Place(root: .memory(at, offset + cLayout(bt).offsets[k]), ty: ts[k])
            }
            p.steps.append(.field(16 + 8 * k, bt))
            p.ty = ts[k]
            return p
        case .named(let n):
            let isClass = info(n).isClass
            let getter = c.getterNamed(n, field, on: base)
            var set = getter
            if getter != nil {
                set = info(n).setters.first(where: { $0.name == field }) ?? getter
            }
            var p: Place
            if isClass || (set != nil && c.setsElsewhere(n, set!)) {
                let v = own(try lower(base, nil))
                p = Place(root: .value(v), ty: bt, holds: [v])
                if isActor(n) {
                    if isSelf(v) {
                        f.usesState = true
                    } else {
                        // Changed from outside.
                        leaky[n] = true
                    }
                }
            } else {
                p = try place(base)
            }
            if let g = getter, let set {
                p.steps.append(.computed(g, set, [], n, bt))
                p.ty = g.ret
                return p
            }
            guard let x = fieldNamed(info(n), field), let t = x.ty else {
                throw missing("this place")
            }
            if isClass && !holdsTask(n) && c.functionsIn(t, []) {
                f.needsMain = true
            }
            if case .memory(let at, let offset) = p.root, p.steps.isEmpty {
                let k = (self.offset(n, field) - 16) / 8
                return Place(root: .memory(at, offset + cLayout(bt).offsets[k]), ty: t)
            }
            if !ownership(n, field).isEmpty {
                p.steps.append(.reference(n, field))
                p.ty = t
                return p
            }
            p.steps.append(isClass ? .objectField(offset(n, field), t, n, field) : .field(offset(n, field), bt))
            p.ty = t
            return p
        default:
            throw missing("this place")
        }
    }

    // The place `e`, which means the call `call` of a subscript that is a
    // function; nil if that cannot be set.
    func functionPlace(_ e: Expr, _ call: Expr) throws -> Place? {
        guard c.settableSubscript(e) == true, case .call(.method(let base, _), let args) = call.kind else {
            return nil
        }
        let t = try typeOf(call, nil)
        guard let record = c.lastCall, let get = record.sig else {
            throw missing("this subscript")
        }
        let new = Arg(label: "newValue", value: c.checked(t, e))
        _ = try typeOf(.call(.method(base, subscriptSetter), args + [new]), nil)
        guard let set = c.lastCall?.sig else {
            throw missing("this subscript")
        }
        var p: Place
        let isStatic = c.subscriptedType(base) != nil
        let bt = try isStatic ? Ty.void : typeOf(base, nil)
        if isStatic {
            p = Place(root: .shared(get, set, []), ty: t)
        } else if let n = c.memberOwner(bt), info(n).isClass {
            let v = own(try lower(base, nil))
            p = Place(root: .value(v), ty: bt, holds: [v])
        } else {
            p = try place(base)
        }
        var vals: [Val] = []
        for k in 0..<record.args.count {
            let v = own(try value(record.args[k].value, get.params[k], after: p.holds))
            vals.append(v)
            p.holds.append(v)
        }
        if isStatic {
            p.root = .shared(get, set, vals)
        } else {
            p.steps.append(.computed(get, set, vals, c.memberOwner(bt)!, bt))
        }
        p.ty = t
        return p
    }

    // The place `base[keyPath: k]`: a variable that is written back.
    func keyPathPlace(_ base0: Expr, _ k: Expr) throws -> Place {
        let of = c.pathFamily(try typeOf(k, nil))?.0 ?? ""
        let number = "\(globals.count)_\(locals.count)"
        let base = try withPartsHeld(base0, number)
        var path = k
        if case .name = k.kind {
        } else {
            path = Expr.name("$path\(number)").placed(like: k)
            try declare("$path\(number)", own(try lower(k, nil)), false)
        }
        let held = "$held\(number)"
        let read = Expr.call(.method(path, "__read"), [unlabeled(base)])
        let root = of == writablePath ? Expr.inOut(base) : base
        let write = Expr.call(.method(path, "__write"), [unlabeled(root), unlabeled(.name(held))])
        return Place(root: .path(read, held, write), ty: try typeOf(read, nil))
    }

    // `e` with names for what is worked out once.
    func withPartsHeld(_ e: Expr, _ number: String) throws -> Expr {
        var parts: [Expr] = []
        let held = changingParts(e) { x in
            if !hasCall(x) {
                return x
            }
            parts.append(x)
            return Expr.name("$part\(number)_\(parts.count)").placed(like: x)
        }
        for i in 0..<parts.count {
            try declare("$part\(number)_\(i + 1)", own(try lower(parts[i], nil)), false)
        }
        return held
    }

    // The place `e0`, a property or subscript of an `any P` that can be set:
    // a variable that is written back.
    func openedPlace(_ e0: Expr) throws -> Place? {
        guard try c.openedPlace(e0) != nil else {
            return nil
        }
        let number = "\(globals.count)_\(locals.count)"
        let e = try withPartsHeld(e0, number)
        let held = "$held\(number)"
        guard let write = try c.setOpened(e, "=", Expr.name(held).placed(like: e)) else {
            throw missing("this place")
        }
        return Place(root: .path(e, held, write), ty: try typeOf(e, nil))
    }

    func subscriptPlace(_ e: Expr, _ base: Expr, _ index: Expr) throws -> Place {
        if let k = pathIndex(index) {
            let plain = c.withPlainPath(e)
            if case .subscriptExpr(_, let i) = plain.kind, pathIndex(i) != nil {
                return try keyPathPlace(base, k)
            }
            return try place(plain)
        }
        c.lastSubscript = nil
        let t = try typeOf(e, nil)
        let user = c.lastSubscript
        let bt = try typeOf(base, nil)
        if let n = c.memberOwner(bt), let r = user, let get = r.sig {
            var set = get
            for s in info(n).setters where s.name == get.name && s.params.count == get.params.count + 1 {
                if sameTypes(Array(s.params[..<get.params.count]), get.params)
                    && Array(s.labels[..<get.params.count]) == get.labels
                {
                    set = s
                }
            }
            var p: Place
            if c.setsElsewhere(n, set) {
                let v = own(try lower(base, nil))
                p = Place(root: .value(v), ty: bt, holds: [v])
            } else {
                p = try place(base)
            }
            var vals: [Val] = []
            for k in 0..<r.args.count {
                let v = own(try value(r.args[k].value, get.params[k], after: p.holds))
                vals.append(v)
                p.holds.append(v)
            }
            p.steps.append(.computed(get, set, vals, n, bt))
            p.ty = t
            return p
        }
        if case .pointer = bt {
            return try pointee(base, index)
        }
        var p = try place(base)
        switch bt {
        case .array:
            let i = try value(index, .int, after: p.holds)
            p.steps.append(.element(i.id, bt))
        case .dict(let k, let v):
            let x = own(try value(index, k, after: p.holds))
            p.steps.append(.key(x, k, v))
            p.holds.append(x)
        default:
            throw missing("this place")
        }
        p.ty = t
        return p
    }

    // The slot of the place's value, making what holds it unique on the way
    // there. The value may be moved out until `close`.
    func open(_ p: Place, _ count: Int) throws -> Opened {
        var o: Opened
        var object = -1
        switch p.root {
        case .local(let uid):
            o = Opened(slot: .local(uid))
        case .global(let n):
            o = Opened(slot: .global(n))
        case .memory(let at, let offset):
            // Its other steps are part of the offset, but for a setter or `!`.
            o = Opened(slot: .foreign(at, offset, p.holder))
        case .shared(let get, let set, let args):
            temps.append(callRaw(need(get.symbol), args.map { $0.id }, [irType(get.ret)])[0])
            o = Opened(slot: .temp(temps.count - 1))
            o.back.append(.sharedSetter(set, args, temps.count - 1))
        case .path(let read, let held, let write):
            try declare(held, own(try lower(read, nil)), true)
            if let uid = localNamed(held) {
                o = Opened(slot: .local(uid))
                o.back.append(.path(write, []))
            } else {
                // At the top level it is a global variable.
                o = Opened(slot: .global(held))
                o.back.append(.path(write, [held]))
            }
        case .value(let v):
            object = v.id
            temps.append(v.id)
            o = Opened(slot: .temp(temps.count - 1))
        }
        for i in 0..<count {
            switch p.steps[i] {
            case .field(let offset, let holder) where flat:
                o.slot = .part(o.slot, offset, holder)
            case .field(let offset, let holder):
                let old = readSlot(o.slot, holder)
                let unique = callRaw(helper("own", holder), [handOver(old.id, holder)], ["Int"])[0]
                writeSlot(o.slot, unique)
                o.slot = .memory(unique, offset)
            case .objectField(let offset, _, _, _):
                o.slot = .memory(object, offset)
            case .reference:
                throw missing("this use of a weak or unowned property")
            case .element(let index, let array):
                let old = readSlot(o.slot, array)
                let unique = unique(old.id, array)
                writeSlot(o.slot, unique)
                o.slot = .memory(at(unique, index, arrayElem(array)!), 32)
            case .key(let key, let k, let v):
                let old = readSlot(o.slot, .dict(k, v))
                let r = try libraryRaw("__dictTake", [k, v], [old.id, key.id])
                writeSlot(o.slot, r[1])
                temps.append(r[0])
                o.back.append(.key(o.slot, key, k, v, temps.count - 1))
                o.slot = .temp(temps.count - 1)
            case .keyDefault(let key, let other, let k, let v):
                let old = readSlot(o.slot, .dict(k, v))
                let r = try libraryRaw("__dictPlace", [k, v], [old.id, key.id, other.id])
                drop(other)
                writeSlot(o.slot, r[1])
                o.slot = .memory(r[0], 32)
            case .force(let inner):
                let old = readSlot(o.slot, .optional(inner))
                check(isSome(old), "Unexpectedly found nil while unwrapping an Optional value")
                if flat {
                    o.slot = .part(o.slot, 16, .optional(inner))
                } else if isBoxed(inner) {
                    let unique = callRaw(helper("own", .optional(inner)), [handOver(old.id, .optional(inner))], ["Int"])[0]
                    writeSlot(o.slot, unique)
                    o.slot = .memory(unique, 16)
                }
            case .computed(let get, let set, let args, let n, let whole):
                let holder = readSlot(o.slot, whole)
                // A `mutating get` gives the value back too.
                let changes = get.isMutating && !info(n).isClass
                var ids = [changes ? handOver(holder.id, holder.ty) : holder.id]
                for a in args {
                    ids.append(a.id)
                }
                let results = changes ? [irType(get.ret), irType(holder.ty)] : [irType(get.ret)]
                let rs = callRaw(method(get, get.kind == "normal" ? "normal" : "getter", n), ids, results)
                let r = rs[0]
                if changes {
                    writeSlot(o.slot, rs[1])
                }
                if case .foreign = o.slot {
                    drop(holder)
                }
                temps.append(r)
                o.back.append(.setter(o.slot, set, args, n, temps.count - 1))
                o.slot = .temp(temps.count - 1)
            }
        }
        return o
    }

    // Stores what had to be moved out of its place back.
    func close(_ o: Opened) throws {
        for b in o.back.reversed() {
            switch b {
            case .key(let slot, let key, let k, let v, let temp):
                let x = Val(id: temps[temp], ty: .optional(v), owned: true)
                let old = readSlot(slot, .dict(k, v))
                writeSlot(slot, try libraryRaw("__dictSet", [k, v], [old.id, key.id, x.id])[0])
                drop(x)
            case .setter(let slot, let set, let args, let n, let temp):
                try callSetter(slot, set, args, n, Val(id: temps[temp], ty: set.params.last ?? .void, owned: true))
            case .sharedSetter(let set, let args, let temp):
                _ = callRaw(need(set.symbol), args.map { $0.id } + [temps[temp]], [])
                drop(Val(id: temps[temp], ty: set.params.last!, owned: true))
            case .path(let write, let names):
                drop(try lower(write, nil))
                for n in names {
                    let t = c.scopes[0][n]!.ty
                    if isCounted(t) {
                        release(readSlot(.global(n), t).id)
                    }
                }
            }
        }
    }

    func callSetter(_ slot: Slot, _ set: Sig, _ args: [Val], _ n: String, _ v: Val) throws {
        let holder = readSlot(slot, c.selfTypeOf(n))
        let elsewhere = c.setsElsewhere(n, set)
        var ids = [elsewhere ? holder.id : handOver(holder.id, holder.ty)]
        for a in args {
            ids.append(a.id)
        }
        ids.append(v.id)
        let target = method(set, set.kind == "normal" ? "normal" : "setter", n)
        if elsewhere {
            _ = callRaw(target, ids, [])
        } else {
            writeSlot(slot, callRaw(target, ids, [irType(holder.ty)])[0])
        }
        drop(v)
    }

    func releaseHeld(_ p: Place) {
        for v in p.holds {
            drop(v)
        }
    }

    // Stores `v` (owned) in the place.
    func assign(_ p: Place, _ v: Val) throws {
        used(storage(p), true)
        if let last = p.steps.last {
            switch last {
            case .key(let key, let k, let x):
                let o = try open(p, p.steps.count - 1)
                let old = readSlot(o.slot, .dict(k, x))
                writeSlot(o.slot, try libraryRaw("__dictSet", [k, x], [old.id, key.id, v.id])[0])
                drop(v)
                try close(o)
                releaseHeld(p)
                return
            case .reference(let n, let field):
                if case .value(let object) = p.root {
                    let old = load(.int, object.id, offset(n, field))
                    storeProperty(object.id, n, field, v)
                    if ownership(n, field) == "weak" {
                        release(old)
                    }
                }
                releaseHeld(p)
                return
            case .computed(_, let set, let args, let n, _):
                let o = try open(p, p.steps.count - 1)
                try callSetter(o.slot, set, args, n, v)
                try close(o)
                releaseHeld(p)
                return
            default:
                break
            }
        }
        let o = try open(p, p.steps.count)
        let old = readSlot(o.slot, p.ty)
        writeSlot(o.slot, v.id)
        try close(o)
        if isCounted(p.ty) {
            release(old.id)
        }
        releaseHeld(p)
    }

    // An array that nothing else holds, ...
    func unique(_ a: Int, _ t: Ty) -> Int {
        return callRaw("$unique", ownArray(a, t), ["Int"])[0]
    }

    // ... with room for one more item.
    func reserve(_ a: Int, _ t: Ty) -> Int {
        return callRaw("$reserve", ownArray(a, t), ["Int"])[0]
    }

    func ownArray(_ a: Int, _ t: Ty) -> [Int] {
        let elem = arrayElem(t)!
        let kind = address(helper("destroy", t))
        return [handOver(a, t), int(isCounted(elem) ? 1 : 0), kind, int(stride(elem))]
    }

    // ---- calls -----------------------------------------------------------

    // Calls `target` for `sig`: on `recv`, or on `place`, which it changes.
    // `recv` is released.
    func invoke(
        _ target: String, _ recv: Val?, _ place: Place?, _ sig: Sig, _ args: [Arg], _ result: Ty? = nil,
        _ made: Val? = nil
    ) throws -> Val {
        // Whether nothing the call changes, and no other argument, can change
        // what an argument is part of.
        var simple = place == nil
        for a in args {
            var x = a.value
            if case .inOut(let inner) = x.kind {
                x = inner
                simple = false
            }
            simple = simple && isSimple(x)
        }
        var ids: [Int] = []
        var done: [Val] = []
        var places: [(Place, Int)] = []
        let mark = f.pending.count
        if let r = recv {
            if sig.consumingSelf {
                let v = wait(own(r))
                ids.append(handOver(v.id, v.ty))
            } else {
                let v = wait(r.risk == 2 || !simple ? hold(r) : r)
                ids.append(v.id)
                done.append(v)
            }
        }
        if let p = place {
            f.pending += p.holds
            places.append((p, ids.count))
            ids.append(-1)
        }
        for k in 0..<args.count {
            if case .inOut(let x) = args[k].value.kind {
                let implicit = optionalInner(sig.params[k]) == nil && c.isImplicit(x)
                let p = try self.place(implicit ? .force(x) : x)
                f.pending += p.holds
                places.append((p, ids.count))
                ids.append(-1)
                continue
            }
            if case .closure = args[k].value.kind {
                passing = k < sig.escaping.count && !sig.escaping[k]
            }
            var v = try value(args[k].value, sig.params[k])
            if k < sig.owned.count && sig.owned[k] {
                // The function releases it.
                v = wait(own(v))
                ids.append(handOver(v.id, v.ty))
                continue
            }
            if v.risk == 2 || !simple {
                v = hold(v)
            }
            ids.append(wait(v).id)
            done.append(v)
        }
        forget(mark)
        var lasting: [(Storage, Bool)] = []
        for (p, _) in places {
            if let s = storage(p) {
                lasting.append((s, true))
            }
        }
        for v in done {
            if let s = v.storage {
                lasting.append((s, false))
            }
        }
        var spanHold: Hold? = nil
        if f.declaresSpan, sig.name == "__tsMutableSpan", let first = lasting.first {
            // The span uses it until its last use.
            spanHold = hold(first.0, true)
            lasting = []
        }
        beginSite(lasting)
        var opened: [Opened] = []
        var finals: [Ty] = []
        for (p, k) in places {
            if sig.isAsync && isShared(p) {
                for s in p.steps {
                    if case .keyDefault(_, let other, _, _) = s, other.owned, isCounted(other.ty) {
                        // Opening the place, which happens twice, releases it.
                        retain(other.id)
                    }
                }
            }
            let o = try open(p, p.steps.count)
            if sig.isAsync && isShared(p) {
                // Other tasks may use the variable meanwhile: they find the
                // value it had.
                ids[k] = handOver(own(readSlot(o.slot, p.ty)).id, p.ty)
                try close(o)
            } else {
                ids[k] = handOver(readSlot(o.slot, p.ty).id, p.ty)
            }
            opened.append(o)
            finals.append(p.ty)
        }
        let ret = result ?? sig.ret
        calls(target.hasPrefix("call_indirect") ? "*" : String(target.dropFirst(5)))
        var results = callText("\(target)(\(list(ids)))", resultTypes(ret, finals))
        endSite()
        if let h = spanHold {
            keepHeld(h)
        }
        var r = voidVal
        if case .void = ret {
        } else {
            r = Val(id: results.removeFirst(), ty: ret, owned: true)
        }
        let copied = places.map { sig.isAsync && isShared($0.0) }
        for k in 0..<places.count where !copied[k] {
            writeSlot(opened[k].slot, results[k])
        }
        for k in (0..<places.count).reversed() where !copied[k] {
            try close(opened[k])
        }
        for k in 0..<places.count {
            if copied[k] {
                try assign(places[k].0, Val(id: results[k], ty: finals[k], owned: true))
            } else {
                releaseHeld(places[k].0)
            }
        }
        for v in done.reversed() {
            drop(v)
        }
        if sig.throwsType != nil {
            var new = made
            if r.id >= 0 && isNamed(sig.name, "init") {
                new = r
            }
            try checkError(new)
        }
        return r
    }

    // Whether other tasks can get at `p`, whose value can be copied out and
    // stored back later.
    func isShared(_ p: Place) -> Bool {
        if storage(p) == nil || c.isNoncopyable(p.ty) {
            return false
        }
        for s in p.steps {
            switch s {
            case .computed, .reference:
                return false
            default:
                break
            }
        }
        return true
    }

    func callClosure(_ v: Val, _ args: [Arg]) throws -> Val {
        guard case .function(let ps, let ret, let effects) = v.ty else {
            throw missing("this call")
        }
        let (params, inouts) = splitInouts(ps)
        var sig = Sig(name: "", labels: [], params: params, ret: ret)
        sig.inouts = inouts
        sig.isAsync = effects.hasPrefix("async")
        if throwsIn(effects) {
            sig.throwsType = anyError
        }
        let fv = hold(v)
        let code = flat ? fv.id : op("Int", "load [%\(fv.id) + 16]")
        return try invoke("call_indirect %\(code)", fv, nil, sig, args)
    }

    // The call of `callee`, which `record` resolves, of type `t`.
    func call(_ written: Callee, _ args: [Arg], _ record: CallRecord?, _ t: Ty, _ expected: Ty?) throws -> Val
    {
        let callee = c.constructed(written, args)
        if let r = record, let sig = r.sig {
            return try callSig(callee, r, sig, t)
        }
        if let v = try startTask(callee, args, t) {
            return v
        }
        if c.isPointer(optionalInner(t) ?? t), let v = try pointerCall(callee, args, t) {
            return v
        }
        switch callee {
        case .name(let n):
            if c.isVariable(n) {
                return try callClosure(lower(.name(n), nil), args)
            }
            if case .named(let s) = t, c.structs[n] != nil || c.genericStructs[n] != nil || n == "Self" {
                return try memberwise(s, record?.args ?? args)
            }
            let made = n == "Self" ? c.selfType ?? c.staticCtx ?? n : n
            if c.structs[made] != nil && c.builtinSelf(made) == nil {
                return try fromRaw(t, args)
            }
            // `Self(...)` in an extension of a built-in type.
            return try builtin(made, args, t, expected)
        case .method(let recv, let m):
            if case .name("Bool") = recv.kind, m == "random", args.isEmpty, !c.isVariable("Bool") {
                return try library("__tsRandomBool", [])
            }
            if let o = typeNamed(recv) {
                if m == "init" {
                    if case .named = t {
                        return try memberwise(o, record?.args ?? args)
                    }
                    return try fromRaw(t, args)
                }
                return try enumCase(t, m, args)
            }
            return try builtinMethod(recv, m, args, t)
        case .implicit(let m):
            if let inner = optionalInner(t) {
                return try coerce(value(args[0].value, inner), t)
            }
            if case .named(let n) = t, caseNamed(info(n), m) == nil {
                return try memberwise(n, record?.args ?? args)
            }
            return try enumCase(t, m, args)
        case .type:
            switch t {
            case .dict:
                return Val(id: int(0), ty: t)
            case .array:
                return try arrayInit(args, t)
            case .named(let n):
                return try memberwise(n, record?.args ?? args)
            default:
                return try fromRaw(t, args)
            }
        case .value(let x):
            return try callClosure(lower(x, nil), args)
        }
    }

    // ---- tasks -----------------------------------------------------------

    // The library's calls of the runtime for tasks, src/coro.rs.
    func taskCall(_ sig: Sig, _ args: [Arg]) throws -> Val? {
        let names = [
            "__tsCoSpawn": "ts_co_spawn", "__tsCoYield": "ts_co_yield", "__tsCoSleep": "ts_co_sleep",
            "__tsCoCurrent": "ts_co_current", "__tsCoSelf": "ts_co_current", "__tsCoParkFor": "ts_co_park_for",
            "__tsCoPark": "ts_co_park", "__tsCoLock": "ts_co_lock", "__tsCoUnlock": "ts_co_unlock",
            "__tsCoWake": "ts_co_wake", "__tsMutexLock": "ts_par_mutex_lock#p.",
            "__tsMutexUnlock": "ts_par_mutex_unlock#p.", "__tsActorEnter": "ts_co_actor_enter#p.",
            "__tsActorLeave": "ts_co_actor_leave#p..", "__tsRandomShared": "ts_par_random",
        ]
        guard let name = names[sig.name], parallel || sig.name != "__tsRandomShared" else {
            return nil
        }
        var vals: [Val] = []
        var ids: [Int] = []
        for k in 0..<args.count {
            let v = try hold(value(args[k].value, sig.params[k]))
            vals.append(v)
            ids.append(v.id)
        }
        if sig.name.hasPrefix("__tsMutex"), case .named(let n) = vals[0].ty {
            ids[0] = binary("Int", "wadd", ids[0], int(offset(n, "__lock")))
        } else if sig.name.hasPrefix("__tsActor") {
            ids[0] = binary("Int", "wadd", ids[0], int(actorLock))
        } else if sig.name == "__tsCoSpawn" {
            // The task may use what the caller is changing: it then starts
            // later.
            calls("*")
            ids.insert(address(need(try libraryFunc("__tsCoEntry", []).symbol)), at: 0)
        }
        let r = switchCall("c:" + name, ids, resultTypes(sig.ret, []))
        for v in vals {
            drop(v)
        }
        if sig.name == "__tsCoSelf" {
            // (Not a new reference.)
            return own(Val(id: r[0], ty: sig.ret))
        }
        return r.isEmpty ? voidVal : Val(id: r[0], ty: sig.ret)
    }

    // `m.withLock { v in ... }`, of type `t`, on a mutex of class `n`:
    //
    //     __tsWithLock(m) { $mutex in
    //         var v = (the value, taken out of $mutex)
    //         defer { $mutex.__value = v }
    //         ...
    //     }
    func withLock(_ mutex: Expr, _ n: String, _ x: Closure, _ t: Ty) throws -> Val {
        let sig = try libraryFunc("__tsWithLock", [fieldNamed(info(n), "__value")!.ty!, t])
        let name = x.implicitParams ? "$0" : x.params[0].name
        let inside = Expr.member(.name("$mutex"), "__value")
        var rest = x.body
        if rest.count == 1, case .expr(let e) = rest[0].kind {
            if case .void = t {
            } else {
                rest = [Stmt(kind: .returnStmt(e), at: rest[0].at)]
            }
        }
        var body = x
        body.implicitParams = false
        body.params = [Param(name: "$mutex", type: nil)]
        if name != "_" {
            let taken = Expr.call(.name("__tsTakeValue"), [unlabeled(.inOut(inside))])
            rest = [
                Stmt(kind: .varDecl(true, name, nil, taken)),
                Stmt(kind: .deferStmt([Stmt(kind: .assign(inside, "=", .name(name)))])),
                Stmt(kind: .block(rest)),
            ]
        }
        body.body = rest
        return try invoke(
            "call " + irName(need(sig.symbol)), nil, nil, sig, [unlabeled(mutex), unlabeled(.closure(body))])
    }

    // Calls a function of that runtime. If other tasks may run meanwhile,
    // the accesses in progress (`ACCESSES` in src/ir/rt.rs) are put aside:
    // each task has its own.
    func switchCall(_ name: String, _ args: [Int], _ types: [String]) -> [Int] {
        let quiet = ["c:ts_co_lock", "c:ts_co_unlock", "c:ts_co_wake", "c:ts_co_actor_leave#p.."]
        if !name.hasPrefix("c:ts_co_") || quiet.contains(name) {
            return callRaw(name, args, types)
        }
        let at = threadSlot(accessSlot)
        let mine = op("Int", "load [%\(at)]")
        emit("store [%\(at)], %\(int(0))")
        let r = callRaw(name, name == "c:ts_co_spawn" ? args + [mine] : args, types)
        emit("store [%\(at)], %\(mine)")
        return r
    }

    // `Task { ... }` and `Task.detached { ... }`, of the library type `t`.
    func startTask(_ callee: Callee, _ args: [Arg], _ t: Ty) throws -> Val? {
        let of = c.taskArguments(callee) ?? []
        var isTask = !of.isEmpty
        switch callee {
        case .name("Task"):
            isTask = !c.userTask && !c.isVariable("Task")
        case .method(let recv, "detached"):
            if case .name("Task") = recv.kind {
                isTask = !c.userTask && !c.isVariable("Task")
            }
        default:
            break
        }
        guard isTask, case .named(let n) = t, let last = args.last, case .closure(let x) = last.value.kind else {
            return nil
        }
        let base = c.genericBase(n)
        let names = [
            "Task": "__tsTask", "__VoidTask": "__tsVoidTask", "__ThrowingTask": "__tsThrowingTask",
            "__ThrowingVoidTask": "__tsThrowingVoidTask",
        ]
        var types: [Ty] = []
        if let s = c.typeMembers[n]?.params["Success"] {
            types.append(s)
        }
        let sig = try libraryFunc(names[base]!, types)
        let body = c.taskBody(x, of)
        var moves = false
        if case .method = callee {
            moves = mayMove(x)
            let start = try libraryFunc("__tsDetached" + names[base]!.dropFirst(4), types)
            return try invoke(
                "call " + irName(need(start.symbol)), nil, nil, start,
                [Arg(label: "__parallel", value: .bool(moves)), unlabeled(.closure(body))])
        } else {
            nextTask = .stays
        }
        return try invoke(
            "call " + irName(need(sig.symbol)), nil, nil, sig, [unlabeled(.closure(body)), unlabeled(.bool(moves))])
    }

    func callSig(_ callee: Callee, _ r: CallRecord, _ sig: Sig, _ t: Ty) throws -> Val {
        if !sig.unique.isEmpty {
            guard let uid = localFuncs[sig.unique] else {
                throw missing("this local function")
            }
            return try invoke("call " + irName(localNames[sig.unique]!), read(uid), nil, sig, r.args)
        }
        if sig.symbol.isEmpty {
            if isNamed(sig.name, "init"), case .named(let n) = t {
                return newObject(n)
            }
            if isNamed(sig.name, "init"), case .void = t {
                // `super.init()` of a class without initializers, or
                // `self.init()` in one with only `convenience` ones.
                if isOwnInit(callee) {
                    _ = callRaw(helper("setup", .named(c.selfType!)), [raw(localNamed("self")!)], [])
                    return voidVal
                }
                initialize(info(c.selfType!).superclass!, raw(localNamed("self")!))
                return voidVal
            }
            if case .method(let recv, _) = callee {
                let v = try lower(recv, nil)
                if case .existential = v.ty {
                    return try invoke("call " + irName(dispatcher("method", v.ty, sig)), v, nil, sig, r.args)
                }
            }
            return try lower(.call(.name(sig.name), withoutLabels(r.args)), nil)
        }
        let b = c.bodies[sig.symbol]!
        let d = b.decl
        if let symbol = d.externC, symbol.hasPrefix("ts_co_") {
            // Part of the runtime for tasks, such as waiting for a socket.
            var ids: [Int] = []
            for k in 0..<r.args.count {
                ids.append(try value(r.args[k].value, sig.params[k]).id)
            }
            let results = switchCall("c:" + symbol, ids, resultTypes(sig.ret, []))
            return results.isEmpty ? voidVal : Val(id: results[0], ty: sig.ret)
        }
        if let symbol = d.externC {
            return try invoke("call " + (try cFunction(symbol, sig)), nil, nil, sig, r.args)
        }
        guard let owner = b.owner else {
            if let v = try intrinsic(sig, r.args, t) {
                return v
            }
            return try invoke("call " + irName(need(sig.symbol)), nil, nil, sig, flagTask(r.args, sig))
        }
        if d.kind == "static" {
            return try invoke("call " + irName(need(sig.symbol)), nil, nil, sig, r.args)
        }
        var isSuper = false
        var recv = Expr.selfRef
        if case .method(let x, _) = callee {
            recv = x
            if case .name("super") = x.kind, !c.isVariable("super") {
                isSuper = true
                recv = .selfRef
            } else if d.kind == "init" && isOwnInit(callee) {
                isSuper = true
            }
        }
        if d.kind == "init" {
            outsideCall(owner, sig)
            let target = "call " + irName(need(sig.symbol))
            if isSuper {
                if isOwnInit(callee) {
                    // It may be inherited.
                    var from = c.selfType!
                    while from != owner {
                        _ = callRaw(helper("defaults", .named(from)), [raw(localNamed("self")!)], [])
                        from = info(from).superclass!
                    }
                }
                return try invoke(target, read(localNamed("self")!), nil, sig, r.args, .void)
            }
            guard let n = c.memberOwner(t) else {
                throw missing("this initializer")
            }
            if info(n).isClass {
                let v = Val(id: callRaw(helper("new", t), [], ["Int"])[0], ty: t, owned: true)
                var borrowed = v
                borrowed.owned = false
                // Subclasses that inherit the initializer.
                var from = n
                while from != owner {
                    _ = callRaw(helper("defaults", .named(from)), [v.id], [])
                    from = info(from).superclass!
                }
                _ = try invoke(target, borrowed, nil, sig, r.args, .void, v)
                return v
            }
            return try invoke(target, nil, nil, sig, r.args, t)
        }
        if !info(owner).isClass && sig.isMutating {
            let p = try place(recv)
            return try invoke("call " + irName(need(sig.symbol)), nil, p, sig, flagTask(r.args, sig))
        }
        let v = isSuper ? read(localNamed("self")!) : try lower(recv, nil)
        var target = need(sig.symbol)
        if !isSuper, case .named(let n) = v.ty {
            target = method(sig, "method", n)
        }
        if !isSelf(v) {
            outsideCall(owner, sig)
        }
        return try invoke("call " + irName(target), v, nil, sig, flagTask(r.args, sig))
    }

    // `C()` for a class without initializers.
    func newObject(_ n: String) -> Val {
        let p = callRaw(helper("new", .named(n)), [], ["Int"])[0]
        initialize(n, p)
        return Val(id: p, ty: .named(n), owned: true)
    }

    // `S(x: 1, y: 2)` for a struct without an initializer.
    func memberwise(_ n: String, _ args: [Arg]) throws -> Val {
        let i = info(n)
        let t = Ty.named(n)
        if i.isClass {
            return newObject(n)
        }
        if i.isEnum {
            throw missing("this initializer")
        }
        var slots: [Int] = []
        var next = 0
        let mark = f.pending.count
        for f in i.fields {
            if next < args.count && args[next].label == f.name && (f.mutable || !f.hasDefault) {
                slots.append(wait(own(try value(args[next].value, f.ty!))).id)
                next += 1
            } else {
                slots.append(wait(try defaultValue(n, f)).id)
            }
        }
        forget(mark)
        return Val(id: make(t, slots), ty: t, owned: true)
    }

    // `E(rawValue: x)`
    func fromRaw(_ t: Ty, _ args: [Arg]) throws -> Val {
        guard let inner = optionalInner(t), case .named(let n) = inner, let raw = info(n).rawType else {
            throw missing("this initializer")
        }
        let v = try value(args[0].value, raw)
        let r = callRaw(helper("fromRaw", inner), [v.id], [flat ? irType(t) : "Int"])[0]
        drop(v)
        return Val(id: r, ty: t)
    }

    func enumCase(_ t: Ty, _ name: String, _ args: [Arg]) throws -> Val {
        guard case .named(let n) = t, let k = caseNamed(info(n), name), let args = k.filled(args) else {
            throw missing("this enum case")
        }
        var slots = [int(2 + caseIndex(n, name))]
        let mark = f.pending.count
        for i in 0..<args.count {
            slots.append(wait(own(try value(args[i].value, k.payload[i]))).id)
        }
        forget(mark)
        return Val(id: make(t, slots, payloadStart(n, name)), ty: t, owned: true)
    }

    func arrayInit(_ args: [Arg], _ t: Ty) throws -> Val {
        if args.isEmpty {
            return Val(id: int(0), ty: t)
        }
        if args.count == 1 {
            return try value(args[0].value, t)
        }
        let x = hold(try value(args[0].value, arrayElem(t)!))
        let n = try value(args[1].value, .int)
        return try library("__arrRepeating", [x, n], t)
    }

    // The library functions that are single instructions, and those of the
    // runtime library (whose names start with `_ts`).
    func intrinsic(_ sig: Sig, _ args: [Arg], _ t: Ty) throws -> Val? {
        if sig.name == "_tsDoubleBits" || sig.name == "_tsDoubleFromBits" {
            let v = try value(args[0].value, sig.params[0])
            return Val(id: op(irType(t), "bitcast %\(v.id)"), ty: t)
        }
        if sig.name.hasPrefix("_ts") {
            var vals: [Val] = []
            for k in 0..<args.count {
                vals.append(hold(try value(args[k].value, sig.params[k])))
            }
            var ids: [Int] = []
            for v in vals {
                ids.append(v.id)
            }
            var types: [Ty] = [t]
            var pair = false
            if case .tuple(_, let ts) = t {
                types = ts
                pair = true
            } else if case .void = t {
                types = []
            }
            let r = callRaw("rt:" + sig.name, ids, resultTypes(.void, types))
            for v in vals {
                drop(v)
            }
            if pair {
                return Val(id: make(t, r), ty: t, owned: true)
            }
            return r.isEmpty ? voidVal : Val(id: r[0], ty: t, owned: true)
        }
        if let v = try taskCall(sig, args) {
            return v
        }
        if sig.name.hasPrefix("__tsVolatile") {
            // C functions that the C back end defines; the others have no
            // physical addresses.
            if !registers {
                let place = c.access.place
                throw CheckError(
                    message: "memory-mapped registers need the C back end (--backend=c)", at: place.at, end: place.end)
            }
            let address = try value(args[0].value, sig.params[0]).id
            if args.count == 1 {
                return Val(id: callRaw("c:ts_volatile_load_" + irType(t), [address], [irType(t)])[0], ty: t)
            }
            let v = try value(args[1].value, sig.params[1])
            _ = callRaw("c:ts_volatile_store_" + irType(v.ty), [address, v.id], [])
            return voidVal
        }
        if !sig.name.hasPrefix("__ir") {
            return nil
        }
        switch sig.name {
        case "__irTake":
            guard case .inOut(let x) = args[0].value.kind else {
                return nil
            }
            let p = try place(x)
            used(storage(p), true)
            let o = try open(p, p.steps.count)
            let v = readSlot(o.slot, p.ty)
            writeSlot(o.slot, zero(p.ty))
            try close(o)
            releaseHeld(p)
            return Val(id: v.id, ty: t, owned: true)
        case "__irAppendByte", "__irRepairUTF8", "__irDropLast":
            guard case .inOut(let x) = args[0].value.kind else {
                return nil
            }
            let p = try place(x)
            used(storage(p), true)
            let o = try open(p, p.steps.count)
            let v = readSlot(o.slot, p.ty)
            if sig.name == "__irAppendByte" {
                let b = try value(args[1].value, .sized("UInt8"))
                writeSlot(o.slot, callRaw("rt:_tsStrAppendByte", [v.id, b.id], ["Int"])[0])
            } else if sig.name == "__irRepairUTF8" {
                writeSlot(o.slot, callRaw("rt:_tsStrRepairUTF8", [v.id], ["Int"])[0])
            } else if let elem = arrayElem(p.ty) {
                let a = unique(v.id, p.ty)
                let last = binary("Int", "wsub", op("Int", "load [%\(a) + 16]"), int(1))
                let gone = Val(id: load(elem, element(a, last, elem), 32), ty: elem, owned: true)
                store(a, 16, last)
                writeSlot(o.slot, a)
                drop(gone)
            }
            try close(o)
            releaseHeld(p)
            return voidVal
        case "__irPlace", "__irRoom":
            guard case .inOut(let x) = args[0].value.kind else {
                return nil
            }
            let p = try place(x)
            used(storage(p), true)
            let o = try open(p, p.steps.count)
            var a = readSlot(o.slot, p.ty).id
            if sig.name == "__irRoom" {
                let n = try value(args[1].value, .int)
                let array = ownArray(a, p.ty)
                a = callRaw("$room", [array[0], n.id, array[1], array[2], array[3]], ["Int"])[0]
            } else {
                a = unique(a, p.ty)
            }
            writeSlot(o.slot, a)
            try close(o)
            releaseHeld(p)
            if sig.name == "__irRoom" {
                return voidVal
            }
            return Val(id: at(a, try value(args[1].value, .int).id, arrayElem(p.ty)!), ty: .int)
        case "__irNow":
            guard case .bool(let wall) = args[0].value.kind else {
                return nil
            }
            return Val(id: op("Int", "now \(wall ? 0 : 1)"), ty: .int)
        default:
            break
        }
        var vals: [Val] = []
        for k in 0..<args.count {
            vals.append(try value(args[k].value, sig.params[k]))
        }
        let a = vals[0]
        switch sig.name {
        case "__irCast":
            return Val(id: a.id, ty: t, owned: a.owned, risk: a.risk)
        case "__irSetShared":
            // Other references to the array see the change.
            let at = at(a.id, vals[1].id, vals[2].ty)
            let old = load(vals[2].ty, at, 32)
            store(at, 32, own(vals[2]).id)
            if isCounted(vals[2].ty) {
                release(old)
            }
            return voidVal
        case "__irIsZero":
            let r = binary("Bool", "eq", a.id, int(0))
            drop(a)
            return Val(id: r, ty: .bool)
        case "__irShow":
            try allocates("creating a string")
            // The string is handed over.
            return Val(id: try show(own(a).id, vals[1], true), ty: .string, owned: true)
        case "__irEqual":
            let r = try equal(a, vals[1])
            drop(a)
            drop(vals[1])
            return Val(id: r, ty: .bool)
        case "__irByte":
            let r = op("UInt8", "load [%\(binary("Int", "wadd", a.id, vals[1].id)) + 32]")
            drop(a)
            return Val(id: r, ty: t)
        case "__irRawLoad":
            let r = load(t, binary("Int", "wadd", a.id, vals[1].id), 32)
            drop(a)
            return Val(id: r, ty: t)
        case "__irRawStore":
            store(binary("Int", "wadd", a.id, vals[1].id), 32, vals[2].id)
            drop(a)
            return voidVal
        case "__irHash":
            let r = try hash(a)
            drop(a)
            return Val(id: r, ty: .int)
        default:
            throw missing(sig.name)
        }
    }

    // ---- functions the compiler provides ---------------------------------

    // `x` for `Int8(x)`, `Double(x)` and the like.
    func convertNumber(_ v: Val, _ t: Ty, _ truncating: Bool) -> Val {
        if same(v.ty, t) {
            return v
        }
        return Val(id: op(irType(t), "\(truncating ? "truncate" : "convert") %\(v.id)"), ty: t)
    }

    // `Int8(clamping: x)`
    func clamp(_ v: Val, _ t: Ty) throws -> Val {
        var x = v
        let depth = f.env.count
        for bound in ["min", "max"] {
            // Compared as what holds both: a negative number is below
            // every unsigned one.
            let limit = numericConstant(t, bound)
            let source = intInfo(x.ty)!
            let range = intInfo(t)!
            if bound == "min" && (!source.1 || (range.1 && range.0 >= source.0)) {
                continue
            }
            if bound == "max" && range.0 - (range.1 ? 1 : 0) >= source.0 - (source.1 ? 1 : 0) {
                continue
            }
            let l = op(irType(x.ty), "const " + limit)
            let inside = branch(binary("Bool", bound == "min" ? "lt" : "gt", x.id, l))
            let end = edge(l)
            resume(inside)
            x.id = join([end, edge(x.id)], depth, irType(x.ty))
        }
        return convertNumber(x, t, true)
    }

    func builtin(_ n: String, _ args: [Arg], _ t: Ty, _ expected: Ty?) throws -> Val {
        if let target = numericByName(n) {
            if args[0].label == "clamping" {
                return try clamp(lower(args[0].value, nil), target)
            }
            let truncating = args[0].label == "truncatingIfNeeded"
            let open = truncating || args[0].label == "bitPattern" || callsMethod(args[0].value)
            var v = try lower(args[0].value, open ? nil : target)
            if c.isPointer(v.ty) {
                // `Int(bitPattern: raw)`
                v.ty = .int
                return convertNumber(v, target, true)
            }
            if case .string = v.ty {
                return try parseNumber(v, target)
            }
            return convertNumber(v, target, truncating)
        }
        switch n {
        case "print":
            return try printCall(args)
        case "Array":
            if args.count != 1 {
                return try arrayInit(args, t)
            }
            let v = try lower(args[0].value, expected)
            if case .string = v.ty {
                return try library("__strCharacters", [v])
            }
            return try coerce(v, t)
        case "String":
            if args[0].label == "repeating" {
                let s = hold(try value(args[0].value, .string))
                let k = try value(args[1].value, .int)
                let r = callRaw("rt:_tsStrRepeat", [s.id, k.id], ["Int"])[0]
                drop(s)
                return Val(id: r, ty: .string, owned: true)
            }
            if args[0].label == "decoding" {
                let v = try lower(args[0].value, .array(.sized("UInt8")))
                return try library(same(v.ty, .named("Data")) ? "__tsStringDecoding" : "__strDecoding", [v])
            }
            let v = try valued(args[0].value, nil)
            switch v.ty {
            case .string, .character:
                return Val(id: v.id, ty: .string, owned: v.owned, risk: v.risk)
            case .array(.character) where args[0].label.isEmpty:
                return try library("__strFromCharacters", [v])
            default:
                break
            }
            try allocates("creating a string")
            let r = try show(int(0), v, false)
            drop(v)
            return Val(id: r, ty: .string, owned: true)
        case "Character":
            let v = try lower(args[0].value, .character)
            if case .named = v.ty {
                try allocates("creating a string")
                let r = try show(int(0), v, false)
                drop(v)
                return Val(id: r, ty: .character, owned: true)
            }
            if case .character = v.ty {
                return v
            }
            if isPlainString(args[0].value) {
                return Val(id: v.id, ty: .character)
            }
            return try library("__strToCharacter", [v])
        case "abs":
            let v = try value(args[0].value, t)
            if case .double = t {
                return Val(id: callRaw("c:fabs", [v.id], ["Double"])[0], ty: t)
            }
            let depth = f.env.count
            let float = isFloat(t)
            // (`0.0 - x` is `0.0` for both zeros.)
            let positive = branch(binary("Bool", float ? "le" : "lt", v.id, zero(t)))
            let negated = edge(
                float ? binary(irType(t), "sub", zero(t), v.id) : op(irType(t), "neg %\(v.id)"))
            resume(positive)
            return Val(id: join([negated, edge(v.id)], depth, irType(t)), ty: t)
        case "min", "max":
            let a = try value(args[0].value, t)
            let b = try value(args[1].value, t)
            let depth = f.env.count
            // The first of two equal numbers for `min`, the second for `max`.
            let other = branch(n == "min" ? binary("Bool", "lt", b.id, a.id) : binary("Bool", "ge", b.id, a.id))
            let second = edge(b.id)
            resume(other)
            return Val(id: join([second, edge(a.id)], depth, irType(t)), ty: t)
        case "precondition":
            let depth = f.env.count
            let no = try test(args[0].value)
            if no.isEmpty {
                return voidVal
            }
            let good = edge()
            _ = join(no, depth)
            if args.count == 2, let s = literalText(args[1].value) {
                trap(with: s.isEmpty ? "Precondition failed" : "Precondition failed: " + s)
            } else if args.count == 2 {
                try trap("Precondition failed: ", saying: args[1].value)
            } else {
                trap(with: "Precondition failed")
            }
            resume(good)
            return voidVal
        case "fatalError":
            if args.count == 1, literalText(args[0].value) == nil {
                try trap("Fatal error: ", saying: args[0].value)
            } else {
                trap(args.count == 1 ? literalText(args[0].value)! : "")
            }
            return voidVal
        default:
            throw missing("'\(n)'")
        }
    }

    func printCall(_ args: [Arg]) throws -> Val {
        var parts: [Val] = []
        var separator = Expr.str([.lit(" ")])
        var end = Val(id: -1, ty: .void)
        for a in args {
            if a.label == "separator" {
                separator = a.value
            } else if a.label == "terminator" {
                end = hold(try value(a.value, .string))
            } else {
                parts.append(hold(try valued(a.value, nil)))
            }
        }
        var line = int(0)
        for k in 0..<parts.count {
            if k > 0 {
                let s = try value(separator, .string)
                line = append(line, s.id)
                drop(s)
            }
            line = try show(line, parts[k], false)
        }
        if end.id < 0 {
            line = append(line, text("\n"))
        } else {
            line = append(line, end.id)
            drop(end)
        }
        if !flat {
            _ = callRaw("rt:_tsWriteString", [line], [])
            release(line)
        }
        for v in parts {
            drop(v)
        }
        return voidVal
    }

    // `Int("42")`
    func parseNumber(_ s: Val, _ t: Ty) throws -> Val {
        var r: [Int] = []
        let v = hold(s)
        if let i = intInfo(t) {
            if i.1 {
                let lo = op("Int", "const " + numericConstant(t, "min"))
                let hi = op("Int", "const " + numericConstant(t, "max"))
                r = callRaw("rt:_tsParseInt", [v.id, lo, hi], ["Bool", "Int"])
            } else {
                let hi = op("UInt64", "const " + numericConstant(t, "max"))
                r = callRaw("rt:_tsParseUInt", [v.id, hi], ["Bool", "UInt64"])
            }
        } else {
            r = callRaw("rt:_tsParseDouble", [v.id], ["Bool", "Double"])
        }
        drop(v)
        let wide: Ty = isFloat(t) ? .double : intInfo(t)!.1 ? .int : .sized("UInt64")
        let depth = f.env.count
        let bad = branch(r[0])
        let x = wrap(convertNumber(Val(id: r[1], ty: wide), t, false))
        let good = edge(x.id)
        resume(bad)
        let none = nilValue(t)
        return Val(id: join([good, edge(none.id)], depth, irType(none.ty)), ty: none.ty, owned: true)
    }

    // Methods of strings, arrays, dictionaries and characters.
    func builtinMethod(_ recv: Expr, _ m: String, _ args: [Arg], _ t: Ty) throws -> Val {
        let rt = try typeOf(recv, nil)
        switch rt {
        case .character:
            let v = hold(try lower(recv, nil))
            let upper = op("Bool", "const \(m == "uppercased")")
            let r = callRaw("rt:_tsStrMapCase", [v.id, upper], ["Int"])[0]
            drop(v)
            return Val(id: r, ty: .string, owned: true)
        case .string:
            return try stringMethod(recv, sourceMember(m), args, t)
        case .array(let elem):
            return try arrayMethod(recv, m, args, elem, rt, t)
        case .pointer:
            return try pointerMethod(recv, m, args, rt, t)
        case .dict(let k, let v):
            let p = try place(recv)
            var name = "__dictRemove"
            var vals: [Val] = []
            if m == "updateValue" {
                name = "__dictUpdate"
                vals = [hold(try value(args[1].value, k, after: p.holds))]
                vals.append(hold(try value(args[0].value, v, after: p.holds + vals)))
            } else if m == "removeValue" {
                vals = [hold(try value(args[0].value, k, after: p.holds))]
            } else {
                try assign(p, Val(id: int(0), ty: rt, owned: true))
                return voidVal
            }
            used(storage(p), true)
            let o = try open(p, p.steps.count)
            var ids = [readSlot(o.slot, rt).id]
            for x in vals {
                ids.append(x.id)
            }
            let r = try libraryRaw(name, [k, v], ids)
            writeSlot(o.slot, r[1])
            try close(o)
            releaseHeld(p)
            for x in vals {
                drop(x)
            }
            return Val(id: r[0], ty: t, owned: true)
        case .named(let n):
            if m == "withLock", c.isInstance(rt, "Mutex"), case .closure(let x) = args[0].value.kind {
                return try withLock(recv, n, x, t)
            }
            return try callClosure(lower(.member(recv, m), nil), args)
        case .int where m == "signum":
            return try library("__intSignum", [lower(recv, nil)])
        case .double where m == "rounded" || m == "squareRoot":
            let v = try lower(recv, nil)
            return Val(id: callRaw(m == "rounded" ? "c:round" : "c:sqrt", [v.id], ["Double"])[0], ty: rt)
        default:
            throw missing("'\(display(rt)).\(m)'")
        }
    }

    func stringMethod(_ recv: Expr, _ m: String, _ args: [Arg], _ t: Ty) throws -> Val {
        switch m {
        case "append":
            let p = try place(recv)
            let v = try value(args[0].value, .string, after: p.holds)
            used(storage(p), true)
            let o = try open(p, p.steps.count)
            writeSlot(o.slot, append(readSlot(o.slot, .string).id, v.id))
            try close(o)
            drop(v)
            releaseHeld(p)
            return voidVal
        case "hasPrefix", "hasSuffix", "contains":
            let names = ["hasPrefix": "HasPrefix", "hasSuffix": "HasSuffix", "contains": "Contains"]
            let s = hold(try lower(recv, nil))
            let given = try lower(args[0].value, .string)
            let x = c.isSubstring(given.ty) ? try coerce(given, .string) : given
            let r = callRaw("rt:_tsStr" + names[m]!, [s.id, x.id], ["Bool"])[0]
            drop(x)
            drop(s)
            return Val(id: r, ty: .bool)
        case "uppercased", "lowercased":
            let s = hold(try lower(recv, nil))
            let r = callRaw("rt:_tsStrMapCase", [s.id, op("Bool", "const \(m == "uppercased")")], ["Int"])[0]
            drop(s)
            return Val(id: r, ty: .string, owned: true)
        case "reversed":
            return try library("__arrReversed", [library("__strCharacters", [lower(recv, nil)])])
        default:
            throw missing("'String.\(m)'")
        }
    }

    func arrayMethod(_ recv: Expr, _ m: String, _ args: [Arg], _ elem: Ty, _ at: Ty, _ t: Ty) throws -> Val {
        var labels = ""
        for a in args {
            labels += a.label + ":"
        }
        if m == "append" {
            // The value may use the array, so it comes first.
            let p = try place(recv)
            if labels == "contentsOf:" {
                let v = hold(try value(args[0].value, at, after: p.holds))
                used(storage(p), true)
                let o = try open(p, p.steps.count)
                writeSlot(o.slot, try libraryRaw("__arrAppendAll", [elem], [readSlot(o.slot, at).id, v.id])[0])
                try close(o)
                drop(v)
            } else {
                let v = own(try value(args[0].value, elem, after: p.holds))
                used(storage(p), true)
                let o = try open(p, p.steps.count)
                let a = reserve(readSlot(o.slot, at).id, at)
                let n = op("Int", "load [%\(a) + 16]")
                store(element(a, n, elem), 32, v.id)
                store(a, 16, binary("Int", "wadd", n, int(1)))
                writeSlot(o.slot, a)
                try close(o)
            }
            releaseHeld(p)
            return voidVal
        }
        // The library's functions, whose first parameter is the array:
        // `inout` for the first group.
        let changing = [
            "insert::at:": "__arrInsert", "remove:at:": "__arrRemove", "removeFirst:": "__arrRemoveFirst",
            "removeLast:": "__arrRemoveLast", "removeAll:": "__arrRemoveAll", "popLast:": "__arrPopLast",
            "swapAt:::": "__arrSwap", "__reserve::": "__arrReserve", "sort:": "__arrSort", "removeAll::": "__tsRemoveAllWhere",
            "removeAll:where:": "__tsRemoveAllWhere", "sort::": "__tsSortBy", "sort:by:": "__tsSortBy",
            "removeFirst::": "__tsArrayRemoveFirstN", "removeLast::": "__tsArrayRemoveLastN",
        ]
        let others = [
            "contains::": "__arrContains", "firstIndex:of:": "__arrFirstIndex", "reversed:": "__arrReversed",
            "sorted:": "__arrSorted", "min:": "__arrMin", "max:": "__arrMax", "joined:": "__arrJoined",
            "joined:separator:": "__arrJoined", "enumerated:": "__arrEnumerated", "map::": "__tsMap",
            "compactMap::": "__tsCompactMap", "filter::": "__tsFilter", "forEach::": "__tsForEach",
            "allSatisfy::": "__tsAllSatisfy", "contains:where:": "__tsContainsWhere", "first:where:": "__tsFirstWhere",
            "first::": "__tsFirstWhere", "firstIndex:where:": "__arrFirstIndexWhere",
            "firstIndex::": "__arrFirstIndexWhere", "sorted:by:": "__tsSortedBy", "sorted::": "__tsSortedBy",
            "reduce:::": "__tsReduce",
        ]
        let key = m + ":" + labels
        var all = args
        for k in 0..<all.count {
            all[k] = unlabeled(all[k].value)
        }
        if let n = changing[key] {
            return try lower(.call(.name(n), [unlabeled(.inOut(recv))] + all), nil)
        }
        guard var n = others[key] else {
            throw missing("'Array.\(m)'")
        }
        if key == "contains::" {
            if case .closure = args[0].value.kind {
                n = "__tsContainsWhere"
            } else if c.isFunction(try typeOf(args[0].value, elem)) {
                n = "__tsContainsWhere"
            }
        }
        let v = try lower(recv, nil)
        if m == "map" || m == "compactMap" || m == "reduce" {
            // The closure's type depends on the result's.
            let sig = try libraryFunc(n, [elem, m == "reduce" ? t : arrayElem(t)!])
            return try invoke("call " + irName(need(sig.symbol)), nil, nil, sig, [unlabeled(held(v))] + all)
        }
        return try lower(.call(.name(n), [unlabeled(held(v))] + all), nil)
    }
}
