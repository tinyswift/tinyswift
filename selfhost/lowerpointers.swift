// Lowers C pointers and calls of C functions to tinyIR (see lower.swift).
//
// A typed pointer is an address in tinyIR's memory; a raw one is C's own
// address, which is another number in the native back ends. What a pointer
// points to is laid out as C lays it out, with typed pointers stored as C's
// addresses. A struct is copied into an object of its own when it is read,
// so storing one in C memory takes it apart and lets go of the object.

// How C lays a type out.
struct CLayout {
    var size: Int
    var align: Int
    // Where the parts of a struct or tuple are.
    var offsets: [Int] = []
}

func isRaw(_ t: Ty) -> Bool {
    if case .pointer(.void, _) = t {
        return true
    }
    return false
}

extension Lower {
    // The parts of a C struct, or of a C array (a tuple).
    func cParts(_ t: Ty) -> [Ty]? {
        switch t {
        case .tuple(_, let ts):
            return ts
        case .named(let n):
            var out: [Ty] = []
            for f in info(n).fields {
                out.append(f.ty!)
            }
            return out
        default:
            return nil
        }
    }

    func cLayout(_ t: Ty) -> CLayout {
        if let parts = cParts(t) {
            var l = CLayout(size: 0, align: 1)
            for p in parts {
                let x = cLayout(p)
                l.size = (l.size + x.align - 1) / x.align * x.align
                l.offsets.append(l.size)
                l.size += x.size
                l.align = l.align > x.align ? l.align : x.align
            }
            l.size = (l.size + l.align - 1) / l.align * l.align
            l.size = l.size > 0 ? l.size : 1
            return l
        }
        var n = 8
        switch t {
        case .bool, .sized("Int8"), .sized("UInt8"):
            n = 1
        case .sized("Int16"), .sized("UInt16"):
            n = 2
        case .sized("Int32"), .sized("UInt32"), .sized("Float"):
            n = 4
        default:
            break
        }
        return CLayout(size: n, align: n)
    }

    // The value of type `t` in C memory.
    func loadC(_ t: Ty, _ p: Int, _ offset: Int) -> Val {
        if let parts = cParts(t) {
            let l = cLayout(t)
            var slots: [Int] = []
            for k in 0..<parts.count {
                slots.append(loadC(parts[k], p, offset + l.offsets[k]).id)
            }
            return Val(id: object(helper("destroy", t), slots), ty: t, owned: true)
        }
        let v = load(t, p, offset)
        return Val(id: isStoredPointer(t) ? fromC(v) : v, ty: t)
    }

    // Stores `v` in C memory. An object is left as it is.
    func storeC(_ t: Ty, _ p: Int, _ offset: Int, _ v: Int) {
        if let parts = cParts(t) {
            let l = cLayout(t)
            for k in 0..<parts.count {
                storeC(parts[k], p, offset + l.offsets[k], load(parts[k], v, 16 + 8 * k))
            }
            return
        }
        store(p, offset, isStoredPointer(t) ? toC(v) : v)
    }

    // Whether values of `t` are typed pointers, or NULL.
    func isStoredPointer(_ t: Ty) -> Bool {
        let inner = optionalInner(t) ?? t
        return c.isPointer(inner) && !isRaw(inner)
    }

    func fromC(_ p: Int) -> Int {
        return callRaw("c:ts_ptr_from_raw", [p], ["Int"])[0]
    }

    func toC(_ p: Int) -> Int {
        return callRaw("c:ts_ptr_to_raw", [p], ["Int"])[0]
    }

    // `p` moved by `n` values of what the pointer type `t` points to.
    func moved(_ t: Ty, _ p: Int, _ n: Int, _ o: String) -> Int {
        guard case .pointer(let to, _) = t else {
            return p
        }
        return binary("Int", o, p, binary("Int", "wmul", n, int(cLayout(to).size)))
    }

    // `UnsafeMutablePointer<T>.allocate(capacity: n)`: a block that starts
    // with its size, 8 bytes before the address.
    func allocate(_ count: Expr, _ t: Ty) throws -> Val {
        guard case .pointer(let to, _) = t else {
            throw missing("this pointer")
        }
        let n = try value(count, .int).id
        check(
            binary("Bool", "ge", n, int(0)), "UnsafeMutablePointer.allocate with negative capacity")
        let bytes = binary("Int", "mul", n, int(cLayout(to).size))
        let total = binary("Int", "add", bytes, int(8))
        let base = callRaw("rt:_tsAlloc", [total], ["Int"])[0]
        store(base, 0, total)
        return Val(id: binary("Int", "wadd", base, int(8)), ty: t)
    }

    // `UnsafePointer(p)`, `OpaquePointer(raw)` and the like.
    func convertPointer(_ x: Expr, _ t: Ty) throws -> Val {
        var v = try lower(x, nil)
        if isRaw(t) && !isRaw(v.ty) {
            v.id = toC(v.id)
        }
        v.ty = t
        return v
    }

    // `p.pointee` and `p[i]`.
    func pointee(_ base: Expr, _ index: Expr?) throws -> Place {
        let pt = try typeOf(base, nil)
        guard case .pointer(let to, _) = pt else {
            throw missing("this pointer")
        }
        var p = try lower(base, nil).id
        if let i = index {
            p = moved(pt, p, try value(i, .int).id, "wadd")
        }
        return Place(root: .memory(p, 0), ty: to)
    }

    // The C function `sig`, as calls name it: the back ends translate the
    // typed pointers it takes and returns, which `p` marks.
    func cFunction(_ name: String, _ sig: Sig) throws -> String {
        var mask = ""
        var any = false
        for t in sig.params + [sig.ret] {
            if case .void = t {
                mask += "."
                continue
            }
            guard c.isCType(t) || c.isOptionalPointer(t) else {
                throw missing("a C function with '\(display(t))'")
            }
            let typed = isStoredPointer(t)
            mask += typed ? "p" : "."
            any = any || typed
        }
        return "@c:" + name + (any ? "#" + mask : "")
    }

    // A call that makes a pointer of type `t`, if `callee` isn't a function.
    func pointerCall(_ callee: Callee, _ args: [Arg], _ t: Ty) throws -> Val? {
        switch callee {
        case .name(let n):
            let types = [
                "UnsafeMutablePointer", "UnsafePointer", "UnsafeMutableRawPointer", "UnsafeRawPointer", "OpaquePointer",
            ]
            return types.contains(n) && !c.isVariable(n) ? try convertPointer(args[0].value, t) : nil
        case .method(let recv, "allocate"):
            if case .typeExpr = recv.kind {
                return try allocate(args[0].value, t)
            }
            return nil
        case .implicit("allocate"):
            return try allocate(args[0].value, t)
        default:
            return nil
        }
    }

    func pointerMethod(_ recv: Expr, _ m: String, _ args: [Arg], _ rt: Ty, _ t: Ty) throws -> Val {
        guard case .pointer(let to, _) = rt else {
            throw missing("this pointer")
        }
        let p = try lower(recv, nil).id
        switch m {
        case "assumingMemoryBound", "bindMemory":
            return Val(id: fromC(p), ty: t)
        case "deallocate":
            let base = binary("Int", "wsub", p, int(8))
            _ = callRaw("rt:_tsFree", [base, op("Int", "load [%\(base)]")], [])
            return voidVal
        case "advanced":
            return Val(id: moved(rt, p, try value(args[0].value, .int).id, "wadd"), ty: rt)
        case "initialize":
            let v = try value(args[0].value, to)
            if args.count == 1 {
                storeC(to, p, 0, v.id)
                drop(v)
                return voidVal
            }
            let n = try value(args[1].value, .int).id
            check(
                binary("Bool", "ge", n, int(0)),
                "UnsafeMutablePointer.initialize(repeating:count:): negative count")
            let first = int(0)
            let head = newBlock()
            let body = newBlock()
            let exit = newBlock()
            terminate("jump b\(head)(%\(first))")
            f.cur = head
            let i = fresh()
            f.blocks[head].params = "%\(i): Int"
            terminate("branch %\(binary("Bool", "lt", i, n)), b\(body), b\(exit)")
            f.cur = body
            storeC(to, moved(rt, p, i, "wadd"), 0, v.id)
            terminate("jump b\(head)(%\(binary("Int", "wadd", i, int(1))))")
            f.cur = exit
            drop(v)
            return voidVal
        default:
            throw missing("'\(display(rt)).\(m)'")
        }
    }

    // The function `$export:name`, which C code calls as `ts_lib_name`. It
    // takes C's addresses of structs, of the result last.
    func lowerExport(_ e: CExport) {
        let sig = e.sig
        enterContext(nil, [:])
        begin("$export:" + e.name)
        var params: [String] = []
        for t in sig.params {
            params.append(isNumeric(t) ? irType(t) : "Int")
            _ = fresh()
        }
        let returnsStruct = c.isCStruct(sig.ret)
        if returnsStruct {
            params.append("Int")
            _ = fresh()
        }
        var args: [Int] = []
        var made: [Val] = []
        for k in 0..<sig.params.count {
            let t = sig.params[k]
            if c.isCStruct(t) {
                let v = loadC(t, fromC(k), 0)
                if k < sig.owned.count && sig.owned[k] {
                    args.append(handOver(v.id, t))
                } else {
                    args.append(v.id)
                    made.append(v)
                }
            } else if case .bool = t {
                args.append(binary("Bool", "ne", k, int(0)))
            } else {
                args.append(isStoredPointer(t) ? fromC(k) : k)
            }
        }
        let results = callRaw(need(sig.symbol), args, resultTypes(sig.ret, []))
        for v in made {
            drop(v)
        }
        var types: [String] = []
        if returnsStruct {
            storeC(sig.ret, fromC(sig.params.count), 0, results[0])
            drop(Val(id: results[0], ty: sig.ret, owned: true))
            terminate("return")
        } else if case .bool = sig.ret {
            types = ["Int"]
            let yes = newBlock()
            let no = newBlock()
            terminate("branch %\(results[0]), b\(yes), b\(no)")
            f.cur = yes
            terminate("return %\(int(1))")
            f.cur = no
            terminate("return %\(int(0))")
        } else if results.isEmpty {
            terminate("return")
        } else {
            let r = isStoredPointer(sig.ret) ? toC(results[0]) : results[0]
            types = [isNumeric(sig.ret) ? irType(sig.ret) : "Int"]
            terminate("return %\(r)")
        }
        finish(params, types)
        globals.append("export \(irName("$export:" + e.name)) ts_lib_\(e.name)")
    }
}
