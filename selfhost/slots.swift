// Pointers to what C has no layout for: `UnsafeMutablePointer<String>`.
// They are the library's `__MutableSlots<String>` and `__Slots<String>`. As
// src/sema/slots.rs.

// The stored properties of a struct.
struct StoredFields {
    var params: [String] = []
    var fields: [TypeRef?] = []
}

// Every struct that isn't `~Copyable`, by name.
func storedFields(_ items: [Item]) -> [String: StoredFields] {
    var out: [String: StoredFields] = [:]
    for item in items {
        guard case .typeDecl(let d) = item, d.kind == "struct", !d.noncopyable else {
            continue
        }
        var made = StoredFields()
        for g in d.generics {
            made.params.append(g.name)
        }
        for f in d.body.fields {
            var t: TypeRef? = nil
            if f.ownership == "" || f.ownership == "strong" {
                t = f.type
                if t == nil, let d = f.defaultValue {
                    t = literalType(d)
                }
            }
            made.fields.append(t)
        }
        out[d.name] = made
    }
    return out
}

// The type of `1`, `-1.5`, `true` or `Point(...)`.
func literalType(_ e: Expr) -> TypeRef? {
    switch e.kind {
    case .int, .bigInt:
        return TypeRef.name("Int")
    case .float:
        return TypeRef.name("Double")
    case .bool:
        return TypeRef.name("Bool")
    case .unary(_, let x), .paren(let x):
        return literalType(x)
    case .call(.name(let n), _):
        return TypeRef.name(n)
    default:
        return nil
    }
}

extension Checker {
    // Whether pointers to `t` are C's. (The fields of a struct may not be
    // known yet.)
    func hasCLayout(_ t: Ty, _ around: [String] = []) -> Bool {
        if isNumeric(t) || same(t, .bool) || isPointer(t) || hasUnknown(t) {
            return true
        }
        switch t {
        case .optional(let of):
            return !around.isEmpty && isPointer(of)
        case .tuple(_, let elems):
            return !around.isEmpty && !elems.isEmpty && elems.allSatisfy { hasCLayout($0, around) }
        case .named(let n):
            guard let info = structs[n], !info.isEnum, !info.isClass else {
                return false
            }
            // (One inside itself is behind a pointer.)
            if info.noncopyable || around.contains(n) {
                return true
            }
            let template = n.contains("<") ? genericBase(n) : n
            guard let known = stored[template] else {
                return isCStruct(t)
            }
            let bound = typeMembers[n]?.params ?? [:]
            for f in known.fields {
                guard let f, isCLaidOut(f, template, bound, around + [n]) else {
                    return false
                }
            }
            return true
        default:
            return false
        }
    }

    func isCLaidOut(_ t: TypeRef, _ owner: String, _ bound: [String: Ty], _ around: [String]) -> Bool {
        switch t.kind {
        case .name(let n):
            if let given = bound[n] {
                return hasCLayout(given, around)
            }
            if numericByName(n) != nil || ["Bool", "UnsafeRawPointer", "UnsafeMutableRawPointer", "OpaquePointer"].contains(n) {
                return true
            }
            if n == "String" || n == "Character" {
                return false
            }
            if let named = aliases[n] {
                return hasCLayout(named, around)
            }
            // `Inner` in `Outer` is `Outer.Inner`.
            var outer = owner
            while true {
                if structs[outer + "." + n] != nil {
                    return hasCLayout(.named(outer + "." + n), around)
                }
                guard let parts = splitLastDot(outer) else {
                    break
                }
                outer = parts[0]
            }
            return structs[n] != nil && hasCLayout(.named(n), around)
        case .generic(let n, _):
            return n == "UnsafePointer" || n == "UnsafeMutablePointer"
        case .optional(let of):
            if case .generic = of.kind {
                return isCLaidOut(of, owner, bound, around)
            }
            if case .name(let n) = of.kind {
                return n.hasSuffix("Pointer")
            }
            return false
        case .tuple(_, let of):
            return of.allSatisfy { isCLaidOut($0, owner, bound, around) }
        default:
            return false
        }
    }

    // Whether `t` is such a pointer: "__Slots", "__MutableSlots" or nil.
    func slotsName(_ t: Ty) -> String? {
        guard case .named(let n) = t, n.hasPrefix("__Slots<") || n.hasPrefix("__MutableSlots<") else {
            return nil
        }
        return n.hasPrefix("__S") ? "__Slots" : "__MutableSlots"
    }
    // Whether `t` is a pointer to what can't be copied.
    func isOwnedSlots(_ t: Ty) -> Bool {
        if case .named(let n) = t {
            return n.hasPrefix("__OwnedSlots<")
        }
        return false
    }

    // `p.pointee` and `p[i]` of such a pointer: the value in the box at that
    // place.
    func ownedPlace(_ e: Expr) -> Expr? {
        var pointer = Expr.selfRef
        var index = Expr.int(0)
        switch e.kind {
        case .member(let base, "pointee"):
            pointer = base
        case .subscriptExpr(let base, let i):
            pointer = base
            index = i
        default:
            return nil
        }
        if case .checked = pointer.kind {
            return nil
        }
        var trial = self
        guard let t = try? trial.exprType(pointer, nil), isOwnedSlots(t) else {
            return nil
        }
        let slot = Expr.call(.method(pointer, "__slot"), [Arg(label: "", value: index)]).placed(like: e)
        return Expr.force(Expr.member(slot, "value").placed(like: e)).placed(like: e)
    }
}
