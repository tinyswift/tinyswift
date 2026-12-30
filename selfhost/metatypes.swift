// Types as values: `Int.self`, `type(of: x)` and parameters of the type
// `T.Type`, as in src/sema/metatypes.rs. `T.Type` is the library's empty
// struct `__Metatype<T>`: generic code is compiled once for each type, so the
// type's name says it all, and `t.make()` for a `t: T.Type` is `T.make()`.

// The library's struct for the values of the type `T.Type`.
let metatypeName = "__Metatype"

// `Inner` for the nested type `Outer.Inner`.
func unqualified(_ n: String) -> String {
    var start = 0
    let chars = Array(n)
    // (Not a dot in the arguments of a generic type.)
    var depth = 0
    for i in 0..<chars.count {
        if chars[i] == "<" || chars[i] == "(" {
            depth += 1
        } else if chars[i] == ")" || chars[i] == ">" && chars[i - 1] != "-" {
            depth -= 1
        } else if chars[i] == "." && depth == 0 {
            start = i + 1
        }
    }
    return String(chars[start...])
}

extension Checker {
    // `X` if `t` is `X.Type`.
    func metatypeOf(_ t: Ty) -> Ty? {
        guard case .named(let n) = t, n.hasPrefix(metatypeName + "<") else {
            return nil
        }
        return typeMembers[n]?.params["T"]
    }

    // Whether `e`, which is no variable, may be the name of a type.
    func mayNameType(_ e: Expr) -> Bool {
        switch e.kind {
        case .name(let n):
            guard !isVariable(n), let c = n.first else {
                return false
            }
            return param(n) != nil || c.isUppercase || c == "_"
        case .member(let b, let m):
            return m.first?.isUppercase == true && mayNameType(b)
        case .array(let elems):
            return elems.count == 1 && mayNameType(elems[0])
        case .dict(let ks, let vs):
            return ks.count == 1 && mayNameType(ks[0]) && mayNameType(vs[0])
        case .tuple(_, let elems):
            return !elems.isEmpty && elems.allSatisfy { mayNameType($0) }
        case .paren(let x), .bind(let x):
            return mayNameType(x)
        case .typeExpr:
            return true
        default:
            return false
        }
    }

    // The type that `e` names.
    func namedType(_ e: Expr) -> TypeRef? {
        var t: TypeRef? = nil
        switch e.kind {
        case .array(let elems):
            if let x = namedType(elems[0]) {
                t = .array(x)
            }
        case .dict(let ks, let vs):
            if let k = namedType(ks[0]), let v = namedType(vs[0]) {
                t = .dict(k, v)
            }
        case .tuple(let labels, let elems):
            var ts: [TypeRef] = []
            for x in elems {
                guard let m = namedType(x) else {
                    return nil
                }
                ts.append(m)
            }
            t = .tuple(labels, ts)
        case .paren(let x):
            return namedType(x)
        case .bind(let x):
            if let m = namedType(x) {
                t = .optional(m)
            }
        default:
            t = typeRefOf(e)
        }
        return t?.placed(e.at, end: e.end)
    }

    // Throws if an object of the type `t` may be of a subclass, which `what`
    // would have to tell.
    func checkExact(_ what: String, _ t: Ty, _ e: Expr) throws {
        if case .named(let n) = t, structs[n]!.isClass, structs.values.contains(where: { $0.superclass == n }) {
            throw CheckError(
                message: "'\(what)' for the class '\(display(t))', which has subclasses, is not supported yet", at: e.at,
                end: e.end)
        }
    }

    // `X.self`, `type(of: x)` and members of `T.Type` values as what they
    // stand for.
    mutating func withTypes(_ e: Expr) throws -> Expr {
        switch e.kind {
        case .optional(let x):
            // `Int?.self`
            if case .member(let b, "self") = x.kind, case .bind = b.kind, mayNameType(b) {
                return try withTypes(x)
            }
        case .member(let base, "self"):
            guard mayNameType(base), let r = namedType(base) else {
                // A property named `self`.
                if structs.values.contains(where: { $0.fields.contains { $0.name == "self" } }) {
                    return e
                }
                // `x.self` is `x`.
                return Expr(kind: .paren(base)).placed(like: e)
            }
            let t: Ty
            do {
                t = try resolveValue(r)
            } catch let error as CheckError {
                if case .name(let n) = base.kind, param(n) == nil, error.message.hasPrefix("cannot find type") {
                    throw CheckError(message: "cannot find '\(n)' in scope", at: base.at, end: base.end)
                }
                throw error
            }
            if case .name("Self") = base.kind {
                try checkExact("Self.self", t, e)
            }
            (typeAt, typeEnd) = (e.at, e.end)
            return metatypeCall(try genericType(metatypeName, [t]), []).placed(like: e)
        case .member(let base, let m):
            if let b = try typeBase(base, e) {
                return Expr(kind: .member(b, m)).placed(like: e)
            }
        case .subscriptExpr(let base, let index):
            if let b = try typeBase(base, e) {
                return Expr(kind: .subscriptExpr(b, index)).placed(like: e)
            }
        case .call(let callee, let args):
            switch callee {
            case .name("type"):
                guard args.count == 1, args[0].label == "of", !isVariable("type"), functionsNamed("type").isEmpty else {
                    return e
                }
                let t = try expr(args[0].value, nil)
                if case .existential = t {
                    throw CheckError(
                        message: "the type of '\(display(t))' as a value is not supported yet", at: e.at, end: e.end)
                }
                try checkExact("type(of:)", t, e)
                (typeAt, typeEnd) = (e.at, e.end)
                return metatypeCall(try genericType(metatypeName, [t]), args).placed(like: e)
            case .name("__tsTypeName"):
                if let t = typeParams["T"] {
                    return Expr(kind: .str([.lit(printedName(t))])).placed(like: e)
                }
            case .name(let n) where args.isEmpty && n.hasPrefix("__ts"):
                if let number = try layoutNumber(n, e) {
                    return Expr(kind: .int(number)).placed(like: e)
                }
            case .method(let recv, let m):
                let base = try typeBase(recv, e) ?? recv
                // `Int.init(x)` is `Int(x)`.
                if m == "init", case .name(let n) = base.kind, !isVariable(n),
                    numericByName(n) != nil || ["Bool", "String", "Character"].contains(n)
                {
                    return Expr(kind: .call(.name(n), args)).placed(like: e)
                }
                return Expr(kind: .call(.method(base, m), args)).placed(like: e)
            default:
                break
            }
        default:
            break
        }
        return e
    }

    func functionsNamed(_ n: String) -> [Sig] {
        let names = functionNames(n)
        return funcs.filter { names.contains($0.name) }
    }

    func metatypeCall(_ t: Ty, _ args: [Arg]) -> Expr {
        return .call(.name(display(t)), args)
    }

    // The type whose static members `base.m` means, if `base` is a type
    // written out or a value of a type `T.Type`.
    mutating func typeBase(_ base: Expr, _ e: Expr) throws -> Expr? {
        switch base.kind {
        case .array, .dict:
            // `[Int].make()`
            if mayNameType(base), let t = namedType(base) {
                return Expr.typeExpr(t).placed(like: base)
            }
        case .checked:
            return nil
        case .name(let n):
            if !isVariable(n) {
                return nil
            }
        default:
            break
        }
        var isNamed = false
        switch base.kind {
        case .member(_, "self"), .call(.name("type"), _):
            isNamed = true
        default:
            break
        }
        guard hasMetatypes || isNamed, plainExpr(base), let bt = try? expr(base, nil), let t = metatypeOf(bt) else {
            return nil
        }
        try instantiateExtended(t)
        var name = ""
        switch t {
        case .named(let n):
            name = n
        case .int, .bool, .string, .character:
            name = display(t)
        default:
            if isNumeric(t) {
                name = display(t)
            } else if let n = memberOwner(t) {
                name = n
            } else {
                throw CheckError(message: "members of '\(display(bt))' are not supported yet", at: e.at, end: e.end)
            }
        }
        return Expr.name(name).placed(like: base)
    }

    // The name of `t` as Swift prints it: `Array<Int>`, and `Inner` for
    // `Outer.Inner`.
    func printedName(_ t: Ty) -> String {
        switch t {
        case .void:
            return "()"
        case .array(let e):
            return "Array<\(printedName(e))>"
        case .optional(let e):
            return "Optional<\(printedName(e))>"
        case .dict(let k, let v):
            return "Dictionary<\(printedName(k)), \(printedName(v))>"
        case .tuple(let labels, let ts):
            var parts: [String] = []
            for (i, x) in ts.enumerated() {
                parts.append((labels[i].isEmpty ? "" : labels[i] + ": ") + printedName(x))
            }
            return "(\(parts.joined(separator: ", ")))"
        case .named(let n):
            if let x = metatypeOf(t) {
                return printedName(x) + ".Type"
            }
            let base = genericBase(n)
            if base == n {
                return plain(unqualified(n))
            }
            var args: [String] = []
            for g in genericStructs[base]?.generics ?? genericEnums[base]?.generics ?? [] {
                args.append(printedName(typeMembers[n]!.params[g.name]!))
            }
            return "\(plain(unqualified(base)))<\(args.joined(separator: ", "))>"
        default:
            return display(t)
        }
    }
}
