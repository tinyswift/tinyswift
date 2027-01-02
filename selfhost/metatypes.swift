// Types as values: `Int.self`, `type(of: x)` and parameters of the type
// `T.Type`, as in src/sema/metatypes.rs. `T.Type` is the library's empty
// struct `__Metatype<T>`: generic code is compiled once for each type, so the
// type's name says it all, and `t.make()` for a `t: T.Type` is `T.make()`.
// `P.Type` for a protocol `P` is `any` of a protocol named `P.Type`.

// The library's struct for the values of the type `T.Type`.
let metatypeName = "__Metatype"

// The library's protocol whose `any` is `Any.Type`.
let anyMetatypeName = "__AnyMetatype"

// See `typeHeld`.
let typeOfName = "__typeOf"

// `T` for the type `T.Type`.
func metatypeParam(_ t: TypeRef) -> String? {
    if case .generic(metatypeName, let of) = t.kind, case .name(let n) = of[0].kind {
        return n
    }
    return nil
}

// Whether `e` is a variable, `self` or a property of one of them.
func namesObject(_ e: Expr) -> Bool {
    switch e.kind {
    case .name(_), .selfRef:
        return true
    case .member(let b, _), .paren(let b):
        return namesObject(b)
    default:
        return false
    }
}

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

    // The type of the values of `P.Type`, for the protocols of the `any P`
    // type `any`: `any` of the protocol named `P.Type`, to which the `T.Type`
    // of each `T: P` conforms.
    mutating func anyMetatype(_ any: Ty) throws -> Ty {
        hasMetatypes = true
        guard case .existential(let ps) = any else {
            return any
        }
        var names: [String] = []
        for p in ps {
            names.append(metatypeProtocol(p))
        }
        return try existentialType(names.isEmpty ? [anyMetatypeName] : names, [])
    }

    // The type of the values of `C.Type` for the class `t`, if it has
    // subclasses: `any` of the protocol named `C.Type`, as if `C` were a
    // protocol to which it and its subclasses conform.
    mutating func classMetatype(_ t: Ty) throws -> Ty? {
        guard case .named(let c) = t, constraints.superclasses.contains(where: { $0.value == c }) else {
            return nil
        }
        hasMetatypes = true
        return try existentialType([metatypeProtocol(c)], [])
    }

    // The type of `[Animal.self, Dog.self]`'s elements: `C.Type` for the class
    // that all inherit from, if `types` are types of several classes.
    mutating func commonClassType(_ types: [Ty]) throws -> Ty? {
        var all: [Ty] = []
        for t in types {
            guard let c = metatypeOf(t), isClass(c) else {
                return nil
            }
            all.append(c)
        }
        guard let first = all.first, !all.allSatisfy({ same($0, first) }) else {
            return nil
        }
        for name in ancestors(first) where all.allSatisfy({ ancestors($0).contains(name) }) {
            return try classMetatype(.named(name))
        }
        return nil
    }

    // The class `C` if `any` is what `C.Type` holds the types of.
    func classHeld(_ any: [String]) -> Ty? {
        return any.count == 1 && constraints.userClasses[any[0]] != nil ? .named(any[0]) : nil
    }

    // The members named `name` of the type of the class `c`, with those of
    // its superclasses.
    func classTypeMembers(_ c: String, _ name: String) -> [FuncDecl] {
        var found: [FuncDecl] = []
        var at: String? = constraints.userClasses[c] == nil ? nil : c
        while let c = at {
            for f in typeMembers[c]?.methods ?? [] where isNamed(f.name, name) {
                let isInit = f.kind == "init" && requiredPlaces[f.nameAt] != nil
                if (isInit || f.kind == "static" || f.kind == "staticGetter")
                    && !found.contains(where: { $0.kind == f.kind && alike($0, f) })
                {
                    found.append(f)
                }
            }
            at = constraints.superclasses[c]
        }
        return found
    }

    // The stored property `name` of the type of the class `c`.
    func classTypeProperty(_ c: String, _ name: String) -> PropReq? {
        var at: String? = constraints.userClasses[c] == nil ? nil : c
        while let c = at {
            if let v = structs[c]?.statics[name] {
                return PropReq(name: name, type: written(v.ty), settable: false, isStatic: true)
            }
            at = constraints.superclasses[c]
        }
        return nil
    }

    mutating func metatypeProtocol(_ p: String) -> String {
        let name = p + ".Type"
        if protocols[name] != nil {
            return name
        }
        var parents = [anyMetatypeName]
        for q in protocols[p]?.parents ?? [] {
            parents.append(metatypeProtocol(q))
        }
        protocols[name] = ProtocolDecl(name: name, parents: parents, funcs: [], props: [], assoc: [])
        return name
    }

    // The protocols of the `any P` whose types an `any P.Type` holds, of
    // which `ps` are the protocols.
    func anyOfMetatype(_ ps: [String]) -> [String]? {
        guard !ps.isEmpty && ps.allSatisfy({ $0.hasSuffix(".Type") }) else {
            return nil
        }
        return ps.map { String($0.dropLast(5)) }
    }

    // The `any P` whose types the values of `t` are.
    func heldByMetatype(_ t: Ty) -> Ty? {
        guard case .existential(let ps) = t else {
            return nil
        }
        if ps == [anyMetatypeName] {
            return .existential([])
        }
        if let of = anyOfMetatype(ps) {
            return .existential(of)
        }
        return nil
    }

    // Whether `e` is an `any P.Type`.
    mutating func namesHeldType(_ e: Expr) -> Bool {
        guard hasMetatypes, let t = try? expr(e, nil) else {
            return false
        }
        return heldByMetatype(t) != nil
    }

    // Whether `a == b` compares types that only the running program knows.
    func comparesTypes(_ a: Ty, _ b: Ty) -> Bool {
        let (x, y) = (optionalInner(a) ?? a, optionalInner(b) ?? b)
        let (heldX, heldY) = (heldByMetatype(x) != nil, heldByMetatype(y) != nil)
        guard heldX || metatypeOf(x) != nil, heldY || metatypeOf(y) != nil else {
            return false
        }
        return heldX || heldY || optionalInner(a) != nil || optionalInner(b) != nil
    }

    // The subclasses of the class `c`, each before its own.
    func subclasses(_ c: String) -> [String] {
        var found = [c]
        var k = 0
        while k < found.count {
            for s in structOrder + typeInstances where structs[s]?.superclass == found[k] && !found.contains(s) {
                found.append(s)
            }
            k += 1
        }
        return Array(found.dropFirst())
    }

    // `__typeOf(c)` in the function that `type(of:)` of an `any P` calls: the
    // type of `c`, which may be an object of a subclass.
    mutating func typeHeld(_ value: Expr, _ e: Expr) throws -> Expr {
        let t = try expr(value, nil)
        var made = try typeAs(t, e)
        if case .named(let c) = t, structs[c]!.isClass {
            // (The last test is for those with the most superclasses.)
            for s in subclasses(c) {
                let test = Expr(kind: .cast(value, "is", written(.named(s)))).placed(like: e)
                made = Expr(kind: .ternary(test, try typeAs(.named(s), e), made)).placed(like: e)
            }
        }
        return made
    }

    // `T.self` as the result.
    mutating func typeAs(_ t: Ty, _ e: Expr) throws -> Expr {
        let meta = metatypeCall(try genericType(metatypeName, [t]), []).placed(like: e)
        if param("__R") == nil {
            return Expr(kind: .cast(meta, "as", written(try anyMetatype(.existential([]))))).placed(like: e)
        }
        return Expr(kind: .cast(meta, "as", .name("__R"))).placed(like: e)
    }

    // `type(of: x).make()` where `x` may be an object of a subclass:
    // `x is C ? C.make() : B.make()`.
    mutating func memberOfClass(_ e: Expr) throws -> Expr? {
        let base: Expr
        let member: String
        switch e.kind {
        case .member(let b, let m), .call(.method(let b, let m), _):
            base = b
            member = m
        default:
            return nil
        }
        guard case .call(.name("type"), let args) = base.kind, args.count == 1, args[0].label == "of", !isVariable("type"),
            functionsNamed("type").isEmpty, namesObject(args[0].value), case .named(let c) = try expr(args[0].value, nil),
            structs[c]!.isClass
        else {
            return nil
        }
        var below = subclasses(c)
        if below.isEmpty {
            return nil
        }
        // What is stored belongs to one class.
        var from: String? = c
        while let s = from {
            if structs[s]!.statics[member] != nil {
                below = []
            }
            from = structs[s]!.superclass
        }
        func of(_ s: String) -> Expr {
            let named = Expr.name(s).placed(like: base)
            if case .call(_, let args) = e.kind {
                return Expr(kind: .call(.method(named, member), args)).placed(like: e)
            }
            return Expr(kind: .member(named, member)).placed(like: e)
        }
        var made = of(c)
        for s in below {
            let test = Expr(kind: .cast(args[0].value, "is", written(.named(s)))).placed(like: e)
            made = Expr(kind: .ternary(test, of(s), made)).placed(like: e)
        }
        return made
    }

    // `value is C.Type`, for the class whose type is `t` and its subclasses:
    // each has a `C.Type` of its own here.
    mutating func classTypeCast(_ value: Expr, _ from: Ty, _ t: Ty, _ kind: String, _ e: Expr) throws -> Expr? {
        guard case .existential = from, let of = metatypeOf(t), case .named(let c) = of, structs[c]!.isClass else {
            return nil
        }
        let below = subclasses(c)
        if below.isEmpty {
            return nil
        }
        if kind != "is" {
            throw CheckError(
                message: "casting to '\(display(t))' is not supported yet, as '\(display(of))' has subclasses", at: e.at,
                end: e.end)
        }
        var made = Expr.bool(false)
        for s in [c] + below {
            let other = metatypeCall(try genericType(metatypeName, [.named(s)]), [])
            let same = Expr.call(.name("__tsSameType"), [unlabeled(value), unlabeled(other)])
            made = Expr.binary("||", made, same)
        }
        return made
    }

    // Whether `e` is a type that starts with a type parameter: `C.Element`.
    func isMemberType(_ e: Expr) -> Bool {
        if case .member(let base, let m) = e.kind {
            return m.first?.isUppercase == true && startsWithParameter(base)
        }
        return false
    }

    func startsWithParameter(_ e: Expr) -> Bool {
        if case .name(let n) = e.kind {
            return param(n) != nil && !isVariable(n)
        }
        return isMemberType(e)
    }

    // The type that `e` names, as it is written.
    mutating func memberTypeNamed(_ e: Expr) -> TypeRef? {
        guard let named = namedType(e), let t = try? resolveValue(named) else {
            return nil
        }
        return written(t).placed(e.at, end: e.end)
    }

    // What `C.Element` is, in `C.Element.zero` and `C.Element(3)`.
    mutating func withMemberType(_ e: Expr) -> Expr {
        func typed(_ base: Expr, _ t: TypeRef) -> Expr {
            if case .name(let n) = t.kind {
                return Expr.name(n).placed(like: base)
            }
            return Expr(kind: .typeExpr(t)).placed(like: base)
        }
        switch e.kind {
        case .member(let base, let m):
            guard isMemberType(base), let t = memberTypeNamed(base) else {
                return e
            }
            return Expr.member(typed(base, t), m).placed(like: e)
        case .call(.method(let base, let m), let args):
            if isMemberType(base) {
                guard let t = memberTypeNamed(base) else {
                    return e
                }
                return Expr.call(.method(typed(base, t), m), args).placed(like: e)
            }
            guard m.first?.isUppercase == true && startsWithParameter(base),
                let t = memberTypeNamed(Expr.member(base, m).placed(like: base))
            else {
                return e
            }
            if case .name(let n) = t.kind {
                return Expr.call(.name(n), args).placed(like: e)
            }
            return Expr.call(.type(t), args).placed(like: e)
        default:
            return e
        }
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

    // The chain `e` with the `Int?` that it starts with as a type, and
    // whether it has another `?`.
    func optionalBase(_ e: Expr) -> (Expr, Bool)? {
        let kind: ExprKind
        let more: Bool
        switch e.kind {
        case .bind(let x):
            if mayNameType(e) {
                guard let t = namedType(e) else {
                    return nil
                }
                return (Expr(kind: .typeExpr(t), at: e.at, nameAt: e.nameAt, end: e.end), false)
            }
            guard let (chain, _) = optionalBase(x) else {
                return nil
            }
            kind = .bind(chain)
            more = true
        case .member(let x, let m):
            guard let (chain, rest) = optionalBase(x) else {
                return nil
            }
            kind = .member(chain, m)
            more = rest
        case .field(let x, let i):
            guard let (chain, rest) = optionalBase(x) else {
                return nil
            }
            kind = .field(chain, i)
            more = rest
        case .force(let x):
            guard let (chain, rest) = optionalBase(x) else {
                return nil
            }
            kind = .force(chain)
            more = rest
        case .subscriptExpr(let x, let i):
            guard let (chain, rest) = optionalBase(x) else {
                return nil
            }
            kind = .subscriptExpr(chain, i)
            more = rest
        case .call(.method(let x, let m), let args):
            guard let (chain, rest) = optionalBase(x) else {
                return nil
            }
            kind = .call(.method(chain, m), args)
            more = rest
        default:
            return nil
        }
        return (Expr(kind: kind, at: e.at, nameAt: e.nameAt, end: e.end), more)
    }

    // The type that `e` names.
    func namedType(_ e: Expr) -> TypeRef? {
        namedTypeOf(e)
    }

    // `X.self`, `type(of: x)` and members of `T.Type` values as what they
    // stand for.
    mutating func withTypes(_ e: Expr) throws -> Expr {
        if let made = try memberOfClass(e) {
            return made
        }
        switch e.kind {
        case .optional(let x):
            // `Int?.self`
            if case .member(let b, "self") = x.kind, case .bind = b.kind, mayNameType(b) {
                return try withTypes(x)
            }
            // `Int?.parse("7")`
            if let (chain, more) = optionalBase(x) {
                return more ? Expr(kind: .optional(chain), at: e.at, nameAt: e.nameAt, end: e.end) : chain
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
            // (Other members have copies in the subclasses.)
            if inInit, case .name("Self") = base.kind, case .named(let c) = t, structs[c]!.isClass, !subclasses(c).isEmpty {
                return Expr.call(.name("__tsClassType"), [unlabeled(Expr(kind: .selfRef))]).placed(like: e)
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
                    let doing = Doing(params: [t], inouts: [false], ret: try anyMetatype(t), body: "\(typeOfName)(__c)")
                    let sig = try opened(typeOfName, doing, e.at, e.end)
                    return try openedCall(sig, checked(t, args[0].value), []).placed(like: e)
                }
                if case .named(let c) = t, structs[c]!.isClass, !subclasses(c).isEmpty {
                    let made = Expr.call(.name("__tsClassType"), [unlabeled(args[0].value)]).placed(like: e)
                    if try classMetatype(t) == nil {
                        return made
                    }
                    // (What the library makes of them is not checked.)
                    for s in [c] + subclasses(c) {
                        noteErased(try genericType(metatypeName, [.named(s)]), .existential([anyMetatypeName]))
                    }
                    let type = TypeRef.generic(metatypeName, [written(t)]).placed(e.at, end: e.end)
                    return Expr(kind: .cast(made, "as!", type)).placed(like: e)
                }
                (typeAt, typeEnd) = (e.at, e.end)
                let meta = try genericType(metatypeName, [t])
                // (The type of such a type is taken to be itself.)
                return metatypeCall(meta, same(meta, t) ? [] : args).placed(like: e)
            case .name(mirrorOf) where args.count == 1:
                return try mirror(args[0].value, e)
            case .name(typeOfName):
                return try typeHeld(args[0].value, e)
            case .name("__tsTypeId"):
                if let t = typeParams["T"] {
                    let n = display(t)
                    if let k = typeNumbers.firstIndex(of: n) {
                        return Expr(kind: .int(k + 1)).placed(like: e)
                    }
                    typeNumbers.append(n)
                    return Expr(kind: .int(typeNumbers.count)).placed(like: e)
                }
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
            // (Not those of the types around it.)
            let around = splitLastDot(base).map { parameterCount($0[0]) } ?? 0
            for g in (genericStructs[base]?.generics ?? genericEnums[base]?.generics ?? [])[around...] {
                args.append(printedName(typeMembers[n]!.params[g.name]!))
            }
            if args.isEmpty {
                return plain(unqualified(base))
            }
            return "\(plain(unqualified(base)))<\(args.joined(separator: ", "))>"
        default:
            return display(t)
        }
    }
}
