// Key paths, as in src/sema/key_paths.rs: the parser makes `\.name` a call of
// `__tsKeyPath` with the closure that reads what it leads to. That closure is
// what a function parameter gets. As a value it is a struct of the library,
// `KeyPath`, `WritableKeyPath` or `ReferenceWritableKeyPath`.

let referencePath = "ReferenceWritableKeyPath"
let writablePath = "WritableKeyPath"
let readPath = "KeyPath"
// One that does not say what it leads to, and one that says nothing.
let partialPath = "PartialKeyPath"
let anyPath = "AnyKeyPath"

func isPathType(_ name: String) -> Bool {
    return name == readPath || name == writablePath || name == referencePath || name == partialPath
}

// Whether a key path of the type `have` is one of the type `want` too.
func isPathKind(_ have: String, _ want: String) -> Bool {
    if want == partialPath {
        return have == readPath || have == writablePath || have == referencePath
    }
    return want == readPath && (have == writablePath || have == referencePath) || want == writablePath && have == referencePath
}

func isPathType(_ t: TypeRef?) -> Bool {
    guard let t = t else {
        return false
    }
    switch t.kind {
    case .generic(let n, _):
        return isPathType(n)
    case .name(let n):
        return n == anyPath
    case .optional(let x), .array(let x):
        return isPathType(x)
    default:
        return false
    }
}

// The closure of the key path that `e` is.
func pathLiteral(_ e: Expr) -> Closure? {
    switch e.kind {
    case .call(.name(let n), let args):
        if n == keyPathName, case .closure(let c) = args[0].value.kind {
            return c
        }
        return nil
    case .paren(let x):
        return pathLiteral(x)
    default:
        return nil
    }
}

func isKeyPath(_ e: Expr) -> Bool {
    if case .call(.name(let n), _) = e.kind {
        return n == keyPathName
    }
    if case .paren(let x) = e.kind {
        return isKeyPath(x)
    }
    return false
}

// Whether one of the arguments `args` is a key path to a value of type `t`,
// a generic parameter.
func pathGives(_ t: TypeRef, _ args: [Arg], _ params: [FuncParam]) -> Bool {
    guard case .name(let n) = t.kind else {
        return false
    }
    for (k, a) in args.enumerated() where k < params.count && isKeyPath(a.value) {
        if case .generic(_, let of) = params[k].type.kind, let value = of.last, case .name(let v) = value.kind, v == n {
            return true
        }
    }
    return false
}

// Whether the key path `e` says what it starts from: `\Person.name`.
func hasRoot(_ e: Expr) -> Bool {
    guard let c = pathLiteral(e), let p = c.params.first else {
        return false
    }
    return p.type != nil
}

// `k` in `x[keyPath: k]`.
func pathIndex(_ index: Expr) -> Expr? {
    if case .tuple(let labels, let all) = index.kind, labels.count == 1, labels[0] == "keyPath" {
        return all[0]
    }
    return nil
}

// `base.a.b` for the key path `c`, which is `\.a.b`.
func appliedPath(_ c: Closure, _ base: Expr) -> Expr {
    guard case .expr(let body) = c.body[0].kind else {
        return base
    }
    func given(_ i: Expr) -> Expr {
        if case .name(let n) = i.kind, let k = c.captureNames.firstIndex(of: n) {
            return c.captureValues[k]
        }
        return i
    }
    func put(_ e: Expr) -> Expr {
        let kind: ExprKind
        switch e.kind {
        case .subscriptExpr(let x, let i):
            if case .tuple(let labels, let all) = i.kind {
                kind = .subscriptExpr(put(x), Expr.tuple(labels, all.map { given($0) }).placed(like: i))
            } else {
                kind = .subscriptExpr(put(x), given(i))
            }
        case .subscriptDefault(let x, let i, let d):
            kind = .subscriptDefault(put(x), given(i), given(d))
        case .member(let x, let m):
            kind = .member(put(x), m)
        case .field(let x, let k):
            kind = .field(put(x), k)
        case .force(let x):
            kind = .force(put(x))
        case .bind(let x):
            kind = .bind(put(x))
        case .optional(let x):
            kind = .optional(put(x))
        default:
            return base
        }
        return Expr(kind: kind, at: e.at, nameAt: e.nameAt, end: e.end)
    }
    return put(body)
}

struct PathParts {
    let name: String
    let root: Ty
    let value: Ty
    let get: Expr
}

extension Checker {
    // Notes the functions and cases of `items` that take key paths, by name
    // (that of the type, for an initializer, and `init` for a `.init(...)`).
    mutating func notePathTakers(_ items: [Item]) {
        for item in items {
            switch item {
            case .function(let f):
                notePathTaker(f, "")
            case .typeDecl(let d), .extensionDecl(let d):
                for f in d.body.methods {
                    notePathTaker(f, d.name)
                }
                for f in d.body.fields where isPathType(f.type) {
                    pathTakers[d.name] = true
                    pathTakers["init"] = true
                }
            case .enumDecl(let d):
                for c in d.body.cases where c.payload.contains(where: { isPathType($0) }) {
                    pathTakers[c.name] = true
                }
                for f in d.body.methods {
                    notePathTaker(f, d.name)
                }
            case .protocolDecl(let d):
                for f in d.funcs {
                    notePathTaker(f, d.name)
                }
            default:
                break
            }
        }
    }

    mutating func notePathTaker(_ f: FuncDecl, _ owner: String) {
        for p in f.params where isPathType(p.type) {
            if f.kind == "init" || f.name == failableName {
                pathTakers[owner] = true
                pathTakers["init"] = true
            }
            pathTakers[f.name] = true
        }
    }

    // `e` with the key paths among the arguments of a call as closures,
    // unless the function takes key paths, and `x[keyPath: k]` as
    // `k.__read(x)`.
    func withKeyPaths(_ e: Expr) -> Expr {
        // (`Field<Person>` is an instance of `Field`.)
        func takesPath(_ n: String) -> Bool {
            return pathTakers[n] == true || n.contains("<") && pathTakers[String(n.prefix { $0 != "<" })] == true
        }
        switch e.kind {
        case .call(let callee, let args):
            if !args.contains(where: { isKeyPath($0.value) }) {
                return e
            }
            switch callee {
            case .name(let n):
                if n == keyPathName || takesPath(n) {
                    return e
                }
            case .method(let t, "init"):
                guard case .name(let n) = t.kind, !takesPath(n) else {
                    return e
                }
            case .method(_, let n), .implicit(let n):
                if pathTakers[n] == true {
                    return e
                }
            default:
                return e
            }
            let closures = args.map { a in
                if let c = pathLiteral(a.value) {
                    return Arg(label: a.label, value: Expr.closure(c).placed(like: a.value))
                }
                return a
            }
            return Expr(kind: .call(callee, closures), at: e.at, nameAt: e.nameAt, end: e.end)
        case .subscriptExpr(let base, let index):
            guard let k = pathIndex(index) else {
                return e
            }
            if let c = pathLiteral(k), c.params.isEmpty {
                return Expr.paren(appliedPath(c, base)).placed(like: e)
            }
            return Expr.call(.method(k, "__read"), [unlabeled(base)]).placed(like: e)
        default:
            return e
        }
    }

    // `x.name` for `x[keyPath: \.name]`, which is assigned to.
    func withPlainPath(_ target: Expr) -> Expr {
        if case .subscriptExpr(let base, let index) = target.kind, let k = pathIndex(index), let c = pathLiteral(k),
            c.params.isEmpty
        {
            return appliedPath(c, base)
        }
        return target
    }

    func readOnlyPath(_ k: Expr) -> String {
        if case .name(let n) = k.kind {
            return "'\(n)' is a read-only key path"
        }
        return "key path is read-only"
    }

    // Whether `e`, which is `base[keyPath: k]`, can be changed.
    mutating func checkPath(_ e: Expr, _ base: Expr, _ k: Expr, _ verb: String, _ whole: Bool) throws {
        let plain = withPlainPath(e)
        if case .subscriptExpr(_, let index) = plain.kind, pathIndex(index) != nil {
            let path = try expr(k, nil)
            let family = pathFamily(path)?.0 ?? ""
            if family == writablePath {
                try checkAssignable(base, verb, whole: false)
            } else if family != referencePath {
                throw CheckError(message: "cannot \(verb) value: \(readOnlyPath(k))")
            }
            return
        }
        try checkAssignable(plain, verb, whole: whole)
    }

    // `x[keyPath: k] op value` as a call.
    mutating func setKeyPath(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        guard case .subscriptExpr(let base, let index) = target.kind, let k = pathIndex(index) else {
            return nil
        }
        let path = try expr(k, nil)
        let family = pathFamily(path)?.0 ?? ""
        var new = value
        if op != "=" {
            new = Expr.binary(String(op.dropLast()), target, value).placed(value.at, value.at, end: value.end)
        }
        var place = base
        if family == writablePath {
            place = Expr.inOut(base).placed(like: base)
        } else if family != referencePath {
            throw CheckError(message: "cannot assign through subscript: \(readOnlyPath(k))", at: target.at, end: target.end)
        }
        return Expr.call(.method(k, "__write"), [unlabeled(place), unlabeled(new)]).placed(target.at, end: target.end)
    }

    // `KeyPath` and `[Root, Value]` if `t` is a key path. (Or
    // `PartialKeyPath` and `[Root]`, or `AnyKeyPath`.)
    func pathFamily(_ t: Ty) -> (String, [Ty])? {
        guard case .named(let n) = t else {
            return nil
        }
        if n == anyPath && isLibraryType(n) {
            return (n, [])
        }
        guard isPathType(genericBase(n)), let members = typeMembers[n], let root = members.params["Root"] else {
            return nil
        }
        if let value = members.params["Value"] {
            return (genericBase(n), [root, value])
        }
        return (genericBase(n), [root])
    }

    // The checked key path `x`, a `have`, as a `want`, if it is a kind of
    // that.
    func pathConversion(_ x: Expr, _ have: Ty, _ want: Ty) -> Expr? {
        guard case .named = want, let (of, args) = pathFamily(have), let (name, wanted) = pathFamily(want), of != name,
            of != anyPath
        else {
            return nil
        }
        if name == partialPath || name == anyPath {
            if name == partialPath && !same(args[0], wanted[0]) {
                return nil
            }
            return erasedPath(x, of, args, name)
        }
        if of == partialPath || !isPathKind(of, name) || !sameTypes(args, wanted) {
            return nil
        }
        return Expr.member(x, "__as" + name).placed(like: x)
    }

    // The checked key path `x`, a `have` with the types `args`, as a
    // `PartialKeyPath` or `AnyKeyPath`.
    func erasedPath(_ x: Expr, _ have: String, _ args: [Ty], _ name: String) -> Expr {
        let any = TypeRef.name("Any").placed(x.at, end: x.end)
        func closure(_ from: TypeRef, _ kind: String, _ to: TypeRef) -> Arg {
            let held = Expr(kind: .cast(Expr.name("$x").placed(like: x), kind, to)).placed(like: x)
            var c = Closure(params: [Param(name: "$x", type: from, at: x.at)], implicitParams: false, ret: nil, body: [])
            c.body = [Stmt(kind: .expr(held), at: x.at, end: x.end)]
            return unlabeled(Expr.closure(c).placed(like: x))
        }
        let root = written(args[0])
        var path = x
        if have != partialPath {
            if have != readPath {
                path = Expr.member(path, "__as" + readPath).placed(like: x)
            }
            let value = written(args[1])
            let whole = TypeRef.generic(readPath, [root, value]).placed(x.at, end: x.end)
            path = Expr.call(
                    .name("__tsPartialKeyPath"), [unlabeled(path), closure(value, "as", any), closure(whole, "as", any)]
            ).placed(like: x)
        }
        if name == partialPath {
            return path
        }
        let whole = TypeRef.generic(partialPath, [root]).placed(x.at, end: x.end)
        return Expr.call(
                .name("__tsAnyKeyPath"), [unlabeled(path), closure(any, "as?", root), closure(whole, "as", any)]
        ).placed(like: x)
    }

    // The cast of the checked key path `x`, of the type `from`, to the key
    // path type `to`.
    func castPath(_ x: Expr, _ kind: String, _ from: Ty, _ to: Ty, _ e: Expr) -> Expr? {
        let inner = optionalInner(from)
        guard optionalInner(to) == nil, let (have, args) = pathFamily(inner ?? from), let (name, wanted) = pathFamily(to),
            name != anyPath, name != partialPath || have == anyPath
        else {
            return nil
        }
        func member(_ x: Expr, _ m: String) -> Expr {
            return Expr.member(x, m).placed(like: e)
        }
        func ask(_ x: Expr, _ of: String) -> Expr {
            let type = TypeRef.generic(of, wanted.map { written($0) }).placed(e.at, end: e.end)
            return Expr(kind: .cast(x, "as?", type)).placed(like: e)
        }
        let path = inner == nil ? x : Expr(kind: .bind(x)).placed(like: e)
        let asRead = have == readPath ? path : member(path, "__as" + readPath)
        let how = name == writablePath ? "__asWritable" : "__asReference"
        var asked: Expr
        if name == partialPath {
            asked = ask(member(path, "__partial"), partialPath)
        } else if sameTypes(args, wanted) {
            if name == readPath {
                if have == readPath {
                    return nil
                }
                asked = asRead
            } else {
                asked = member(asRead, how)
            }
        } else if have == readPath && name == readPath {
            // One that reads something else is never this.
            return nil
        } else {
            asked = ask(have == partialPath || have == anyPath ? member(path, "__path") : asRead, readPath)
            if name != readPath {
                asked = Expr(kind: .optional(member(Expr(kind: .bind(asked)).placed(like: e), how))).placed(like: e)
            }
        }
        if inner != nil {
            asked = Expr(kind: .optional(asked)).placed(like: e)
        }
        switch kind {
        case "as!":
            return Expr.force(asked).placed(like: e)
        case "is":
            return Expr.binary("!=", asked, Expr(kind: .null).placed(like: e)).placed(e.at, e.at, end: e.end)
        default:
            return asked
        }
    }

    // What the key path `e` stands for: the closure if that is what is
    // expected, or a value of the library's.
    mutating func madeKeyPath(_ e: Expr, _ expected: Ty?) throws -> Expr? {
        guard isKeyPath(e), let c = pathLiteral(e) else {
            return nil
        }
        let want = withoutOptionals(expected)
        if let t = want, case .function = t {
            return Expr.closure(c).placed(like: e)
        }
        let family = want == nil ? nil : pathFamily(want!)
        let types = family?.1 ?? []
        let parts = try pathParts(c, types.first, family?.0 ?? "", e)
        let value = types.count == 2 ? types[1] : parts.value
        let name = family?.0 == readPath ? readPath : parts.name
        guard case .named(let made) = try genericType(name, [parts.root, value]) else {
            return nil
        }
        var args = [Arg(label: "__get", value: parts.get), Arg(label: "__id", value: pathText(c, e))]
        let nothing = Expr(kind: .null).placed(like: e)
        if name == readPath {
            for (label, kind) in [("__set", writablePath), ("__ref", referencePath)] {
                let has = parts.name == kind && same(value, parts.value)
                let set = has ? pathSetter(c, parts.root, value, kind == writablePath, e) : nothing
                args.append(Arg(label: label, value: set))
            }
        } else {
            args.append(Arg(label: "__set", value: pathSetter(c, parts.root, value, name == writablePath, e)))
            if name == writablePath {
                args.append(Arg(label: "__ref", value: nothing))
            }
        }
        let path = Expr.call(.name(made), args).placed(like: e)
        if let to = want, let from = family?.0, from == partialPath || from == anyPath {
            return pathConversion(path, .named(made), to) ?? path
        }
        return path
    }

    // `.a[1].b` for the key path `c`: with the values of its indices.
    func pathText(_ c: Closure, _ e: Expr) -> Expr {
        guard case .expr(let body) = c.body[0].kind else {
            return e
        }
        var parts: [Piece] = []
        func index(_ i: Expr) {
            guard case .name(let n) = i.kind else {
                parts.append(.interp(i))
                return
            }
            guard let k = c.captureNames.firstIndex(of: n) else {
                return
            }
            if case .implicitMember(let m) = c.captureValues[k].kind {
                // (`.first` alone says no type.)
                parts.append(.lit("." + m))
            } else {
                parts.append(.interp(c.captureValues[k]))
            }
        }
        func add(_ e: Expr) {
            switch e.kind {
            case .subscriptExpr(let x, let i):
                add(x)
                parts.append(.lit("["))
                if case .tuple(let labels, let all) = i.kind {
                    for k in 0..<all.count {
                        parts.append(.lit((labels[k].isEmpty ? "_" : labels[k]) + ": "))
                        index(all[k])
                        parts.append(.lit(", "))
                    }
                } else {
                    index(i)
                }
                parts.append(.lit("]"))
            case .subscriptDefault(let x, let i, let d):
                add(x)
                parts.append(.lit("["))
                index(i)
                parts.append(.lit(", default: "))
                index(d)
                parts.append(.lit("]"))
            case .member(let x, let m):
                add(x)
                parts.append(.lit("." + m))
            case .field(let x, let k):
                add(x)
                parts.append(.lit(".\(k)"))
            case .force(let x):
                add(x)
                parts.append(.lit("!"))
            case .bind(let x):
                add(x)
                parts.append(.lit("?"))
            case .optional(let x):
                add(x)
            default:
                break
            }
        }
        add(body)
        // (One piece for `.a.b`, so that it is a literal.)
        var joined: [Piece] = []
        for p in parts {
            if case .lit(let next) = p, case .lit(let before)? = joined.last {
                joined[joined.count - 1] = .lit(before + next)
            } else {
                joined.append(p)
            }
        }
        return Expr(kind: .str(joined)).placed(like: e)
    }

    // The type of the key path `e` with the root `root`, unless it is written
    // in it, as a `family`.
    mutating func keyPathType(_ e: Expr, _ root: Ty?, _ family: String) throws -> Ty {
        let parts = try pathParts(pathLiteral(e)!, root, family, e)
        return try genericType(family, family == partialPath ? [parts.root] : [parts.root, parts.value])
    }

    // The type of the key path `c` (`family` if that says that it can be
    // set), its root and value
    // types and the closure that reads the value.
    mutating func pathParts(_ c: Closure, _ root: Ty?, _ family: String, _ e: Expr) throws -> PathParts {
        var get = c
        var from: Ty
        if !c.params.isEmpty, let t = c.params[0].type {
            from = try resolveValue(t)
        } else if let r = root {
            from = r
            get.params = [Param(name: "$0", type: written(r), at: e.at)]
            get.implicitParams = false
        } else {
            throw CheckError(
                message: "cannot infer key path type from context; consider explicitly specifying a root type", at: e.at, end: e.end)
        }
        let read = Expr.closure(get).placed(like: e)
        guard case .function(_, let value, _) = try expr(read, nil) else {
            throw CheckError(message: "cannot infer key path type from context", at: e.at, end: e.end)
        }
        var name = family
        if name != writablePath && name != referencePath {
            name = readPath
            for inout in [false, true] where name == readPath {
                var trial = self
                if (try? trial.expr(pathSetter(c, from, value, inout, e), nil)) != nil {
                    name = inout ? writablePath : referencePath
                }
            }
        }
        return PathParts(name: name, root: from, value: value, get: read)
    }

    // `{ (root: Root, value: Value) in root.a.b = value }`, or with an
    // `inout Root`.
    func pathSetter(_ c: Closure, _ root: Ty, _ value: Ty, _ isInout: Bool, _ e: Expr) -> Expr {
        guard case .expr(let target) = c.body[0].kind else {
            return e
        }
        var set = c
        let name = c.params.first?.name ?? "$0"
        let from = isInout ? Ty.inoutOf(root) : root
        set.params = [
            Param(name: name, type: written(from), at: e.at), Param(name: "$value", type: written(value), at: e.at),
        ]
        set.implicitParams = false
        set.body = [Stmt(kind: .assign(target, "=", Expr.name("$value").placed(like: e)), at: e.at, end: e.end)]
        return Expr.closure(set).placed(like: e)
    }
}
