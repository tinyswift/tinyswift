// Key paths, as in src/sema/key_paths.rs: the parser makes `\.name` a call of
// `__tsKeyPath` with the closure that reads what it leads to. That closure is
// what a function parameter gets. As a value it is a struct of the library,
// `KeyPath`, `WritableKeyPath` or `ReferenceWritableKeyPath`.

let referencePath = "ReferenceWritableKeyPath"
let writablePath = "WritableKeyPath"
let readPath = "KeyPath"

func isPathType(_ name: String) -> Bool {
    return name == readPath || name == writablePath || name == referencePath
}

// Whether a key path of the type `have` is one of the type `want` too.
func isPathKind(_ have: String, _ want: String) -> Bool {
    return want == readPath && (have == writablePath || have == referencePath) || want == writablePath && have == referencePath
}

func isPathType(_ t: TypeRef?) -> Bool {
    guard let t = t else {
        return false
    }
    switch t.kind {
    case .generic(let n, _):
        return isPathType(n)
    case .optional(let x):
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
    // Notes the functions of `items` that take key paths, by name (that of
    // the type, for an initializer).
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
                }
            case .enumDecl(let d):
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
            pathTakers[f.kind == "init" ? owner : f.name] = true
        }
    }

    // `e` with the key paths among the arguments of a call as closures,
    // unless the function takes key paths, and `x[keyPath: k]` as
    // `k.__read(x)`.
    func withKeyPaths(_ e: Expr) -> Expr {
        switch e.kind {
        case .call(let callee, let args):
            if !args.contains(where: { isKeyPath($0.value) }) {
                return e
            }
            switch callee {
            case .name(let n):
                if n == keyPathName || pathTakers[n] == true {
                    return e
                }
            case .method(let t, "init"):
                guard case .name(let n) = t.kind, pathTakers[n] != true else {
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
            var what = "key path is read-only"
            if case .name(let n) = k.kind {
                what = "'\(n)' is a read-only key path"
            }
            throw CheckError(message: "cannot assign through subscript: \(what)", at: target.at, end: target.end)
        }
        return Expr.call(.method(k, "__write"), [unlabeled(place), unlabeled(new)]).placed(target.at, end: target.end)
    }

    // `KeyPath` and `[Root, Value]` if `t` is a key path.
    func pathFamily(_ t: Ty) -> (String, [Ty])? {
        guard case .named(let n) = t, isPathType(genericBase(n)), let members = typeMembers[n],
            let root = members.params["Root"], let value = members.params["Value"]
        else {
            return nil
        }
        return (genericBase(n), [root, value])
    }

    // The property that gives a key path of the type `have` as a `want`, if
    // it is a kind of that.
    func pathConversion(_ have: Ty, _ want: Ty) -> String? {
        guard case .named(let h) = have, isPathType(genericBase(h)), let (of, args) = pathFamily(have),
            let (name, wanted) = pathFamily(want), isPathKind(of, name), sameTypes(args, wanted)
        else {
            return nil
        }
        return "__as" + name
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
        let parts = try pathParts(c, family?.1[0], family?.0 ?? "", e)
        let value = family?.1[1] ?? parts.value
        guard case .named(let made) = try genericType(parts.name, [parts.root, value]) else {
            return nil
        }
        var args = [Arg(label: "__get", value: parts.get)]
        if parts.name != readPath {
            args.append(Arg(label: "__set", value: pathSetter(c, parts.root, value, parts.name == writablePath, e)))
        }
        return Expr.call(.name(made), args).placed(like: e)
    }

    // The type of the key path `e` with the root `root`, unless it is written
    // in it, as a `family`.
    mutating func keyPathType(_ e: Expr, _ root: Ty?, _ family: String) throws -> Ty {
        let parts = try pathParts(pathLiteral(e)!, root, family, e)
        return try genericType(parts.name, [parts.root, parts.value])
    }

    // The type of the key path `c` (`family` unless empty), its root and value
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
        if name.isEmpty {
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
