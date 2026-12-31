// Default arguments that name a type parameter: `func make<T>(_ type: T.Type
// = T.self) -> T`. The function gets another version without the parameter,
// `func make<T>() -> T { make(T.self) }`. As src/sema/generic_defaults.rs,
// where it is explained.

// The versions of the functions of `items`.
func splitDefaults(_ items: [Item]) -> [Item] {
    var types: [String: [String]] = [
        "Array": ["Element"], "Set": ["Element"], "Dictionary": ["Key", "Value"], "Optional": ["Wrapped"],
    ]
    for item in items {
        switch item {
        case .typeDecl(let d) where !d.generics.isEmpty:
            types[d.name] = d.generics.map { $0.name }
        case .enumDecl(let d) where !d.generics.isEmpty:
            types[d.name] = d.generics.map { $0.name }
        default:
            break
        }
    }
    var out: [Item] = []
    var made: [Item] = []
    for item in items {
        switch item {
        case .function(let f):
            let all = versions(f, [])
            out.append(.function(all[0]))
            for g in all.dropFirst() {
                made.append(.function(g))
            }
        case .typeDecl(var d):
            d.body.methods = splitMethods(d.body.methods, types[d.name] ?? [])
            out.append(.typeDecl(d))
        case .enumDecl(var d):
            d.body.methods = splitMethods(d.body.methods, types[d.name] ?? [])
            out.append(.enumDecl(d))
        case .extensionDecl(var d):
            d.body.methods = splitMethods(d.body.methods, types[d.name] ?? [])
            out.append(.extensionDecl(d))
        default:
            out.append(item)
        }
    }
    return out + made
}

func splitMethods(_ methods: [FuncDecl], _ around: [String]) -> [FuncDecl] {
    var own: [FuncDecl] = []
    var more: [FuncDecl] = []
    for m in methods {
        let all = versions(m, around)
        own.append(all[0])
        more += Array(all.dropFirst())
    }
    return own + more
}

// `f`, whose parameters lose the default values that name one of its type
// parameters or of those `around` it, and its other versions.
func versions(_ f: FuncDecl, _ around: [String]) -> [FuncDecl] {
    let names = around + f.generics.map { $0.name }
    if names.isEmpty {
        return [f]
    }
    var found: [Int] = []
    for (i, p) in f.params.enumerated() {
        if p.variadic {
            return [f]
        }
        if let d = p.defaultValue, namesType(d, names) {
            found.append(i)
        }
    }
    if found.isEmpty || found.count > 3 || f.isOverride {
        return [f]
    }
    var whole = f
    for i in found {
        whole.params[i].defaultValue = nil
    }
    var all = [whole]
    for leftOut in 1..<(1 << found.count) {
        var g = whole
        g.params = []
        var args: [Arg] = []
        for (i, p) in f.params.enumerated() {
            var value = Expr.name(p.name).placed(f.nameAt, end: noPlace)
            if p.isInout {
                value = Expr(kind: .inOut(value)).placed(f.nameAt, end: noPlace)
            }
            if let k = found.firstIndex(of: i), leftOut & (1 << k) != 0, let d = p.defaultValue {
                value = d
            } else {
                g.params.append(whole.params[i])
            }
            args.append(Arg(label: p.label ?? "", value: value))
        }
        let callee: Callee = f.kind == "init" ? .method(Expr(kind: .selfRef).placed(f.nameAt, end: noPlace), "init") : .name(f.name)
        var call = Expr.call(callee, args).placed(f.nameAt, end: noPlace)
        if f.isAsync {
            call = Expr(kind: .awaitExpr(call)).placed(f.nameAt, end: noPlace)
        }
        if f.throwing {
            call = Expr(kind: .tryExpr("plain", call)).placed(f.nameAt, end: noPlace)
        }
        g.body = [Stmt(kind: .expr(call), at: f.nameAt, end: noPlace)]
        // (`T` of `func size<T>(of: T.Type = T.self) -> Int` has to be told.)
        var types = g.params.map { $0.type }
        if let r = g.ret {
            types.append(r)
        }
        if g.generics.allSatisfy({ p in types.contains { mentions($0, p.name) } }) {
            all.append(g)
        }
    }
    return all
}

// Whether `e` names one of the types `names`.
func namesType(_ e: Expr, _ names: [String]) -> Bool {
    var here = false
    switch e.kind {
    case .name(let n), .call(.name(let n), _):
        here = names.contains(n)
    case .typeExpr(let t), .cast(_, _, let t), .call(.type(let t), _):
        here = names.contains { mentions(t, $0) }
    default:
        break
    }
    return here || children(e).contains { namesType($0, names) }
}
