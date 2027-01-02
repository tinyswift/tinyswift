// `func == (a: S, b: S) -> Bool` outside of the type `S` meets what
// `Equatable` asks of it, as an operator declared in `S` does. So global
// comparisons of one type become static functions of that type, before
// anything else is checked, and so do the operators that the program's own
// protocols ask for. Those of a generic type, as in `func == <T>(a: G<T>,
// b: G<T>)`, are called by one in an extension of it. As
// src/sema/witnesses.rs.

// The comparisons that protocols of the library ask for.
let comparisonsAsked = ["==", "<", ">", "<=", ">="]

// The type `f` compares, if it is a comparison that a protocol of the
// library asks for.
func comparedType(_ f: FuncDecl) -> String? {
    guard comparisonsAsked.contains(f.name), f.generics.isEmpty && !f.isAsync && !f.throwing,
        f.params.count == 2 && !f.params[0].isInout && !f.params[1].isInout, case .name(let x) = f.params[0].type.kind,
        case .name(let y) = f.params[1].type.kind, x == y
    else {
        return nil
    }
    return x
}

// The type that gets the operator `f`, which a protocol of the program asks
// for under its name.
func askedType(_ f: FuncDecl, _ operators: [String]) -> String? {
    if !operators.contains(f.name) || !f.generics.isEmpty {
        return nil
    }
    for p in f.params {
        if case .name(let x) = p.type.kind {
            return x
        }
    }
    return nil
}

// The operators that the protocols of the program ask for.
func operatorsAsked(_ items: [Item]) -> [String] {
    var out: [String] = []
    for item in items {
        if case .protocolDecl(let p) = item, p.nameAt >= 0 {
            for f in p.funcs where f.kind == "static" && isOperator(f.name) {
                out.append(f.name)
            }
        }
    }
    return out
}

// The generic type whose values `f` takes with the parameters of `f` as its
// type arguments, and their names in the order of its parameters.
func genericOperand(_ f: FuncDecl) -> (String, [String])? {
    for p in f.params {
        guard case .generic(let name, let args) = p.type.kind else {
            continue
        }
        var names: [String] = []
        for a in args {
            guard case .name(let n) = a.kind, !names.contains(n), f.generics.contains(where: { $0.name == n }) else {
                return nil
            }
            names.append(n)
        }
        return names.count == f.generics.count ? (name, names) : nil
    }
    return nil
}

// What the parameter `g` of a function asks for, as that of a type with the
// name `name`.
func requirementsOf(_ g: GenericParam, _ name: String, _ map: Chosen) -> [TypeRequirement] {
    var out: [TypeRequirement] = []
    if !g.constraints.isEmpty {
        out.append(TypeRequirement(name: name, at: g.at, protocols: g.constraints, protocolsAt: g.constraintsAt))
    }
    for r in g.assocReqs {
        switch r {
        case .conforms(let member, let at, let all):
            let places = all.map { _ in at }
            out.append(
                TypeRequirement(name: name, at: g.at, member: member, memberAt: at, protocols: all, protocolsAt: places))
        case .same(let member, let at, let t):
            out.append(
                TypeRequirement(name: name, at: g.at, member: member, memberAt: at, same: replacedNames(t, map)))
        case .inherits(let member, let at, let t):
            out.append(
                TypeRequirement(name: name, at: g.at, member: member, memberAt: at, base: replacedNames(t, map)))
        }
    }
    return out
}

// The extension of the generic type `t` with the operator `f`, which calls
// the function `hidden`. The parameters of the type are `own`.
func forwardingOperator(_ f: FuncDecl, _ t: String, _ names: [String], _ own: [String], _ hidden: String) -> Item {
    var map: Chosen = []
    for k in 0..<names.count {
        map.append((names[k], TypeRef(kind: .name(own[k]), at: f.nameAt, end: f.nameAt + 1)))
    }
    var method = f
    method.kind = "static"
    method.generics = []
    var args: [Arg] = []
    for k in 0..<f.params.count {
        let p = f.params[k]
        method.params[k].type = replacedNames(p.type, map)
        var value = Expr.name(p.name).placed(p.at, end: p.end)
        if p.isInout {
            value = Expr.inOut(value).placed(p.at, end: p.end)
        }
        args.append(Arg(label: p.label ?? "", value: value))
    }
    if let r = f.ret {
        method.ret = replacedNames(r, map)
    }
    let call = Expr.call(.name(hidden), args).placed(f.nameAt, f.nameAt, end: f.nameAt + 1)
    let stmt: Stmt = f.ret != nil ? .returnStmt(call) : .expr(call)
    method.body = [stmt.placed(f.nameAt, end: f.nameAt + 1)]
    var requires: [TypeRequirement] = []
    for k in 0..<names.count {
        for g in f.generics where g.name == names[k] {
            requires += requirementsOf(g, own[k], map)
        }
    }
    var body = TypeBody()
    body.methods = [method]
    return .extensionDecl(
        TypeDecl(
            kind: "extension", name: t, generics: [], superclass: nil, conforms: [], noncopyable: false, body: body,
            nameAt: f.nameAt, nameEnd: f.nameAt + 1, requires: requires))
}

// Operators of generic types, which protocols ask for.
func adoptGeneric(_ items: [Item], _ operators: [String]) -> [Item] {
    var out = items
    for k in 0..<items.count {
        guard case .function(let f) = items[k], comparisonsAsked.contains(f.name) || operators.contains(f.name),
            !f.generics.isEmpty && !f.isAsync && !f.throwing && f.nameAt >= 0,
            let (t, names) = genericOperand(f), let own = genericsWithout(items, t, f.name), own.count == names.count
        else {
            continue
        }
        let hidden = "__operator\(f.nameAt)"
        out.append(forwardingOperator(f, t, names, own, hidden))
        var g = f
        g.name = hidden
        out[k] = .function(g)
    }
    return out
}

// The names of the parameters of the type `t` that the program declares, if
// it has no operator `name`.
func genericsWithout(_ items: [Item], _ t: String, _ name: String) -> [String]? {
    var found: [String]? = nil
    for item in items {
        var methods: [FuncDecl] = []
        switch item {
        case .typeDecl(let d) where d.name == t:
            found = d.generics.map { $0.name }
            methods = d.body.methods
        case .enumDecl(let d) where d.name == t:
            found = d.generics.map { $0.name }
            methods = d.body.methods
        case .extensionDecl(let d) where d.name == t:
            methods = d.body.methods
        default:
            break
        }
        if methods.contains(where: { $0.name == name }) {
            return nil
        }
    }
    return found
}

func adoptComparisons(_ declared: [Item]) -> [Item] {
    let operators = operatorsAsked(declared)
    let items = adoptGeneric(declared, operators)
    var out: [Item] = []
    var adopted: [String: [FuncDecl]] = [:]
    for item in items {
        if case .function(let f) = item, let t = comparedType(f) ?? askedType(f, operators), adopts(items, t, f.name),
            !adopted[t, default: []].contains(where: { $0.name == f.name })
        {
            var f = f
            f.kind = "static"
            adopted[t, default: []].append(f)
        } else {
            out.append(item)
        }
    }
    if adopted.isEmpty {
        return items
    }
    for k in 0..<out.count {
        switch out[k] {
        case .typeDecl(let d):
            if let more = adopted[d.name] {
                var d = d
                d.body.methods += more
                out[k] = .typeDecl(d)
            }
        case .enumDecl(let d):
            if let more = adopted[d.name] {
                var d = d
                d.body.methods += more
                out[k] = .enumDecl(d)
            }
        case .extensionDecl(let d):
            if let more = adopted[d.name], extendsOnly(items, d) {
                var d = d
                d.body.methods += more
                out[k] = .extensionDecl(d)
                adopted[d.name] = nil
            }
        default:
            break
        }
    }
    return out
}

// Whether `d` can have the operators of a built-in type, which has no
// declaration.
func extendsOnly(_ items: [Item], _ d: TypeDecl) -> Bool {
    if !d.requires.isEmpty || d.arguments != nil {
        return false
    }
    for item in items {
        switch item {
        case .typeDecl(let x) where x.name == d.name:
            return false
        case .enumDecl(let x) where x.name == d.name:
            return false
        default:
            break
        }
    }
    return true
}

// Whether the program declares the type `t` (or extends it, for a built-in
// type), which has no such operator.
func adopts(_ items: [Item], _ t: String, _ name: String) -> Bool {
    var found = false
    for item in items {
        var methods: [FuncDecl] = []
        switch item {
        case .typeDecl(let d) where d.name == t && d.generics.isEmpty:
            found = true
            methods = d.body.methods
        case .enumDecl(let d) where d.name == t && d.generics.isEmpty:
            found = true
            methods = d.body.methods
        case .extensionDecl(let d) where d.name == t:
            methods = d.body.methods
            if !comparisonsAsked.contains(name) && extendsOnly(items, d) {
                found = true
            }
        default:
            break
        }
        if methods.contains(where: { $0.name == name }) {
            return false
        }
    }
    return found
}
