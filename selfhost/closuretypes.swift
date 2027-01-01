// `let double = { $0 * 2 }`: the literals that a closure's parameters meet in
// its only expression say their types, where nothing else does.

struct LiteralTypes {
    let names: [String]
    var types: [String]
    // Of the tree of operators looked at: its parameters, the type its
    // literals say, and whether it has other values.
    var params: [Int] = []
    var literal = ""
    var other = false

    mutating func visit(_ e: Expr) {
        switch e.kind {
        case .binary(let op, let a, let b):
            if !joinsSides(op) {
                visit(a)
                visit(b)
                return
            }
            let saved = (params, literal, other)
            params = []
            literal = ""
            other = false
            gather(e)
            if literal != "" && !other {
                for i in params where types[i] == "" {
                    types[i] = literal
                }
            }
            (params, literal, other) = saved
        case .coalesce(let a, let b):
            visit(a)
            visit(b)
        case .unary(_, let a):
            visit(a)
        case .paren(let a):
            visit(a)
        case .ternary(let a, let b, let c):
            visit(a)
            visit(b)
            visit(c)
        case .str(let parts):
            for p in parts {
                if case .interp(let x) = p {
                    visit(x)
                }
            }
        case .call(_, let args):
            for a in args {
                visit(a.value)
            }
        case .tuple(_, let items):
            for x in items {
                visit(x)
            }
        case .array(let items):
            for x in items {
                visit(x)
            }
        default:
            return
        }
    }

    mutating func gather(_ e: Expr) {
        switch e.kind {
        case .binary(let op, let a, let b) where joinsSides(op):
            gather(a)
            gather(b)
        case .unary(_, let a):
            gather(a)
        case .paren(let a):
            gather(a)
        case .int:
            literal = literal == "" ? "Int" : literal
        case .float:
            literal = "Double"
        case .str:
            literal = "String"
            visit(e)
        case .name(let n):
            if let i = names.firstIndex(of: n) {
                params.append(i)
            } else {
                other = true
            }
        default:
            other = true
            visit(e)
        }
    }
}

// Whether both sides of an operator have the same type.
func joinsSides(_ op: String) -> Bool {
    return ["+", "-", "*", "/", "%", "==", "!=", "<", "<=", ">", ">="].contains(op)
}

// What the parameters of the closure `e` are called, if it has some and none
// of them has a type.
func untypedParams(_ e: Expr) -> [String]? {
    guard case .closure(let c) = e.kind else {
        return nil
    }
    if c.implicitParams {
        return c.usedParams > 0 ? (0..<c.usedParams).map { "$\($0)" } : nil
    }
    if c.params.isEmpty || c.params.contains(where: { $0.type != nil }) {
        return nil
    }
    return c.params.map { $0.name }
}

// `e`, a closure whose parameters are `names`, with their types.
func typedClosure(_ e: Expr, _ names: [String], _ types: [TypeRef]) -> Expr {
    guard case .closure(let c) = e.kind else {
        return e
    }
    var typed = c
    typed.implicitParams = false
    typed.params = []
    for i in 0..<names.count {
        let at = c.implicitParams ? e.at : c.params[i].at
        typed.params.append(Param(name: names[i], type: types[i], at: at))
    }
    return Expr.closure(typed).placed(like: e)
}

// `e` with the types of its parameters, if it is a closure without any whose
// literals say them.
func closureWithTypes(_ e: Expr) -> Expr {
    guard let names = untypedParams(e), case .closure(let c) = e.kind, c.body.count == 1 else {
        return e
    }
    var found = LiteralTypes(names: names, types: Array(repeating: "", count: names.count))
    switch c.body[0].kind {
    case .expr(let x):
        found.visit(x)
    case .returnStmt(let x?):
        found.visit(x)
    default:
        return e
    }
    if found.types.contains("") {
        return e
    }
    return typedClosure(e, names, found.types.map { TypeRef.name($0).placed(e.at, end: e.end) })
}
