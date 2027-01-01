// Built-in types that meet the requirements of a program's protocols by
// themselves, as in src/sema/forwarding.rs: `extension Double: Ring {}` where
// `Ring` asks for `*`. What the built-in type has is declared as a member of
// its extension that only calls it.

// Whether the built-in type `t` has the operator `op` between two values.
func hasOwnOperator(_ t: Ty, _ op: String) -> Bool {
    let number = isNumeric(t)
    var text = false
    switch t {
    case .string, .character:
        text = true
    default:
        break
    }
    if op == "+" && (same(t, .string) || arrayElem(t) != nil) {
        return true
    }
    if number && ["+", "-", "*", "/"].contains(op) {
        return true
    }
    if isInteger(t) && ["%", "&", "|", "^", "&+", "&-", "&*", "<<", ">>"].contains(op) {
        return true
    }
    return (number || text) && isComparison(op)
}

func hasOwnStatic(_ t: Ty, _ name: String) -> Bool {
    if !isNumeric(t) {
        return false
    }
    if name == "zero" {
        return true
    }
    if isInteger(t) {
        return name == "max" || name == "min" || name == "bitWidth"
    }
    return [
        "pi", "infinity", "nan", "greatestFiniteMagnitude", "ulpOfOne", "leastNormalMagnitude", "leastNonzeroMagnitude",
    ].contains(name)
}

// What `T()` makes.
func emptyValue(_ t: Ty) -> Expr? {
    switch t {
    case .string:
        return Expr(kind: .str([]))
    case .bool:
        return Expr(kind: .bool(false))
    default:
        if arrayElem(t) != nil {
            return Expr.array([])
        }
        if isDictionary(t) {
            return Expr(kind: .dict([], []))
        }
        return isNumeric(t) ? Expr(kind: isInteger(t) ? .int(0) : .float("0.0")) : nil
    }
}

func isSelfParam(_ p: FuncParam) -> Bool {
    if case .name(let n) = p.type.kind {
        return n == "Self"
    }
    return false
}

// `t` with an array's name for its elements in place of one of `names`, which
// a protocol has for them.
func ofElements(_ t: TypeRef, _ names: [String]) -> TypeRef {
    switch t.kind {
    case .name(let n) where names.contains(n):
        return TypeRef(kind: .name("Element"), at: t.at)
    case .optional(let w):
        return TypeRef(kind: .optional(ofElements(w, names)), at: t.at)
    case .array(let e):
        return TypeRef(kind: .array(ofElements(e, names)), at: t.at)
    default:
        return t
    }
}

// A member that does `body`.
func forwarder(
    _ kind: String, _ name: String, _ params: [FuncParam], _ ret: TypeRef?, _ body: Stmt, _ at: Int, _ end: Int
) -> FuncDecl {
    return FuncDecl(
        kind: kind, name: name, generics: [], params: params, isAsync: false, throwing: false, throwsType: nil,
        ret: ret, body: [body.placed(at, end: end)], at: at, nameAt: at, endAt: at, end: end)
}

extension Checker {
    // Declares the built-in members of the extended type `n` that the
    // requirements of the protocols `all` ask for. Calls use the built-in
    // ones (see `forwarded`).
    mutating func forwardRequirements(
        _ n: String, _ methods: inout [FuncDecl], _ all: [String], _ at: Int, _ end: Int
    ) {
        var new: [FuncDecl] = []
        // (Which properties there are does not depend on the type arguments.)
        var t = extendable(n) ?? .optional(.int)
        if n == "Array" {
            t = .array(.int)
        } else if n == "Dictionary" {
            t = .dict(.int, .int)
        }
        let me = Expr.selfRef.placed(at, end: end)
        for p in all {
            if p == "CustomStringConvertible" && n != "Optional" {
                let string = TypeRef.name("String").placed(at, end: end)
                let text = Expr.member(me, "description").placed(at, at, end: end)
                new.append(forwarder("getter", "description", [], string, Stmt.returnStmt(text), at, end))
            }
            guard let d = protocols[p] else {
                continue
            }
            // (The library knows which built-in types conform to its own.)
            let own = access.isUser(d.nameAt)
            for r in d.props where !r.settable {
                if r.isStatic ? !own || !hasOwnStatic(t, r.name) : builtinProperty(t, r.name) == nil {
                    continue
                }
                let base = r.isStatic ? Expr.name(n).placed(at, at, end: end) : me
                let value = Expr.member(base, r.name).placed(at, at, end: end)
                let kind = r.isStatic ? "staticGetter" : "getter"
                new.append(forwarder(kind, r.name, [], r.type, Stmt.returnStmt(value), at, end))
            }
            for r in d.funcs where own || r.kind == "normal" {
                if let body = forwardedBody(t, n, r, at, end) {
                    var f = forwarder(r.kind, r.name, r.params, r.ret, body, at, end)
                    f.isMutating = r.isMutating
                    new.append(f)
                }
            }
            if n == "Array" {
                let names = d.assoc.map { $0.name }.filter { $0 != "Index" }
                for k in 0..<new.count {
                    for i in 0..<new[k].params.count {
                        new[k].params[i].type = ofElements(new[k].params[i].type, names)
                    }
                    if let r = new[k].ret {
                        new[k].ret = ofElements(r, names)
                    }
                }
            }
        }
        for f in new {
            let labels = methodLabels(f)
            if !methods.contains(where: { $0.kind == f.kind && $0.name == f.name && methodLabels($0) == labels }) {
                forwarded.append("\(n) \(f.kind) \(f.name)(\(labelsText(labels)))")
                methods.append(f)
            }
        }
    }

    // What the member for the requirement `r` does, if the built-in type `t`,
    // called `n`, has it.
    func forwardedBody(_ t: Ty, _ n: String, _ r: FuncDecl, _ at: Int, _ end: Int) -> Stmt? {
        if !r.generics.isEmpty || r.params.contains(where: { $0.variadic }) {
            return nil
        }
        let me = Expr.selfRef.placed(at, end: end)
        let values = r.params.map { Expr.name($0.name).placed(at, at, end: end) }
        let params = r.params
        let isArray = n == "Array" || n == "Dictionary"
        if r.kind == "static" && params.count == 2 && isSelfParam(params[0]) && isSelfParam(params[1]) && !params[1].isInout {
            if params[0].isInout {
                // `static func += (a: inout Self, b: Self)`
                let op = String(r.name.dropLast())
                if !r.name.hasSuffix("=") || isComparison(op) || !hasOwnOperator(t, op) {
                    return nil
                }
                return Stmt.assign(values[0], r.name, values[1])
            }
            if hasOwnOperator(t, r.name) {
                return Stmt.returnStmt(Expr(kind: .binary(r.name, values[0], values[1])).placed(at, at, end: end))
            }
        }
        if params.contains(where: { $0.isInout }) {
            return nil
        }
        if r.kind == "static" && r.name == "prefix -" && params.count == 1 && isSelfParam(params[0]) && isNumeric(t) {
            return Stmt.returnStmt(Expr(kind: .unary("-", values[0])).placed(at, at, end: end))
        }
        if r.kind == "init" && params.isEmpty, let value = emptyValue(t) {
            return Stmt.assign(me, "=", value.placed(at, at, end: end))
        }
        let isPlain = params.first.map { $0.label ?? "" } == ""
        if r.kind == "init" && params.count == 1 && isPlain && (isNumeric(t) || n == "String"),
            case .name(let from) = params[0].type.kind, numericByName(from) != nil
        {
            // `init(_ value: Int)`
            let made = Expr.call(.name(n), [unlabeled(values[0])]).placed(at, at, end: end)
            return Stmt.assign(me, "=", made)
        }
        if r.kind == "getter" && params.count == 1 && isPlain && isArray {
            return Stmt.returnStmt(Expr(kind: .subscriptExpr(me, values[0])).placed(at, at, end: end))
        }
        if r.kind == "setter" && params.count == 2 && isPlain && isArray {
            return Stmt.assign(Expr(kind: .subscriptExpr(me, values[0])).placed(at, at, end: end), "=", values[1])
        }
        if r.kind == "normal" && isBuiltinMethod(n, r.name) {
            var args: [Arg] = []
            for (k, x) in params.enumerated() {
                args.append(Arg(label: x.label ?? "", value: values[k]))
            }
            let value = Expr.call(.method(me, r.name), args).placed(at, at, end: end)
            return r.ret == nil ? Stmt.expr(value) : Stmt.returnStmt(value)
        }
        return nil
    }
}

func isComparison(_ op: String) -> Bool {
    return ["==", "!=", "<", "<=", ">", ">="].contains(op)
}
