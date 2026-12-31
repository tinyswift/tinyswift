// What an empty literal that a closure fills is a value of, as in
// src/sema/accumulators.rs.
//
// In `words.reduce(into: [:]) { $0[$1, default: 0] += 1 }` nothing but the
// closure says that `[:]` is a `[String: Int]`. The first statement that puts
// something into the closure's first parameter does: a copy of the closure
// that returns the key and the value there has their types.

extension Checker {
    // For a closure's parameter type `(inout R, E) -> Void` whose `R` is not
    // known: `R`, and the empty literal among `args` that is passed for one.
    func unknownLiteral(_ p: TypeRef, _ g: FuncDecl, _ args: [Arg], _ bound: [String: Ty]) -> (String, Expr)? {
        guard case .function(let takes, _, _) = p.kind, let first = takes.first, case .generic("inout", let of) = first.kind,
            case .name(let r) = of[0].kind, bound[r] == nil, g.generics.contains(where: { $0.name == r })
        else {
            return nil
        }
        for k in 0..<args.count {
            if isEmptyLiteral(args[k].value), case .name(r) = g.params[k].type.kind {
                return (r, args[k].value)
            }
        }
        return nil
    }

    // The type of the empty literal `literal` next to `closure`, whose type
    // is `takes`.
    mutating func filledLiteral(_ literal: Expr, _ closure: Expr, _ takes: Ty) -> Ty? {
        guard case .closure(let c) = closure.kind, case .function(let params, _, let effects) = takes, params.count >= 2,
            !params[1...].contains(where: { hasUnknown($0) })
        else {
            return nil
        }
        var isDict = false
        if case .dict = literal.kind {
            isDict = true
        }
        let filling = Filling(name: c.params.first?.name ?? "$0", isDict: isDict)
        guard let body = filling.cut(c.body) else {
            return nil
        }
        var probe = c
        probe.body = body
        probe.ret = nil
        nonescapingArg = true
        let types = [Ty.int] + Array(params[1...])
        let t = try? expr(Expr.closure(probe).placed(like: closure), .function(types, .unknown, effects))
        nonescapingArg = false
        guard let found = t, case .function(_, let ret, _) = found else {
            return nil
        }
        if !isDict {
            return arrayElem(ret) == nil ? nil : ret
        }
        guard case .tuple(_, let parts) = ret, parts.count == 2, let v = arrayElem(parts[1]), isHashable(parts[0]) else {
            return nil
        }
        return .dict(parts[0], v)
    }
}

// The closure's first parameter, and whether that is a dictionary.
struct Filling {
    let name: String
    let isDict: Bool

    // `body` up to the first statement that puts something into the
    // parameter, which becomes a `return` of `(key, [value])` or `[element]`.
    func cut(_ body: [Stmt]) -> [Stmt]? {
        for (i, s) in body.enumerated() {
            let before = Array(body[0..<i])
            if let e = told(s) {
                return before + [.returnStmt(e)]
            }
            var inside: Stmt? = nil
            switch s.kind {
            case .ifStmt(let conds, let then, let otherwise):
                if let b = cut(then) {
                    inside = .ifStmt(conds, b, nil)
                } else if let rest = otherwise, let b = cut(rest) {
                    inside = .ifStmt(conds, [], b)
                }
            case .forEach(let names, let isTuple, let sequence, let b):
                if let b = cut(b) {
                    inside = .forEach(names, isTuple, sequence, b)
                }
            case .whileStmt(let conds, let b):
                if let b = cut(b) {
                    inside = .whileStmt(conds, b)
                }
            case .block(let b):
                if let b = cut(b) {
                    inside = .block(b)
                }
            case .forRange(let name, let from, let to, let closed, let b):
                if let b = cut(b) {
                    inside = .forRange(name, from, to, closed, b)
                }
            default:
                break
            }
            if var x = inside {
                x.at = s.at
                x.namesAt = s.namesAt
                return before + [x, .expr(.call(.name("fatalError"), []))]
            }
        }
        return nil
    }

    func isName(_ e: Expr) -> Bool {
        if case .name(name) = e.kind {
            return true
        }
        return false
    }

    // The key and the default (if any) of `$0[key]` or `$0[key, default: d]`.
    func place(_ e: Expr) -> (Expr, Expr?)? {
        switch e.kind {
        case .subscriptExpr(let base, let key) where isName(base):
            return (key, nil)
        case .subscriptDefault(let base, let key, let d) where isName(base):
            return (key, d)
        default:
            return nil
        }
    }

    func pair(_ key: Expr, _ values: [Expr]) -> Expr {
        return .tuple(["", ""], [key, .array(values)])
    }

    // The values that tell the type of a dictionary's: its default, and, if
    // that is a literal, `more`.
    func values(_ d: Expr?, _ more: Expr) -> [Expr] {
        guard let d = d else {
            return [more]
        }
        let literal = isLiteral(d) || isEmptyLiteral(d) || isStrLiteral(d)
        return literal && !isEmptyLiteral(more) ? [d, more] : [d]
    }

    // What the statement `s` puts into the parameter.
    func told(_ s: Stmt) -> Expr? {
        switch s.kind {
        case .assign(let target, let op, let value):
            if isDict, let (key, d) = place(target), op == "=" || d != nil {
                return pair(key, values(d, value))
            }
            // `$0 += values`
            return isName(target) && op != "=" ? value : nil
        case .expr(let e):
            guard case .call(.method(let base, let m), let args) = e.kind else {
                return nil
            }
            var added = Expr.array([])
            if m == "append" && args.count == 1 {
                added = args[0].label.isEmpty ? .array([args[0].value]) : args[0].value
            } else if m == "insert" && args.count == 2 {
                added = .array([args[0].value])
            }
            // `$0[key, default: []].append(value)`
            if isDict, let (key, d) = place(base), let given = d {
                return pair(key, values(given, added))
            }
            return isName(base) && !isDict && !isEmptyLiteral(added) ? added : nil
        default:
            return nil
        }
    }
}
