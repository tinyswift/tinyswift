// `case p where try f(x):` and `repeat { } while try f()`: conditions that
// can throw, in places where nothing can be done before them, ported from
// src/sema/throwing_guards.rs.

// `if !(c) { then }`
func unlessHolds(_ c: Expr, _ then: [Stmt]) -> Stmt {
    let not = Expr.unary("!", Expr.paren(c).placed(like: c)).placed(like: c)
    return Stmt.ifStmt([.expr(not)], then, nil).placed(c.at, end: c.end)
}

// `b`, with each `break` in it that leaves the statement around it leaving
// the one named `label`; nil if a `continue` there goes on with a loop.
func leaving(_ b: [Stmt], _ label: String, _ breaks: Bool) -> [Stmt]? {
    var out: [Stmt] = []
    for s in b {
        var made: Stmt? = s
        switch s.kind {
        case .breakStmt("") where breaks:
            made = Stmt.breakStmt(label).placed(like: s)
        case .continueStmt(""):
            return nil
        case .ifStmt(let conds, let then, let els):
            guard let a = leaving(then, label, breaks), let b = leaving(els ?? [], label, breaks) else {
                return nil
            }
            made = Stmt.ifStmt(conds, a, els == nil ? nil : b).placed(like: s)
        case .guardStmt(let conds, let els):
            made = leaving(els, label, breaks).map { Stmt.guardStmt(conds, $0).placed(like: s) }
        case .block(let b):
            made = leaving(b, label, breaks).map { Stmt.block($0).placed(like: s) }
        case .deferStmt(let b):
            made = leaving(b, label, breaks).map { Stmt.deferStmt($0).placed(like: s) }
        case .doCatch(let body, let catches):
            guard let b = leaving(body, label, breaks) else {
                return nil
            }
            var all: [CatchClause] = []
            for c in catches {
                guard let b = leaving(c.body, label, breaks) else {
                    return nil
                }
                var one = c
                one.body = b
                all.append(one)
            }
            made = Stmt.doCatch(b, all).placed(like: s)
        case .switchStmt(let subject, let cases):
            var all: [SwitchCase] = []
            for c in cases {
                guard let b = leaving(c.body, label, false) else {
                    return nil
                }
                all.append(SwitchCase(patterns: c.patterns, guardExpr: c.guardExpr, body: b, at: c.at, end: c.end))
            }
            made = Stmt.switchStmt(subject, all).placed(like: s)
        case .labeled(let name, let body):
            made = leaving([body], label, breaks).map { Stmt.labeled(name, $0[0]).placed(like: s) }
        default:
            break
        }
        guard let m = made else {
            return nil
        }
        out.append(m)
    }
    return out
}

extension Checker {
    // `s`, rewritten if it has such a condition.
    func withThrowingGuards(_ s: Stmt) -> Stmt {
        let label = "$again\(s.at)"
        let always = Cond.expr(Expr.bool(true).placed(s.at, end: s.end))
        switch s.kind {
        case .repeatWhile(let body, let cond) where containsTry(cond):
            guard let inner = leaving(body, label, true) else {
                return s
            }
            let end = Stmt.breakStmt(label).placed(like: s)
            let again = Stmt.whileStmt([always], [Stmt.block(inner).placed(like: s), unlessHolds(cond, [end])])
            return Stmt.labeled(label, again.placed(like: s)).placed(like: s)
        case .switchStmt(let subject, let cases):
            if !cases.contains(where: { $0.guardExpr != nil && containsTry($0.guardExpr!) }) {
                return s
            }
            let from = "$from\(s.at)"
            var all: [SwitchCase] = []
            for (k, c) in cases.enumerated() {
                guard var body = leaving(c.body, label, true) else {
                    return s
                }
                var condition = c.guardExpr
                if let g = c.guardExpr {
                    let variable = Expr.name(from).placed(like: g)
                    let number = Expr.int(k + 1).placed(like: g)
                    let left = Expr.binary("<", variable, number).placed(like: g)
                    if containsTry(g) {
                        let next = Stmt.assign(variable, "=", number).placed(g.at, end: g.end)
                        let again = Stmt.continueStmt(label).placed(g.at, end: g.end)
                        body.insert(unlessHolds(g, [next, again]), at: 0)
                        condition = left
                    } else {
                        condition = Expr.binary("&&", left, g).placed(like: g)
                    }
                }
                // (What ends already needs no `break`.)
                if !never.blockExits(body) {
                    body.append(Stmt.breakStmt(label).placed(c.at, end: c.end))
                }
                all.append(SwitchCase(patterns: c.patterns, guardExpr: condition, body: body, at: c.at, end: c.end))
            }
            var out: [Stmt] = []
            var value = subject
            switch subject.kind {
            case .name, .selfRef:
                break
            default:
                value = Expr.name("$value\(s.at)").placed(like: subject)
                out.append(hiddenVariable(false, "$value\(s.at)", subject, s))
            }
            out.append(hiddenVariable(true, from, Expr.int(0).placed(s.at, end: s.end), s))
            let again = Stmt.whileStmt([always], [Stmt.switchStmt(value, all).placed(like: s)]).placed(like: s)
            out.append(Stmt.labeled(label, again).placed(like: s))
            return Stmt.block(out).placed(like: s)
        default:
            return s
        }
    }

    func hiddenVariable(_ mutable: Bool, _ name: String, _ value: Expr, _ s: Stmt) -> Stmt {
        var d = Stmt.varDecl(mutable, name, nil, value).placed(like: s)
        d.namesAt = [s.at]
        return d
    }
}
