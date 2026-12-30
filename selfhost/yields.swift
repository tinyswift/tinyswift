// `_read` and `_modify`: accessors that `yield` a place instead of giving
// back a copy. A `_read` is a getter whose `yield x` returns `x`, and a
// `_modify` a setter whose `yield &x` is `x = $yielded`: what a change of
// the property writes back.

// The setter's parameter.
let yielded = "$yielded"

extension Parser {
    // The body of a `_read` or `_modify` accessor.
    mutating func yieldingBody(_ kind: String) throws -> [Stmt] {
        let start = here()
        let (outer, places) = (yielding, yieldsAt)
        yielding = kind
        yieldsAt = []
        defer { yielding = outer }
        let body = try functionBody()
        let own = yieldsAt
        yieldsAt = places + own
        // (One that stops the program gives nothing.)
        var stops = false
        if let last = body.last, case .expr(let e) = last.kind, case .call(.name(let n), _) = e.kind {
            stops = n == "fatalError" || n == "preconditionFailure"
        }
        if own.isEmpty && !stops {
            throw ParseError(message: "accessor must yield before returning", at: start)
        }
        return body
    }

    // `yield x` in a `_read` accessor, or `yield &x` in a `_modify` one.
    mutating func yieldStmt() throws -> Stmt {
        let start = here()
        _ = bump()
        var s = Stmt.returnStmt(nil)
        if yielding == "modify" {
            try expect("&", "before what is changed")
            let target = try unary()
            s = .assign(target, "=", Expr.name(yielded).placed(like: target))
        } else {
            s = .returnStmt(try expr())
        }
        let end = lastEnd()
        yieldsAt.append(start)
        try endOfStmt()
        return s.placed(start, end: end)
    }

    // The body of a `_read`, whose `yield`s are `return`s now: what follows
    // one runs before the function returns.
    func settled(_ body: [Stmt]) throws -> [Stmt] {
        guard let i = body.firstIndex(where: { yields($0) }), i + 1 < body.count else {
            return body
        }
        let s = body[i]
        if yieldsAt.contains(s.at), let again = body[(i + 1)...].first(where: { yields($0) }) {
            throw ParseError(message: "accessor must not yield more than once", at: again.at, end: again.end)
        }
        guard case .returnStmt(let value) = s.kind else {
            throw ParseError(
                message: "code after a statement with a 'yield' in it is not supported yet", at: s.at, end: s.end)
        }
        var out = Array(body[..<i])
        out.append(Stmt.varDecl(false, "$read", nil, value).placed(like: s))
        out += body[(i + 1)...]
        out.append(Stmt.returnStmt(Expr.name("$read").placed(s.at, end: s.end)).placed(like: s))
        return out
    }

    // Whether `s` is a `yield`, or has one inside.
    func yields(_ s: Stmt) -> Bool {
        return yieldsAt.contains { s.at <= $0 && $0 < s.end }
    }
}
