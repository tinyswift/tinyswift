// `fallthrough` in a `switch`: the statements of the next case take its
// place, so nothing after the parser knows of it. They would see this case's
// variables there, so a case that uses such names is refused. As
// src/fallthrough.rs.

// Whether `s` is `fallthrough`: the parser takes it for a name.
func isFallthrough(_ s: Stmt) -> Bool {
    if case .expr(let e) = s.kind, case .name("fallthrough") = e.kind {
        return true
    }
    return false
}

// The case that follows.
struct NextCase {
    let found: SwitchCase
    // The variables it declares, and one that this case does not.
    let binds: [String]
    let missing: String?

    // What `fallthrough` at `s` does, where `names` are declared.
    func stmts(_ names: [String], _ s: Stmt, _ tokens: [Token], _ end: Int) throws -> [Stmt] {
        if let name = missing {
            throw ParseError(
                message: "'fallthrough' from a case which doesn't bind variable '\(name)'", at: s.at, end: s.end)
        }
        if names.isEmpty {
            return found.body
        }
        var from = end
        while from > 0 && tokens[from - 1].at >= found.end {
            from -= 1
        }
        for name in names where mentions(tokens, from, end, name) {
            throw ParseError(
                message:
                "'fallthrough' to a case that uses the name '\(name)', which this one declares, is not supported yet",
                at: s.at, end: s.end)
        }
        return found.body
    }
}

func mentions(_ tokens: [Token], _ from: Int, _ to: Int, _ name: String) -> Bool {
    for i in from..<to {
        switch tokens[i].tok {
        case .ident(let n):
            if n == name {
                if i > from, case .punct(".") = tokens[i - 1].tok {
                    continue
                }
                return true
            }
        case .str(let parts):
            for p in parts {
                if case .interp(let inner) = p, mentions(inner, 0, inner.count, name) {
                    return true
                }
            }
        default:
            break
        }
    }
    return false
}

// Takes `fallthrough` out of the cases of a `switch`, which ends before
// token `end`.
struct Fallthrough {
    let tokens: [Token]
    let end: Int
    var next: NextCase? = nil

    mutating func cases(_ cases: [SwitchCase]) throws -> [SwitchCase] {
        var out = cases
        for i in stride(from: cases.count - 1, through: 0, by: -1) {
            let c = cases[i]
            var names: [String] = []
            for p in c.patterns {
                boundNames(p, &names)
            }
            next = nil
            if i + 1 < cases.count {
                var binds: [String] = []
                for p in cases[i + 1].patterns {
                    boundNames(p, &binds)
                }
                next = NextCase(found: out[i + 1], binds: binds, missing: binds.first { !names.contains($0) })
                names = names.filter { !binds.contains($0) }
            }
            out[i] = SwitchCase(
                patterns: c.patterns, guardExpr: c.guardExpr, body: try block(c.body, names, true), at: c.at, end: c.end)
        }
        return out
    }

    // `b` with what follows in place of `fallthrough`. `outer`: it is all
    // that its case does. `around` are declared around it.
    func block(_ b: [Stmt], _ around: [String], _ outer: Bool) throws -> [Stmt] {
        var out: [Stmt] = []
        var names = around
        for s in b {
            if !isFallthrough(s) {
                out.append(try inside(s, names))
                declaredNames(s, &names)
                continue
            }
            guard let next = next else {
                throw ParseError(
                    message: "'fallthrough' without a following 'case' or 'default' block", at: s.at, end: s.end)
            }
            out += try next.stmts(names, s, tokens, end)
            // What follows an `if` that falls through is not for the next case.
            if !outer {
                switch out[out.count - 1].kind {
                case .returnStmt, .throwStmt, .breakStmt, .continueStmt:
                    break
                default:
                    out.append(Stmt.breakStmt("").placed(s.at, end: s.end))
                }
            }
            return out
        }
        return out
    }

    func inside(_ s: Stmt, _ names: [String]) throws -> Stmt {
        var kind = s.kind
        switch s.kind {
        case .ifStmt(let conds, let then, let els):
            var other: [Stmt]? = nil
            if let b = els {
                other = try block(b, names, false)
            }
            var inner = names
            boundBy(conds, &inner)
            kind = .ifStmt(conds, try block(then, inner, false), other)
        case .guardStmt(let conds, let els):
            kind = .guardStmt(conds, try block(els, names, false))
        case .block(let body):
            kind = .block(try block(body, names, false))
        case .doCatch(let body, let catches):
            let done = try block(body, names, false)
            var new: [CatchClause] = []
            for c in catches {
                var inner = names
                if let p = c.pattern {
                    boundNames(p, &inner)
                } else {
                    inner.append("error")
                }
                new.append(
                    CatchClause(
                        type: c.type, pattern: c.pattern, guardExpr: c.guardExpr, body: try block(c.body, inner, false),
                        at: c.at, thrown: c.thrown))
            }
            kind = .doCatch(done, new)
        default:
            return s
        }
        return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end)
    }
}

// Adds the names that `s` declares for the statements after it.
func declaredNames(_ s: Stmt, _ out: inout [String]) {
    switch s.kind {
    case .varDecl(_, let name, _, _):
        out.append(name)
    case .tupleDecl(_, let names, _):
        out += names
    case .guardStmt(let conds, _):
        boundBy(conds, &out)
    case .localFunc(let f):
        out.append(f.name)
    default:
        break
    }
}

// `stmts`, in a scope of their own if they declare one of `names` anew:
// `case .some(let x): let x = x + 1`.
func apart(_ stmts: [Stmt], _ names: [String]) -> [Stmt] {
    var own: [String] = []
    for s in stmts {
        declaredNames(s, &own)
    }
    if stmts.isEmpty || !own.contains(where: { names.contains($0) }) {
        return stmts
    }
    return [Stmt(kind: .block(stmts), at: stmts[0].at, end: stmts[stmts.count - 1].end)]
}

func boundBy(_ conds: [Cond], _ out: inout [String]) {
    for c in conds {
        switch c {
        case .expr:
            break
        case .bind(_, let name, _, _):
            out.append(name)
        case .match(let p, _):
            boundNames(p, &out)
        }
    }
}

// Adds the names that `p` declares.
func boundNames(_ p: Pattern, _ out: inout [String]) {
    switch p.kind {
    case .bind(_, let name):
        out.append(name)
    case .enumCase(_, _, _, let ps), .tuple(let ps):
        for x in ps {
            boundNames(x, &out)
        }
    case .optionalSome(let x), .cast(let x, _):
        boundNames(x, &out)
    default:
        break
    }
}
