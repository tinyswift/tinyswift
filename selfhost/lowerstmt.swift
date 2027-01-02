// Lowers statements to tinyIR (see lower.swift).

extension Lower {
    func block(_ stmts: [Stmt]) throws {
        push()
        try statements(stmts)
        try pop()
    }

    func stmt(_ s0: Stmt) throws {
        // Nothing runs after a jump.
        if f.dead {
            return
        }
        let s = c.withoutValue(s0)
        let label = nextLabel
        nextLabel = ""
        switch s.kind {
        case .varDecl(let mutable, let name, let ty, let initial):
            try variable(mutable, name, ty, initial, s.branches)
        case .tupleDecl(let mutable, let names, let e):
            let v = own(try lower(e, nil))
            guard case .tuple(_, let ts) = v.ty else {
                throw missing("this declaration")
            }
            var parts: [Val] = []
            for k in 0..<names.count {
                parts.append(own(Val(id: load(ts[k], v.id, 16 + 8 * k), ty: ts[k])))
            }
            drop(v)
            for k in 0..<names.count {
                try declare(names[k], parts[k], mutable)
            }
        case .assign(let target, let o, let value):
            if o == "=", case .tuple(_, let targets) = target.kind {
                let v = own(try lower(value, nil))
                guard case .tuple(_, let ts) = v.ty else {
                    throw missing("this assignment")
                }
                for k in 0..<targets.count {
                    let part = Val(id: load(ts[k], v.id, 16 + 8 * k), ty: ts[k], risk: 1)
                    if case .name("_") = targets[k].kind {
                        continue
                    }
                    try assignment(targets[k], "=", held(part))
                }
                drop(v)
            } else {
                try assignment(target, o, value)
            }
        case .expr(let e):
            try expression(e)
        case .ifStmt(let conds, let then, let els):
            let depth = f.env.count
            if !label.isEmpty {
                enter(Loop(label: label, isLoop: false, unlabeled: false, scopes: scopes.count, depth: depth))
            }
            push()
            let no = try self.conds(conds)
            try block(then)
            try pop()
            let end = edge()
            _ = join(no, depth)
            if let b = els {
                try block(b)
            }
            _ = join([end, edge()], depth)
            if !label.isEmpty {
                leaveBlock()
            }
        case .guardStmt(let conds, let els):
            try guardStmt(conds, els)
        case .whileStmt(let conds, let body):
            enter(Loop(label: label, isLoop: true, unlabeled: true, scopes: scopes.count, depth: f.env.count))
            let head = startLoop()
            push()
            let no = try self.conds(conds)
            try block(body)
            try pop()
            nextRound(head, [])
            leaveLoop(no)
        case .repeatWhile(let body, let cond):
            enter(Loop(label: label, isLoop: true, unlabeled: true, scopes: scopes.count, depth: f.env.count))
            let head = startLoop()
            try block(body)
            continueHere()
            var no: [Edge] = []
            if !f.dead {
                no = try test(cond)
            }
            nextRound(head, [])
            leaveLoop(no)
        case .forRange(let name, let lo, let hi, let closed, let body):
            var lt = try typeOf(lo, nil)
            if isLiteral(lo) && !isLiteral(hi) {
                lt = try typeOf(hi, nil)
            }
            if c.counts(lt) {
                try stmt(eachStep(name, lo, hi, closed, body, s))
                return
            }
            let first = try value(lo, lt)
            let last = try value(hi, lt)
            check(binary("Bool", "le", first.id, last.id), "Range requires lowerBound <= upperBound")
            try count(label, name, first, last, closed, body)
        case .forEach(let vars, let tuple, let seq, let body):
            try forEach(label, vars, tuple, seq, body)
        case .returnStmt(let e):
            guard let x = e else {
                try leave(voidVal)
                return
            }
            if case .void = f.ret {
                drop(try lower(x, nil))
                try leave(voidVal)
                return
            }
            try leave(own(try value(x, f.ret)))
        case .breakStmt(let name):
            try jump(name, true)
        case .continueStmt(let name):
            try jump(name, false)
        case .labeled(let name, let inner):
            nextLabel = name
            try stmt(inner)
        case .deferStmt(let b):
            scopes[scopes.count - 1].defers.append(b)
        case .block(let b):
            if label.isEmpty {
                try block(b)
            } else {
                enter(Loop(label: label, isLoop: false, unlabeled: false, scopes: scopes.count, depth: f.env.count))
                try block(b)
                leaveBlock()
            }
        case .switchStmt(let subject, let cases):
            try switchStmt(label, subject, cases)
        case .throwStmt(let e):
            let v = try coerce(lower(e, c.throwCtx[c.throwCtx.count - 1].ty ?? f.errorType), anyError)
            storeError(own(v).id)
            try propagate()
        case .doCatch(let body, let catches):
            try doCatch(body, catches)
        case .localFunc(let d):
            try localFunction(d)
        }
    }

    func variable(_ mutable: Bool, _ name: String, _ ty: TypeRef?, _ initial: Expr?, _ branches: [Stmt]) throws {
        if let e = initial, !c.userTask, case .asyncLet(let value) = e.kind {
            try c.asyncLet(name, ty, value, 0)
            let t = c.asyncTask[0]
            let task = try lower(.call(.name(t.start), [Arg(label: "operation", value: .closure(t.operation))]), nil)
            try declare("task of " + name, task, false)
            // Its scope ends once the task has.
            let end = Expr.call(.method(.name("task of " + name), "__end"), [])
            scopes[scopes.count - 1].defers.append([Stmt(kind: .expr(end), at: e.at)])
            return
        }
        var value = initial
        var annotated = ty
        if let e = initial, let t = ty {
            let (whole, own) = try c.bindUnbound(t, e)
            (annotated, value) = (whole, own)
        }
        var want: Ty? = nil
        if let t = annotated {
            want = try c.resolveValue(t)
        }
        if want == nil, isBuilt(name), !branches.isEmpty {
            want = try c.builtType(name, branches[0])
        }
        guard let e = value else {
            if want == nil {
                want = try c.branchType(branches[0])
            }
            // Assigned later, and until then something that can be released.
            var v = Val(id: -1, ty: want!, owned: true)
            if let inner = optionalInner(v.ty) {
                v = nilValue(inner)
            } else {
                v.id = zero(v.ty)
            }
            try declare(name, v, true)
            c.implicitVariable(name, ty)
            return
        }
        if case .member(_, "mutableSpan") = e.kind {
            f.declaresSpan = true
        }
        var v = try valued(e, want)
        f.declaresSpan = false
        if let w = want {
            v = try coerce(v, w)
        }
        try declare(name, v, mutable)
        c.implicitVariable(name, ty)
    }

    func expression(_ e: Expr) throws {
        if case .name(let n) = e.kind, n.hasPrefix(dropPrefix) {
            dropHeld(String(n.dropFirst(dropPrefix.count)))
            return
        }
        let e = (try? c.chaining(e)) ?? e
        if let s = c.selfType, !c.initsObject(s), let value = c.delegated(e, s) {
            let around = c.enter(e)
            defer { c.access.place = around }
            try assignment(.selfRef, "=", value)
            return
        }
        switch e.kind {
        case .paren(let x):
            try expression(x)
            return
        case .tryExpr("optional", let call):
            let all = CatchClause(type: nil, pattern: nil, guardExpr: nil, body: [])
            try doCatch([.expr(.tryExpr("plain", call))], [all])
            return
        default:
            break
        }
        drop(try lower(e, nil))
    }

    // ---- assignments -----------------------------------------------------

    func assignment(_ written: Expr, _ o: String, _ value: Expr) throws {
        let written = c.withDynamicMember(c.withPlainPath(written))
        let target = o == "=" ? c.withForced(written) : c.forced(written)
        if case .optional(let inner) = target.kind {
            try chainedAssignment(inner, o, value)
            return
        }
        if o == "=", let call = c.sliceAssignment(target, value) {
            drop(try lower(call, nil))
            return
        }
        if let call = try c.ownAssignment(target, o, value) {
            drop(try lower(call, nil))
            return
        }
        if let call = c.staticSet(target, o, value) {
            drop(try lower(call, nil))
            return
        }
        let tt = try typeOf(target, nil)
        let value = o == "+=" ? c.arrayOfSequence(tt, value) ?? value : value
        // What a place in a value being replaced refers to goes last.
        let start = f.env.count
        push()
        let p = try place(target)
        if o == "=" {
            let v = own(try self.value(value, tt, after: p.holds))
            try assign(p, v)
        } else {
            let name = String(o.dropLast())
            let isShift = name.hasSuffix("<<") || name.hasSuffix(">>")
            let v = hold(try self.value(value, isShift ? nil : tt, after: p.holds))
            used(storage(p), true)
            let at = try open(p, p.steps.count)
            let old = readSlot(at.slot, tt)
            var new = old.id
            switch tt {
            case .string:
                new = append(old.id, v.id)
            case .array(let elem):
                new = try libraryRaw("__arrAppendAll", [elem], [old.id, v.id])[0]
            default:
                new = binary(irType(tt), arithmetic[name]!, old.id, isShift ? shiftAmount(v) : v.id)
            }
            writeSlot(at.slot, new)
            try close(at)
            drop(v)
            releaseHeld(p)
        }
        try pop()
        while f.env.count > start {
            f.env.removeLast()
        }
    }

    // `a?.b = v`: `if let t = a { t.b = v }`, writing a struct back.
    func chainedAssignment(_ target: Expr, _ o: String, _ value: Expr) throws {
        c.chainedCount += 1
        let name = "chained \(c.chainedCount)"
        guard let taken = c.takeBound(target, name) else {
            throw missing("this assignment")
        }
        let (rest0, base) = taken
        let rest = c.containsBind(rest0) ? Expr.optional(rest0) : rest0
        let depth = f.env.count
        let v = try lower(base, nil)
        let none = branch(isSome(v))
        let x = payload(v)
        var isClass = false
        if case .named(let n) = x.ty {
            isClass = info(n).isClass
        } else if case .pointer = x.ty {
            isClass = true
        }
        if case .name = rest.kind {
            // `a? = b` changes `a` itself.
            isClass = false
        }
        push()
        try declare(name, own(x), !isClass)
        try assignment(rest, o, value)
        if !isClass {
            try assignment(base, "=", .name(name))
        }
        try pop()
        _ = join([none, edge()], depth)
    }

    // ---- conditions ------------------------------------------------------

    // Goes on where all of `cs` hold, with what they bind declared in the
    // innermost scope; the result is where one doesn't.
    func conds(_ cs: [Cond]) throws -> [Edge] {
        var no: [Edge] = []
        for cond in cs {
            switch cond {
            case .expr(let e):
                no += try leaving(test(e))
            case .bind(let mutable, let name, let e, _):
                let v = try valued(e, nil)
                no += try leaving([branch(isSome(v))])
                try declare(name, payload(v), mutable)
            case .match(let p, let e):
                var v = subject(own(try valued(onlyCasts([p]) ? told(e) : e, nil)))
                if c.isNoncopyable(v.ty) {
                    // The names take their parts over.
                    v.risk = 1
                }
                no += try matching(p, v, nil)
            }
        }
        return no
    }

    // `edges`, which leave the innermost scope.
    func leaving(_ edges: [Edge]) throws -> [Edge] {
        if scopes[scopes.count - 1].locals.isEmpty {
            return edges
        }
        let here = edge()
        var out: [Edge] = []
        for e in edges {
            resume(e)
            try unwind(scopes.count - 1)
            out.append(edge())
        }
        resume(here)
        return out
    }

    // A value to match patterns with, which the innermost scope releases.
    func subject(_ v: Val) -> Val {
        if v.risk == 0 && !(v.owned && isCounted(v.ty)) && !c.isNoncopyable(v.ty) {
            return v
        }
        // A `switch` borrows a noncopyable value and its parts, which stay
        // until its end even if a case consumes or replaces the variable.
        var held = own(!v.owned && c.isNoncopyable(v.ty) ? borrowed(v) : v)
        _ = local("", held, false)
        held.owned = false
        return held
    }

    // Goes on where `v` matches, with the names declared.
    func matching(_ p: Pattern, _ v: Val, _ guardExpr: Expr?) throws -> [Edge] {
        var bound: [Bound] = []
        var no = try leaving(pattern(p, v, &bound))
        for b in bound {
            try declare(b.name, b.value, b.mutable)
        }
        if let g = guardExpr {
            no += try leaving(test(g))
        }
        return no
    }

    // Goes on where the condition that `make` gives for a name of `v` holds.
    func tested(_ p: Pattern, _ v: Val, _ make: (Expr) -> Expr) throws -> [Edge] {
        let name = "$match\(f.env.count)_\(p.at)"
        try declare(name, v, false)
        return try test(make(Expr.name(name).placed(p.at, end: p.end)))
    }

    // Tests `v` against `p`: goes on where it matches.
    func pattern(_ p: Pattern, _ v: Val, _ bound: inout [Bound]) throws -> [Edge] {
        switch p.kind {
        case .wildcard:
            return []
        case .bind(let mutable, let name):
            bound.append(Bound(name: name, mutable: mutable, value: v))
            return []
        case .optionalSome(let sub):
            var no = [branch(isSome(v))]
            let inner = payload(v)
            no += try pattern(sub, inner, &bound)
            return no
        case .cast(let sub, let ref):
            if try c.isCase(sub) && same(c.resolveValue(ref), v.ty) {
                return try pattern(sub, v, &bound)
            }
            if optionalInner(v.ty) != nil {
                var no = [branch(isSome(v))]
                let inner = payload(v)
                no += try pattern(p, inner, &bound)
                return no
            }
            let target = try c.resolveValue(ref)
            var no = [branch(callRaw(typeTest(target), [v.id], ["Bool"])[0])]
            no += try pattern(sub, unwrapped(v, target), &bound)
            return no
        case .tuple(let subs):
            guard case .tuple(_, let ts) = v.ty else {
                throw missing("this pattern")
            }
            var no: [Edge] = []
            for k in 0..<subs.count {
                let x = Val(id: load(ts[k], v.id, 16 + 8 * k), ty: ts[k], risk: v.risk)
                no += try pattern(subs[k], x, &bound)
            }
            return no
        case .expr(let e):
            if isNilLiteral(e) && optionalInner(v.ty) != nil {
                let some = isSome(v)
                return [branch(op("Bool", "not %\(some)"))]
            }
            if c.matchedByOperator(e, v.ty) {
                return try tested(p, v) { c.matchTest(e, $0) }
            }
            if let inner = optionalInner(v.ty), same(try c.expr(e, isLiteral(e) ? inner : v.ty), inner) {
                return try pattern(Pattern(kind: .optionalSome(p), at: p.at, end: p.end), v, &bound)
            }
            let x = try value(e, v.ty)
            let same = try equal(x, v)
            drop(x)
            return [branch(same)]
        case .range(let lo, let hi, let closed):
            if same(v.ty, scalarType) {
                return try tested(p, v) { rangeTest(lo, hi, closed, $0) }
            }
            var no: [Edge] = []
            for (b, o) in [(lo, ">="), (hi, closed ? "<=" : "<")] where !isNoBound(b) {
                let x = Val(id: v.id, ty: v.ty)
                no.append(branch(try operate(o, x, try value(b, v.ty), .bool).id))
            }
            return no
        case .enumCase(let type, let name, _, let subs):
            if let e = c.staticPattern(type, name, v.ty), subs.isEmpty {
                return try pattern(Pattern(kind: .expr(e.placed(p.at, end: p.end)), at: p.at, end: p.end), v, &bound)
            }
            if case .existential = v.ty, !type.isEmpty {
                return try pattern(p.casting(type), v, &bound)
            }
            if optionalInner(v.ty) != nil {
                if let sub = optionalSub(p) {
                    var no = [branch(isSome(v))]
                    let inner = payload(v)
                    no += try pattern(sub, inner, &bound)
                    return no
                }
                if isNonePattern(p) {
                    let some = isSome(v)
                    return [branch(op("Bool", "not %\(some)"))]
                }
                // `case .a` for an optional enum.
                var no = [branch(isSome(v))]
                let inner = payload(v)
                no += try pattern(p, inner, &bound)
                return no
            }
            guard case .named(let n) = v.ty, let k = caseNamed(info(n), name) else {
                throw missing("this pattern")
            }
            let index = 2 + caseIndex(n, name)
            if k.payload.isEmpty && !(flat && isFlat(v.ty)) {
                return [branch(binary("Bool", "eq", v.id, int(index)))]
            }
            var tag = v.id
            if let t = tags[v.id] {
                tag = t
            } else {
                tag = self.tag(v)
            }
            var no = [branch(binary("Bool", "eq", tag, int(index)))]
            let start = payloadStart(n, name)
            for i in 0..<subs.count {
                if case .wildcard = subs[i].kind {
                    continue
                }
                var x = Val(id: load(k.payload[i], v.id, start + 8 * i), ty: k.payload[i], risk: v.risk)
                if v.risk > 0 {
                    x = movable(x, .memory(v.id, start + 8 * i))
                }
                no += try pattern(subs[i], x, &bound)
            }
            return no
        }
    }

    func guardStmt(_ conds: [Cond], _ els: [Stmt]) throws {
        let depth = f.env.count
        push()
        let no = try self.conds(conds)
        let bound = scopes.removeLast()
        let infos = c.scopes.removeLast()
        let here = edge()
        // The names are not visible in the `else` block.
        let live = f.live
        while f.live.count > depth {
            f.live.removeLast()
        }
        _ = join(no, depth)
        try block(els)
        terminate("unreachable")
        resume(here)
        f.live = live
        if scopes.count > 1 {
            let last = scopes.count - 1
            scopes[last].locals += bound.locals
            for (n, uid) in bound.names {
                scopes[last].names[n] = uid
                c.scopes[last][n] = infos[n]
            }
            return
        }
        for (n, uid) in bound.names {
            let l = locals[uid]
            var v = read(uid)
            v.owned = l.owned && !l.cell
            guardGlobals.append((n, l.ty))
            try declare(n, v, l.mutable)
        }
        // The values matched, which the names have parts of.
        var named: [Int] = []
        for (_, uid) in bound.names {
            named.append(uid)
        }
        for uid in bound.locals where !named.contains(uid) && locals[uid].owned && isCounted(locals[uid].ty) {
            release(raw(uid))
        }
        while f.env.count > depth {
            f.env.removeLast()
            f.live.removeLast()
        }
    }

    // ---- loops -----------------------------------------------------------

    func enter(_ l: Loop) {
        f.loops.append(l)
    }

    // Starts a loop's first block: variables that may change get new values
    // in it.
    func startLoop() -> Int {
        let b = newBlock()
        var args: [Int] = []
        var params: [String] = []
        var env = f.env
        for k in 0..<f.env.count {
            let l = locals[f.live[k]]
            if l.mutable && !l.cell {
                let p = fresh()
                params.append("%\(p): \(irType(l.ty))")
                args.append(f.env[k])
                env[k] = p
            }
        }
        terminate("jump b\(b)" + (args.isEmpty ? "" : "(\(list(args)))"))
        f.blocks[b].params = params.joined(separator: ", ")
        f.cur = b
        f.env = env
        return b
    }

    // Where `continue` goes.
    func continueHere() {
        let l = f.loops[f.loops.count - 1]
        _ = join(l.continues + [edge()], l.depth)
        f.loops[f.loops.count - 1].continues = []
    }

    // Goes back to the loop's first block.
    func nextRound(_ head: Int, _ unused: [Int]) {
        continueHere()
        if f.dead {
            terminate("unreachable")
            return
        }
        var args: [Int] = []
        for k in 0..<f.env.count {
            let l = locals[f.live[k]]
            if l.mutable && !l.cell {
                args.append(f.env[k])
            }
        }
        terminate("jump b\(head)" + (args.isEmpty ? "" : "(\(list(args)))"))
        startDead()
    }

    func leaveLoop(_ no: [Edge]) {
        let l = f.loops.removeLast()
        _ = join(no + l.breaks, l.depth)
    }

    // The end of a labeled statement or `switch`.
    func leaveBlock() {
        let l = f.loops.removeLast()
        _ = join(l.breaks + [edge()], l.depth)
    }

    // `break` or `continue`.
    func jump(_ label: String, _ isBreak: Bool) throws {
        var k = f.loops.count - 1
        while k >= 0 {
            let l = f.loops[k]
            if label.isEmpty ? (isBreak ? l.unlabeled : l.isLoop) : l.label == label {
                break
            }
            k -= 1
        }
        if k < 0 {
            throw missing("this jump")
        }
        try unwind(f.loops[k].scopes)
        if isBreak {
            f.loops[k].breaks.append(edge())
        } else {
            f.loops[k].continues.append(edge())
        }
        startDead()
    }

    // `for name in first..<last` (or `...last`).
    func count(_ label: String, _ name: String, _ first: Val, _ last: Val, _ closed: Bool, _ body: [Stmt])
    throws
    {
        let t = first.ty
        let depth = f.env.count
        push()
        let uid = local("", first, true)
        enter(Loop(label: label, isLoop: true, unlabeled: true, scopes: scopes.count, depth: f.env.count))
        let head = startLoop()
        var no: [Edge] = []
        if !closed {
            no.append(branch(binary("Bool", "lt", read(uid).id, last.id)))
        }
        push()
        var i = read(uid)
        i.risk = 0
        try declare(name, i, false)
        try block(body)
        try pop()
        continueHere()
        if !f.dead {
            if closed {
                no.append(branch(binary("Bool", "ne", read(uid).id, last.id)))
            }
            write(uid, binary(irType(t), "wadd", read(uid).id, op(irType(t), "const 1")))
        }
        nextRound(head, [])
        leaveLoop(no)
        try pop()
        _ = join([edge()], depth)
    }

    func forEach(_ label: String, _ vars: [String], _ tuple: Bool, _ seq: Expr, _ body: [Stmt]) throws {
        if case .member(let base, "indices") = seq.kind, case .array = try typeOf(base, nil) {
            let v = try lower(.member(base, "count"), nil)
            try count(label, vars[0], Val(id: int(0), ty: .int), v, false, body)
            return
        }
        let st = try typeOf(seq, nil)
        if c.anySequence(st) {
            try forEach(label, vars, tuple, collected(seq), body)
            return
        }
        if case .named(let n) = st {
            guard let iterator = c.sequenceIterator(n) else {
                throw missing("this loop")
            }
            c.counter += 1
            let it = "iterator \(c.counter)"
            var initial = seq
            if !same(iterator, st) {
                initial = .call(.method(seq, "makeIterator"), [])
            }
            let next = Expr.call(.method(.name(it), "next"), [])
            let name = tuple ? "element \(c.counter)" : vars[0]
            let body = tuple ? tupleBody(vars, name, body, []) : body
            let loop = Stmt.whileStmt([.bind(false, name, next, noPlace)], body)
            try stmt(.block([.varDecl(true, it, nil, initial), label.isEmpty ? loop : .labeled(label, loop)]))
            return
        }
        let depth = f.env.count
        push()
        var a = own(try lower(seq, nil))
        if case .dict(let k, let v) = a.ty {
            let pairs = Ty.array(.tuple(["key", "value"], [k, v]))
            let r = try libraryRaw("__dictPairs", [k, v], [a.id])[0]
            drop(a)
            a = Val(id: r, ty: pairs, owned: true)
        }
        _ = local("", a, false)
        let isString = same(a.ty, .string)
        let end = callRaw("$count", [a.id], ["Int"])[0]
        let uid = local("", Val(id: int(0), ty: .int), true)
        enter(Loop(label: label, isLoop: true, unlabeled: true, scopes: scopes.count, depth: f.env.count))
        let head = startLoop()
        let i = read(uid).id
        let no = branch(binary("Bool", "lt", i, end))
        push()
        var x: Val
        if isString {
            let after = callRaw("rt:_tsGraphemeEnd", [a.id, i], ["Int"])[0]
            x = Val(id: callRaw("rt:_tsSubstring", [a.id, i, after], ["Int"])[0], ty: .character, owned: true)
            write(uid, after)
        } else {
            let elem = arrayElem(a.ty)!
            x = Val(id: load(elem, element(a.id, i, elem), 32), ty: elem)
            write(uid, binary("Int", "wadd", i, int(1)))
        }
        if tuple, case .tuple(_, let ts) = x.ty {
            for k in 0..<vars.count {
                try declare(vars[k], Val(id: load(ts[k], x.id, 16 + 8 * k), ty: ts[k]), false)
            }
        } else {
            try declare(vars[0], x, false)
        }
        try block(body)
        try pop()
        nextRound(head, [])
        leaveLoop([no])
        try pop()
        _ = join([edge()], depth)
    }

    // `x` as something whose type can be told.
    func told(_ x: Expr) throws -> Expr {
        let t = try typeOf(x, nil)
        return c.needsAny(t) ? c.boxed(x, t) : x
    }

    // ---- switch ----------------------------------------------------------

    func switchStmt(_ label: String, _ subject: Expr, _ cases: [SwitchCase]) throws {
        let depth = f.env.count
        push()
        var subject = subject
        if onlyCasts(cases.flatMap { $0.patterns }) {
            subject = try told(subject)
        }
        let found = try valued(subject, nil)
        let v = self.subject(found)
        if let s = found.storage, c.isNoncopyable(found.ty) {
            // The value stays what it is while the cases run.
            keepHeld(hold(s, false))
            f.begun = nil
        }
        let savedTags = tags
        if case .named(let n) = v.ty, info(n).isEnum, !isPlainEnum(n) {
            tags[v.id] = tag(v)
        }
        enter(Loop(label: label, isLoop: false, unlabeled: true, scopes: scopes.count, depth: f.env.count))
        let inside = f.env.count
        for k in cases {
            if k.patterns.isEmpty {
                try block(k.body)
                f.loops[f.loops.count - 1].breaks.append(edge())
                startDead()
                break
            }
            var binds = false
            for p in k.patterns where patternBinds(p) {
                binds = true
            }
            if binds || k.patterns.count == 1 {
                // The body, once for each pattern.
                for i in 0..<k.patterns.count {
                    let last = i == k.patterns.count - 1
                    push()
                    let no = try matching(k.patterns[i], v, last ? k.guardExpr : nil)
                    try statements(k.body)
                    try pop()
                    f.loops[f.loops.count - 1].breaks.append(edge())
                    _ = join(no, inside)
                }
                continue
            }
            var yes: [Edge] = []
            for i in 0..<k.patterns.count {
                push()
                var no = try matching(k.patterns[i], v, i == k.patterns.count - 1 ? k.guardExpr : nil)
                try pop()
                yes.append(edge())
                if no.isEmpty {
                    startDead()
                    no = [edge()]
                }
                _ = join(no, inside)
            }
            let next = edge()
            _ = join(yes, inside)
            try block(k.body)
            f.loops[f.loops.count - 1].breaks.append(edge())
            resume(next)
        }
        tags = savedTags
        // The cases cover every value.
        terminate("unreachable")
        startDead()
        leaveBlock()
        try pop()
        _ = join([edge()], depth)
    }

    // ---- errors ----------------------------------------------------------

    func doCatch(_ body: [Stmt], _ catches: [CatchClause]) throws {
        let label = nextLabel
        nextLabel = ""
        let depth = f.env.count
        f.handlers.append(Handler(scopes: scopes.count, pending: f.pending.count))
        c.throwCtx.append(ThrowCtx(kind: "doAll", ty: try c.thrownType(catches)))
        try block(body)
        // (The library's own functions are not checked before.)
        let seen = c.throwCtx.removeLast().caught
        let thrown = catches[0].at == noPlace ? seen : c.caughtTypes[c.catchKey(catches)]
        let h = f.handlers.removeLast()
        var ends = [edge()]
        if h.edges.isEmpty {
            return
        }
        _ = join(h.edges, depth)
        push()
        let e = subject(takeError())
        let inside = f.env.count
        for k in catches {
            push()
            var no: [Edge] = []
            var x = e
            if let r = k.type {
                let t = try c.resolveValue(r)
                if c.memberOwner(t) != nil {
                    no.append(branch(callRaw(typeTest(t), [e.id], ["Bool"])[0]))
                    x = unwrapped(e, t)
                }
            } else if let t = thrown, c.memberOwner(t) != nil {
                // (It throws nothing else.)
                x = unwrapped(e, t)
            }
            if k.type == nil && k.pattern == nil {
                try declare("error", x, false)
            }
            if let p = k.pattern {
                no += try matching(p, x, k.guardExpr)
            } else if let g = k.guardExpr {
                no += try leaving(test(g))
            }
            try statements(k.body)
            try pop()
            if !f.dead {
                try unwind(scopes.count - 1)
            }
            ends.append(edge())
            _ = join(no, inside)
        }
        if !f.dead {
            retain(e.id)
            storeError(e.id)
            try propagate()
        }
        scopes[scopes.count - 1].locals = []
        startDead()
        try pop()
        _ = join(ends, depth)
        if !label.isEmpty {
            throw missing("labels on 'do'")
        }
    }

    // ---- local functions -------------------------------------------------

    // A nested function is a closure object that holds what it uses of the
    // functions around it.
    func localFunction(_ d: FuncDecl) throws {
        try c.localFunc(d)
        let key = "func \(d.name)(\(labelsText(paramLabels(d))))"
        guard let info = c.scopes[c.scopes.count - 1][key], let unique = info.label, let sig = c.localSigs[unique] else {
            throw missing("this local function")
        }
        f.closures += 1
        let name = "\(f.name) func \(d.name) \(f.closures)"
        let t = Ty.function(sig.params, sig.ret, "")
        // A place for it, so that it can call itself.
        let uid = local("", Val(id: int(0), ty: t, owned: true), false)
        localFuncs[unique] = uid
        localNames[unique] = name
        var names: [String] = []
        for p in d.params {
            names.append(p.name)
        }
        var single = false
        if d.body.count == 1, case .expr(let e) = d.body[0].kind, !c.neverReturns(e) {
            single = true
        }
        let function = c.function
        c.function = functionName(d)
        defer { c.function = function }
        try closureBody(
            name, names, sig.params, sig.inouts, sig.ret, same(sig.ret, .void) ? d.body : returningBranches(d.body), single, uid,
            d.params.map { p -> TypeRef? in p.type }, error: sig.throwsType)
        if d.mainActor {
            out[out.count - 1].needsMain = true
        }
        if flat && !lastCaptured.isEmpty {
            var offsets: [Int] = []
            var values: [Int] = []
            for (k, x) in lastCaptured.enumerated() {
                if locals[x].cell {
                    throw CheckError(message: withoutHeap("a local function that captures variables"), at: d.nameAt)
                }
                offsets.append(24 + 8 * k)
                values.append(raw(x))
            }
            locals[uid].flat = lastEnvironment
            f.env[locals[uid].index] = makeFlat(lastEnvironment, offsets, values)
            return
        }
        let object = closureObject(name, t)
        f.env[locals[uid].index] = object.id
    }
}

// A name that a pattern binds.
struct Bound {
    let name: String
    let mutable: Bool
    let value: Val
}
