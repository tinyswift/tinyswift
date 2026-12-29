// Stored properties in initializers, like src/sema/initializers.rs: which
// are set at each point of the body.
//
// An initializer must have set all of them when it ends. While some are
// missing, `self` is no value yet: if it is given up then, because the
// initializer throws or replaces it, no `deinit` runs. Types where that can
// happen have a hidden stored property that is `true` meanwhile and that
// the `deinit` checks first. `addFlags` adds them, and `Checker.followInit`
// the statements that change them, which only the lowering sees. It also
// says where the initializer may not use `self` yet.

func canFail(_ d: TypeDecl) -> Bool {
    for m in d.body.methods where m.kind == "init" && m.throwing {
        return true
    }
    return d.conforms.contains("Decodable") || d.conforms.contains("Codable")
}

// Gives the types whose initializers can throw, and that have a `deinit`,
// their flags. A hierarchy of classes has one, in the root class: a class
// sets its own properties before it calls `super.init`, so all are set once
// those of the root class are.
func addFlags(_ items: [Item]) -> [Item] {
    var parents: [String: String] = [:]
    var classes: [String: Bool] = [:]
    for item in items {
        if case .typeDecl(let d) = item, d.kind != "struct" {
            classes[d.name] = true
            if let up = d.superclass {
                parents[d.name] = up
            }
        }
    }
    // The root classes of what can fail, and of what has a `deinit`.
    var roots: [String: String] = [:]
    var failing: [String: Bool] = [:]
    var ending: [String: Bool] = [:]
    for item in items {
        guard case .typeDecl(let d) = item, d.kind != "struct" else {
            continue
        }
        var seen = [d.name]
        while let p = parents[seen[seen.count - 1]], !seen.contains(p), classes[p] != nil {
            seen.append(p)
        }
        let root = seen[seen.count - 1]
        roots[d.name] = root
        if canFail(d) {
            failing[root] = true
        }
        if hasDeinit(d.body) {
            ending[root] = true
        }
    }
    var out: [Item] = []
    for item in items {
        guard case .typeDecl(var d) = item else {
            out.append(item)
            continue
        }
        if let root = roots[d.name] {
            if failing[root] != nil && ending[root] != nil {
                let name = discardedFlag + " " + root
                heedFlag(&d.body, name)
                if d.name == root {
                    addFlag(&d.body, name, d.nameAt)
                }
            }
        } else if d.noncopyable && canFail(d) && hasDeinit(d.body)
            && !d.body.fields.contains(where: { $0.name == discardedFlag })
        {
            heedFlag(&d.body, discardedFlag)
            addFlag(&d.body, discardedFlag, d.nameAt)
        }
        out.append(.typeDecl(d))
    }
    return out
}

// How far the initializer being checked is. An object of its own, because
// each value in `Checker` itself takes stack space in all its methods.
final class Starting {
    // Where it may not use `self` yet, and what keeps the expression being
    // checked from it (at most one).
    var unsetAt: [Int: [NotSet]] = [:]
    var unset: [NotSet] = []
    // Whether this is inside a `defer`.
    var inDefer = false
    // How many closures there are around the function being checked.
    var outerClosures = 0
}

// Whether `e` has a `try` whose errors leave it.
func throwsOut(_ e: Expr) -> Bool {
    switch e.kind {
    case .tryExpr(let kind, _):
        return kind == "plain"
    case .closure:
        return false
    default:
        for x in children(e) where throwsOut(x) {
            return true
        }
        return false
    }
}

// Which stored properties are set at one point: on every way there, and
// whether one is on some way.
struct SetFields: Equatable {
    var all: [String]
    var some: Bool
    // Whether `super.init`, or the other initializer that this one calls,
    // has returned on every way there (also when there is none to call).
    var called: Bool
}

// Why `self` is no value yet when a statement starts.
struct NotSet {
    // The stored properties that may not have a value.
    let fields: [String]
    // The call that has to come first: "super.init", "self.init" or "".
    let call: String
}

// The state is nil when the point is unreachable.
func joinSet(_ a: SetFields?, _ b: SetFields?) -> SetFields? {
    guard let x = a else {
        return b
    }
    guard let y = b else {
        return a
    }
    return SetFields(
        all: x.all.filter { y.all.contains($0) }, some: x.some || y.some, called: x.called && y.called)
}

struct SetTarget {
    let label: String
    let isLoop: Bool
    // An unlabeled `break` leaves this statement (loops and `switch`).
    let unlabeled: Bool
    // How many `defer`s were waiting outside it.
    let defers: Int
    var breaks: SetFields? = nil
    var continues: SetFields? = nil
}

struct InitWalk {
    // The properties that the initializer must set.
    let fields: [String]
    // Whether `self` may not be given up with only some of them set, when
    // the initializer throws, and when it replaces it.
    let strictThrow: Bool
    let strictReplace: Bool
    // Whether `super.init` must return first.
    let subclass: Bool
    let place: Int
    // Where a `super.init()` that is not in the source stands.
    let implicit: Int
    var targets: [SetTarget] = []
    // For each enclosing `do` with `catch` clauses: the state where an
    // error can be thrown.
    var throwing: [SetFields?] = []
    // Whether `self` was complete where an error left the initializer.
    var left: Bool? = nil
    // The state where the initializer ends.
    var ended: SetFields? = nil
    // Where the statements after which `self` is a value start.
    var completes: [Int: Bool] = [:]
    var replaces = false
    let delegates: Bool
    // `self` is an object of a class, which stays the same one.
    let object: Bool
    // The states in which statements start, by their places.
    var before: [Int: SetFields] = [:]
    var dead: [Int: Bool] = [:]
    // The `defer` blocks that have yet to run, and how many there were
    // outside each `do` of `throwing`.
    var defers: [[Stmt]] = []
    var kept: [Int] = []

    // Why `self` is no value in state `st`, if it is none.
    func unset(_ st: SetFields) -> [NotSet] {
        let missing = fields.filter { !st.all.contains($0) }
        let call = st.called ? "" : delegates ? "self.init" : "super.init"
        return call.isEmpty && missing.isEmpty ? [] : [NotSet(fields: missing, call: call)]
    }

    // Notes that what is at `at` runs in state `st`, perhaps not only.
    mutating func starts(_ at: Int, _ st: SetFields?) {
        if at != noPlace, let s = joinSet(before[at], st) {
            before[at] = s
        }
    }

    // The state after leaving all but the first `count` of the `defer`
    // blocks that wait.
    mutating func leave(_ count: Int, _ st: SetFields?) throws -> SetFields? {
        var state = st
        let waiting = defers
        while defers.count > count && state != nil {
            let b = defers.removeLast()
            state = try block(b, state)
        }
        defers = waiting
        return state
    }

    func isComplete(_ s: SetFields) -> Bool {
        return s.all.count == fields.count
    }

    // The other initializer is called in `s`, which must not have been before.
    func once(_ before: SetFields, _ call: String, _ s: Stmt) throws {
        if before.called && object {
            throw CheckError(message: "'\(call)' called multiple times in initializer", at: s.at, end: s.end)
        }
    }

    // `self` is given up here.
    func giveUp(_ s: SetFields?, _ strict: Bool) throws {
        if let x = s, strict && x.some && !isComplete(x) {
            throw conditional()
        }
    }

    func conditional() -> CheckError {
        return CheckError(
            message:
            "conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path", at: place)
    }

    mutating func block(_ b: [Stmt], _ st: SetFields?) throws -> SetFields? {
        var state = st
        let outside = defers.count
        for s in b {
            state = try stmt(s, state, "")
        }
        state = try leave(outside, state)
        while defers.count > outside {
            defers.removeLast()
        }
        return state
    }

    // A loop that checks `head` before each time, or `tail` after it.
    mutating func repeated(
        _ label: String, _ b: [Stmt], _ st: SetFields?, _ exits: Bool, _ head: [Cond], _ tail: Expr?
    ) throws -> SetFields? {
        var entry = st
        while true {
            try conds(head, entry)
            targets.append(SetTarget(label: label, isLoop: true, unlabeled: true, defers: defers.count))
            let end = try block(b, entry)
            let t = targets.removeLast()
            let back = joinSet(end, t.continues)
            if let e = tail {
                starts(e.at, back)
                try expr(e, back)
            }
            let next = joinSet(entry, back)
            if next == entry {
                let left = tail != nil ? back : entry
                return joinSet(exits ? left : nil, t.breaks)
            }
            entry = next
        }
    }

    // `s` runs in state `st`. Gives the state after it.
    mutating func stmt(_ s: Stmt, _ st: SetFields?, _ label: String) throws -> SetFields? {
        guard let before = st else {
            // It never runs.
            dead[s.at] = s.at != noPlace
            return nil
        }
        starts(s.at, st)
        if isSuperInit(s), case .expr(let e) = s.kind {
            try expr(e, st)
            try once(before, "super.init", s)
            for f in fields where !before.all.contains(f) {
                let call = s.at == implicit ? "implicitly generated super.init" : "super.init"
                throw CheckError(message: "property 'self.\(f)' not initialized at \(call) call", at: s.at, end: s.end)
            }
            completes[s.at] = true
            var after = before
            after.called = true
            return after
        }
        var whole: Expr? = nil
        if case .assign(let target, _, let value) = s.kind, isSelf(target) {
            whole = value
        } else if case .expr(let e) = s.kind, isSelfInit(s) {
            whole = e
        }
        if let value = whole {
            try expr(value, st)
            if object {
                try once(before, "self.init", s)
                completes[s.at] = true
            } else {
                try giveUp(st, strictReplace)
                replaces = true
            }
            return SetFields(all: fields, some: true, called: true)
        }
        switch s.kind {
        case .varDecl(_, _, _, let initial):
            if let e = initial {
                try expr(e, st)
            }
        case .tupleDecl(_, _, let e):
            try expr(e, st)
        case .assign(let target, let op, let value):
            try expr(value, st)
            try expr(target, st)
            if op == "=" {
                var after = before
                assigned(target, &after)
                if !subclass && isComplete(after) && !isComplete(before) {
                    completes[s.at] = true
                }
                return after
            }
        case .expr(let e):
            try expr(e, st)
            if case .call(.name(let n), _) = e.kind, n == "fatalError" || n == "preconditionFailure" {
                return nil
            }
        case .ifStmt(let cs, let then, let els):
            try conds(cs, st)
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            let a = try block(then, st)
            let b = try block(els ?? [], st)
            let t = targets.removeLast()
            return joinSet(joinSet(a, b), t.breaks)
        case .guardStmt(let cs, let els):
            try conds(cs, st)
            _ = try block(els, st)
        case .switchStmt(let subject, let cases):
            try expr(subject, st)
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: true, defers: defers.count))
            var ends: SetFields? = nil
            for c in cases {
                if let g = c.guardExpr {
                    try expr(g, st)
                }
                let end = try block(c.body, st)
                ends = joinSet(ends, end)
            }
            let t = targets.removeLast()
            return joinSet(ends, t.breaks)
        case .whileStmt(let cs, let body):
            var forever = false
            if cs.count == 1, case .expr(let e) = cs[0], case .bool(true) = e.kind {
                forever = true
            }
            return try repeated(label, body, st, !forever, cs, nil)
        case .forRange(_, let lo, let hi, _, let body):
            try expr(lo, st)
            try expr(hi, st)
            return try repeated(label, body, st, true, [], nil)
        case .forEach(_, _, let seq, let body):
            try expr(seq, st)
            return try repeated(label, body, st, true, [], nil)
        case .repeatWhile(let body, let cond):
            return try repeated(label, body, st, true, [], cond)
        case .returnStmt(let value):
            if let e = value {
                try expr(e, st)
            }
            let end = try leave(0, st)
            ended = joinSet(ended, end)
            return nil
        case .throwStmt(let e):
            try expr(e, st)
            try thrown(st)
            return nil
        case .breakStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if l.isEmpty ? targets[i].unlabeled : targets[i].label == l {
                    let end = try leave(targets[i].defers, st)
                    targets[i].breaks = joinSet(targets[i].breaks, end)
                    break
                }
                i -= 1
            }
            return nil
        case .continueStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if targets[i].isLoop && (l.isEmpty || targets[i].label == l) {
                    let end = try leave(targets[i].defers, st)
                    targets[i].continues = joinSet(targets[i].continues, end)
                    break
                }
                i -= 1
            }
            return nil
        case .block(let b):
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            let end = try block(b, st)
            let t = targets.removeLast()
            return joinSet(end, t.breaks)
        case .deferStmt(let b):
            defers.append(b)
        case .doCatch(let body, let catches):
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            throwing.append(nil)
            kept.append(defers.count)
            var end = try block(body, st)
            kept.removeLast()
            let caught = throwing.removeLast()
            var all = false
            for c in catches where c.type == nil && c.pattern == nil && c.guardExpr == nil {
                all = true
            }
            if !all {
                try thrown(caught)
            }
            for c in catches {
                if let g = c.guardExpr {
                    try expr(g, caught)
                }
                let inner = try block(c.body, caught)
                end = joinSet(end, inner)
            }
            let t = targets.removeLast()
            return joinSet(end, t.breaks)
        case .labeled(let l, let body):
            return try stmt(body, st, l)
        case .localFunc:
            break
        }
        return st
    }

    // `target` now has a value.
    func assigned(_ target: Expr, _ st: inout SetFields) {
        var field = ""
        switch target.kind {
        case .paren(let x):
            assigned(x, &st)
            return
        case .tuple(_, let parts):
            for x in parts {
                assigned(x, &st)
            }
            return
        case .name(let n):
            field = n
        case .member(let b, let f) where isSelf(b):
            field = f
        default:
            return
        }
        for f in fields where plain(f) == plain(field) && !st.all.contains(f) {
            st.all.append(f)
            st.some = true
        }
    }

    // An error may leave the enclosing `do`, or the initializer.
    mutating func thrown(_ from: SetFields?) throws {
        let st = try leave(kept.last ?? 0, from)
        if throwing.isEmpty {
            try giveUp(st, strictThrow)
            if let s = st {
                // It must be the same for every error.
                let complete = isComplete(s)
                if strictThrow, let other = left, other != complete {
                    throw conditional()
                }
                left = complete
            }
        } else {
            throwing[throwing.count - 1] = joinSet(throwing[throwing.count - 1], st)
        }
    }

    mutating func conds(_ cs: [Cond], _ st: SetFields?) throws {
        for c in cs {
            switch c {
            case .expr(let e), .bind(_, _, let e, _), .match(_, let e):
                try expr(e, st)
            }
        }
    }

    // `e` is evaluated in state `st`: it may throw.
    mutating func expr(_ e: Expr, _ st: SetFields?) throws {
        if st != nil && throwsOut(e) {
            try thrown(st)
        }
    }

    // ---- the flags ----

    // `b` with statements that clear `flags` where `self` becomes a value.
    func put(_ b: [Stmt], _ flags: [String]) -> [Stmt] {
        var out: [Stmt] = []
        for s in b {
            out.append(putIn(s, flags))
            var sets = isSuperInit(s)
            if case .assign = s.kind {
                sets = true
            }
            if sets && completes[s.at] != nil {
                out += setFlags(flags, false)
            }
        }
        return out
    }

    func putIn(_ s: Stmt, _ flags: [String]) -> Stmt {
        var kind = s.kind
        switch s.kind {
        case .ifStmt(let cs, let then, let els):
            var other: [Stmt]? = nil
            if let e = els {
                other = put(e, flags)
            }
            kind = .ifStmt(cs, put(then, flags), other)
        case .guardStmt(let cs, let els):
            kind = .guardStmt(cs, put(els, flags))
        case .switchStmt(let subject, let cases):
            var changed: [SwitchCase] = []
            for c in cases {
                changed.append(
                    SwitchCase(
                        patterns: c.patterns, guardExpr: c.guardExpr, body: put(c.body, flags), at: c.at, end: c.end))
            }
            kind = .switchStmt(subject, changed)
        case .whileStmt(let cs, let body):
            kind = .whileStmt(cs, put(body, flags))
        case .forRange(let n, let lo, let hi, let inclusive, let body):
            kind = .forRange(n, lo, hi, inclusive, put(body, flags))
        case .forEach(let names, let tuple, let seq, let body):
            kind = .forEach(names, tuple, seq, put(body, flags))
        case .repeatWhile(let body, let cond):
            kind = .repeatWhile(put(body, flags), cond)
        case .block(let b):
            kind = .block(put(b, flags))
        case .deferStmt(let b):
            kind = .deferStmt(put(b, flags))
        case .doCatch(let body, let catches):
            var changed: [CatchClause] = []
            for c in catches {
                changed.append(
                    CatchClause(
                        type: c.type, pattern: c.pattern, guardExpr: c.guardExpr, body: put(c.body, flags), at: c.at))
            }
            kind = .doCatch(put(body, flags), changed)
        case .labeled(let l, let body):
            kind = .labeled(l, putIn(body, flags))
        default:
            return s
        }
        return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end, branches: s.branches)
    }
}

func setFlags(_ flags: [String], _ value: Bool) -> [Stmt] {
    var out: [Stmt] = []
    for f in flags {
        out.append(.assign(.member(.selfRef, f), "=", .bool(value)))
    }
    return out
}

extension Checker {
    // Whether an initializer may assign `e` before `self` has a value: a
    // stored property that it has to set, or `self`.
    func maySet(_ e: Expr) -> Bool {
        var field = ""
        switch e.kind {
        case .selfRef:
            return true
        case .paren(let x):
            return maySet(x)
        case .member(let b, let f) where isSelf(b):
            field = f
        case .name(let n):
            if case .selfField = lookup(n) {
                field = n
            }
        default:
            break
        }
        // Swift checks a `defer` block like a function of its own.
        return isOwn(field) && !starting.inDefer && closureBases.count == starting.outerClosures && !starting.unset.contains { $0.call == "self.init" }
    }

    // Whether the type being checked declares the stored property `name`
    // itself.
    func isOwn(_ name: String) -> Bool {
        guard let s = selfType, let info = structs[s] else {
            return false
        }
        for k in info.ownStart..<info.fields.count where info.fields[k].name == name {
            return true
        }
        return false
    }

    // Rejects a use of `self` before it has a value: `how` is what it is
    // used in (or empty), and `name` its name.
    func checkSelfSet(_ how: String, _ name: String, _ at: Int) throws {
        guard let u = starting.unset.first else {
            return
        }
        let notes = u.fields.filter { $0 != "self" }.map { "'self.\($0)' not initialized" }
        if closureBases.count > starting.outerClosures {
            throw CheckError(message: "'self' captured by a closure before all members were initialized", at: at)
                .noted(all: notes)
        }
        if u.call == "self.init" {
            throw CheckError(message: "'self' used before 'self.init' call or assignment to 'self'", at: at)
        }
        let info = structs[selfType!]!
        if how == "property access" && isOwn(name) {
            if u.fields.contains(name) {
                let what = fieldNamed(info, name)!.mutable ? "variable" : "constant"
                throw CheckError(message: "\(what) 'self.\(name)' used before being initialized", at: at)
            }
            return
        }
        let used = !how.isEmpty && info.isClass ? "'self' used in \(how) '\(name)'" : "'self' used"
        if !u.call.isEmpty {
            throw CheckError(message: "\(used) before '\(u.call)' call", at: at)
        }
        throw CheckError(message: "\(used) before all stored properties are initialized", at: at).noted(all: notes)
    }

    // Follows the initializer `f` of type `name`. Gives the properties it
    // may leave unset, its body with the statements for the flags, and
    // where it may not use `self` yet.
    func followInit(_ f: FuncDecl, _ name: String) throws -> ([String], [Stmt], [Int: [NotSet]]) {
        let info = structs[name]!
        let delegates = delegatesIn(f)
        // An enum has none, but must become one of its cases.
        var fields: [String] = info.isEnum ? ["self"] : []
        var preset: [String] = []
        for k in info.ownStart..<info.fields.count where !isFlag(info.fields[k].name) {
            let fi = info.fields[k]
            fields.append(fi.name)
            if !delegates && (fi.hasDefault || fi.weak) {
                preset.append(fi.name)
            }
        }
        let subclass = info.superclass != nil
        var flags: [String] = []
        for fi in info.fields where isFlag(fi.name) {
            flags.append(fi.name)
        }
        // Swift calls a superclass `init()` implicitly at the end.
        var body = f.body
        if subclass && !callsSuperInit(body) && !isConvenience(f.nameAt) {
            var call = Expr.call(.method(.name("super"), "init"), []).placed(f.endAt, end: noPlace)
            for s in structs[info.superclass!]!.inits where s.labels.isEmpty && s.throwsType != nil {
                call = Expr.tryExpr("plain", call).placed(f.endAt, end: noPlace)
            }
            body.append(Stmt.expr(call).placed(f.endAt, end: noPlace))
        }
        var walk = InitWalk(
            fields: fields, strictThrow: info.noncopyable && !flags.isEmpty,
            strictReplace: info.noncopyable && !info.isEnum, subclass: subclass, place: f.nameAt,
            implicit: body.count > f.body.count ? f.endAt : noPlace,
            delegates: delegates, object: initsObject(name))
        let complete = !subclass && preset.count == fields.count && !delegates
        let last = try walk.block(
            body, SetFields(all: preset, some: !preset.isEmpty, called: !subclass && !delegates))
        var missing: [String] = []
        if let end = joinSet(walk.ended, last) {
            if walk.object && !end.called {
                throw CheckError(
                    message:
                    "'\(delegates ? "self.init" : "super.init")' isn't called on all paths before returning from initializer",
                    at: f.nameAt)
            }
            missing = fields.filter { !end.all.contains($0) }
        }
        var unsetAt: [Int: [NotSet]] = [:]
        for (at, st) in walk.before {
            unsetAt[at] = walk.unset(st)
        }
        for (at, d) in walk.dead where d && walk.before[at] == nil {
            unsetAt[at] = []
        }
        if flags.isEmpty || (!f.throwing && !walk.replaces) {
            return (missing, body, unsetAt)
        }
        return (missing, setFlags(flags, !complete) + walk.put(body, flags), unsetAt)
    }
}
