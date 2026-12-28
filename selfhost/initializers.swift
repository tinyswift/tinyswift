// Stored properties in initializers, like src/sema/initializers.rs: which
// are set at each point of the body.
//
// An initializer must have set all of them when it ends. While some are
// missing, `self` is no value yet: if it is given up then, because the
// initializer throws or replaces it, no `deinit` runs. Types where that can
// happen have a hidden stored property that is `true` meanwhile and that
// the `deinit` checks first, one for each class of a hierarchy that has a
// `deinit`. `addFlags` adds them, and `Checker.flagged` the statements that
// change them, which only the lowering sees.

let discardedFlag = "$discarded"

// Whether the hidden stored property `name` says that there is no value yet
// (or that `discard self` ended it).
func isFlag(_ name: String) -> Bool {
    return name.hasPrefix(discardedFlag)
}

// Adds the flag `name` to a type, whose `deinit` then does nothing if it is
// set.
func addFlag(_ body: inout TypeBody, _ name: String) {
    for i in 0..<body.methods.count where body.methods[i].kind == "deinit" {
        let old = body.methods[i]
        body.fields.append(
            Field(
                mutable: true, ownership: "", name: name, type: .name("Bool"), defaultValue: .bool(false), at: old.at))
        let flag = Expr.unary("!", .member(.selfRef, name)).placed(old.at, end: noPlace)
        body.methods[i].body = [Stmt.ifStmt([.expr(flag)], old.body, nil).placed(old.at, end: noPlace)]
        return
    }
}

func canFail(_ d: TypeDecl) -> Bool {
    for m in d.body.methods where m.kind == "init" && m.throwing {
        return true
    }
    return d.conforms.contains("Decodable") || d.conforms.contains("Codable")
}

// Gives the types whose initializers can throw, and that have a `deinit`,
// their flags.
func addFlags(_ items: [Item]) -> [Item] {
    var parents: [String: String] = [:]
    var failing: [String: Bool] = [:]
    var names: [String] = []
    for item in items {
        if case .typeDecl(let d) = item, d.kind == "class" || d.kind == "actor" {
            names.append(d.name)
            failing[d.name] = canFail(d)
            if let up = d.superclass {
                parents[d.name] = up
            }
        }
    }
    // What a class inherits may fail, and so may what inherits from it.
    var flags: [String: Bool] = [:]
    for name in names {
        var up = [name]
        var fails = failing[name] ?? false
        while let p = parents[up[up.count - 1]], !up.contains(p) {
            up.append(p)
            fails = fails || (failing[p] ?? false)
        }
        if fails {
            for n in up {
                flags[n] = true
            }
        }
    }
    var out: [Item] = []
    for item in items {
        guard case .typeDecl(var d) = item else {
            out.append(item)
            continue
        }
        if flags[d.name] != nil && d.kind != "struct" {
            addFlag(&d.body, discardedFlag + " " + d.name)
        } else if d.noncopyable && canFail(d) && !d.body.fields.contains(where: { $0.name == discardedFlag }) {
            addFlag(&d.body, discardedFlag)
        }
        out.append(.typeDecl(d))
    }
    return out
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
}

// The state is nil when the point is unreachable.
func joinSet(_ a: SetFields?, _ b: SetFields?) -> SetFields? {
    guard let x = a else {
        return b
    }
    guard let y = b else {
        return a
    }
    return SetFields(all: x.all.filter { y.all.contains($0) }, some: x.some || y.some)
}

struct SetTarget {
    let label: String
    let isLoop: Bool
    // An unlabeled `break` leaves this statement (loops and `switch`).
    let unlabeled: Bool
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
    // The state where the initializer ends.
    var ended: SetFields? = nil
    // Where the statements after which `self` is a value start.
    var completes: [Int: Bool] = [:]
    var replaces = false

    func isComplete(_ s: SetFields) -> Bool {
        return s.all.count == fields.count
    }

    // `self` is given up here.
    func giveUp(_ s: SetFields?, _ strict: Bool) throws {
        if let x = s, strict && x.some && !isComplete(x) {
            throw CheckError(
                message:
                "conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path", at: place)
        }
    }

    mutating func block(_ b: [Stmt], _ st: SetFields?) throws -> SetFields? {
        var state = st
        for s in b {
            state = try stmt(s, state, "")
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
            targets.append(SetTarget(label: label, isLoop: true, unlabeled: true))
            let end = try block(b, entry)
            let t = targets.removeLast()
            let back = joinSet(end, t.continues)
            if let e = tail {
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
            return nil
        }
        if isSuperInit(s), case .expr(let e) = s.kind {
            try expr(e, st)
            for f in fields where !before.all.contains(f) {
                let call = s.at == implicit ? "implicitly generated super.init" : "super.init"
                throw CheckError(message: "property 'self.\(f)' not initialized at \(call) call", at: s.at, end: s.end)
            }
            completes[s.at] = true
            return st
        }
        var whole: Expr? = nil
        if case .assign(let target, _, let value) = s.kind, isSelf(target) {
            whole = value
        } else if case .expr(let e) = s.kind, isSelfInit(s) {
            whole = e
        }
        if let value = whole {
            try expr(value, st)
            try giveUp(st, strictReplace)
            replaces = true
            return SetFields(all: fields, some: true)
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
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false))
            let a = try block(then, st)
            let b = try block(els ?? [], st)
            let t = targets.removeLast()
            return joinSet(joinSet(a, b), t.breaks)
        case .guardStmt(let cs, let els):
            try conds(cs, st)
            _ = try block(els, st)
        case .switchStmt(let subject, let cases):
            try expr(subject, st)
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: true))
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
            ended = joinSet(ended, st)
            return nil
        case .throwStmt(let e):
            try expr(e, st)
            try thrown(st)
            return nil
        case .breakStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if l.isEmpty ? targets[i].unlabeled : targets[i].label == l {
                    targets[i].breaks = joinSet(targets[i].breaks, st)
                    break
                }
                i -= 1
            }
            return nil
        case .continueStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if targets[i].isLoop && (l.isEmpty || targets[i].label == l) {
                    targets[i].continues = joinSet(targets[i].continues, st)
                    break
                }
                i -= 1
            }
            return nil
        case .block(let b):
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false))
            let end = try block(b, st)
            let t = targets.removeLast()
            return joinSet(end, t.breaks)
        case .deferStmt(let b):
            // Followed where it is written; what it sets counts from there.
            return try block(b, st)
        case .doCatch(let body, let catches):
            targets.append(SetTarget(label: label, isLoop: false, unlabeled: false))
            throwing.append(nil)
            var end = try block(body, st)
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
    mutating func thrown(_ st: SetFields?) throws {
        if throwing.isEmpty {
            try giveUp(st, strictThrow)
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
        return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end)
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
    // Follows the initializer `f` of type `name`. Gives the properties it
    // may leave unset, and its body with the statements for the flags.
    func followInit(_ f: FuncDecl, _ name: String) throws -> ([String], [Stmt]) {
        let info = structs[name]!
        let delegates = hasStmt(f.body) { isSelfInit($0) }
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
        if subclass && !callsSuperInit(body) {
            let call = Expr.call(.method(.name("super"), "init"), []).placed(f.endAt, end: noPlace)
            body.append(Stmt.expr(call).placed(f.endAt, end: noPlace))
        }
        var walk = InitWalk(
            fields: fields, strictThrow: info.noncopyable && !flags.isEmpty,
            strictReplace: info.noncopyable && !info.isEnum, subclass: subclass, place: f.nameAt,
            implicit: body.count > f.body.count ? f.endAt : noPlace)
        let complete = !subclass && preset.count == fields.count && !delegates
        let last = try walk.block(body, SetFields(all: preset, some: !preset.isEmpty))
        var missing: [String] = []
        if let end = joinSet(walk.ended, last) {
            missing = fields.filter { !end.all.contains($0) }
        }
        if flags.isEmpty || (!f.throwing && !walk.replaces) {
            return (missing, body)
        }
        return (missing, setFlags(flags, !complete) + walk.put(body, flags))
    }
}
