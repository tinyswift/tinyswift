// Exclusive access while the program runs, like src/sema/exclusivity.rs:
// while a call changes a variable in place, nothing else may use it.
//
// The lowering notes every use of storage that other code can get at
// (globals, properties of objects, variables shared with closures) as a
// line `#n` in the function's code, for `Lower.accesses[n]`. Once all
// functions are lowered, `placeChecks` replaces those lines with checks
// where an overlap can happen, and drops the others: most programs need
// none.

// Storage that different parts of the program can get at.
struct Storage {
    // What identifies it when comparing functions, and in messages.
    let key: String
    let name: String
    // The object it is in and its offset there, or -1 and a number for a
    // global.
    let object: Int
    let offset: Int
}

enum AccessKind {
    // Over at once.
    case brief
    // Lasts until the next `end`.
    case begin
    case end
    // Lasts until the `drop` with its result.
    case hold
    case drop
}

struct Access {
    let kind: AccessKind
    let of: Storage
    let write: Bool
    // Of an `end` or a `drop`, the number of its start.
    let start: Int
    // Of a `hold`, the value that stands for it; of a `drop`, the one
    // given, and its result, 0.
    var held = -1
    var result = -1
}

// What begins the name in an expression statement that ends a hold.
let dropPrefix = "$drop "

// An access that lasts for several statements: a `MutableSpan` uses the
// array from its declaration to its last use, and a `switch` over a
// noncopyable value uses the value while its cases run. The local variable
// `name` has the access, or 0 once it is over, and its scope ends it.
struct Hold {
    let name: String
    let value: Int
    // Its number in `Frame.sites`: the statements count as one call.
    let site: Int
    // The spans that depend on it.
    var spans: [String] = []
}

// A finished function.
struct Code {
    let name: String
    var lines: [String]
    // The number of its next value.
    let next: Int
    // The functions it calls, and "*" if it calls closures.
    let calls: [String: Bool]
    let accesses: [Int]
    let sites: [Site]
    // See `Frame`.
    var takes: [String: Bool] = [:]
    var needsMain = false
    var actor: String? = nil
}

// A call that uses some storage while it runs.
struct Site {
    var accesses: [Int] = []
    var calls: [String: Bool] = [:]
    // Of a hold, what the function itself uses meanwhile.
    var uses: [Int] = []
}

// The names that code uses of what is declared outside of it.
struct NameUses {
    var names: [String: Bool] = [:]
    // Whether to look for what closures and local functions use only.
    var closuresOnly = false

    init(closuresOnly: Bool = false) {
        self.closuresOnly = closuresOnly
    }

    // `hidden` are the names that mean something else here.
    mutating func block(_ stmts: [Stmt], _ hidden: [String]) {
        var hidden = hidden
        for s in stmts {
            stmt(s, hidden)
            switch s.kind {
            case .varDecl(_, let name, _, _):
                hidden.append(name)
            case .tupleDecl(_, let names, _):
                hidden += names
            case .guardStmt(let conds, _):
                hidden += bound(conds)
            default:
                break
            }
        }
    }

    func bound(_ conds: [Cond]) -> [String] {
        var out: [String] = []
        for c in conds {
            switch c {
            case .bind(_, let name, _, _):
                out.append(name)
            case .match(let p, _):
                out += boundNames(p)
            case .expr:
                break
            }
        }
        return out
    }

    mutating func conditions(_ conds: [Cond], _ hidden: [String]) {
        for k in 0..<conds.count {
            let names = hidden + bound(Array(conds[0..<k]))
            if case .match(let p, _) = conds[k] {
                pattern(p, names)
            }
            for e in condValues([conds[k]]) {
                expr(e, names)
            }
        }
    }

    mutating func stmt(_ s: Stmt, _ hidden: [String]) {
        switch s.kind {
        case .localFunc(let d):
            function(d, hidden)
        case .labeled(_, let inner):
            stmt(inner, hidden)
        case .ifStmt(let conds, let then, let els):
            conditions(conds, hidden)
            block(then, hidden + bound(conds))
            block(els ?? [], hidden)
        case .guardStmt(let conds, let els):
            conditions(conds, hidden)
            block(els, hidden)
        case .whileStmt(let conds, let body):
            conditions(conds, hidden)
            block(body, hidden + bound(conds))
        case .forRange(let name, let lo, let hi, _, let body):
            expr(lo, hidden)
            expr(hi, hidden)
            block(body, hidden + [name])
        case .forEach(let names, _, let seq, let body):
            expr(seq, hidden)
            block(body, hidden + names)
        case .switchStmt(let subject, let cases):
            expr(subject, hidden)
            for c in cases {
                var names = hidden
                for p in c.patterns {
                    pattern(p, hidden)
                    names += boundNames(p)
                }
                if let g = c.guardExpr {
                    expr(g, names)
                }
                block(c.body, names)
            }
        case .doCatch(let body, let catches):
            block(body, hidden)
            for c in catches {
                var names = hidden + ["error"]
                if let p = c.pattern {
                    pattern(p, hidden)
                    names = hidden + boundNames(p)
                }
                if let g = c.guardExpr {
                    expr(g, names)
                }
                block(c.body, names)
            }
        default:
            let (es, bs) = stmtParts(s)
            for e in es {
                expr(e, hidden)
            }
            for b in bs {
                block(b, hidden)
            }
        }
    }

    mutating func pattern(_ p: Pattern, _ hidden: [String]) {
        switch p.kind {
        case .expr(let e):
            expr(e, hidden)
        case .range(let a, let b, _):
            expr(a, hidden)
            expr(b, hidden)
        case .enumCase(_, _, _, let subs), .tuple(let subs):
            for s in subs {
                pattern(s, hidden)
            }
        case .optionalSome(let s), .cast(let s, _):
            pattern(s, hidden)
        default:
            break
        }
    }

    mutating func function(_ d: FuncDecl, _ hidden: [String] = []) {
        let outer = closuresOnly
        closuresOnly = false
        var names = hidden
        for p in d.params {
            if let e = p.defaultValue {
                expr(e, hidden)
            }
            names.append(p.name)
        }
        block(d.body, names)
        closuresOnly = outer
    }

    mutating func expr(_ e: Expr, _ hidden: [String]) {
        switch e.kind {
        case .name(let n):
            use(n, hidden)
        case .call(.name(let n), _):
            use(n, hidden)
        case .closure(let c):
            for v in c.captureValues {
                expr(v, hidden)
            }
            let outer = closuresOnly
            closuresOnly = false
            block(c.body, hidden + c.params.map { $0.name })
            closuresOnly = outer
            return
        default:
            break
        }
        for x in children(e) {
            expr(x, hidden)
        }
    }

    mutating func use(_ n: String, _ hidden: [String]) {
        if !closuresOnly && !hidden.contains(n) {
            names[n] = true
        }
    }
}

extension Lower {
    // ---- noting accesses -------------------------------------------------

    func note(_ kind: AccessKind, _ s: Storage, _ write: Bool, _ start: Int = -1) {
        accesses.append(Access(kind: kind, of: s, write: write, start: start))
        f.blocks[f.cur].lines.append("#\(accesses.count - 1)")
        f.accesses.append(accesses.count - 1)
        for h in f.held {
            f.sites[h.site].uses.append(accesses.count - 1)
        }
    }

    func used(_ s: Storage?, _ write: Bool = false) {
        if let x = s {
            note(.brief, x, write)
        }
    }

    // Starts the accesses that last for the call made next. `endSite` ends
    // them.
    func beginSite(_ all: [(Storage, Bool)]) {
        if all.isEmpty {
            return
        }
        f.sites.append(Site())
        f.inSite = true
        for (s, write) in all {
            note(.begin, s, write)
            f.sites[f.sites.count - 1].accesses.append(accesses.count - 1)
        }
    }

    func endSite() {
        if !f.inSite {
            return
        }
        f.inSite = false
        for n in f.sites.last!.accesses.reversed() {
            note(.end, accesses[n].of, accesses[n].write, n)
        }
    }

    // `name` as it is in the text, or "*" for a closure's code.
    func calls(_ name: String) {
        f.calls[name] = true
        if f.inSite {
            f.sites[f.sites.count - 1].calls[name] = true
        }
        for h in f.held {
            f.sites[h.site].calls[name] = true
        }
    }

    // ---- accesses that last for several statements -----------------------

    // Starts one, which counts as in progress after `keepHeld`.
    func hold(_ s: Storage, _ write: Bool) -> Hold {
        let v = fresh()
        note(.hold, s, write)
        accesses[accesses.count - 1].held = v
        f.sites.append(Site(accesses: [accesses.count - 1]))
        return Hold(name: "$hold \(accesses.count - 1)", value: v, site: f.sites.count - 1)
    }

    // The innermost scope ends it.
    func keepHeld(_ h: Hold) {
        _ = local(h.name, Val(id: h.value, ty: .int), true)
        scopes[scopes.count - 1].defers.append([Stmt(kind: .expr(.name(dropPrefix + h.name)))])
        f.held.append(h)
        f.begun = h
    }

    // Ends the hold in the variable `name`, if it has not ended yet.
    func dropHeld(_ name: String) {
        guard let uid = localNamed(name), let n = Int(name.dropFirst(6)) else {
            return
        }
        let k = locals[uid].index
        let v = fresh()
        note(.drop, accesses[n].of, accesses[n].write, n)
        accesses[accesses.count - 1].held = f.env[k]
        accesses[accesses.count - 1].result = v
        f.env[k] = v
    }

    // Lowers statements, and ends the holds that they begin after the last
    // use of the span.
    func statements(_ stmts: [Stmt]) throws {
        var open: [Hold] = []
        for k in 0..<stmts.count {
            try stmt(stmts[k])
            if var h = f.begun {
                f.begun = nil
                if case .varDecl(_, let name, _, _) = stmts[k].kind {
                    h.spans = [name]
                    if scopes.count > 1 || !usedInFunctions(name) {
                        open.append(h)
                    }
                }
            }
            if !open.isEmpty {
                try endHolds(&open, stmts[k], Array(stmts[(k + 1)...]))
            }
        }
    }

    func endHolds(_ open: inout [Hold], _ s: Stmt, _ rest: [Stmt]) throws {
        var used = NameUses()
        used.stmt(s, [])
        // Closures and what is deferred may run later.
        var later = used
        if case .deferStmt = s.kind {
        } else {
            later = NameUses(closuresOnly: true)
            later.stmt(s, [])
        }
        var left = NameUses()
        left.block(rest, [])
        var still: [Hold] = []
        for one in open {
            var h = one
            if case .varDecl(_, let name, _, _) = s.kind, h.spans.contains(where: { used.names[$0] != nil }),
                let v = c.scopes[c.scopes.count - 1][name], spanType(v.ty) != nil
            {
                h.spans.append(name)
                if scopes.count == 1 && usedInFunctions(name) {
                    continue
                }
            }
            if h.spans.contains(where: { later.names[$0] != nil }) {
                // Until the end of the scope.
                continue
            }
            if h.spans.contains(where: { left.names[$0] != nil }) {
                still.append(h)
                continue
            }
            if !f.dead {
                dropHeld(h.name)
            }
            f.held.removeAll { $0.site == h.site }
        }
        open = still
    }

    // Whether a function uses the variable `name` of top-level code.
    func usedInFunctions(_ name: String) -> Bool {
        var used = NameUses()
        for item in mainItems {
            switch item {
            case .function(let d):
                used.function(d)
            case .typeDecl(let d), .extensionDecl(let d):
                for m in d.body.methods {
                    used.function(m)
                }
            case .enumDecl(let d):
                for m in d.body.methods {
                    used.function(m)
                }
            default:
                break
            }
        }
        return used.names[name] != nil
    }

    // ---- storage ---------------------------------------------------------

    func globalStorage(_ name: String) -> Storage {
        let k = globalNumbers[name] ?? globalNumbers.count
        globalNumbers[name] = k
        var shown = name
        if name.hasPrefix(globalsEnum + ".") {
            shown = String(name.dropFirst(globalsEnum.count + 1))
        }
        return Storage(key: name, name: plain(shown), object: -1, offset: -1 - k)
    }

    // The variable, if closures share it.
    func localStorage(_ uid: Int) -> Storage? {
        let l = locals[uid]
        if !l.cell || !l.mutable {
            return nil
        }
        return Storage(key: "var \(uid)", name: l.name, object: raw(uid), offset: 16)
    }

    // The property `field` of the object `p` of class `n`, if it can change.
    func propertyStorage(_ p: Int, _ n: String, _ field: String) -> Storage? {
        guard info(n).isClass, let x = fieldNamed(info(n), field), x.mutable else {
            return nil
        }
        var owner = n
        while let up = info(owner).superclass, fieldNamed(info(up), field) != nil {
            owner = up
        }
        return Storage(
            key: "property " + owner + "." + field, name: display(.named(n)) + "." + field, object: p,
            offset: offset(n, field))
    }

    func storage(_ p: Place) -> Storage? {
        switch p.root {
        case .local(let uid):
            return localStorage(uid)
        case .global(let n):
            return globalStorage(n)
        case .memory, .shared, .path:
            return nil
        case .value(let v):
            if let first = p.steps.first {
                switch first {
                case .objectField(_, _, let n, let field), .reference(let n, let field):
                    return propertyStorage(v.id, n, field)
                default:
                    return nil
                }
            }
            return nil
        }
    }

    // ---- placing the checks ----------------------------------------------

    func placeChecks() {
        var number: [String: Int] = [:]
        for k in 0..<out.count {
            number[out[k].name] = k
        }
        // Two more nodes: any closure, and any object's destruction.
        let closure = out.count
        let destruction = out.count + 1
        var callees: [[Int]] = []
        for code in out {
            var to: [Int] = []
            for (n, _) in code.calls {
                to.append(node(n, number, closure, destruction))
            }
            callees.append(to)
        }
        callees.append([])
        callees.append([])
        for (n, _) in addressed {
            if let k = number[n] {
                callees[n.contains("$destroy") ? destruction : closure].append(k)
            }
        }
        var callers: [[Int]] = []
        for _ in callees {
            callers.append([])
        }
        for k in 0..<callees.count {
            for to in callees[k] where to >= 0 {
                callers[to].append(k)
            }
        }
        // The functions that use each storage, and those that change it.
        var readers: [String: [Int]] = [:]
        var writers: [String: [Int]] = [:]
        var sites: [(Int, Site)] = []
        for k in 0..<out.count {
            for n in out[k].accesses {
                let a = accesses[n]
                switch a.kind {
                case .end, .drop:
                    continue
                default:
                    break
                }
                readers[a.of.key, default: []].append(k)
                if a.write {
                    writers[a.of.key, default: []].append(k)
                }
            }
            for s in out[k].sites {
                sites.append((k, s))
            }
        }
        if sites.isEmpty {
            return dropChecks([:], [:])
        }
        // Which accesses of the sites another may overlap, and the
        // functions called meanwhile, by the storage's key.
        var kept: [Int: Bool] = [:]
        var starts: [String: [Int]] = [:]
        var reach: [String: [Bool]] = [:]
        for (own, s) in sites {
            var to: [Int] = []
            for (n, _) in s.calls {
                to.append(node(n, number, closure, destruction))
            }
            for n in s.accesses {
                let a = accesses[n]
                let key = a.of.key
                if key.hasPrefix("var ") && escaped[key] == nil {
                    // The checker found no overlap.
                    continue
                }
                var noted = false
                for m in s.accesses where m != n && accesses[m].of.key == key && (a.write || accesses[m].write) {
                    noted = true
                }
                var itself = false
                for m in s.uses where accesses[m].of.key == key && (a.write || accesses[m].write) {
                    itself = true
                }
                // A change overlaps any use, and a use only changes.
                let which = (a.write ? "r " : "w ") + key
                if reach[which] == nil {
                    reach[which] = reachable((a.write ? readers[key] : writers[key]) ?? [], callers)
                }
                let users = reach[which]!
                for k in to where k >= 0 && users[k] {
                    noted = true
                }
                if noted || itself {
                    kept[n] = true
                    starts[key, default: []] += to
                }
                if itself {
                    starts[key, default: []].append(own)
                }
            }
        }
        // The code that runs meanwhile looks for them.
        var checked: [String: [Bool]] = [:]
        for (key, from) in starts {
            checked[key] = reachable(from, callees)
        }
        for (k, s) in sites {
            for n in s.accesses {
                if let c = checked[accesses[n].of.key], c[k] {
                    kept[n] = true
                }
            }
        }
        dropChecks(kept, checked)
    }

    // Replaces the noted accesses with checks: those of `kept`, and the
    // brief ones in the functions that `checked` has for the storage.
    func dropChecks(_ kept: [Int: Bool], _ checked: [String: [Bool]]) {
        for k in 0..<out.count where !out[k].accesses.isEmpty {
            var lines: [String] = []
            var next = out[k].next
            for l in out[k].lines {
                guard l.first == "#", let n = Int(l.dropFirst()) else {
                    lines.append(l)
                    continue
                }
                let a = accesses[n]
                switch a.kind {
                case .end:
                    if kept[a.start] != nil {
                        if flat {
                            lines += flatCheck(a, next)
                            next += 3
                        } else {
                            lines.append("    call @rt:_tsAccessEnd()")
                        }
                    }
                case .hold:
                    if kept[n] != nil {
                        lines += checkText("Hold", a, next)
                        next += 5
                    } else {
                        lines.append("    %\(a.held): Int = const 0")
                    }
                case .drop:
                    if kept[a.start] != nil {
                        lines.append("    %\(a.result): Int = call @rt:_tsAccessDrop(%\(a.held))")
                    } else {
                        lines.append("    %\(a.result): Int = const 0")
                    }
                case .begin:
                    if kept[n] != nil {
                        lines += checkText("Begin", a, next)
                        next += 5
                    }
                case .brief:
                    if let c = checked[a.of.key], c[k] {
                        lines += checkText("OK", a, next)
                        next += 4
                    }
                }
            }
            out[k].lines = lines
        }
    }

    func checkText(_ call: String, _ a: Access, _ n: Int) -> [String] {
        if flat {
            return flatCheck(a, n)
        }
        let message = "overlapping accesses to '\(a.of.name)', but modification requires exclusive access"
        var lines = ["    %\(n): Int = const \(a.of.offset)"]
        if a.of.object >= 0 {
            lines.append("    %\(n + 1): Int = wadd %\(a.of.object), %\(n)")
        }
        lines.append("    %\(n + 2): Bool = const \(a.write)")
        if case .hold = a.kind {
            lines.append(
                "    %\(a.held): Int = call @rt:_tsAccessHold(%\(a.of.object >= 0 ? n + 1 : n), %\(n + 2))")
            lines.append("    %\(n + 4): Int = const 0")
            lines.append("    %\(n + 3): Bool = ne %\(a.held), %\(n + 4)")
            lines.append("    check %\(n + 3), \(irString("Fatal error: " + message))")
            return lines
        }
        lines.append("    %\(n + 3): Bool = call @rt:_tsAccess\(call)(%\(a.of.object >= 0 ? n + 1 : n), %\(n + 2))")
        lines.append("    check %\(n + 3), \(irString("Fatal error: " + message))")
        return lines
    }

    func node(_ name: String, _ number: [String: Int], _ closure: Int, _ destruction: Int) -> Int {
        if name == "*" {
            return closure
        }
        if let k = number[name] {
            return k
        }
        // The functions in support.tir may free objects.
        return name.hasPrefix("@$") || name.hasPrefix("@\"$") ? destruction : -1
    }

    func reachable(_ from: [Int], _ next: [[Int]]) -> [Bool] {
        var seen: [Bool] = Array(repeating: false, count: next.count)
        var work = from
        while let k = work.popLast() {
            if k < 0 || seen[k] {
                continue
            }
            seen[k] = true
            work += next[k]
        }
        return seen
    }
}
