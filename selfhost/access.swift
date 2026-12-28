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
}

struct Access {
    let kind: AccessKind
    let of: Storage
    let write: Bool
    // Of an `end`, the number of its `begin`.
    let start: Int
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
}

extension Lower {
    // ---- noting accesses -------------------------------------------------

    func note(_ kind: AccessKind, _ s: Storage, _ write: Bool, _ start: Int = -1) {
        accesses.append(Access(kind: kind, of: s, write: write, start: start))
        f.blocks[f.cur].lines.append("#\(accesses.count - 1)")
        f.accesses.append(accesses.count - 1)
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
        case .memory:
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
                if case .end = a.kind {
                    continue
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
        for (_, s) in sites {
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
                // A change overlaps any use, and a use only changes.
                let which = (a.write ? "r " : "w ") + key
                if reach[which] == nil {
                    reach[which] = reachable((a.write ? readers[key] : writers[key]) ?? [], callers)
                }
                let users = reach[which]!
                for k in to where k >= 0 && users[k] {
                    noted = true
                }
                if noted {
                    kept[n] = true
                    starts[key, default: []] += to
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
