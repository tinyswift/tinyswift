// Members of generic types, in instances that only the code of other
// instances makes: `func chunked() -> [[Element]]` in an extension of arrays
// works with arrays of arrays, whose `chunked()` works with arrays of those,
// and so on. Such a member is checked once something uses it, or there would
// be no end.

// What the checker and its copies, which try things out, know about them.
final class Unneeded {
    // The instances.
    var instances: [String: Bool] = [:]
    // Their members that nothing used when they were declared.
    var waiting: [PendingBody] = []
    // The symbols of what the code checked so far uses.
    var used: [String: Bool] = [:]
    // The names of what protocols require, once they are known: a value of
    // type `any P` may use those.
    var required: [String: Bool] = [:]

    // The members waiting that something uses by now.
    func takeUsed() -> [PendingBody] {
        var now: [PendingBody] = []
        var rest: [PendingBody] = []
        for p in waiting {
            if used[p.sig.symbol] != nil {
                now.append(p)
            } else {
                rest.append(p)
            }
        }
        if !now.isEmpty {
            waiting = rest
        }
        return now
    }
}

extension Checker {
    // Notes it if `inst`, a new instance, is made by the code of another.
    func noteDerived(_ inst: String) {
        let owner = selfType ?? staticCtx ?? ""
        if (!around.isEmpty || owner.contains("<")) && !structs[inst]!.isClass {
            unneeded.instances[inst] = true
        }
    }

    // Whether the member `p` is to wait until it is used.
    func waits(_ p: PendingBody) -> Bool {
        guard let o = p.owner, unneeded.instances[o] != nil else {
            return false
        }
        if unneeded.required.isEmpty {
            for name in ["==", "<", "hash", "description", "debugDescription"] {
                unneeded.required[name] = true
            }
            for d in protocols.values {
                for f in d.funcs {
                    unneeded.required[f.name] = true
                }
                for q in d.props {
                    unneeded.required[q.name] = true
                }
            }
        }
        let kind = p.decl.kind
        if kind != "normal" && kind != "getter" || unneeded.required[p.decl.name] != nil || unneeded.used[p.sig.symbol] != nil {
            return false
        }
        unneeded.waiting.append(p)
        return true
    }
}
