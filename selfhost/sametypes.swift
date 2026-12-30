// Checks what declarations say about associated types together, as
// src/sema/same_types.rs does: that no type must be the same as two
// different ones (`A == Int` in a protocol and `A == Bool` in one that
// inherits from it), that a type conforms to what is asked of it, that no
// type contains itself, and that the associated types named are there.
//
// What is known about a type parameter or associated type is kept under
// its path (`T.Item.Element`). Paths that are the same type have one of
// them as their representative.

// Paths longer than this are not looked at: protocols can be recursive
// (`associatedtype Next: P` in `P`).
let pathDepth = 5

func partCount(_ path: String) -> Int {
    return path.split(separator: ".").count
}

// The names in `t`.
func typeNames(_ t: TypeRef) -> [String] {
    switch t.kind {
    case .name(let n):
        return [n]
    case .optional(let a), .array(let a), .member(let a, _):
        return typeNames(a)
    case .dict(let k, let v):
        return typeNames(k) + typeNames(v)
    case .tuple(_, let ts):
        return ts.flatMap { typeNames($0) }
    case .function(let ps, let r, _):
        return ps.flatMap { typeNames($0) } + typeNames(r)
    case .generic(_, let args):
        return args.flatMap { typeNames($0) }
    case .existential:
        return sameTypes(in: t).flatMap { typeNames($0) }
    case .opaque:
        return []
    }
}

struct ConcreteFact {
    let representative: String
    let path: String
    let type: TypeRef
}

struct TypeFacts {
    var equal: [(String, String)] = []
    var concrete: [(String, TypeRef)] = []
    var conforms: [(String, String)] = []
    // The paths written in the declaration that is checked.
    var named: [(String, Int)] = []

    // Notes that `path` conforms to `ps`.
    mutating func conform(_ path: String, _ ps: [String]) {
        for p in ps {
            conforms.append((path, p))
        }
    }

    // Notes that `path` is `t`, where `roots` tells type parameters from
    // types.
    mutating func same(_ path: String, _ t: TypeRef, _ roots: [String]) {
        if case .name(let n) = t.kind, roots.contains(memberPath(n).0) {
            equal.append((path, n))
        } else {
            concrete.append((path, t))
        }
    }

    mutating func told(_ path: String, _ at: Int, _ t: TypeRef, _ roots: [String]) {
        same(path, t, roots)
        mentioned(path, at, t)
    }

    mutating func mentioned(_ path: String, _ at: Int, _ t: TypeRef) {
        named.append((path, at))
        for n in typeNames(t) {
            named.append((n, t.at))
        }
    }

    // The representatives of paths that are the same.
    func representatives() -> [String: String] {
        var same: [String: String] = [:]
        while true {
            var changed = false
            for (x, y) in equal {
                let a = canonicalPath(same, x)
                let b = canonicalPath(same, y)
                // (One that is a part of the other has no end.)
                if a == b || a.hasPrefix(b + ".") || b.hasPrefix(a + ".") {
                    continue
                }
                if a.count < b.count || (a.count == b.count && a < b) {
                    same[b] = a
                } else {
                    same[a] = b
                }
                changed = true
            }
            if !changed {
                return same
            }
        }
    }
}

// `path`, with what its parts are the same as in their place.
func canonicalPath(_ same: [String: String], _ path: String) -> String {
    var out = ""
    for part in path.split(separator: ".") {
        out = out.isEmpty ? String(part) : "\(out).\(part)"
        while let to = same[out] {
            out = to
        }
    }
    return out
}

extension Checker {
    // The names of the associated types of `p`, those it inherits and its
    // type aliases.
    func associatedNames(_ p: String) -> [String] {
        var out: [String] = []
        for q in protocolClosure([p]) {
            out += (protocols[q]?.assoc ?? []).map { $0.name }
            out += q == "Sequence" ? ["Element", "Iterator"] : q == "IteratorProtocol" ? ["Element"] : []
            for (n, _) in protocolAliases[q] ?? [] {
                out.append(n)
            }
        }
        return out
    }

    // Checks the program's protocols, and the generic functions in `items`.
    mutating func checkSameTypes(_ items: [Item]) throws {
        for p in protocolOrder {
            let d = protocols[p]!
            if d.nameAt == noPlace {
                continue
            }
            try checkStandards(d)
            var facts = TypeFacts()
            facts.conform("Self", [p])
            let map = membersOf(p, "Self")
            for r in d.wheres {
                if let t = r.same {
                    var isMember = false
                    if case .name(let n) = t.kind, chosen(map, memberPath(n).0) != nil {
                        isMember = true
                    }
                    if r.subject == "Self" && !isMember {
                        throw CheckError(
                            message: "same-type requirement makes generic parameter 'Self' non-generic", at: r.at)
                    }
                }
                facts.named.append((r.subject, r.at))
                if let t = r.same ?? r.base {
                    for n in typeNames(replacedNames(t, map)) {
                        facts.named.append((n, t.at))
                    }
                }
            }
            try checkFacts(facts, ["Self"], d.nameAt)
        }
        for item in items {
            try checkSameTypes(in: item)
        }
        for name in genericStructs.keys.sorted() {
            try checkSameTypes(in: .typeDecl(genericStructs[name]!))
        }
        for name in genericEnums.keys.sorted() {
            try checkSameTypes(in: .enumDecl(genericEnums[name]!))
        }
    }

    mutating func checkSameTypes(in item: Item) throws {
        switch item {
        case .function(let f):
            try checkFunction(f, [])
        case .typeDecl(let d):
            for f in d.body.methods {
                try checkFunction(f, d.generics)
            }
        case .enumDecl(let d):
            for f in d.body.methods {
                try checkFunction(f, d.generics)
            }
        default:
            break
        }
    }

    mutating func checkFunction(_ f: FuncDecl, _ outer: [GenericParam]) throws {
        let all = outer + f.generics
        let says = all.contains { !$0.assocReqs.isEmpty || $0.constraints.count > 1 } || f.requires.count > 1
        if f.nameAt == noPlace || !says {
            return
        }
        let roots = all.map { $0.name }
        var facts = TypeFacts()
        for g in all {
            facts.conform(g.name, g.constraints)
            for r in g.assocReqs {
                switch r {
                case .conforms(let m, let at, let ps):
                    let path = m.isEmpty ? g.name : "\(g.name).\(m)"
                    facts.conform(path, ps)
                    facts.named.append((path, at))
                case .same(let m, let at, let t):
                    facts.told(m.isEmpty ? g.name : "\(g.name).\(m)", at, t, roots)
                case .inherits(let m, let at, let t):
                    facts.mentioned(m.isEmpty ? g.name : "\(g.name).\(m)", at, t)
                }
            }
        }
        for r in f.requires where roots.contains(r.name) {
            if let t = r.same {
                facts.told(r.subject, r.at, t, roots)
            } else if let t = r.base {
                facts.mentioned(r.subject, r.at, t)
            } else {
                facts.conform(r.subject, r.protocols)
                facts.named.append((r.subject, r.at))
            }
        }
        try checkFacts(facts, roots, f.nameAt)
    }

    // `Self` and the members of the protocol `p`, for the type `path`.
    func membersOf(_ p: String, _ path: String) -> Chosen {
        var out: Chosen = [("Self", TypeRef.name(path))]
        for n in associatedNames(p) {
            out.append((n, TypeRef.name("\(path).\(n)")))
        }
        return out
    }

    // Adds what the protocol `p` says about its associated types to what is
    // known about `path`, which conforms to it.
    func expand(_ facts: inout TypeFacts, _ path: String, _ p: String) {
        for q in protocolClosure([p]) where q != p {
            facts.conforms.append((path, q))
        }
        let roots = [memberPath(path).0]
        guard let d = protocols[p] else {
            if p == "Sequence" {
                facts.conforms.append(("\(path).Iterator", "IteratorProtocol"))
                facts.same("\(path).Iterator.Element", TypeRef.name("\(path).Element"), roots)
            }
            return
        }
        let map = membersOf(p, path)
        func inside(_ r: String) -> String {
            return r.hasPrefix("Self") ? path + String(r.dropFirst(4)) : "\(path).\(r)"
        }
        for a in d.assoc {
            facts.conform(inside(a.name), a.constraints)
        }
        for r in d.wheres {
            if let t = r.same {
                facts.same(inside(r.subject), replacedNames(t, map), roots)
            } else {
                facts.conform(inside(r.subject), r.protocols)
            }
        }
        for (n, t) in protocolAliases[p] ?? [] {
            facts.same(inside(n), replacedNames(t, map), roots)
        }
    }

    // All that follows from `facts`, and which paths are the same.
    func allFacts(_ facts: inout TypeFacts, _ roots: [String]) -> [String: String] {
        var seen: [String: Bool] = [:]
        while true {
            let same = facts.representatives()
            var new: [(String, String)] = []
            for (path, p) in facts.conforms {
                let c = canonicalPath(same, path)
                if partCount(c) <= pathDepth && seen["\(c): \(p)"] == nil {
                    seen["\(c): \(p)"] = true
                    new.append((c, p))
                }
            }
            if new.isEmpty || seen.count > 1000 {
                return same
            }
            for (path, p) in new {
                expand(&facts, path, p)
            }
            // `A == Box<B>`, whose parameter `T` is the associated type `T`.
            for (path, t) in facts.concrete {
                guard case .generic(let n, let args) = t.kind,
                    let generics = genericStructs[n]?.generics ?? genericEnums[n]?.generics
                else {
                    continue
                }
                for k in 0..<min(generics.count, args.count) {
                    if case .name(let a) = args[k].kind, roots.contains(memberPath(a).0) {
                        let member = "\(path).\(generics[k].name)"
                        if !facts.equal.contains(where: { $0.0 == member && $0.1 == a }) {
                            facts.equal.append((member, a))
                        }
                    }
                }
            }
        }
    }

    mutating func checkFacts(_ said: TypeFacts, _ roots: [String], _ place: Int) throws {
        var facts = said
        let equal = allFacts(&facts, roots)
        var known: [String: [String]] = [:]
        for (path, p) in facts.conforms {
            let c = canonicalPath(equal, path)
            if !(known[c] ?? []).contains(p) {
                known[c, default: []].append(p)
            }
        }
        var concrete: [ConcreteFact] = []
        for (path, t) in facts.concrete {
            let c = canonicalPath(equal, path)
            if !concrete.contains(where: { $0.representative == c && writtenText($0.type) == writtenText(t) }) {
                concrete.append(ConcreteFact(representative: c, path: path, type: t))
            }
        }
        for (path, at) in facts.named {
            try checkPath(path, at, roots, equal, known, concrete)
        }

        func both(_ path: String, _ a: String, _ b: String) -> CheckError {
            return CheckError(message: "no type for '\(path)' can satisfy both '\(path) \(a)' and '\(path) \(b)'", at: place)
        }
        func isFree(_ t: TypeRef) -> Bool {
            return !writtenText(t).contains("<") && !typeNames(t).contains { roots.contains(memberPath($0).0) }
        }
        // No class inherits from two that are not related.
        for (path, _) in facts.conforms {
            let classes = (known[canonicalPath(equal, path)] ?? []).filter {
                constraints.userClasses[$0] != nil && structs[$0] != nil
            }
            for i in 0..<classes.count {
                for b in classes[..<i] where !conformsTo(classes[i], b) && !conformsTo(b, classes[i]) {
                    throw both(path, ": \(classes[i])", ": \(b)")
                }
            }
        }
        for i in 0..<concrete.count {
            let c = concrete[i]
            let text = writtenText(c.type)
            if isEndless(c.type, [c.representative], concrete, equal, roots) {
                throw CheckError(message: "same-type constraint '\(c.path)' == '\(text)' is recursive", at: place)
            }
            if !isFree(c.type) {
                continue
            }
            guard let found = try? resolve(c.type) else {
                continue
            }
            for d in concrete[..<i] where d.representative == c.representative && isFree(d.type) {
                if let other = try? resolve(d.type), !same(other, found) {
                    throw both(c.path, "== \(text)", "== \(writtenText(d.type))")
                }
            }
            for p in known[c.representative] ?? [] {
                if constraints.userClasses[p] != nil || (protocols[p]?.nameAt ?? noPlace) != noPlace, !conforms(found, p) {
                    throw both(c.path, "== \(text)", ": \(p)")
                }
            }
        }
    }

    // Checks that the associated types in `path` are there.
    func checkPath(
        _ path: String, _ at: Int, _ roots: [String], _ same: [String: String], _ known: [String: [String]],
        _ concrete: [ConcreteFact]
    ) throws {
        var base = ""
        for part in path.split(separator: ".") {
            if base.isEmpty {
                if !roots.contains(String(part)) {
                    return
                }
                base = String(part)
                continue
            }
            let c = canonicalPath(same, base)
            let protos = known[c] ?? []
            if concrete.contains(where: { $0.representative == c }) || partCount(c) >= pathDepth
                || !protos.allSatisfy({ isConstraint($0) || $0 == "AnyObject" || $0 == "Sendable" })
            {
                return
            }
            var library = ["Type", "Magnitude", "Stride"].contains(String(part))
            if part == "Element" {
                library = protos.contains("Sequence") || protos.contains("IteratorProtocol")
            } else if part == "Iterator" {
                library = protos.contains("Sequence")
            }
            if !library && !protos.contains(where: { associatedNames($0).contains(String(part)) }) {
                throw CheckError(message: "'\(part)' is not a member type of type '\(base)'", at: at)
            }
            base = "\(base).\(part)"
        }
    }

    // Whether `t`, which the last of the paths `inside` is, contains one of
    // them, or never ends.
    func isEndless(
        _ t: TypeRef, _ inside: [String], _ concrete: [ConcreteFact], _ same: [String: String], _ roots: [String]
    ) -> Bool {
        for n in typeNames(t) where roots.contains(memberPath(n).0) {
            let c = canonicalPath(same, n)
            if inside.count > 3 || inside.contains(where: { c == $0 || c.hasPrefix($0 + ".") }) {
                return true
            }
            if let u = concrete.first(where: { $0.representative == c }) {
                if isEndless(u.type, inside + [c], concrete, same, roots) {
                    return true
                }
            }
        }
        return false
    }

    // `associatedtype A = B`, `associatedtype B = A`.
    func checkStandards(_ d: ProtocolDecl) throws {
        var all: [(String, Int, TypeRef, String)] = []
        for a in d.assoc {
            if let t = a.standard {
                all.append((a.name, a.at, t, "associated type"))
            }
        }
        for (n, t) in protocolAliases[d.name] ?? [] {
            all.append((n, t.at, t, "type alias"))
        }
        for (name, at, t, what) in all {
            var now = t
            for _ in 0...all.count {
                var next: (String, Int, TypeRef, String)? = nil
                for n in typeNames(now) where next == nil {
                    next = all.first { $0.0 == withoutSelf(n) }
                }
                guard let to = next else {
                    break
                }
                if to.0 == name {
                    throw CheckError(message: "\(what) '\(name)' references itself", at: at)
                }
                now = to.2
            }
        }
    }
}
