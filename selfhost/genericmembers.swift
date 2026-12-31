// Generic methods and initializers: which one a call means.
// (`generic_owner` and what follows it in src/sema.rs.)

extension Checker {
    // The generic methods `name` (static or not) that a value of the type
    // `t` has, in the order they are written; a superclass's last. A class
    // inherits initializers only if it has none of its own.
    func genericMembers(_ t: String, _ name: String, _ isStatic: Bool) -> [(String, GenericMethod)] {
        if genericMethods.isEmpty {
            return []
        }
        var all: [(String, GenericMethod)] = []
        var from: String? = t
        while let n = from {
            for g in genericMethods[n] ?? [] where g.decl.name == name && (g.decl.kind == "static") == isStatic {
                all.append((n, g))
            }
            if isNamed(name, failableName) || (name == "init" && hasDesignated(n, structs[n]!)) {
                break
            }
            from = structs[n]!.superclass
        }
        return all
    }

    func genericMember(_ t: String, _ name: String, _ isStatic: Bool, _ labels: [String]) -> (String, GenericMethod)? {
        for (n, g) in genericMembers(t, name, isStatic) where paramLabels(g.decl) == labels {
            return (n, g)
        }
        return nil
    }

    // The same as candidates for `withDefaults`.
    func genericCandidates(_ t: String, _ name: String, _ isStatic: Bool) -> [Sig] {
        var out: [Sig] = []
        for (_, g) in genericMembers(t, name, isStatic) {
            var sig = Sig(name: name, labels: paramLabels(g.decl), params: [], ret: .void)
            sig.defaults = paramDefaults(g.decl)
            sig.passing = paramPassing(g.decl)
            sig.decl = g.decl.nameAt
            out.append(sig)
        }
        return out
    }

    // The instance of a generic method `name(labels)` (static or not) of
    // type `owner` for a call with `args`, if there is such a method.
    mutating func genericMethodCall(
        _ owner: String, _ name: String, _ isStatic: Bool, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Sig? {
        let all = genericOnes(owner, name, isStatic, labels)
        return all.isEmpty ? nil : try genericCall(all, args, expected)
    }

    // The generic methods `name(labels)`: of the type that declares the
    // first.
    func genericOnes(_ owner: String, _ name: String, _ isStatic: Bool, _ labels: [String]) -> [GenericCandidate] {
        var all: [GenericCandidate] = []
        for (n, g) in genericMembers(owner, name, isStatic) where paramLabels(g.decl) == labels {
            if all.isEmpty || all[0].owner! == n {
                all.append(GenericCandidate(decl: g.decl, owner: n, outer: g.outer))
            }
        }
        return all
    }

    // Whether a call with these arguments is one of a generic method, since
    // none of `methods` with its name takes them.
    mutating func takesGeneric(
        _ methods: [Sig], _ name: String, _ isStatic: Bool, _ owner: String, _ args: [Arg], _ labels: [String],
        _ expected: Ty?
    ) -> Bool {
        let all = genericOnes(owner, name, isStatic, labels)
        if all.isEmpty {
            return false
        }
        guard let first = methods.first(where: { ($0.name == name || name == "init") && $0.labels == labels }) else {
            return true
        }
        do {
            let sig = try overload(methods, first, args, "", expected)
            try checkArgs(args, sig)
            return try prefersGeneric(sig, all, args, expected)
        } catch {
            return true
        }
    }

    // Checks the generic methods of the class `name` against those that it
    // inherits.
    func checkGenericOverrides(_ name: String) throws {
        for g in genericMethods[name] ?? [] where g.decl.kind != "init" && !isNamed(g.decl.name, failableName) {
            if isCopied(name, g.decl.nameAt) {
                continue
            }
            var inherits = false
            if let p = structs[name]!.superclass,
                let theirs = genericMember(p, g.decl.name, g.decl.kind == "static", paramLabels(g.decl))
            {
                inherits = true
                if g.decl.isOverride && !sameConstraints(g.decl, theirs.1.decl) {
                    throw CheckError(message: "method does not override any method from its superclass", at: g.decl.nameAt)
                }
            }
            if inherits && g.decl.isOverride {
                throw CheckError(message: "overriding generic methods is not supported yet", at: g.decl.nameAt)
            }
            if inherits {
                throw CheckError(message: "overriding declaration requires an 'override' keyword", at: g.decl.nameAt)
            }
            if g.decl.isOverride {
                throw CheckError(message: "method does not override any method from its superclass", at: g.decl.nameAt)
            }
        }
    }
}
