// What Swift rejects in generic declarations whether or not anything uses
// them, as in src/sema/generic_rules.rs: parameters that no call could
// infer, constraints that name nothing or contradict each other, and
// static stored properties.

// Protocols of Swift's standard library that tinyswift may not know.
let libraryProtocols = [
    "AnyObject", "AsyncSequence", "BidirectionalCollection", "Codable", "Collection", "Copyable",
    "CustomDebugStringConvertible", "Decodable", "Encodable", "Escapable", "Identifiable",
    "LosslessStringConvertible", "MutableCollection", "OptionSet", "RandomAccessCollection",
    "RangeReplaceableCollection", "RawRepresentable", "SendableMetatype", "SetAlgebra", "StringProtocol",
]

extension Checker {
    func checkGenericRules(_ items: [Item]) throws {
        var aliased: [String: Bool] = [:]
        for item in items {
            if case .typeAlias(let n, _, _) = item {
                aliased[n] = true
            }
        }
        for item in items {
            switch item {
            case .function(let f):
                try genericFunctionRules(f, [], aliased)
            case .typeDecl(let d):
                try genericTypeRules(d.name, d.nameAt, d.generics, d.body.statics)
                for m in d.body.methods {
                    try genericFunctionRules(m, d.generics, aliased)
                }
            case .enumDecl(let d):
                try genericTypeRules(d.name, d.nameAt, d.generics, d.body.statics)
                for m in d.body.methods {
                    try genericFunctionRules(m, d.generics, aliased)
                }
            default:
                break
            }
        }
    }

    func genericTypeRules(_ name: String, _ at: Int, _ generics: [GenericParam], _ statics: [StaticDecl]) throws {
        if !isMarked(name), let parts = splitLastDot(name), protocols[parts[0]] != nil {
            throw CheckError(
                message: "type '\(parts[1])' cannot be nested in protocol extension of '\(parts[0])'", at: at)
        }
        try constraintRules(generics)
        if !generics.isEmpty, let s = statics.first {
            throw CheckError(message: "static stored properties not supported in generic types", at: s.nameAt)
        }
    }

    // Checks that what the parameters must conform to is there.
    func constraintRules(_ generics: [GenericParam]) throws {
        for g in generics {
            for k in 0..<g.constraints.count {
                let p = g.constraints[k]
                let at = placeAt(g.constraintsAt, k)
                if !isConstraint(p) && !constraints.userTypes.contains(p) && !libraryProtocols.contains(p)
                    && !p.hasPrefix("ExpressibleBy") && at != noPlace
                {
                    throw CheckError(message: "cannot find type '\(p)' in scope", at: at)
                }
            }
        }
    }

    func genericFunctionRules(_ f: FuncDecl, _ outer: [GenericParam], _ aliased: [String: Bool]) throws {
        if f.nameAt == noPlace {
            return
        }
        try constraintRules(f.generics)
        // A parameter is found from the arguments or the result, or from
        // what others' associated types are the same as.
        var known = signatureTypes(f)
        var fixed: [String] = []
        for g in f.generics {
            for r in g.assocReqs {
                if case .same(_, _, let t) = r {
                    known.append(t)
                    fixed.append(g.name)
                }
            }
        }
        // (`some P` is a parameter of its own.)
        for g in f.generics where !fixed.contains(g.name) && !g.name.hasPrefix("some ") {
            if !known.contains(where: { mentions($0, g.name) }) {
                throw CheckError(
                    message: "generic parameter '\(g.name)' is not used in function signature", at: g.at)
            }
        }
        // `T == Int` in the extension and `T == Bool` on the member.
        var equal: [(String, String)] = []
        for r in f.requires where r.member.isEmpty && outer.contains(where: { $0.name == r.name }) {
            guard let t = r.same, case .name(let n) = t.kind else {
                continue
            }
            if n.contains(".") || aliased[n] != nil || outer.contains(where: { $0.name == n }) {
                continue
            }
            for (name, first) in equal where name == r.name && first != n {
                throw CheckError(
                    message: "no type for '\(name)' can satisfy both '\(name) == \(n)' and '\(name) == \(first)'",
                    at: r.at)
            }
            equal.append((r.name, n))
        }
    }
}
