// Values of `any P` where only subclasses of a class conform to `P`: they
// have the members of the class, and are one (see classbounds.swift). Ported
// from src/sema/super_bounds.rs.

// The class that the protocol `d` asks for, if it is such a hidden one.
func boundClass(_ d: ProtocolDecl) -> (String, String)? {
    for p in d.props where p.name.hasPrefix(superPrefix) {
        if case .name(let n) = p.type.kind {
            return (p.name, n)
        }
    }
    return nil
}

extension Checker {
    // The classes that the object in an `any P` must inherit from, each
    // with the property that gives it.
    func superBounds(_ t: Ty) -> [(String, String)] {
        guard classBounds, case .existential(let ps) = t else {
            return []
        }
        var out: [(String, String)] = []
        for p in protocolClosure(ps) {
            if let d = protocols[p], let (property, name) = boundClass(d), structs[name] != nil {
                out.append((property, name))
            }
        }
        return out
    }

    // Makes `x.name`, where `name` is the class's, a member of the object as
    // the class.
    func withSuperMember(_ e: Expr) -> Expr {
        if !classBounds {
            return e
        }
        switch e.kind {
        case .member(let base, let name):
            guard let object = superObject(base, name, e) else {
                return e
            }
            return Expr(kind: .member(object, name), at: e.at, nameAt: e.nameAt, end: e.end)
        case .call(.method(let base, let name), let args) where name != "init":
            guard let object = superObject(base, name, e) else {
                return e
            }
            return Expr(kind: .call(.method(object, name), args), at: e.at, nameAt: e.nameAt, end: e.end)
        default:
            return e
        }
    }

    func superObject(_ base: Expr, _ name: String, _ e: Expr) -> Expr? {
        if name.hasPrefix("__") || name.hasPrefix("$") || mayNameType(base) {
            return nil
        }
        var trial = self
        guard let t = try? trial.exprType(base, nil), case .existential(let ps) = t else {
            return nil
        }
        let bounds = superBounds(t)
        if bounds.isEmpty {
            return nil
        }
        if let all = try? trial.existentialReqs(ps), all.contains(where: { $0.name == name }) {
            return nil
        }
        for (property, first) in bounds {
            var from: String? = first
            while let n = from, let info = structs[n] {
                if info.fields.contains(where: { $0.name == name }) || info.methods.contains(where: { isNamed($0.name, name) })
                    || info.getters.contains(where: { $0.name == name })
                    || (genericMethods[n] ?? []).contains(where: { isNamed($0.decl.name, name) }) {
                    return Expr(kind: .member(base, property), at: base.at, nameAt: e.nameAt, end: base.end)
                }
                from = info.superclass
            }
        }
        return nil
    }

    // How to get a `want`, a class, from a value of type `have`.
    func superBound(_ have: Ty, _ want: Ty) -> String? {
        guard classBounds, case .named(let n) = want, structs[n]?.isClass ?? false else {
            return nil
        }
        return superBounds(have).first { isSubclass($0.1, n) }?.0
    }

    // The error for the type `name`, if it conforms to a protocol that wants
    // its conforming types to inherit from a class, and does not.
    func checkSuperclass(_ name: String, _ proto: String) throws {
        guard classBounds, let (_, want) = boundClass(protocols[proto]!), !isSubclass(name, want) else {
            return
        }
        let asking = (conformances[name] ?? []).filter { $0 != proto && protocolClosure([$0]).contains(proto) }.sorted()
        throw CheckError(
            message: "'\(asking.first ?? proto)' requires that '\(display(.named(name)))' inherit from '\(display(.named(want)))'")
    }
}
