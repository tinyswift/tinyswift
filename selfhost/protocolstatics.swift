// `show(.warning)` for a `func show<S: Style>(_ s: S)`: static members of the
// extensions of a protocol that say which type `Self` is. The Swift version
// of src/sema/protocol_statics.rs, where it is explained.

struct ProtocolStatic {
    var target: String
    var name: String
    // Nil for one that is a function (see `liftedName`).
    var type: TypeRef?
}

// What the function for the generic method `method` of an extension of
// `target` is called.
func liftedName(_ target: String, _ method: String) -> String {
    return "$static.\(target).\(method)"
}

// The name of the `.member` that `e` starts with, and whether it is called.
func startOf(_ e: Expr) -> (String, Bool)? {
    switch e.kind {
    case .implicitMember(let m):
        return (m, false)
    case .call(.implicit(let m), _):
        return (m, true)
    case .paren(let x), .member(let x, _), .field(let x, _), .subscriptExpr(let x, _), .force(let x), .bind(let x), .optional(let x),
            .call(.method(let x, _), _), .call(.value(let x), _):
        return startOf(x)
    default:
        return nil
    }
}

extension Checker {
    // Finds these members, and makes functions of the generic ones.
    mutating func findProtocolStatics(_ items: [Item]) -> [Item] {
        var names: [String] = []
        for item in items {
            if case .protocolDecl(let p) = item {
                names.append(p.name)
            }
        }
        var out: [Item] = []
        var made: [Item] = []
        for item in items {
            guard case .extensionDecl(let e) = item, names.contains(e.name) else {
                out.append(item)
                continue
            }
            var d = e
            var kept: [FuncDecl] = []
            for m in e.body.methods {
                let all = (e.requires + m.requires).filter { $0.name == "Self" && $0.member.isEmpty && $0.same != nil }
                guard m.kind == "static" || m.kind == "staticGetter", let r = all.first, let t = r.same else {
                    kept.append(m)
                    continue
                }
                if !m.generics.contains(where: { mentions(t, $0.name) }) {
                    protocolStatics.append(ProtocolStatic(target: e.name, name: m.name, type: t))
                    kept.append(m)
                    continue
                }
                if !e.requires.isEmpty || m.requires.count != 1 {
                    kept.append(m)
                    continue
                }
                protocolStatics.append(ProtocolStatic(target: e.name, name: m.name, type: nil))
                var f = m
                f.requires = []
                f.name = liftedName(e.name, m.name)
                f.kind = "normal"
                f.generics.append(GenericParam(name: "Self", constraints: [], assocReqs: [.same("", r.at, t)], at: r.at))
                made.append(.function(f))
            }
            d.body.methods = kept
            out.append(.extensionDecl(d))
        }
        return out + made
    }

    // `e`, with the `.member` it starts with as one of the type that an
    // extension of one of `protocols`, or of what these inherit from, says.
    mutating func protocolStatic(_ e: Expr, _ protocols: [String]) -> Expr? {
        guard !protocolStatics.isEmpty, let (name, called) = startOf(e) else {
            return nil
        }
        for p in protocolClosure(protocols) {
            for s in protocolStatics where s.target == p && s.name == name {
                guard let written = s.type else {
                    if called {
                        return chainOf(e, "", liftedName(p, name))
                    }
                    continue
                }
                if let t = try? resolve(written), let n = memberOwner(t) {
                    return chainOf(e, n)
                }
            }
        }
        return nil
    }

    // The same for an `e` that is to be a `t`: an `any P`, or a type that has
    // no such member itself.
    mutating func conformingStatic(_ e: Expr, _ t: Ty) -> Expr? {
        guard !protocolStatics.isEmpty, let (name, called) = startOf(e) else {
            return nil
        }
        if case .existential(let ps) = t {
            return protocolStatic(e, ps)
        }
        guard called, let n = memberOwner(t), let info = structs[n] else {
            return nil
        }
        if caseNamed(info, name) != nil || info.staticMethods.contains(where: { $0.name == name }) {
            return nil
        }
        return protocolStatic(e, protocolStatics.filter { $0.name == name && conforms(t, $0.target) }.map { $0.target })
    }

    // The same for an argument of a parameter `p`, which is one of `generics`.
    mutating func parameterStatic(_ e: Expr, _ p: TypeRef, _ generics: [GenericParam]) -> Expr? {
        guard !protocolStatics.isEmpty, case .name(let n) = p.kind, let g = generics.first(where: { $0.name == n }) else {
            return nil
        }
        return protocolStatic(e, g.constraints)
    }

    // The type whose static members the body of a function that is not of
    // `owner` sees: the `Self` of one that `findProtocolStatics` made.
    func staticOf(_ owner: String?) -> String? {
        guard owner == nil, let t = typeParams["Self"] else {
            return nil
        }
        return memberOwner(t)
    }
}
