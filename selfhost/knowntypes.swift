// `any P<Int>`: an `any P` of which it is known what the associated types
// are. `P<Int>` is a protocol of that name in the checker, which only the
// table `Constraints.known` knows: it inherits from `P` and says what they
// are, as `protocol IntStore: Store where Item == Int` does.
// (src/sema/existentials.rs in the Rust compiler.)

// The types that `t`, an `any P<Int>`, says.
func sameTypes(in t: TypeRef) -> [TypeRef] {
    var out: [TypeRef] = []
    for r in t.primary {
        if case .same(_, _, let x) = r {
            out.append(x)
        }
    }
    return out
}

// The elements of the sequence `value`, as an array.
func collected(_ value: Expr) -> Expr {
    return Expr.call(.name("__tsCollect"), [unlabeled(value)]).placed(like: value)
}

// `f`, with `bounds` for the associated types in its parameters and result.
func withBounds(_ f: FuncDecl, _ bounds: Chosen) -> FuncDecl {
    if bounds.isEmpty {
        return f
    }
    var f = f
    for k in 0..<f.params.count {
        f.params[k].type = replacedNames(f.params[k].type, bounds)
    }
    f.ret = f.ret.map { replacedNames($0, bounds) }
    return f
}

extension Checker {
    // `any P<Int> & Q`: `same` says what associated types are.
    mutating func constrainedType(_ ps: [String], _ places: [Int], _ same: [AssocReq]) throws -> Ty {
        if let t = try anySequence(ps, same) {
            return t
        }
        let plain = try existentialType(ps, places)
        if same.isEmpty {
            return plain
        }
        var all = ps
        var left = same
        for k in 0..<ps.count {
            var primary = protocols[ps[k]]?.primary ?? []
            if primary.isEmpty && (ps[k] == "Sequence" || collectionProtocols.contains(ps[k])) {
                primary = ["Element"]
            }
            var known: [(String, Ty)] = []
            for a in primary {
                var at = -1
                var type: TypeRef? = nil
                for i in 0..<left.count {
                    if at < 0, case .same(let n, _, let x) = left[i], n == a {
                        at = i
                        type = x
                    }
                }
                guard let written = type else {
                    continue
                }
                left.remove(at: at)
                let t = try resolveValue(written)
                if hasUnknown(t) {
                    return .unknown
                }
                known.append((a, t))
            }
            if known.isEmpty {
                continue
            }
            let name = "\(ps[k])<\(known.map { display($0.1) }.joined(separator: ", "))>"
            constraints.known[name] = KnownTypes(base: ps[k], types: known)
            all[k] = name
        }
        return try existentialType(all, places)
    }

    // Notes what the `where` of the protocol `p` says about its associated
    // types: `protocol IntStore: Store where Item == Int`.
    mutating func findKnown(_ p: String) throws {
        var known: [(String, Ty)] = []
        for r in protocols[p]?.wheres ?? [] {
            var name = r.subject
            if name.hasPrefix("Self.") {
                name = String(name.dropFirst(5))
            }
            guard let t = r.same, name != "Self", !name.contains("."), !isOfSelf(t, [p]) else {
                continue
            }
            if known.isEmpty {
                // (The type can be about `any P` itself.)
                constraints.known[p] = KnownTypes(base: p, types: [])
            }
            known.append((name, try resolveValue(t)))
        }
        if !known.isEmpty {
            constraints.known[p] = KnownTypes(base: p, types: known)
        }
    }

    // What the associated types of the `any P<Int>` type with the protocols
    // `ps` are known to be.
    func bounds(_ ps: [String]) -> [(String, Ty)] {
        if constraints.known.isEmpty {
            return []
        }
        var out: [(String, Ty)] = []
        for p in protocolClosure(ps) {
            out += constraints.known[p]?.types ?? []
        }
        return out
    }

    // `bounds`, as they are written, for `Item` and `Self.Item`.
    func writtenBounds(_ ps: [String]) -> Chosen {
        var out: Chosen = []
        for (a, t) in bounds(ps) {
            out.append((a, written(t)))
            out.append(("Self." + a, written(t)))
        }
        return out
    }

    // Whether the values of type `have` have the associated types `known`.
    func hasBounds(_ have: Ty, _ known: KnownTypes) -> Bool {
        if case .existential(let ps) = have {
            let own = bounds(ps)
            return known.types.allSatisfy { k in own.contains { $0.0 == k.0 && same($0.1, k.1) } }
        }
        var trial = self
        for (a, t) in known.types {
            guard let m = try? trial.memberType(have, a), same(m, t) else {
                return false
            }
        }
        return true
    }

    // Whether `t` is an `any Collection<Int>` or the like.
    func anySequence(_ t: Ty) -> Bool {
        guard case .existential(let ps) = t, !constraints.known.isEmpty else {
            return false
        }
        return protocolClosure(ps).contains("Sequence") && bounds(ps).contains { $0.0 == "Element" }
    }
}
