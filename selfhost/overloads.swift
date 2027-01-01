// Which of several functions with the same name and labels a call is one
// of: by the types of the arguments, by the result that is wanted, and,
// among generic ones, by which is the most specialized.
// (src/sema/overloads.rs.)

// A generic function, or a generic method of the type `owner`, whose own
// generic parameters are `outer`.
struct GenericCandidate {
    let decl: FuncDecl
    var owner: String? = nil
    var outer: [String: Ty] = [:]
}

// Names for the generic parameters of `f` that say only which they are.
func positions(_ f: FuncDecl) -> Chosen {
    var out: Chosen = []
    for (i, g) in f.generics.enumerated() {
        out.append((g.name, TypeRef(kind: .name("$\(i)"))))
    }
    return out
}

// `t`, without the names of the generic parameters of `f`.
func plainText(_ f: FuncDecl, _ t: TypeRef) -> String {
    return writtenText(replacedNames(t, positions(f)))
}

// The signature of a generic function, without the names of its generic
// parameters and what it requires of its type's.
func genericShape(_ f: FuncDecl) -> String {
    var out: [String] = []
    for p in f.params {
        out.append("\(p.isInout)\(p.variadic)\(plainText(f, p.type))")
    }
    out.append("\(f.isAsync)")
    var rules: [String] = []
    for (i, g) in f.generics.enumerated() {
        for p in g.constraints {
            rules.append("$\(i): \(p)")
        }
        for r in g.assocReqs {
            switch r {
            case .conforms(let m, _, let ps):
                for p in ps {
                    rules.append("$\(i).\(m): \(p)")
                }
            case .same(let m, _, let t):
                rules.append("$\(i).\(m) == \(plainText(f, t))")
            case .inherits(let m, _, let t):
                rules.append("$\(i).\(m): \(plainText(f, t))")
            }
        }
    }
    var distinct: [String] = []
    for r in rules.sorted() where !distinct.contains(r) {
        distinct.append(r)
    }
    return "\(f.generics.count) \(out.joined(separator: ",")) \(distinct.joined(separator: ","))"
}

// Whether a literal has a fraction: `1.5` and `-1.5`.
func hasFraction(_ e: Expr) -> Bool {
    switch e.kind {
    case .float:
        return true
    case .paren(let x), .unary(_, let x):
        return hasFraction(x)
    case .binary(_, let a, let b):
        return hasFraction(a) || hasFraction(b)
    default:
        return false
    }
}

// Whether two generic functions with the same name and labels exclude each
// other.
func repeats(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    let x = a.ret == nil ? "Void" : plainText(a, a.ret!)
    let y = b.ret == nil ? "Void" : plainText(b, b.ret!)
    return x == y && genericShape(a) == genericShape(b)
}

extension Checker {
    // Whether two members with the same name and labels, one of them given
    // by a protocol's extension, cannot be the same, whatever the
    // protocol's associated types are.
    func distinct(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
        if !a.given.isEmpty && a.given == b.given {
            return genericShape(a) != genericShape(b)
        }
        if a.generics.count != b.generics.count {
            return true
        }
        for k in 0..<a.generics.count where a.generics[k].constraints.sorted() != b.generics[k].constraints.sorted() {
            return true
        }
        let p = positions(a)
        let q = positions(b)
        for k in 0..<min(a.params.count, b.params.count) {
            if apart(replacedNames(a.params[k].type, p), replacedNames(b.params[k].type, q)) {
                return true
            }
        }
        return false
    }

    // Whether two types as written are different ones for sure.
    func apart(_ a: TypeRef, _ b: TypeRef) -> Bool {
        switch (a.kind, b.kind) {
        case (.name(let m), .name(let n)):
            return m != n && isKnownType(m) && isKnownType(n)
        case (.name(let n), .member), (.name(let n), .generic), (.member, .name(let n)), (.generic, .name(let n)):
            return n.isEmpty
        case (.name(let n), _), (_, .name(let n)):
            return isKnownType(n)
        case (.array(let x), .array(let y)), (.optional(let x), .optional(let y)):
            return apart(x, y)
        case (.array, .optional), (.array, .function), (.array, .dict), (.dict, .array), (.dict, .optional), (.dict, .function),
                (.optional, .array), (.optional, .dict), (.function, .array), (.function, .dict):
            return true
        default:
            return false
        }
    }

    func isKnownType(_ n: String) -> Bool {
        return n.hasPrefix("$") || isBuiltinTypeName(n) || constraints.userTypes.contains(n)
    }

    // Whether only what is wanted can say which function `name` is.
    func differInResults(_ name: String, _ args: [Arg]) -> Bool {
        let names = functionNames(name)
        var first: Sig? = nil
        var several = false
        for s in funcs where names.contains(s.name) && s.labels == args.map({ $0.label }) {
            if let f = first {
                if !sameTypes(f.params, s.params) {
                    return false
                }
                several = true
            }
            first = first ?? s
        }
        return several
    }

    // The types that the arguments have by themselves.
    mutating func naturalTypes(_ args: [Arg]) throws -> [Ty?] {
        var natural: [Ty?] = []
        for a in args {
            switch a.value.kind {
            case .closure, .inOut:
                natural.append(nil)
            default:
                do {
                    natural.append(try expr(a.value, nil))
                } catch let u as Unsupported {
                    throw u
                } catch {
                    natural.append(nil)
                }
            }
        }
        return natural
    }

    // The type that a number or a text `literal` has as the argument for a parameter of
    // the type `p`, a generic parameter: that of another argument for the
    // same one, or what the wanted result says.
    mutating func literalHint(
        _ g: FuncDecl, _ args: [Arg], _ literal: Expr, _ p: TypeRef, _ expected: Ty?, _ bound: [String: Ty]
    ) throws -> Ty? {
        guard case .name(let name) = p.kind else {
            return nil
        }
        for k in 0..<min(args.count, g.params.count) {
            var isMeta = false
            switch g.params[k].type.kind {
            case .name(name):
                break
            case .generic(metatypeName, let of):
                // `as: UInt16.self` for an `as type: T.Type`.
                guard case .name(name) = of[0].kind else {
                    continue
                }
                isMeta = true
            default:
                continue
            }
            switch args[k].value.kind {
            case .closure, .inOut:
                continue
            default:
                break
            }
            // (`1` says less than `1.5`.)
            if isLiteral(args[k].value) && !hasFraction(args[k].value) || isText(args[k].value) {
                continue
            }
            do {
                let t = try expr(args[k].value, nil)
                if let t = isMeta ? metatypeOf(t) : t, takesLiteral(literal, t) {
                    return t
                }
            } catch let u as Unsupported {
                throw u
            } catch {}
        }
        guard let r = g.ret, let want = expected else {
            return nil
        }
        var told = bound
        do {
            try unify(r, want, g.generics.map { $0.name }, &told)
        } catch {
            return nil
        }
        guard let t = told[name] else {
            return nil
        }
        let plain = optionalInner(t) ?? t
        return takesLiteral(literal, plain) ? plain : nil
    }

    // For `reduce(0, +)` and an `(R, Element) -> R`: `Element`, if `p` is an
    // `R`. The operands of an operator have the same type.
    mutating func combinedType(
        _ g: FuncDecl, _ args: [Arg], _ p: TypeRef, _ names: [String], _ bound: [String: Ty]
    ) -> Ty? {
        guard case .name(let name) = p.kind else {
            return nil
        }
        for k in 0..<min(args.count, g.params.count) where combines(args[k].value) {
            if case .function(let ps, let r, _) = g.params[k].type.kind, ps.count == 2, case .name(name) = ps[0].kind,
                case .name(name) = r.kind, let t = partialType(ps[1], bound, names), !hasUnknown(t)
            {
                return t
            }
        }
        return nil
    }

    // Whether `e`, a number or a text, can be a `t` that it is not by itself.
    func takesLiteral(_ e: Expr, _ t: Ty) -> Bool {
        var fits = isNumeric(t)
        if case .str(let pieces) = e.kind {
            fits = isSubstring(t)
            if same(t, .character), pieces.count == 1, case .lit(let text) = pieces[0] {
                fits = text.count == 1
            }
        }
        return fits || literalLabel(e, t) != nil
    }

    // How many arguments need no conversion.
    func fitting(_ natural: [Ty?], _ sig: Sig) -> Int {
        var count = 0
        for k in 0..<min(natural.count, sig.params.count) {
            guard let n = natural[k] else {
                continue
            }
            if same(n, sig.params[k]) {
                count += 1
            } else if case .named(let x) = n, case .named(let y) = sig.params[k], structs[x]!.isClass, structs[y]!.isClass,
                isSubclass(x, y)
            {
                count += 1
            }
        }
        return count
    }

    // `withDefaults` (or, for members of the type `owner`,
    // `withMemberDefaults`) where functions with other labels take the call,
    // too, once their default values are filled in: the first that takes the
    // arguments.
    mutating func takingDefaults(
        _ cands: [Sig], _ args: [Arg], _ labels: [String], _ owner: String?, _ name: String, _ isStatic: Bool
    ) throws -> ([Arg], [String]) {
        let first = owner == nil ? withDefaults(cands, args, labels) : withMemberDefaults(cands, args, labels)
        var ways = [first]
        for c in owner == nil ? cands : usable(cands) where takesClosure(c, args) {
            if !ways.contains(where: { $0.1 == c.labels }), let all = filledArgs(c, args) {
                ways.append((all, c.labels))
            }
        }
        if ways.count == 1 {
            return first
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        for way in ways {
            // (A generic one has no types here.)
            let plain = cands.filter { $0.labels == way.1 && $0.params.count == way.1.count }
            var generic: [GenericCandidate] = []
            if let t = owner {
                generic = genericOnes(t, name, isStatic, way.1)
            } else {
                let names = functionNames(name)
                for g in genericFuncs where names.contains(g.name) && paramLabels(g) == way.1 {
                    generic.append(GenericCandidate(decl: g))
                }
            }
            if try takesOne(plain, generic, way.0) {
                return way
            }
        }
        return first
    }

    // Whether one of the functions, plain and generic ones with the same
    // labels, takes `args`.
    mutating func takesOne(_ plain: [Sig], _ generic: [GenericCandidate], _ args: [Arg]) throws -> Bool {
        for s in plain {
            do {
                try checkArgs(args, s)
                return true
            } catch let u as Unsupported {
                throw u
            } catch {}
        }
        if generic.isEmpty {
            return false
        }
        do {
            try checkArgs(args, try genericCall(generic, args, nil))
            return true
        } catch let u as Unsupported {
            throw u
        } catch {
            return false
        }
    }

    // Those of `sigs` whose results can be what is `expected`, if there are
    // any.
    func giving(_ sigs: [Sig], _ expected: Ty?) -> [Sig] {
        guard let want = expected, !hasUnknown(want) else {
            return sigs
        }
        let those = sigs.filter { convertible($0.ret, want) }
        return those.isEmpty ? sigs : those
    }

    // The signature of the instance of the one of `all` that is called.
    mutating func genericCall(_ all: [GenericCandidate], _ args: [Arg], _ expected: Ty?) throws -> Sig {
        if all.count == 1 {
            return try instantiate(all[0].decl, args, expected, all[0].owner, all[0].outer)
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        var fits: [(Int, Sig)] = []
        for (i, c) in all.enumerated() {
            do {
                let sig = try instantiate(c.decl, args, expected, c.owner, c.outer)
                try checkArgs(args, sig)
                fits.append((i, sig))
            } catch let u as Unsupported {
                throw u
            } catch {}
        }
        if let want = expected, !hasUnknown(want), fits.contains(where: { convertible($0.1.ret, want) }) {
            fits = fits.filter { convertible($0.1.ret, want) }
        }
        if fits.count > 1 {
            let natural = try naturalTypes(args)
            var most = 0
            for (_, s) in fits {
                most = max(most, fitting(natural, s))
            }
            fits = fits.filter { fitting(natural, $0.1) == most }
        }
        if fits.count > 1 {
            for (i, s) in fits {
                var best = true
                for (j, _) in fits where i != j && best {
                    best = atLeast(all[i], all[j]) && !atLeast(all[j], all[i])
                }
                if best {
                    return s
                }
            }
        }
        if fits.count == 1 {
            return fits[0].1
        }
        let decl = all[0].decl
        let name = decl.kind == "init" ? "init(\(labelsText(paramLabels(decl))))" : decl.name
        throw CheckError(
            message: fits.isEmpty ? "no exact matches in call to '\(name)'" : "ambiguous use of '\(name)'",
            at: all[0].owner == nil ? calleePlace : noPlace)
    }

    // Whether a call that `sig` takes, too, is of a generic function rather
    // than of that one: it needs fewer conversions, or gives what is wanted.
    mutating func prefersGeneric(_ sig: Sig, _ all: [GenericCandidate], _ args: [Arg], _ expected: Ty?) throws -> Bool {
        let natural = try naturalTypes(args)
        let want = expected == nil || hasUnknown(expected!) ? nil : expected
        let own = fitting(natural, sig)
        let ownGives = want == nil || convertible(sig.ret, want!)
        if own == args.count && ownGives {
            return false
        }
        do {
            let other = try genericCall(all, args, expected)
            try checkArgs(args, other)
            let gives = want == nil || convertible(other.ret, want!)
            return gives == ownGives ? fitting(natural, other) > own : gives
        } catch let u as Unsupported {
            throw u
        } catch {
            return false
        }
    }

    // Whether a call is of one of the functions `all` that are not generic,
    // the first of which with the right labels is `first`, rather than of
    // one of `generic`.
    mutating func takesPlain(
        _ all: [Sig], _ first: Sig, _ args: [Arg], _ set: String, _ expected: Ty?, _ generic: [GenericCandidate]
    ) throws -> Bool {
        do {
            let sig = try overload(all, first, args, set, expected)
            try checkArgs(args, sig)
            return try !prefersGeneric(sig, generic, args, expected)
        } catch let u as Unsupported {
            throw u
        } catch {
            return false
        }
    }

    // Whether the member `m` with the signature `sig`, which a protocol's
    // extension gives, is the same in its type as one of `existing`, which
    // that gives, too: the first counts.
    func isRepeated(_ existing: [Sig], _ m: FuncDecl, _ sig: Sig) -> Bool {
        return !m.given.isEmpty
            && existing.contains {
            $0.name == sig.name && $0.labels == sig.labels && sameTypes($0.params, sig.params) && same($0.ret, sig.ret)
                && $0.decl != m.nameAt
        }
    }

    // Whether `b` takes whatever `a` does, for all that is known about the
    // generic parameters of `a`.
    func atLeast(_ a: GenericCandidate, _ b: GenericCandidate) -> Bool {
        var bound: [String: TypeRef] = [:]
        for k in 0..<min(a.decl.params.count, b.decl.params.count) {
            let p = a.decl.params[k]
            let q = b.decl.params[k]
            if (p.variadic && !q.variadic) || !takes(p.type, q.type, a.decl, b.decl, &bound) {
                return false
            }
        }
        for g in b.decl.generics {
            // (What is not a parameter of `a` conforms, since `b` takes this
            // call.)
            guard let t = bound[g.name], case .name(let n) = t.kind else {
                continue
            }
            let (first, member) = memberPath(n)
            guard let h = a.decl.generics.first(where: { $0.name == first }) else {
                continue
            }
            for p in g.constraints where !isKnown(h, member, p) {
                return false
            }
            for r in g.assocReqs {
                switch r {
                case .conforms(let m, _, let ps):
                    for p in ps where !isKnown(h, innerPath(member, m), p) {
                        return false
                    }
                case .same(let m, _, _):
                    let path = innerPath(member, m)
                    var told = false
                    for s in h.assocReqs {
                        if case .same(path, _, _) = s {
                            told = true
                        }
                    }
                    if !told {
                        return false
                    }
                case .inherits(let m, _, _):
                    let path = innerPath(member, m)
                    var told = false
                    for s in h.assocReqs {
                        switch s {
                        case .same(path, _, _), .inherits(path, _, _):
                            told = true
                        default:
                            break
                        }
                    }
                    if !told {
                        return false
                    }
                }
            }
        }
        return true
    }

    func innerPath(_ a: String, _ b: String) -> String {
        return a.isEmpty ? b : b.isEmpty ? a : "\(a).\(b)"
    }

    // Whether `member` of the generic parameter `h` (or `h` itself, if that
    // is empty) is known to conform to `p`.
    func isKnown(_ h: GenericParam, _ member: String, _ p: String) -> Bool {
        var known: [String] = member.isEmpty ? h.constraints : []
        for r in h.assocReqs {
            switch r {
            case .conforms(member, _, let ps):
                known += ps
            case .same(member, _, _):
                return true
            default:
                break
            }
        }
        for q in protocolClosure(h.constraints) {
            for x in protocols[q]?.assoc ?? [] where x.name == member {
                known += x.constraints
            }
        }
        return protocolClosure(known).contains(p) || isClassWithin(known, p)
    }

    // Whether one of `known` is the class `n` or inherits from it.
    func isClassWithin(_ known: [String], _ n: String) -> Bool {
        if structs[n] == nil {
            return false
        }
        return known.contains { structs[$0] != nil && isSubclass($0, n) }
    }

    // Whether a parameter of the type `q` of `b` takes a value of the type
    // `p` of `a`.
    func takes(_ p: TypeRef, _ q: TypeRef, _ a: FuncDecl, _ b: FuncDecl, _ bound: inout [String: TypeRef]) -> Bool {
        if case .name(let n) = q.kind, b.generics.contains(where: { $0.name == n }) {
            if let t = bound[n] {
                return writtenText(t) == writtenText(p)
            }
            bound[n] = p
            return true
        }
        switch (p.kind, q.kind) {
        case (.name(let m), .name(let n)):
            let (x, _) = memberPath(m)
            let (y, _) = memberPath(n)
            if b.generics.contains(where: { $0.name == y }) {
                // `T.Item` for `T.Item`.
                return m.contains(".")
            }
            if a.generics.contains(where: { $0.name == x }) {
                let g = a.generics.first { $0.name == m }
                return g != nil && isClassWithin(g!.constraints, n)
            }
            return m == n || isClassWithin([m], n)
        case (.name(let m), .existential(let ps)):
            guard let g = a.generics.first(where: { $0.name == m }) else {
                return protocols[m] == nil
            }
            let known = protocolClosure(g.constraints)
            return ps.allSatisfy { known.contains($0) }
        case (.optional(let x), .optional(let y)):
            return takes(x, y, a, b, &bound)
        case (_, .optional(let y)):
            // (`U?` is more specialized than `T`.)
            if case .name(let n) = y.kind, b.generics.contains(where: { $0.name == n }) {
                return false
            }
            return takes(p, y, a, b, &bound)
        case (.array(let x), .array(let y)):
            return takes(x, y, a, b, &bound)
        case (.dict(let k, let v), .dict(let l, let w)):
            return takes(k, l, a, b, &bound) && takes(v, w, a, b, &bound)
        case (.tuple(_, let xs), .tuple(_, let ys)):
            return allTake(xs, ys, a, b, &bound)
        case (.generic(let m, let xs), .generic(let n, let ys)):
            return m == n && allTake(xs, ys, a, b, &bound)
        case (.function(let xs, let r, _), .function(let ys, let s, _)):
            return allTake(xs + [r], ys + [s], a, b, &bound)
        default:
            return writtenText(p) == writtenText(q)
        }
    }

    func allTake(_ ps: [TypeRef], _ qs: [TypeRef], _ a: FuncDecl, _ b: FuncDecl, _ bound: inout [String: TypeRef]) -> Bool {
        if ps.count != qs.count {
            return false
        }
        for k in 0..<ps.count where !takes(ps[k], qs[k], a, b, &bound) {
            return false
        }
        return true
    }
}
