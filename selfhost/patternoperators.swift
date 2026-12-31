// Patterns that the operator `~=` decides: `case /\\d+/:` asks for
// `/\\d+/ ~= x`. And the members of a match that are those of its output. As
// src/sema/pattern_operators.rs.

let scalarType = Ty.named("Unicode.Scalar")

// `lo...hi` for the scalar `value`.
func rangeTest(_ lo: Expr, _ hi: Expr, _ closed: Bool, _ value: Expr) -> Expr {
    var tests: [Expr] = []
    if !isNoBound(lo) {
        tests.append(Expr.binary(">=", value, lo).placed(value.at, end: value.end))
    }
    if !isNoBound(hi) {
        tests.append(Expr.binary(closed ? "<=" : "<", value, hi).placed(value.at, end: value.end))
    }
    return tests.count == 1 ? tests[0] : Expr.binary("&&", tests[0], tests[1]).placed(value.at, end: value.end)
}

extension Checker {
    func matchTest(_ pattern: Expr, _ value: Expr) -> Expr {
        return Expr.call(.name("~="), [Arg(label: "", value: pattern), Arg(label: "", value: value)])
            .placed(pattern.at, end: pattern.end)
    }

    // Whether `pattern ~= x` can be asked for an `x` of type `ty`, when the
    // two have different types.
    mutating func matchedByOperator(_ pattern: Expr, _ ty: Ty) -> Bool {
        if isLiteral(pattern) || isImplicitMember(pattern) {
            return false
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        guard let t = try? expr(pattern, ty), !same(t, ty) else {
            return false
        }
        if let inner = optionalInner(ty), same(inner, t) {
            return false
        }
        var isRange = false
        if let id = memberOwner(t), id.contains("<") {
            isRange = genericBase(id).hasSuffix("Range") || id.hasPrefix("PartialRange")
        }
        if !isRange && !declaresMatch() {
            return false
        }
        let name = "$match"
        scopes.append([name: VarInfo(ty: ty, mutable: false)])
        let value = Expr.name(name).placed(pattern.at, end: pattern.end)
        let tested = try? expr(matchTest(pattern, value), .bool)
        scopes.removeLast()
        if let t = tested {
            return same(t, .bool)
        }
        return false
    }

    func declaresMatch() -> Bool {
        return !functionNames("~=").isEmpty || structs.values.contains { $0.staticMethods.contains { $0.name == "~=" } }
            || genericMethods.values.contains { $0.contains { $0.decl.name == "~=" } }
    }

    // `match.year` and `match.1` for a `Regex<Output>.Match`, which has no
    // such member: of its output.
    func withMatchMember(_ e: Expr) -> Expr {
        if structs["AnyRegexOutput"] == nil || e.at == noPlace {
            return e
        }
        switch e.kind {
        case .member(let base, let name) where !["output", "range", "count"].contains(name):
            if let output = matchOutput(base, name) {
                return Expr(kind: .member(output.0, name), at: e.at, nameAt: e.nameAt, end: e.end)
            }
        case .field(let base, let k):
            if let output = matchOutput(base, "\(k)") {
                // (`match.0` of one without groups is the output.)
                return output.1 ? output.0 : Expr(kind: .field(output.0, k), at: e.at, nameAt: e.nameAt, end: e.end)
            }
        default:
            break
        }
        return e
    }

    // Also whether that is all there is for `name`.
    func matchOutput(_ base: Expr, _ name: String) -> (Expr, Bool)? {
        var found: Ty? = nil
        if case .name(let n) = base.kind {
            guard case .variable(let v) = lookup(n) else {
                return nil
            }
            found = v.ty
        } else if case .checked = base.kind {
            return nil
        } else {
            var trial = self
            found = try? trial.exprType(base, nil)
        }
        guard let t = found, case .named(let id) = t, id.hasPrefix("Regex<"), id.hasSuffix(">.Match") else {
            return nil
        }
        // (A new instance is only in `trial`.)
        if let info = structs[id], fieldNamed(info, name) != nil {
            return nil
        }
        return (Expr.member(base, "output").placed(base.at, end: base.end), name == "0" && !id.hasPrefix("Regex<("))
    }
}
