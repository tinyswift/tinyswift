// The options `--no-alloc` and `--strict-memory-safety`
// (src/noalloc.rs, src/unsafety.rs).
//
// The trees have no types, so the checker tells a `SafetyRules` about every
// expression of the program when it works out its type. The first mistake in
// the source is reported once everything else is right.

final class SafetyRules {
    // Rejects what may allocate memory, in programs for hardware without a
    // heap: they have only numbers, structs, enums, tuples, optionals,
    // string literals and closures that capture nothing.
    let noAlloc: Bool
    // Requires `unsafe` in front of what the compiler cannot check: pointers
    // and calls of functions declared `@unsafe`.
    let strict: Bool
    var isOn = true
    // Where expressions marked `unsafe` start and end, and where the names
    // of `@unsafe` functions are.
    var marked: [(Int, Int)] = []
    var unsafeFunctions: [Int: Bool] = [:]
    // The types of the expressions so far, by where they are.
    var types: [String: Ty] = [:]
    var allocation: CheckError? = nil
    var unsafety: CheckError? = nil

    init(noAlloc: Bool, strict: Bool) {
        self.noAlloc = noAlloc
        self.strict = strict
    }

    func allocates(_ what: String, _ at: Int, _ end: Int) {
        if noAlloc && comesFirst(at, end, allocation) {
            allocation = CheckError(
                message: withoutHeap(what), at: at, end: end)
        }
    }

    func isUnsafe(_ what: String, _ at: Int, _ end: Int) {
        if !comesFirst(at, end, unsafety) || marked.contains(where: { $0.0 <= at && end <= $0.1 }) {
            return
        }
        unsafety = CheckError(
            message: "expression uses unsafe constructs but is not marked with 'unsafe'", at: at, end: end
        ).noted("it uses \(what); write 'unsafe' in front of the expression")
    }

    // Whether a mistake from `at` to `end` is before the one found, or
    // around it.
    func comesFirst(_ at: Int, _ end: Int, _ found: CheckError?) -> Bool {
        guard let e = found else {
            return true
        }
        return at < e.at || (at == e.at && end >= e.end)
    }

    func finish() throws {
        isOn = false
        if let e = allocation {
            throw e
        }
        if let e = unsafety {
            throw e
        }
    }
}

func withoutHeap(_ what: String) -> String {
    return "\(what) allocates memory, which is not allowed with --no-alloc"
}

extension Checker {
    // Whether a value of this type is in the heap when it is no literal.
    func isHeap(_ t: Ty) -> Bool {
        switch t {
        case .string, .character, .array, .dict:
            return true
        case .optional(let inner):
            return isHeap(inner)
        case .tuple(_, let ts):
            return ts.contains { isHeap($0) }
        case .named(let n):
            return structs[n]?.isClass ?? false
        default:
            return false
        }
    }

    func noteSafety(_ s: Stmt) {
        guard let rules = safety, rules.isOn, access.isUser(s.at) else {
            return
        }
        switch s.kind {
        case .throwStmt:
            rules.allocates("throwing errors", s.at, s.end)
        case .assign(let target, "+=", _):
            if let t = rules.types[placeKey(target)], same(t, .string) {
                rules.allocates("appending to a string", s.at, s.end)
            }
        case .forEach(_, _, let seq, _):
            if let t = rules.types[placeKey(seq)], same(t, .string) {
                rules.allocates("iterating over the characters of a string", seq.at, seq.end)
            }
        default:
            break
        }
    }

    func placeKey(_ e: Expr) -> String {
        return "\(e.at) \(e.end)"
    }

    // Notes that `e` was found to be a `t`, where an `expected` was wanted.
    func noteSafety(_ e: Expr, _ t: Ty, _ expected: Ty?) {
        guard let rules = safety, rules.isOn, access.isUser(e.at) else {
            return
        }
        rules.types[placeKey(e)] = t
        if rules.strict {
            var sig: Sig? = nil
            if case .call = e.kind {
                sig = lastCall?.sig
            }
            if case .pointer = t {
                rules.isUnsafe("a value of unsafe type '\(display(t))'", e.at, e.end)
            } else if let s = sig, rules.unsafeFunctions[s.decl] != nil {
                let name = s.owner.isEmpty ? plain(s.name) : plain(s.owner) + "." + s.name
                rules.isUnsafe("'\(name)', which is declared '@unsafe'", e.at, e.end)
            }
        }
        if rules.noAlloc {
            if let what = allocation(e, t, rules) {
                rules.allocates(what, e.at, e.end)
            } else if let want = expected, erases(t, want) {
                rules.allocates("wrapping a value in an 'any' type", e.at, e.end)
            }
        }
    }

    // Whether a `t` used as a `want` gets an object of its own.
    func erases(_ t: Ty, _ want: Ty) -> Bool {
        switch want {
        case .optional(let inner):
            return erases(optionalInner(t) ?? t, inner)
        case .existential:
            switch t {
            case .existential, .null:
                return false
            case .named(let n):
                return !(structs[n]?.isClass ?? false)
            default:
                return true
            }
        default:
            return false
        }
    }

    // What the `t` that `e` is worth allocates, if it does.
    func allocation(_ e: Expr, _ t: Ty, _ rules: SafetyRules) -> String? {
        switch e.kind {
        case .str(let pieces):
            for p in pieces {
                if case .interp = p {
                    return "string interpolation"
                }
            }
        case .binary("+", _, _):
            return same(t, .string) ? "string concatenation" : isHeap(t) ? typeMade(t) : nil
        case .array:
            return "an array literal"
        case .dict:
            return "a dictionary literal"
        case .closure:
            return lastClosureCaptured ? "a closure that captures variables" : nil
        case .member(let base, let name):
            guard let bt = rules.types[placeKey(base)] else {
                return nil
            }
            if case .named = bt {
                return nil
            }
            return isHeap(t) && extendedName(bt) == nil ? "'\(name)'" : nil
        case .implicitMember(let name):
            _ = name
        case .call(let callee, _):
            return allocation(callee, t, rules)
        default:
            break
        }
        return nil
    }

    // The same for a call.
    func allocation(_ callee: Callee, _ t: Ty, _ rules: SafetyRules) -> String? {
        if case .named(let n) = t, let info = structs[n] {
            var name = ""
            switch callee {
            case .method(_, let m), .implicit(let m):
                name = m
            default:
                break
            }
            if info.isEnum, info.cases.contains(where: { $0.name == name && $0.indirect && !$0.payload.isEmpty }) {
                return "an 'indirect' enum case"
            }
            // (A noncopyable value is an object too.)
            if info.isClass || (info.noncopyable && !info.isEnum) {
                switch callee {
                case .name(let c):
                    return genericBase(n) == c ? "creating a class instance" : nil
                case .type, .implicit:
                    return "creating a class instance"
                default:
                    return nil
                }
            }
            return nil
        }
        // `s.uppercased()`, which the library does.
        if case .method(_, let m) = callee, let f = lastCall?.sig?.name, f == "__Text_" + m {
            return "'\(m)'"
        }
        if lastCall?.sig != nil {
            // The program's own function, which is checked itself.
            return nil
        }
        switch callee {
        case .method(let recv, let m):
            if m == "append", let rt = rules.types[placeKey(recv)], same(rt, .string) {
                return "appending to a string"
            }
            if case .pointer = t, m == "allocate" {
                return "allocating memory for a pointer"
            }
            return isHeap(t) ? "'\(m)'" : nil
        case .name(let n):
            for s in scopes where s[n] != nil {
                return nil
            }
            // `s.uppercased()`, which the library does.
            if n.hasPrefix("__Text_") {
                return "'\(n.dropFirst(7))'"
            }
            return isHeap(t) && n != "Character" ? typeMade(t) : nil
        case .type:
            return isHeap(t) ? typeMade(t) : nil
        default:
            return nil
        }
    }

    func typeMade(_ t: Ty) -> String {
        switch t {
        case .array:
            return "creating an array"
        case .dict:
            return "creating a dictionary"
        default:
            return "creating a string"
        }
    }
}
