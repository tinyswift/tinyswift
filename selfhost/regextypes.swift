// The outputs of the regular expressions that RegexBuilder makes of parts
// (src/sema/regex_builder.swift). Swift has a declaration for each number of
// captures; here `__RegexTypes<A, B>.Joined` and the like name the type for
// all of them, and `__tsRegexTuple` makes a value of it. As
// src/sema/regex_types.rs.

// What a part gives without its captures, and the types of those.
func regexParts(_ output: Ty) -> (Ty, [Ty]) {
    // (`Void` is the empty tuple.)
    if case .tuple(_, let ts) = output, ts.count > 1 {
        return (ts[0], Array(ts[1...]))
    }
    return (output, [])
}

// The type of `whole` and these captures.
func regexOutput(_ whole: Ty, _ captures: [Ty]) -> Ty {
    if captures.isEmpty {
        return whole
    }
    return .tuple([String](repeating: "", count: captures.count + 1), [whole] + captures)
}

extension Checker {
    // The type `__RegexTypes<A, B>.member`.
    func regexType(_ base: Ty, _ member: String) -> Ty? {
        guard case .named(let n) = base, n.hasPrefix("__RegexTypes<"), let args = typeMembers[n]?.params,
            let a = args["A"], let b = args["B"]
        else {
            return nil
        }
        let (whole, first) = regexParts(a)
        let (_, second) = regexParts(b)
        let text = Ty.named("Substring")
        switch member {
        case "Joined": return regexOutput(text, first + second)
        case "JoinedOptional": return regexOutput(text, first + second.map { Ty.optional($0) })
        case "Optionals": return regexOutput(text, first.map { Ty.optional($0) })
        case "Captured": return regexOutput(text, [a] + second)
        case "Whole": return whole
        default: return nil
        }
    }

    // `Capture { ... }`: checks what is in it, once, and gives `Capture(x)`.
    // (Choosing between functions checks the arguments of each.)
    mutating func regexContent(_ e: Expr) throws -> Expr? {
        guard case .call(let callee, var args) = e.kind, case .name(let n) = callee, contentTakers.contains(n),
            libraryFuncs[n] != nil || libraryGenerics[n] != nil
        else {
            return nil
        }
        for k in 0..<args.count where args[k].label.isEmpty {
            if case .closure = args[k].value.kind {
                let given = args[k].value
                let call = Expr.call(.name("__regexContent"), [unlabeled(given)]).placed(like: given)
                let t = try expr(call, nil)
                args[k] = unlabeled(checked(t, call))
                return Expr(kind: .call(callee, args)).placed(like: e)
            }
        }
        return nil
    }

    // `__tsRegexTuple(w, x, y)`: the tuple `(w, x!.1, y == nil ? nil :
    // y!.1)`, where those that `expected` says may be missing can be.
    mutating func regexTuple(_ e: Expr, _ expected: Ty?) throws -> Expr? {
        guard case .call(.name("__tsRegexTuple"), let args) = e.kind else {
            return nil
        }
        var wanted: [Ty] = []
        if let t = expected, case .tuple(_, let ts) = t {
            wanted = ts
        }
        var out: [Expr] = []
        for (k, a) in args.enumerated() {
            if (k == 0 && a.label.isEmpty) || a.label == "value" {
                out.append(a.value)
                continue
            }
            let t = try expr(a.value, nil)
            let captures = regexParts(optionalInner(t) ?? t).1.count
            let forced = Expr(kind: .force(a.value))
            if !a.label.isEmpty {
                out.append(captures == 0 ? forced : Expr(kind: .field(forced, 0)))
                continue
            }
            for k in 0..<captures {
                let field = Expr(kind: .field(forced, k + 1))
                if out.count < wanted.count && optionalInner(wanted[out.count]) != nil {
                    let missing = Expr(kind: .binary("==", a.value, Expr(kind: .null)))
                    out.append(Expr(kind: .ternary(missing, Expr(kind: .null), field)))
                } else {
                    out.append(field)
                }
            }
        }
        return out.count == 1 ? out[0] : Expr(kind: .tuple([String](repeating: "", count: out.count), out))
    }
}
