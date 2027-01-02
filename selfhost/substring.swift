// `Substring`, a struct of the library (src/sema/substring.swift). It has
// the members that depend on its indices, or that give another `Substring`;
// the rest are `String`'s, of a copy of the characters.

extension Checker {
    // Whether `t` is the library's `Substring`.
    func isSubstring(_ t: Ty) -> Bool {
        guard case .named(let n) = t, n == "Substring", let info = structs[n] else {
            return false
        }
        return info.fields.contains(where: { $0.name == "__base" })
    }

    // The characters of the `Substring` `e`, as a `String`.
    mutating func substringText(_ e: Expr) -> Expr {
        return Expr.member(checked(.named("Substring"), e), "description").placed(like: e)
    }

    // Whether the member `name` of a value of type `t` is `String`'s.
    func isTextMember(_ t: Ty, _ name: String) -> Bool {
        guard isSubstring(t) else {
            return false
        }
        let info = structs["Substring"]!
        if info.methods.contains(where: { $0.name == name }) || fieldNamed(info, name) != nil
            || info.getters.contains(where: { $0.name == name })
        {
            return false
        }
        return isBuiltinMethod("String", name) || builtinProperty(.string, name) != nil || memberFuncs["__String_\(name)"] != nil
            || memberFuncs["__String_get_\(name)"] != nil
    }

    // The call of a method that a `Substring` has from `String`, or gives
    // characters to, or nil.
    mutating func substringMethod(
        _ rt: Ty, _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty? {
        if case .array(let elem) = rt, name == "joined", isSubstring(elem) {
            return try redirect(.name("__tsJoinedText"), [unlabeled(checked(rt, recv))] + args, expected)
        }
        guard isSubstring(rt) else {
            return nil
        }
        if isTextMember(rt, name) {
            return try redirectMethod(checked(.string, substringText(recv)), name, args, labels, expected)
        }
        // Its own methods take a `Substring` where they say `String`.
        var texts: [Arg] = []
        var changed = false
        for a in args {
            let text = plainExpr(a.value) && isSubstring((try? expr(a.value, nil)) ?? .void)
            changed = changed || text
            texts.append(text ? Arg(label: a.label, value: substringText(a.value)) : a)
        }
        return changed ? try redirectMethod(recv, name, texts, labels, expected) : nil
    }

    // `l op r` where one operand is a `Substring` and the other a `String`:
    // both are strings, unless `l + r` is to be a `Substring`.
    mutating func textOperands(_ op: String, _ l: Expr, _ lt: Ty, _ r: Expr, _ rt: Ty, _ want: Ty?) throws -> Ty? {
        let part = isSubstring(lt)
        if part ? !same(rt, .string) : !(same(lt, .string) && isSubstring(rt)) {
            return nil
        }
        var (a, b) = (l, r)
        if op == "+" && (want == nil ? part : isSubstring(want!)) {
            let whole = Expr.call(.name("Substring"), [unlabeled(part ? r : l)]).placed(like: part ? r : l)
            if part {
                b = whole
            } else {
                a = whole
            }
        } else if part {
            a = substringText(l)
        } else {
            b = substringText(r)
        }
        let t = try binary(op, a, b, want)
        rewrite = Rewrite(depth: exprDepth, expr: .binary(op, a, b), expected: want)
        return t
    }

    func isSlice(_ t: Ty) -> Bool {
        guard case .named(let n) = t else {
            return false
        }
        return n.hasPrefix("ArraySlice<")
    }

    // `let all: [Int] = xs[1...] + ys`: an operand that is a slice becomes
    // an array.
    func arrayOfSlice(_ e: Expr, _ t: Ty) -> Expr {
        return isSlice(t) ? Expr.call(.name("Array"), [unlabeled(e)]).placed(like: e) : e
    }

    // `text += "x"` on a `Substring`, or of one to a string, or `+=` on an
    // `ArraySlice`, as a call.
    // `p += 1` moves a pointer, as another one.
    mutating func textAssignment(_ target: Expr, _ op: String, _ value: Expr) -> Expr? {
        guard op == "+=" || op == "-=", let t = try? expr(target, nil) else {
            return nil
        }
        if case .pointer(let to, let mutable) = t {
            let name = (op == "+=" ? "__tsForward" : "__tsBack") + (mutable ? "" : "Const") + (same(to, .void) ? "Raw" : "")
            let p = Expr(kind: .inOut(target), at: target.at, nameAt: target.nameAt, end: target.end)
            return Expr.call(.name(name), [unlabeled(p), unlabeled(value)]).placed(target.at, end: value.end)
        }
        if op == "-=" {
            return nil
        }
        var value = value
        if same(t, .string) {
            guard plainExpr(value), let vt = try? expr(value, .string), isSubstring(vt) else {
                return nil
            }
            value = substringText(value)
        } else if !isSubstring(t) && !isSlice(t) {
            return nil
        }
        return Expr.call(.method(target, "append"), [Arg(label: "contentsOf", value: value)])
            .placed(target.at, end: value.end)
    }
}
