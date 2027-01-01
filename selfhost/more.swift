// Types of the library that only the programs that name one get
// (src/sema/more.swift, more_collections.swift), as in src/sema/more.rs.

extension Checker {
    // `print(a, b, to: &stream)` as a call of the library's `__tsPrintTo`.
    mutating func printTo(_ e: Expr) throws -> Ty? {
        guard case .call(.name(let called), let args) = e.kind else {
            return nil
        }
        // `Swift.print` where the program has a `print` of its own.
        let named = called == "__tsSwift_print"
        let streams = args.contains(where: { $0.label == "to" })
        if !named {
            guard called == "print", streams,
                libraryFuncs["__tsPrintTo"] != nil || genericFuncs.contains(where: { $0.name == "__tsPrintTo" }),
                !funcs.contains(where: { $0.name == "print" }), !genericFuncs.contains(where: { $0.name == "print" })
            else {
                return nil
            }
        }
        var stream: [Arg] = []
        var items: [Expr] = []
        var rest: [Arg] = []
        for a in args {
            if a.label == "to" {
                stream.append(unlabeled(a.value))
            } else if a.label.isEmpty {
                items.append(Expr(kind: .str([.interp(a.value)])).placed(like: a.value))
            } else {
                rest.append(a)
            }
        }
        stream.append(unlabeled(Expr.array(items).placed(like: e)))
        return try redirectValue(.name(streams ? "__tsPrintTo" : "__tsPrintTexts"), stream + rest, nil)
    }

    // An `AnyHashable` keeps a value of type `t` as an `Any`, and compares it
    // with others. (The library's functions are not checked by themselves.)
    mutating func noteHashable(_ t: Ty) throws {
        let any = Ty.existential([])
        noteErased(t, any)
        let saved = typeParams
        typeParams["H"] = t
        defer { typeParams = saved }
        _ = try expr(Expr(kind: .cast(checked(any, .null), "as?", .name("H"))), nil)
    }

    // `let h: AnyHashable = x`: the type of `AnyHashable(x)`, which `e` then
    // stands for.
    mutating func asAnyHashable(_ e: Expr, _ t: Ty) throws -> Ty? {
        guard case .named("AnyHashable") = t, isLibraryType("AnyHashable") else {
            return nil
        }
        switch e.kind {
        case .null, .implicitMember:
            return nil
        default:
            break
        }
        guard let have = try? expr(e, nil), !same(have, t), isHashable(have) else {
            return nil
        }
        if let inner = optionalInner(have), same(inner, t) {
            return nil
        }
        return try redirectValue(.name("AnyHashable"), [unlabeled(e)], t)
    }
}
