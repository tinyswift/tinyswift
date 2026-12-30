// `CustomDebugStringConvertible`, `debugDescription`, `String(reflecting:)`,
// `debugPrint` and `Optional(x)`, as in src/sema/debugging.rs. The library's
// functions for them are in src/sema/literals.swift.

extension Checker {
    // Whether the built-in type `t` is `CustomDebugStringConvertible`.
    func builtinDebug(_ t: Ty) -> Bool {
        switch t {
        case .string, .character, .array, .dict, .optional:
            return true
        default:
            return isFloat(t)
        }
    }

    // Whether the library shows values of type `t`, which has no
    // `debugDescription` of its own.
    func reflects(_ t: Ty) -> Bool {
        if let n = memberOwner(t), getterNamed(n, "debugDescription") != nil {
            return false
        }
        if case .named(let n) = t {
            return isLibraryType(n)
                && [
                "Set", "ArraySlice", "Range", "ClosedRange", "Unicode.Scalar",
            ].contains(genericBase(n))
        }
        return builtinDebug(t)
    }

    // `debugPrint(x)`, `String(reflecting: x)` and `x.debugDescription` call
    // `__tsReflect`, and `Optional(x)` calls `__tsOptional`.
    mutating func debugging(_ e: Expr, _ expected: Ty?) throws -> Ty? {
        switch e.kind {
        case .member(let x, "debugDescription"):
            if case .name("super") = x.kind {
                return nil
            }
            guard let t = try? expr(x, nil), reflects(t) else {
                return nil
            }
            return try redirectValue(.name("__tsReflect"), [unlabeled(x)], nil)
        case .call(.name("debugPrint"), let args):
            if funcs.contains(where: { $0.name == "debugPrint" }) || genericFuncs.contains(where: { $0.name == "debugPrint" }) {
                return nil
            }
            var shown: [Arg] = []
            for a in args {
                if a.label.isEmpty {
                    let x = a.value
                    shown.append(unlabeled(Expr.call(.name("__tsReflect"), [unlabeled(x)]).placed(x.at, end: x.end)))
                } else {
                    shown.append(a)
                }
            }
            let call = Expr.call(.name("print"), shown).placed(like: e)
            return try printTo(call) ?? redirectValue(.name("print"), shown, nil)
        case .call(.name("String"), let args):
            guard args.count == 1, args[0].label == "reflecting" else {
                return nil
            }
            return try redirectValue(.name("__tsReflect"), [unlabeled(args[0].value)], nil)
        case .call(.name("Optional"), let args):
            guard args.count == 1, args[0].label.isEmpty else {
                return nil
            }
            return try redirectValue(.name("__tsOptional"), args, expected)
        default:
            return nil
        }
    }
}
