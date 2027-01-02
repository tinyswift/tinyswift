// `x.name` for a value whose type is marked `@dynamicMemberLookup` and has no
// `name`: `x[dynamicMember: \.name]`, or `x[dynamicMember: "name"]`, as in
// src/sema/dynamic_members.rs.

let dynamicMemberLabel = "dynamicMember"

func isDynamicSubscript(_ f: FuncDecl) -> Bool {
    return f.params.first?.label == dynamicMemberLabel
}

extension Checker {
    // Notes whether a type of `items` has such a subscript.
    mutating func noteDynamicMembers(_ items: [Item]) {
        for item in items {
            switch item {
            case .typeDecl(let d), .extensionDecl(let d):
                dynamicMembers = dynamicMembers || d.body.methods.contains { isDynamicSubscript($0) }
            case .enumDecl(let d):
                dynamicMembers = dynamicMembers || d.body.methods.contains { isDynamicSubscript($0) }
            case .protocolDecl(let d):
                dynamicMembers = dynamicMembers || d.funcs.contains { isDynamicSubscript($0) }
            default:
                break
            }
        }
    }

    // `x.name`, also in `x.name(...)`, as the subscript that it means.
    // (And members of the class of an `any P`, see superbounds.swift.)
    func withDynamicMember(_ written: Expr) -> Expr {
        var e = withSuperMember(written)
        if wrappedLocals, case .name(let n) = e.kind, let place = wrappedLocal(n, e) {
            e = place
        }
        if !placedGetters.isEmpty, case .subscriptExpr = placedGetter(e).kind {
            return placedGetter(e)
        }
        if ownedPointers, let place = ownedPlace(e) {
            return place
        }
        if !dynamicMembers {
            return e
        }
        switch e.kind {
        case .member(let base, let name):
            return dynamicMember(base, name, e) ?? e
        case .call(.method(let base, let name), let args) where name != "init":
            let value = Expr(kind: .member(base, name), at: base.at, nameAt: e.nameAt, end: e.nameAt + name.utf8.count)
            guard let made = dynamicMember(base, name, value) else {
                return e
            }
            return Expr(kind: .call(.value(made), args), at: e.at, nameAt: e.nameAt, end: e.end)
        default:
            return e
        }
    }

    func dynamicMember(_ base: Expr, _ name: String, _ e: Expr) -> Expr? {
        if case .checked = base.kind {
            return nil
        }
        if name.hasPrefix("__") || name.hasPrefix("$") || isNamed(name, "subscript") {
            return nil
        }
        var trial = self
        guard let t = try? trial.exprType(base, nil) else {
            return nil
        }
        switch t {
        case .named(let n):
            if trial.hasFunctionSubscript(n, name, false) {
                return nil
            }
            if !trial.hasSubscript(n) && !trial.hasFunctionSubscript(n, "subscript", false) {
                return nil
            }
        case .existential:
            break
        default:
            return nil
        }
        // What the type has itself comes first.
        let own = Expr(kind: .member(trial.checked(t, base), name), at: e.at, nameAt: e.nameAt, end: e.end)
        do {
            _ = try trial.exprType(own, nil)
            return nil
        } catch let error as CheckError {
            if !error.message.contains("has no member") {
                return nil
            }
        } catch {
            return nil
        }
        let at = e.nameAt
        let end = at + name.utf8.count
        let step = Expr(kind: .member(Expr.name("$0").placed(at, end: end), name), at: at, nameAt: at, end: end)
        var c = Closure(params: [], implicitParams: true, ret: nil, body: [Stmt(kind: .expr(step), at: at, end: end)])
        c.usedParams = 1
        let closure = Expr.closure(c).placed(at, end: end)
        let path = Expr.call(.name(keyPathName), [unlabeled(closure)]).placed(at, end: end)
        for key in [path, Expr.str([.lit(name)]).placed(at, end: end)] {
            let index = Expr.tuple([dynamicMemberLabel], [key]).placed(at, end: end)
            let made = Expr(kind: .subscriptExpr(base, index), at: e.at, nameAt: e.nameAt, end: e.end)
            var trial = self
            do {
                _ = try trial.exprType(made, nil)
                return made
            } catch let error as CheckError {
                // (`subscript<T>(dynamicMember: String) -> T?`: what is
                // wanted says what `T` is.)
                if error.message.contains("could not be inferred") {
                    return made
                }
            } catch {
                continue
            }
        }
        return nil
    }
}
