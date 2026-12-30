// `x(1)` for a value whose type has methods `callAsFunction`, as in
// src/sema/callable.rs.

let callAsFunction = "callAsFunction"

extension Checker {
    // `x(...)` as `x.callAsFunction(...)`, unless `x` is a function.
    func calledValue(_ e: Expr) -> Expr {
        guard case .call(let callee, let args) = e.kind else {
            return e
        }
        var value: Expr
        switch callee {
        case .name(let n):
            if case .none = lookup(n) {
                return e
            }
            value = Expr.name(n).placed(like: e)
        case .method(let recv, let n):
            if n == callAsFunction || n == "init" {
                return e
            }
            value = Expr(kind: .member(recv, n), at: e.at, nameAt: e.nameAt, end: e.end)
        case .value(let f):
            value = f
        default:
            return e
        }
        var trial = self
        // (Not `expr`, which makes a function of a method that is called here.)
        guard let t = try? trial.exprType(value, nil) else {
            return e
        }
        var callable = false
        if case .existential(let all) = t {
            callable = protocolClosure(all).contains { p in
                protocols[p]?.funcs.contains(where: { $0.name == callAsFunction }) ?? false
            }
        } else if let s = trial.memberOwner(t) {
            callable = trial.hasFunctionSubscript(s, callAsFunction, false)
        }
        if !callable {
            return e
        }
        return Expr(kind: .call(.method(value, callAsFunction), args), at: e.at, nameAt: e.nameAt, end: e.end)
    }
}
