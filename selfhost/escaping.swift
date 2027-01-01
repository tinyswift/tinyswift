// Rejects keeping a closure that a function gets as a parameter without
// `@escaping`, as in src/sema/exclusivity.rs: it may use variables that are
// gone after the call.
//
// The checker may look at an expression several times, in different places
// of a call it tries. So it notes where such parameters are used, and which
// arguments are for parameters that are not `@escaping` themselves; what is
// left at the end was kept.

struct KeptClosure {
    let at: Int
    let end: Int
    let name: String
    // Captured by the closure there, or the expression there.
    let isCapture: Bool
}

final class Escapes {
    var found: [Int: KeptClosure] = [:]
    // Where values start that are not kept.
    var lent: [Int: Bool] = [:]

    // What gets `e` uses it during a call only.
    func lend(_ e: Expr) {
        if case .paren(let inner) = e.kind {
            lend(inner)
        } else {
            lent[e.at] = true
        }
    }

    func note(_ at: Int, _ end: Int, _ name: String, isCapture: Bool) {
        if at != noPlace && found[at] == nil {
            found[at] = KeptClosure(at: at, end: end, name: name, isCapture: isCapture)
        }
    }

    func check() throws {
        var first: KeptClosure? = nil
        for (at, k) in found where lent[at] == nil {
            if first == nil || at < first!.at {
                first = k
            }
        }
        guard let k = first else {
            return
        }
        let message = k.isCapture ? "escaping closure captures non-escaping parameter '\(k.name)'"
            : "using non-escaping parameter '\(k.name)' in a context expecting an '@escaping' closure"
        throw CheckError(message: message, at: k.at, end: k.end)
            .noted("declare the parameter as '\(k.name): @escaping ...'")
    }
}
