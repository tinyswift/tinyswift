// The parts of an assignment's target that are evaluated: what it starts at,
// and indices. (As src/places.rs. The lowering evaluates them in the order
// that they are written.)

// Whether evaluating `e` can do something: it calls more than conversions of
// numbers.
func acts(_ e: Expr) -> Bool {
    switch e.kind {
    case .call(let callee, let args):
        if case .name(let n) = callee, numberTypes.contains(n) {
            return args.contains { acts($0.value) }
        }
        if case .name(keyPathName) = callee {
            // (Only looking at a key path needs its context.)
            return false
        }
        return true
    case .member(let x, _), .field(let x, _), .unary(_, let x), .inOut(let x), .tryExpr(_, let x), .awaitExpr(let x),
            .asyncLet(let x), .consume(let x), .force(let x), .bind(let x), .optional(let x), .paren(let x), .cast(let x, _, _):
        return acts(x)
    case .binary(_, let a, let b), .coalesce(let a, let b), .subscriptExpr(let a, let b):
        return acts(a) || acts(b)
    case .ternary(let a, let b, let c), .subscriptDefault(let a, let b, let c):
        return acts(a) || acts(b) || acts(c)
    case .array(let all), .tuple(_, let all):
        return all.contains { acts($0) }
    case .dict(let keys, let values):
        return keys.contains { acts($0) } || values.contains { acts($0) }
    case .str(let pieces):
        return pieces.contains {
            if case .interp(let x) = $0 {
                return acts(x)
            }
            return false
        }
    default:
        return false
    }
}
let numberTypes = [
    "Int", "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Double", "Float", "Int128",
    "UInt128", "Float16",
]

// The target `e`, whose parts `change` changes: the start of the path and the
// indices, and default values if `defaults`.
func changingParts(_ e: Expr, _ change: (Expr) -> Expr) -> Expr {
    let kind: ExprKind
    switch e.kind {
    case .name, .selfRef, .implicitMember, .tuple:
        return e
    case .member(let b, let m):
        kind = .member(changingParts(b, change), m)
    case .field(let b, let k):
        kind = .field(changingParts(b, change), k)
    case .paren(let b):
        kind = .paren(changingParts(b, change))
    case .force(let b):
        kind = .force(changingParts(b, change))
    case .bind(let b):
        kind = .bind(changingParts(b, change))
    case .optional(let b):
        kind = .optional(changingParts(b, change))
    case .subscriptDefault(let b, let key, let other):
        kind = .subscriptDefault(changingParts(b, change), change(key), change(other))
    case .subscriptExpr(let b, let index):
        let base = changingParts(b, change)
        if case .tuple(let labels, let all) = index.kind {
            kind = .subscriptExpr(base, Expr.tuple(labels, all.map { change($0) }).placed(like: index))
        } else if case .call(.name(let n), let args) = index.kind, n.hasPrefix("__tsSliceIndex") {
            let bounds = args.map { Arg(label: $0.label, value: change($0.value)) }
            kind = .subscriptExpr(base, Expr.call(.name(n), bounds).placed(like: index))
        } else {
            kind = .subscriptExpr(base, change(index))
        }
    default:
        return change(e)
    }
    return Expr(kind: kind).placed(like: e)
}

// `try a[f()] = g()`: what is in front covers the value, and the parts of the
// target.
func covering(_ target: Expr, _ value: Expr) -> (Expr, Expr) {
    let inner: Expr
    var isTry = false
    switch target.kind {
    case .tryExpr("plain", let x):
        inner = x
        isTry = true
    case .awaitExpr(let x):
        inner = x
    default:
        return (target, value)
    }
    let (rest, covered) = covering(inner, value)
    func mark(_ x: Expr) -> Expr {
        return Expr(kind: isTry ? .tryExpr("plain", x) : .awaitExpr(x)).placed(like: x)
    }
    return (changingParts(rest) { acts($0) ? mark($0) : $0 }, mark(covered))
}

// Whether the value of the assignment `s` says that a `try` and an `await` are
// in front of the whole (see `covering`).
func coveredBy(_ s: Stmt) -> (tries: Int, awaits: Int) {
    guard case .assign(_, _, var at) = s.kind else {
        return (0, 0)
    }
    var found = (tries: 0, awaits: 0)
    while true {
        switch at.kind {
        case .tryExpr("plain", let x) where x.at == at.at:
            found.tries = 1
            at = x
        case .awaitExpr(let x) where x.at == at.at:
            found.awaits = 1
            at = x
        default:
            return found
        }
    }
}

// Whether `e` makes a new value of a type, such as `Set<Int>()`.
func makesEmpty(_ e: Expr) -> Bool {
    guard case .call(let callee, let args) = e.kind, args.isEmpty else {
        return false
    }
    switch callee {
    case .name(let n):
        return ["String", "Set", "Array", "Dictionary"].contains(n)
    case .type:
        return true
    default:
        return false
    }
}

func isCall(_ e: Expr) -> Bool {
    switch e.kind {
    case .call:
        return true
    case .paren(let x), .tryExpr(_, let x), .awaitExpr(let x):
        return isCall(x)
    default:
        return false
    }
}

// The declaration of `name` with the value of `e`, which then is `name`.
func holding(_ e: inout Expr, _ name: String) -> Stmt {
    let held = Stmt(kind: .varDecl(false, name, nil, e), at: e.at, end: e.end)
    e = Expr.name(name).placed(like: e)
    return held
}

// `d[k, default: f()] += x` calls `f` only when it is needed:
// `if d[k] == nil { d[k] = f() }; d[k]! += x`. The statements that are to come
// first, if `target` is such a one, which then has no default.
func withoutDefault(_ target: inout Expr, _ op: String, _ value: inout Expr) -> [Stmt] {
    if op == "=", case .subscriptDefault(let base, let key, let other) = target.kind, acts(other) {
        // A value takes its place.
        target = Expr.subscriptExpr(base, key).placed(like: target)
        return []
    }
    let kind: ExprKind
    let first: [Stmt]
    switch target.kind {
    case .member(var b, let m):
        first = withoutDefault(&b, "", &value)
        kind = .member(b, m)
    case .field(var b, let k):
        first = withoutDefault(&b, "", &value)
        kind = .field(b, k)
    case .paren(var b):
        first = withoutDefault(&b, "", &value)
        kind = .paren(b)
    case .force(var b):
        first = withoutDefault(&b, "", &value)
        kind = .force(b)
    case .subscriptExpr(var b, let index):
        first = withoutDefault(&b, "", &value)
        kind = .subscriptExpr(b, index)
    case .subscriptDefault(let start, let written, let other):
        if !acts(other) || makesEmpty(other) {
            return []
        }
        var out: [Stmt] = []
        let base = changingParts(start) {
            var part = $0
            if acts(part) {
                out.append(holding(&part, "part \(out.count) of default"))
            }
            return part
        }
        var key = written
        if acts(written) {
            out.append(holding(&key, "key of default"))
        }
        // The value comes before the default.
        if acts(value) && isCall(value) {
            out.append(holding(&value, "value of default"))
        }
        let element = Expr.subscriptExpr(base, key).placed(like: target)
        let missing = Expr.binary("==", element, Expr(kind: .null)).placed(like: target)
        let fill = Stmt(kind: .assign(element, "=", other), at: target.at, end: target.end)
        out.append(Stmt(kind: .ifStmt([.expr(missing)], [fill], nil), at: target.at, end: target.end))
        first = out
        kind = .force(element)
    default:
        return []
    }
    if !first.isEmpty {
        target = Expr(kind: kind).placed(like: target)
    }
    return first
}

// Whether `e` is written out, so that nothing can change what it gives.
func isWritten(_ e: Expr) -> Bool {
    switch e.kind {
    case .int, .bigInt, .float, .bool, .null, .implicitMember, .closure:
        return true
    case .str(let pieces):
        return pieces.allSatisfy {
            if case .interp = $0 {
                return false
            }
            return true
        }
    case .unary(_, let x), .paren(let x):
        return isWritten(x)
    case .array(let all):
        return all.allSatisfy { isWritten($0) }
    case .tuple(let labels, let all):
        return labels.allSatisfy { $0.isEmpty } && all.allSatisfy { isWritten($0) }
    default:
        return false
    }
}

func isIgnored(_ e: Expr) -> Bool {
    if case .name("_") = e.kind {
        return true
    }
    return false
}

// The names in the places that `e` assigns to.
func targetNames(_ e: Expr) -> [String] {
    switch e.kind {
    case .name(let n):
        return [n]
    case .member(let base, let n):
        return targetNames(base) + [n]
    case .subscriptExpr(let base, _), .field(let base, _):
        return targetNames(base)
    case .tuple(_, let all):
        return all.flatMap { targetNames($0) }
    default:
        return []
    }
}

// `.circle(r)`, which takes its type from the variable that it is for.
func isMade(_ e: Expr) -> Bool {
    if case .call(.implicit, _) = e.kind {
        return true
    }
    return false
}

// The call `e` of a case with names of their own, `$part1_0` and so on, for
// what it takes, unless that is the same after an assignment to one of
// `names`. Those are added to `first`.
func apartArguments(_ e: Expr, _ names: [String], _ part: String, _ first: inout [(String, Expr)]) -> Expr {
    guard case .call(let callee, let args) = e.kind else {
        return e
    }
    var all: [Arg] = []
    for (i, a) in args.enumerated() {
        let name = "\(part)_\(i)"
        if isMade(a.value) {
            all.append(Arg(label: a.label, value: apartArguments(a.value, names, name, &first)))
        } else if staysSame(a.value, names) {
            all.append(a)
        } else {
            first.append((name, a.value))
            all.append(Arg(label: a.label, value: Expr.name(name).placed(like: a.value)))
        }
    }
    return Expr(kind: .call(callee, all), at: e.at, nameAt: e.nameAt, end: e.end)
}

func staysSame(_ e: Expr, _ names: [String]) -> Bool {
    switch e.kind {
    case .name(let n):
        return !names.contains(n)
    case .member(let base, let n):
        return !names.contains(n) && staysSame(base, names)
    case .selfRef:
        return true
    default:
        return isWritten(e)
    }
}

// The statements that `(a, _, b) = (1, f(), x)` stands for (see `apart` in
// src/places.rs).
func apart(_ target: Expr, _ value: Expr) -> [Stmt]? {
    guard case .tuple(let marks, let to) = target.kind, marks.allSatisfy({ $0.isEmpty }) else {
        return nil
    }
    var from: [Expr] = []
    if case .tuple(let labels, let all) = value.kind, all.count == to.count, labels.allSatisfy({ $0.isEmpty }) {
        from = all
    }
    let names = to.flatMap { targetNames($0) }
    if !to.contains(where: { isIgnored($0) }) && !from.contains(where: { isWritten($0) || isMade($0) }) {
        return nil
    }
    var first: [Stmt] = []
    var then: [Stmt] = []
    for (i, t) in to.enumerated() {
        let written = !from.isEmpty && (isWritten(from[i]) || isMade(from[i]))
        var held: [(String, Expr)] = []
        var made = value
        if written {
            made = apartArguments(from[i], names, "$part\(i)", &held)
        } else if !from.isEmpty {
            held.append(("$part\(i)", from[i]))
        }
        for (name, x) in held {
            var one = Stmt.varDecl(false, name, nil, x).placed(target.at, end: value.end)
            one.namesAt = [x.at]
            first.append(one)
        }
        if isIgnored(t) {
            continue
        }
        let part = written ? made : Expr.name("$part\(i)").placed(like: value)
        if let more = apart(t, part) {
            then.append(Stmt.block(more).placed(target.at, end: value.end))
        } else {
            then.append(Stmt.assign(t, "=", part).placed(target.at, end: value.end))
        }
    }
    if from.isEmpty {
        let parts = to.enumerated().map { isIgnored($1) ? "_" : "$part\($0)" }
        var all = Stmt.tupleDecl(false, parts, value).placed(target.at, end: value.end)
        all.namesAt = to.map { $0.at }
        first.append(all)
    }
    return first + then
}
