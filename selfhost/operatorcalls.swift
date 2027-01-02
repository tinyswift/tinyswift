// Calls of operator functions: `a +++ b`, and `a + b` or `a += b` where the
// program declares a function for it. An operator is looked for in every
// type and among the global functions, and chosen by the operands' types.
// As src/sema/operator_calls.rs.

// An operand of an operator.
struct Operand {
    // Its type, unless that depends on the operator.
    let ty: Ty?
    // The operand, checked already if it can be.
    let value: Expr
    // As it is written.
    let source: Expr
}

extension Checker {
    // Whether the program has functions of its own for the operator `name`.
    func hasOperator(_ name: String) -> Bool {
        return operatorNames[name] != nil
    }

    func isUnbound(_ n: String) -> Bool {
        if case .none = lookup(n) {
            return true
        }
        return false
    }

    // `Step { $0 * 2 }` for a generic type: the operator may say what the
    // closure takes.
    func makesOpen(_ e: Expr) -> Bool {
        guard case .call(.name(let n), let args) = e.kind, isGeneric(n) else {
            return false
        }
        for a in args {
            if case .closure = a.value.kind {
                return true
            }
        }
        return false
    }

    // `Vector(repeating: 2.5)` for a generic type: the operator may say
    // what the number is.
    func makesOfNumbers(_ e: Expr) -> Bool {
        guard case .call(.name(let n), let args) = e.kind, isGeneric(n) else {
            return false
        }
        return args.contains { isLiteral($0.value) }
    }

    // Checks an operand that doesn't depend on the operator, so that trying
    // several functions checks it once.
    mutating func operand(_ e: Expr) throws -> Operand {
        var x = e
        while case .paren(let inner) = x.kind {
            x = inner
        }
        var depends = isLiteral(x) || isStrLiteral(x) || isArrayLiteral(x) || isImplicitMember(x) || isKeyPath(x)
        switch x.kind {
        case .closure, .null, .inOut, .tuple:
            depends = true
        case .member(let base, "init"):
            // What it takes says which it is, as for a generic function.
            depends = mayNameType(base)
        case .call:
            depends = depends || makesOfNumbers(x)
        case .name(let n):
            depends = genericFuncs.contains(where: { $0.name == n }) && isUnbound(n)
        default:
            break
        }
        let t: Ty
        do {
            t = try expr(e, nil)
        } catch let u as Unsupported {
            throw u
        } catch let error as CheckError {
            if depends || makesOpen(x) {
                return Operand(ty: nil, value: e, source: e)
            }
            // `<|> text.map { .null }`: the other operand may say of what.
            if error.message.hasPrefix("cannot infer contextual base"), callsWithClosure(x) {
                return Operand(ty: nil, value: e, source: e)
            }
            // A name or a value that is wrong whatever the operator is.
            throw error.within(expr: e)
        }
        if case .null = t {
            return Operand(ty: nil, value: e, source: e)
        }
        if usesExtensions {
            try instantiateExtended(t)
        }
        return Operand(ty: t, value: depends ? e : checked(t, e), source: e)
    }

    // The operands as the arguments of a function with these `inout`
    // parameters: an operator takes `x` where a function takes `&x`.
    func operandArgs(_ operands: [Operand], _ inouts: [Bool], _ passing: [Passing]) -> [Arg] {
        var out: [Arg] = []
        for i in 0..<operands.count {
            let o = operands[i]
            if i < inouts.count && inouts[i] {
                out.append(unlabeled(Expr.inOut(o.source).placed(like: o.source)))
            } else if i < passing.count && passing[i] == .autoclosure {
                out.append(unlabeled(delayed(o.source)))
            } else {
                out.append(unlabeled(o.value))
            }
        }
        return out
    }

    // Whether Swift's own operator `name` takes `operands`: a number and a
    // literal that can be one of its type.
    func isPlain(_ name: String, _ operands: [Operand]) -> Bool {
        if operands.count != 2 || !["+", "-", "*", "/", "%", "<", ">", "<=", ">=", "==", "!="].contains(name) {
            return false
        }
        func fits(_ x: Operand, _ n: Operand) -> Bool {
            guard let t = x.ty, isNumeric(t), !isLiteral(x.value), isLiteral(n.value) else {
                return false
            }
            if isFloat(t) {
                return true
            }
            return n.ty != nil && !isFloat(n.ty!)
        }
        return fits(operands[0], operands[1]) || fits(operands[1], operands[0])
    }

    // The function for the operator `name` that suits the operands, if the
    // program has one.
    mutating func operatorFor(_ name: String, _ operands: [Operand], _ expected: Ty?) throws -> Sig? {
        var found: [Sig] = []
        for owner in structs.keys.sorted() {
            for s in structs[owner]!.staticMethods where s.name == name && !isForwarded(owner, s) {
                found.append(s)
            }
        }
        let names = functionNames(name)
        for s in funcs where names.contains(s.name) {
            found.append(s)
        }
        // Any value can become an `AnyHashable`, but no operator does that alone.
        let hashable = Ty.named("AnyHashable")
        if isLibraryType("AnyHashable") && !operands.contains(where: { $0.ty != nil && same($0.ty!, hashable) }) {
            found = found.filter { !$0.params.contains(where: { same($0, hashable) }) }
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        var best: [Sig] = []
        var bestScore = -1
        var misses: [Sig] = []
        var failure: CheckError? = nil
        // (`"a" + part` is a `String`, which the library's operators of
        // `Substring` and of collections are not to change.)
        var text: Ty? = nil
        if let t = operands[0].ty, same(t, .string) {
            text = t
        }
        for sig in found where sig.params.count == operands.count {
            do {
                try checkArgs(operandArgs(operands, sig.inouts, sig.passing), sig)
            } catch let u as Unsupported {
                throw u
            } catch let error as CheckError {
                failure = error
                misses.append(sig)
                continue
            }
            if let want = expected ?? (sig.decl == noPlace ? text : nil), !convertible(sig.ret, want) {
                misses.append(sig)
                continue
            }
            // One that is not generic is better than one that is.
            let score = 2 * operandScore(operands, sig) + 1
            if score > bestScore {
                best = [sig]
                bestScore = score
            } else if score == bestScore {
                best.append(sig)
            }
        }
        if bestScore <= 2 * operands.count {
            for sig in try genericOperators(name, names, operands, expected) {
                do {
                    try checkArgs(operandArgs(operands, sig.inouts, sig.passing), sig)
                } catch let u as Unsupported {
                    throw u
                } catch let error as CheckError {
                    failure = error
                    misses.append(sig)
                    continue
                }
                // (One of the library's leaves room for Swift's own.)
                if sig.decl == noPlace, let want = expected ?? text, !convertible(sig.ret, want) {
                    continue
                }
                let score = 2 * operandScore(operands, sig)
                if score > bestScore {
                    best = [sig]
                    bestScore = score
                } else if score == bestScore {
                    best.append(sig)
                }
            }
        }
        // `x * 2` is a `Double` for such an `x`, also where the program can
        // multiply one by what a number may stand for, too.
        if expected == nil && !best.isEmpty && bestScore < 2 * operands.count && isPlain(operatorSymbol(name), operands) {
            return nil
        }
        if best.count > 1 {
            throw CheckError(message: "ambiguous use of operator '\(operatorSymbol(name))'")
                .noted(all: best.map { "found candidate '\($0.shownTyped)'" })
        }
        if best.isEmpty && misses.count == 1 {
            guard let error = failure else {
                // The only one gives another type, which is for the caller
                // to say. (One of the library's leaves room for Swift's own.)
                return misses[0].decl == noPlace ? nil : misses[0]
            }
            // One function that nearly fits says best what is wrong.
            if isCustomOperator(name) {
                throw error
            }
        }
        return best.first
    }

    func operandScore(_ operands: [Operand], _ sig: Sig) -> Int {
        var score = 0
        for k in 0..<operands.count {
            if let t = operands[k].ty, same(t, sig.params[k]) {
                score += 1
            }
        }
        return score
    }

    // The instances of generic operator functions for these operands.
    mutating func genericOperators(_ name: String, _ names: [String], _ operands: [Operand], _ expected: Ty?) throws
        -> [Sig]
    {
        var out: [Sig] = []
        for g in genericFuncs where names.contains(g.name) && g.params.count == operands.count {
            do {
                out.append(try instantiate(g, operandArgs(operands, [], paramPassing(g)), expected))
            } catch let u as Unsupported {
                throw u
            } catch {}
        }
        var owners: [String] = []
        for o in operands {
            if let t = o.ty, let n = memberOwner(t), !owners.contains(n) {
                owners.append(n)
            }
        }
        for owner in owners {
            for g in genericMethods[owner] ?? [] where g.decl.name == name && g.decl.params.count == operands.count {
                do {
                    out.append(try instantiate(g.decl, operandArgs(operands, [], paramPassing(g.decl)), expected, owner, g.outer))
                } catch let u as Unsupported {
                    throw u
                } catch {}
            }
        }
        return out
    }

    // `pattern ~= value`, as Swift's library has it: whether a range
    // contains the value, or both are equal.
    mutating func patternMatch(_ pattern: Expr, _ value: Expr, _ operand: Operand, _ expected: Ty?) throws -> Ty {
        if let t = operand.ty, let id = memberOwner(t), id.contains("<"),
            genericBase(id).hasSuffix("Range") || id.hasPrefix("PartialRange")
        {
            return try redirect(.method(pattern, "contains"), [Arg(label: "", value: value)], expected)
        }
        return try replaced(Expr.binary("==", pattern, value).placed(pattern.at, end: value.end), expected)
    }

    // `a +++ b`: a call whose callee is the operator `name`.
    mutating func operatorCall(_ name: String, _ args: [Arg], _ expected: Ty?) throws -> Ty {
        var operands: [Operand] = []
        for a in args {
            if case .inOut(let place) = a.value.kind {
                operands.append(try operand(place))
            } else {
                operands.append(try operand(a.value))
            }
        }
        if let sig = try operatorFor(name, operands, expected) {
            try checkArgs(operandArgs(operands, sig.inouts, sig.passing), sig)
            return sig.ret
        }
        if operatorSymbol(name) == "~=" && args.count == 2 {
            return try patternMatch(args[0].value, args[1].value, operands[0], expected)
        }
        if !hasOperator(name) {
            throw CheckError(message: "cannot find operator '\(operatorSymbol(name))' in scope")
        }
        let types = operands.map { $0.ty == nil ? "_" : "'\(display($0.ty!))'" }
        if types.count == 1 {
            throw CheckError(
                message: "unary operator '\(operatorSymbol(name))' cannot be applied to an operand of type \(types[0])")
        }
        throw CheckError(
            message:
            "binary operator '\(name)' cannot be applied to operands of type \(types.joined(separator: " and "))")
    }

    // Whether both are instances of one generic type, but not the same.
    func areInstances(_ a: Ty, _ b: Ty) -> Bool {
        guard case .named(let x) = a, case .named(let y) = b else {
            return false
        }
        return x != y && x.contains("<") && genericBase(x) == genericBase(y)
    }

    // The call `e` as one that gives a `t`, if it can.
    mutating func madeAs(_ e: Expr, _ t: Ty) -> Expr? {
        guard case .call = e.kind, let given = try? expr(e, t), same(given, t) else {
            return nil
        }
        return Expr.cast(e, "as", written(t)).placed(like: e)
    }

    // One of Swift's own operators, for which the program has functions: a
    // call of one if it suits, or else `nil`.
    mutating func ownOperation(_ e: Expr, _ expected: Ty?) throws -> Ty? {
        callDepth += 1
        defer { callDepth -= 1 }
        switch e.kind {
        case .unary(let op, let x):
            let name = "prefix " + op
            // (`-(3)` for an `Expr` that literals can be is its operator.)
            var own = false
            if case .paren = x.kind, let t = withoutOptionals(expected), !isNumeric(t) {
                own = true
            }
            if !hasOperator(name) || (isLiteral(x) && !own) {
                return nil
            }
            if try operatorFor(name, [try operand(x)], expected) == nil {
                return nil
            }
            return try redirect(.name(name), [unlabeled(x)], expected)
        case .binary(let op, let l, let r):
            if !hasOperator(op) {
                return nil
            }
            let operands = [try operand(l), try operand(r)]
            // `Matrix([[0.5]]) * Matrix([[4]])`: both are `Matrix<Double>`.
            if let a = operands[0].ty, let b = operands[1].ty, areInstances(a, b) {
                if let x = madeAs(r, a) {
                    return try replaced(Expr.binary(op, l, x).placed(like: e), expected)
                }
                if let x = madeAs(l, b) {
                    return try replaced(Expr.binary(op, x, r).placed(like: e), expected)
                }
            }
            // `1.0 / 3` is a `Double`, not a `Decimal`.
            if isLiteral(l) && isLiteral(r), let a = operands[0].ty, let b = operands[1].ty, !same(a, b),
                expected.map({ isNumeric($0) }) != false
            {
                return nil
            }
            if let a = operands[0].ty, let b = operands[1].ty {
                let logic = op == "&&" || op == "||" || op == "<<" || op == ">>" || op == "&<<" || op == "&>>"
                // Those of `Equatable` and `Comparable` types, and the like.
                if !logic && userOperator(op, a, b) != nil {
                    return nil
                }
                // Swift's own operators on its own types, unless the program
                // has one for just these types.
                var own = false
                if let n = memberOwner(a), builtinSelf(n) == nil {
                    own = true
                }
                if same(a, b) && !own && operatorFunc(op, a) == nil {
                    return nil
                }
            }
            if try operatorFor(op, operands, expected) == nil {
                return nil
            }
            return try redirect(.name(op), [unlabeled(l), unlabeled(r)], expected)
        default:
            return nil
        }
    }

    // `a += b` where the program has a function `+=` that suits.
    mutating func ownAssignment(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        if op != "=", let call = changeMoment(target, op, value) {
            return call
        }
        if getterMethods, let call = try setComputedLocal(target, op, value) {
            return call
        }
        if let call = try setKeyPath(target, op, value) {
            return call
        }
        if let call = try setSuper(target, op, value) {
            return call
        }
        if functionSubscripts, let call = try setFunctionSubscript(target, op, value) {
            return call
        }
        if erased.hasSetter, let call = try setOpened(target, op, value) {
            return call
        }
        if let call = textAssignment(target, op, value) {
            return call
        }
        if op == "=" || !hasOperator(op) {
            return nil
        }
        if case .optional = target.kind {
            return nil
        }
        guard let t = try? expr(target, nil) else {
            return nil
        }
        let operands = [Operand(ty: t, value: target, source: target), try operand(value)]
        if try operatorFor(op, operands, nil) == nil {
            return nil
        }
        return Expr.call(.name(op), [unlabeled(target), unlabeled(value)]).placed(target.at, target.at, end: value.end)
    }

    // Notes the generic operators of the library's protocols, which its types
    // get only when they are used, and those of the program's generic types,
    // whose first instance an operand may make.
    mutating func findLibraryOperators(_ items: [Item]) {
        for item in items {
            if case .typeDecl(let d) = item, !d.generics.isEmpty {
                for m in d.body.methods where m.nameAt != noPlace && isOperator(m.name) {
                    operatorNames[m.name] = true
                }
            }
            guard case .extensionDecl(let d) = item else {
                continue
            }
            // (Vectors take numbers as they are written, too.)
            let all = d.name == "SIMD"
            for m in d.body.methods where m.nameAt == noPlace && (all || !m.generics.isEmpty) && isOperator(m.name) {
                operatorNames[m.name] = true
            }
        }
    }

    // The rules for where an operator function may be, and what it takes.
    mutating func operatorDecl(_ f: FuncDecl, _ sig: Sig, _ owner: String?) throws {
        if let o = owner, isForwarded(o, sig) {
            return
        }
        // (The library's generic ones are those of `RangeReplaceableCollection`,
        // and those that it gives a type of the program are of `Numeric`.
        // Times also take seconds and intervals, and measurements numbers.)
        let isTime = owner == "DispatchTime" || owner == "DispatchWallTime" || owner == "Int128" || owner == "UInt128" || owner?.hasPrefix("Measurement<") == true
        let isGiven = f.nameAt == noPlace
            && (isTime || owner.map({ conforms(selfTypeOf($0), "AdditiveArithmetic") }) == true)
        if !isOperator(f.name) || (f.nameAt == noPlace && f.generics.isEmpty && !isGiven) {
            return
        }
        operatorNames[f.name] = true
        if f.nameAt == noPlace {
            return
        }
        let name = operatorSymbol(f.name)
        let unary = name != f.name
        if let o = owner {
            let own = selfTypeOf(o)
            if f.kind != "static" {
                throw CheckError(
                    message: "operator '\(name)' declared in type '\(display(own))' must be 'static'", at: f.nameAt, end: f.nameAt + name.count)
            }
            var takes = false
            for p in sig.params {
                // Any instance of a generic type will do.
                if case .named(let n) = p {
                    takes = takes || genericBase(n) == genericBase(o) || isSubclass(o, n)
                }
            }
            if !takes && builtinSelf(o) == nil {
                throw CheckError(
                    message: "member operator '\(name)' must have at least one argument of type '\(display(own))'",
                    at: f.nameAt, end: f.nameAt + name.count)
            }
        }
        if unary {
            if sig.params.count != 1 {
                let word = f.name.hasPrefix("prefix ") ? "prefix" : "postfix"
                throw CheckError(message: "'\(word)' requires a function with one argument", at: f.nameAt, end: f.nameAt + name.count)
            }
        } else if sig.params.count == 1 {
            throw CheckError(
                message: "unary operator implementation must have a 'prefix' or 'postfix' modifier", at: f.nameAt, end: f.nameAt + name.count)
        } else if sig.params.count != 2 {
            throw CheckError(message: "operators must have one or two arguments", at: f.nameAt, end: f.nameAt + name.count)
        }
    }
}

// Whether `name` is an operator that Swift doesn't have.
func isCustomOperator(_ name: String) -> Bool {
    let own = [
        "+", "-", "*", "/", "%", "==", "!=", "<", ">", "<=", ">=", "&&", "||", "&", "|", "^", "<<", ">>", "===", "!==",
        "prefix -", "prefix !", "prefix ~",
    ]
    return !own.contains(name) && !name.hasSuffix("=")
}

// Whether `e` is a call with a closure, or a member of one.
func callsWithClosure(_ e: Expr) -> Bool {
    switch e.kind {
    case .call(let callee, let args):
        for a in args {
            if case .closure = a.value.kind {
                return true
            }
        }
        if case .method(let base, _) = callee {
            return callsWithClosure(base)
        }
        return false
    case .member(let base, _):
        return callsWithClosure(base)
    default:
        return false
    }
}
