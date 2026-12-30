// What a name in generic code refers to, as in src/sema/static_choice.rs:
// that is settled once, by what the constraints promise, not anew for the
// types of each instance.
//
// The first pass over a program checks each instance with its own types, so
// a call there can take an overload, or a member of a type, that Swift does
// not see from the generic code. The second pass checks generic code with
// stand-ins, and notes here what each name refers to. Where an instance took
// something else, the program is checked again, with a copy of the right
// function under a name of its own, which `Checker.settled` puts at these
// places.

// A function that there can be a copy of.
struct Choice {
    let name: String
    // Copies of an initializer differ in the first argument's label.
    let isInit: Bool
}

// The names at some place, and what stands there instead.
struct Settled {
    let from: String
    let to: String
    let isInit: Bool
}

final class StaticChoice {
    // The functions that share their name with others, by where they are
    // declared, and those names.
    var choices: [Int: Choice] = [:]
    var names: [String: Bool] = [:]
    // The places of such names, and where the functions are declared that
    // the instances and the stand-ins found there, or the members of
    // `any P` values.
    var found: [Int: [Int]] = [:]
    var noted: [Int: Int] = [:]
    var opened: [Int: Int] = [:]
    // Whether what is checked settles what its names refer to, in the second
    // pass.
    var isSecond = false
    var settles = false
    // What the names at some places are to be.
    var settled: [Int: Settled] = [:]

    // Notes that the name at `at` refers to the function declared at `decl`.
    func note(_ name: String, _ at: Int, _ decl: Int) {
        if names.isEmpty || at < 0 || decl < 0 || names[firstPart(name)] == nil {
            return
        }
        if isSecond {
            if settles {
                noted[at] = decl
            }
        } else if !(found[at] ?? []).contains(decl) {
            found[at, default: []].append(decl)
        }
    }

    // Finds the functions that there can be a copy of.
    func start(_ items: [Item]) {
        var count: [String: Int] = [:]
        func add(_ name: String) {
            count[name, default: 0] += 1
        }
        func addBody(_ body: TypeBody) {
            body.fields.forEach { add($0.name) }
            body.statics.forEach { add($0.name) }
            for m in body.methods where m.kind != "setter" {
                add(m.name)
            }
        }
        var protocols: [String: ProtocolDecl] = [:]
        var classes: [String: Bool] = [:]
        for item in items {
            switch item {
            case .function(let f):
                add(firstPart(f.name))
            case .typeDecl(let d):
                addBody(d.body)
                if d.kind != "struct" {
                    classes[d.name] = true
                }
            case .extensionDecl(let d):
                addBody(d.body)
            case .enumDecl(let d):
                addBody(d.body)
            case .protocolDecl(let p):
                protocols[p.name] = p
            default:
                break
            }
        }
        func shared(_ name: String) -> Bool {
            return count[name] ?? 0 > 1
        }
        // (What a protocol requires, each type has its own of.)
        func requires(_ p: String, _ m: FuncDecl) -> Bool {
            var left = [p]
            var seen: [String: Bool] = [:]
            while let p = left.popLast() {
                guard seen[p] == nil, let d = protocols[p] else {
                    continue
                }
                seen[p] = true
                if d.props.contains(where: { $0.name == m.name })
                    || d.funcs.contains(where: { $0.name == m.name && paramLabels($0) == paramLabels(m) })
                {
                    return true
                }
                left += d.parents
            }
            return false
        }
        func consider(_ f: FuncDecl) {
            if f.nameAt >= 0 && isWord(f.name) {
                choices[f.nameAt] = Choice(name: f.name, isInit: f.kind == "init")
                names[firstPart(f.name)] = true
            }
        }
        func members(_ methods: [FuncDecl], _ p: String) {
            for m in methods where shared(m.name) && !requires(p, m) {
                if m.kind == "init" {
                    if let first = m.params.first, first.defaultValue == nil && !first.variadic {
                        consider(m)
                    }
                } else if m.kind != "deinit" && m.name != "subscript" && !m.name.contains("$") {
                    consider(m)
                }
            }
        }
        for item in items {
            switch item {
            case .function(let f) where f.externC == nil && shared(firstPart(f.name)):
                consider(f)
            case .extensionDecl(let d) where classes[d.name] == nil:
                members(d.body.methods, d.name)
            case .typeDecl(let d) where classes[d.name] == nil:
                members(d.body.methods, "")
            case .enumDecl(let d):
                members(d.body.methods, "")
            default:
                break
            }
        }
    }

    // Whether an instance took what the generic code does not say; `settled`
    // says what to do then.
    func differs() -> Bool {
        var different = false
        for (at, decl) in noted where choices[decl] != nil {
            different = different || (found[at] ?? []).contains { $0 != decl }
        }
        // (A type can have its own.)
        for (at, decl) in opened where choices[decl] != nil {
            noted[at] = decl
            different = true
        }
        if !different {
            return false
        }
        for (at, decl) in noted {
            if let c = choices[decl] {
                settled[at] = Settled(from: firstPart(c.name), to: copyName(c.name, decl), isInit: c.isInit)
            }
        }
        return true
    }

    // `items` with the copies that are used.
    func withCopies(_ items: [Item]) -> [Item] {
        var used: [Int: Bool] = [:]
        for (at, _) in settled {
            used[noted[at]!] = true
        }
        func body(_ b: TypeBody) -> TypeBody {
            var b = b
            for m in b.methods where used[m.nameAt] != nil {
                b.methods.append(copy(m))
            }
            return b
        }
        var out: [Item] = []
        var functions: [Item] = []
        for item in items {
            switch item {
            case .function(let f):
                if used[f.nameAt] != nil {
                    functions.append(.function(copy(f)))
                }
                out.append(item)
            case .typeDecl(let d):
                var new = d
                new.body = body(d.body)
                out.append(.typeDecl(new))
            case .extensionDecl(let d):
                var new = d
                new.body = body(d.body)
                out.append(.extensionDecl(new))
            case .enumDecl(let d):
                var new = d
                new.body = body(d.body)
                out.append(.enumDecl(new))
            default:
                out.append(item)
            }
        }
        return out + functions
    }

    func copy(_ f: FuncDecl) -> FuncDecl {
        var f = f
        if f.kind == "init" {
            f.params[0].label = copyName(paramLabels(f)[0], f.nameAt)
            f.params[0].oneName = false
        } else {
            f.name = copyName(f.name, f.nameAt)
        }
        return f
    }
}

// The name of the copy of `name`, which is declared at `at`.
func copyName(_ name: String, _ at: Int) -> String {
    let base = name.isEmpty ? "_" : name
    return isMarked(base) ? "\(base)_0d\(at)" : "\(base)\(renameMark)0d\(at)"
}

// `name` without its module.
func firstPart(_ name: String) -> String {
    return splitMark(name)?.0 ?? name
}

// Whether `name` is no operator.
func isWord(_ name: String) -> Bool {
    guard let c = name.first else {
        return false
    }
    return c == "_" || c.isLetter
}

extension Checker {
    // `e` with the copy that its name refers to, if there is one.
    func settled(_ e: Expr) -> Expr {
        let at = access.isUser(e.nameAt) ? e.nameAt : e.at
        guard let s = choice.settled[at] else {
            return e
        }
        switch e.kind {
        case .name(let n) where firstPart(n) == s.from && !s.isInit:
            return Expr.name(s.to).placed(like: e)
        case .member(let base, let n) where firstPart(n) == s.from && !s.isInit:
            return Expr.member(base, s.to).placed(like: e)
        case .call(let callee, var args):
            if s.isInit {
                if args.isEmpty || isMarked(args[0].label) {
                    return e
                }
                args[0] = Arg(label: copyName(args[0].label, choice.noted[at]!), value: args[0].value)
                return Expr.call(callee, args).placed(like: e)
            }
            switch callee {
            case .name(let n) where firstPart(n) == s.from:
                return Expr.call(.name(s.to), args).placed(like: e)
            case .method(let recv, let n) where firstPart(n) == s.from:
                return Expr.call(.method(recv, s.to), args).placed(like: e)
            case .implicit(let n) where firstPart(n) == s.from:
                return Expr.call(.implicit(s.to), args).placed(like: e)
            default:
                return e
            }
        default:
            return e
        }
    }

    // Notes which member `name` of an `any` the place `at` refers to, if it
    // is not required but comes from an extension. (`labels`: of a method.)
    func noteMember(_ any: [String], _ name: String, _ labels: [String]?, _ at: Int) {
        if choice.names.isEmpty || at < 0 || choice.isSecond || choice.names[firstPart(name)] == nil {
            return
        }
        func fits(_ f: FuncDecl) -> Bool {
            if let l = labels {
                return f.name == name && f.kind == "normal" && paramLabels(f) == l
            }
            return f.name == name && f.kind == "getter"
        }
        let ps = protocolClosure(any)
        for p in ps {
            guard let d = protocols[p] else {
                continue
            }
            if labels == nil ? d.props.contains(where: { $0.name == name }) : d.funcs.contains(where: { fits($0) }) {
                return
            }
        }
        // (Those of a protocol come before those of what it inherits from.)
        for p in ps {
            let all = (protoMembers[p] ?? []).filter { fits($0) }
            if all.count == 1 {
                choice.opened[at] = all[0].nameAt
            }
            if !all.isEmpty {
                return
            }
        }
    }
}
