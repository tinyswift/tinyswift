// Classes that inherit from generic classes, and generic classes that
// inherit. Those take part in inheritance as ordinary classes do, so for
// `class D: Base<Int>` the generic class `Base` is copied to a class
// `Base<Int>` of its own before anything is checked, in which `T` is a name
// for `Int`. Which copies a program needs is only known while it is
// checked: when one is missing, the check starts again with it.

// An instance that a program needs as a class of its own.
struct NeededCopy {
    let template: String
    let args: [TypeRef]
    // `Base<Int>`
    let name: String
}

// A copy of a generic class, or of a type nested in one.
struct ClassCopy {
    let needed: NeededCopy
    // The name of the declaration, and that of the copy.
    let template: String
    let name: String
    // What the names of the parameters, of the class and of its aliases are
    // in the copy.
    let names: [String: String]
}

// What stops a check that needs another copy.
let missingCopy = "a generic superclass is missing"

// What the checker knows about classes and their members beyond what they
// declare.
final class ClassFacts {
    var needed: [NeededCopy] = []
    // Those that turned out to be missing.
    var missing: [NeededCopy] = []
    var copies: [ClassCopy] = []
    var copied: [String: Bool] = [:]
    // The generic parameters in the copies.
    var params: [String: Ty] = [:]
    // Where the members marked `final` and `class` are named.
    var finals: [Int: Bool] = [:]
    var ofClass: [Int: Bool] = [:]
    // See dynamicself.swift.
    var overridesStatic = false
    var origins: [String: String] = [:]
    var dependent: [Int: Bool] = [:]
    // The members with the type `Self`.
    var returnsSelf: [Int: Bool] = [:]
    // The next initializer is called on `Self` of a class that may have
    // subclasses.
    var dynamicInit = false

    init() {}
}

// Whether `t` mentions an instance of a generic type.
func usesGenerics(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .generic:
        return true
    case .optional(let x), .array(let x), .member(let x, _):
        return usesGenerics(x)
    case .dict(let k, let v):
        return usesGenerics(k) || usesGenerics(v)
    case .tuple(_, let ts):
        return ts.contains { usesGenerics($0) }
    case .function(let ps, let r, _):
        return ps.contains { usesGenerics($0) } || usesGenerics(r)
    case .existential:
        return sameTypes(in: t).contains { usesGenerics($0) }
    default:
        return false
    }
}

// Whether `items` may need copies.
func mayNeedCopies(_ items: [Item]) -> Bool {
    var generic = false
    var inherits = false
    for item in items {
        if case .typeDecl(let d) = item, d.kind == "class" {
            generic = generic || !d.generics.isEmpty
            inherits = inherits || d.superclass != nil
        }
    }
    return generic && inherits
}

func lastPart(_ name: String) -> String {
    return splitLastDot(name)?[1] ?? name
}

// Before the name of a property: a call of the superclass's getter or setter
// (`Checker.superCall`).
let superGetter = "$get super."
let superSetter = "$set super."

extension Checker {
    // What the generic parameter `name` stands for here.
    func param(_ name: String) -> Ty? {
        return typeParams[name] ?? facts.params[name]
    }

    // `checkProgram`, with the copies in `needed`, to which it adds those
    // that it turns out to need.
    mutating func checkCopying(_ source: File, _ standIns: StandInUses?, _ needed: inout [NeededCopy]) throws {
        do {
            try checkWithCopies(source, standIns, &needed)
        } catch let error as CheckError {
            var e = error
            if let text = source.unavailable.explained(e.message) {
                e.message = text
                e.notes = []
            }
            throw e
        }
    }

    mutating func checkWithCopies(_ source: File, _ standIns: StandInUses?, _ needed: inout [NeededCopy]) throws {
        if !mayNeedCopies(source.items) {
            try checkProgram(source, standIns)
            return
        }
        while true {
            facts.needed = needed
            var failure: Error? = nil
            do {
                try checkProgram(source, standIns)
            } catch {
                failure = error
            }
            let count = needed.count
            for n in facts.missing where !needed.contains(where: { $0.name == n.name }) {
                needed.append(n)
            }
            if needed.count == count {
                if let e = failure {
                    throw e
                }
                return
            }
            startAgain()
        }
    }

    mutating func startAgain() {
        var next = Checker(library: library)
        next.keepBodies = keepBodies
        if let s = safety {
            next.safety = SafetyRules(noAlloc: s.noAlloc, strict: s.strict)
        }
        next.recorder = recorder
        next.choice = choice
        recorder?.types = []
        recorder?.isOn = true
        self = next
    }

    // The copies that are needed, from the generic types in `items`.
    mutating func classCopies() throws -> [Item] {
        var out: [Item] = []
        for k in 0..<facts.needed.count {
            let n = facts.needed[k]
            guard let root = genericStructs[n.template] else {
                continue
            }
            let mark = "\(renameMark)g\(k)"
            var names = [lastPart(n.template): lastPart(n.template) + mark]
            for g in root.generics {
                names[g.name] = g.name + mark
            }
            for (member, _) in genericAliases[n.template] ?? [] {
                names[member] = member + mark
            }
            let made = withNested(Instance(template: n.template, name: n.name, decl: root, enumDecl: nil))
            for m in made {
                for st in m.decl?.body.statics ?? m.enumDecl!.body.statics {
                    throw CheckError(
                        message: "static stored properties not supported in generic types", at: st.nameAt)
                }
                if var d = m.decl {
                    d.name = m.name
                    d.generics = []
                    out.append(try renamed(.typeDecl(d), names))
                } else if var d = m.enumDecl {
                    d.name = m.name
                    d.generics = []
                    out.append(try renamed(.enumDecl(d), names))
                }
                if finalClasses.contains(m.template) {
                    finalClasses.append(m.name)
                }
                if uncheckedSendable.contains(m.template) {
                    uncheckedSendable.append(m.name)
                }
                if let declared = constraints.declared[m.template] {
                    constraints.declared[m.name] = declared
                    for p in declared {
                        if let all = constraints.conditions["\(m.template): \(p)"] {
                            constraints.conditions["\(m.name): \(p)"] = try renamed(all, names)
                        }
                    }
                }
                facts.copied[m.name] = true
                facts.copies.append(ClassCopy(needed: n, template: m.template, name: m.name, names: names))
            }
        }
        return out
    }

    // Says what the parameters of the copy `c` are, once their types are
    // known.
    mutating func bindCopy(_ c: ClassCopy) throws {
        var types: [Ty] = []
        for a in c.needed.args {
            types.append(try resolve(a))
        }
        var params: [String: Ty] = [:]
        let generics = genericStructs[c.needed.template]!.generics
        for k in 0..<generics.count {
            params[generics[k].name] = types[k]
            facts.params[c.names[generics[k].name]!] = types[k]
        }
        facts.params[c.names[lastPart(c.needed.template)]!] = .named(c.needed.name)
        var left = c.name == c.needed.name ? genericAliases[c.template] ?? [] : []
        while !left.isEmpty {
            // One can mention a later one.
            var waiting: [(String, TypeRef)] = []
            var first: Error? = nil
            for (member, type) in left {
                do {
                    let t = try resolve(try renamed(type, c.names))
                    params[member] = t
                    facts.params[c.names[member]!] = t
                    aliases["\(c.name).\(member)"] = t
                } catch {
                    first = first ?? error
                    waiting.append((member, type))
                }
            }
            if waiting.count == left.count, let e = first {
                throw e
            }
            left = waiting
        }
        typeMembers[c.name]!.params = params
        conformances[c.name] = try metConformances(c.name, c.name)
    }

    // The superclass of `d` if it is an instance of a generic class. A copy
    // that is not there is asked for.
    mutating func superclassNamed(_ d: TypeDecl) throws -> String? {
        guard let s = d.superclass else {
            return nil
        }
        var kind = TypeRefKind.name(s)
        if !d.superclassArgs.isEmpty {
            kind = .generic(s, d.superclassArgs)
        } else if aliases[s] == nil && !isGeneric(s) && facts.params[s] == nil {
            return nil
        }
        do {
            let t = try resolve(TypeRef(kind: kind, at: d.superclassAt, end: d.superclassEnd))
            guard case .named(let n) = t, structs[n]!.isClass, !structs[n]!.noncopyable else {
                throw CheckError(message: "inheritance from non-class type '\(display(t))'", at: d.superclassAt, end: d.superclassEnd)
            }
            if !structOrder.contains(n) {
                needCopy(n)
            }
            return n
        } catch let e as CheckError {
            // (The others may be missing too.)
            if e.message == missingCopy {
                return ""
            }
            throw e
        }
    }

    // Asks for the instance `name` as a class of its own.
    func needCopy(_ name: String) {
        guard let members = typeMembers[name] else {
            return
        }
        let template = genericBase(name)
        askForCopy(template, genericStructs[template]!.generics.map { members.params[$0.name]! }, name)
    }

    func askForCopy(_ template: String, _ types: [Ty], _ name: String) {
        facts.missing.append(NeededCopy(template: template, args: types.map { written($0) }, name: name))
    }

    // `super.x = value` or `super.x += value` as a call of the setter, if `x`
    // has one.
    func setSuper(_ target: Expr, _ op: String, _ value: Expr) throws -> Expr? {
        var new = value
        if op != "=" {
            new = Expr.binary(String(op.dropLast()), target, value).placed(target.at, target.at, end: value.end)
        }
        if let (callee, args) = try superSubscript(target, superSetter) {
            let name = try superSubscriptName(target)
            let p = try superclassOfSelf()
            if !structs[p]!.setters.contains(where: { $0.name == name }) {
                throw CheckError(message: "cannot assign through subscript: subscript is get-only")
            }
            return Expr.call(callee, args + [unlabeled(new)]).placed(target.at, target.at, end: value.end)
        }
        guard case .member(let base, let field) = target.kind, case .name("super") = base.kind, !isVariable("super"),
            selfType != nil
        else {
            return nil
        }
        let p = try superclassOfSelf()
        if getterNamed(p, field) == nil {
            return nil
        }
        if !structs[p]!.setters.contains(where: { $0.name == field }) {
            throw CheckError(message: "cannot assign to property: '\(field)' is a get-only property", at: target.nameAt)
        }
        return Expr.call(.method(base, superSetter + field), [unlabeled(new)]).placed(target.at, target.nameAt, end: value.end)
    }

    // What the superclass calls the subscript that `e`, `super[k]`, is.
    func superSubscriptName(_ e: Expr) throws -> String {
        guard case .subscriptExpr(let base, let index) = e.kind else {
            return "subscript"
        }
        return memberName(try superclassOfSelf(), false, "subscript", subscriptArgs(index).map { $0.label }, base.at)
    }

    // `super[k]` as a call of the superclass's getter or, with `word`
    // `superSetter`, the start of one of its setter.
    func superSubscript(_ e: Expr, _ word: String) throws -> (Callee, [Arg])? {
        guard case .subscriptExpr(let base, let index) = e.kind, case .name("super") = base.kind, !isVariable("super"),
            selfType != nil
        else {
            return nil
        }
        return (.method(base, word + (try superSubscriptName(e))), subscriptArgs(index))
    }

    // How `t` is written, with full names.
    func written(_ t: Ty) -> TypeRef {
        switch t {
        case .optional(let x):
            return TypeRef(kind: .optional(written(x)))
        case .array(let x):
            return TypeRef(kind: .array(written(x)))
        case .dict(let k, let v):
            return TypeRef(kind: .dict(written(k), written(v)))
        case .tuple(let labels, let ts):
            return TypeRef(kind: .tuple(labels, ts.map { written($0) }))
        case .function(let ps, let r, let effects):
            var result = written(r)
            if let e = errorIn(effects) {
                result = TypeRef(kind: .generic(throwsName, [written(e), result]))
            }
            let words = effects.hasPrefix("async") ? "async " : ""
            return TypeRef(kind: .function(ps.map { written($0) }, result, effects.contains("throws") ? words + "throws" : effects))
        case .existential(let ps):
            return ps.isEmpty ? .name("Any") : TypeRef(kind: .existential(ps))
        case .inoutOf(let x):
            return TypeRef(kind: .generic(inoutName, [written(x)]))
        case .pointer(.void, _):
            return .name(display(t))
        case .pointer(let x, let mutable):
            return TypeRef(kind: .generic(mutable ? "UnsafeMutablePointer" : "UnsafePointer", [written(x)]))
        case .named(let n):
            let template = genericBase(n)
            let generics = genericStructs[template]?.generics ?? genericEnums[template]?.generics ?? []
            guard !generics.isEmpty, let members = typeMembers[n] else {
                return .name(n)
            }
            return TypeRef(kind: .generic(template, generics.map { written(members.params[$0.name]!) }))
        default:
            return .name(display(t))
        }
    }

    // The initializers that the generic class `d` inherits, in terms of its
    // own parameters.
    func genericInits(_ d: TypeDecl) -> [FuncDecl] {
        let own = d.body.methods.filter { $0.kind == "init" }
        guard let s = d.superclass, let p = genericStructs[s], p.generics.count == d.superclassArgs.count,
            own.allSatisfy({ isConvenience($0.nameAt) })
        else {
            return own
        }
        var map: Chosen = []
        for k in 0..<p.generics.count {
            map.append((p.generics[k].name, d.superclassArgs[k]))
        }
        var all = genericInits(p)
        for k in 0..<all.count {
            for i in 0..<all[k].params.count {
                all[k].params[i].type = replacedNames(all[k].params[i].type, map)
            }
        }
        return own + all
    }
}

// `item`, with new names for what `names` names, but where something else
// hides it. (Not in `Base<T>`, for the generic type `Base`.)
func renamed(_ item: Item, _ names: [String: String]) throws -> Item {
    return try Resolver(names).item(item)
}

func renamed(_ t: TypeRef, _ names: [String: String]) throws -> TypeRef {
    return try Resolver(names).typeRef(t)
}

func renamed(_ all: [TypeRequirement], _ names: [String: String]) throws -> [TypeRequirement] {
    return try Resolver(names).requirements(all)
}
