// Declarations that may not share a name: `struct B` and `protocol B`,
// `var n: Int` and `func n()`. Runs before type checking, on the program's
// own declarations. Functions that differ in their parameter types are told
// apart later, once those are known.

struct Declared {
    // "type" (also a protocol, an alias or an associated type), "variable",
    // "function" or "case".
    let kind: String
    // Of a function's parameters or an enum case's values.
    var labels: [String] = []
    // The types of a function, or of the one that makes an enum case, as
    // written: of its parameters, and its result.
    var types = ""
    var generic = false
    let at: Int
    // Where its access level is noted, if not at `at`.
    var mark = noPlace
    // Members of the type itself; types and enum cases are such members.
    let isStatic: Bool
    // Only some instances of the generic type have it.
    var conditional = false
}

// `f(to:)`. A function without any labels is shown as `f`, as Swift does, or
// `f()` without parameters.
func redeclaredName(_ name: String, _ labels: [String]) -> String {
    if let c = name.first, !c.isLetter && c != "_" {
        // An operator.
        return name
    }
    let labeled = labels.isEmpty || labels.contains { !$0.isEmpty }
    if labeled || isNamed(name, "init") || isNamed(name, "subscript") {
        return "\(name)(\(labelsText(labels)))"
    }
    return name
}

// Whether two declarations of one name in one scope exclude each other.
func conflicts(_ a: Declared, _ b: Declared) -> Bool {
    if a.isStatic != b.isStatic {
        return false
    }
    if a.kind == "type" || b.kind == "type" {
        return true
    }
    // Constraints tell functions apart, and variables, but not one from the
    // other.
    let apart = a.conditional || b.conditional
    if a.kind == "variable" || b.kind == "variable" {
        return a.labels.isEmpty && b.labels.isEmpty && (a.kind != b.kind || !apart)
    }
    if a.kind == "case" && b.kind == "case" {
        return a.labels.isEmpty || b.labels.isEmpty || a.labels == b.labels
    }
    return !apart && !a.generic && !b.generic && a.labels == b.labels && a.types == b.types
}

func signatureText(_ params: [String], _ result: String, _ isAsync: Bool) -> String {
    return "(\(params.joined(separator: ", "))) \(isAsync) -> \(result)"
}

struct RedeclarationFinder {
    let access: AccessRules
    // By module, by the type they are in, and by name.
    var scopes: [String: [Declared]] = [:]
    // The first declaration in the source that repeats an earlier one.
    var first: CheckError? = nil

    mutating func report(_ shown: String, _ at: Int) {
        if let f = first, f.at <= at {
            return
        }
        first = CheckError(message: "invalid redeclaration of '\(shown)'", at: at)
    }

    // Whether one of them can see the other. Two that cannot, private to
    // their files, are apart.
    func meet(_ a: Declared, _ b: Declared) -> Bool {
        let x = a.mark == noPlace ? a.at : a.mark
        let y = b.mark == noPlace ? b.at : b.mark
        return access.allows(x, access.level(x), b.at) || access.allows(y, access.level(y), a.at)
    }

    mutating func add(_ scope: String, _ name: String, _ new: Declared) {
        let module = access.sources.hasDependencies ? access.sources.moduleAt(new.at) : ""
        let key = "\(module) \(scope) \(name)"
        guard let all = scopes[key] else {
            scopes[key] = [new]
            return
        }
        for old in all where conflicts(old, new) && meet(old, new) {
            let later = old.at > new.at ? old : new
            let labeled = later.kind == "function" || (later.kind == "case" && !later.labels.isEmpty)
            report(labeled ? redeclaredName(name, later.labels) : name, later.at)
        }
        scopes[key] = all + [new]
    }

    // A type's name, which has the types around it in front.
    mutating func typeName(_ name: String, _ at: Int) {
        let new = Declared(kind: "type", at: at, isStatic: true)
        if let parts = splitLastDot(name) {
            add(parts[0], parts[1], new)
        } else {
            add("", name, new)
        }
    }

    // `struct S<T, T>`
    mutating func generics(_ all: [GenericParam]) {
        for k in 0..<all.count {
            for j in 0..<k where all[j].name == all[k].name {
                report(all[k].name, all[k].at)
            }
        }
    }

    mutating func variable(_ scope: String, _ name: String, _ at: Int, _ isStatic: Bool, _ conditional: Bool) {
        add(scope, name, Declared(kind: "variable", at: at, isStatic: isStatic, conditional: conditional))
    }

    mutating func function(_ scope: String, _ f: FuncDecl, _ outer: Bool) {
        if f.kind == "setter" || f.kind == "deinit" {
            return
        }
        let conditional = outer || !f.requires.isEmpty
        let isStatic = scope.isEmpty || f.kind == "static" || f.kind == "staticGetter" || f.kind == "init"
        if (f.kind == "getter" || f.kind == "staticGetter") && !isNamed(f.name, "subscript") {
            variable(scope, f.name, f.nameAt, isStatic, conditional)
            return
        }
        var result = "Void"
        if let r = f.ret {
            result = writtenText(r)
        }
        if result == "Self" || result == scope || result == splitLastDot(scope)?.last {
            result = scope
        }
        let types = signatureText(f.params.map { ($0.isInout ? "&" : "") + writtenText($0.type) }, result, f.isAsync)
        add(
            scope, f.name,
            Declared(
                kind: "function", labels: paramLabels(f), types: types, generic: !f.generics.isEmpty, at: f.nameAt,
                isStatic: isStatic, conditional: conditional))
    }

    mutating func members(_ scope: String, _ body: TypeBody, _ conditional: Bool) {
        for c in body.cases {
            let types = signatureText(c.payload.map { writtenText($0) }, scope, false)
            add(scope, c.name, Declared(kind: "case", labels: c.labels, types: types, at: c.at, isStatic: true))
        }
        for f in body.fields {
            add(
                scope, f.name,
                Declared(kind: "variable", at: f.nameAt, mark: f.at, isStatic: false, conditional: conditional))
        }
        // (The getter of a property with observers is where that is.)
        for f in body.methods where f.kind != "getter" || !body.fields.contains(where: { $0.nameAt == f.nameAt }) {
            function(scope, f, conditional)
        }
        for s in body.statics {
            variable(scope, s.name, s.nameAt, true, conditional)
        }
    }

    mutating func item(_ item: Item, _ protocols: [String: Bool]) {
        switch item {
        case .protocolDecl(let p):
            typeName(p.name, p.nameAt)
            for a in p.assoc {
                typeName("\(p.name).\(a.name)", a.at)
            }
            for v in p.props {
                variable(p.name, v.name, v.at, v.isStatic, false)
            }
            for f in p.funcs {
                function(p.name, f, false)
            }
        case .extensionDecl(let d):
            // A protocol's requirements are apart from what extensions of it
            // have.
            let scope = protocols[d.name] != nil ? "extension \(d.name)" : d.name
            members(scope, d.body, !d.requires.isEmpty || d.arguments != nil)
        case .enumDecl(let d):
            if d.name == globalsEnum {
                // Global variables outside `main.swift`.
                members("", d.body, false)
                return
            }
            typeName(d.name, d.nameAt)
            generics(d.generics)
            members(d.name, d.body, false)
        case .typeDecl(let d):
            typeName(d.name, d.nameAt)
            generics(d.generics)
            members(d.name, d.body, false)
        case .typeAlias(let name, _, let place):
            typeName(name, place)
        case .function(let f):
            function("", f, false)
        case .statement(let s):
            switch s.kind {
            case .varDecl(_, let name, _, _):
                variable("", name, s.namesAt[0], true, false)
            case .tupleDecl(_, let names, _):
                for k in 0..<names.count where names[k] != "_" {
                    variable("", names[k], s.namesAt[k], true, false)
                }
            default:
                break
            }
        }
    }
}

func checkRedeclared(_ items: [Item], _ access: AccessRules) throws {
    var protocols: [String: Bool] = [:]
    for item in items {
        if case .protocolDecl(let p) = item {
            protocols[p.name] = true
        }
    }
    var finder = RedeclarationFinder(access: access)
    for item in items {
        finder.item(item, protocols)
    }
    if let error = finder.first {
        throw error
    }
}
