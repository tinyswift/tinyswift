// `Self` in the members of a class is the class of the object, which may be
// a subclass. Members are compiled for one class, so a subclass gets copies
// of the inherited members that mention `Self`, in which it is the
// subclass. The same goes for static members when some class overrides a
// `class` member, since those call each other through the class at hand.
// What `super.m` calls is copied under a hidden name if it mentions `Self`.

// What a member says of its type.
struct Mentions {
    // `Self`
    var names = false
    // `Self(...)`, or a result `Self`
    var makes = false
    // `self` where that is the type, or `super`.
    var plain = false
    // The members of `super`.
    var ofSuper: [String] = []
}

func mentions(_ f: FuncDecl) throws -> Mentions {
    let r = Resolver([:])
    r.inStatic = isStaticKind(f.kind)
    if let t = f.ret {
        _ = try r.typeRef(t)
        r.seen.makes = r.seen.names
    }
    _ = try r.function(f)
    return r.seen
}

// `methods` of a type, with `self` in the static ones written `Self`, and
// `super` as the name of the superclass (if there is one).
func plainStatics(_ methods: [FuncDecl], _ superclass: String?) throws -> [FuncDecl] {
    var out: [FuncDecl] = []
    for f in methods {
        if isStaticKind(f.kind), try mentions(f).plain {
            let r = Resolver(superclass == nil ? [:] : ["super": superclass!])
            r.inStatic = true
            out.append(try r.function(f))
        } else {
            out.append(f)
        }
    }
    return out
}

// Whether `a` in a subclass takes the place of `b`.
func takesPlace(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    return a.kind == b.kind && a.name == b.name && paramLabels(a) == paramLabels(b)
}

// Whether the generic methods ask the same of their type arguments.
func sameConstraints(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    if a.generics.count != b.generics.count {
        return false
    }
    for k in 0..<a.generics.count where a.generics[k].constraints.sorted() != b.generics[k].constraints.sorted() {
        return false
    }
    return true
}

extension Checker {
    // Where members of the class `d` call one of the superclass which depends
    // on `Self`, lets them call a hidden copy in `d`. (`at`: where the
    // classes are in `items`.)
    mutating func hideSupers(_ d: inout TypeDecl, _ items: [Item], _ at: [String: Int]) throws {
        var chain: [String] = []
        var next = structs[d.name]!.superclass
        while let p = next {
            chain.append(p)
            next = structs[p]!.superclass
        }
        var hidden: [FuncDecl] = []
        var names: [String: String] = [:]
        for k in 0..<d.body.methods.count {
            var again = false
            for name in try mentions(d.body.methods[k]).ofSuper {
                if names["super.\(name)"] != nil {
                    again = true
                    continue
                }
                var found: [(String, FuncDecl)] = []
                for p in chain {
                    guard let i = at[p], case .typeDecl(let parent) = items[i] else {
                        continue
                    }
                    for g in parent.body.methods where g.name == name && name != "subscript" {
                        if g.kind != "init" && g.kind != "deinit" && !found.contains(where: { takesPlace(g, $0.1) }) {
                            found.append((facts.origins["\(p) \(g.nameAt)"] ?? p, g))
                        }
                    }
                }
                if !found.contains(where: { facts.dependent[$0.1.nameAt] != nil }) {
                    continue
                }
                let new = "\(name)\(renameMark)s\(chain.count)"
                for (from, g) in found {
                    var copy = g
                    copy.name = new
                    copy.isOverride = false
                    facts.origins["\(d.name) \(g.nameAt)"] = from
                    hidden.append(copy)
                }
                names["super.\(name)"] = new
                again = true
            }
            if again {
                d.body.methods[k] = try Resolver(names).function(d.body.methods[k])
            }
        }
        d.body.methods += hidden
    }

    // Gives the classes in `items`, superclasses first, copies of what they
    // inherit.
    mutating func copyDynamic(_ items: inout [Item]) throws {
        var at: [String: Int] = [:]
        for k in 0..<items.count {
            guard case .typeDecl(let d) = items[k] else {
                continue
            }
            at[d.name] = k
            for m in d.body.methods where m.isOverride && isStaticKind(m.kind) {
                facts.overridesStatic = true
            }
        }
        for name in classOrder where !isLibraryType(name) && !structs[name]!.isActor {
            guard case .typeDecl(var d) = items[at[name]!] else {
                continue
            }
            if let p = structs[name]!.superclass {
                try hideSupers(&d, items, at)
                d.body.methods = try plainStatics(d.body.methods, p)
                typeMembers[name]!.methods = d.body.methods
                items[at[name]!] = .typeDecl(d)
            }
            for f in d.body.methods where !isNamed(f.name, failableName) {
                let m = try mentions(f)
                if m.makes || facts.overridesStatic && (m.names || isStaticKind(f.kind)) {
                    facts.dependent[f.nameAt] = true
                }
                if let t = f.ret, case .name("Self") = t.kind {
                    facts.returnsSelf[f.nameAt] = true
                }
            }
            guard let p = structs[name]!.superclass, case .typeDecl(let parent) = items[at[p]!] else {
                continue
            }
            let own = d.body.methods
            for f in parent.body.methods where f.kind != "init" && f.kind != "deinit" && !isNamed(f.name, failableName) {
                let m = try mentions(f)
                let wanted = m.names || m.makes || facts.overridesStatic && isStaticKind(f.kind)
                if !wanted
                    || own.contains(where: { takesPlace($0, f) })
                {
                    continue
                }
                facts.origins["\(name) \(f.nameAt)"] = facts.origins["\(p) \(f.nameAt)"] ?? p
                d.body.methods.append(f)
            }
            if d.body.methods.count > own.count {
                typeMembers[name]!.methods = d.body.methods
                items[at[name]!] = .typeDecl(d)
            }
        }
    }

    // `items`, with the static members of types as `plainStatics` gives
    // them. Notes what the members of classes are marked with.
    func simplified(_ items: [Item]) throws -> [Item] {
        var out: [Item] = []
        for item in items {
            switch item {
            case .typeDecl(var d):
                for m in d.body.methods {
                    if m.isFinal {
                        facts.finals[m.nameAt] = true
                    }
                    if m.ofClass {
                        facts.ofClass[m.nameAt] = true
                    }
                }
                if !isLibraryType(d.name) {
                    d.body.methods = try plainStatics(d.body.methods, nil)
                }
                out.append(.typeDecl(d))
            case .enumDecl(var d) where !isLibraryType(d.name):
                d.body.methods = try plainStatics(d.body.methods, nil)
                out.append(.enumDecl(d))
            default:
                out.append(item)
            }
        }
        return out
    }

    // Whether the member named at `at` of the class `name` is a copy.
    func isCopied(_ name: String, _ at: Int) -> Bool {
        return facts.origins["\(name) \(at)"] != nil
    }

    // Whether `Self` in the class `name` may be a subclass.
    func isOpenClass(_ name: String) -> Bool {
        let info = structs[name]!
        return info.isClass && !info.isActor && !finalClasses.contains(genericBase(name)) && !isLibraryType(name)
    }

    // Checks that all subclasses have the initializer `sig` of a class,
    // which `Self(...)` calls.
    func checkDynamicInit(_ sig: Sig) throws {
        if requiredInits[requiredKey(sig.decl, sig.labels)] == nil {
            throw CheckError(
                message:
                "constructing an object of class type 'Self' with a metatype value must use a 'required' initializer", at: access.nameAt,
                end: access.nameAt + 4)
        }
    }

    // Refuses to call the superclass's member declared at `decl`, which
    // would work with the wrong class.
    func checkSuperMember(_ name: String, _ decl: Int, _ place: Int? = nil) throws {
        if facts.dependent[decl] != nil {
            throw CheckError(
                message: "calling '\(name)' of the superclass, which depends on 'Self', is not supported yet", at: place ?? namePlace)
        }
    }
}
