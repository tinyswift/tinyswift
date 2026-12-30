// Types nested in generic types. `struct List<T> { struct Node { ... } }`
// has a `Node` for each `T`, so an instance of `List` comes with instances
// of the types nested in it, named `List<Int>.Node`. The declarations of
// those are templates with the parameters of the type around them.
//
// A generic one has those before its own: `List<Int>.Pair<Bool>` is the
// instance of `List.Pair` for `Int` and `Bool`, made when it is used. The
// parser writes it so (`TypeMacro.nested`).

// An instance of a generic type, or of a type nested in it.
struct Instance {
    // The name of the declaration, and that of the instance.
    let template: String
    let name: String
    let decl: TypeDecl?
    let enumDecl: EnumDecl?
}

// The name, place and generic parameters of `item`, or an empty name if it
// is no type.
func genericsOf(_ item: Item) -> (String, [GenericParam], Int) {
    switch item {
    case .typeDecl(let d):
        return (d.name, d.generics, d.nameAt)
    case .enumDecl(let d):
        return (d.name, d.generics, d.nameAt)
    default:
        return ("", [], noPlace)
    }
}

// Gives the types nested in generic types the parameters of those: `all` of
// them, or those with parameters of their own.
func inheritGenerics(_ items: [Item], all: Bool) throws -> [Item] {
    var items = items
    var generics: [String: [GenericParam]] = [:]
    // Those around others first.
    var order: [(Int, Int)] = []
    for k in 0..<items.count {
        let (name, own, _) = genericsOf(items[k])
        if !own.isEmpty {
            generics[name] = own
        }
        if name.contains(".") {
            order.append((name.filter { $0 == "." }.count, k))
        }
    }
    if order.isEmpty {
        return items
    }
    order.sort { $0.0 != $1.0 ? $0.0 < $1.0 : $0.1 < $1.1 }
    for (_, k) in order {
        // (Not a stand-in for an associated type, which has a mark.)
        let (name, own, place) = genericsOf(items[k])
        guard let parts = splitLastDot(name), !isMarked(parts[1]) else {
            continue
        }
        guard let outer = generics[parts[0]] else {
            if ["Array", "Dictionary", "Optional", "Set"].contains(parts[0]) {
                throw CheckError(message: "types nested in '\(parts[0])' are not supported yet", at: place)
            }
            continue
        }
        if own.isEmpty && !all {
            // (Those in it need them.)
            generics[name] = outer
            continue
        }
        let given = own.count >= outer.count && Array(own[..<outer.count]).map { $0.at } == outer.map { $0.at }
        let whole = given ? own : outer + own
        switch items[k] {
        case .typeDecl(var d):
            d.generics = whole
            items[k] = .typeDecl(d)
        case .enumDecl(var d):
            d.generics = whole
            items[k] = .enumDecl(d)
        default:
            break
        }
        generics[name] = whole
    }
    return items
}

extension Checker {
    func isGeneric(_ name: String) -> Bool {
        return genericStructs[name] != nil || genericEnums[name] != nil
    }

    // How many type parameters `name` has, with those of the types around it.
    func parameterCount(_ name: String) -> Int {
        return genericStructs[name]?.generics.count ?? genericEnums[name]?.generics.count ?? 0
    }

    // Whether the generic type `name` has parameters of its own.
    func isRoot(_ name: String) -> Bool {
        guard let parts = splitLastDot(name) else {
            return true
        }
        return parameterCount(name) > parameterCount(parts[0])
    }

    // The generic type around the generic type `name`, which has parameters
    // of its own, and the number of its parameters.
    func genericAround(_ name: String) -> (String, Int)? {
        guard let parts = splitLastDot(name), isGeneric(parts[0]), isRoot(name) else {
            return nil
        }
        return (parts[0], parameterCount(parts[0]))
    }

    // The generic type `name` with parameters of its own in that of which
    // `inst` is an instance.
    func genericInside(_ inst: String, _ name: String) -> String? {
        if !inst.contains("<") {
            return nil
        }
        let full = genericBase(inst) + "." + name
        return isGeneric(full) && genericAround(full) != nil ? full : nil
    }

    // The instance `first` and those of the types nested in it.
    func withNested(_ first: Instance) -> [Instance] {
        var made = [first]
        var next = 0
        while next < made.count {
            let outer = made[next]
            let names = Array(genericStructs.keys) + Array(genericEnums.keys)
            for n in names.sorted() {
                if let parts = splitLastDot(n), parts[0] == outer.template, !isRoot(n) {
                    made.append(Instance(
                        template: n, name: outer.name + "." + parts[1], decl: genericStructs[n],
                        enumDecl: genericEnums[n]))
                }
            }
            next += 1
        }
        return made
    }

    // Adds what the names of the types in `made`, an instance and those
    // nested in it, mean inside `inside` to `params`.
    func nestedNames(_ made: [Instance], _ inside: Instance, _ builtin: Ty?, _ params: inout [String: Ty]) {
        for k in 0..<made.count {
            let template = made[k].template
            let t = k == 0 ? builtin ?? .named(made[k].name) : .named(made[k].name)
            params[template] = t
            // (Those further in come later.)
            let parts = splitLastDot(template) ?? ["", template]
            if k == 0 || inside.template == parts[0] || inside.template.hasPrefix(parts[0] + ".") {
                params[parts[1]] = t
            }
        }
    }
}
