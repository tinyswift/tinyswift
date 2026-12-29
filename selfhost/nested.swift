// Types nested in generic types. `struct List<T> { struct Node { ... } }`
// has a `Node` for each `T`, so an instance of `List` comes with instances
// of the types nested in it, named `List<Int>.Node`. The declarations of
// those are templates with the parameters of the type around them.

// An instance of a generic type, or of a type nested in it.
struct Instance {
    // The name of the declaration, and that of the instance.
    let template: String
    let name: String
    let decl: TypeDecl?
    let enumDecl: EnumDecl?
}

struct GenericName {
    let name: String
    let args: [TypeRef]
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

// Gives the types nested in generic types the parameters of those.
func inheritGenerics(_ items: [Item]) throws -> [Item] {
    var items = items
    var generics: [String: [GenericParam]] = [:]
    for item in items {
        let (name, own, _) = genericsOf(item)
        if !own.isEmpty {
            generics[name] = own
        }
    }
    var changed = true
    while changed {
        changed = false
        for k in 0..<items.count {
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
            if own.isEmpty {
                switch items[k] {
                case .typeDecl(var d):
                    d.generics = outer
                    items[k] = .typeDecl(d)
                case .enumDecl(var d):
                    d.generics = outer
                    items[k] = .enumDecl(d)
                default:
                    break
                }
                generics[name] = outer
                changed = true
            } else if own.map({ $0.at }) != outer.map({ $0.at }) {
                throw CheckError(message: "generic types nested in generic types are not supported yet", at: place)
            }
        }
    }
    return items
}

// The name and the arguments of the generic type that `t` names, which may
// be one nested in another: `List.Node` and `T` for `List<T>.Node`.
func genericName(_ t: TypeRef) -> GenericName? {
    switch t.kind {
    case .generic(let n, let args):
        return GenericName(name: n, args: args)
    case .member(let outer, let m):
        if let found = genericName(outer) {
            return GenericName(name: found.name + "." + m, args: found.args)
        }
        return nil
    default:
        return nil
    }
}

extension Checker {
    func isGeneric(_ name: String) -> Bool {
        return genericStructs[name] != nil || genericEnums[name] != nil
    }

    // The instance `first` and those of the types nested in it.
    func withNested(_ first: Instance) -> [Instance] {
        var made = [first]
        var next = 0
        while next < made.count {
            let outer = made[next]
            let names = Array(genericStructs.keys) + Array(genericEnums.keys)
            for n in names.sorted() {
                if let parts = splitLastDot(n), parts[0] == outer.template {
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
