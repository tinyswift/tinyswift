// `func == (a: S, b: S) -> Bool` outside of the type `S` meets what
// `Equatable` asks of it, as an operator declared in `S` does. So global
// comparisons of one type become static functions of that type, before
// anything else is checked. As src/sema/witnesses.rs.

// The type `f` compares, if it is a comparison that a protocol of the
// library asks for.
func comparedType(_ f: FuncDecl) -> String? {
    guard ["==", "<", ">", "<=", ">="].contains(f.name), f.generics.isEmpty && !f.isAsync && !f.throwing,
        f.params.count == 2 && !f.params[0].isInout && !f.params[1].isInout, case .name(let x) = f.params[0].type.kind,
        case .name(let y) = f.params[1].type.kind, x == y
    else {
        return nil
    }
    return x
}

func adoptComparisons(_ items: [Item]) -> [Item] {
    var out: [Item] = []
    var adopted: [String: [FuncDecl]] = [:]
    for item in items {
        if case .function(let f) = item, let t = comparedType(f), adopts(items, t, f.name),
            !adopted[t, default: []].contains(where: { $0.name == f.name })
        {
            var f = f
            f.kind = "static"
            adopted[t, default: []].append(f)
        } else {
            out.append(item)
        }
    }
    if adopted.isEmpty {
        return items
    }
    for k in 0..<out.count {
        switch out[k] {
        case .typeDecl(let d):
            if let more = adopted[d.name] {
                var d = d
                d.body.methods += more
                out[k] = .typeDecl(d)
            }
        case .enumDecl(let d):
            if let more = adopted[d.name] {
                var d = d
                d.body.methods += more
                out[k] = .enumDecl(d)
            }
        default:
            break
        }
    }
    return out
}

// Whether the program declares the type `t`, which has no such operator.
func adopts(_ items: [Item], _ t: String, _ name: String) -> Bool {
    var found = false
    for item in items {
        var methods: [FuncDecl] = []
        switch item {
        case .typeDecl(let d) where d.name == t && d.generics.isEmpty:
            found = true
            methods = d.body.methods
        case .enumDecl(let d) where d.name == t && d.generics.isEmpty:
            found = true
            methods = d.body.methods
        case .extensionDecl(let d) where d.name == t:
            methods = d.body.methods
        default:
            break
        }
        if methods.contains(where: { $0.name == name }) {
            return false
        }
    }
    return found
}
