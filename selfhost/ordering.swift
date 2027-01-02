// `enum Level: Comparable` without a `<` of its own, as in
// src/sema/ordering.rs: the cases are in the order in which they are
// declared, and values of the same case in that of what they hold.

// The `<` of an enum with these cases.
func lessMember(_ cases: [EnumCase]) -> String {
    if cases.isEmpty {
        return "static func < (a: Self, b: Self) -> Bool { return false }\n"
    }
    var same = ""
    for c in cases where !c.payload.isEmpty {
        var bound: [String] = []
        for v in ["a", "b"] {
            bound.append((0..<c.payload.count).map { "let \(v)\($0)" }.joined(separator: ", "))
        }
        same += "case (.`\(c.name)`(\(bound[0])), .`\(c.name)`(\(bound[1]))):\n"
        for k in 0..<c.payload.count {
            same += "if a\(k) < b\(k) { return true }\nif b\(k) < a\(k) { return false }\n"
        }
        same += "return false\n"
    }
    if !same.isEmpty {
        same = "switch (a, b) {\n\(same)default: break\n}\n"
    }
    func rank(_ value: String, _ number: String) -> String {
        var text = "var \(number) = 0\nswitch \(value) {\n"
        for k in 0..<cases.count {
            text += "case .`\(cases[k].name)`: \(number) = \(k)\n"
        }
        return text + "}\n"
    }
    return "static func < (a: Self, b: Self) -> Bool {\n\(same)\(rank("a", "i"))\(rank("b", "j"))return i < j\n}\n"
}

// `items`, those of the program first (`count` of them), with the `<` of each
// enum that conforms to `Comparable` and has none, and the names of those.
func withOrdering(_ items: [Item], _ count: Int, _ unavailable: UnavailableNames) throws -> ([Item], [String]) {
    // (What follows the colon first may be a type or a protocol.)
    func first(_ d: EnumDecl) -> String {
        if let r = d.rawType, case .name(let n) = r.kind {
            return n
        }
        return ""
    }
    // The type that `item` is about, if it says that it is `Comparable`.
    func wanting(_ item: Item) -> String? {
        switch item {
        case .enumDecl(let d) where d.conforms.contains("Comparable") || first(d) == "Comparable":
            return d.name
        case .extensionDecl(let d) where d.conforms.contains("Comparable"):
            return d.name
        default:
            return nil
        }
    }
    if !items[..<count].contains(where: { wanting($0) != nil }) {
        return (items, [])
    }
    var made: [String] = []
    var enums: [String: EnumDecl] = [:]
    var has: [String: Bool] = [:]
    var protocols: [String: Bool] = [:]
    for name in builtinProtocols {
        protocols[name] = true
    }
    for item in items {
        switch item {
        case .protocolDecl(let d):
            protocols[d.name] = true
        case .enumDecl(let d):
            enums[d.name] = d
            if d.body.methods.contains(where: { $0.name == "<" }) {
                has[d.name] = true
            }
        case .extensionDecl(let d):
            if d.body.methods.contains(where: { $0.name == "<" }) {
                has[d.name] = true
            }
        case .function(let f) where f.name == "<":
            if let p = f.params.first, case .name(let n) = p.type.kind {
                has[n] = true
            }
        default:
            break
        }
    }
    var out = items
    for k in 0..<count {
        guard let name = wanting(items[k]), let d = enums[name], has[name] == nil,
            unavailable.messages["case " + String(name.split(separator: ".").last ?? "")] == nil
        else {
            continue
        }
        if d.rawType != nil && protocols[first(d)] == nil {
            continue
        }
        let members = try generatedCoding(false, lessMember(d.body.cases), [], name).methods
        made.append(name)
        switch items[k] {
        case .enumDecl(var d):
            d.body.methods += members
            out[k] = .enumDecl(d)
        case .extensionDecl(var d):
            d.body.methods += members
            out[k] = .extensionDecl(d)
        default:
            break
        }
    }
    return (out, made)
}
