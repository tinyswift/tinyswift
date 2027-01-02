// `Codable`: the members that Swift gives the types that conform to
// `Encodable`, `Decodable` and `CodingKey` without writing them, as source
// text (see src/sema/codable.rs, which says what they are).

// The protocols of the library's types whose values it gives as an `any P`.
let codingProtocols = [
    "Encoder", "SingleValueEncodingContainer", "UnkeyedEncodingContainer", "Decoder", "SingleValueDecodingContainer",
    "UnkeyedDecodingContainer", "CodingKey",
]

// What the declarations of a type and its extensions say, that matters here.
struct KnownCoding {
    // The protocols it conforms to, and those that they refine.
    var all: [String: Bool] = [:]
    var encodes = false
    var decodes = false
    // The members of `CodingKey` that are there.
    var members: [String: Bool] = [:]

    func has(_ p: String) -> Bool {
        return all[p] != nil
    }
}

func quotedName(_ name: String) -> String {
    return "`\(name)`"
}

// `text` as a string literal.
func literalText(_ text: String) -> String {
    var out = "\""
    for c in text {
        switch c {
        case "\"": out += "\\\""
        case "\\": out += "\\\\"
        case "\n": out += "\\n"
        case "\r": out += "\\r"
        case "\t": out += "\\t"
        default: out.append(c)
        }
    }
    return out + "\""
}

// The initializer `init?(label: type)` of an enum with raw values.
func rawKeyText(_ label: String, _ type: String) -> String {
    let make = "guard let __v = Self(rawValue: \(label)) else {\nreturn nil\n}\nself = __v\n"
    return "init?(\(label): \(type)) {\n\(make)}\n"
}

// The members of `CodingKey` that an enum with these cases lacks.
func keyMembers(_ cases: [String], _ raw: String, _ has: [String: Bool]) -> String {
    var out = ""
    if has["stringValue"] == nil {
        out += "var stringValue: String {\n"
        if raw == "String" {
            out += "return self.rawValue\n"
        } else if cases.isEmpty {
            out += "return \"\"\n"
        } else {
            out += "switch self {\n"
            for c in cases {
                out += "case .\(quotedName(c)): return \(literalText(c))\n"
            }
            out += "}\n"
        }
        out += "}\n"
    }
    if has["intValue"] == nil {
        out += "var intValue: Int? {\nreturn \(raw == "Int" ? "self.rawValue" : "nil")\n}\n"
    }
    if has["init(stringValue:)"] == nil {
        if raw == "String" {
            out += rawKeyText("stringValue", "String")
        } else if cases.isEmpty {
            out += "init?(stringValue: String) {\nreturn nil\n}\n"
        } else {
            out += "init?(stringValue: String) {\nswitch stringValue {\n"
            for c in cases {
                out += "case \(literalText(c)): self = .\(quotedName(c))\n"
            }
            out += "default: return nil\n}\n}\n"
        }
    }
    if has["init(intValue:)"] == nil {
        out += raw == "Int" ? rawKeyText("intValue", "Int") : "init?(intValue: Int) {\nreturn nil\n}\n"
    }
    return out
}

// The enum `name` of coding keys.
func keysEnum(_ name: String, _ cases: [String]) -> String {
    var out = "enum \(name): CodingKey {\n"
    for c in cases {
        out += "case \(quotedName(c))\n"
    }
    return out + keyMembers(cases, "", [:]) + "}\n"
}

// The keys of the case `c` with its associated values.
func payloadKeys(_ c: EnumCase) -> [String] {
    var out: [String] = []
    for k in 0..<c.payload.count {
        out.append(c.labels[k].isEmpty ? "_\(k)" : c.labels[k])
    }
    return out
}

// The name of the keys of the case `name`: `LoadCodingKeys` for `load`.
func caseKeys(_ name: String) -> String {
    let first = name.first!
    return first.uppercased() + String(name.dropFirst()) + "CodingKeys"
}

func encodeMethod(_ body: String) -> String {
    return "func encode(to encoder: any Encoder) throws {\n\(body)}\n"
}

func decodeMethod(_ isClass: Bool, _ body: String) -> String {
    return "\(isClass ? "required " : "")init(from decoder: any Decoder) throws {\n\(body)}\n"
}

// `encode(to:)` and `init(from:)` of a type that is its raw value.
func rawCoding(_ isClass: Bool, _ encodes: Bool, _ decodes: Bool) -> String {
    var out = ""
    if encodes {
        out += encodeMethod("var __container = encoder.singleValueContainer()\ntry __container.encode(self.rawValue)\n")
    }
    if decodes {
        let lines = [
            "let __raw = try decoder.singleValueContainer().decode(RawValue.self)",
            "let __made: Self? = Self(rawValue: __raw)", "guard let __v = __made else {",
            "let __text = \"Cannot initialize \\(Self.self) from invalid \\(RawValue.self) value \\(__raw)\"",
            "throw DecodingError.dataCorrupted(DecodingError.Context(codingPath: decoder.codingPath, debugDescription: __text))",
            "}", "self = __v", "",
        ]
        out += decodeMethod(isClass, lines.joined(separator: "\n"))
    }
    return out
}

func isOptionalType(_ t: TypeRef?) -> Bool {
    guard let t else {
        return false
    }
    switch t.kind {
    case .optional:
        return true
    case .generic(let n, _):
        return n == "Optional"
    default:
        return false
    }
}

func fieldOf(_ fields: [Field], _ name: String) -> Field? {
    return fields.first { keyName($0) == name }
}

// The name of the key for the property `f`: that of `@Clamped var x`, which
// `_x` holds, is `x`.
func keyName(_ f: Field) -> String {
    return f.wrapped && f.name.hasPrefix("_") ? String(f.name.dropFirst()) : f.name
}

// `let x = value` is never decoded.
func isDecoded(_ f: Field) -> Bool {
    return f.mutable || f.defaultValue == nil
}

// `encode(to:)` and `init(from:)` of a type with the stored properties
// `fields`, for the keys `keys`.
func storedCoding(_ isClass: Bool, _ fields: [Field], _ keys: [String], _ encodes: Bool, _ decodes: Bool) -> String {
    var out = ""
    if encodes {
        var body = "var __container = encoder.container(keyedBy: CodingKeys.self)\n"
        for k in keys {
            if let f = fieldOf(fields, k) {
                let how = isOptionalType(f.type) ? "encodeIfPresent" : "encode"
                body += "try __container.\(how)(self.\(quotedName(f.name)), forKey: .\(quotedName(k)))\n"
            }
        }
        out += encodeMethod(body)
    }
    if decodes {
        var body = "let __container = try decoder.container(keyedBy: CodingKeys.self)\n"
        for k in keys {
            if let f = fieldOf(fields, k), isDecoded(f) {
                let name = quotedName(f.name)
                if f.wrapped, let t = f.type {
                    // (The program can have a `decode` of its own for that.)
                    body += "self.\(name) = try __container.decode(\(writtenText(t)).self, forKey: .\(quotedName(k)))\n"
                    continue
                }
                let how = isOptionalType(f.type) ? "__getIfPresent" : "__get"
                body += "self.\(name) = try __container.\(how)(.\(quotedName(k)))\n"
            }
        }
        out += decodeMethod(isClass, body)
    }
    return out
}

// `encode(to:)` and `init(from:)` of an enum without raw values, for the
// cases in `own`.
func caseCoding(_ d: EnumDecl, _ own: [String], _ encodes: Bool, _ decodes: Bool) -> String {
    var out = ""
    if encodes && !d.body.cases.isEmpty {
        var body = "var __container = encoder.container(keyedBy: CodingKeys.self)\nswitch self {\n"
        for c in d.body.cases {
            let keys = payloadKeys(c)
            let name = quotedName(c.name)
            var vars: [String] = []
            for k in 0..<keys.count {
                vars.append("let __v\(k)")
            }
            body += "case .\(name)\(vars.isEmpty ? "" : "(\(vars.joined(separator: ", ")))"):\n"
            if !own.contains(c.name) {
                body += "break\n"
                continue
            }
            let word = keys.isEmpty ? "_" : "var __nested"
            body += "\(word) = __container.nestedContainer(keyedBy: \(caseKeys(c.name)).self, forKey: .\(name))\n"
            for k in 0..<keys.count {
                var how = "encode"
                if case .optional = c.payload[k].kind {
                    how = "encodeIfPresent"
                }
                body += "try __nested.\(how)(__v\(k), forKey: .\(quotedName(keys[k])))\n"
            }
        }
        out += encodeMethod(body + "}\n")
    }
    if decodes {
        let finds = d.body.cases.contains { own.contains($0.name) }
        var body = [
            "let __container = try decoder.container(keyedBy: CodingKeys.self)", "let __keys = __container.allKeys",
            "guard __keys.count == 1 else {",
            "throw DecodingError.typeMismatch(Self.self, DecodingError.Context(codingPath: __container.codingPath, debugDescription: \"Invalid number of keys found, expected one.\"))",
            "}", finds ? "switch __keys[0] {" : "fatalError()", "",
        ].joined(separator: "\n")
        for c in d.body.cases where own.contains(c.name) {
            let keys = payloadKeys(c)
            let name = quotedName(c.name)
            let word = keys.isEmpty ? "_" : "let __nested"
            body += "case .\(name):\n"
            body += "\(word) = try __container.nestedContainer(keyedBy: \(caseKeys(c.name)).self, forKey: .\(name))\n"
            var args: [String] = []
            for k in 0..<keys.count {
                var how = "__get"
                if case .optional = c.payload[k].kind {
                    how = "__getIfPresent"
                }
                let label = c.labels[k].isEmpty ? "" : "\(quotedName(c.labels[k])): "
                args.append("\(label)try __nested.\(how)(.\(quotedName(keys[k])))")
            }
            body += "self = .\(name)\(args.isEmpty ? "" : "(\(args.joined(separator: ", ")))")\n"
        }
        out += decodeMethod(false, finds ? body + "}\n" : body)
    }
    return out
}

// The declarations of a program that say what its types code.
struct CodingWorld {
    // The parents of each protocol.
    var parents: [String: [String]] = [:]
    var types: [String: TypeDecl] = [:]
    var enums: [String: EnumDecl] = [:]
    var aliases: [String: TypeRef] = [:]
    var known: [String: KnownCoding] = [:]

    // `first` and what the protocols of `conforms` refine.
    func closure(_ conforms: [String], _ first: String?) -> [String: Bool] {
        var all: [String: Bool] = [:]
        var stack = conforms
        if let first {
            stack.append(first)
        }
        while let p = stack.popLast() {
            if let more = parents[p], all[p] == nil {
                all[p] = true
                stack += more
            }
        }
        return all
    }

    func ofItem(_ item: Item) -> [String: Bool] {
        switch item {
        case .typeDecl(let d), .extensionDecl(let d):
            return closure(d.conforms, d.superclass)
        case .enumDecl(let d):
            if let r = d.rawType, case .name(let n) = r.kind {
                return closure(d.conforms, n)
            }
            return closure(d.conforms, nil)
        default:
            return [:]
        }
    }

    // Whether the enum `d` has raw values.
    func isRaw(_ d: EnumDecl) -> Bool {
        guard let r = d.rawType else {
            return false
        }
        if case .name(let n) = r.kind {
            return parents[n] == nil
        }
        return true
    }

    // The cases of the enum `name` in the type `owner`: whether there is such
    // a type, and nil if it isn't an enum.
    func keys(_ owner: String, _ name: String) -> (found: Bool, cases: [String]?) {
        let full = "\(owner).\(name)"
        if let first = aliases[full] {
            // An alias can be of another one (but not of itself).
            var alias = first
            for _ in 0...aliases.count {
                guard case .name(let n) = alias.kind else {
                    return (true, nil)
                }
                var next = aliases[n]
                var around: String? = owner
                while let o = around {
                    let inside = "\(o).\(n)"
                    if enums[inside] != nil || types[inside] != nil {
                        return (true, enums[inside]?.body.cases.map { $0.name })
                    }
                    if let t = aliases[inside] {
                        next = t
                        break
                    }
                    around = splitLastDot(o)?[0]
                }
                guard let other = next else {
                    return (true, enums[n]?.body.cases.map { $0.name })
                }
                alias = other
            }
            return (true, nil)
        }
        if types[full] != nil {
            return (true, nil)
        }
        if let d = enums[full] {
            return (true, d.body.cases.map { $0.name })
        }
        return (false, nil)
    }
}

// The declarations in `text`, which the compiler wrote: the members that are
// in a type there, and the enums.
func generatedCoding(_ isClass: Bool, _ members: String, _ types: [String], _ owner: String) throws
    -> (methods: [FuncDecl], enums: [Item])
{
    let text = "\(isClass ? "class" : "struct") __Members {\n\(members)}\n\(types.joined())"
    var methods: [FuncDecl] = []
    var enums: [Item] = []
    for item in try parseItems(text) {
        switch item {
        case .typeDecl(let d):
            methods = d.body.methods
        case .enumDecl(var d):
            d.name = "\(owner).\(d.name)"
            enums.append(.enumDecl(d))
        default:
            break
        }
    }
    return (methods, enums)
}

extension Checker {
    // Whether a program that names something of `Codable` means the library's.
    func usesCodable(_ source: File, _ own: [String: Bool]) -> Bool {
        return source.codable && !codableNames.contains { own[$0] != nil }
    }

    // `items`, those of the program first (`count` of them), with the members
    // that Swift gives `Codable` types and coding keys.
    mutating func synthesizeCoding(_ items: [Item], _ count: Int) throws -> [Item] {
        var items = items
        var world = CodingWorld()
        for k in 0..<items.count {
            switch items[k] {
            case .protocolDecl(let p):
                world.parents[p.name] = p.parents
            case .typeDecl(let d) where k < count:
                world.types[d.name] = d
            case .enumDecl(let d) where k < count:
                world.enums[d.name] = d
            case .typeAlias(let n, let t, _) where k < count:
                world.aliases[n] = t
            case .extensionDecl(var d) where k < count && !d.requires.isEmpty:
                // `Codable` stands for two protocols: a conditional
                // conformance to it is one to each.
                if let at = d.conforms.firstIndex(of: "Codable") {
                    d.conforms += ["Encodable", "Decodable"]
                    d.conformsAt += [d.conformsAt[at], d.conformsAt[at]]
                    items[k] = .extensionDecl(d)
                }
            default:
                break
            }
        }
        var found = false
        for item in items[..<count] {
            var name = ""
            var methods: [FuncDecl] = []
            switch item {
            case .typeDecl(let d), .extensionDecl(let d):
                name = d.name
                methods = d.body.methods
            case .enumDecl(let d):
                name = d.name
                methods = d.body.methods
            default:
                continue
            }
            var k = world.known[name] ?? KnownCoding()
            for (p, _) in world.ofItem(item) {
                k.all[p] = true
            }
            found = found || k.has("Encodable") || k.has("Decodable") || k.has("CodingKey")
            for m in methods {
                let labels = paramLabels(m)
                if m.kind == "init" && labels == ["from"] {
                    k.decodes = true
                } else if m.kind == "init" && (labels == ["stringValue"] || labels == ["intValue"]) {
                    k.members["init(\(labels[0]):)"] = true
                } else if m.kind == "normal" && m.name == "encode" && labels == ["to"] {
                    k.encodes = true
                } else if m.kind == "getter" && (m.name == "stringValue" || m.name == "intValue") {
                    k.members[m.name] = true
                }
            }
            world.known[name] = k
        }
        if !found {
            return items
        }
        requiredPlaces[noPlace] = true
        for i in 0..<count {
            try addCoding(&items, i, world)
        }
        return items
    }

    // Adds what the item `i` lacks, which conforms to such protocols.
    mutating func addCoding(_ items: inout [Item], _ i: Int, _ world: CodingWorld) throws {
        let item = items[i]
        var name = ""
        switch item {
        case .typeDecl(let d), .extensionDecl(let d):
            name = d.name
        case .enumDecl(let d):
            name = d.name
        default:
            return
        }
        let here = world.ofItem(item)
        guard let k = world.known[name], world.types[name] != nil || world.enums[name] != nil else {
            return
        }
        var members = ""
        var types: [String] = []
        if here["CodingKey"] != nil, let e = world.enums[name] {
            var raw = ""
            if let r = e.rawType, case .name(let n) = r.kind, n == "String" || n == "Int" {
                raw = n
            }
            members += keyMembers(e.body.cases.map { $0.name }, raw, k.members)
        }
        let encodes = here["Encodable"] != nil && !k.encodes
        let decodes = here["Decodable"] != nil && !k.decodes
        if encodes || decodes {
            if let d = world.types[name] {
                if k.has("RawRepresentable") {
                    members += rawCoding(d.kind == "class", encodes, decodes)
                } else {
                    members += try fieldCoding(d, world, encodes, decodes, &types)
                }
            } else if let d = world.enums[name] {
                if world.isRaw(d) || k.has("RawRepresentable") {
                    members += rawCoding(false, encodes, decodes)
                } else {
                    let what = encodes ? "Encodable" : "Decodable"
                    if d.body.cases.isEmpty {
                        throw CheckError(
                            message: "cannot automatically synthesize '\(what)' conformance for empty enum '\(name)'",
                            at: d.nameAt)
                    }
                    var own = d.body.cases.map { $0.name }
                    let keys = world.keys(name, "CodingKeys")
                    if keys.found && keys.cases == nil {
                        let fails = CheckError(
                            message: "type '\(name)' does not conform to protocol '\(what)'", at: d.nameAt)
                        throw fails.noted("'CodingKeys' is not an enum")
                    }
                    if keys.found {
                        own = keys.cases ?? []
                    } else {
                        types.append(keysEnum("CodingKeys", own))
                    }
                    for c in d.body.cases where own.contains(c.name) && !world.keys(name, caseKeys(c.name)).found {
                        types.append(keysEnum(caseKeys(c.name), payloadKeys(c)))
                    }
                    if encodes {
                        coded["\(name) Encodable"] = own
                    }
                    if decodes {
                        coded["\(name) Decodable"] = own
                    }
                    members += caseCoding(d, own, encodes, decodes)
                }
            }
        }
        if members.isEmpty && types.isEmpty {
            return
        }
        let isClass = world.types[name].map { $0.kind == "class" } ?? false
        let made = try generatedCoding(isClass, members, types, name)
        items += made.enums
        switch item {
        case .typeDecl(var d):
            if isClass {
                d.body.methods += made.methods
                items[i] = .typeDecl(d)
            } else {
                // (An extension leaves the memberwise initializer.)
                var e = TypeDecl(
                    kind: "extension", name: name, generics: [], superclass: nil, conforms: [], noncopyable: false,
                    body: TypeBody())
                e.body.methods = made.methods
                e.nameAt = d.nameAt
                items.append(.extensionDecl(e))
            }
        case .enumDecl(var d):
            d.body.methods += made.methods
            items[i] = .enumDecl(d)
        case .extensionDecl(var d):
            d.body.methods += made.methods
            items[i] = .extensionDecl(d)
        default:
            break
        }
    }

    // Whether the initializers among `methods`, if any, have one that a
    // subclass can call without arguments.
    func startsAlone(_ methods: [FuncDecl]) -> Bool {
        let inits = methods.filter { $0.kind == "init" }
        let alone = methods.filter { !$0.params.contains(where: { $0.defaultValue == nil }) }
        return inits.isEmpty
            || !alone.contains(where: { $0.name == failableName })
            && alone.contains(where: {
            $0.kind == "init" && conveniencePlaces[$0.nameAt] == nil
                && access.marks[$0.nameAt]?.level != .ownType
        })
    }

    // The members for a type with stored properties.
    mutating func fieldCoding(
        _ d: TypeDecl, _ world: CodingWorld, _ encodes: Bool, _ decodes: Bool, _ types: inout [String]
    ) throws -> String {
        let fails = CheckError(
            message: "type '\(d.name)' does not conform to protocol '\(encodes ? "Encodable" : "Decodable")'",
            at: d.nameAt)
        if fieldOf(d.body.fields, "CodingKeys") != nil {
            throw fails.noted("'CodingKeys' is not an enum")
        }
        if decodes, let p = d.superclass, let above = world.types[p], !(world.known[p]?.has("Decodable") ?? false),
            !startsAlone(above.body.methods)
        {
            throw fails.noted("the superclass has no designated 'init()' that can be called here")
        }
        let fields = d.body.fields.filter { !$0.name.contains("$") }
        var keys = fields.map { keyName($0) }
        let declared = world.keys(d.name, "CodingKeys")
        if !declared.found {
            types.append(keysEnum("CodingKeys", keys))
        } else if let cases = declared.cases {
            keys = cases
        } else {
            throw fails.noted("'CodingKeys' is not an enum")
        }
        if keys.contains(where: { fieldOf(fields, $0) == nil }) {
            throw fails
        }
        if decodes {
            for f in fields
            where !keys.contains(keyName(f)) && f.defaultValue == nil && !(f.mutable && isOptionalType(f.type)) {
                throw fails
            }
            coded["\(d.name) Decodable"] = keys.map { fieldOf(fields, $0)! }.filter { isDecoded($0) }.map { $0.name }
        }
        if encodes {
            coded["\(d.name) Encodable"] = keys.map { fieldOf(fields, $0)!.name }
        }
        return storedCoding(d.kind == "class", fields, keys, encodes, decodes)
    }

    // Checks that what the generated members of the type `name` code for the
    // protocol `p` can be coded.
    func checkCoded(_ name: String, _ p: String, _ fails: CheckError) throws {
        guard let names = coded["\(genericBase(name)) \(p)"], let info = structs[name] else {
            return
        }
        var held: [Ty] = []
        for f in info.fields where names.contains(f.name) {
            // (The type of a generic type's `var x = 1` is found out later.)
            if let t = f.ty {
                held.append(t)
            }
        }
        for c in info.cases where names.contains(c.name) {
            held += c.payload
        }
        for t in held where !conforms(t, p) {
            throw fails.noted(
                "cannot automatically synthesize '\(p)' because '\(display(t))' does not conform to '\(p)'")
        }
    }
}
