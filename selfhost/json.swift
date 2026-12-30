// The code that encodes and decodes `Codable` types as JSON, ported from
// src/sema/json.rs: Swift source that works on the library's
// `__JSONWriter` and `__JSONParser`. Only the lowering needs it (the
// checker knows the rules, in library.swift).
//
// - A type that conforms to `Encodable` gets `func __tsEncodeJSON(_:)`, and
//   one that conforms to `Decodable` gets `static func __tsDecodeJSON(_:)`,
//   which returns nil after the parser records an error.
// - `encoder.encode(x)` and `decoder.decode(T.self, from: data)` become
//   calls of `__tsJSONEncodeTop` and `__tsJSONDecodeTop` with a closure for
//   the value's type.

// Statements that write `v`, of type `t`, to `w`.
func encodeText(_ t: TypeRef, _ v: String, _ depth: Int) -> String {
    let x = "x\(depth)"
    let k = "k\(depth)"
    switch t.kind {
    case .name("Int"), .name("Double"), .name("Bool"), .name("String"):
        return "w.\(typeText(t).lowercased())(\(v))\n"
    case .optional(let i):
        return "if let \(x) = \(v) {\n\(encodeText(i, x, depth + 1))} else {\nw.null()\n}\n"
    case .array(let e):
        return "w.beginArray()\nfor \(x) in \(v) {\nw.element()\n\(encodeText(e, x, depth + 1))}\nw.endArray()\n"
    case .dict(_, let e):
        return "w.beginObject()\nfor \(k) in w.keys(Array(\(v).keys)) {\nw.key(\(k))\nlet \(x) = \(v)[\(k)]!\n"
            + encodeText(e, x, depth + 1) + "}\nw.endObject()\n"
    default:
        return "\(v).__tsEncodeJSON(w)\n"
    }
}

// An expression that reads a value of type `t` from `p`: an optional, nil
// once the parser has failed.
func decodeText(_ t: TypeRef, _ depth: Int) -> String {
    let text = typeText(t)
    let a = "a\(depth)"
    let x = "x\(depth)"
    let k = "k\(depth)"
    switch t.kind {
    case .name("Int"), .name("Double"), .name("Bool"), .name("String"):
        return "p.read\(text)()"
    case .array(let e):
        return "{ () -> \(text)? in\nif !p.beginArray() {\nreturn nil\n}\nvar \(a): \(text) = []\nwhile p.nextElement() {\n"
            + "guard let \(x) = \(decodeText(e, depth + 1)) else {\nreturn nil\n}\n\(a).append(\(x))\n}\n"
            + "return p.failed ? nil : \(a)\n}()"
    case .dict(_, let e):
        return "{ () -> \(text)? in\nif !p.beginObject() {\nreturn nil\n}\nvar \(a): \(text) = [:]\n"
            + "while let \(k) = p.nextKey() {\nguard let \(x) = \(decodeText(e, depth + 1)) else {\nreturn nil\n}\n"
            + "\(a)[\(k)] = \(x)\n}\nreturn p.failed ? nil : \(a)\n}()"
    default:
        return "\(text).__tsDecodeJSON(p)"
    }
}

func encodeFields(_ fields: [Field]) -> String {
    var out = ""
    for f in fields {
        if case .optional(let i) = codedType(f)!.kind {
            // `nil` properties are left out.
            out += "if let v = self.\(f.name) {\nw.key(\"\(f.name)\")\n\(encodeText(i, "v", 0))}\n"
        } else {
            out += "w.key(\"\(f.name)\")\n\(encodeText(codedType(f)!, "self." + f.name, 0))"
        }
    }
    return out
}

func structCoding(_ d: TypeDecl, _ encodable: Bool, _ decodable: Bool) -> String {
    var src = ""
    if encodable {
        let sorted = d.body.fields.sorted { $0.name < $1.name }
        src += "func __tsEncodeJSON(_ w: __JSONWriter) {\nw.beginObject()\nif w.sortedKeys {\n\(encodeFields(sorted))} else {\n"
        src += "\(encodeFields(d.body.fields))}\nw.endObject()\n}\n"
    }
    if !decodable {
        return src
    }
    var vars = ""
    var keys = ""
    var checks = ""
    var args: [String] = []
    // `let x: T = value` is encoded, never decoded.
    for f in d.body.fields where f.mutable || f.defaultValue == nil {
        let n = f.name
        let text = typeText(codedType(f)!)
        if case .optional(let i) = codedType(f)!.kind {
            vars += "var f_\(n): \(text) = nil\n"
            keys += "if key == \"\(n)\" {\nif !p.isNull() {\nf_\(n) = \(decodeText(i, 0))\n}\n} else "
            args.append("\(n): f_\(n)")
        } else {
            vars += "var f_\(n): \(text)? = nil\n"
            keys += "if key == \"\(n)\" {\nf_\(n) = \(decodeText(codedType(f)!, 0))\n} else "
            checks += "guard let v_\(n) = f_\(n) else {\np.fail(\"No value associated with key \\\"\(n)\\\".\")\nreturn nil\n}\n"
            args.append("\(n): v_\(n)")
        }
    }
    let skip = keys.isEmpty ? "p.skipValue()\n" : keys + "{\np.skipValue()\n}\n"
    src += "static func __tsDecodeJSON(_ p: __JSONParser) -> \(d.name)? {\nif !p.beginObject() {\nreturn nil\n}\n\(vars)"
    src += "while let key = p.nextKey() {\n\(skip)}\nif p.failed {\nreturn nil\n}\n\(checks)"
    src += "return \(d.name)(\(args.joined(separator: ", ")))\n}\n"
    return src
}

// Enums are encoded as their raw values.
func enumCoding(_ d: EnumDecl, _ encodable: Bool, _ decodable: Bool) -> String {
    let raw = typeText(d.rawType!)
    var src = ""
    if encodable {
        src += "func __tsEncodeJSON(_ w: __JSONWriter) {\nw.\(raw.lowercased())(rawValue)\n}\n"
    }
    if decodable {
        let short = d.name.split(separator: ".").last ?? d.name
        src += "static func __tsDecodeJSON(_ p: __JSONParser) -> \(d.name)? {\nguard let raw = p.read\(raw)() else {\nreturn nil\n}\n"
        src += "guard let v = \(d.name)(rawValue: raw) else {\n"
        src += "p.fail(\"Cannot initialize \(short) from invalid \(raw) value \\(raw)\")\nreturn nil\n}\nreturn v\n}\n"
    }
    return src
}

// The members that make `item` conform to `Encodable` and `Decodable`.
func codingMembers(_ item: Item, _ encodable: Bool, _ decodable: Bool) throws -> [FuncDecl] {
    var src = ""
    switch item {
    case .typeDecl(let d):
        src = structCoding(d, encodable, decodable)
    case .enumDecl(let d):
        src = enumCoding(d, encodable, decodable)
    default:
        break
    }
    guard !src.isEmpty, case .typeDecl(let made) = try parseItems("struct __Generated {\n\(src)}\n")[0] else {
        return []
    }
    return made.body.methods
}

// `encoder.encode(x)` for an `x` of type `t`, or `decoder.decode(t.self,
// from: x)`, as a call of the library's function.
func codingCall(_ coder: Expr, _ t: String, _ x: Expr, _ encodes: Bool) throws -> Expr {
    guard case .statement(let s) = try parseItems("let t: \(t)? = nil\n")[0], case .varDecl(_, _, let r, _) = s.kind,
        case .optional(let ref) = r!.kind
    else {
        throw Unsupported(what: "JSON of '\(t)'")
    }
    let body = encodes ? "(v: \(t), w: __JSONWriter) -> Void in\n\(encodeText(ref, "v", 0))"
    : "(p: __JSONParser) -> \(t)? in\nreturn \(decodeText(ref, 0))\n"
    guard case .statement(let c) = try parseItems("let c = { \(body)}\n")[0], case .varDecl(_, _, _, let made) = c.kind
    else {
        throw Unsupported(what: "JSON of '\(t)'")
    }
    let f = encodes ? "__tsJSONEncodeTop" : "__tsJSONDecodeTop"
    return .call(.name(f), [unlabeled(coder), unlabeled(x), unlabeled(made!)])
}

// The type of a field: written, or that of its literal in `var x = 1`.
func codedType(_ f: Field) -> TypeRef? {
    if let t = f.type {
        return t
    }
    guard let v = f.defaultValue else {
        return nil
    }
    var e = v
    if case .unary("-", let x) = e.kind {
        e = x
    }
    var name = ""
    switch e.kind {
    case .int, .bigInt:
        name = "Int"
    case .float:
        name = "Double"
    case .bool:
        name = "Bool"
    case .str:
        name = "String"
    default:
        return nil
    }
    return TypeRef(kind: .name(name), at: v.at, end: v.end)
}
