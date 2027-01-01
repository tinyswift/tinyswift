// `Mirror(reflecting: x)` and `dump(x)`: `__mirrorOf(x)` in the library
// (src/sema/mirror.swift) becomes a call of a function that is written here
// for the type of `x`. What an `Any` holds is asked for its own.
//
// The Rust compiler has this in src/sema/mirrors.rs.

let mirrorOf = "__mirrorOf"

// The text of a call of the library's initializer.
func mirrorText(_ parts: String, _ style: String, _ above: String = "[]", _ describes: Bool = true, _ name: String = "")
    -> String
{
    return "Mirror(__parts: \(parts), \(style), type(of: __x), \(above), \(describes), \"\(name)\")"
}

extension Checker {
    // `__mirrorOf(x)` as the call of the function for the type of `x`.
    mutating func mirror(_ value: Expr, _ e: Expr) throws -> Expr {
        let t = try expr(value, nil)
        let sig: Sig
        if case .existential = t {
            let doing = Doing(params: [t], inouts: [false], ret: .named("Mirror"), body: "\(mirrorOf)(__c)")
            sig = try opened(mirrorOf, doing, e.at, e.end)
        } else {
            sig = try mirrorFunction(t)
        }
        return try openedCall(sig, checked(t, value), []).placed(like: e)
    }

    // The function that gives the mirror of a `t`.
    mutating func mirrorFunction(_ t: Ty) throws -> Sig {
        if let known = mirrors[display(t)] {
            return known
        }
        var names = ["__T": t]
        let body = mirrorBody(t, &names)
        let source = "func __mirror\(mirrors.count)(_ __x: __T) -> Mirror {\n\(body)\n}\n"
        let decl = try openedFunctions(source, "")[0]
        let saved = (typeParams, genericsOK)
        for (k, v) in names {
            typeParams[k] = v
        }
        genericsOK = true
        defer { (typeParams, genericsOK) = saved }
        let types = typeParams
        let sig = keep(decl, try signature(decl, nil), nil)
        mirrors[display(t)] = sig
        erased.functions[sig.name] = sig
        pending.append(PendingBody(decl: decl, sig: sig, types: types, owner: nil))
        return sig
    }

    // Asks for the functions that the library's own code calls, which is not
    // looked at before it is lowered.
    mutating func askForMirrors() throws {
        if givenProtocols["CustomReflectable"] != nil && isLibraryType("Mirror") {
            let any = checked(.existential([]), .null)
            _ = try expr(Expr.call(.name(mirrorOf), [unlabeled(any)]), nil)
            _ = try expr(Expr.call(.name("type"), [Arg(label: "of", value: any)]), nil)
            for name in ["String", "Int", "AnyObject"] {
                _ = try expr(Expr(kind: .cast(any, "as?", TypeRef.name(name))), nil)
            }
            // (`dump` looks for the objects.)
            noteObjects()
        }
        if isLibraryType("NotificationCenter") {
            // It looks for the objects that send notifications, too.
            let any = checked(.existential([]), .null)
            for name in ["AnyObject", "__Observer"] {
                _ = try expr(Expr(kind: .cast(any, "as?", TypeRef.name(name))), nil)
            }
            noteObjects()
        }
        let bits = "__heldObjectBits"
        // (Only choosing between initializers made an object of a type.)
        if let held = erased.held["AnyObject"] {
            erased.held["AnyObject"] = held.filter { isClass($0) }
        }
        if erased.held["AnyObject"] != nil && (libraryFuncs[bits] != nil || libraryGenerics[bits] != nil) {
            let object = checked(.existential(["AnyObject"]), .null)
            _ = try expr(Expr.call(.name(bits), [unlabeled(object)]), nil)
        }
    }

    // Notes that the objects in an `Any` become an `AnyObject`.
    mutating func noteObjects() {
        for t in erased.held["Any"] ?? [] where isClass(t) {
            noteErased(t, .existential(["AnyObject"]))
        }
    }

    // The parts that are the own fields of the type `info`.
    func mirrorFields(_ info: StructInfo) -> String {
        var parts: [String] = []
        for f in info.fields[info.ownStart...] where !isNoncopyable(f.ty!) {
            var name = "`\(f.name)`"
            if f.name.hasPrefix(lazyPrefix) {
                name = lazyName + f.name.dropFirst(lazyPrefix.count)
            } else if f.name.contains("$") {
                continue
            }
            parts.append("__mirrorPart(\"\(f.name)\", __x.\(name))")
        }
        return "[" + parts.joined(separator: ", ") + "]"
    }

    // The body of that function, in which `names` are the types that it names.
    func mirrorBody(_ t: Ty, _ names: inout [String: Ty]) -> String {
        let describes = conforms(t, "CustomStringConvertible") || conforms(t, "CustomDebugStringConvertible")
        if conforms(t, "CustomReflectable") {
            return "return __x.customMirror.__made(\(describes))"
        }
        let elements = "__x.map { __mirrorPart(nil, $0) }"
        switch t {
        case .optional:
            let some = "return " + mirrorText("[__mirrorPart(\"some\", __v)]", ".optional")
            return "if let __v = __x {\n\(some)\n}\nreturn " + mirrorText("[]", ".optional")
        case .array:
            return "return " + mirrorText(elements, ".collection")
        case .dict:
            return "return " + mirrorText("__x.map { __mirrorPart(nil, (key: $0.key, value: $0.value)) }", ".dictionary")
        case .tuple(let labels, let ts):
            var parts: [String] = []
            for i in 0..<ts.count {
                parts.append("__mirrorPart(\"\(labels[i].isEmpty ? ".\(i)" : labels[i])\", __x.\(i))")
            }
            return "return " + mirrorText("[" + parts.joined(separator: ", ") + "]", ".tuple")
        case .void:
            return "return " + mirrorText("[]", ".tuple")
        case .named(let n):
            let info = structs[n]!
            if info.isEnum && !info.cases.isEmpty {
                return mirrorCases(info, describes)
            }
            let style = info.isClass ? ".`class`" : ".`struct`"
            // (What the library's own types are made of is not Swift's.)
            if isLibraryType(n) {
                switch genericBase(n) {
                case "Set":
                    return "return " + mirrorText(elements, ".`set`")
                case "ContiguousArray", "ArraySlice":
                    return "return " + mirrorText(elements, ".collection")
                case "Range", "ClosedRange":
                    let parts = ["lowerBound", "upperBound"].map { "__mirrorPart(\"\($0)\", __x.\($0))" }
                    return "return " + mirrorText("[" + parts.joined(separator: ", ") + "]", "nil")
                default:
                    return "return " + mirrorText("[]", style)
                }
            }
            var body = ""
            var above = "[]"
            if info.isClass {
                let below = subclasses(n)
                for i in (0..<below.count).reversed() {
                    names["__S\(i)"] = .named(below[i])
                    body += "if let __s = __x as? __S\(i) { return \(mirrorOf)(__s) }\n"
                }
                var ups: [String] = []
                var up = info.superclass
                while let s = up {
                    ups.append(s)
                    up = structs[s]!.superclass
                }
                for i in (0..<ups.count).reversed() {
                    names["__U\(i)"] = .named(ups[i])
                    let fields = mirrorFields(structs[ups[i]]!)
                    above = "[Mirror(__parts: \(fields), \(style), __U\(i).self, \(above), \(describes), \"\")]"
                }
            }
            return body + "return " + mirrorText(mirrorFields(info), style, above, describes)
        default:
            return "return " + mirrorText("[]", "nil")
        }
    }

    // The body for an enum.
    func mirrorCases(_ info: StructInfo, _ describes: Bool) -> String {
        var body = "switch __x {\n"
        for c in info.cases {
            var binds: [String] = []
            var given: [String] = []
            for i in 0..<c.payload.count {
                let label = c.labels[i].isEmpty || c.payload.count == 1 ? "" : c.labels[i] + ": "
                binds.append("let __v\(i)")
                given.append("\(label)__v\(i)")
            }
            let all = given.joined(separator: ", ")
            let pattern = binds.isEmpty ? "" : "(" + binds.joined(separator: ", ") + ")"
            var parts = "[]"
            if !binds.isEmpty {
                parts = "[__mirrorPart(\"\(c.name)\", \(binds.count == 1 ? all : "(\(all))"))]"
            }
            body += "case .`\(c.name)`\(pattern): return \(mirrorText(parts, ".enum", "[]", describes, c.name))\n"
        }
        return body + "}"
    }
}
