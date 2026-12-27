// Extensions of built-in types (`extension String { ... }`), as in
// src/sema/builtin_extensions.rs.
//
// The members belong to a type of the built-in type's name in
// `Checker.structs`, which has no fields, so that they are declared, looked
// up and lowered like those of the program's own types; `self` in them has
// the built-in type. What the type can do by itself stays with the checker:
// an extension's member is preferred to a built-in one if it accepts the
// arguments.

// `String`'s own properties.
let stringProperties = ["count", "isEmpty", "first", "last", "utf8", "unicodeScalars", "startIndex", "endIndex"]

// `String`'s own methods, besides those of sequences.
let stringMethods = [
    "hasPrefix", "hasSuffix", "uppercased", "lowercased", "contains", "append", "reversed", "split", "dropFirst",
    "dropLast", "prefix", "suffix", "starts", "index", "distance", "firstIndex", "lastIndex", "replacing",
]

// Those that Foundation adds.
let foundationMethods = ["trimmingCharacters", "replacingOccurrences", "components", "write"]

// The protocols that the built-in types that can be extended conform to by
// themselves.
let haveAlready = ["Equatable", "Hashable", "Comparable", "CustomStringConvertible", "Sequence", "Sendable"]

// Whether `n` is a built-in type that can be extended.
func isExtendable(_ n: String) -> Bool {
    return n == "String"
}

// The type of `self` in the members of the type `n`.
func selfTypeOf(_ n: String) -> Ty {
    return isExtendable(n) ? .string : .named(n)
}

// What the members in the first extension of a built-in type are added to.
func standIn(_ e: TypeDecl) -> TypeDecl {
    return TypeDecl(
        kind: "struct", name: e.name, generics: [], superclass: nil, conforms: [], noncopyable: false,
        body: TypeBody(), nameAt: e.nameAt)
}

// A member that is `value`.
func forwarder(
    _ kind: String, _ name: String, _ params: [FuncParam], _ ret: TypeRef?, _ value: Expr, _ at: Int, _ end: Int
) -> FuncDecl {
    let stmt = ret == nil ? Stmt.expr(value) : Stmt.returnStmt(value)
    return FuncDecl(
        kind: kind, name: name, generics: [], params: params, isAsync: false, throwing: false, throwsType: nil,
        ret: ret, body: [stmt.placed(at, end: end)], at: at, nameAt: at, endAt: at, end: end)
}

// How control can leave a block with `self` not given a value yet.
struct Unset {
    var falls = false
    var returns = false
}

// Whether the body of an extension's initializer can end without giving
// `self` a value.
func leavesSelfUnset(_ b: [Stmt]) -> Bool {
    let end = unsetAfter(b)
    return end.falls || end.returns
}

func unsetAfter(_ b: [Stmt]) -> Unset {
    var returns = false
    for s in b {
        let end = unsetAfter(s)
        returns = returns || end.returns
        if !end.falls {
            return Unset(falls: false, returns: returns)
        }
    }
    return Unset(falls: true, returns: returns)
}

func unsetAfter(any blocks: [[Stmt]]) -> Unset {
    var out = Unset()
    for b in blocks {
        let end = unsetAfter(b)
        out = Unset(falls: out.falls || end.falls, returns: out.returns || end.returns)
    }
    return out
}

func unsetAfter(_ s: Stmt) -> Unset {
    if isSelfInit(s) {
        return Unset()
    }
    switch s.kind {
    case .assign(let target, "=", _):
        return Unset(falls: !isSelf(target))
    case .returnStmt:
        return Unset(falls: false, returns: true)
    case .ifStmt(_, let then, let els):
        if let e = els {
            return unsetAfter(any: [then, e])
        }
        return Unset(falls: true, returns: unsetAfter(then).returns)
    case .guardStmt(_, let b), .whileStmt(_, let b), .forRange(_, _, _, _, let b), .forEach(_, _, _, let b):
        return Unset(falls: !stmtReturns(s), returns: unsetAfter(b).returns)
    case .block(let b), .repeatWhile(let b, _):
        return unsetAfter(b)
    case .switchStmt(_, let cases):
        return unsetAfter(any: cases.map { $0.body })
    case .doCatch(let body, let catches):
        return unsetAfter(any: [body] + catches.map { $0.body })
    case .labeled(_, let body):
        return unsetAfter(body)
    default:
        return Unset(falls: !stmtReturns(s))
    }
}

extension Checker {
    // The declared type that `t` is, or what holds the members that
    // extensions add to the built-in type `t`.
    func memberOwner(_ t: Ty) -> String? {
        switch t {
        case .named(let n):
            return n
        case .string:
            return extended ? "String" : nil
        default:
            return nil
        }
    }

    // Whether the extended built-in type `t` conforms to `p` because an
    // extension says so.
    func extensionConforms(_ t: Ty, _ p: String) -> Bool {
        guard extended, case .string = t, let ps = conformances["String"] else {
            return false
        }
        return ps.contains(p)
    }

    // The type of the built-in property `name` of an extended type.
    func builtinProperty(_ name: String) -> Ty? {
        switch name {
        case "count":
            return .int
        case "isEmpty":
            return .bool
        case "first", "last":
            return .optional(.character)
        case "utf8":
            return .array(.sized("UInt8"))
        case "unicodeScalars":
            return .array(.named("Unicode.Scalar"))
        case "startIndex", "endIndex":
            return .named("__StringIndex")
        case "capitalized":
            return foundation ? .string : nil
        default:
            return nil
        }
    }

    func isBuiltinMethod(_ name: String) -> Bool {
        return stringMethods.contains(name) || (sequenceMethods.contains(name) && name != "joined")
            || (foundation && foundationMethods.contains(name))
    }

    // Declares the built-in members of an extended type that the
    // requirements of the protocols `all` ask for. Calls use the built-in
    // ones (see `forwarded`).
    mutating func forwardRequirements(_ methods: inout [FuncDecl], _ all: [String], _ at: Int, _ end: Int) {
        var new: [FuncDecl] = []
        let me = Expr.selfRef.placed(at, end: end)
        for p in all {
            if p == "CustomStringConvertible" {
                let string = TypeRef.name("String").placed(at, end: end)
                new.append(forwarder("getter", "description", [], string, me, at, end))
            }
            guard let d = protocols[p] else {
                continue
            }
            for r in d.props where !r.isStatic && !r.settable && builtinProperty(r.name) != nil {
                let value = Expr.member(me, r.name).placed(at, at, end: end)
                new.append(forwarder("getter", r.name, [], r.type, value, at, end))
            }
            for r in d.funcs {
                let simple = r.kind == "normal" && r.generics.isEmpty && !r.isMutating
                    && !r.params.contains(where: { $0.isInout || $0.variadic })
                if !simple || !isBuiltinMethod(r.name) {
                    continue
                }
                var args: [Arg] = []
                for x in r.params {
                    args.append(Arg(label: x.label ?? "", value: Expr.name(x.name).placed(at, at, end: end)))
                }
                let value = Expr.call(.method(me, r.name), args).placed(at, at, end: end)
                new.append(forwarder("normal", r.name, r.params, r.ret, value, at, end))
            }
        }
        for f in new {
            let labels = methodLabels(f)
            if !methods.contains(where: { $0.kind == f.kind && $0.name == f.name && methodLabels($0) == labels }) {
                forwarded.append("\(f.kind) \(f.name)(\(labelsText(labels)))")
                methods.append(f)
            }
        }
    }

    // Whether `sig` only stands for a built-in member.
    func isForwarded(_ sig: Sig) -> Bool {
        return !forwarded.isEmpty && forwarded.contains("\(sig.kind) \(sig.name)(\(labelsText(sig.labels)))")
    }

    // Whether the expression being checked can use what extensions add to a
    // built-in type. The library only knows the built-in members.
    var usesExtensions: Bool {
        return extended && access.isUser(access.at)
    }

    // The getter of the property `field` that an extension adds to `t`.
    func extensionGetter(_ t: Ty, _ field: String) -> Sig? {
        guard usesExtensions, case .string = t, let g = getterNamed("String", field), !isForwarded(g) else {
            return nil
        }
        return g
    }

    // Whether one of `sigs` accepts the arguments.
    mutating func accepts(_ sigs: [Sig], _ args: [Arg]) throws -> Bool {
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        for s in sigs {
            do {
                try checkArgs(args, s)
                return true
            } catch let u as Unsupported {
                throw u
            } catch {
                continue
            }
        }
        return false
    }

    // Checks `x.f(...)` where an extension of `x`'s built-in type declares
    // a method `f` for these arguments, or returns nil.
    mutating func extensionCall(
        _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty? {
        if !usesExtensions {
            return nil
        }
        let declared = structs["String"]!.methods.filter { $0.name == name }
        let generic = (genericMethods["String"] ?? []).filter { $0.decl.name == name && $0.decl.kind != "static" }
        if declared.isEmpty && generic.isEmpty {
            return nil
        }
        let saved = (sliceOK, access.recording)
        access.recording = false
        let t = try? expr(recv, nil)
        (sliceOK, access.recording) = saved
        guard let rt = t, case .string = rt else {
            return nil
        }
        if isBuiltinMethod(sourceMember(name)) {
            let (all, given) = withMemberDefaults(declared, args, labels)
            let same = declared.filter { $0.labels == given && !isForwarded($0) }
            var fits = generic.contains(where: { paramLabels($0.decl) == given })
            if !same.isEmpty {
                fits = try accepts(same, all)
            }
            (sliceOK, access.recording) = saved
            if !fits {
                return nil
            }
        }
        sliceOK = false
        _ = try expr(recv, nil)
        return try memberCall(recv, .string, "String", name, args, labels, expected)
    }

    // Checks `s[i]` with a subscript that an extension of `s`'s built-in
    // type `t` declares, or returns nil if none accepts the index.
    mutating func extensionSubscript(_ t: Ty, _ index: Expr) throws -> Sig? {
        guard usesExtensions, case .string = t, hasSubscript("String") else {
            return nil
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        do {
            _ = try userSubscript("String", index)
        } catch let u as Unsupported {
            throw u
        } catch {
            return nil
        }
        access.recording = recording
        return try userSubscript("String", index)
    }

    // The type whose subscript `x[index]` means, for an `x` of type `t`.
    mutating func subscriptOwner(_ t: Ty, _ index: Expr) throws -> String? {
        if case .named(let n) = t, hasSubscript(n) {
            return n
        }
        return try extensionSubscript(t, index) != nil ? "String" : nil
    }

    // The index of `s[a..<b]` as a range, for an extension's
    // `subscript(r: Range<Int>)`.
    func rangeIndex(_ index: Expr, _ bounds: [Arg]) -> Expr? {
        if bounds.count != 2 {
            return nil
        }
        let name = bounds[1].label == "through" ? "__tsClosedRange" : "__tsRange"
        return Expr.call(.name(name), withoutLabels(bounds)).placed(like: index)
    }

    // Whether `String(...)` means an extension's initializer.
    mutating func isExtensionInit(_ args: [Arg], _ labels: [String]) throws -> Bool {
        if !usesExtensions {
            return false
        }
        let inits = structs["String"]!.inits
        let (all, given) = withMemberDefaults(inits, args, labels)
        let name = initName("String", given, access.nameAt)
        let same = inits.filter { $0.name == name && $0.labels == given }
        // `String(x)` is a built-in initializer, too.
        return try !same.isEmpty && (given != [""] || accepts(same, all))
    }
}
