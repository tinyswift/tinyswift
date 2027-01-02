// Constrained extensions (`extension Array where Element: Comparable`), as
// in src/sema/constraints.rs.
//
// Generic types are instantiated per list of type arguments, so what a
// constraint decides is which members and conformances an instance has.
// Each member carries the requirements it depends on (`FuncDecl.requires`);
// making an instance drops the members whose requirements its type
// arguments do not meet, and remembers why.

// Protocols of Swift's number types. They can be used in constraints; only
// the built-in number types conform to them.
let numberProtocols = [
    // `BinaryInteger` in the library, where a program may declare its own.
    "__Integer",
    "AdditiveArithmetic", "Numeric", "SignedNumeric", "BinaryInteger", "FixedWidthInteger", "SignedInteger",
    "UnsignedInteger", "FloatingPoint", "BinaryFloatingPoint", "Strideable",
]

// Those that the library declares only for programs that extend one.
let integerProtocols = [
    "BinaryInteger", "FixedWidthInteger", "SignedInteger", "UnsignedInteger", "FloatingPoint", "BinaryFloatingPoint",
    "Strideable",
]

// In place of the protocols of a placeholder: it may have any member type.
let anyMember = "?"

// A member that an instance does not have, because its type arguments do
// not meet the member's requirements.
struct Unmet {
    // The instance, as shown in errors.
    let type: String
    let kind: String
    let name: String
    let labels: [String]
    // `requires that 'S' conform to 'Comparable'`
    let message: String
    // What the member belongs to, as declared.
    let owner: String
    let note: String

    var text: String {
        let all = labelsText(labels)
        var member = ""
        if kind == "init" {
            return "initializer 'init(\(all))' \(message)"
        } else if name == "subscript" {
            member = "subscript 'subscript(\(all))'"
        } else if kind == "getter" || kind == "setter" {
            member = "property '\(name)'"
        } else if kind == "staticGetter" {
            member = "static property '\(name)'"
        } else if kind == "static" {
            member = "static method '\(name)(\(all))'"
        } else {
            member = "instance method '\(name)(\(all))'"
        }
        return "referencing \(member) on '\(owner)' \(message)"
    }
}

// What a protocol says that its associated types are.
struct KnownTypes {
    let base: String
    let types: [(String, Ty)]
}

// What constraints decide in a program.
final class Constraints {
    var userTypes: [String] = []
    var userClasses: [String: Bool] = [:]
    // The superclass of each class of the program that is one, too.
    var superclasses: [String: String] = [:]
    // The protocols each type is declared to conform to, and what its
    // arguments must meet for that, by "Type: Protocol".
    var declared: [String: [String]] = [:]
    var conditions: [String: [TypeRequirement]] = [:]
    // The types in `T == Type` requirements, with the names of the generic
    // parameters there, to check.
    // (Then those of associated types, of whose members nothing is known.)
    var types: [([String], [String], TypeRef)] = []
    // The protocols that the members copied from protocol extensions come
    // from, by where their names are.
    var defaultOf: [Int: String] = [:]
    var unmet: [Unmet] = []
    // `P<Int>` in an `any P<Int>`, which is a protocol of that name here.
    var known: [String: KnownTypes] = [:]
    // Enums with associated values (known before their cases are).
    var payloadEnums: [String] = []
}

// How the types and requirements of a declaration are written, to compare
// two of them.
func writtenText(_ t: TypeRef) -> String {
    switch t.kind {
    case .name(let n):
        return n
    case .generic(let n, let args):
        return "\(n)<\(writtenTexts(args))>"
    case .array(let e):
        return "[\(writtenText(e))]"
    case .member(let e, let m):
        return "\(writtenText(e)).\(m)"
    case .dict(let k, let v):
        return "[\(writtenText(k)): \(writtenText(v))]"
    case .optional(let e):
        return "(\(writtenText(e)))?"
    case .tuple(let labels, let ts):
        return "(\(labels.joined(separator: ":")) \(writtenTexts(ts)))"
    case .function(let ps, let r, let effects):
        return "(\(writtenTexts(ps))) \(effects) -> \(writtenText(r))"
    case .opaque(let ps):
        return "some " + ps.joined(separator: " & ")
    case .existential(let ps):
        var out = ps.isEmpty ? "Any" : "any " + ps.joined(separator: " & ")
        for r in t.primary {
            if case .same(let a, _, let x) = r {
                out += "<\(a) == \(writtenText(x))>"
            }
        }
        return out
    }
}

func writtenTexts(_ ts: [TypeRef]) -> String {
    return ts.map { writtenText($0) }.joined(separator: ", ")
}

func requirementTexts(_ all: [TypeRequirement]) -> [String] {
    var out: [String] = []
    for r in all {
        if let t = r.same {
            out.append("\(r.subject) == \(writtenText(t))")
        }
        if let t = r.base {
            out.append("\(r.subject): \(writtenText(t))")
        }
        for p in r.protocols {
            out.append("\(r.subject): \(p)")
        }
    }
    return out
}

// Whether two members look the same to a caller.
func sameMember(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    if a.kind != b.kind || a.name != b.name || paramLabels(a) != paramLabels(b) {
        return false
    }
    if !a.generics.isEmpty || !b.generics.isEmpty {
        return genericShape(a) == genericShape(b)
    }
    for k in 0..<a.params.count where writtenText(a.params[k].type) != writtenText(b.params[k].type) {
        return false
    }
    return true
}

func sameResult(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    if let x = a.ret, let y = b.ret {
        return writtenText(x) == writtenText(y)
    }
    return a.ret == nil && b.ret == nil
}

// Whether two members of a name can be the same. (`c[i]` is another
// subscript than `c[i..<j]`.)
func alike(_ a: FuncDecl, _ b: FuncDecl) -> Bool {
    if !isNamed(a.name, "subscript") || a.params.count != b.params.count {
        return true
    }
    for k in 0..<a.params.count where isRangeType(a.params[k].type) != isRangeType(b.params[k].type) {
        return false
    }
    return true
}

func isRangeType(_ t: TypeRef) -> Bool {
    if case .generic(let n, _) = t.kind {
        return n == "Range"
    }
    return false
}

// `sum(of:)`, or a property's name.
func memberDisplay(_ m: FuncDecl) -> String {
    if m.name != "subscript" && (m.kind == "getter" || m.kind == "setter" || m.kind == "staticGetter") {
        return m.name
    }
    return "\(m.name)(\(labelsText(paramLabels(m))))"
}

// The generic built-in type called `name` with these type arguments.
func withArguments(_ name: String, _ types: [Ty]) -> Ty {
    switch name {
    case "Array":
        return .array(types[0])
    case "Optional":
        return .optional(types[0])
    default:
        return .dict(types[0], types[1])
    }
}

// `{ $0 + $1 }` (or just `+`), whose operands have the same type.
func combines(_ f: Expr) -> Bool {
    guard case .closure(let c) = f.kind, c.body.count == 1, case .expr(let e) = c.body[0].kind,
        case .binary(let op, let a, let b) = e.kind, case .name("$0") = a.kind, case .name("$1") = b.kind
    else {
        return false
    }
    return ["+", "-", "*", "/", "%"].contains(op)
}

// Whether `f` is `max` or `min`, or a closure that gives that of its two
// parameters.
func chooses(_ f: Expr) -> Bool {
    if case .name(let n) = f.kind {
        return n == "max" || n == "min"
    }
    guard case .closure(let c) = f.kind, c.body.count == 1, case .expr(let e) = c.body[0].kind,
        case .call(.name(let n), let args) = e.kind, n == "max" || n == "min", args.count == 2
    else {
        return false
    }
    for a in args {
        guard case .name(let m) = a.value.kind, m == "$0" || m == "$1" else {
            return false
        }
    }
    return true
}

func returnsSelf(_ f: FuncDecl) -> Bool {
    if let r = f.ret, case .name("Self") = r.kind {
        return true
    }
    return false
}

func isProtocol(_ item: Item, _ name: String) -> Bool {
    if case .protocolDecl(let p) = item {
        return p.name == name
    }
    return false
}

// `for day in first...last`, whose bounds are no numbers: a loop over the
// elements of the range.
func eachStep(_ name: String, _ lo: Expr, _ hi: Expr, _ closed: Bool, _ body: [Stmt], _ s: Stmt) -> Stmt {
    let range = Expr.call(.name(closed ? "__tsClosedRange" : "__tsRange"), [unlabeled(lo), unlabeled(hi)])
    return Stmt(kind: .forEach([name], false, range.placed(like: lo), body), at: s.at, namesAt: s.namesAt, end: s.end)
}

extension Checker {
    // Whether ranges of `t`, which is no number, have elements that can be
    // counted: it is `Strideable` in steps of `Int`.
    func counts(_ t: Ty) -> Bool {
        guard case .named(let n) = t, givenProtocols["Strideable"] != nil, let info = structs[n], conformsTo(n, "Strideable")
        else {
            return false
        }
        return info.methods.contains { isNamed($0.name, "advanced") && $0.labels.count == 1 && same($0.params[0], .int) }
    }

    // Whether `p` can be used in a constraint.
    func isConstraint(_ p: String) -> Bool {
        return isProtocolName(p) || constraints.userClasses[p] != nil
            || (numberProtocols.contains(p) && !constraints.userTypes.contains(p))
    }

    // Why `T: name` is wrong, if `name` is no constraint.
    func notConstraint(_ parameter: String, _ name: String) -> String {
        return isBuiltinTypeName(name) || constraints.userTypes.contains(name)
            ? "type '\(parameter)' constrained to non-protocol, non-class type '\(name)'"
            : "cannot find type '\(name)' in scope"
    }

    // Whether the number type `t` conforms to the number protocol `p`.
    func numberConforms(_ t: Ty, _ p: String) -> Bool {
        if !numberProtocols.contains(p) || (isProtocolName(p) && givenProtocols[p] == nil) || !isNumeric(t) {
            return false
        }
        return isNumber(display(t), p)
    }

    // `ext` with the type arguments of `extension Box<Int>` turned into
    // requirements, and its requirements given to its members. (`generics`:
    // the parameters of what it extends; `nil` for a protocol.)
    func constrained(_ ext: TypeDecl, _ generics: [GenericParam]?) throws -> TypeDecl {
        var out = ext
        var requires: [TypeRequirement] = []
        let target = ext.name
        if let args = ext.arguments {
            let params = generics ?? []
            if params.isEmpty {
                throw CheckError(
                    message: "cannot specialize non-generic type '\(target)'", at: ext.nameAt, end: ext.nameEnd)
            }
            if params.count != args.count {
                let how = args.count > params.count ? "many" : "few"
                throw CheckError(
                    message: "generic type '\(target)' specialized with too \(how) type parameters (got \(args.count), but expected \(params.count))",
                    at: ext.nameAt, end: ext.argumentsEnd)
            }
            for k in 0..<args.count {
                requires.append(TypeRequirement(name: params[k].name, at: args[k].at, same: args[k]))
            }
        }
        requires += ext.requires
        if !requires.isEmpty, let g = generics, g.isEmpty {
            throw CheckError(
                message: "trailing 'where' clause in extension of non-generic type '\(target)'", at: ext.nameAt,
                end: ext.nameEnd)
        }
        try checkRequirementNames(&requires, target, generics, [])
        for k in 0..<ext.body.methods.count {
            var own = ext.body.methods[k].requires
            try checkRequirementNames(&own, target, generics, ext.body.methods[k].generics)
            out.body.methods[k].requires = requires + own
        }
        if requires.isEmpty {
            return out
        }
        if let s = ext.body.statics.first {
            throw CheckError(message: "static stored properties not supported in generic types", at: s.nameAt)
        }
        if isExtendable(target) && !ext.conforms.isEmpty {
            for r in requires where !r.member.isEmpty {
                throw CheckError(
                    message: "conformances of '\(target)' cannot depend on associated types yet", at: r.memberAt)
            }
        }
        for p in ext.conforms {
            constraints.conditions["\(target): \(p)"] = requires
        }
        return out
    }

    // Checks the names in the requirements of an extension of `owner` or of
    // one of its members.
    func checkRequirementNames(_ all: inout [TypeRequirement], _ owner: String, _ generics: [GenericParam]?, _ own: [GenericParam])
    throws
    {
        if all.isEmpty {
            return
        }
        var names = (generics ?? []).map { $0.name }
        var associated: [String] = []
        if generics == nil {
            associated = associatedNames(owner)
        }
        for k in 0..<all.count {
            let n = all[k].name
            if associated.contains(n) {
                all[k].name = "Self." + n
            } else if !names.contains(n) && (n != "Self" || generics != nil) {
                throw CheckError(message: "cannot find type '\(n)' in scope", at: all[k].at)
            }
            for i in 0..<all[k].protocols.count where !isConstraint(all[k].protocols[i]) {
                let p = all[k].protocols[i]
                throw CheckError(message: "cannot find type '\(p)' in scope", at: placeAt(all[k].protocolsAt, i))
            }
            if let t = all[k].same ?? all[k].base {
                names.append("Self")
                names += own.map { $0.name }
                constraints.types.append((names, associated, t))
            }
        }
    }

    // Checks that the types in the program's `T == Type` requirements are
    // there, once all types are known.
    mutating func checkRequirementTypes() throws {
        let saved = (typeParams, placeholders, genericsOK)
        defer { (typeParams, placeholders, genericsOK) = saved }
        genericsOK = true
        for (names, associated, t) in constraints.types {
            typeParams = [:]
            placeholders = [:]
            for n in names {
                typeParams[n] = .int
                placeholders[n] = []
            }
            for n in associated {
                typeParams[n] = .int
                placeholders[n] = [anyMember]
            }
            _ = try resolve(t)
        }
    }

    // Checks what protocols say about associated types: that the names are
    // there.
    mutating func checkProtocolRequirements(_ userClasses: [String]) throws {
        for n in protocolOrder {
            var d = protocols[n]!
            try checkRequirementNames(&d.wheres, n, nil, [])
            protocols[n] = d
            var associated = associatedNames(n)
            for k in 0..<d.primary.count where !associated.contains(d.primary[k]) {
                throw CheckError(
                    message:
                    "an associated type named '\(d.primary[k])' must be declared in the protocol '\(n)' or a protocol it inherits",
                    at: d.primaryAt[k])
            }
            for a in d.assoc {
                for k in 0..<a.constraints.count {
                    let p = a.constraints[k]
                    if constraints.userTypes.contains(p) && !userClasses.contains(p) && !isConstraint(p) {
                        throw CheckError(
                            message: "type 'Self.\(a.name)' constrained to non-protocol, non-class type '\(p)'",
                            at: placeAt(a.constraintsAt, k))
                    }
                }
            }
            associated.append("Self")
            for a in d.assoc {
                if let t = a.standard {
                    constraints.types.append(([], associated, t))
                }
            }
            for (_, t) in protocolAliases[n] ?? [] {
                constraints.types.append(([], associated, t))
            }
        }
    }

    // What the protocols `all` say that the associated type (or alias)
    // `member` is where a type does not: the same as another, or a default.
    func stated(_ all: [String], _ member: String) -> TypeRef? {
        for p in all {
            for (n, t) in protocolAliases[p] ?? [] where n == member {
                return t
            }
        }
        func isMember(_ path: String) -> Bool {
            return path == member || path == "Self." + member
        }
        for p in all {
            for r in protocols[p]?.wheres ?? [] {
                guard let t = r.same else {
                    continue
                }
                if isMember(r.subject) {
                    return t
                }
                // (`SubSequence.SubSequence == SubSequence` says nothing.)
                if case .name(let n) = t.kind, isMember(n), !r.subject.split(separator: ".").contains(Substring(member)) {
                    return TypeRef.name(r.subject).placed(r.at, end: noPlace)
                }
            }
        }
        // The default of the protocol that inherits from the others with one.
        var defaults: [(String, TypeRef)] = []
        for p in all {
            if let a = (protocols[p]?.assoc ?? []).first(where: { $0.name == member }), let t = a.standard {
                defaults.append((p, t))
            }
        }
        for (p, t) in defaults {
            let mine = protocolClosure([p])
            if defaults.allSatisfy({ mine.contains($0.0) || writtenText(t) == writtenText($0.1) }) {
                return t
            }
        }
        return nil
    }

    // Whether the member `sig` of the actor `name` can be used without
    // waiting for it: a `nonisolated` one, one of the main actor, or one that
    // a protocol's extension gives it.
    func isOutside(_ name: String, _ kind: String, _ sig: Sig) -> Bool {
        let decl = typeMembers[name]?.methods.first { $0.nameAt == sig.decl && $0.kind == kind && $0.name == sig.name }
        return sig.nonisolated || (decl?.mainActor ?? false) || constraints.defaultOf[sig.decl] != nil
    }

    // Whether the type `name` has the generic method `want` that a protocol
    // requires: the same, whatever its parameters are called.
    mutating func hasGeneric(_ name: String, _ want: FuncDecl) throws -> Bool {
        for g in genericMethods[name] ?? []
        where g.decl.name == want.name && g.decl.kind == want.kind && paramLabels(g.decl) == paramLabels(want) {
            if try isGeneric(name, g, want) {
                return true
            }
        }
        return false
    }

    // `hasGeneric` for the generic method `have`.
    mutating func isGeneric(_ name: String, _ have: GenericMethod, _ want: FuncDecl) throws -> Bool {
        guard have.decl.generics.count == want.generics.count, want.isMutating || !have.decl.isMutating
        else {
            return false
        }
        // The same types for both. (With a member of a parameter, which these
        // types lack, there is nothing to compare.)
        guard let a = standardSignature(have.decl, have.outer, name),
            let b = standardSignature(want, typeParams, name)
        else {
            return true
        }
        return sameTypes(a.params, b.params) && same(a.ret, b.ret) && a.inouts == b.inouts
    }

    mutating func standardSignature(_ f: FuncDecl, _ outer: [String: Ty], _ owner: String) -> Sig? {
        let some: [Ty] = [.sized("Int8"), .sized("UInt8"), .sized("Int16"), .sized("UInt16"), .sized("Int32"), .sized("UInt32")]
        let saved = (typeParams, genericsOK)
        defer { (typeParams, genericsOK) = saved }
        typeParams = outer
        genericsOK = true
        for k in 0..<min(f.generics.count, some.count) {
            typeParams[f.generics[k].name] = some[k]
        }
        return try? signature(f, owner)
    }

    // Checks that types which conform to a protocol under a condition also
    // say when they conform to those it inherits from.
    func checkConditions(_ name: String, _ conforms: [String], _ places: [Int], _ generics: [GenericParam]) throws {
        // (One without a condition says so for what it inherits from.)
        let always = protocolClosure(conforms.filter { constraints.conditions["\(name): \($0)"] == nil })
        for k in 0..<conforms.count where constraints.conditions["\(name): \(conforms[k])"] != nil {
            let p = conforms[k]
            for q in protocolClosure([p]) where q != "Sendable" && !conforms.contains(q) && !always.contains(q) {
                if extendedTypes.contains(name) && hasConformance(name, q) {
                    continue
                }
                let shown = generics.map { $0.name }.joined(separator: ", ")
                throw CheckError(
                    message: "conditional conformance of type '\(name)<\(shown)>' to protocol '\(p)' does not imply conformance to inherited protocol '\(q)'",
                    at: placeAt(places, k))
                    .noted("state it explicitly, as in 'extension \(name): \(q) where ...'")
            }
        }
    }

    // When the type called `name`, which declares `conforms`, conforms to
    // `p`: nothing if it always does.
    func condition(_ name: String, _ conforms: [String], _ p: String) -> [TypeRequirement] {
        var found: [TypeRequirement]? = nil
        for q in conforms where protocolClosure([q]).contains(p) {
            guard let c = constraints.conditions["\(name): \(q)"] else {
                return []
            }
            if q == p || found == nil {
                found = c
            }
        }
        return found ?? []
    }

    // The type that a requirement of a member of the type `n` is about.
    mutating func requirementType(_ n: String, _ r: TypeRequirement) throws -> Ty? {
        var t: Ty? = nil
        if r.name == "Self" {
            t = selfTypeOf(n)
        } else if r.name.hasPrefix("Self.") {
            let member = String(r.name.dropFirst(5))
            t = try assocBinding(n, member)
            if t == nil {
                t = try? memberType(selfTypeOf(n), member)
            }
        } else {
            t = param(r.name)
        }
        if let base = t, !r.member.isEmpty {
            return try memberType(base, r.member, r.memberAt)
        }
        return t
    }

    // The first of the requirements `all` that the type `n` does not meet:
    // what it asks for, and what its subject is.
    mutating func unmetRequirement(_ n: String, _ all: [TypeRequirement]) throws -> (String, String)? {
        for r in all {
            guard let t = try requirementType(n, r) else {
                return ("requires '\(r.subject)'", "'\(r.subject)' is not known")
            }
            let note = "where '\(r.subject)' = '\(display(t))'"
            for p in r.protocols where !conforms(t, p) {
                return ("requires that '\(display(t))' conform to '\(p == "__Integer" ? "BinaryInteger" : p)'", note)
            }
            if let written = r.base {
                let saved = resolveSelf
                resolveSelf = n
                defer { resolveSelf = saved }
                let parent = try superclassConstraint(r.subject, written)
                if !ancestors(t).contains(parent) {
                    return ("requires that '\(display(t))' inherit from '\(display(.named(parent)))'", note)
                }
            }
            if let written = r.same {
                let saved = resolveSelf
                resolveSelf = n
                defer { resolveSelf = saved }
                let want = try resolve(written)
                if !same(asValue(t), asValue(want)) {
                    return ("requires the types '\(display(t))' and '\(display(want))' be equivalent", note)
                }
            }
        }
        return nil
    }

    // The class `t` and those it inherits from; nothing for other types.
    func ancestors(_ t: Ty) -> [String] {
        var out: [String] = []
        guard case .named(let n) = t, isClass(t) else {
            return out
        }
        var next: String? = n
        while let c = next {
            out.append(c)
            next = structs[c]!.superclass
        }
        return out
    }

    // The class `written`, from which `subject` must inherit.
    mutating func superclassConstraint(_ subject: String, _ written: TypeRef) throws -> String {
        let t = try resolve(written)
        guard case .named(let n) = t, isClass(t) else {
            throw CheckError(
                message: "type '\(subject)' constrained to non-protocol, non-class type '\(display(t))'", at: written.at,
                end: written.end)
        }
        return n
    }

    // The type written in the requirement `r` on `base`, and what it is:
    // the same as an associated type, or a class that `base` inherits from.
    mutating func toldType(_ r: AssocReq, _ base: Ty) -> (TypeRef, Ty)? {
        switch r {
        case .conforms:
            return nil
        case .same(let m, _, let written):
            guard let t = try? memberType(base, m) else {
                return nil
            }
            return (written, t)
        case .inherits(let m, _, let written):
            guard let t = try? memberType(base, m), case .generic(let name, _) = written.kind,
                let c = ancestors(t).first(where: { genericBase($0) == name })
            else {
                return nil
            }
            return (written, .named(c))
        }
    }

    // The protocols that the instance `inst` of the generic type `name`
    // conforms to.
    mutating func metConformances(_ inst: String, _ name: String) throws -> [String] {
        var met: [String] = []
        for p in constraints.declared[name] ?? [] {
            if try unmetRequirement(inst, constraints.conditions["\(name): \(p)"] ?? []) == nil {
                met.append(p)
            }
        }
        return protocolClosure(met)
    }

    // Whether the generic built-in type `name` with the type arguments
    // `types` conforms to `p` because an extension says so.
    func extensionMeets(_ name: String, _ types: [Ty], _ p: String) -> Bool {
        var args: [String: Ty] = [:]
        let names = genericParameters(name)
        for k in 0..<names.count {
            args[names[k]] = types[k]
        }
        for q in constraints.declared[name] ?? [] where protocolClosure([q]).contains(p) {
            let all = constraints.conditions["\(name): \(q)"] ?? []
            if all.allSatisfy({ holds($0, args) }) {
                return true
            }
        }
        return false
    }

    func holds(_ r: TypeRequirement, _ args: [String: Ty]) -> Bool {
        guard let t = args[r.name] else {
            return false
        }
        if let want = r.same {
            return isWritten(t, want, args)
        }
        if let parent = r.base {
            return ancestors(t).contains { isWritten(.named($0), parent, args) }
        }
        return r.protocols.allSatisfy { conforms(t, $0) }
    }

    // Whether `written` stands for `t`.
    func isWritten(_ t: Ty, _ written: TypeRef, _ args: [String: Ty]) -> Bool {
        switch written.kind {
        case .name(let n):
            if let arg = args[n] ?? aliases[n] {
                return same(arg, t)
            }
            return display(t) == n
        case .array(let e):
            if case .array(let x) = t {
                return isWritten(x, e, args)
            }
            return false
        case .optional(let e):
            if case .optional(let x) = t {
                return isWritten(x, e, args)
            }
            return false
        case .dict(let k, let v):
            if case .dict(let a, let b) = t {
                return isWritten(a, k, args) && isWritten(b, v, args)
            }
            return false
        case .generic, .member:
            guard let generic = genericName(written) else {
                return false
            }
            let n = generic.name
            let ws = generic.args
            if let parts = genericParts(t) {
                return parts.0 == n && areWritten(parts.1, ws, args)
            }
            guard case .named(let s) = t, genericBase(s) == n, let d = genericStructs[n]?.generics ?? genericEnums[n]?.generics,
                let params = typeMembers[s]?.params
            else {
                return false
            }
            return areWritten(d.map { params[$0.name]! }, ws, args)
        case .existential(let ps):
            if case .existential(let have) = t {
                return have.count == ps.count && ps.allSatisfy { have.contains($0) }
            }
            return false
        default:
            return false
        }
    }

    func areWritten(_ ts: [Ty], _ ws: [TypeRef], _ args: [String: Ty]) -> Bool {
        if ts.count != ws.count {
            return false
        }
        for k in 0..<ts.count where !isWritten(ts[k], ws[k], args) {
            return false
        }
        return true
    }

    // What `where Element == Box<U>` says of the member's own `U` in the
    // instance `n`.
    mutating func toldGenerics(_ n: String, _ m: inout FuncDecl) throws {
        let names = m.generics.map { $0.name }
        for i in 0..<m.requires.count {
            let r = m.requires[i]
            guard let want = r.same, names.contains(where: { mentions(want, $0) }) else {
                continue
            }
            // (The types of what a type does not conform to are not there.)
            if try unmetRequirement(n, Array(m.requires[..<i])) != nil {
                return
            }
            guard let t = try requirementType(n, r) else {
                continue
            }
            var bound: [String: Ty] = [:]
            var fits = true
            do {
                try unify(want, t, names, &bound)
            } catch {
                fits = false
            }
            var map: Chosen = []
            for k in 0..<m.generics.count {
                if let t = bound[m.generics[k].name] {
                    let to = written(t)
                    map.append((m.generics[k].name, to))
                    if fits {
                        m.generics[k].assocReqs.append(.same("", r.at, to))
                    }
                } else {
                    map.append((m.generics[k].name, TypeRef(kind: .name("Never"), at: r.at)))
                }
            }
            m.requires[i].same = replacedNames(want, map)
        }
    }

    // Those of the members `methods` of the type `n` whose requirements it
    // meets. (`owner`: its declared name.)
    mutating func applicable(_ n: String, _ methods: [FuncDecl], _ owner: String) throws -> [FuncDecl] {
        if methods.allSatisfy({ $0.requires.isEmpty }) {
            return methods
        }
        let generic = genericBase(n) != n
        var kept: [FuncDecl] = []
        for var m in methods {
            try toldGenerics(n, &m)
            if let reason = try unmetRequirement(n, m.requires) {
                constraints.unmet.append(
                    Unmet(
                        type: display(selfTypeOf(n)), kind: m.kind, name: m.name, labels: paramLabels(m),
                        message: reason.0, owner: m.nameAt == noPlace || m.given.isEmpty ? owner : m.given, note: reason.1))
                continue
            }
            // (One that the library gives a collection can write the types in
            // another way.)
            let given = m.nameAt == noPlace && !m.given.isEmpty
            let wanted = requirementTexts(m.requires)
            var i = 0
            while i < kept.count {
                let k = kept[i]
                var looser = given && k.kind == m.kind && k.name == m.name && paramLabels(k) == paramLabels(m) && alike(k, m)
                if looser {
                    let its = requirementTexts(k.requires)
                    looser = k.given != m.given || its.contains { !wanted.contains($0) } || wanted.contains { !its.contains($0) }
                }
                if (looser || sameMember(k, m)) && !(k.requires.isEmpty && m.requires.isEmpty) {
                    break
                }
                i += 1
            }
            if i == kept.count {
                kept.append(m)
            } else if try prefersLater(kept[i], m, generic) {
                kept[i] = m
            }
        }
        return kept
    }

    // Whether `b` is to be used rather than `a`, which looks the same and
    // was declared before. (`generic`: in an instance of a generic type.)
    func prefersLater(_ a: FuncDecl, _ b: FuncDecl, _ generic: Bool) throws -> Bool {
        let p: String? = a.given.isEmpty ? nil : a.given
        let q: String? = b.given.isEmpty ? nil : b.given
        let x = requirementTexts(a.requires)
        let y = requirementTexts(b.requires)
        let less = x.allSatisfy { y.contains($0) }
        let more = y.allSatisfy { x.contains($0) }
        if p == q && less && more {
            let shown = memberDisplay(b) == b.name ? b.name : redeclaredName(b.name, paramLabels(b))
            throw CheckError(message: "invalid redeclaration of '\(shown)'", at: b.nameAt)
        }
        // A type's own members come before those of protocols, and those of
        // a protocol before those of what it inherits from. What a protocol
        // requires is chosen where a type conforms: the most constrained.
        // Swift chooses the others where they are used.
        var later = false
        var known = true
        if p != q {
            later = q == nil
        } else if let proto = p {
            let d = protocols[proto]!
            known = (less || more)
                && (d.props.contains(where: { $0.name == a.name })
                    || d.funcs.contains(where: { $0.name == a.name && paramLabels($0) == paramLabels(a) }))
            later = less
        } else {
            known = false
        }
        // A generic type conforms once for all type arguments, so there only
        // a member that is always available can be chosen.
        if known && (!generic || b.nameAt == noPlace || (later ? more : less)) {
            return later
        }
        throw CheckError(
            message: "choosing between declarations of '\(memberDisplay(b))' by their constraints is not supported yet",
            at: b.nameAt)
    }

    // Says why an instance lacks a member that its declaration has.
    func explainUnmet(_ error: CheckError) -> CheckError {
        for u in constraints.unmet {
            let about = "type '\(u.type)'"
            let missing = " has no member '\(u.name)'"
            if error.message == "value of \(about)\(missing)" || error.message == "\(about)\(missing)"
                || error.message == "value of optional \(about) must be unwrapped to refer to member '\(u.name)'"
                || (u.name == "subscript" && error.message == "value of \(about) has no subscripts")
            {
                return CheckError(message: u.text, at: error.at, end: error.end).noted(u.note)
            }
        }
        return error
    }

    // The error for a call of an initializer that the type `n` lacks, if
    // its declaration has one with these labels.
    func unmetInit(_ n: String, _ labels: [String]) -> CheckError? {
        if constraints.unmet.isEmpty {
            return nil
        }
        let type = display(selfTypeOf(n))
        for u in constraints.unmet where u.kind == "init" && u.type == type && u.labels == labels {
            return CheckError(message: u.text, at: calleePlace).noted(u.note)
        }
        return nil
    }

    // `T(...)`, for a generic built-in type `t`, with an initializer that
    // an extension declares, if there is one.
    mutating func extensionInit(_ t: Ty, _ args: [Arg], _ labels: [String]) throws -> Ty? {
        try instantiateExtended(t)
        guard let n = extendedName(t) else {
            return nil
        }
        if try isExtensionInit(n, args, labels) {
            return try initCall(n, structs[n]!, args, labels)
        }
        if usesExtensions && labels != [""], let error = unmetInit(n, labels) {
            throw error
        }
        return nil
    }

    // `Array(...)`, likewise, with the type arguments from context or from
    // the arguments.
    mutating func inferredExtensionInit(_ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?) throws -> Ty? {
        guard let d = extendedGenerics[name], callsExtensions(labels) else {
            return nil
        }
        var fits = false
        for m in d.body.methods where m.kind == "init" {
            var sig = Sig(name: "init", labels: methodLabels(m), params: [], ret: .void)
            if isForwarded(name, sig) {
                continue
            }
            sig.defaults = paramDefaults(m)
            sig.passing = paramPassing(m)
            noteDelaying(m.name, sig.passing)
            fits = fits || withDefaults([sig], args, labels).1 == sig.labels
        }
        if !fits {
            return nil
        }
        // `Array(xs)` is a built-in initializer.
        if name == "Array" && labels == [""] {
            var t = Ty.void
            do {
                t = try expr(args[0].value, nil)
            } catch let u as Unsupported {
                throw u
            } catch {
            }
            if same(t, .string) || arrayElem(t) != nil {
                return nil
            }
            if case .named(let s) = t, sequenceIterator(s) != nil {
                return nil
            }
        }
        let inst = try inferGenericInit(name, args, labels, expected)
        return try extensionInit(builtinInstances[inst]!, args, labels)
    }
}
