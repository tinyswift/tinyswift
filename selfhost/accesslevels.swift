// AccessRules control for members, in a module and between the packages of a
// program, and what declarations may expose, ported from
// src/sema/access.rs. (What may be named at the top level is up to
// modules.swift.) Where a declaration and its use are says which modules,
// files and types they belong to.
//
// The compiler checks uses in a pass over the typed tree. This checker
// keeps no such tree, so it notes them when it resolves them (`use`), and
// reports the first in the source at the end (`checkUses`).

// Where a declaration can be used, from its level and those of the types
// around it: 0 in the type `type` (and its extensions in the same file), 1
// in its file, 2 in its module, 3 in its package, 4 everywhere.
struct AccessScope {
    let rank: Int
    var type = ""

    // Whether all of this scope is in `other`. (Of the scopes around one
    // place, one of any two is in the other.)
    func within(_ other: AccessScope) -> Bool {
        if rank == 0 && other.rank == 0 {
            return isInside(type, other.type)
        }
        return rank <= other.rank
    }

    func equals(_ other: AccessScope) -> Bool {
        return rank == other.rank && type == other.type
    }

    // The level that a declaration in this scope is asked to have.
    var word: String {
        return ["private", "fileprivate", "internal", "package", "public"][rank]
    }
}

// A type (or part of one) that not everything sees: where it can be used,
// and its level.
struct HiddenType {
    let scope: AccessScope
    let level: AccessLevel
}

// The narrower of two.
func narrower(_ a: HiddenType?, _ b: HiddenType?) -> HiddenType? {
    guard let x = a else {
        return b
    }
    guard let y = b else {
        return a
    }
    return x.scope.within(y.scope) ? x : y
}

// `an internal`, `a private`.
func article(_ level: AccessLevel) -> String {
    let word = level.word
    return (word.hasPrefix("i") || word.hasPrefix("o") ? "an " : "a ") + word
}

// Where an expression and the name in it are; the name is a token if
// `nameEnd` is `noPlace`.
struct ExprPlace {
    var at = noPlace
    var end = noPlace
    var nameAt = noPlace
    var nameEnd = noPlace
    // The call that it is in, and where its arguments start.
    var callAt = noPlace
    var callEnd = noPlace
    var callArgs = noPlace
}

// A type's body that is still open.
struct OpenBody {
    let end: Int
    let name: String
}

// What the checker knows about declarations' access levels. (A class: the
// checker is a big struct, which costs time for every value it holds.)
final class AccessRules {
    var marks: [Int: AccessMark] = [:]
    // Whether some uses can be errors: there are several modules, or
    // something is `private` or `fileprivate`.
    var checks = false
    var sources = SourceFiles(starts: [0])
    // Where the innermost type (by declared name) around the code changes,
    // and to what.
    var aroundAt: [Int] = []
    var around: [String] = []
    // Where types and protocols (by declared name) are named.
    var types: [String: Int] = [:]
    // Where stored properties, static or not, are declared, by
    // `Type name`.
    var fields: [String: Int] = [:]
    // The levels of the initializers that classes get from the compiler, by
    // where the class is named and the argument labels.
    var implicitInits: [String: AccessLevel] = [:]
    // Members that share their name with one they cannot see (see
    // members.swift), and those names.
    var names: [String: [NamedMember]] = [:]
    var shared: [String: Bool] = [:]
    // `File.overloads`.
    var overloads: [String: [Overload]] = [:]
    // The expression being checked: where it starts, and its name.
    var place = ExprPlace()
    // The errors for uses, and whether they are noted.
    var found: [CheckError] = []
    var recording = true

    func start(_ file: File) {
        marks = file.access
        overloads = file.overloads
        if let s = file.sources {
            sources = s
        }
        checks = sources.hasDependencies
        for (_, m) in marks where m.isRestricted {
            checks = true
        }
        var named: [Int: String] = [:]
        for item in file.items {
            let name = declaredName(item)
            let place = itemPlace(item)
            if isStandIn(name) {
                // (Its place is that of what it stands in for.)
                continue
            }
            switch item {
            case .typeDecl(let d):
                for f in d.body.fields {
                    fields["\(name) \(f.name)"] = f.at
                }
                addStatics(name, d.body.statics)
            case .enumDecl(let d):
                addStatics(name, d.body.statics)
            case .extensionDecl(let d):
                addStatics(d.name, d.body.statics)
                named[place] = d.name
                continue
            case .protocolDecl, .typeAlias:
                break
            case .function, .statement:
                continue
            }
            named[place] = name
            types[name] = place
        }
        var open: [OpenBody] = []
        // (A protocol in a type has moved, see nestedprotocols.swift.)
        for b in file.bodies.sorted(by: { $0.start < $1.start }) {
            while let last = open.last, last.end <= b.start {
                open.removeLast()
                turn(last.end, open.last?.name ?? "")
            }
            let name = named[b.name] ?? ""
            turn(b.start, name)
            open.append(OpenBody(end: b.end, name: name))
        }
        while let last = open.popLast() {
            turn(last.end, open.last?.name ?? "")
        }
    }

    func addStatics(_ type: String, _ statics: [StaticDecl]) {
        for s in statics {
            fields["\(type) \(s.name)"] = s.nameAt
        }
    }

    func turn(_ at: Int, _ name: String) {
        aroundAt.append(at)
        around.append(name)
    }

    // The type whose body, or an extension of which, the code at `at` is
    // in, or "".
    func owner(_ at: Int) -> String {
        var low = 0
        var high = aroundAt.count
        while low < high {
            let middle = (low + high) / 2
            if aroundAt[middle] <= at {
                low = middle + 1
            } else {
                high = middle
            }
        }
        return low == 0 ? "" : around[low - 1]
    }

    // Whether `at` is in the program's own code, not the library's or what
    // the compiler writes.
    func isUser(_ at: Int) -> Bool {
        return at >= 0
    }

    func sameModule(_ a: Int, _ b: Int) -> Bool {
        if !isUser(a) || !isUser(b) {
            return isUser(a) == isUser(b)
        }
        return sources.moduleAt(a) == sources.moduleAt(b)
    }

    func mark(_ at: Int) -> AccessMark {
        if !isUser(at) {
            return AccessMark(level: .overridable, set: .overridable)
        }
        return marks[at] ?? AccessMark()
    }

    func level(_ at: Int) -> AccessLevel {
        return mark(at).level
    }

    // Whether something with this level that is declared at `decl` cannot
    // be used at `at`, leaving aside what is around it.
    func hides(_ decl: Int, _ level: AccessLevel, _ at: Int) -> Bool {
        // Library code, and code the compiler writes, sees everything, and
        // everything sees the library.
        if !checks || !isUser(at) || !isUser(decl) {
            return false
        }
        switch level {
        case .everywhere, .overridable:
            return false
        case .ownModule, .ownPackage:
            return !sameModule(decl, at)
        case .ownFile:
            return sources.fileOf(decl) != sources.fileOf(at)
        case .ownType:
            let o = owner(decl)
            return sources.fileOf(decl) != sources.fileOf(at) || (!o.isEmpty && !isInside(owner(at), o))
        }
    }

    // The level that keeps what is declared at `decl` from being used at
    // `at`, if one does: its own (`level`), or a type's around it.
    func hidden(_ decl: Int, _ level: AccessLevel, _ at: Int) -> AccessLevel? {
        if !checks {
            return nil
        }
        var decl = decl
        var level = level
        while true {
            if hides(decl, level, at) {
                return level
            }
            guard let outer = types[owner(decl)] else {
                return nil
            }
            decl = outer
            level = self.level(decl)
        }
    }

    func allows(_ decl: Int, _ level: AccessLevel, _ at: Int) -> Bool {
        return hidden(decl, level, at) == nil
    }

    // Whether the member declared at `decl` is another module's addition to
    // the type `ty`, which is from the module of the code at `at`.
    func isLater(_ at: Int, _ decl: Int, _ ty: String) -> Bool {
        guard let t = types[ty] else {
            return false
        }
        return !sameModule(decl, at) && sameModule(t, at)
    }

    // Where something with this level that is declared at `decl` can be used.
    func scope(_ decl: Int, _ level: AccessLevel) -> AccessScope {
        var decl = decl
        var level = level
        var scope = AccessScope(rank: 4)
        while true {
            let o = owner(decl)
            var own = AccessScope(rank: 4)
            switch level {
            case .ownType:
                own = o.isEmpty ? AccessScope(rank: 1) : AccessScope(rank: 0, type: o)
            case .ownFile, .ownModule, .ownPackage:
                own = AccessScope(rank: level.rawValue)
            case .everywhere, .overridable:
                break
            }
            if own.within(scope) {
                scope = own
            }
            guard let outer = types[o] else {
                return scope
            }
            decl = outer
            level = self.level(decl)
        }
    }

    func scopeOf(_ decl: Int) -> AccessScope {
        return scope(decl, level(decl))
    }

    // Where the type or protocol called `name` can be used, and its level.
    func typeScope(_ name: String) -> HiddenType {
        guard let at = types[name] else {
            return HiddenType(scope: AccessScope(rank: 4), level: .overridable)
        }
        return HiddenType(scope: scopeOf(at), level: level(at))
    }

    // What is wrong with the level of what is declared at `at` and names
    // something of this scope: "must be declared private".
    func must(_ at: Int, _ scope: AccessScope) -> String {
        let mark = self.mark(at)
        if mark.explicit {
            return mark.level == .ownType
                ? "cannot be declared in this context" : "cannot be declared \(mark.level.word)"
        }
        if scope.rank <= 1 && owner(at).isEmpty {
            return "must be declared private or fileprivate"
        }
        return "must be declared \(scope.word)"
    }

    func initKey(_ at: Int, _ labels: [String]) -> String {
        return "\(at)(\(labelsText(labels)))"
    }

    // The level of an initializer of the class or struct named at `owner`.
    func initLevel(_ decl: Int, _ labels: [String], _ owner: Int) -> AccessLevel {
        if decl != owner {
            return level(decl)
        }
        return implicitInits[initKey(decl, labels)] ?? .ownModule
    }

    // Checks that class `name` may inherit from `parent`.
    func checkSuperclass(_ d: TypeDecl, _ parent: String) throws {
        if let at = types[parent], level(at) != .overridable, !sameModule(at, d.nameAt) {
            throw CheckError(
                message: "cannot inherit from non-open class '\(parent)' outside of its defining module",
                at: d.superclassAt)
                .noted("declare '\(parent)' as 'open class' to allow it")
        }
    }

    // Whether the declaration at `at` can see the member at `parent`, and
    // whether that is open to it.
    func seesParent(_ parent: Int, _ at: Int) -> Bool {
        return allows(parent, level(parent), at)
    }

    func canOverride(_ parent: Int, _ at: Int) -> Bool {
        return sameModule(parent, at) || level(parent) == .overridable
    }

    // Checks that `what`, declared at `at`, which overrides the member at
    // `parent`, is visible wherever that and its class are.
    func checkOverride(_ what: String, _ parent: Int, _ at: Int) throws {
        let overridden = scopeOf(parent)
        let o = owner(at)
        if o.isEmpty {
            return
        }
        let type = typeScope(o).scope
        let needed = overridden.within(type) ? overridden : type
        if needed.within(scopeOf(at)) {
            return
        }
        let than = needed.equals(overridden) ? "the declaration it overrides" : "its enclosing type"
        throw CheckError(message: "overriding \(what) must be as accessible as \(than)", at: at)
    }

    // Where the expression being checked starts, and its name.
    var at: Int {
        return place.at
    }

    var nameAt: Int {
        return place.nameAt
    }

    // Notes the error `e`, which is about the expression being checked or
    // its name, whichever is at `at`.
    func note(_ at: Int, _ e: CheckError) {
        if !recording {
            return
        }
        var error = e
        error.at = at
        error.end = at == place.nameAt ? place.nameEnd : at == place.at ? place.end : noPlace
        found.append(error)
    }

    // The error for using the member `name`, which has this level and is
    // declared at `decl`.
    func inaccessibleMember(_ name: String, _ level: AccessLevel, _ decl: Int) -> CheckError {
        // Where it is declared, or, for `private` at the top level, not.
        let module = level == .ownType && owner(decl).isEmpty ? nil : sources.moduleAt(decl)
        return inaccessible(name, level, noPlace, module)
    }
}

func isSetter(_ sig: Sig) -> Bool {
    return sig.kind == "setter" || plain(sig.name) == subscriptSetter
}

// The name of the member that `sig` is of.
func memberShown(_ sig: Sig) -> String {
    if let l = sig.labels.first, l.hasPrefix(getterPrefix) {
        return String(l.dropFirst(getterPrefix.count))
    }
    return isSetter(sig) && sig.kind != "setter" ? "subscript" : sig.name
}

func setterError(_ name: String, _ place: Int, _ verb: String) -> CheckError {
    var what = "cannot use mutating member on immutable value"
    if verb == "assign to" {
        what = "cannot assign to property"
    } else if verb == "pass immutable" {
        what = "cannot pass immutable value as inout argument"
    }
    if plain(name) == "subscript" {
        what = verb == "assign to" ? "cannot assign through subscript" : what
        return CheckError(message: "\(what): subscript setter is inaccessible", at: place)
    }
    return CheckError(message: "\(what): '\(plain(name))' setter is inaccessible", at: place)
}

// Checks what declarations name.
struct Exposure {
    let access: AccessRules
    // The type around the declaration, and the generic parameters in scope.
    var owner = ""
    var generics: [String] = []

    // Where the type called `name` can be used, and its level, if not
    // everywhere.
    func named(_ name: String) -> HiddenType? {
        let (first, _) = splitFirstDot(name)
        if first == "Self" || generics.contains(first) {
            return nil
        }
        // Nested types are found from the inside out.
        var scope = owner
        while true {
            let full = scope.isEmpty ? name : "\(scope).\(name)"
            if access.types[full] != nil {
                let found = access.typeScope(full)
                return found.scope.rank == 4 ? nil : found
            }
            if scope.isEmpty {
                return nil
            }
            scope = splitLastDot(scope)?[0] ?? ""
        }
    }

    // The narrowest of the types `t` names, if they cannot be used
    // everywhere.
    func least(_ t: TypeRef) -> HiddenType? {
        switch t.kind {
        case .name(let n):
            return named(n)
        case .optional(let i), .array(let i), .member(let i, _):
            return least(i)
        case .tuple(_, let ts):
            return leastOf(ts)
        case .dict(let k, let v):
            return narrower(least(k), least(v))
        case .function(let ps, let r, _):
            return leastOf(ps + [r])
        case .generic(let n, let args):
            return narrower(named(n), leastOf(args))
        case .opaque(let ps), .existential(let ps):
            return leastNamed(ps)
        }
    }

    func leastOf(_ ts: [TypeRef]) -> HiddenType? {
        var out: HiddenType? = nil
        for t in ts {
            out = narrower(out, least(t))
        }
        return out
    }

    func leastNamed(_ names: [String]) -> HiddenType? {
        var out: HiddenType? = nil
        for n in names {
            out = narrower(out, named(n))
        }
        return out
    }

    // Whether what is declared at `at` can name a type of this scope.
    func canName(_ at: Int, _ scope: AccessScope) -> Bool {
        return !access.isUser(at) || access.scopeOf(at).within(scope)
    }

    // Checks that the declaration `what` can name `inner` as its `part`.
    func names(_ what: String, _ part: String, _ inner: HiddenType?, _ at: Int, end: Int = noPlace) throws {
        if let i = inner, !canName(at, i.scope) {
            throw CheckError(
                message: "\(what) \(access.must(at, i.scope)) because its \(part) uses \(article(i.level)) type",
                at: at, end: end)
        }
    }

    // Checks the constraints of a generic declaration.
    func constraints(_ what: String, _ generics: [GenericParam], _ at: Int) throws {
        var inner: HiddenType? = nil
        for g in generics {
            inner = narrower(inner, leastNamed(g.constraints))
        }
        try names("generic " + what, "generic parameter", inner, at)
    }

    mutating func typeGenerics(_ what: String, _ generics: [GenericParam], _ at: Int) throws {
        self.generics = generics.map { $0.name }
        try constraints(what, generics, at)
    }

    mutating func members(_ at: Int, _ body: TypeBody, _ elsewhere: [Int: Bool]) throws {
        for m in body.methods where m.nameAt != at && elsewhere[m.nameAt] == nil {
            // Not what the compiler wrote, nor the members of protocol
            // extensions, which are checked there.
            try signature("method", m)
        }
        for s in body.statics {
            if let t = s.type {
                try names("property", "type", least(t), s.nameAt)
            }
        }
    }

    mutating func signature(_ kind: String, _ f: FuncDecl) throws {
        var what = kind
        let property = f.kind == "getter" || f.kind == "staticGetter" || f.kind == "setter"
        if f.kind == "init" {
            what = "initializer"
        } else if isNamed(f.name, "subscript") {
            what = "subscript"
        } else if property {
            what = "property"
        }
        let outer = generics
        generics += f.generics.map { $0.name }
        defer { generics = outer }
        try constraints(what, f.generics, f.nameAt)
        let isSubscript = what == "subscript"
        let isProperty = what == "property"
        if !f.generics.isEmpty {
            what = "generic " + what
        }
        for p in f.params where !isProperty {
            try names(what, isSubscript ? "index" : "parameter", least(p.type), f.nameAt)
        }
        if let r = f.ret {
            try names(what, isProperty ? "type" : isSubscript ? "element type" : "result", least(r), f.nameAt)
        }
    }
}

extension Checker {
    // Checks what declarations name, after extensions were merged into
    // their types.
    func checkExposure(_ items: [Item]) throws {
        // Everything is internal.
        var plainProgram = true
        for (_, m) in access.marks where m.level != .ownModule || m.set != m.level {
            plainProgram = false
        }
        if plainProgram {
            return
        }
        let a = access
        var extended: [Int: Bool] = [:]
        for (_, ms) in protoMembers {
            for m in ms {
                extended[m.nameAt] = true
            }
        }
        for item in items where a.isUser(itemPlace(item)) {
            var d = Exposure(access: a)
            switch item {
            case .typeDecl(let t):
                let at = t.nameAt
                if isStandIn(t.name) {
                    continue
                }
                if let s = t.superclass {
                    let parent = a.typeScope(s)
                    if !d.canName(at, parent.scope) {
                        throw CheckError(
                            message:
                            "class \(a.must(at, parent.scope)) because its superclass is \(parent.level.word)", at: at)
                    }
                    if a.level(at) == .overridable && parent.level != .overridable {
                        throw CheckError(message: "superclass '\(s)' of open class must be open", at: t.superclassAt)
                    }
                }
                try d.typeGenerics(t.kind, t.generics, at)
                d.owner = t.name
                try d.members(at, t.body, extended)
                for f in t.body.fields {
                    if let ft = f.type {
                        try d.names("property", "type", d.least(ft), f.at, end: f.end)
                    }
                }
                try checkWitnesses(at, t.name, t.conforms, t.conformsAt, t.body)
            case .enumDecl(let e):
                try d.typeGenerics("enum", e.generics, e.nameAt)
                d.owner = e.name
                try d.members(e.nameAt, e.body, extended)
                let level = lower(higher(a.level(e.nameAt), .ownModule), .everywhere)
                for c in e.body.cases {
                    for t in c.payload {
                        if let i = d.least(t), !d.canName(e.nameAt, i.scope) {
                            throw CheckError(
                                message: "enum case in \(article(level)) enum uses \(article(i.level)) type", at: c.at)
                        }
                    }
                }
                try checkWitnesses(e.nameAt, e.name, e.conforms, e.conformsAt, e.body)
            case .typeAlias(let name, let t, let at):
                d.owner = splitLastDot(name)?[0] ?? ""
                try d.names("type alias", "underlying type", d.least(t), at)
            case .function(let f):
                try d.signature("function", f)
            case .statement(let s):
                if case .varDecl(let mutable, _, let type, _) = s.kind, let t = type {
                    try d.names(mutable ? "variable" : "constant", "type", d.least(t), s.namesAt[0])
                }
            case .protocolDecl, .extensionDecl:
                break
            }
        }
        for name in protocolOrder {
            let p = protocols[name]!
            if !a.isUser(p.nameAt) {
                continue
            }
            var d = Exposure(access: a, owner: name, generics: p.assoc.map { $0.name })
            for k in 0..<p.parents.count {
                let parent = a.typeScope(p.parents[k])
                if d.canName(p.nameAt, parent.scope) {
                    continue
                }
                let mark = a.mark(p.nameAt)
                var message = "\(mark.level.word) protocol cannot refine \(article(parent.level)) protocol"
                if !mark.explicit {
                    message =
                        "protocol \(a.must(p.nameAt, parent.scope)) because it refines \(article(parent.level)) protocol"
                }
                throw CheckError(message: message, at: placeAt(p.parentsAt, k))
            }
            for f in p.funcs + (protoMembers[name] ?? []) {
                try d.signature("method", f)
            }
            for x in p.props {
                try d.names("property", "type", d.least(x.type), x.at)
            }
        }
    }

    // Checks that what a type implements of protocols can be used wherever
    // the type and the protocol can.
    func checkWitnesses(_ at: Int, _ name: String, _ conforms: [String], _ places: [Int], _ body: TypeBody) throws {
        let a = access
        let own = a.typeScope(name).scope
        for p in protocolClosure(conforms) {
            let proto = a.typeScope(p)
            let needed = proto.scope.within(own) ? proto.scope : own
            var why = "as accessible as its enclosing type because it matches a requirement in protocol '\(p)'"
            if needed.equals(proto.scope) {
                why =
                    "declared \(needed.word) because it matches a requirement in \(lower(proto.level, .everywhere).word) protocol '\(p)'"
            }
            for m in body.methods where m.nameAt != at && !needed.within(a.scopeOf(m.nameAt)) {
                if !requires(p, m.kind, m.name, paramLabels(m)) {
                    continue
                }
                var what = "method '\(m.name)'"
                if isNamed(m.name, "subscript") {
                    what = "subscript"
                } else if m.kind == "getter" || m.kind == "staticGetter" {
                    what = "property '\(m.name)'"
                } else if m.kind == "init" || isNamed(m.name, failableName) {
                    what = "initializer 'init(\(labelsText(paramLabels(m))))'"
                }
                throw CheckError(message: "\(what) must be \(why)", at: m.nameAt)
            }
            for m in body.methods where m.kind == "setter" && !isNamed(m.name, "subscript") {
                if requiresSetter(p, m.name) && !needed.within(a.scope(m.nameAt, a.mark(m.nameAt).set)) {
                    throw CheckError(message: "setter for property '\(m.name)' must be \(why)", at: m.nameAt)
                }
            }
            var stored: [(String, Int, Int, String)] = body.fields.map { ($0.name, $0.at, $0.end, "getter") }
            stored += body.statics.map { ($0.name, $0.nameAt, noPlace, "staticGetter") }
            for (f, place, end, kind) in stored {
                // The compiler's `allCases` is where the protocol is named.
                if places.contains(place) || !requires(p, kind, f, []) {
                    continue
                }
                if !needed.within(a.scopeOf(place)) {
                    throw CheckError(message: "property '\(f)' must be \(why)", at: place, end: end)
                }
                if requiresSetter(p, f) && !needed.within(a.scope(place, a.mark(place).set)) {
                    throw CheckError(message: "setter for property '\(f)' must be \(why)", at: place, end: end)
                }
            }
        }
    }

    func requiresSetter(_ p: String, _ name: String) -> Bool {
        for x in protocols[p]?.props ?? [] where x.name == name && x.settable {
            return true
        }
        return false
    }

    // Whether protocol `p` itself requires this member.
    func requires(_ p: String, _ kind: String, _ name: String, _ labels: [String]) -> Bool {
        guard let d = protocols[p] else {
            switch (p, kind, name) {
            case ("Equatable", "static", "=="), ("CustomStringConvertible", "getter", "description"),
                    ("CaseIterable", "staticGetter", "allCases"):
                return true
            case ("Comparable", "static", _):
                return ["<", "<=", ">", ">="].contains(name)
            case ("Sequence", "normal", "makeIterator"), ("IteratorProtocol", "normal", "next"):
                return labels.isEmpty
            case ("Hashable", "normal", "hash"):
                return labels.count == 1
            default:
                return false
            }
        }
        if (kind == "getter" || kind == "staticGetter" || kind == "setter") && name != "subscript" {
            for x in d.props where x.name == name && x.isStatic == (kind == "staticGetter") {
                return true
            }
            return false
        }
        for f in d.funcs where f.kind == kind && f.name == name && paramLabels(f) == labels {
            return true
        }
        return false
    }

    // Whether the member is one that code at `at` can use because a
    // protocol it sees requires it, whatever its own level: code that knows
    // only the protocol (`some P`, a generic parameter) uses it too.
    func isRequired(_ type: String, _ kind: String, _ name: String, _ labels: [String], _ at: Int) -> Bool {
        var c: String? = type
        while let x = c {
            for p in conformances[x] ?? [] {
                var visible = true
                if let decl = access.types[p] {
                    visible = access.allows(decl, access.level(decl), at)
                }
                if visible && requires(p, kind, name, labels) {
                    return true
                }
            }
            c = structs[x]?.superclass
        }
        return false
    }

    // Why the member `sig` cannot be used at `at`, if it cannot: its level.
    func hiddenMember(_ sig: Sig, _ at: Int) -> AccessLevel? {
        // Most programs are one module, and use no levels.
        if !access.checks || !access.isUser(sig.decl) {
            return nil
        }
        var level = access.level(sig.decl)
        if sig.kind == "init" {
            level = access.initLevel(sig.decl, sig.labels, typePlaces[sig.owner] ?? noPlace)
        } else if isSetter(sig) {
            level = access.mark(sig.decl).set
        }
        guard let hidden = access.hidden(sig.decl, level, at) else {
            return nil
        }
        if !isSetter(sig) && isRequired(sig.owner, sig.kind, sig.name, sig.labels, at) {
            return nil
        }
        return hidden
    }

    // Notes the use of the member `sig` in the expression being checked, at
    // its name, or at `at`.
    func use(_ sig: Sig, _ at: Int? = nil) {
        if !sig.symbol.isEmpty {
            unneeded.used[sig.symbol] = true
        }
        if !access.recording {
            return
        }
        let place = at ?? access.nameAt
        choice.note(sig.name, place, sig.decl)
        if !access.checks {
            return
        }
        guard let level = hiddenMember(sig, place) else {
            return
        }
        if sig.kind == "init" {
            useInit(sig.owner, sig.decl, level, nil, place)
        } else if isSetter(sig) {
            access.note(place, setterError(memberShown(sig), place, "assign to"))
        } else {
            access.note(place, access.inaccessibleMember(memberShown(sig), level, sig.decl))
        }
    }

    // Notes the use of an initializer of `type`, which is declared at
    // `decl`, or, if it is the memberwise one, made less visible by the
    // property `field`.
    func useInit(_ type: String, _ decl: Int, _ level: AccessLevel, _ field: String?, _ at: Int) {
        let base = genericBase(type)
        let name = splitLastDot(base)?[1] ?? base
        let module = access.sources.moduleAt(decl)
        var note =
            "module '\(module)' declares no 'public init' for '\(name)': the initializer the compiler writes is internal"
        if let f = field {
            note = "the initializer the compiler writes for '\(name)' is \(level.word) because '\(f)' is"
        } else if level.isBelow(.ownModule) {
            note = "it is declared '\(level.word)'"
        } else if decl != typePlaces[type] {
            note = "it is declared in module '\(module)' without 'public'"
        }
        access.note(
            at,
            CheckError(message: "'\(name)' initializer is inaccessible due to '\(level.word)' protection level").noted(note))
    }

    // The same for the stored property `name` of `type`.
    func useStored(_ type: String, _ kind: String, _ name: String, _ at: Int) {
        if !access.checks || !access.recording {
            return
        }
        if let decl = fieldDecl(type, name), let level = access.hidden(decl, access.level(decl), at),
            !isRequired(type, kind, name, [], at)
        {
            access.note(at, access.inaccessibleMember(name, level, decl))
        }
    }

    // The same for the memberwise initializer of the struct `type`, which
    // is given (or has to be given) the properties `set`.
    func useMemberwise(_ type: String, _ labels: [String], _ set: [String]) {
        if !access.checks || !access.recording {
            return
        }
        let at = access.nameAt
        if let level = access.hidden(typePlaces[type] ?? noPlace, .ownModule, at),
            !isRequired(type, "init", "init", labels, at)
        {
            useInit(type, typePlaces[type] ?? noPlace, level, nil, at)
        }
        // One that sets a private property is as private.
        var decl = noPlace
        var field = ""
        for f in set {
            if let d = fieldDecl(type, f), access.level(d).isBelow(.ownModule),
                decl == noPlace || access.level(d).isBelow(access.level(decl))
            {
                decl = d
                field = f
            }
        }
        if decl != noPlace && access.hides(decl, access.level(decl), at) {
            useInit(type, typePlaces[type] ?? noPlace, access.level(decl), field, at)
        }
    }

    // Where the stored property `field` of `type` is declared.
    func fieldDecl(_ type: String, _ field: String) -> Int? {
        var c: String? = type
        while let x = c {
            if let at = access.fields["\(genericBase(x)) \(field)"] {
                return at
            }
            c = structs[x]?.superclass
        }
        return nil
    }

    // The error for changing (`verb`, see `checkAssignable`) the stored
    // property `field` of `type` where only its value can be read.
    func checkSetter(_ type: String, _ field: String, _ verb: String, _ place: Int) throws {
        if !access.checks {
            return
        }
        guard let decl = fieldDecl(type, field) else {
            return
        }
        let mark = access.mark(decl)
        let at = place == namePlace ? access.nameAt : access.at
        // What cannot even be read is reported at the end.
        if access.allows(decl, mark.level, at) && !access.allows(decl, mark.set, at) {
            let error = setterError(field, place, verb)
            if type == globalsEnum && verb == "assign to" {
                throw CheckError(message: "cannot assign to value: '\(field)' setter is inaccessible", at: place)
            }
            throw error
        }
    }

    // Reports the first use of a member that is not accessible, or property
    // that is declared without a type and exposes it.
    func checkUses(_ items: [Item]) throws {
        var all: [CheckError] = []
        if !access.marks.isEmpty {
            for item in items {
                switch item {
                case .typeDecl(let d) where d.generics.isEmpty:
                    for f in d.body.fields where f.type == nil {
                        if let t = fieldNamed(structs[d.name]!, f.name)?.ty {
                            inferred("property", f.at, end: f.end, t, &all)
                        }
                    }
                    inferredStatics(d.name, d.body.statics, &all)
                case .enumDecl(let d) where d.generics.isEmpty:
                    inferredStatics(d.name, d.body.statics, &all)
                case .statement(let s):
                    if case .varDecl(let mutable, let n, nil, _) = s.kind, let v = scopes[0][n] {
                        inferred(mutable ? "variable" : "constant", s.namesAt[0], v.ty, &all)
                    }
                default:
                    break
                }
            }
        }
        all += access.found
        access.recording = false
        guard var first = all.first else {
            return
        }
        for u in all where u.at < first.at {
            first = u
        }
        throw first
    }

    func inferredStatics(_ type: String, _ statics: [StaticDecl], _ out: inout [CheckError]) {
        for s in statics where s.type == nil {
            if let v = structs[type]!.statics[s.name] {
                let what = type != globalsEnum ? "property" : s.mutable ? "variable" : "constant"
                inferred(what, s.nameAt, v.ty, &out)
            }
        }
    }

    // `public let x = Hidden()`.
    func inferred(_ what: String, _ at: Int, end: Int = noPlace, _ t: Ty, _ out: inout [CheckError]) {
        if access.isUser(at), let h = hiddenType(t), h.scope.rank < 4, !access.scopeOf(at).within(h.scope) {
            let message =
                "\(what) \(access.must(at, h.scope)) because its type '\(display(t))' uses \(article(h.level)) type"
            out.append(CheckError(message: message, at: at, end: end))
        }
    }

    // The type arguments of the instance `n`, without the types nested in it.
    func typeArguments(_ n: String) -> [Ty] {
        var out: [Ty] = []
        let around = n.hasSuffix(">") ? n : splitLastDot(n)?[0] ?? n
        for (_, arg) in typeMembers[n]?.params ?? [:] {
            if case .named(let inner) = arg, inner == n || inner.hasPrefix(n + ".") || inner.hasPrefix(around + ".") {
                continue
            }
            out.append(arg)
        }
        return out
    }

    // The narrowest of the types in `t`.
    func hiddenType(_ t: Ty) -> HiddenType? {
        var out: HiddenType? = nil
        var left = [t]
        // A type and one nested in it name each other.
        var seen: Set<String> = []
        while let t = left.popLast() {
            switch t {
            case .named(let n):
                if seen.contains(n) {
                    continue
                }
                seen.insert(n)
                out = narrower(out, access.typeScope(genericBase(n)))
                if n != genericBase(n) {
                    left += typeArguments(n)
                }
            case .optional(let i), .array(let i):
                left.append(i)
            case .dict(let k, let v):
                left += [k, v]
            case .tuple(_, let ts):
                left += ts
            case .function(let ps, let r, _):
                left += ps + [r]
            case .existential(let ps):
                for p in ps {
                    out = narrower(out, access.typeScope(p))
                }
            default:
                break
            }
        }
        return out
    }

    // Reports a function that is private to a file and declared once more,
    // with the same types, where the file sees it.
    func checkRedeclared() throws {
        for f in funcs where isPrivateName(f.name) {
            for s in funcs
            where !isPrivateName(s.name) && plain(s.name) == plain(f.name) && s.labels == f.labels
                && sameTypes(s.params, f.params) && access.sameModule(s.decl, f.decl)
            {
                throw CheckError(
                    message: "invalid redeclaration of '\(redeclaredName(f.name, f.labels))'", at: max(s.decl, f.decl))
            }
        }
    }

    func isPrivateName(_ name: String) -> Bool {
        if let mark = splitMark(name) {
            return mark.1.hasPrefix(privateTag)
        }
        return false
    }

    // The names of the functions that `name` stands for.
    func functionNames(_ name: String) -> [String] {
        if let set = access.overloads[name] {
            return set.map { $0.name }
        }
        return [name]
    }

    // The nearest of several candidates for the name `name`: a module's own
    // functions hide others with the same types.
    func nearest(_ name: String, _ all: [Sig]) -> [Sig] {
        guard let set = access.overloads[name] else {
            return all
        }
        var out: [Sig] = []
        var best = 3
        for s in all {
            for o in set where o.name == s.name && o.distance <= best {
                if o.distance < best {
                    out = []
                    best = o.distance
                }
                out.append(s)
            }
        }
        return out
    }
}
