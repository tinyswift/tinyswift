// Checks generic code on its own, as src/sema/standins.rs does, not only
// the instances that a program makes: a second pass over a program that
// passed the first uses each generic declaration with stand-ins for its
// parameters, made-up types that have what the parameters' constraints
// promise and nothing else.
//
// Stand-ins are ordinary declarations added to the program,
// `struct T: P { ... }` with a trap in every member. Where none can be made
// (numbers), a type that meets the constraints takes its place. Nothing of
// this pass is compiled, and what it finds "not supported yet" is no error.

// What follows the mark in the names of stand-ins. (Like `privateTag`, no
// module's name.)
let standInTag = "0s"

// Whether `name` is that of a stand-in.
func isStandIn(_ name: String) -> Bool {
    guard isMarked(name), let parts = splitMark(name) else {
        return false
    }
    return parts.1.hasPrefix(standInTag)
}

// A generic method of a type, by where it is named.
struct MethodUse {
    let owner: TypeRef
    let at: Int
    let types: Chosen
    let settles: [Int: Bool]
}

// How to use what is generic with stand-ins.
struct StandInUses {
    // Generic functions, by where they are named. Each use says where the
    // functions are named whose constraints it has just as they are: what
    // the names in these refer to does not change with the types.
    var functions: [(Int, Chosen, [Int: Bool])] = []
    // Instances of generic types.
    var types: [(TypeRef, [Int: Bool])] = []
    var methods: [MethodUse] = []
    // Stand-ins that have members from protocols' extensions.
    var given: [String: [Int: Bool]] = [:]
}

// A type parameter, and what is known about it.
struct Subject {
    let name: String
    let shown: String
    let at: Int
    var protocols: [String]
    var requirements: [AssocReq]
    var noncopyable = false
}

func genericRef(_ name: String, _ args: [TypeRef], _ at: Int) -> TypeRef {
    var t = TypeRef.generic(name, args)
    if name == "Array" {
        t = .array(args[0])
    } else if name == "Optional" {
        t = .optional(args[0])
    } else if name == "Dictionary" {
        t = .dict(args[0], args[1])
    }
    return t.placed(at, end: noPlace)
}

// `{ fatalError(); fatalError() }`: one alone would be the result.
func trapBody(_ at: Int) -> [Stmt] {
    let call = Stmt.expr(Expr.call(.name("fatalError"), []).placed(at, end: noPlace)).placed(at, end: noPlace)
    return [call, call]
}

func standInMember(_ kind: String, _ name: String, _ params: [FuncParam], _ ret: TypeRef?, _ at: Int) -> FuncDecl {
    var m = FuncDecl(
        kind: kind, name: name, generics: [], params: params, isAsync: false, throwing: false, throwsType: nil,
        ret: ret, body: trapBody(at), at: at, nameAt: at, endAt: at)
    m.isMutating = kind == "setter"
    return m
}

func standInParameter(_ name: String, _ type: TypeRef, _ at: Int) -> FuncParam {
    return FuncParam(label: nil, name: name, type: type, defaultValue: nil, isInout: false, convention: "", at: at)
}

// Whether the name `n` (or `n.Item`) is in `t`.
func mentions(_ t: TypeRef, _ n: String) -> Bool {
    var word = ""
    for c in writtenText(t) {
        if isNameCharacter(c) || c == renameMark {
            word.append(c)
            continue
        }
        if word == n {
            return true
        }
        word = ""
    }
    return word == n
}

// The types in the signature of `f`.
func signatureTypes(_ f: FuncDecl) -> [TypeRef] {
    var types = f.params.map { $0.type }
    if let r = f.ret {
        types.append(r)
    }
    return types
}

// The same for the same requirements.
func requirementsKey(_ all: [TypeRequirement]) -> String {
    var texts: [String] = []
    for text in requirementTexts(all) where !texts.contains(text) {
        texts.append(text)
    }
    return texts.sorted().joined(separator: "\n")
}

// The different sets of requirements among `all`.
func distinctSets(_ all: [[TypeRequirement]]) -> [[TypeRequirement]] {
    var seen: [String: Bool] = [:]
    var out: [[TypeRequirement]] = []
    for set in all {
        let key = requirementsKey(set)
        if seen[key] == nil {
            seen[key] = true
            out.append(set)
        }
    }
    return out
}

// A number type that conforms to `protocols`, if one of these is only for
// numbers.
func numberFor(_ protocols: [String]) -> String? {
    if !protocols.contains(where: { numberProtocols.contains($0) }) {
        return nil
    }
    if protocols.contains("FloatingPoint") || protocols.contains("BinaryFloatingPoint") {
        return "Double"
    }
    return protocols.contains("UnsignedInteger") ? "UInt" : "Int"
}

// What `r` says about the associated types of the associated type `a`.
func within(_ r: AssocReq, _ a: String) -> AssocReq? {
    switch r {
    case .conforms(let path, let at, let ps):
        let (first, rest) = memberPath(path)
        return first == a && !rest.isEmpty ? .conforms(rest, at, ps) : nil
    case .same(let path, let at, let t):
        let (first, rest) = memberPath(path)
        return first == a && !rest.isEmpty ? .same(rest, at, t) : nil
    case .inherits(let path, let at, let t):
        let (first, rest) = memberPath(path)
        return path == a ? .inherits("", at, t) : first == a && !rest.isEmpty ? .inherits(rest, at, t) : nil
    }
}

// The same, with `types` for the names in a class that `a` inherits from,
// which can mention other associated types.
func within(_ r: AssocReq, _ a: String, _ types: Chosen) -> AssocReq? {
    let r = within(r, a)
    if case .inherits(let path, let at, let t)? = r {
        return .inherits(path, at, replacedNames(t, types))
    }
    return r
}

// `r`, which is about a sequence, with `Element` for `Iterator.Element`.
func withoutIterator(_ r: AssocReq) -> AssocReq {
    func plain(_ path: String) -> String {
        return path == "Iterator.Element" || path.hasPrefix("Iterator.Element.") ? String(path.dropFirst(9)) : path
    }
    switch r {
    case .conforms(let path, let at, let ps):
        return .conforms(plain(path), at, ps)
    case .same(let path, let at, let t):
        return .same(plain(path), at, t)
    case .inherits(let path, let at, let t):
        return .inherits(plain(path), at, t)
    }
}

// `Item` for `Self.Item`.
func withoutSelf(_ path: String) -> String {
    return path.hasPrefix("Self.") ? String(path.dropFirst(5)) : path
}

// What subclasses of a class have: the protocols it conforms to, and the
// names of its members.
struct Inherited {
    var superclass: String? = nil
    var conforms: [String] = []
    var members: [String] = []
}

struct StandInMaker {
    // Classes that others can inherit from.
    var classes: [String: Inherited] = [:]
    var protocols: [String: ProtocolDecl] = [:]
    // The parameters of generic types.
    var generics: [String: [GenericParam]] = [:]
    var items: [Item] = []
    // Aliases for what associated types are said to be equal to: these may
    // use all other stand-ins.
    var equal: [Item] = []
    var count = 0
    // How many are numbers, which have more than is known.
    var numbers = 0
    var finalClasses: [String] = []
    var uses = StandInUses()

    // `names` and all they inherit from.
    func closure(_ names: [String]) -> [String] {
        var out: [String] = []
        var stack: [String] = names.reversed()
        while let p = stack.popLast() {
            if !out.contains(p) {
                stack += protocols[p]?.parents ?? []
                // The class that conforming types inherit from.
                if let d = protocols[p], let (_, name) = boundClass(d) {
                    stack.append(name)
                }
                out.append(p)
            }
        }
        return out
    }

    // Whether a type can be made that conforms to `p`.
    func knows(_ p: String) -> Bool {
        let builtin = [
            "Equatable", "Hashable", "Comparable", "CustomStringConvertible", "Sequence", "IteratorProtocol",
            "Sendable", "BitwiseCopyable", "Error", "AnyObject",
        ]
        return protocols[p] != nil || classes[p] != nil || builtin.contains(p)
    }

    func inherited(_ name: String?) -> Inherited {
        var all = Inherited()
        var next = name
        while let n = next, let c = classes[n] {
            all.conforms += c.conforms
            all.members += c.members
            next = c.superclass
        }
        return all
    }

    // A type for the parameter `s`; `nil` if none can be made. `map`: the
    // types for the other ones. `outer`: the stand-ins this is an
    // associated type of, with their protocols.
    mutating func make(_ s: Subject, _ map: Chosen, _ outer: [([String], TypeRef)]) -> TypeRef? {
        // `T: SomeClass`: a class that inherits from it.
        var parent = closure(s.protocols).first { classes[$0] != nil }
        var parentArgs: [TypeRef] = []
        for r in s.requirements {
            if case .inherits("", _, let t) = r, case .generic(let name, let args) = t.kind {
                if parent != nil || classes[name] == nil {
                    return nil
                }
                parent = name
                parentArgs = args
            }
        }
        let inherited = inherited(parent)
        let met = closure(inherited.conforms)
        let all = closure(s.protocols).filter { !met.contains($0) }
        let at = s.at
        if let number = numberFor(all) {
            numbers += 1
            let user = all.contains { protocols[$0] != nil }
            return user || !s.requirements.isEmpty ? nil : TypeRef.name(number).placed(at, end: noPlace)
        }
        let sorted = all.sorted()
        // `associatedtype Next: P` in `P`: the same type again.
        if s.requirements.isEmpty && !sorted.isEmpty {
            for (names, t) in outer where names == sorted {
                return t
            }
        }
        if outer.count > 4 || !all.allSatisfy({ knows($0) }) || (s.noncopyable && !all.isEmpty) {
            return nil
        }
        if all.filter({ classes[$0] != nil }).count > 1 {
            return nil
        }
        let isClass = all.contains("AnyObject") || parent != nil
        if isClass && ["Equatable", "Hashable", "Comparable", "BitwiseCopyable"].contains(where: { all.contains($0) }) {
            return nil
        }
        count += 1
        let name = "\(plainMessage(s.shown))\(renameMark)\(standInTag)\(count)"
        let me = TypeRef.name(name).placed(at, end: noPlace)
        guard let requirements = allRequirements(s, name, all),
            associate(s, name, all, map, outer + [(sorted, me)], requirements)
        else {
            return nil
        }
        guard let methods = members(s, name, all, isClass, requirements) else {
            return nil
        }
        var conforms: [String] = []
        for p in s.protocols where p != "AnyObject" && p != parent && !met.contains(p) && !conforms.contains(p) {
            conforms.append(p)
        }
        if isClass {
            finalClasses.append(name)
        }
        var body = TypeBody()
        // A property without a value: nothing can make one.
        if parent == nil {
            body.fields = [
                Field(
                    mutable: false, ownership: "", name: "$opaque", type: .name("Int"), defaultValue: nil, at: at,
                    nameAt: at)
            ]
        }
        body.methods = methods.filter { !inherited.members.contains($0.name) && (parent == nil || $0.kind != "init") }
        var decl = TypeDecl(
            kind: isClass ? "class" : "struct", name: name, generics: [], superclass: parent, conforms: conforms,
            noncopyable: s.noncopyable, body: body, nameAt: at, superclassAt: at, superclassEnd: at, conformsAt: conforms.map { _ in at })
        decl.superclassArgs = parentArgs.map { replacedNames($0, map + [(s.name, me)]) }
        items.append(.typeDecl(decl))
        return me
    }

    // What is said about the associated types of the stand-in `name` for `s`,
    // by the protocols `all`, too; `nil` if that is too much.
    func allRequirements(_ s: Subject, _ name: String, _ all: [String]) -> [AssocReq]? {
        var names: Chosen = [("Self", TypeRef.name(name).placed(s.at, end: noPlace))]
        for p in all {
            for a in protocols[p]?.assoc ?? [] {
                names.append((a.name, TypeRef.name("\(name).\(a.name)").placed(s.at, end: noPlace)))
            }
        }
        var out = s.requirements
        if all.contains("Sequence") && !names.contains(where: { $0.0 == "Iterator" }) {
            // `S.Iterator.Element` is `S.Element`.
            out = out.map { withoutIterator($0) }
        }
        for p in all {
            for r in protocols[p]?.wheres ?? [] {
                let path = withoutSelf(r.subject)
                if path == "Self" {
                    return nil
                }
                if let t = r.same {
                    out.append(.same(path, r.at, replacedNames(t, names)))
                } else if let t = r.base {
                    out.append(.inherits(path, r.at, replacedNames(t, names)))
                } else {
                    out.append(.conforms(path, r.at, r.protocols))
                }
            }
        }
        for r in out {
            guard case .same(let m, let at, let t) = r else {
                continue
            }
            if m.isEmpty {
                return nil
            }
            // (What the library says of `Collection.SubSequence`.)
            if at == noPlace && m.contains(".") {
                continue
            }
            // `A == B` where `B` is the same as something, too.
            if let to = ownMember(t, name) {
                let first = memberPath(to).0
                for q in out {
                    if case .same(let n, _, _) = q, memberPath(n).0 == first {
                        return nil
                    }
                }
                if m.contains(".") {
                    return nil
                }
            }
        }
        return out
    }

    // `Item` if `t` is `name.Item`.
    func ownMember(_ t: TypeRef, _ name: String) -> String? {
        if case .name(let n) = t.kind, n.hasPrefix(name + ".") {
            return String(n.dropFirst(name.count + 1))
        }
        return nil
    }

    // Declares the associated types of the stand-in `name` for `s`, which
    // conforms to `all`. `false` if one cannot be made.
    mutating func associate(
        _ s: Subject, _ name: String, _ all: [String], _ map: Chosen, _ around: [([String], TypeRef)],
        _ requirements: [AssocReq]
    ) -> Bool {
        let types = map + [(s.name, TypeRef.name(name).placed(s.at, end: noPlace))]
        var names: [String] = []
        var wanted: [String: [String]] = [:]
        func add(_ member: String, _ more: [String]) {
            if wanted[member] == nil {
                names.append(member)
                wanted[member] = []
            }
            for p in more where !wanted[member]!.contains(p) {
                wanted[member, default: []].append(p)
            }
        }
        for p in all {
            for a in protocols[p]?.assoc ?? [] {
                add(a.name, a.constraints)
            }
        }
        if all.contains("Sequence") || all.contains("IteratorProtocol") {
            add("Element", [])
        }
        for r in requirements {
            if case .conforms(let m, _, let more) = r {
                let (first, rest) = memberPath(m)
                add(first, rest.isEmpty ? more : [])
            }
            if case .inherits(let m, _, _) = r, !m.isEmpty {
                add(memberPath(m).0, [])
            }
        }
        for r in requirements {
            if case .same(let m, _, let t) = r, let to = ownMember(t, name), wanted[to] != nil, let more = wanted[m] {
                add(to, more)
            }
        }
        let saysSame = requirements.contains { r in
            if case .same = r {
                return true
            }
            return false
        }
        for member in names {
            let protos = wanted[member]!
            // (What is equal to it would have to be that class.)
            let inherits = requirements.contains { r in
                if case .inherits(member, _, _) = r {
                    return true
                }
                return false
            }
            if saysSame && (inherits || protos.contains(where: { classes[$0] != nil })) {
                return false
            }
            if !protos.allSatisfy({ knows($0) || numberProtocols.contains($0) }) {
                return false
            }
            var same: TypeRef? = nil
            for r in requirements {
                if case .same(let m, _, let t) = r, m == member, same == nil {
                    same = replacedNames(t, types)
                }
            }
            if let t = same {
                equal.append(.typeAlias("\(name).\(member)", t, s.at))
                continue
            }
            let subject = Subject(
                name: "\(s.shown).\(member)", shown: "\(s.shown).\(member)", at: s.at, protocols: protos,
                requirements: requirements.compactMap { within($0, member, types) })
            guard let t = make(subject, map, around) else {
                return false
            }
            items.append(.typeAlias("\(name).\(member)", t, s.at))
        }
        return true
    }

    // The members that the protocols `all` require of the stand-in `name`
    // for `s`; `nil` if they cannot be made.
    mutating func members(
        _ s: Subject, _ name: String, _ all: [String], _ isClass: Bool, _ requirements: [AssocReq]
    ) -> [FuncDecl]? {
        let at = s.at
        let me = TypeRef.name(name).placed(at, end: noPlace)
        var methods: [FuncDecl] = []
        func has(_ kind: String, _ name: String) -> Bool {
            return methods.contains { $0.kind == kind && $0.name == name }
        }
        // (Types that are the same are, whatever they are called.)
        var equal: Chosen = []
        for r in requirements {
            if case .same(let m, _, let t) = r {
                equal.append((m, t))
            }
        }
        func plain(_ f: FuncDecl) -> FuncDecl {
            var out = f
            for k in 0..<f.params.count {
                out.params[k].type = replacedNames(f.params[k].type, equal)
            }
            out.ret = f.ret.map { replacedNames($0, equal) }
            return out
        }
        for p in all {
            guard let d = protocols[p] else {
                continue
            }
            for f in d.funcs where !methods.contains(where: { sameMember(plain($0), plain(f)) && sameResult(plain($0), plain(f)) }) {
                var m = f
                m.isMutating = f.isMutating && !isClass
                m.body = trapBody(f.nameAt)
                methods.append(m)
            }
            for p in d.props {
                if p.isStatic && p.settable {
                    return nil
                }
                let kind = p.isStatic ? "staticGetter" : "getter"
                if !has(kind, p.name) {
                    methods.append(standInMember(kind, p.name, [], p.type, p.at))
                }
                if p.settable && !has("setter", p.name) {
                    var setter = standInMember("setter", p.name, [standInParameter("newValue", p.type, p.at)], nil, p.at)
                    setter.isMutating = !p.setsElsewhere
                    methods.append(setter)
                }
            }
        }
        if all.contains("Comparable") && !has("static", "<") {
            let params = [standInParameter("a", me, at), standInParameter("b", me, at)]
            methods.append(standInMember("static", "<", params, .name("Bool"), at))
        }
        if all.contains("CustomStringConvertible") && !has("getter", "description") {
            methods.append(standInMember("getter", "description", [], .name("String"), at))
        }
        let element = TypeRef.name("\(name).Element").placed(at, end: noPlace)
        if all.contains("IteratorProtocol") && !has("normal", "next") {
            var next = standInMember("normal", "next", [], .optional(element), at)
            next.isMutating = true
            methods.append(next)
        }
        if all.contains("Sequence") {
            let iterator = Subject(
                name: "\(s.shown).Iterator", shown: "\(s.shown).Iterator", at: at, protocols: ["IteratorProtocol"],
                requirements: [.same("Element", at, element)])
            guard let t = make(iterator, [], []) else {
                return nil
            }
            if !has("normal", "makeIterator") {
                methods.append(standInMember("normal", "makeIterator", [], t, at))
            }
        }
        if isClass || s.noncopyable {
            methods.append(standInMember("init", "init", [standInParameter("$opaque", .name("Int"), at)], nil, at))
        }
        return methods
    }

    // The protocols that `member` of `s` is known to conform to.
    func memberProtocols(_ s: Subject, _ member: String) -> [String] {
        var all: [String] = []
        for p in closure(s.protocols) {
            for a in protocols[p]?.assoc ?? [] where a.name == member {
                all += a.constraints
            }
            for r in protocols[p]?.wheres ?? [] where withoutSelf(r.subject) == member {
                all += r.protocols
            }
        }
        for r in s.requirements {
            if case .conforms(let m, _, let protos) = r, m == member {
                all += protos
            }
        }
        return all
    }

    // Adds `proto` to what is known about `path` (`T` or `T.Item`). Whether
    // that is new; `nil` if `path` is about none of `subjects`.
    func add(_ subjects: inout [Subject], _ path: String, _ proto: String) -> Bool? {
        let (first, member) = memberPath(path)
        guard let k = subjects.firstIndex(where: { $0.name == first }) else {
            return nil
        }
        if member.isEmpty {
            if closure(subjects[k].protocols).contains(proto) {
                return false
            }
            subjects[k].protocols.append(proto)
        } else {
            if memberProtocols(subjects[k], member).contains(proto) {
                return false
            }
            subjects[k].requirements.append(.conforms(member, subjects[k].at, [proto]))
        }
        return true
    }

    // Requirements that follow from others: types that are the same conform
    // to the same protocols, and what is written in a signature must make
    // sense (`Set<T>` needs a hashable `T`). `false` if types from outside
    // are concerned.
    func infer(_ subjects: inout [Subject], _ types: [TypeRef]) -> Bool {
        var needs: [(String, String)] = []
        for t in types {
            typeNeeds(t, &needs)
        }
        for (path, proto) in needs {
            _ = add(&subjects, path, proto)
        }
        var changed = true
        while changed {
            changed = false
            for k in 0..<subjects.count {
                var pairs: [(String, String)] = []
                for r in subjects[k].requirements {
                    if case .same(let m, _, let t) = r, case .name(let n) = t.kind {
                        pairs.append(("\(subjects[k].name).\(m)", n))
                        pairs.append((n, "\(subjects[k].name).\(m)"))
                    }
                }
                for (from, to) in pairs {
                    let (first, member) = memberPath(from)
                    guard let s = subjects.first(where: { $0.name == first }) else {
                        continue
                    }
                    for p in member.isEmpty ? s.protocols : memberProtocols(s, member) {
                        if let new = add(&subjects, to, p) {
                            changed = changed || new
                        } else if to.contains(".") {
                            // A type parameter from outside. (Any other
                            // type is known to conform.)
                            return false
                        }
                    }
                }
            }
        }
        return true
    }

    // What the type arguments in `t` must conform to.
    func typeNeeds(_ t: TypeRef, _ needs: inout [(String, String)]) {
        func need(_ t: TypeRef, _ proto: String, _ needs: inout [(String, String)]) {
            if case .name(let n) = t.kind {
                needs.append((n, proto))
            }
        }
        var inner: [TypeRef] = []
        switch t.kind {
        case .name, .opaque, .existential:
            return
        case .optional(let a), .array(let a), .member(let a, _):
            inner = [a]
        case .dict(let k, let v):
            need(k, "Hashable", &needs)
            inner = [k, v]
        case .tuple(_, let ts):
            inner = ts
        case .function(let ps, let r, _):
            inner = ps + [r]
        case .generic(let n, let args):
            if let params = generics[n] {
                for k in 0..<min(params.count, args.count) {
                    for p in params[k].constraints {
                        need(args[k], p, &needs)
                    }
                }
            } else if n == "Set" || n == "Dictionary", let first = args.first {
                need(first, "Hashable", &needs)
            }
            inner = args
        }
        for t in inner {
            typeNeeds(t, &needs)
        }
    }

    // Types for `generics`, when `more` holds as well. `types`: those in
    // the signature.
    mutating func parameters(
        _ generics: [GenericParam], _ more: [TypeRequirement], _ outer: Chosen, _ types: [TypeRef]
    ) -> Chosen? {
        // Names first: requirements can mention any parameter. Those that
        // are the same as some type are that type.
        var subjects: [Subject] = []
        var map = outer
        for g in generics {
            let mine = more.filter { $0.name == g.name }
            var same = mine.first(where: { $0.member.isEmpty && $0.same != nil })?.same
            for r in g.assocReqs {
                if case .same("", _, let t) = r, same == nil {
                    same = t
                }
            }
            if let t = same {
                // `T == U`, another parameter, or `T == [T]`. (Swift only
                // warns about a type that is not `Sendable`.)
                if generics.contains(where: { mentions(t, $0.name) }) || g.constraints.contains("Sendable") {
                    return nil
                }
                map.append((g.name, replacedNames(t, outer)))
                continue
            }
            var s = Subject(
                name: g.name, shown: g.name, at: g.at, protocols: g.constraints, requirements: g.assocReqs,
                noncopyable: g.noncopyable)
            for r in mine {
                if let t = r.base {
                    s.requirements.append(.inherits(r.member, r.member.isEmpty ? r.at : r.memberAt, t))
                } else if r.member.isEmpty {
                    s.protocols += r.protocols
                } else if let t = r.same {
                    s.requirements.append(.same(r.member, r.memberAt, t))
                } else {
                    s.requirements.append(.conforms(r.member, r.memberAt, r.protocols))
                }
            }
            subjects.append(s)
        }
        for s in subjects {
            for r in s.requirements {
                var path = ""
                switch r {
                case .conforms(let m, _, _), .same(let m, _, _):
                    path = m
                case .inherits:
                    continue
                }
                if path.isEmpty || path == "Type" || path.hasSuffix(".Type") {
                    return nil
                }
            }
        }
        if !infer(&subjects, types) {
            return nil
        }
        // Parameters whose associated types are said to be equal to others'
        // come after those.
        while !subjects.isEmpty {
            var next = 0
            while next < subjects.count && waits(next, subjects) {
                next += 1
            }
            if next == subjects.count {
                return nil
            }
            let s = subjects.remove(at: next)
            guard let t = make(s, map, []) else {
                return nil
            }
            map.append((s.name, t))
        }
        return map
    }

    func waits(_ k: Int, _ subjects: [Subject]) -> Bool {
        for r in subjects[k].requirements {
            switch r {
            case .same(_, _, let t), .inherits(_, _, let t):
                for i in 0..<subjects.count where i != k && mentions(t, subjects[i].name) {
                    return true
                }
            case .conforms:
                break
            }
        }
        return false
    }

    // `functions`, unless a number has taken a stand-in's place since there
    // were `before` of them.
    func settles(_ before: Int, _ functions: [Int]) -> [Int: Bool] {
        var out: [Int: Bool] = [:]
        if numbers == before {
            for f in functions {
                out[f] = true
            }
        }
        return out
    }

    // The stand-ins for the parameters that the requirements of `methods` on
    // the types around them name: `U` in `func f<U>() where Element == Box<U>`.
    // By where the member is named.
    mutating func told(_ methods: [FuncDecl]) -> [Int: Chosen] {
        var all: [Int: Chosen] = [:]
        for m in methods {
            var names = false
            for r in m.requires {
                if let t = r.same, m.generics.contains(where: { mentions(t, $0.name) }) {
                    names = true
                }
            }
            if !names {
                continue
            }
            var map: Chosen = []
            if let made = parameters(m.generics, [], [], signatureTypes(m)) {
                map = made
            } else {
                for g in m.generics {
                    map.append((g.name, TypeRef.name("Int").placed(g.at, end: noPlace)))
                }
            }
            all[m.nameAt] = map
        }
        return all
    }

    // What `m` requires, of the stand-ins in `told`.
    func requires(_ m: FuncDecl, _ told: [Int: Chosen]) -> [TypeRequirement] {
        guard let map = told[m.nameAt] else {
            return m.requires
        }
        var all = m.requires
        for k in 0..<all.count {
            if let t = all[k].same {
                all[k].same = replacedNames(t, map)
            }
        }
        return all
    }

    mutating func useMethods(
        _ methods: [FuncDecl], _ owner: TypeRef, _ outer: Chosen, _ settled: [Int: Bool]?, _ told: [Int: Chosen],
        _ alone: [Int]
    ) {
        for m in methods where !m.generics.isEmpty {
            let before = numbers
            var chosen = told[m.nameAt]
            if chosen != nil && !alone.contains(m.nameAt) {
                continue
            }
            if chosen == nil {
                chosen = parameters(m.generics, [], outer, signatureTypes(m))
            }
            if let types = chosen {
                let own = settled == nil || settled![m.nameAt] != nil ? [m.nameAt] : []
                uses.methods.append(
                    MethodUse(owner: owner, at: m.nameAt, types: types, settles: settles(before, own)))
            }
        }
    }

    // The uses of one type: an instance for each set of requirements that
    // some of its members have.
    mutating func useType(
        _ name: String, _ at: Int, _ generics: [GenericParam], _ methods: [FuncDecl], _ extensions: [TypeDecl]
    ) {
        var all = methods
        for e in extensions {
            all += e.body.methods
        }
        if generics.isEmpty {
            useMethods(all, TypeRef.name(name).placed(at, end: noPlace), [], nil, [:], [])
            return
        }
        let told = told(all)
        var sets: [[TypeRequirement]] = [[]]
        sets += methods.map { requires($0, told) }
        // The members with their constraints.
        var constrained: [(Int, String)] = methods.map { ($0.nameAt, requirementsKey(requires($0, told))) }
        for e in extensions where e.copyableWhere == nil {
            var own: [TypeRequirement] = []
            let args = e.arguments ?? []
            for k in 0..<min(generics.count, args.count) {
                own.append(TypeRequirement(name: generics[k].name, at: args[k].at, same: args[k]))
            }
            own += e.requires
            for m in e.body.methods {
                constrained.append((m.nameAt, requirementsKey(own + requires(m, told))))
            }
            sets.append(own)
            sets += e.body.methods.map { own + requires($0, told) }
        }
        for set in distinctSets(sets) {
            let before = numbers
            guard let map = parameters(generics, set, [], []) else {
                continue
            }
            let me = genericRef(name, generics.map { chosen(map, $0.name)! }, at)
            let key = requirementsKey(set)
            let alone = constrained.filter { $0.1 == key }.map { $0.0 }
            let settled = settles(before, alone)
            uses.types.append((me, settled))
            useMethods(all, me, map, settled, told, alone)
        }
    }

    // The uses of the generic methods in extensions of the protocol `p`.
    mutating func useProtocol(_ p: ProtocolDecl, _ extensions: [TypeDecl]) {
        // `Item: P` is short for `Self.Item: P`.
        var names: Chosen = []
        for a in p.assoc {
            names.append((a.name, TypeRef.name("Self.\(a.name)").placed(p.nameAt, end: noPlace)))
        }
        var all: [FuncDecl] = []
        for e in extensions {
            all += e.body.methods
        }
        let told = told(all)
        var sets: [[TypeRequirement]] = []
        for e in extensions {
            sets += e.body.methods.map { e.requires + requires($0, told) }
        }
        for set in distinctSets(sets) {
            var own: [TypeRequirement] = []
            for r in set {
                var r = r
                if let t = r.same {
                    r.same = replacedNames(t, names)
                }
                r.base = r.base.map { replacedNames($0, names) }
                if r.name != "Self" && r.member.isEmpty && chosen(names, r.name) != nil {
                    r.member = r.name
                    r.memberAt = r.at
                    r.name = "Self"
                }
                own.append(r)
            }
            let me = GenericParam(name: "Self", constraints: [p.name], assocReqs: [], at: extensions[0].nameAt)
            if own.contains(where: { $0.name != "Self" }) {
                continue
            }
            let before = numbers
            if let map = parameters([me], own, [], []) {
                let key = requirementsKey(set)
                var alone: [Int] = []
                for e in extensions {
                    for m in e.body.methods where requirementsKey(e.requires + requires(m, told)) == key {
                        alone.append(m.nameAt)
                    }
                }
                let settled = settles(before, alone)
                if case .name(let n) = map[0].1.kind {
                    for (at, _) in settled {
                        uses.given[n, default: [:]][at] = true
                    }
                }
                // The methods' own requirements can name `Item`, too.
                var around = map
                if case .name(let me) = map[0].1.kind {
                    for q in closure([p.name]) {
                        for a in protocols[q]?.assoc ?? [] {
                            around.append((a.name, TypeRef.name("\(me).\(a.name)").placed(p.nameAt, end: noPlace)))
                        }
                    }
                }
                for e in extensions {
                    useMethods(e.body.methods, map[0].1, around, settled, told, alone)
                }
            }
        }
    }
}

// Adds stand-ins to `file`, and says how to use them; `nil` if it has
// nothing generic.
func addStandIns(_ file: inout File, _ library: [Item]) -> StandInUses? {
    // `Collection` and what refines it, if the program uses them and does
    // not declare such protocols itself.
    var protocols: [Item] = []
    if file.collections {
        for item in library {
            if case .protocolDecl = item {
                protocols.append(item)
            }
        }
        for item in file.items {
            if case .protocolDecl(let p) = item, collectionProtocols.contains(p.name) || p.name == "Sequence" {
                protocols = []
            }
        }
    }
    var maker = StandInMaker()
    var extensions: [String: [TypeDecl]] = [:]
    for item in file.items + protocols {
        switch item {
        case .protocolDecl(let p):
            maker.protocols[p.name] = p
        case .typeDecl(let d):
            maker.generics[d.name] = d.generics
        case .enumDecl(let d):
            maker.generics[d.name] = d.generics
        case .extensionDecl(let e):
            extensions[e.name, default: []].append(e)
        default:
            break
        }
    }
    for item in file.items {
        if case .typeDecl(let d) = item, d.kind != "struct" && !file.finalClasses.contains(d.name) {
            var c = Inherited(superclass: d.superclass, conforms: d.conforms)
            c.members = d.body.methods.map { $0.name } + d.body.fields.map { $0.name }
            for e in extensions[d.name] ?? [] {
                c.conforms += e.conforms
                c.members += e.body.methods.map { $0.name }
            }
            maker.classes[d.name] = c
        }
    }
    for item in file.items + protocols {
        switch item {
        case .function(let f) where f.generics.contains(where: { $0.name.hasPrefix(capturedType) }):
            // (What is added there can be of any type.)
            continue
        case .function(let f) where !f.generics.isEmpty:
            let before = maker.numbers
            if let types = maker.parameters(f.generics, [], [], signatureTypes(f)) {
                maker.uses.functions.append((f.nameAt, types, maker.settles(before, [f.nameAt])))
            }
        case .typeDecl(let d):
            maker.useType(d.name, d.nameAt, d.generics, d.body.methods, extensions[d.name] ?? [])
        case .enumDecl(let d):
            maker.useType(d.name, d.nameAt, d.generics, d.body.methods, extensions[d.name] ?? [])
        case .protocolDecl(let p):
            if let all = extensions[p.name] {
                maker.useProtocol(p, all)
            }
        default:
            break
        }
    }
    for name in ["Array", "Optional", "Dictionary"] {
        if let all = extensions[name] {
            var params: [GenericParam] = []
            for n in name == "Array" ? ["Element"] : name == "Optional" ? ["Wrapped"] : ["Key", "Value"] {
                params.append(
                    GenericParam(
                        name: n, constraints: n == "Key" ? ["Hashable"] : [], assocReqs: [], at: all[0].nameAt))
            }
            maker.useType(name, all[0].nameAt, params, [], all)
        }
    }
    let uses = maker.uses
    if uses.functions.isEmpty && uses.types.isEmpty && uses.methods.isEmpty && maker.items.isEmpty {
        return nil
    }
    file.items += maker.items + maker.equal
    file.finalClasses += maker.finalClasses
    return uses
}

// Whether `e` only says that tinyswift lacks something. (Swift does not
// specialize generic code that makes ever larger types, unless asked to.)
func isGap(_ e: Error) -> Bool {
    if let e = e as? CheckError {
        let words = ["not supported", "yet", "for now", "unsupported", "nested too deeply", "too many generic"]
        return words.contains { e.message.contains($0) }
    }
    return true
}

// Whether a dictionary lacks a member that the library's `Collection` gives
// it, which is only read for programs that need it.
func isOfCollection(_ message: String) -> Bool {
    if !message.hasPrefix("value of type '[") {
        return false
    }
    let members = ["startIndex", "endIndex", "index", "indices", "firstIndex", "distance", "formIndex", "remove"]
    return members.contains { message.hasSuffix("' has no member '\($0)'") }
}

extension Checker {
    // Checks the program `source`, and then what is generic in it. Adds the
    // copies that staticchoice.swift is about.
    mutating func checkFile(_ source: inout File) throws {
        var needed: [NeededCopy] = []
        choice.start(source.items)
        do {
            try checkCopying(source, nil, &needed)
        } catch let error as CheckError where !source.collections && isOfCollection(error.message) {
            source.collections = true
            needed = []
            startAgain()
            choice.start(source.items)
            try checkCopying(source, nil, &needed)
        }
        var file = source
        file.items = (try? inheritGenerics(file.items, all: false)) ?? file.items
        if let uses = addStandIns(&file, try library.items("collections")) {
            var second = Checker(library: library)
            choice.isSecond = true
            second.choice = choice
            do {
                try second.checkCopying(file, uses, &needed)
            } catch {
                if !isGap(error) {
                    throw error
                }
            }
            if (keepBodies || recorder != nil) && choice.differs() {
                try checkSettled(&source, &needed)
            }
        }
    }

    // Checks `source` again, with names that refer to what they do in
    // generic code, not to what some instance has.
    mutating func checkSettled(_ source: inout File, _ needed: inout [NeededCopy]) throws {
        var file = source
        file.items = choice.withCopies(file.items)
        var third = Checker(library: library)
        third.keepBodies = keepBodies
        if recorder != nil {
            third.recorder = TypeRecorder()
        }
        third.choice = StaticChoice()
        third.choice.settled = choice.settled
        third.choice.noted = choice.noted
        do {
            try third.checkCopying(file, nil, &needed)
        } catch is CheckError {
            // (A stand-in promised too much.)
            choice.settled = [:]
            return
        }
        if let to = recorder, let new = third.recorder {
            to.types = new.types
            third.recorder = to
        }
        self = third
        source = file
    }

    // Whether `types` has the types for `f`, which is named `at`. (Copies of a
    // function with parameter packs have the same place.)
    func isFor(_ f: FuncDecl, _ at: Int, _ types: Chosen) -> Bool {
        return f.nameAt == at && f.generics.count == types.count
            && !f.generics.contains { g in !types.contains { $0.0 == g.name } }
    }

    // Uses everything generic with stand-ins and checks what that makes.
    mutating func checkStandIns(_ uses: StandInUses, _ items: [Item]) throws {
        for (at, types, settled) in uses.functions {
            let from = pending.count
            guard let decl = genericFuncs.first(where: { isFor($0, at, types) }) else {
                continue
            }
            do {
                try useStandIns(decl, nil, [:], types)
                settle(from, settled)
            } catch {
                try tolerate(error)
            }
        }
        for (t, settled) in uses.types {
            do {
                // (Not those that something else has made.)
                try finishInstances()
                let from = pending.count
                try instantiateExtended(try resolve(t))
                try finishInstances()
                settle(from, settled)
            } catch {
                try tolerate(error)
            }
        }
        for m in uses.methods {
            guard let t = try? resolve(m.owner), let owner = memberOwner(t),
                let method = (genericMethods[owner] ?? []).first(where: { isFor($0.decl, m.at, m.types) })
            else {
                continue
            }
            let from = pending.count
            do {
                try useStandIns(method.decl, owner, method.outer, m.types)
                settle(from, m.settles)
            } catch {
                try tolerate(error)
            }
        }
        try checkPending()
        for item in items {
            guard case .typeDecl(let d) = item, isStandIn(d.name) || facts.copied[d.name] != nil else {
                continue
            }
            for m in d.body.methods {
                do {
                    let sig = try signature(m, d.name)
                    choice.settles = uses.given[d.name]?[m.nameAt] != nil
                    defer { choice.settles = false }
                    try funcBody(m, sig, d.name)
                    checkedBodies.append(PendingBody(decl: m, sig: sig, types: [:], owner: d.name))
                } catch {
                    try tolerate(error)
                }
            }
        }
        try checkPending()
        try checkDefinite([], checkedBodies, never)
    }

    // Marks the instances made since there were `from` that settle what the
    // names in them refer to.
    mutating func settle(_ from: Int, _ settled: [Int: Bool]) {
        for k in from..<max(from, pending.count) where settled[pending[k].decl.nameAt] != nil {
            pending[k].settles = true
        }
    }

    // Checks the bodies of the instances that were made.
    mutating func checkPending() throws {
        while true {
            do {
                try finishInstances()
            } catch {
                try tolerate(error)
            }
            guard let p = pending.popLast() else {
                return
            }
            do {
                typeParams = p.types
                choice.settles = p.settles
                defer { choice.settles = false }
                try funcBody(p.decl, p.sig, p.owner)
                checkedBodies.append(p)
                typeParams = [:]
            } catch {
                try tolerate(error)
            }
        }
    }

    // Makes the instance of `decl` for `types`.
    mutating func useStandIns(_ decl: FuncDecl, _ owner: String?, _ outer: [String: Ty], _ types: Chosen) throws {
        var bound = outer
        for g in decl.generics {
            bound[g.name] = try resolve(chosen(types, g.name)!)
        }
        _ = try instance(decl, bound, owner, decl.nameAt)
    }

    // Goes on after an error that is no error of the program.
    mutating func tolerate(_ error: Error) throws {
        if !isGap(error) {
            throw error
        }
        scopes = [scopes[0]]
        throwCtx = [throwCtx[0]]
        asyncCtx = [asyncCtx[0]]
        closureBases = []
        closureCaptures = []
        closureNonescaping = []
        localCaptures = []
        localDepths = []
        typeParams = [:]
        placeholders = [:]
        selfType = nil
        staticCtx = nil
        resolveSelf = nil
        ret = nil
        (inInit, selfMutating, nonisolatedCtx, genericsOK) = (false, false, false, false)
        (optDepth, tryDepth, awaitDepth, exprDepth, callDepth) = (0, 0, 0, 0, 0)
        (nonescapingArg, assignTarget, localFunction) = (false, false, false)
        (lockClosure, optionalResult, nilReturns) = (false, false, false)
        starting = Starting()
    }
}
