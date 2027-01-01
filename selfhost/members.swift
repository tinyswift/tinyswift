// Members that cannot see each other may have one name, ported from
// src/sema/members.rs: two files' `private func helper()` in extensions of
// a type, a class's `private var cache` and its subclass's own, or a
// program's addition to a dependency's type that happens to be called like
// an internal member there. Before extensions are merged into their types,
// `separate` gives all but one of them names of their own; uses are then
// given the name of the one they mean (`renamed`). Initializers and
// subscripts are members called `init` and `subscript`.

// A parameter of a method: its label, and whether it can be left out.
struct ParamShape {
    let label: String
    let optional: Bool
}

// A member that shares its name with one it cannot see.
struct NamedMember {
    // What it is called now.
    let real: String
    let at: Int
    // Whether it is called, with these parameters.
    let called: Bool
    let params: [ParamShape]

    func takes(_ labels: [String]) -> Bool {
        return called && params.map { $0.label } == labels
    }
}

// A member while looking for those.
struct SharedMember {
    let ty: String
    let at: Int
    let isOverride: Bool
    // Whether its name says more than its uses do: it implements a
    // protocol, or is a struct's stored property.
    let fixed: Bool
    let called: Bool
    let params: [ParamShape]
    var group: Int
}

// What a type inherits members from.
struct Ancestry {
    var superclass: String? = nil
    var conforms: [String] = []
}

// Members with one name and, for methods, the same labels: no type can have
// two that see each other.
struct MemberGroup {
    let name: String
    let isStatic: Bool
    var members: [SharedMember] = []
}

// Whether `name` is `plain`, perhaps with a mark.
func isNamed(_ name: String, _ plain: String) -> Bool {
    return name == plain || (isMarked(name) && splitMark(name)!.0 == plain)
}

// `name` without its mark.
func sourceMember(_ name: String) -> String {
    return isMarked(name) ? splitMark(name)!.0 : name
}

func isStaticKind(_ kind: String) -> Bool {
    return kind == "static" || kind == "staticGetter"
}

// The kind of member that a use of `name` is (a call, if `called`).
func memberKind(_ name: String, _ isStatic: Bool, _ called: Bool) -> String {
    if called && name != "subscript" {
        return isStatic ? "static" : name == "init" ? "init" : "normal"
    }
    return isStatic ? "staticGetter" : "getter"
}

func nameKey(_ type: String, _ isStatic: Bool, _ name: String) -> String {
    return "\(type) \(isStatic ? "static " : "")\(name)"
}

// Whether a method or accessor can have another name.
func canRename(_ f: FuncDecl) -> Bool {
    return f.kind != "deinit" && (isNameStart(f.name) || f.name.hasPrefix("$"))
}

func isCalled(_ f: FuncDecl) -> Bool {
    return f.kind == "normal" || f.kind == "static" || f.kind == "init" || f.name == "subscript"
}

// Whether arguments with these labels can be all that a call gives for the
// parameters. (A trailing closure has no label.)
func fits(_ params: [ParamShape], _ labels: [String]) -> Bool {
    var k = 0
    for p in params {
        if k < labels.count && (labels[k] == p.label || (labels[k].isEmpty && labels.count == 1 && !p.optional)) {
            k += 1
        } else if !p.optional {
            return false
        }
    }
    return k == labels.count
}

// Finds the members that share a name but cannot see each other.
final class Separator {
    let access: AccessRules
    var lines: [String: [String]] = [:]
    // By name and labels, in the order they were found.
    var groups: [MemberGroup] = []
    var groupAt: [String: Int] = [:]
    // The new names, by where the members are declared (`-` before it for
    // static ones).
    var renames: [String: String] = [:]

    init(_ access: AccessRules) {
        self.access = access
    }

    // Whether code at `at` can use the member of `ty` declared at `decl`.
    // (A dependency knows nothing of what others add to its types.)
    func sees(_ at: Int, _ decl: Int, _ ty: String) -> Bool {
        return access.allows(decl, access.level(decl), at) && !access.isLater(at, decl, ty)
    }

    func hidden(_ x: SharedMember, _ y: SharedMember) -> Bool {
        return lines[x.ty]!.contains(y.ty) && !sees(x.at, y.at, y.ty)
    }

    // Of a type's own members none may see the other; an inherited one only
    // must not be seen by the type's.
    func clash(_ x: SharedMember, _ y: SharedMember) -> Bool {
        return x.ty == y.ty ? hidden(x, y) && hidden(y, x) : hidden(x, y) || hidden(y, x)
    }

    func placeKey(_ at: Int, _ isStatic: Bool) -> String {
        return isStatic ? "-\(at)" : String(at)
    }

    // Gives the members of `g` names of their own, where they need one.
    func separate(_ g: MemberGroup) {
        var all = g.members
        // An override goes by the name of what it overrides.
        for i in 0..<all.count where all[i].isOverride {
            var parent = -1
            for t in lines[all[i].ty]![1...] where parent < 0 {
                for p in all where p.ty == t && sees(all[i].at, p.at, p.ty) {
                    parent = p.group
                    break
                }
            }
            if parent >= 0 {
                let from = all[i].group
                for k in 0..<all.count where all[k].group == from {
                    all[k].group = parent
                }
            }
        }
        var sets: [[SharedMember]] = []
        for i in 0..<all.count {
            let set = all.filter { $0.group == i }
            if !set.isEmpty {
                sets.append(set)
            }
        }
        // The most visible one keeps its name.
        sets.sort { self.comesFirst($0, $1) }
        var kept: [SharedMember] = []
        var any = false
        for set in sets {
            var clashes = false
            for x in kept {
                for y in set where clash(x, y) {
                    clashes = true
                }
            }
            if clashes && !set.contains(where: { $0.fixed }) {
                any = true
                for m in set {
                    renames[placeKey(m.at, g.isStatic)] = "\(g.name)\(renameMark)\(privateTag)\(set[0].at)"
                }
            } else {
                kept += set
            }
        }
        if !any {
            return
        }
        access.shared[g.name] = true
        for m in all {
            let real = renames[placeKey(m.at, g.isStatic)] ?? g.name
            access.names[nameKey(m.ty, g.isStatic, g.name), default: []].append(
                NamedMember(real: real, at: m.at, called: m.called, params: m.params))
        }
    }

    func comesFirst(_ a: [SharedMember], _ b: [SharedMember]) -> Bool {
        let fa = a.contains(where: { $0.fixed })
        let fb = b.contains(where: { $0.fixed })
        if fa != fb {
            return fa
        }
        let la = level(a)
        let lb = level(b)
        if la != lb {
            return lb.isBelow(la)
        }
        return a[0].at < b[0].at
    }

    func level(_ set: [SharedMember]) -> AccessLevel {
        var out = AccessLevel.ownType
        for m in set {
            out = higher(out, access.level(m.at))
        }
        return out
    }

    func newName(_ name: String, _ at: Int, _ isStatic: Bool) -> String {
        // (What the compiler wrote for a property is next to it.)
        if let real = renames[placeKey(at, isStatic)], isNamed(real, name) {
            return real
        }
        return name
    }

    func rename(_ b: TypeBody) -> TypeBody {
        var out = b
        for k in 0..<b.fields.count {
            out.fields[k].name = newName(b.fields[k].name, b.fields[k].at, false)
        }
        for k in 0..<b.statics.count {
            out.statics[k].name = newName(b.statics[k].name, b.statics[k].nameAt, true)
        }
        for k in 0..<b.methods.count where canRename(b.methods[k]) {
            let m = b.methods[k]
            out.methods[k].name = newName(m.name, m.nameAt, isStaticKind(m.kind))
        }
        return out
    }
}

extension Checker {
    // Renames the members of `items` and `extensions` that share a name but
    // cannot see each other.
    func separate(_ items: inout [Item], _ extensions: inout [TypeDecl]) {
        if !access.checks {
            return
        }
        let s = Separator(access)
        // What each type inherits members from: superclasses, nearest
        // first, then protocols.
        var supers: [String: Ancestry] = [:]
        var order: [String] = []
        var classes: [String: Bool] = [:]
        for item in items {
            switch item {
            case .typeDecl(let d):
                if d.kind != "struct" {
                    classes[d.name] = true
                }
                var a = Ancestry(superclass: d.superclass, conforms: d.conforms)
                if let p = d.superclass, isProtocolName(p) {
                    a = Ancestry(conforms: [p] + d.conforms)
                }
                supers[d.name] = a
                order.append(d.name)
            case .enumDecl(let d):
                var a = Ancestry(conforms: d.conforms)
                if let r = d.rawType, case .name(let n) = r.kind, isProtocolName(n) {
                    a.conforms.insert(n, at: 0)
                }
                supers[d.name] = a
                order.append(d.name)
            default:
                break
            }
        }
        for p in protocolOrder {
            supers[p] = Ancestry(conforms: [p])
            order.append(p)
        }
        for e in extensions where supers[e.name] != nil {
            supers[e.name]!.conforms += e.conforms
        }
        for name in order {
            var line: [String] = []
            var protos: [String] = []
            var next: String? = name
            while let n = next, !line.contains(n), let a = supers[n] {
                line.append(n)
                protos += a.conforms
                next = a.superclass
            }
            for p in protocolClosure(protos) where p != name {
                line.append(p)
            }
            s.lines[name] = line
        }
        for item in items {
            switch item {
            case .typeDecl(let d):
                collectShared(s, d.name, d.body, classes[d.name] == nil)
            case .enumDecl(let d) where d.name != globalsEnum:
                collectShared(s, d.name, d.body, true)
            default:
                break
            }
        }
        for e in extensions {
            collectShared(s, e.name, e.body, classes[e.name] == nil)
        }
        let found = s.groups.filter { $0.members.count > 1 }
        for g in found.sorted(by: { $0.members[0].at < $1.members[0].at }) {
            s.separate(g)
        }
        if s.renames.isEmpty {
            return
        }
        for i in 0..<items.count {
            switch items[i] {
            case .typeDecl(let d):
                var new = d
                new.body = s.rename(d.body)
                items[i] = .typeDecl(new)
            case .enumDecl(let d) where d.name != globalsEnum:
                var new = d
                new.body = s.rename(d.body)
                items[i] = .enumDecl(new)
            default:
                break
            }
        }
        for i in 0..<extensions.count {
            extensions[i].body = s.rename(extensions[i].body)
        }
        // The new names of stored properties. A key is `Type name`, or
        // `Type static name`.
        for (key, all) in access.names {
            let parts = key.split(separator: " ")
            let field = "\(parts[0]) \(parts.last!)"
            let at = access.fields[field]
            access.fields[field] = nil
            var renamed = false
            for n in all {
                access.fields["\(parts[0]) \(n.real)"] = n.at
                renamed = renamed || n.at == at
            }
            if let a = at, !renamed {
                access.fields[field] = a
            }
        }
    }

    func collectShared(_ s: Separator, _ ty: String, _ b: TypeBody, _ fixed: Bool) {
        for f in b.fields {
            share(s, ty, f.name, false, nil, f.at, fixed)
        }
        for x in b.statics {
            share(s, ty, x.name, true, nil, x.nameAt, false)
        }
        for m in b.methods where canRename(m) {
            share(s, ty, m.name, isStaticKind(m.kind), m, m.nameAt, false)
        }
    }

    func share(
        _ s: Separator, _ ty: String, _ name: String, _ isStatic: Bool, _ f: FuncDecl?, _ at: Int, _ fixed: Bool
    ) {
        guard let line = s.lines[ty], access.isUser(at) else {
            return
        }
        var labels: [String] = []
        var params: [ParamShape] = []
        var called = false
        if let m = f, isCalled(m) {
            called = true
            for p in m.params {
                labels.append(p.label ?? "")
                params.append(ParamShape(label: p.label ?? "", optional: p.defaultValue != nil || p.variadic))
            }
            if m.kind == "setter" {
                // Not the new value's.
                labels.removeLast()
                params.removeLast()
            }
        }
        let key = nameKey("", isStatic, name) + (called ? "(\(labelsText(labels)))" : "")
        let k = s.groupAt[key] ?? s.groups.count
        if k == s.groups.count {
            s.groups.append(MemberGroup(name: name, isStatic: isStatic))
            s.groupAt[key] = k
        }
        // A computed property's getter and setter.
        if s.groups[k].members.contains(where: { $0.at == at }) {
            return
        }
        var isFixed = fixed
        let kind = memberKind(name, isStatic, called)
        for p in line where requires(p, kind, name, labels) {
            isFixed = true
        }
        s.groups[k].members.append(
            SharedMember(
                ty: ty, at: at, isOverride: f?.isOverride ?? false, fixed: isFixed, called: called, params: params,
                group: s.groups[k].members.count))
    }

    // The types and protocols whose members named `name` the type has,
    // nearest first.
    func inheritsFrom(_ type: String, _ name: String) -> [String] {
        var line: [String] = []
        var protos: [String] = []
        var next: String? = type
        while let n = next {
            line.append(genericBase(n))
            protos += conformances[n] ?? []
            // A subclass has initializers of its own.
            next = name == "init" ? nil : structs[n]?.superclass
        }
        return line + protos
    }

    // Whether type `type` has a method (or subscript) with this name and
    // these labels.
    func hasMethod(_ type: String, _ isStatic: Bool, _ name: String, _ labels: [String]) -> Bool {
        let info = structs[type]!
        var all = isStatic ? info.staticMethods : info.methods
        if name == "init" {
            all = info.inits
        } else if name == "subscript" {
            all = info.getters
        }
        for s in all where s.name == name && s.labels == labels {
            return true
        }
        return false
    }

    // What the member `name` of `type` that code at `at` means is called,
    // if it can use one of the members in question. `labels` are a call's
    // argument labels.
    func seenName(_ type: String, _ isStatic: Bool, _ name: String, _ labels: [String]?, _ at: Int) -> String? {
        if access.shared[name] == nil || !access.isUser(at) || structs[type] == nil {
            return nil
        }
        var seen: [NamedMember] = []
        for t in inheritsFrom(type, name) {
            for n in access.names[nameKey(t, isStatic, name)] ?? [] {
                if access.allows(n.at, access.level(n.at), at) && !access.isLater(at, n.at, t) {
                    seen.append(n)
                }
            }
        }
        let property = seen.first(where: { !$0.called })
        var found = property ?? seen.first
        if let ls = labels {
            found = seen.first(where: { $0.takes(ls) })
            if found == nil && hasMethod(type, isStatic, name, ls) {
                return nil
            }
            if found == nil {
                found = seen.first(where: { $0.called && fits($0.params, ls) }) ?? property
            }
        }
        guard let n = found, n.real != name else {
            return nil
        }
        return n.real
    }

    // The same, or else the nearest that cannot be used here, which is
    // reported in the end.
    func memberName(_ type: String, _ isStatic: Bool, _ name: String, _ labels: [String]?, _ at: Int) -> String {
        if access.shared[name] == nil || !access.isUser(at) {
            return name
        }
        if let real = seenName(type, isStatic, name, labels, at) {
            return real
        }
        guard let info = structs[type] else {
            return name
        }
        var other = fieldNamed(info, name) != nil || info.statics[name] != nil
        if let ls = labels {
            other = other || hasMethod(type, isStatic, name, ls)
        } else {
            for g in isStatic ? info.staticGetters : info.getters where g.name == name {
                other = true
            }
        }
        if other {
            return name
        }
        for t in inheritsFrom(type, name) {
            guard let all = access.names[nameKey(t, isStatic, name)] else {
                continue
            }
            if all.contains(where: { $0.real == name }) {
                return name
            }
            for n in all where labels.map({ n.takes($0) }) ?? !n.called {
                return n.real
            }
            return name
        }
        return name
    }

    // What the initializer of `type` with these argument labels that code
    // at `at` means is called.
    func initName(_ type: String, _ labels: [String], _ at: Int) -> String {
        if let real = seenName(type, false, "init", labels, at) {
            return real
        }
        // Without a mark first.
        var best = ""
        for s in structs[type]!.inits where s.labels == labels && (best.isEmpty || s.name < best) {
            best = s.name
        }
        return best.isEmpty ? "init" : best
    }

    // The same for a name used by itself, for a member of the type around
    // it.
    func implicitName(_ name: String, _ labels: [String]?, _ at: Int) -> String {
        if access.shared[name] == nil {
            return name
        }
        for k in 1..<scopes.count where scopes[k][name] != nil {
            return name
        }
        if !localFuncs(name).isEmpty {
            return name
        }
        if let s = selfType, let real = seenName(s, false, name, labels, at) {
            return real
        }
        if let s = staticCtx, let real = seenName(s, true, name, labels, at) {
            return real
        }
        return name
    }

    // `e` with the name of what it means, if that shares its name.
    mutating func intended(_ e: Expr) -> Expr {
        var e = choice.settled.isEmpty ? e : settled(e)
        if !typeParams.isEmpty {
            e = withMemberType(e)
        }
        return access.shared.isEmpty ? e : renamed(e)
    }

    // `e` with the name of the member it means, if that shares its name.
    mutating func renamed(_ e: Expr) -> Expr {
        let at = access.isUser(e.nameAt) ? e.nameAt : access.isUser(e.at) ? e.at : access.nameAt
        switch e.kind {
        case .name(let n) where access.shared[n] != nil:
            return Expr.name(implicitName(n, nil, at)).placed(like: e)
        case .member(let base, let m) where access.shared[m] != nil:
            return Expr.member(base, memberOf(base, m, nil, at)).placed(like: e)
        case .call(let callee, let args):
            let labels = args.map { $0.label }
            var new = callee
            switch callee {
            case .name(let n) where access.shared[n] != nil:
                new = .name(implicitName(n, labels, at))
            case .method(let recv, let m) where access.shared[m] != nil && m != "init":
                new = .method(recv, memberOf(recv, m, labels, at))
            default:
                return e
            }
            return Expr.call(new, args).placed(like: e)
        default:
            return e
        }
    }

    // What the member `name` of the value or type `base` is called.
    mutating func memberOf(_ base: Expr, _ name: String, _ labels: [String]?, _ at: Int) -> String {
        if case .name("super") = base.kind, !isVariable("super") {
            if let p = try? superclassOfSelf() {
                return memberName(p, false, name, labels, at)
            }
            return name
        }
        if let t = typeNamed(base) {
            return caseNamed(structs[t]!, name) != nil ? name : memberName(t, true, name, labels, at)
        }
        let saved = (assignTarget, access.recording)
        assignTarget = false
        access.recording = false
        defer { (assignTarget, access.recording) = saved }
        if let t = try? expr(base, nil), let n = memberOwner(t) {
            return memberName(n, false, name, labels, at)
        }
        return name
    }
}
