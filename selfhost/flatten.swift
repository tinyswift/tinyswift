// Programs without a heap (`--no-alloc`): structs, tuples, optionals and enums
// are not objects, but the numbers they consist of.
//
// The lowering writes such a value as one of type `&n`, for `flatTypes[n]`,
// and uses two operations that tinyIR does not have:
//
//     %5: &2 = flat.make 16:%3 24:%4      its slots; others are zero
//     %6: &2 = flat.with %5 24:%1         %5 with another value in a slot
//
// Slots have the offsets they would have in an object, and are read like
// those. An optional has a `Bool` at 8. In an enum's values each case has
// slots of its own (`payloadStart`), which share numbers with the other
// cases'. `flatten` then replaces every value of such a type with its
// numbers.

struct FlatType {
    // The types of its numbers.
    var leaves: [String] = []
    // Which of them the value in a slot consists of.
    var slots: [Int: [Int]] = [:]
}

extension Lower {
    // ---- types -----------------------------------------------------------

    func isFlat(_ t: Ty) -> Bool {
        switch t {
        case .tuple, .optional:
            return true
        case .named(let n):
            return !info(n).isClass && !isPlainEnum(n)
        default:
            return false
        }
    }

    func flatType(_ t: Ty) -> String {
        let key = display(t)
        if let k = flatNumbers[key] {
            return "&\(k)"
        }
        // One inside itself, which only an `indirect` case can hold, is
        // left out.
        let k = flatTypes.count
        flatNumbers[key] = k
        flatTypes.append(FlatType())
        var out = FlatType()
        switch t {
        case .optional(let inner):
            out.leaves = ["Bool"]
            out.slots[8] = [0]
            add(irType(inner), 16, &out)
        case .named(let n) where info(n).isEnum:
            out.leaves = ["Int"]
            out.slots[16] = [0]
            for x in info(n).cases {
                var taken = [0]
                for (i, p) in x.payload.enumerated() {
                    var slot: [Int] = []
                    for leaf in leaves(irType(p)) {
                        var at = 0
                        while at < out.leaves.count && (out.leaves[at] != leaf || taken.contains(at)) {
                            at += 1
                        }
                        if at == out.leaves.count {
                            out.leaves.append(leaf)
                        }
                        taken.append(at)
                        slot.append(at)
                    }
                    out.slots[payloadStart(n, x.name) + 8 * i] = slot
                }
            }
        default:
            for (i, p) in slotTypes(t).enumerated() {
                add(irType(p), 16 + 8 * i, &out)
            }
        }
        finishFlat(k, out)
        return "&\(k)"
    }

    // The type of what a local function captures, which it gets in place of
    // a closure's object.
    func capturesType(_ uids: [Int]) -> String {
        var out = FlatType()
        for (i, uid) in uids.enumerated() {
            add(localType(locals[uid]), 24 + 8 * i, &out)
        }
        finishFlat(flatTypes.count, out)
        return "&\(flatTypes.count - 1)"
    }

    func finishFlat(_ k: Int, _ t: FlatType) {
        var made = t
        if made.leaves.isEmpty {
            // Lists of values stay simple if there is at least one.
            made.leaves = ["Bool"]
        }
        if k == flatTypes.count {
            flatTypes.append(made)
        } else {
            flatTypes[k] = made
        }
    }

    func add(_ type: String, _ offset: Int, _ to: inout FlatType) {
        var slot: [Int] = []
        for leaf in leaves(type) {
            slot.append(to.leaves.count)
            to.leaves.append(leaf)
        }
        to.slots[offset] = slot
    }

    func leaves(_ type: String) -> [String] {
        if type.hasPrefix("&"), let k = Int(type.dropFirst()) {
            return flatTypes[k].leaves
        }
        return [type]
    }

    func localType(_ l: Local) -> String {
        return l.cell ? "Int" : l.flat.isEmpty ? irType(l.ty) : l.flat
    }

    // Where the values of case `name` start in the enum `n`'s.
    func payloadStart(_ n: String, _ name: String) -> Int {
        var at = 24
        if flat {
            for x in info(n).cases {
                if x.name == name {
                    break
                }
                at += 8 * x.payload.count
            }
        }
        return at
    }

    // ---- values ----------------------------------------------------------

    // A new `t` with values in its slots, which it takes over. Those of an
    // enum are its case's number and values.
    func make(_ t: Ty, _ slots: [Int], _ start: Int = 24) -> Int {
        if !flat {
            return object(helper("destroy", t), slots)
        }
        if case .optional = t {
            return makeFlat(irType(t), [8, 16], [op("Bool", "const true")] + slots)
        }
        var offsets: [Int] = []
        for k in 0..<slots.count {
            offsets.append(16 + 8 * k)
        }
        if case .named(let n) = t, info(n).isEnum {
            for k in 1..<slots.count {
                offsets[k] = start + 8 * (k - 1)
            }
        }
        return makeFlat(irType(t), offsets, slots)
    }

    func makeFlat(_ type: String, _ offsets: [Int], _ slots: [Int]) -> Int {
        var text = "flat.make"
        for k in 0..<slots.count {
            text += " \(offsets[k]):%\(slots[k])"
        }
        return op(type, text)
    }

    // The number of the enum `v`'s case.
    func tag(_ v: Val) -> Int {
        if !flat {
            return callRaw("$tag", [v.id], ["Int"])[0]
        }
        return isFlat(v.ty) ? op("Int", "load [%\(v.id) + 16]") : v.id
    }

    // A `t` in the object `v` of an `any P`, or the object itself. Without a
    // heap there are no such objects.
    func unwrapped(_ v: Val, _ t: Ty) -> Val {
        if flat {
            return Val(id: zero(t), ty: t, owned: v.owned)
        }
        return isWrapped(t) ? slot(v, 16, t, false) : Val(id: v.id, ty: t, owned: v.owned, risk: v.risk)
    }

    // Says that `what` needs the heap, if the program has none.
    func allocates(_ what: String) throws {
        if flat {
            let place = c.access.place
            throw CheckError(message: withoutHeap(what), at: place.at, end: place.end)
        }
    }

    // ---- exclusive access ------------------------------------------------

    // Global variables count the accesses in progress; -1 is a change.
    func flatCheck(_ a: Access, _ n: Int) -> [String] {
        let g = irName("$access:" + a.of.key)
        if counters[g] == nil {
            counters[g] = true
            globals.append("global \(g): Int")
        }
        var lines = ["    %\(n): Int = load \(g)"]
        if case .end = a.kind {
            return lines + [
                "    %\(n + 1): Int = const \(a.write ? -1 : 1)", "    %\(n + 2): Int = wsub %\(n), %\(n + 1)",
                "    store \(g), %\(n + 2)",
            ]
        }
        let message = "overlapping accesses to '\(a.of.name)', but modification requires exclusive access"
        lines += [
            "    %\(n + 1): Int = const \(a.write ? 0 : -1)",
            "    %\(n + 2): Bool = \(a.write ? "eq" : "gt") %\(n), %\(n + 1)",
            "    check %\(n + 2), \(irString("Fatal error: " + message))",
        ]
        if case .begin = a.kind {
            lines += [
                "    %\(n + 3): Int = const \(a.write ? -1 : 1)", "    %\(n + 4): Int = wadd %\(n), %\(n + 3)",
                "    store \(g), %\(n + 4)",
            ]
        }
        return lines
    }

    // ---- replacing them --------------------------------------------------

    func flattened(_ lines: [String]) throws -> [String] {
        var pass = Flattener(flatTypes)
        for l in lines {
            try pass.line(l)
        }
        return pass.out
    }
}

// Rewrites a function (or a global variable). Values get new numbers, in
// order.
struct Flattener {
    let types: [FlatType]
    var out: [String] = []
    // The numbers that each value consists of now, and its type.
    var values: [Int: [Int]] = [:]
    var valueTypes: [Int: String] = [:]
    var next = 0

    init(_ types: [FlatType]) {
        self.types = types
    }

    // The type `&n`, if `type` is one.
    func flat(_ type: String) -> FlatType? {
        if type.hasPrefix("&"), let k = Int(type.dropFirst()) {
            return types[k]
        }
        return nil
    }

    func leaves(_ type: String) -> [String] {
        return flat(type)?.leaves ?? [type]
    }

    mutating func define(_ v: Int, _ type: String) -> [String] {
        var ids: [Int] = []
        var defs: [String] = []
        for t in leaves(type) {
            ids.append(next)
            defs.append("%\(next): \(t)")
            next += 1
        }
        values[v] = ids
        valueTypes[v] = type
        return defs
    }

    func parts(_ v: Int) throws -> [Int] {
        guard let ids = values[v] else {
            throw missing("the value %\(v)")
        }
        return ids
    }

    // `%1: Int, %2: &3`
    mutating func definitions(_ text: String) -> [String] {
        var defs: [String] = []
        for d in text.split(separator: ",") {
            let x = d.split(separator: " ")
            defs += define(Int(x[0].dropFirst().dropLast())!, String(x[1]))
        }
        return defs
    }

    // The numbers of the value of a slot, or zeros where that has another
    // type: such code never runs.
    mutating func zeros(_ types: [String]) -> [Int] {
        var ids: [Int] = []
        for t in types {
            let zero = t == "Bool" ? "false" : t == "Double" || t == "Float" ? "0.0" : "0"
            out.append("    %\(next): \(t) = const \(zero)")
            ids.append(next)
            next += 1
        }
        return ids
    }

    // The values and types in `text`, but for names and strings.
    func expanded(_ text: String) throws -> String {
        var made: [UInt8] = []
        let bytes = Array(text.utf8)
        var quoted = false
        var i = 0
        while i < bytes.count {
            let b = bytes[i]
            i += 1
            if quoted && b == 92 && i < bytes.count {
                made.append(b)
                made.append(bytes[i])
                i += 1
                continue
            }
            if b == 34 {
                quoted = !quoted
            }
            if quoted || (b != 37 && b != 38) {
                made.append(b)
                continue
            }
            var n = 0
            while i < bytes.count && bytes[i] >= 48 && bytes[i] < 58 {
                n = n * 10 + Int(bytes[i]) - 48
                i += 1
            }
            var parts: [String] = []
            if b == 37 {
                let ids = try self.parts(n)
                for id in ids {
                    parts.append("%\(id)")
                }
            } else {
                parts = types[n].leaves
            }
            made += Array(parts.joined(separator: ", ").utf8)
        }
        return String(decoding: made, as: UTF8.self)
    }

    // The global variable `name` for the number `k` of its value.
    func global(_ name: String, _ k: Int) -> String {
        return name.hasSuffix("\"") ? String(name.dropLast()) + ".\(k)\"" : name + ".\(k)"
    }

    mutating func line(_ l: String) throws {
        if l.hasPrefix("    %") {
            let bytes = Array(l.utf8)
            var at = 4
            while bytes[at] != 61 {
                at += 1
            }
            try operation(text(bytes, 4, at - 1), text(bytes, at + 2, bytes.count), l)
        } else if l.hasPrefix("    store @") {
            let bytes = Array(l.utf8)
            var at = bytes.count
            while bytes[at - 1] != 37 {
                at -= 1
            }
            let v = Int(text(bytes, at, bytes.count))!
            if flat(valueTypes[v] ?? "") == nil {
                out.append(try expanded(l))
                return
            }
            let name = text(bytes, 10, at - 3)
            let ids = try parts(v)
            for (k, id) in ids.enumerated() {
                out.append("    store \(global(name, k)), %\(id)")
            }
        } else if l.hasPrefix("global ") {
            let bytes = Array(l.utf8)
            var at = bytes.count
            while bytes[at - 1] != 32 {
                at -= 1
            }
            let type = text(bytes, at, bytes.count)
            guard let t = flat(type) else {
                out.append(l)
                return
            }
            for k in 0..<t.leaves.count {
                out.append("global \(global(text(bytes, 7, at - 2), k)): \(t.leaves[k])")
            }
        } else if l.hasPrefix("b"), l.hasSuffix("):"), let open = l.firstIndex(of: "(") {
            let defs = definitions(String(l[l.index(after: open)...].dropLast(2)))
            out.append(String(l[..<open]) + "(" + defs.joined(separator: ", ") + "):")
        } else {
            out.append(try expanded(l))
        }
    }

    func text(_ bytes: [UInt8], _ from: Int, _ to: Int) -> String {
        return String(decoding: Array(bytes[from..<to]), as: UTF8.self)
    }

    // `[%1 + 8]`
    func slot(_ text: String) -> (Int, Int)? {
        let x = text.split(separator: " ")
        guard x.count == 3, let v = Int(x[0].dropFirst(2)), let offset = Int(x[2].dropLast()) else {
            return nil
        }
        return (v, offset)
    }

    mutating func operation(_ defs: String, _ text: String, _ whole: String) throws {
        let isMake = text.hasPrefix("flat.make")
        if isMake || text.hasPrefix("flat.with ") {
            let d = defs.split(separator: " ")
            let v = Int(d[0].dropFirst().dropLast())!
            let type = String(d[1])
            let t = flat(type)!
            var slots = Array(text.split(separator: " ")[1...])
            var ids: [Int] = []
            if !isMake {
                ids = try parts(Int(slots[0].dropFirst())!)
                slots = Array(slots[1...])
            }
            // What the slots don't fill is zero.
            var filled: [Int: Int] = [:]
            for s in slots {
                let x = s.split(separator: ":")
                let to = t.slots[Int(x[0])!] ?? []
                let from = try parts(Int(x[1].dropFirst())!)
                for k in 0..<to.count where to.count == from.count {
                    filled[to[k]] = from[k]
                }
            }
            for k in 0..<t.leaves.count {
                if let id = filled[k] {
                    if k < ids.count {
                        ids[k] = id
                    } else {
                        ids.append(id)
                    }
                } else if k >= ids.count {
                    ids += zeros([t.leaves[k]])
                }
            }
            values[v] = ids
            valueTypes[v] = type
            return
        }
        if text.hasPrefix("load ") {
            let d = defs.split(separator: " ")
            let v = Int(d[0].dropFirst().dropLast())!
            let type = String(d[1])
            let from = String(text.dropFirst(5))
            if let place = slot(from) {
                let (p, offset) = place
                if let t = flat(valueTypes[p] ?? "") {
                    let all = try parts(p)
                    var ids: [Int] = []
                    for k in t.slots[offset] ?? [] {
                        ids.append(all[k])
                    }
                    let want = leaves(type)
                    values[v] = ids.count == want.count ? ids : zeros(want)
                    valueTypes[v] = type
                    return
                }
                if flat(type) != nil {
                    values[v] = zeros(leaves(type))
                    valueTypes[v] = type
                    return
                }
            } else if flat(type) != nil {
                for (k, x) in define(v, type).enumerated() {
                    out.append("    \(x) = load \(global(from, k))")
                }
                return
            }
        }
        // What it uses comes before what it defines.
        let rest = try expanded(text)
        out.append("    " + definitions(defs).joined(separator: ", ") + " = " + rest)
    }
}
