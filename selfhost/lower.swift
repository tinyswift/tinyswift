// Lowers a checked program to tinyIR, as text the compiler reads
// (`tinyswift build x.tir`): the last step of the self-hosted front end.
//
// The checker's trees have no types, so the lowering keeps the checker, in
// the state it had after the whole program type-checked, and asks it about
// each expression again in the scopes it was written in. Functions are
// lowered when something reaches them, starting from the top-level code.
//
// Unlike the compiler's own lowering, every value is one tinyIR value:
//
// - Numbers, `Bool` and pointers are themselves. An enum without associated
//   values is `2 + the case's index`.
// - Everything else is the address of an object with a reference count (at
//   0), the address of the function that destroys it (at 8) and its slots
//   of 8 bytes (from 16): a struct's or class's stored properties, a tuple's
//   elements, a closure's code and captures. Structs and tuples are copied
//   when a shared one is changed.
// - An enum with associated values is an object holding the case's number
//   and the values, or just the number for a case without any.
// - Strings and arrays have the layout the runtime library uses: count at
//   16, capacity at 24 and items from 32. The empty ones are 0. Numbers and
//   `Bool` in arrays take only the bytes they need, everything else 8.
// - `nil` is 0 for a type whose values are never 0, and 1 for strings,
//   arrays and dictionaries. Optional numbers and nested optionals are
//   objects with one slot. Addresses below 4096 are never objects.
// - A value of type `any P` is the object itself, whose destroying function
//   tells its type; an enum gets an object of its own around it.
//
// Functions borrow their arguments and return owned values. An `inout`
// argument (and the `self` of a mutating method) is handed over and
// returned after the function's result. A thrown error waits in the global
// `$error`, which callers check.

// A value in the function being lowered.
struct Val {
    // Its number, or -1 for `Void`.
    var id: Int
    var ty: Ty
    // Whether whoever holds it must release it.
    var owned = false
    // What a borrowed value depends on: nothing that can change (0), a
    // local variable (1), or memory that calls may change (2).
    var risk = 0
    // Where a borrowed noncopyable value may be moved out of.
    var origin: Slot? = nil
    // Of a noncopyable value: the storage it is part of (see access.swift).
    var storage: Storage? = nil
    // Of a borrowed noncopyable value: the object it is part of, if that is
    // released with it.
    var keeper: Int? = nil
}

let voidVal = Val(id: -1, ty: .void)

// A local variable or parameter.
struct Local {
    let ty: Ty
    let mutable: Bool
    // In an object of its own, shared with the closures that use it.
    let cell: Bool
    // Whether the variable releases its value at the end of its scope.
    let owned: Bool
    // The function it belongs to, and its place in `Frame.env`.
    let frame: Int
    let index: Int
    // "weak": the variable holds the object's weak box. "unowned": it
    // holds the object without counting a reference.
    var ownership = ""
    var name = ""
    // The type of what a local function captures (see flatten.swift).
    var flat = ""
}

// Mirrors one of the checker's scopes.
struct Scope {
    var names: [String: Int] = [:]
    var locals: [Int] = []
    var defers: [[Stmt]] = []
    // How many variables were live when it started, and how many accesses
    // that last for several statements were in progress.
    var start = 0
    var holds = 0
}

struct Block {
    var params = ""
    var lines: [String] = []
    var term = ""
}

// A block that still needs a jump to where control continues, with the
// variables' values there and the value it passes on.
struct Edge {
    let block: Int
    let env: [Int]
    var value = -1
    var dead = false
}

// A loop, `switch` or labeled statement that `break` can leave.
struct Loop {
    let label: String
    // Whether `continue` works on it, and `break` without a label.
    let isLoop: Bool
    let unlabeled: Bool
    // The scopes and variables outside it.
    let scopes: Int
    let depth: Int
    var breaks: [Edge] = []
    var continues: [Edge] = []
}

// Where errors go: the catch clauses of a `do`, or a `try?`.
struct Handler {
    let scopes: Int
    // How many values of `Frame.pending` were there before it.
    let pending: Int
    var edges: [Edge] = []
}

// A function being lowered.
struct Frame {
    let id: Int
    let name: String
    var blocks: [Block] = [Block()]
    var cur = 0
    var next = 0
    // Whether control never gets here.
    var dead = false
    // The live variables, and their values (the object of a `cell`).
    var live: [Int] = []
    var env: [Int] = []
    var loops: [Loop] = []
    var handlers: [Handler] = []
    // The owned values already worked out for the expressions around this
    // one, which are released if it throws.
    var pending: [Val] = []
    // The jumps out of the optional chains around the expression.
    var chains: [[Edge]] = []
    // The scopes outside the function.
    var base = 1
    // The error on its way when a deinitializer starts, or -1.
    var around = -1
    // Captured variables' values here, and in what order a closure's
    // object holds them.
    var captures: [Int: Int] = [:]
    var captured: [Int] = []
    var prologue: [String] = []
    var isClosure = false
    // The names used in closures anywhere in the function.
    var closureNames: [String: Bool] = [:]
    // The result's type, and the variables returned after it.
    var ret = Ty.void
    var finals: [Int] = []
    // Whether the first of them is the value an initializer makes.
    var makesSelf = false
    var isMain = false
    // The error type of `throws(E)`.
    var errorType: Ty? = nil
    // For access.swift: the functions it calls, the accesses noted in it,
    // the calls made during some of them, and whether one is being made.
    var calls: [String: Bool] = [:]
    var accesses: [Int] = []
    var sites: [Site] = []
    var inSite = false
    // The holds in progress (see access.swift), the one that the last
    // statement began, and whether the next `mutableSpan` begins one.
    var held: [Hold] = []
    var begun: Hold? = nil
    var declaresSpan = false
    // For parallel.swift: the functions whose addresses it takes, whether
    // it needs the main thread, the actor it is a member of, and whether a
    // closure uses the variables of the actor `self`. How many closures it
    // has.
    var takes: [String: Bool] = [:]
    var needsMain = false
    var actor: String? = nil
    var usesState = false
    var closures = 0
}

// A function made for a type, by what it does.
struct Helper {
    let kind: String
    let ty: Ty
}

struct StaticWork {
    let owner: String
    let name: String
}

// A function that picks a member by the type of the object it is called on.
struct Dispatcher {
    let name: String
    // "method", "getter", "setter" or "is".
    let kind: String
    let ty: Ty
    let sig: Sig
}

func missing(_ what: String) -> Unsupported {
    return Unsupported(what: what)
}

// A name in tinyIR text.
func irName(_ n: String) -> String {
    for ch in n where ch == " " || ch == "(" || ch == ")" || ch == "," {
        return "@\"\(n)\""
    }
    return isMarked(n) ? "@\"\(n)\"" : "@" + n
}

// The text of a string literal without interpolations.
func literalText(_ e: Expr) -> String? {
    guard case .str(let pieces) = e.kind else {
        return nil
    }
    var out = ""
    for p in pieces {
        guard case .lit(let s) = p else {
            return nil
        }
        out += s
    }
    return out
}

// A string literal in tinyIR text.
func irString(_ s: String) -> String {
    var out = "\""
    for u in s.unicodeScalars {
        switch u.value {
        case 34:
            out += "\\\""
        case 92:
            out += "\\\\"
        case 10:
            out += "\\n"
        case 13:
            out += "\\r"
        case 9:
            out += "\\t"
        case 0..<32, 127:
            out += "\\u{\(String(Int(u.value), radix: 16))}"
        default:
            out += String(Character(u))
        }
    }
    return out + "\""
}

final class Lower {
    var c: Checker
    // The module's name, which nested enum cases are printed with.
    let module: String
    // The modules of the top-level types, in a program of several modules.
    var typeModules: [String: String] = [:]
    var f = Frame(id: 0, name: "")
    // The functions around the closure being lowered.
    var outers: [Frame] = []
    var frames = 0
    // Every local variable so far.
    var locals: [Local] = []
    var scopes: [Scope] = [Scope()]
    // The finished functions, and the globals' text.
    var out: [Code] = []
    var globals: [String] = []
    // The functions to lower, by symbol, and those already asked for.
    var work: [String] = []
    var asked: [String: Bool] = [:]
    var helpers: [Helper] = []
    // Methods of `any P` values and overridden methods: each is a function
    // that picks the method by the object's type, made at the end.
    var dispatchers: [Dispatcher] = []
    // Unqualified `main` scope: every global of the program.
    var allGlobals: [String: VarInfo] = [:]
    // The label of the next statement.
    var nextLabel = ""
    // The case numbers of the subjects of `switch`es, by value.
    var tags: [Int: Int] = [:]
    // Values taken out of their places (see `open`).
    var temps: [Int] = []
    // Values that `Expr.checked` stands for (see `held`).
    var heldValues: [Int: Val] = [:]
    // The functions that a library exports to C (see exports.swift).
    var exports: [CExport] = []
    // The static properties whose values are still to lower.
    var staticWork: [StaticWork] = []
    // The objects of local functions, by `Sig.unique`, and what their
    // functions are called.
    var localFuncs: [String: Int] = [:]
    var localNames: [String: String] = [:]
    // The global variables that `guard` conditions declare, which are
    // released at the end.
    var guardGlobals: [(String, Ty)] = []
    // The ownership of classes' properties, by "Class.property".
    var ownerships: [String: String] = [:]
    // What the closure lowered last captures.
    var lastCaptured: [Int] = []
    // Whether it uses the variables of the actor `self` (see parallel.swift).
    var stateUsed = false
    // Every access noted, numbers for the globals used, and the functions
    // whose addresses are taken (see access.swift).
    var accesses: [Access] = []
    // The program, while its top-level code is lowered.
    var mainItems: [Item] = []
    // The variables that closures may keep, by `Storage.key`, and whether
    // the closure lowered next is only passed to a call.
    var escaped: [String: Bool] = [:]
    var passing = false
    var globalNumbers: [String: Int] = [:]
    var addressed: [String: Bool] = [:]
    // For parallel.swift: whether tasks run on several threads, and what
    // an earlier lowering found out for that; ...
    var parallel = false
    var found = Moves()
    // ... the child tasks, the tasks that start on their actor, the actors
    // that need the main thread and the types marked `@MainActor`.
    var nextTask = TaskKind.none
    var candidates: [String] = []
    var onActor: [String: Bool] = [:]
    var leaky: [String: Bool] = [:]
    var mainTypes: [String: Bool] = [:]
    // Numbers for the static properties, and whether any object has a weak
    // reference.
    var staticNumbers: [String: Int] = [:]
    var usesWeak = false
    // Whether it can use memory-mapped registers.
    var registers = false
    // Whether the program has no heap, and for that (see flatten.swift) the
    // types whose values are several numbers, by their name too, and the
    // global variables that count accesses.
    var flat = false
    var flatTypes: [FlatType] = []
    var flatNumbers: [String: Int] = [:]
    var counters: [String: Bool] = [:]
    // Where the program uses each function or helper, for errors in those
    // of the library.
    var origins: [String: ExprPlace] = [:]
    // The string literals in the function being lowered, by value, and the
    // type of the first parameter of the closure lowered last.
    var literals: [Int: String] = [:]
    var lastEnvironment = ""

    init(_ checker: Checker, _ module: String) {
        c = checker
        self.module = module
        c.declaredSpan = noPlace - 1
        // The checker has seen to who uses what.
        c.access.recording = false
    }

    // ---- types -----------------------------------------------------------

    func info(_ n: String) -> StructInfo {
        return c.structs[n]!
    }

    // An enum none of whose cases has associated values.
    func isPlainEnum(_ n: String) -> Bool {
        let i = info(n)
        if !i.isEnum {
            return false
        }
        for k in i.cases where !k.payload.isEmpty {
            return false
        }
        return true
    }

    // Whether an optional of `t` is an object around the value.
    func isBoxed(_ t: Ty) -> Bool {
        switch t {
        case .int, .double, .bool, .sized, .optional:
            return true
        default:
            return false
        }
    }

    // `nil` for an optional of `t`.
    func nilBits(_ t: Ty) -> Int {
        switch t {
        case .string, .array, .dict:
            return 1
        default:
            return 0
        }
    }

    // Whether an `any P` holds a `t` in a box of its own: a value that is no
    // object which tells its type.
    func isWrapped(_ t: Ty) -> Bool {
        switch t {
        case .string, .character, .bool, .int, .double, .sized, .array, .dict, .optional, .tuple, .function:
            return true
        case .named(let n):
            return info(n).isEnum
        default:
            return false
        }
    }

    // Whether values of `t` are counted references.
    func isCounted(_ t: Ty) -> Bool {
        if flat {
            return false
        }
        switch t {
        case .string, .character, .array, .dict, .function, .tuple, .existential:
            return true
        case .named(let n):
            return !isPlainEnum(n)
        case .optional(let i):
            return isBoxed(i) || isCounted(i)
        default:
            return false
        }
    }

    func irType(_ t: Ty) -> String {
        switch t {
        case .double:
            return "Double"
        case .bool:
            return "Bool"
        case .sized(let n):
            return n
        default:
            return flat && isFlat(t) ? flatType(t) : "Int"
        }
    }

    // Where the first property is in objects of type `t`. Those of classes
    // start with the object's weak box, or 0. An actor's lock follows it.
    func start(_ t: Ty) -> Int {
        if case .named(let n) = t, info(n).isClass {
            return parallel && info(n).isActor ? actorLock + 8 : 24
        }
        return 16
    }

    // "weak", "unowned" or "" for the property `field` of type `n`.
    func ownership(_ n: String, _ field: String) -> String {
        if !info(n).isClass {
            return ""
        }
        let key = n + "." + field
        if let o = ownerships[key] {
            return o
        }
        var from: String? = n
        var out = ""
        while let o = from {
            for d in c.typeMembers[o]?.fields ?? [] where d.name == field {
                out = d.ownership
            }
            from = info(o).superclass
        }
        ownerships[key] = out
        return out
    }

    // ---- instructions ----------------------------------------------------

    func fresh() -> Int {
        f.next += 1
        return f.next - 1
    }

    func emit(_ line: String) {
        f.blocks[f.cur].lines.append("    " + line)
    }

    func op(_ type: String, _ text: String) -> Int {
        let v = fresh()
        emit("%\(v): \(type) = \(text)")
        return v
    }

    func int(_ n: Int) -> Int {
        return op("Int", "const \(n)")
    }

    // The zero of `t`, for values that are never used.
    func zero(_ t: Ty) -> Int {
        switch t {
        case .double, .sized("Float"):
            return op(irType(t), "const 0.0")
        case .bool:
            return op("Bool", "const false")
        default:
            let type = irType(t)
            return op(type, zeroText(type))
        }
    }

    func zeroText(_ type: String) -> String {
        if type.hasPrefix("&") {
            return "flat.make"
        }
        return type == "Double" || type == "Float" ? "const 0.0" : type == "Bool" ? "const false" : "const 0"
    }

    func binary(_ type: String, _ name: String, _ a: Int, _ b: Int) -> Int {
        return op(type, "\(name) %\(a), %\(b)")
    }

    func list(_ vs: [Int]) -> String {
        var parts: [String] = []
        for v in vs {
            parts.append("%\(v)")
        }
        return parts.joined(separator: ", ")
    }

    // The value `v` of type `t`, whose reference a function takes over (an
    // `inout` argument's, or one that it releases): the optimizer must not
    // count on that reference to keep the value any more.
    func handOver(_ v: Int, _ t: Ty) -> Int {
        return isCounted(t) ? op("Int", "take %\(v)") : v
    }

    // A call of a function with results of types `types`.
    func callRaw(_ name: String, _ args: [Int], _ types: [String]) -> [Int] {
        let n = irName(name)
        calls(n)
        usesWeak = usesWeak || name == "$weakBox"
        return callText("call \(n)(\(list(args)))", types)
    }

    func callText(_ text: String, _ types: [String]) -> [Int] {
        var results: [Int] = []
        var defs: [String] = []
        for t in types {
            let v = fresh()
            results.append(v)
            defs.append("%\(v): \(t)")
        }
        emit((defs.isEmpty ? "" : defs.joined(separator: ", ") + " = ") + text)
        return results
    }

    func load(_ t: Ty, _ p: Int, _ offset: Int) -> Int {
        return op(irType(t), "load [%\(p) + \(offset)]")
    }

    func store(_ p: Int, _ offset: Int, _ v: Int) {
        emit("store [%\(p) + \(offset)], %\(v)")
    }

    func check(_ v: Int, _ message: String) {
        emit("check %\(v), \(irString("Fatal error: " + message))")
    }

    // ---- blocks ----------------------------------------------------------

    func newBlock() -> Int {
        f.blocks.append(Block())
        return f.blocks.count - 1
    }

    func terminate(_ text: String) {
        if f.blocks[f.cur].term.isEmpty {
            f.blocks[f.cur].term = "    " + text
        }
    }

    // Code after a jump: nothing reaches it.
    func startDead() {
        f.cur = newBlock()
        f.dead = true
    }

    // Ends the program with "Fatal error: " and `message`.
    func trap(_ message: String) {
        trap(with: "Fatal error: " + message)
    }

    func trap(with text: String) {
        terminate("trap \(irString(text))")
        startDead()
    }

    // Traps with a computed message.
    func trap(_ prefix: String, saying message: Expr) throws {
        let m = hold(try value(message, .string))
        _ = callRaw("rt:_tsTrapSaying", [text(prefix), m.id], [])
        terminate("unreachable")
        startDead()
    }

    func edge(_ value: Int = -1) -> Edge {
        return Edge(block: f.cur, env: f.env, value: value, dead: f.dead)
    }

    // Continues where `edges` meet, with `depth` variables live. The result
    // is the value they pass on, of type `type` if it isn't empty.
    func join(_ edges: [Edge], _ depth: Int, _ type: String = "") -> Int {
        var from: [Edge] = []
        for e in edges {
            if e.dead {
                f.blocks[e.block].term = "    unreachable"
            } else {
                from.append(e)
            }
        }
        let b = newBlock()
        guard let first = from.first else {
            f.cur = b
            f.dead = true
            while f.env.count > depth {
                f.env.removeLast()
            }
            return type.isEmpty ? -1 : op(type, zeroText(type))
        }
        var params: [String] = []
        var args: [[Int]] = []
        for _ in from {
            args.append([])
        }
        var env: [Int] = []
        for k in 0..<depth {
            var differs = false
            for e in from where e.env[k] != first.env[k] {
                differs = true
            }
            if !differs {
                env.append(first.env[k])
                continue
            }
            let p = fresh()
            let l = locals[f.live[k]]
            params.append("%\(p): \(localType(l))")
            for i in 0..<from.count {
                args[i].append(from[i].env[k])
            }
            env.append(p)
        }
        var value = -1
        if !type.isEmpty {
            value = first.value
            var differs = false
            for e in from where e.value != value {
                differs = true
            }
            if differs {
                value = fresh()
                params.append("%\(value): \(type)")
                for i in 0..<from.count {
                    args[i].append(from[i].value)
                }
            }
        }
        for i in 0..<from.count {
            f.blocks[from[i].block].term = "    jump b\(b)" + (args[i].isEmpty ? "" : "(\(list(args[i])))")
        }
        f.blocks[b].params = params.joined(separator: ", ")
        f.cur = b
        f.dead = false
        f.env = env
        return value
    }

    // Branches on `v`: goes on where it is true, and gives the jump for
    // where it is false.
    func branch(_ v: Int) -> Edge {
        let yes = newBlock()
        let no = newBlock()
        terminate("branch %\(v), b\(yes), b\(no)")
        f.cur = yes
        return Edge(block: no, env: f.env, dead: f.dead)
    }

    // Goes on at `e`.
    func resume(_ e: Edge) {
        f.cur = e.block
        f.env = e.env
        f.dead = e.dead
    }

    // ---- references ------------------------------------------------------

    func retain(_ v: Int) {
        emit("call @$retain(%\(v))")
    }

    func release(_ v: Int) {
        calls("@$release")
        emit("call @$release(%\(v))")
    }

    // `v`, owned.
    func own(_ v: Val) -> Val {
        var x = v
        if flat {
            // Nothing is counted, or destroyed.
        } else if !v.owned, let o = v.origin {
            writeSlot(o, zero(v.ty))
        } else if !v.owned && isCounted(v.ty) {
            retain(v.id)
        }
        if let k = v.keeper {
            release(k)
        }
        x.owned = true
        x.risk = 0
        x.origin = nil
        x.keeper = nil
        return x
    }

    func drop(_ v: Val) {
        if v.owned && isCounted(v.ty) {
            release(v.id)
        } else if let k = v.keeper {
            release(k)
        }
    }

    // `v`, kept alive while other code runs.
    func hold(_ v: Val) -> Val {
        if c.isNoncopyable(v.ty) {
            // Nothing else can change it.
            return borrowed(v)
        }
        return v.owned || v.risk == 0 ? v : own(v)
    }

    // `v`, which is not to be moved out of its place.
    func borrowed(_ v: Val) -> Val {
        var x = v
        x.origin = nil
        return x
    }

    // `v`, read from `place`: a noncopyable value may be moved out of it.
    func movable(_ v: Val, _ place: Slot) -> Val {
        var x = v
        if c.isNoncopyable(v.ty) {
            x.origin = place
        }
        return x
    }

    // A new object with `slots` (which it takes over), destroyed by the
    // function `destroy`.
    func object(_ destroy: String, _ slots: [Int]) -> Int {
        let p = callRaw("rt:_tsAlloc", [int(16 + 8 * slots.count)], ["Int"])[0]
        store(p, 0, int(1))
        store(p, 8, address(destroy))
        for k in 0..<slots.count {
            store(p, 16 + 8 * k, slots[k])
        }
        return p
    }

    func address(_ function: String) -> Int {
        let n = irName(function)
        addressed[n] = true
        if !n.contains("$destroy") {
            f.takes[n] = true
        }
        return op("Int", "addr \(n)")
    }

    // The function `kind` does for type `t`.
    func helper(_ kind: String, _ t: Ty) -> String {
        let name = "$\(kind):\(display(t))"
        if asked[name] == nil {
            asked[name] = true
            origins[name] = c.access.place
            helpers.append(Helper(kind: kind, ty: t))
        }
        return name
    }

    // The slot at `offset` of the object `base`, which `holder` keeps
    // alive (if it isn't `base` itself). `changes`: other code may change it.
    func slot(_ base: Val, _ offset: Int, _ t: Ty, _ changes: Bool, _ holder: Val? = nil) -> Val {
        var v = movable(Val(id: load(t, base.id, offset), ty: t), .memory(base.id, offset))
        let held = holder ?? base
        if c.isNoncopyable(t), !flat, held.keeper != nil || (held.owned && !c.isNoncopyable(held.ty) && isCounted(held.ty)) {
            // It stays in the object, which is released after its use.
            v.keeper = held.keeper ?? held.id
            return v
        }
        if held.owned || held.keeper != nil {
            v = own(v)
            drop(held)
            return v
        }
        v.risk = changes ? 2 : base.risk
        v.storage = base.storage
        return v
    }

    // ---- optionals and conversions ---------------------------------------

    func nilValue(_ inner: Ty) -> Val {
        let t = Ty.optional(inner)
        return Val(id: flat ? zero(t) : int(nilBits(inner)), ty: t, owned: true)
    }

    func wrap(_ v: Val) -> Val {
        let t = Ty.optional(v.ty)
        if !flat && !isBoxed(v.ty) {
            return Val(id: v.id, ty: t, owned: v.owned, risk: v.risk, origin: v.origin)
        }
        let x = own(v)
        return Val(id: make(t, [x.id]), ty: t, owned: true)
    }

    // Whether the optional `v` holds a value.
    func isSome(_ v: Val) -> Int {
        if flat {
            return op("Bool", "load [%\(v.id) + 8]")
        }
        let inner = optionalInner(v.ty) ?? .void
        return binary("Bool", "ne", v.id, int(nilBits(inner)))
    }

    // The value in the optional `v`, which holds one.
    func payload(_ v: Val) -> Val {
        let inner = optionalInner(v.ty)!
        if flat || isBoxed(inner) {
            return slot(v, 16, inner, false)
        }
        return Val(id: v.id, ty: inner, owned: v.owned, risk: v.risk, origin: v.origin, keeper: v.keeper)
    }

    // What the getter `name` gives, of type `t`.
    func callGetter(_ name: String, _ ids: [Int], _ t: Ty) -> Val {
        let r = callRaw(name, ids, resultTypes(t, []))
        return r.isEmpty ? voidVal : Val(id: r[0], ty: t, owned: true)
    }

    // `v` as a value: `()` if there is none.
    func asValue(_ v: Val) -> Val {
        if case .void = v.ty {
            return Val(id: make(unitType, []), ty: unitType, owned: true)
        }
        return v
    }

    // `v` as a `want`, as the checker's `convertible` allows.
    func coerce(_ v: Val, _ want: Ty) throws -> Val {
        var x = v
        if same(v.ty, want) {
            return v
        }
        if case .void = v.ty {
            return try coerce(asValue(v), want)
        }
        if case .string = want, c.isSubstring(v.ty) {
            return try lower(.member(held(v), "description"), want)
        }
        if case .named(let n) = v.ty, isPathType(c.genericBase(n)), let made = c.pathConversion(held(v), v.ty, want) {
            return try lower(made, want)
        }
        if c.fittingFunction(v.ty, want) {
            return try lower(c.fittedFunction(held(v), v.ty), want)
        }
        if c.fittingTuple(v.ty, want) {
            return try lower(c.fittedTuple(held(v), v.ty, want), want)
        }
        if c.fittingCollection(v.ty, want) {
            return try lower(c.fittedCollection(held(v), want), want)
        }
        if let property = c.superBound(v.ty, want) {
            return try coerce(try lower(.member(held(v), property), nil), want)
        }
        if !c.implicitNames.isEmpty, let inner = optionalInner(v.ty), !c.convertible(v.ty, want) {
            // Of something declared `T!`.
            check(isSome(v), "Unexpectedly found nil while unwrapping an Optional value")
            return try coerce(payload(v), want)
        }
        switch want {
        case .optional(let inner):
            if case .null = v.ty {
                return nilValue(inner)
            }
            if let have = optionalInner(v.ty), c.erasable(have, inner) || c.fittingCollection(have, inner) {
                // What an optional holds, as an `any P`.
                let depth = f.env.count
                let held = own(v)
                let no = branch(isSome(held))
                let yes = edge(own(wrap(try coerce(payload(held), inner))).id)
                resume(no)
                return Val(id: join([yes, edge(nilValue(inner).id)], depth, irType(want)), ty: want, owned: true)
            }
            if case .optional(let have) = v.ty, !same(have, inner), !c.convertible(v.ty, inner) {
                // `Sub?` as `Super?`.
                if flat || isBoxed(have) || isBoxed(inner) || nilBits(have) != nilBits(inner) {
                    throw missing("optional conversions")
                }
                if case .existential = inner, isWrapped(have) {
                    throw missing("optional conversions")
                }
                x.ty = want
                return x
            }
            return wrap(try coerce(v, inner))
        case .existential:
            if isWrapped(v.ty) {
                try allocates("wrapping a value in an 'any' type")
                try c.instantiateExtended(v.ty)
                let held = own(v)
                return Val(id: object(helper("destroyAny", v.ty), [held.id]), ty: want, owned: true)
            }
        case .tuple(_, let wants):
            if case .tuple(_, let haves) = v.ty, !sameTypes(haves, wants) {
                var slots: [Int] = []
                for k in 0..<wants.count {
                    let element = Val(id: load(haves[k], v.id, 16 + 8 * k), ty: haves[k], risk: 1)
                    slots.append(own(try coerce(element, wants[k])).id)
                }
                drop(v)
                return Val(id: make(want, slots), ty: want, owned: true)
            }
        default:
            break
        }
        x.ty = want
        return x
    }

    // ---- scopes and variables --------------------------------------------

    func push() {
        c.scopes.append([:])
        scopes.append(Scope(start: f.env.count, holds: f.held.count))
    }

    // Leaves the innermost scope.
    func pop() throws {
        if !f.dead {
            try unwind(scopes.count - 1)
        }
        let s = scopes.removeLast()
        c.scopes.removeLast()
        while f.env.count > s.start {
            f.env.removeLast()
        }
        while f.live.count > s.start {
            f.live.removeLast()
        }
        while f.held.count > s.holds {
            f.held.removeLast()
        }
    }

    // Runs what leaving all but the outermost `depth` scopes runs.
    func unwind(_ depth: Int) throws {
        var k = scopes.count - 1
        while k >= depth {
            let s = scopes[k]
            if !s.defers.isEmpty {
                let saved = scopes
                let savedNames = c.scopes
                scopes = Array(scopes[0...k])
                scopes[k].defers = []
                c.scopes = Array(c.scopes[0...k])
                for body in s.defers.reversed() {
                    try block(body)
                }
                scopes = saved
                c.scopes = savedNames
            }
            for uid in s.locals.reversed() {
                let l = locals[uid]
                if l.cell {
                    release(f.env[l.index])
                } else if l.owned && isCounted(l.ty) {
                    release(f.env[l.index])
                }
            }
            k -= 1
        }
    }

    // Declares the variable `name`, which takes `value` over.
    func declare(_ name: String, _ value: Val, _ mutable: Bool) throws {
        if name == "_" {
            drop(value)
            return
        }
        if scopes.count == 1 {
            try c.declare(name, value.ty, mutable)
            globals.append("global \(irName(name)): \(irType(value.ty))")
            emit("store \(irName(name)), %\(own(value).id)")
            return
        }
        c.scopes[c.scopes.count - 1][name] = VarInfo(ty: value.ty, mutable: mutable)
        _ = local(name, value, mutable)
    }

    // A local variable the checker does not know about by this name.
    func local(_ name: String, _ value: Val, _ mutable: Bool) -> Int {
        let cell = mutable && f.closureNames[name] != nil
        var v = value
        if mutable || value.risk > 0 || value.origin != nil {
            v = own(value)
        }
        if cell && !flat {
            v.id = object(helper("destroyCell", v.ty), [v.id])
        }
        let uid = locals.count
        locals.append(
            Local(ty: value.ty, mutable: mutable, cell: cell, owned: v.owned, frame: f.id, index: f.env.count,
                name: name))
        f.live.append(uid)
        f.env.append(v.id)
        scopes[scopes.count - 1].locals.append(uid)
        if !name.isEmpty {
            scopes[scopes.count - 1].names[name] = uid
        }
        return uid
    }

    // The local variable called `name`, if any.
    func localNamed(_ name: String) -> Int? {
        var k = scopes.count - 1
        while k >= 1 {
            if let uid = scopes[k].names[name] {
                return uid
            }
            k -= 1
        }
        return nil
    }

    // What the variable's place in this function holds: its value, or its
    // object if it is shared with closures. A closure loads the captured
    // variables it uses from its object at the start.
    func raw(_ uid: Int) -> Int {
        let l = locals[uid]
        if l.frame == f.id {
            return f.env[l.index]
        }
        if let v = f.captures[uid] {
            return v
        }
        let v = fresh()
        f.prologue.append("    %\(v): \(localType(l)) = load [%0 + \(24 + 8 * f.captured.count)]")
        f.captures[uid] = v
        f.captured.append(uid)
        return v
    }

    func read(_ uid: Int) -> Val {
        let l = locals[uid]
        let v = raw(uid)
        if l.ownership == "weak" {
            return Val(id: callRaw("$weakRead", [v], ["Int"])[0], ty: l.ty, owned: true)
        }
        if l.cell {
            return movable(Val(id: load(l.ty, v, 16), ty: l.ty, risk: 2), .local(uid))
        }
        let x = Val(id: v, ty: l.ty, risk: l.mutable ? 1 : 0)
        return l.owned ? movable(x, .local(uid)) : x
    }

    // Replaces a variable's value, without releasing the old one.
    func write(_ uid: Int, _ v: Int) {
        let l = locals[uid]
        if l.cell {
            store(raw(uid), 16, v)
        } else if l.frame != f.id {
            // A closure that consumes what it captured.
            _ = raw(uid)
            store(0, 24 + 8 * f.captured.firstIndex(of: uid)!, v)
        } else {
            f.env[l.index] = v
        }
    }

    // ---- functions -------------------------------------------------------

    // Asks for the function `symbol`.
    func need(_ symbol: String) -> String {
        if asked[symbol] == nil {
            asked[symbol] = true
            origins[symbol] = c.access.place
            work.append(symbol)
        }
        return symbol
    }

    func begin(_ name: String) {
        frames += 1
        f = Frame(id: frames, name: name)
        tags = [:]
        literals = [:]
    }

    // Writes the current function out. Its first `params.count` values are
    // its parameters.
    func finish(_ params: [String], _ results: [String]) {
        var defs: [String] = []
        for k in 0..<params.count {
            defs.append("%\(k): \(params[k])")
        }
        f.blocks[0].params = defs.joined(separator: ", ")
        let name = irName(f.name)
        var lines = ["func \(name)(\(params.joined(separator: ", "))) -> (\(results.joined(separator: ", "))) {"]
        for k in 0..<f.blocks.count {
            let b = f.blocks[k]
            lines.append("b\(k)" + (b.params.isEmpty ? "" : "(\(b.params))") + ":")
            if k == 0 {
                lines += f.prologue
            }
            lines += b.lines
            lines.append(b.term.isEmpty ? "    unreachable" : b.term)
        }
        lines.append("}\n")
        out.append(Code(name: name, lines: lines, next: f.next, calls: f.calls, accesses: f.accesses, sites: f.sites,
            takes: f.takes, needsMain: f.needsMain, actor: f.actor))
    }

    // The types a function returns: its result, then the variables handed
    // back.
    func resultTypes(_ ret: Ty, _ finals: [Ty]) -> [String] {
        var out: [String] = []
        if case .void = ret {
        } else {
            out.append(irType(ret))
        }
        for t in finals {
            out.append(irType(t))
        }
        return out
    }

    // Sets the checker up for code of type `owner`.
    func enterContext(_ owner: String?, _ types: [String: Ty]) {
        c.typeParams = types
        c.genericsOK = true
        c.resolveSelf = owner
        c.selfType = nil
        c.staticCtx = nil
        c.selfMutating = false
        c.inInit = false
        c.standsForInit = false
        c.direct = ""
        c.ret = nil
        c.throwCtx = [ThrowCtx(kind: "doAll")]
        c.tryDepth = 1
        c.awaitDepth = 1
        c.optDepth = 1
        c.asyncCtx = [true]
        c.scopes = [allGlobals, [:]]
        scopes = [Scope(), Scope()]
    }

    func lowerFunction(_ symbol: String) throws {
        let b = c.bodies[symbol]!
        let d = b.decl
        enterContext(b.owner, b.types)
        c.current = d.nameAt
        c.function = functionName(d)
        c.standsForInit = isNamed(d.name, failableName)
        let sig = d.kind == "deinit" ? b.sig : try c.signature(d, b.owner)
        begin(symbol)
        f.needsMain = d.mainActor
        var onActor = false
        if let o = b.owner {
            f.needsMain = f.needsMain || (d.kind != "deinit" && onMainActor(o))
            if isActor(o) {
                f.actor = o
                onActor = parallel && !d.nonisolated && (["normal", "getter", "setter"].contains(d.kind) || (d.kind == "init" && d.isAsync))
            }
        }
        var names = c.delaying
        closureNames(d.body, false, &names)
        f.closureNames = names
        if let t = sig.throwsType, case .named = t {
            f.errorType = t
        }
        var params: [String] = []
        let isInit = d.kind == "init"
        let delegates = c.delegatesIn(d)
        let isStatic = d.kind == "static" || d.kind == "staticGetter"
        var finals: [Int] = []
        var this: Val? = nil
        var returnsSelf = false
        c.staticCtx = c.staticOf(b.owner)
        if let o = b.owner {
            if isStatic {
                c.staticCtx = o
            } else {
                let me = c.selfTypeOf(o)
                let isClass = info(o).isClass
                c.selfType = o
                c.inInit = isInit
                c.direct = c.directIn(d)
                let changes = !isClass && (sig.isMutating || isInit || (d.kind == "setter" && info(o).noncopyable))
                c.selfMutating = sig.isMutating || changes
                if isInit && !isClass {
                    // Filled in below, once the parameters have their numbers.
                } else {
                    params.append(irType(me))
                    this = Val(id: fresh(), ty: me, owned: changes || sig.consumingSelf)
                    returnsSelf = changes
                }
            }
        }
        var values: [Int] = []
        for t in sig.params {
            params.append(irType(t))
            values.append(fresh())
        }
        if var v = this {
            v.id = v.owned ? handOver(v.id, v.ty) : v.id
            let uid = local("self", v, v.owned)
            if returnsSelf {
                finals.append(uid)
            }
        }
        if isInit, let o = b.owner, !info(o).isClass {
            // Another initializer gives the defaults if this one calls it.
            finals.append(local("self", delegates ? unset(o) : try blank(o, d.params), true))
            f.makesSelf = true
        }
        for k in 0..<d.params.count {
            let p = d.params[k]
            var v = Val(id: values[k], ty: sig.params[k], owned: p.isInout || (k < sig.owned.count && sig.owned[k]))
            v.id = v.owned ? handOver(v.id, v.ty) : v.id
            if p.isInout {
                c.scopes[1][p.name] = VarInfo(ty: v.ty, mutable: true)
                finals.append(local(p.name, v, true))
            } else {
                try declare(p.name, v, p.convention == "consuming")
            }
            c.implicitVariable(p.name, p.type)
        }
        // Those are returned instead of released.
        for uid in finals {
            scopes[1].locals.removeAll { $0 == uid }
        }
        f.finals = finals
        f.ret = isInit ? .void : sig.ret
        c.ret = f.ret
        if isInit, !delegates, let o = b.owner, info(o).isClass {
            _ = callRaw(helper("defaults", .named(o)), [raw(localNamed("self")!)], [])
        }
        if d.kind == "deinit" {
            // An error may be on its way while objects end.
            f.around = takeError().id
        }
        var code = d.body
        if isInit, let o = b.owner {
            code = try c.followInit(d, o).1
        }
        try body(onActor ? locked(code, f.ret) : code)
        try leave(voidVal)
        var types: [Ty] = []
        for uid in finals {
            types.append(locals[uid].ty)
        }
        finish(params, resultTypes(f.ret, types))
    }

    // Calls `init()` of class `n` on the object `p`.
    func initialize(_ n: String, _ p: Int) {
        for s in info(n).inits where s.labels.isEmpty && !s.symbol.isEmpty {
            _ = callRaw(need(s.symbol), [p], [])
            return
        }
        _ = callRaw(helper("setup", .named(n)), [p], [])
    }

    // A function's statements. A single expression is its result.
    func body(_ stmts: [Stmt]) throws {
        if stmts.count == 1, case .expr(let e) = stmts[0].kind, !c.neverReturns(e) {
            if case .void = f.ret {
            } else {
                try stmt(.returnStmt(e))
                return
            }
        }
        try statements(same(f.ret, .void) ? stmts : returningBranches(stmts))
    }

    // Returns `v` (an owned value, or nothing), or throws `error`. An
    // initializer that `failed` lets go of the properties it has set.
    func leave(_ v: Val, _ error: Int = -1, failed: Bool = false) throws {
        if f.dead {
            terminate("unreachable")
            return
        }
        let env = f.env
        try unwind(f.base)
        let thrown = error >= 0 ? error : f.around
        if thrown >= 0 {
            storeError(thrown)
        }
        var results: [Int] = []
        if v.id >= 0 {
            results.append(v.id)
        } else if case .void = f.ret {
        } else {
            results.append(zero(f.ret))
        }
        for uid in f.finals {
            let l = locals[uid]
            let x = read(uid)
            if l.cell {
                store(raw(uid), 16, zero(l.ty))
                release(raw(uid))
            }
            if failed && f.makesSelf && uid == f.finals[0] {
                drop(Val(id: x.id, ty: l.ty, owned: true))
                results.append(zero(l.ty))
                continue
            }
            results.append(x.id)
        }
        terminate(results.isEmpty ? "return" : "return \(list(results))")
        f.env = env
        startDead()
    }

    // Whether an initializer with `params` is the memberwise one of the
    // noncopyable struct `n`, whose argument gives the default of `field`.
    func takesDefault(_ params: [FuncParam], _ n: String, _ field: String) -> Bool {
        guard let p = params.first(where: { $0.name == field }), p.defaultValue != nil, p.at != noPlace else {
            return false
        }
        return (c.typeMembers[n]?.fields ?? []).contains { $0.name == field && $0.at == p.at }
    }

    // A struct whose properties have their default values, or a new enum
    // value to be set. (`params`: those of the initializer that gets it.)
    func blank(_ n: String, _ params: [FuncParam]) throws -> Val {
        if c.builtinSelf(n) != nil {
            return unset(n)
        }
        let t = Ty.named(n)
        let i = info(n)
        if i.isEnum {
            return Val(id: zero(t), ty: t, owned: true)
        }
        var slots: [Int] = []
        for k in 0..<i.fields.count {
            if takesDefault(params, n, i.fields[k].name) {
                slots.append(optionalInner(i.fields[k].ty!).map { nilValue($0).id } ?? zero(i.fields[k].ty!))
            } else {
                slots.append(try defaultValue(n, i.fields[k]).id)
            }
        }
        return Val(id: make(t, slots), ty: t, owned: true)
    }

    // A struct whose properties hold nothing yet.
    func unset(_ n: String) -> Val {
        let t = c.selfTypeOf(n)
        if info(n).isEnum || c.builtinSelf(n) != nil {
            return Val(id: zero(t), ty: t, owned: true)
        }
        var slots: [Int] = []
        for field in info(n).fields {
            slots.append(zero(field.ty!))
        }
        return Val(id: make(t, slots), ty: t, owned: true)
    }

    // What a stored property of type `n` holds before it is initialized.
    func defaultValue(_ n: String, _ field: FieldInfo) throws -> Val {
        let t = field.ty!
        // The class that declares it.
        var from: String? = n
        while let o = from {
            for d in c.typeMembers[o]?.fields ?? [] where d.name == field.name {
                if let e = d.defaultValue {
                    let saved = (c.typeParams, c.selfType, c.staticCtx, c.inInit, c.resolveSelf, c.function)
                    c.typeParams = c.typeMembers[o]!.params
                    c.selfType = nil
                    c.resolveSelf = o
                    c.function = plainMessage(o)
                    c.staticCtx = nil
                    c.inInit = false
                    let v = own(try value(e, t))
                    (c.typeParams, c.selfType, c.staticCtx, c.inInit, c.resolveSelf, c.function) = saved
                    return v
                }
            }
            from = info(o).superclass
        }
        if case .optional(let inner) = t {
            return nilValue(inner)
        }
        return Val(id: zero(t), ty: t, owned: true)
    }

    // The function that works out a static property's value when it is first
    // used.
    func lowerStatic(_ s: StaticWork) throws {
        enterContext(nil, [:])
        c.staticCtx = s.owner
        let name = s.owner + "." + s.name
        begin("$init:" + name)
        let number = staticNumbers[name]!
        var first: Edge
        if parallel {
            let ours = callRaw("c:ts_par_once", [int(number)], ["Int"])[0]
            first = branch(binary("Bool", "ne", ours, int(0)))
        } else {
            let done = op("Bool", "load \(irName("$done:" + name))")
            first = branch(op("Bool", "not %\(done)"))
            emit("store \(irName("$done:" + name)), %\(op("Bool", "const true"))")
        }
        let d = c.staticDecls[name]!
        var names = c.delaying
        closureNames(d.value, false, &names)
        f.closureNames = names
        let v = own(try value(d.value, info(s.owner).statics[s.name]!.ty))
        emit("store \(irName(name)), %\(v.id)")
        if parallel {
            _ = callRaw("c:ts_par_once_done", [int(number)], [])
        }
        let last = edge()
        _ = join([first, last], 0)
        terminate("return")
        finish([], [])
    }

    // ---- errors ----------------------------------------------------------

    // Checks for an error after a call that may throw.
    // `made` is a new value whose initializer was called.
    func checkError(_ made: Val? = nil) throws {
        let e = loadError()
        let bad = branch(binary("Bool", "eq", e, int(0)))
        let good = edge()
        resume(bad)
        if let v = made {
            drop(v)
        }
        try propagate()
        resume(good)
    }

    // Keeps the value `v` in mind while others are worked out. Returns it.
    func wait(_ v: Val) -> Val {
        f.pending.append(v)
        return v
    }

    // Forgets the values kept in mind since there were `n`.
    func forget(_ n: Int) {
        while f.pending.count > n {
            f.pending.removeLast()
        }
    }

    // Goes to the code that handles the error in `$error`.
    func propagate() throws {
        if f.dead {
            return
        }
        var k = f.pending.count
        while k > f.handlers.last?.pending ?? 0 {
            k -= 1
            drop(f.pending[k])
        }
        // What `defer` blocks throw and catch meanwhile is theirs.
        let from = f.handlers.last?.scopes ?? f.base
        let defers = scopes[min(from, scopes.count)...].contains { !$0.defers.isEmpty }
        if let h = f.handlers.last {
            let error = defers ? takeError().id : -1
            try unwind(h.scopes)
            if defers {
                storeError(error)
            }
            f.handlers[f.handlers.count - 1].edges.append(edge())
            startDead()
        } else if f.isMain {
            trap("Error raised at top level")
        } else {
            try leave(voidVal, defers ? takeError().id : -1, failed: true)
        }
    }

    // ---- the program -----------------------------------------------------

    func program(_ declared: [Item]) throws -> String {
        let items = adoptComparisons(declared)
        let sources = c.access.sources
        for item in items where sources.hasDependencies {
            switch item {
            case .typeDecl(let d):
                typeModules[d.name] = sources.moduleAt(d.nameAt)
            case .enumDecl(let d):
                typeModules[d.name] = sources.moduleAt(d.nameAt)
            default:
                break
            }
        }
        globals.append("global @$error: Int")
        allGlobals = c.scopes[0]
        c.function = ""
        enterContext(nil, [:])
        c.scopes = [[:]]
        scopes = [Scope()]
        begin("main")
        f.isMain = true
        f.base = 0
        var names = c.delaying
        var stmts: [Stmt] = []
        for item in items {
            switch item {
            case .statement(let s):
                stmts.append(s)
            case .typeDecl(let d) where d.mainActor:
                mainTypes[d.name] = true
            case .enumDecl(let d) where d.mainActor:
                mainTypes[d.name] = true
            default:
                break
            }
        }
        closureNames(stmts, false, &names)
        f.closureNames = names
        mainItems = items
        try statements(stmts)
        mainItems = []
        if !f.dead {
            try unwind(0)
            for (n, t) in guardGlobals.reversed() where isCounted(t) {
                release(op("Int", "load \(irName(n))"))
            }
        }
        terminate("return")
        finish([], [])
        for (n, v) in allGlobals where c.scopes[0][n] == nil {
            c.scopes[0][n] = v
        }
        allGlobals = c.scopes[0]
        for e in exports {
            lowerExport(e)
        }
        var dispatched = -1
        var dispatchText: [Code] = []
        while true {
            while !work.isEmpty || !helpers.isEmpty || !staticWork.isEmpty {
                if let s = staticWork.popLast() {
                    try lowerStatic(s)
                } else if let symbol = work.popLast() {
                    c.access.place = origins[symbol]!
                    try lowerFunction(symbol)
                } else if let h = helpers.popLast() {
                    c.access.place = origins["$\(h.kind):\(display(h.ty))"]!
                    try lowerHelper(h)
                }
            }
            // New types may conform to the protocols already dispatched on.
            if dispatched == asked.count {
                break
            }
            dispatched = asked.count
            let finished = out.count
            for k in 0..<dispatchers.count {
                try lowerDispatcher(dispatchers[k])
            }
            dispatchText = Array(out[finished...])
            out = Array(out[..<finished])
        }
        out += dispatchText
        placeChecks()
        var text = globals
        text.append("")
        if flat {
            text = try flattened(text)
        }
        for code in out {
            text += flat ? try flattened(code.lines) : code.lines
        }
        if parallel {
            text += [
                "func @$usesWeak() -> (Bool) {", "b0:", "    %0: Bool = const \(usesWeak)", "    return %0", "}", "",
            ]
        }
        return text.joined(separator: "\n")
    }
}

// Whether a name in a closure of `stmts` (or in all of them, with
// `inside`) may be a variable that the closure shares. `out` starts with
// `f(` for the functions `f` that have `@autoclosure` parameters, and with
// `f(&` for those that take pointers.
func closureNames(_ stmts: [Stmt], _ inside: Bool, _ out: inout [String: Bool]) {
    for s in stmts {
        closureNames(s, inside, &out)
    }
}

func closureNames(_ s: Stmt, _ inside: Bool, _ out: inout [String: Bool]) {
    switch s.kind {
    case .localFunc(let f):
        for p in f.params {
            if let d = p.defaultValue {
                closureNames(d, inside, &out)
            }
        }
        closureNames(f.body, true, &out)
        return
    case .labeled(_, let inner):
        closureNames(inner, inside, &out)
        return
    case .switchStmt(_, let cases):
        for c in cases {
            for p in c.patterns {
                closureNames(p, inside, &out)
            }
        }
    case .doCatch(_, let catches):
        for c in catches {
            if let p = c.pattern {
                closureNames(p, inside, &out)
            }
            if let g = c.guardExpr {
                closureNames(g, inside, &out)
            }
        }
    default:
        break
    }
    let (es, bs) = stmtParts(s)
    for e in es {
        closureNames(e, inside, &out)
    }
    for b in bs {
        closureNames(b, inside, &out)
    }
}

func closureNames(_ p: Pattern, _ inside: Bool, _ out: inout [String: Bool]) {
    switch p.kind {
    case .expr(let e):
        closureNames(e, inside, &out)
    case .range(let a, let b, _):
        closureNames(a, inside, &out)
        closureNames(b, inside, &out)
    case .enumCase(_, _, _, let subs), .tuple(let subs):
        for s in subs {
            closureNames(s, inside, &out)
        }
    case .optionalSome(let s), .cast(let s, _):
        closureNames(s, inside, &out)
    default:
        break
    }
}

func closureNames(_ e: Expr, _ inside: Bool, _ out: inout [String: Bool]) {
    switch e.kind {
    case .name(let n):
        if inside {
            // It may be a property of `self` too.
            out[n] = true
            out["self"] = true
        }
        return
    case .selfRef:
        if inside {
            out["self"] = true
        }
        return
    case .closure(let c):
        for v in c.captureValues {
            closureNames(v, inside, &out)
        }
        closureNames(c.body, true, &out)
        return
    case .call(let callee, let args):
        var name = ""
        if case .name(let n) = callee {
            name = n
        } else if case .method(_, let n) = callee {
            name = n
        }
        if inside, case .name = callee {
            out[name] = true
            out["self"] = true
        }
        if out[name + "("] != nil {
            for a in args {
                changedNames(a.value, &out)
            }
        }
        // All but one of several `&x` that become pointers move into a
        // closure.
        if out[name + "(&"] != nil && args.filter({ isInoutExpr($0.value) }).count > 1 {
            for a in args where isInoutExpr(a.value) {
                changedNames(a.value, &out)
                out["self"] = true
            }
        }
    default:
        break
    }
    for x in children(e) {
        closureNames(x, inside, &out)
    }
}

// The variables that `e`, which an `@autoclosure` parameter may get, can
// change: those before a method's name, or after `&`.
func changedNames(_ e: Expr, _ out: inout [String: Bool]) {
    var place: Expr? = nil
    if case .call(.method(let base, _), _) = e.kind {
        place = base
    } else if case .inOut(let x) = e.kind {
        place = x
    }
    while let p = place {
        switch p.kind {
        case .name(let n):
            out[n] = true
            place = nil
        case .member(let base, _), .field(let base, _), .subscriptExpr(let base, _), .force(let base), .paren(let base):
            place = base
        default:
            place = nil
        }
    }
    for x in children(e) {
        changedNames(x, &out)
    }
}
