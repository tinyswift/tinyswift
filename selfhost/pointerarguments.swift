// Arguments for parameters that are C's pointers: `read(fd, &buffer, 8)`,
// `sum([1, 2], 2)` and `puts("text")`. The call moves into a closure that
// gets the pointer. As src/sema/pointer_arguments.rs.

// What a parameter takes.
struct PointerParameter {
    var label = ""
    var optional = false
    // "typed", "raw", "inout" or "other".
    var kind = "other"
    var mutable = false
    // Whether the `T` of an `UnsafePointer<T>` is `UInt8`, or an array.
    var bytes = false
    var array = false
    // The `T`, if it is a number.
    var number: TypeRef? = nil

    var isPointer: Bool {
        return kind == "typed" || kind == "raw"
    }
}

// The library's: `+` stands for a mutable pointer, `b` for bytes, `c` for
// C's text, `r` for a raw pointer, `t` for any other.
let libraryPointers = [
    ("String", "cString:b"), ("Data", "bytes:r count:_"), ("copyMemory", "from:r byteCount:_"), ("append", ":b count:_"),
    ("free", ":+r"), ("realloc", ":+r :_"), ("memcpy", ":+r :r :_"), ("memmove", ":+r :r :_"), ("memset", ":+r :_ :_"), ("memcmp", ":r :r :_"),
    ("strlen", ":c"), ("strncmp", ":c :c :_"), ("strcmp", ":c :c"), ("strdup", ":c"), ("strncpy", ":+c :c :_"),
    ("strcpy", ":+c :c"), ("strcat", ":+c :c"), ("atof", ":c"), ("atol", ":c"), ("atoi", ":c"), ("qsort", ":+r :_ :_ :_"), ("time", ":+t"),
]

let cNumbers = ["CChar", "CUnsignedChar", "CShort", "CInt", "CUnsignedInt", "CLong", "CUnsignedLong", "CFloat", "CDouble"]

func pointerParameter(_ t: TypeRef) -> PointerParameter {
    var out = PointerParameter()
    switch t.kind {
    case .optional(let inner):
        return pointerParameter(inner)
    case .generic(let n, let of):
        if (n == "UnsafePointer" || n == "UnsafeMutablePointer") && of.count == 1 {
            out.kind = "typed"
            out.mutable = n == "UnsafeMutablePointer"
            switch of[0].kind {
            case .name(let n):
                out.bytes = n == "UInt8"
                if numericByName(n) != nil || cNumbers.contains(n) {
                    out.number = of[0]
                }
            case .array:
                out.array = true
            default:
                break
            }
        }
    case .name(let n):
        if n == "UnsafeRawPointer" || n == "UnsafeMutableRawPointer" {
            out.kind = "raw"
            out.mutable = n == "UnsafeMutableRawPointer"
        }
    default:
        break
    }
    return out
}

// The parameters of the functions of `items` that have pointers among them,
// and of others with the same names, by name (for an initializer, its
// type's).
func pointerFunctions(_ items: [Item]) -> [String: [[PointerParameter]]] {
    var all: [String: [[PointerParameter]]] = [:]
    func add(_ name: String, _ f: FuncDecl) {
        var out: [PointerParameter] = []
        for p in f.params {
            var made = pointerParameter(p.type)
            if p.isInout {
                made.kind = "inout"
            }
            made.label = p.label ?? ""
            made.optional = p.defaultValue != nil
            out.append(made)
        }
        all[name, default: []].append(out)
    }
    func addMembers(_ owner: String, _ methods: [FuncDecl]) {
        for m in methods {
            if m.kind == "init" {
                add(owner, m)
            } else if m.kind == "normal" || m.kind == "static" {
                add(m.name, m)
            }
        }
    }
    for item in items {
        switch item {
        case .function(let f):
            add(f.name, f)
        case .typeDecl(let d), .extensionDecl(let d):
            addMembers(d.name, d.body.methods)
        case .enumDecl(let d):
            addMembers(d.name, d.body.methods)
        case .protocolDecl(let d):
            addMembers(d.name, d.funcs)
        default:
            break
        }
    }
    for (name, shown) in libraryPointers {
        var out: [PointerParameter] = []
        for one in shown.split(separator: " ") {
            let parts = one.split(separator: ":", omittingEmptySubsequences: false)
            var made = PointerParameter()
            made.label = String(parts[0])
            let what = String(parts[1])
            made.mutable = what.hasPrefix("+")
            made.bytes = what.hasSuffix("b")
            made.kind = what.hasSuffix("r") ? "raw" : what == "_" ? "other" : "typed"
            out.append(made)
        }
        // (A program's own `memcpy` is used instead.)
        if all[name] == nil || ["String", "Data", "copyMemory", "append"].contains(name) {
            all[name, default: []].append(out)
        }
    }
    return all.filter { $0.value.contains { f in f.contains { $0.isPointer } } }
}

// Whether `e` reads something that a call could change through a pointer.
func readsPlaces(_ e: Expr) -> Bool {
    switch e.kind {
    case .inOut, .typeExpr:
        return false
    case .member(_, let n):
        if n == "self" {
            return false
        }
    case .name, .selfRef, .call:
        return true
    default:
        break
    }
    return children(e).contains { readsPlaces($0) }
}

extension Checker {
    // What `args` are passed to in the functions called `name` that can have
    // them.
    func takingPointers(_ name: String, _ args: [Arg]) -> [[PointerParameter]] {
        var out: [[PointerParameter]] = []
        for f in takePointers[name] ?? [] {
            var taken: [PointerParameter] = []
            var k = 0
            for a in args {
                while k < f.count && f[k].label != a.label && f[k].optional {
                    k += 1
                }
                if k < f.count && f[k].label == a.label {
                    taken.append(f[k])
                    k += 1
                }
            }
            while k < f.count && f[k].optional {
                k += 1
            }
            if taken.count == args.count && k == f.count {
                out.append(taken)
            }
        }
        return out
    }

    // The library's function that makes a pointer of `value`, or "pointer" or
    // "optional" if it is one, but not a raw one.
    mutating func passedAs(_ value: Expr, _ takes: PointerParameter) -> String? {
        if case .inOut(let place) = value.kind {
            guard let t = try? expr(place, nil) else {
                return nil
            }
            return arrayElem(t) != nil && !takes.array ? "__tsWithInoutArray" : "__tsWithInout"
        }
        let raw = takes.kind == "raw"
        if takes.mutable && !raw {
            return nil
        }
        switch value.kind {
        case .null, .closure:
            return nil
        default:
            break
        }
        guard let t = try? expr(value, nil) else {
            return nil
        }
        if case .pointer(let of, let changes) = withoutOptionals(t) ?? t {
            let fits = raw && !same(of, .void) && (changes || !takes.mutable)
            return !fits ? nil : optionalInner(t) != nil ? "optional" : "pointer"
        }
        if takes.mutable {
            return nil
        }
        if same(t, .string) {
            return takes.bytes || raw ? "__tsWithBytes" : "__tsWithText"
        }
        return arrayElem(t) != nil ? "__tsWithArray" : nil
    }

    // Whether a generic function can be given `e`.
    mutating func canBeKept(_ e: Expr) -> Bool {
        guard let t = try? expr(e, nil) else {
            return false
        }
        return functionParts(t) == nil
    }

    // The call of `callee` inside such a closure, if one of its arguments is
    // passed as a pointer. (Another one is then found in the closure.)
    mutating func pointerArguments(_ callee: Callee, _ args: [Arg]) -> (Callee, [Arg])? {
        var name = ""
        switch callee {
        case .name(let n), .method(_, let n):
            name = n
        default:
            return nil
        }
        if takePointers[name] == nil || args.isEmpty || !access.isUser(args[0].value.at) {
            return nil
        }
        var args = args
        var changed = false
        let all = takingPointers(name, args)
        // (Those of `&x` first: they then need not be in a closure.)
        let order = (0..<args.count).filter { isInoutExpr(args[$0].value) } + (0..<args.count).filter { !isInoutExpr(args[$0].value) }
        for i in order {
            guard let takes = all.first(where: { $0[i].isPointer })?[i] else {
                continue
            }
            var value = args[i].value
            let given = isInoutExpr(value)
            if all.contains(where: { $0[i].kind == (given ? "inout" : "other") }) {
                continue
            }
            if case .array = value.kind, let of = takes.number {
                // `[1, 2]` for an `UnsafePointer<Int32>`
                let list = TypeRef(kind: .array(of)).placed(value.at, end: value.end)
                value = Expr.cast(value, "as", list).placed(like: value)
                args[i] = Arg(label: args[i].label, value: value)
            }
            guard let helper = passedAs(value, takes) else {
                continue
            }
            if helper == "__tsWithArray" && name == "String" {
                // (`String(cString: bytes)` looks for the zero itself.)
                continue
            }
            if helper.hasPrefix("__") {
                return (.name(helper), withPointer(callee, args, i, takes, given))
            }
            args[i] = Arg(label: args[i].label, value: asRaw(value, takes, helper == "optional").placed(like: value))
            changed = true
        }
        return changed ? (callee, args) : nil
    }

    // A raw pointer made of the pointer `e`, which may be `nil` if
    // `optional`.
    func asRaw(_ e: Expr, _ takes: PointerParameter, _ optional: Bool) -> Expr {
        let kind = Callee.name(takes.mutable ? "UnsafeMutableRawPointer" : "UnsafeRawPointer")
        if !optional {
            return .call(kind, [unlabeled(e)])
        }
        let body = Stmt(kind: .expr(Expr.call(kind, [unlabeled(.name("$0"))]).placed(like: e)), at: e.at, end: e.end)
        let c = Closure(params: [], implicitParams: true, ret: nil, body: [body], usedParams: 1)
        return .call(.method(e, "map"), [unlabeled(Expr.closure(c).placed(like: e))])
    }

    // The arguments of that function.
    mutating func withPointer(
        _ callee: Callee, _ args: [Arg], _ i: Int, _ takes: PointerParameter, _ given: Bool
    ) -> [Arg] {
        let value = args[i].value
        let pointer = "$pointer\(i)"
        let held = "$values\(i)"
        var changed = args
        var passed = Expr.name(pointer)
        if takes.kind == "raw" {
            passed = .call(.name(takes.mutable ? "UnsafeMutableRawPointer" : "UnsafeRawPointer"), [unlabeled(passed)])
        } else if !takes.mutable {
            passed = .call(.name("UnsafePointer"), [unlabeled(passed)])
        }
        changed[i] = Arg(label: args[i].label, value: passed.placed(like: value))
        var out = [unlabeled(value)]
        var params = [Param(name: pointer, type: nil)]
        if given {
            // (What the other arguments read is read before the call.)
            var early: [Int] = []
            for k in 0..<args.count where k != i && readsPlaces(args[k].value) {
                if canBeKept(args[k].value) {
                    early.append(k)
                }
            }
            var read: [Expr] = []
            for (n, k) in early.enumerated() {
                read.append(args[k].value)
                let one = early.count > 1 ? Expr.field(.name(held), n) : .name(held)
                changed[k] = Arg(label: args[k].label, value: one.placed(like: args[k].value))
            }
            var values = Expr.int(0)
            if read.count == 1 {
                values = read[0]
            } else if read.count > 1 {
                values = .tuple(read.map { _ in "" }, read)
            }
            out.append(unlabeled(values.placed(like: value)))
            params.append(Param(name: held, type: nil))
        }
        var call = Expr.call(callee, changed).placed(like: value)
        if tryDepth > 0 {
            call = Expr.tryExpr("plain", call).placed(like: value)
        }
        let body = Stmt(kind: .expr(call), at: value.at, end: value.end)
        let c = Closure(params: params, implicitParams: false, ret: nil, body: [body])
        out.append(unlabeled(Expr.closure(c).placed(like: value)))
        return out
    }
}
