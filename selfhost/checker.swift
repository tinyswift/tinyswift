// The tinyswift type checker, ported from src/sema.rs to tinyswift itself:
// step 3 of the self-hosting study (see README.md here). It covers the
// scalar core of the language: Int, Double, Bool and String values,
// optionals and arrays of them, global functions, structs, enums and
// `switch`, classes with single inheritance, protocols and extensions,
// and the statements and operators on those. On anything else it gives up
// ("skip"), so that `tests/selfhost.rs` can compare its verdict, "ok" or the
// first error with its line and column, with the Rust checker's on every
// file it does cover.

indirect enum Ty {
    case int
    case double
    case bool
    case string
    // One extended grapheme cluster.
    case character
    // The other numeric types, by name: Int8 ... UInt64, UInt, Float.
    case sized(String)
    case void
    case null
    case optional(Ty)
    case array(Ty)
    // Parameters, result and effects ("", "async", "throws" or both; the
    // last can be "throws(E)", see `errorIn`).
    case function([Ty], Ty, String)
    // A type still to be inferred.
    case unknown
    // A struct, by name.
    case named(String)
    // `any P & Q`.
    case existential([String])
    // A tuple: element labels ("" for none) and types.
    case tuple([String], [Ty])
    // `[K: V]`.
    case dict(Ty, Ty)
    // `UnsafeMutablePointer<T>` (mutable) or `UnsafePointer<T>`.
    case pointer(Ty, Bool)
    // `inout T`, which only parameters of function types are.
    case inoutOf(Ty)
}

// The types that the parameters `ps` of a function type have in its body,
// and which are `inout` (none for no such parameter).
func splitInouts(_ ps: [Ty]) -> ([Ty], [Bool]) {
    var types: [Ty] = []
    var inouts: [Bool] = []
    var some = false
    for p in ps {
        if case .inoutOf(let t) = p {
            types.append(t)
            inouts.append(true)
            some = true
        } else {
            types.append(p)
            inouts.append(false)
        }
    }
    return (types, some ? inouts : [])
}

// The type `Void` of a value: an empty tuple. (`.void` is that of what gives
// no value: a function's result.)
let unitType = Ty.tuple([], [])

func asValue(_ t: Ty) -> Ty {
    if case .void = t {
        return unitType
    }
    return t
}

func asResult(_ t: Ty) -> Ty {
    if case .tuple(_, let ts) = t, ts.isEmpty {
        return .void
    }
    return t
}

// Whether `e`, which gives no value, is a chain: `x?.f()` is a `()?`.
func isChain(_ e: Expr) -> Bool {
    switch e.kind {
    case .optional:
        return true
    case .paren(let x), .awaitExpr(let x), .tryExpr("plain", let x):
        return isChain(x)
    default:
        return false
    }
}

// The type `t` of `e` where its value is used.
func valueType(_ e: Expr, _ t: Ty) -> Ty {
    if case .void = t {
        return isChain(e) ? .optional(unitType) : unitType
    }
    return t
}

// The type as the Rust checker prints it in diagnostics.
func display(_ t: Ty) -> String {
    switch t {
    case .int:
        return "Int"
    case .double:
        return "Double"
    case .bool:
        return "Bool"
    case .string:
        return "String"
    case .character:
        return "Character"
    case .sized(let n):
        return n
    case .void:
        return "Void"
    case .null:
        return "nil"
    case .optional(let inner):
        switch inner {
        case .function:
            return "(\(display(inner)))?"
        case .optional:
            return "Optional<\(display(inner))>"
        default:
            let text = display(inner)
            return text.hasPrefix("any ") ? "(\(text))?" : text + "?"
        }
    case .array(let elem):
        return "[\(display(elem))]"
    case .function(let params, let ret, let effects):
        var ps: [String] = []
        for p in params {
            ps.append(display(p))
        }
        return "(\(ps.joined(separator: ", "))) \(effects.isEmpty ? "" : effects + " ")-> \(same(ret, .void) ? "()" : display(ret))"
    case .unknown:
        return "<unknown>"
    case .named(let n):
        return n
    case .existential(let ps):
        if ps.isEmpty {
            return "Any"
        }
        if ps == ["AnyObject"] {
            return "AnyObject"
        }
        if ps == ["__AnyMetatype"] {
            return "Any.Type"
        }
        // (`P.Type` is a protocol: see metatypes.swift.)
        if ps.count > 1 && ps.allSatisfy({ $0.hasSuffix(".Type") }) {
            return "any (" + ps.map { String($0.dropLast(5)) }.joined(separator: " & ") + ").Type"
        }
        return ps.first == "$opaque" ? "<unknown>" : "any " + ps.joined(separator: " & ")
    case .dict(let k, let v):
        return "[\(display(k)): \(display(v))]"
    case .tuple(let labels, let ts):
        var parts: [String] = []
        for k in 0..<ts.count {
            parts.append((labels[k].isEmpty ? "" : labels[k] + ": ") + display(ts[k]))
        }
        return "(" + parts.joined(separator: ", ") + ")"
    case .pointer(.void, let m):
        return "Unsafe\(m ? "Mutable" : "")RawPointer"
    case .pointer(let p, let m):
        return "Unsafe\(m ? "Mutable" : "")Pointer<\(display(p))>"
    case .inoutOf(let t):
        return "inout " + display(t)
    }
}

// Protocols whose requirements use `Self` and so cannot be `any` types.
let selfProtocols = ["Sequence", "IteratorProtocol"]

// Whether a type mentions `Self`.
func mentionsSelf(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .name(let n):
        return n == "Self"
    case .optional(let inner), .array(let inner), .member(let inner, _):
        return mentionsSelf(inner)
    case .dict(let k, let v):
        return mentionsSelf(k) || mentionsSelf(v)
    case .tuple(_, let ts), .generic(_, let ts):
        for x in ts where mentionsSelf(x) {
            return true
        }
        return false
    case .function(let ps, let r, _):
        for x in ps where mentionsSelf(x) {
            return true
        }
        return mentionsSelf(r)
    case .existential:
        return sameTypes(in: t).contains { mentionsSelf($0) }
    case .opaque:
        return false
    }
}

// Whether type `t` mentions the name `n`.
func mentionsName(_ t: TypeRef, _ n: String) -> Bool {
    switch t.kind {
    case .name(let m):
        return m == n || m.hasPrefix(n + ".")
    case .optional(let inner), .array(let inner), .member(let inner, _):
        return mentionsName(inner, n)
    case .dict(let k, let v):
        return mentionsName(k, n) || mentionsName(v, n)
    case .tuple(_, let ts), .generic(_, let ts):
        for x in ts where mentionsName(x, n) {
            return true
        }
        return false
    case .function(let ps, let r, _):
        for x in ps where mentionsName(x, n) {
            return true
        }
        return mentionsName(r, n)
    case .existential:
        return sameTypes(in: t).contains { mentionsName($0, n) }
    case .opaque:
        return false
    }
}

// Where `req` has the bare name `member` (or `Self.member`), the matching
// part of `have`.
func matchRefs(_ req: TypeRef, _ have: TypeRef, _ member: String) -> TypeRef? {
    switch req.kind {
    case .name(let n):
        if n == member || n == "Self." + member {
            return have
        }
    case .optional(let a):
        if case .optional(let b) = have.kind {
            return matchRefs(a, b, member)
        }
    case .array(let a):
        if case .array(let b) = have.kind {
            return matchRefs(a, b, member)
        }
    case .dict(let k1, let v1):
        if case .dict(let k2, let v2) = have.kind {
            return matchRefs(k1, k2, member) ?? matchRefs(v1, v2, member)
        }
    case .tuple(_, let a):
        if case .tuple(_, let b) = have.kind, a.count == b.count {
            for k in 0..<a.count {
                if let t = matchRefs(a[k], b[k], member) {
                    return t
                }
            }
        }
    case .function(let p1, let r1, _):
        if case .function(let p2, let r2, _) = have.kind, p1.count == p2.count {
            for k in 0..<p1.count {
                if let t = matchRefs(p1[k], p2[k], member) {
                    return t
                }
            }
            return matchRefs(r1, r2, member)
        }
    case .member(let a, let m):
        if case .member(let b, let n) = have.kind, m == n {
            return matchRefs(a, b, member)
        }
    case .generic(let n1, let a1):
        if case .generic(let n2, let a2) = have.kind, n1 == n2, a1.count == a2.count {
            for k in 0..<a1.count {
                if let t = matchRefs(a1[k], a2[k], member) {
                    return t
                }
            }
        }
    default:
        break
    }
    return nil
}

// A function's argument labels.
func paramLabels(_ f: FuncDecl) -> [String] {
    var out: [String] = []
    for p in f.params {
        out.append(p.label ?? "")
    }
    return out
}

func same(_ a: Ty, _ b: Ty) -> Bool {
    return display(a) == display(b)
}

func sameTypes(_ a: [Ty], _ b: [Ty]) -> Bool {
    if a.count != b.count {
        return false
    }
    for k in 0..<a.count where !same(a[k], b[k]) {
        return false
    }
    return true
}

// `T` for `T`, `T?`, `T??` ...
func withoutOptionals(_ t: Ty?) -> Ty? {
    var t = t
    while let w = t, let inner = optionalInner(w) {
        t = inner
    }
    return t
}

func optionalInner(_ t: Ty) -> Ty? {
    switch t {
    case .optional(let inner):
        return inner
    default:
        return nil
    }
}

func arrayElem(_ t: Ty) -> Ty? {
    switch t {
    case .array(let elem):
        return elem
    default:
        return nil
    }
}

func isNumeric(_ t: Ty) -> Bool {
    switch t {
    case .int, .double, .sized:
        return true
    default:
        return false
    }
}

func isInteger(_ t: Ty) -> Bool {
    switch t {
    case .int:
        return true
    case .sized(let n):
        return n != "Float"
    default:
        return false
    }
}

func isFloat(_ t: Ty) -> Bool {
    return same(t, .double) || same(t, .sized("Float"))
}

// The integer types' bit widths, and whether they are signed.
func intInfo(_ t: Ty) -> (Int, Bool)? {
    switch display(t) {
    case "Int", "Int64":
        return (64, true)
    case "Int8":
        return (8, true)
    case "Int16":
        return (16, true)
    case "Int32":
        return (32, true)
    case "UInt", "UInt64":
        return (64, false)
    case "UInt8":
        return (8, false)
    case "UInt16":
        return (16, false)
    case "UInt32":
        return (32, false)
    default:
        return nil
    }
}

// The numeric type named `n`, if it is one.
func numericByName(_ n: String) -> Ty? {
    switch n {
    case "Int":
        return .int
    case "Double":
        return .double
    case "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Float":
        return .sized(n)
    default:
        return nil
    }
}

func isEquatable(_ t: Ty) -> Bool {
    switch t {
    case .int, .double, .bool, .string, .character, .sized, .pointer:
        return true
    case .optional(let inner):
        return isEquatable(inner)
    case .array(let elem):
        return isEquatable(elem)
    default:
        return false
    }
}

struct BuiltType: Error {
    let type: Ty
}

// Whether `name` is a variable that a result builder has.
func isBuilt(_ name: String) -> Bool {
    return name.hasPrefix("$built")
}

struct CheckError: Error {
    var message: String
    // Where: a position, `noPlace` for the start of the innermost
    // expression, statement or type being checked, or `namePlace` for the
    // member or function name in it.
    var at = noPlace
    // Where that ends, or `noPlace` for the end of the token at `at`.
    var end = noPlace
    var notes: [String] = []
    var fixes: [FixIt] = []

    // This error, in something from `place` to `end` (and whose name
    // starts at `name`).
    func within(_ place: Int, _ name: Int = noPlace, end: Int = noPlace) -> CheckError {
        var e = self
        if e.at == namePlace {
            e.at = name
        }
        if e.at == noPlace {
            e.at = place
            e.end = end
        }
        return e
    }

    func within(expr e: Expr) -> CheckError {
        if at == calleePlace {
            var error = self
            error.at = e.at
            if case .call(.type(let t), _) = e.kind {
                error.end = t.end
            }
            return error.placingFixes()
        }
        return within(e.at, e.nameAt, end: e.end).placingFixes()
    }

    // The fixes that replace what is at fault, now that its place is known.
    func placingFixes() -> CheckError {
        if at < 0 || !fixes.contains(where: { $0.at == noPlace }) {
            return self
        }
        var e = self
        e.fixes = fixes.map { $0.at == noPlace ? FixIt(title: $0.title, at: at, end: end, old: $0.old, text: $0.text) : $0 }
        return e
    }

    func fixed(_ fix: FixIt) -> CheckError {
        var e = self
        e.fixes.append(fix)
        return e
    }

    // The note (and, with the place of the constant's `let`, the fix) for
    // an error about changing a constant.
    func letToVar(_ letAt: Int) -> CheckError {
        let e = noted("change 'let' to 'var' to make it mutable")
        if letAt == noPlace {
            return e
        }
        return e.fixed(FixIt(title: "Change 'let' to 'var'", at: letAt, end: letAt + 3, old: "let", text: "var"))
    }

    func noted(all notes: [String]) -> CheckError {
        var e = self
        e.notes += notes
        return e
    }

    func noted(_ note: String) -> CheckError {
        var e = self
        e.notes.append(note)
        return e
    }
}

let namePlace = -2
// The place of the function or type that a call names.
let calleePlace = -3

func placeAt(_ places: [Int], _ k: Int) -> Int {
    return k < places.count ? places[k] : noPlace
}

// The checker gives up: the program uses something not ported yet.
struct Unsupported: Error {
    let what: String
}

struct VarInfo {
    let ty: Ty
    let mutable: Bool
    // How diagnostics name a static property: `S.x`.
    var label: String? = nil
    // A `let` declared without a value, assigned later.
    var deferred = false
    // Where the `let` of its declaration is.
    var letAt = noPlace
    // Declared `T!`.
    var isImplicit = false
    // A weak or unowned capture.
    var isReference = false
    // An `inout` parameter (closures may not capture it).
    var isInout = false
    // One of a closure.
    var isOfClosure = false
    // A closure that a function gets without `@escaping`.
    var isLent = false
    // An `async let`: reading it waits for its value ("async", or
    // "async throws" when working it out may fail).
    var asyncLet = ""
}

struct Sig {
    let name: String
    let labels: [String]
    var params: [Ty]
    var ret: Ty
    // Methods only: whether it may change `self`.
    var isMutating = false
    var isAsync = false
    // Declared `-> T!`.
    var isImplicit = false
    // Existential requirements: "normal" or "getter".
    var kind = "normal"
    // Which parameters are `inout` (empty when none are).
    var inouts: [Bool] = []
    // Which parameters are `@escaping` (empty for a signature without
    // parameter declarations, where every closure may escape).
    var escaping: [Bool] = []
    // The error type of a throwing function (`any Error` for `throws`).
    var throwsType: Ty? = nil
    // `rethrows`: a call throws only when a function argument throws.
    var isRethrows = false
    // How the arguments of a call are passed (empty: as they are written).
    var passing: [Passing] = []
    // Default argument values, by parameter (empty when none have one).
    var defaults: [Expr?] = []
    // An `@_extern(c)` function.
    var externC = false
    // `nonisolated`.
    var nonisolated = false
    // A local function's key in `localSigs`.
    var unique = ""
    // The variables of enclosing functions that a local function uses, and
    // the places it uses of them.
    var captures: [Captured] = []
    var uses: [Expr] = []
    // Which parameters the function owns (noncopyable ones only), and
    // whether it ends the life of `self`.
    var owned: [Bool] = []
    var consumingSelf = false
    // The function's name for the lowering to tinyIR (see `Checker.keep`).
    var symbol = ""
    // An instance of a generic method.
    var isInstance = false
    // Where its name is declared, and for a member the type that has it.
    var decl = noPlace
    var owner = ""

    // What `shown` gives, for a function made in place of another.
    var standsFor = ""

    // `f(_:to:)`.
    var shown: String {
        if !standsFor.isEmpty {
            return standsFor
        }
        if name == interpolateName {
            return "appendInterpolation(\(labelsText([String](labels.dropFirst()))))"
        }
        return "\(isNamed(name, failableName) ? "init" : name)(\(labelsText(labels)))"
    }

    // `(Int) throws -> String`.
    var functionType: String {
        let types = params.map { display($0) }
        var result = "()"
        if !same(ret, .void) {
            result = display(ret)
        }
        return "(\(types.joined(separator: ", ")))\(throwsType == nil ? "" : " throws") -> \(result)"
    }

    // `f(_: Int, to: String)`, to tell overloads apart.
    var shownTyped: String {
        var out: [String] = []
        for k in 0..<min(labels.count, params.count) {
            out.append("\(labels[k].isEmpty ? "_" : labels[k]): \(display(params[k]))")
        }
        return "\(name)(\(out.joined(separator: ", ")))"
    }

    // The parameters' types in the type of the function as a value.
    var valueParams: [Ty] {
        if inouts.isEmpty {
            return params
        }
        var out: [Ty] = []
        for k in 0..<params.count {
            out.append(inouts[k] ? .inoutOf(params[k]) : params[k])
        }
        return out
    }
}

// A variable captured by a local function: its name and the scope that
// declares it (0 for `self` itself).
struct Captured {
    let name: String
    let scope: Int
}

// Where an error thrown at some point goes: "top" (top-level code stops),
// "func" (propagates as `ty`, or is not allowed when `ty` is nil), or the
// body of a `do` whose catch clauses are exhaustive ("doAll") or not ("do").
struct ThrowCtx {
    let kind: String
    var ty: Ty? = nil
    // In a `do`: the type of the errors thrown so far (`any Error` for
    // different ones).
    var caught: Ty? = nil
}

struct FieldInfo {
    let name: String
    // nil until a default value gives an unannotated field its type.
    var ty: Ty?
    let mutable: Bool
    let hasDefault: Bool
    // `weak var`: starts out `nil` and needs no initial value.
    var weak = false
    // Declared `T!`.
    var isImplicit = false
    // Has `willSet` or `didSet`: a getter and a setter have its name too.
    var observed = false
}

struct CaseInfo {
    let name: String
    let labels: [String]
    let payload: [Ty]
    // The default values of the payload.
    let defaults: [Expr?]
    let indirect: Bool

    // `args` with the default values that they leave out; `nil` if they are
    // not those of the case.
    func filled(_ args: [Arg]) -> [Arg]? {
        var all: [Arg] = []
        var given = 0
        for k in 0..<payload.count {
            if given < args.count && args[given].label == labels[k] {
                all.append(args[given])
                given += 1
            } else if let d = defaults[k] {
                all.append(Arg(label: labels[k], value: d))
            } else {
                return nil
            }
        }
        return given == args.count ? all : nil
    }
}

struct StructInfo {
    var isEnum = false
    var isClass = false
    // A subclass's direct superclass.
    var superclass: String? = nil
    // Inherited stored properties come first in `fields`.
    var ownStart = 0
    var fields: [FieldInfo] = []
    var cases: [CaseInfo] = []
    var inits: [Sig] = []
    var methods: [Sig] = []
    // Computed properties: getters return the property's type; setters
    // take the new value.
    var getters: [Sig] = []
    var setters: [Sig] = []
    // Static members.
    var statics: [String: VarInfo] = [:]
    var staticMethods: [Sig] = []
    var staticGetters: [Sig] = []
    // Enums with raw values: `Int` or `String`.
    var rawType: Ty? = nil
    // A `~Copyable` struct.
    var noncopyable = false
    // An actor (a class whose state only its own methods touch directly).
    var isActor = false
}

func caseNamed(_ info: StructInfo, _ name: String) -> CaseInfo? {
    for c in info.cases where c.name == name {
        return c
    }
    return nil
}

// True for patterns that match every value.
func irrefutable(_ p: Pattern) -> Bool {
    switch p.kind {
    case .wildcard, .bind:
        return true
    case .tuple(let elems):
        for e in elems where !irrefutable(e) {
            return false
        }
        return true
    default:
        return false
    }
}

// The pattern inside `.some(p)` or `p?`.
func optionalSub(_ p: Pattern) -> Pattern? {
    switch p.kind {
    case .optionalSome(let sub):
        return sub
    case .enumCase(let tn, let c, let labels, let subs):
        if (tn.isEmpty || tn == "Optional") && c == "some" && subs.count == 1 && labels[0].isEmpty {
            return subs[0]
        }
        if (tn.isEmpty || tn == "Optional") && c == "some" && subs.isEmpty {
            return Pattern(kind: .wildcard, at: p.at, end: p.end)
        }
        return nil
    default:
        return nil
    }
}

// `case .a` for an optional enum `t` is `case .a?`.
func inOptional(_ p: Pattern, _ t: Ty) -> Pattern {
    if optionalInner(t) != nil && optionalSub(p) == nil && !isNonePattern(p), case .enumCase = p.kind {
        return Pattern(kind: .optionalSome(p), at: p.at, end: p.end)
    }
    return p
}

func isNonePattern(_ p: Pattern) -> Bool {
    switch p.kind {
    case .enumCase(let tn, let c, _, let subs):
        return (tn.isEmpty || tn == "Optional") && c == "none" && subs.isEmpty
    case .expr(let e):
        return isNilLiteral(e)
    default:
        return false
    }
}

// The names a pattern binds.
func boundNames(_ p: Pattern) -> [String] {
    switch p.kind {
    case .bind(_, let n):
        return [n]
    case .enumCase(_, _, _, let subs):
        var out: [String] = []
        for s in subs {
            out += boundNames(s)
        }
        return out
    case .optionalSome(let sub), .cast(let sub, _):
        return boundNames(sub)
    case .tuple(let elems):
        var out: [String] = []
        for e in elems {
            out += boundNames(e)
        }
        return out
    default:
        return []
    }
}

func patternBinds(_ p: Pattern) -> Bool {
    switch p.kind {
    case .bind:
        return true
    case .enumCase(_, _, _, let subs):
        for s in subs where patternBinds(s) {
            return true
        }
        return false
    case .optionalSome(let sub), .cast(let sub, _):
        return patternBinds(sub)
    case .tuple(let elems):
        for e in elems where patternBinds(e) {
            return true
        }
        return false
    default:
        return false
    }
}

func fieldNamed(_ info: StructInfo, _ name: String) -> FieldInfo? {
    for f in info.fields where f.name == name {
        return f
    }
    return nil
}

func labelsText(_ labels: [String]) -> String {
    var out = ""
    for l in labels {
        out += (l.isEmpty ? "_" : l) + ":"
    }
    return out
}

// The compiler's error for a library method called with the wrong labels.
func expectArgs(_ name: String, _ labels: [String], _ want: [String]) throws {
    if labels != want {
        throw CheckError(message: "call does not match '\(name)(\(labelsText(want)))'")
    }
}

// A function's default argument values, by parameter.
func paramDefaults(_ f: FuncDecl) -> [Expr?] {
    var out: [Expr?] = []
    for p in f.params {
        out.append(p.defaultValue)
    }
    return out
}

// The type of the elements of a value of the built-in type `t`, if it is a
// sequence.
func builtinElement(_ t: Ty) -> Ty? {
    switch t {
    case .array(let e):
        return e
    case .string:
        return .character
    case .dict(let k, let v):
        return .tuple(["key", "value"], [k, v])
    default:
        return nil
    }
}

// How a call's arguments become the argument of a parameter: as it is
// written, an array of a variadic parameter's arguments, or a closure for
// an `@autoclosure` parameter.
enum Passing {
    case value
    case pack
    case autoclosure
    // Like `value`, but no closure: the type is one without functions.
    case data
}

// Whether all parameters get their arguments as they are written.
func asWritten(_ passing: [Passing]) -> Bool {
    return passing.allSatisfy { $0 == .value || $0 == .data }
}

// How the message ends for a generic type that holds ever bigger instances
// of itself.
let tooDeep = "is nested too deeply"
// How many instances of a generic type the signatures of its own methods
// make from one, each bigger than the last.
let maxGrowth = 3
// How many instances inside twelve or more others a program may have, or
// inside eight if the type's own members make them.
// (`extension P { func f() -> any P { c ? A<Self, X>() : A<Self, Y>() } }`
// makes twice as many at each level.)
let maxDeep = 500

// Whether `t` is known to hold no function: a trailing closure belongs to
// another parameter.
func isData(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .array, .dict, .tuple:
        return true
    case .optional(let inner):
        return isData(inner)
    case .generic(let n, _):
        return n != "inout"
    case .name(let n):
        return builtinsInAny.contains(n) && !["Array", "Dictionary", "Optional"].contains(n)
    default:
        return false
    }
}

// Whether `e` is, or works with, what a method gives for some arguments.
func callsMethod(_ e: Expr) -> Bool {
    switch e.kind {
    case .paren(let i), .unary(_, let i):
        return callsMethod(i)
    case .binary(_, let l, let r):
        return callsMethod(l) || callsMethod(r)
    case .call(.method, let args):
        return !args.isEmpty
    // (Of `self`.)
    case .call(.name(let n), let args):
        return n == "reduce" && args.count == 2
    default:
        return false
    }
}

// Whether a parameter with the default `e` takes no function, whatever its
// type is.
func isNoFunction(_ e: Expr) -> Bool {
    switch e.kind {
    case .int, .bigInt, .float, .bool, .str, .array, .dict, .implicitMember, .call(.implicit, _):
        return true
    case .call(.name(let n), _):
        return n.first.map { $0.isUppercase } == true
    case .name(let n):
        // `#function`
        return n.hasPrefix("#")
    default:
        return false
    }
}

// How the parameters of `f` get their arguments (empty: all as written).
func paramPassing(_ f: FuncDecl) -> [Passing] {
    var out: [Passing] = []
    var any = false
    for p in f.params {
        let data = p.defaultValue.map { isData(p.type) || isNoFunction($0) } == true
        out.append(p.variadic ? .pack : p.autoclosure ? .autoclosure : data ? .data : .value)
        any = any || p.variadic || p.autoclosure || data
    }
    return any ? out : []
}

// Whether a parameter of `f` has a throwing function type.
func takesThrowingFunction(_ f: FuncDecl) -> Bool {
    for p in f.params {
        var t = p.type
        if case .optional(let inner) = t.kind {
            t = inner
        }
        if case .function(_, _, let effects) = t.kind, throwsIn(effects) {
            return true
        }
    }
    return false
}

// Whether a function type with these effects throws.
func throwsIn(_ effects: String) -> Bool {
    return effects.contains("throws")
}

// The `E` of the effects "throws(E)", which is always the name of a type.
func errorIn(_ effects: String) -> Ty? {
    guard let open = effects.firstIndex(of: "(") else {
        return nil
    }
    return .named(String(effects[effects.index(after: open)...].dropLast()))
}

// The effects of a function that throws errors of type `error`, if it throws.
func effectsOf(_ isAsync: Bool, _ throwing: Bool, _ error: Ty?) -> String {
    var effects = isAsync ? "async" : ""
    if throwing {
        effects += isAsync ? " throws" : "throws"
        if let e = error, case .named(let n) = e {
            effects += "(\(n))"
        }
    }
    return effects
}

// Whether `f`, or a function that it takes, throws a `name`.
func throwsParam(_ f: FuncDecl, _ name: String) -> Bool {
    if let e = f.throwsType, case .name(let n) = e.kind, n == name {
        return true
    }
    return f.params.contains { typeThrows($0.type, name) }
}

// Whether `t` is a function type that throws what `name` stands for.
func typeThrows(_ t: TypeRef, _ name: String) -> Bool {
    var t = t
    if case .optional(let inner) = t.kind {
        t = inner
    }
    if case .function(_, let r, _) = t.kind, let e = splitThrows(r).1, case .name(let n) = e.kind {
        return n == name
    }
    return false
}

// What a range with literals as its bounds is.
func rangeType(_ e: Expr) -> String {
    switch e.kind {
    case .paren(let inner):
        return rangeType(inner)
    case .call(.name("__tsRange"), _):
        return "Range"
    default:
        return "ClosedRange"
    }
}

// Whether `e` is a range with literals as its bounds.
func isLiteralRange(_ e: Expr) -> Bool {
    switch e.kind {
    case .paren(let inner):
        return isLiteralRange(inner)
    case .call(.name(let r), let args):
        return (r == "__tsRange" || r == "__tsClosedRange") && args.allSatisfy { isLiteral($0.value) }
    default:
        return false
    }
}

// Whether `e` is a range with texts as its bounds: `"0"..."9"`.
func isTextRange(_ e: Expr) -> Bool {
    switch e.kind {
    case .paren(let inner):
        return isTextRange(inner)
    case .call(.name(let r), let args) where r == "__tsRange" || r == "__tsClosedRange":
        return args.allSatisfy {
            if case .str(let pieces) = $0.value.kind {
                return pieces.count == 1
            }
            return false
        }
    default:
        return false
    }
}

// Whether `e` is a closure that gives a value like `.zero`, whose type only
// the result of the call that takes the closure can say.
func givesImplicitMember(_ e: Expr) -> Bool {
    guard case .closure(let c) = e.kind, c.ret == nil else {
        return false
    }
    if c.body.count == 1, case .expr(let x) = c.body[0].kind, isOpenMember(x) {
        return true
    }
    return hasStmt(c.body) {
        if case .returnStmt(let given) = $0.kind, let x = given {
            return isOpenMember(x)
        }
        return false
    }
}

func isOpenMember(_ e: Expr) -> Bool {
    switch e.kind {
    case .array(let all):
        return all.count > 0 && isOpenMember(all[0])
    case .paren(let x):
        return isOpenMember(x)
    case .ternary(_, let a, let b):
        return isOpenMember(a) && isOpenMember(b)
    case .call(.name, let args), .call(.method, let args):
        // `row.map { .some($0) }`
        if let last = args.last, givesImplicitMember(last.value) {
            return true
        }
        return isImplicitMember(e)
    default:
        return isImplicitMember(e)
    }
}

// Whether `e` is an empty literal, or a tuple with one.
func saysNothing(_ e: Expr) -> Bool {
    if case .tuple(_, let elems) = e.kind {
        return elems.contains { saysNothing($0) }
    }
    return isEmptyLiteral(e)
}

// Whether `e` is `[]` or `[:]`.
func isEmptyLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .array(let elems):
        return elems.isEmpty
    case .dict(let keys, _):
        return keys.isEmpty
    default:
        return false
    }
}

// Whether a part of `t` is still to be inferred.
func hasUnknown(_ t: Ty) -> Bool {
    switch t {
    case .unknown:
        return true
    case .optional(let i), .array(let i), .pointer(let i, _), .inoutOf(let i):
        return hasUnknown(i)
    case .dict(let k, let v):
        return hasUnknown(k) || hasUnknown(v)
    case .tuple(_, let ts):
        for x in ts where hasUnknown(x) {
            return true
        }
        return false
    case .function(let ps, let r, _):
        for p in ps where hasUnknown(p) {
            return true
        }
        return hasUnknown(r)
    default:
        return false
    }
}

// Whether evaluating `e` runs a `try` (closure bodies aside).
func exprThrows(_ e: Expr) -> Bool {
    if case .tryExpr("plain", _) = e.kind {
        return true
    }
    // An `async let` throws where its value is used.
    if case .asyncLet = e.kind {
        return false
    }
    for x in children(e) where exprThrows(x) {
        return true
    }
    return false
}

func exprAwaits(_ e: Expr) -> Bool {
    if case .awaitExpr = e.kind {
        return true
    }
    if case .asyncLet = e.kind {
        return true
    }
    for x in children(e) where exprAwaits(x) {
        return true
    }
    return false
}

// The expressions a statement evaluates itself, and its blocks.
func stmtParts(_ s: Stmt) -> ([Expr], [[Stmt]]) {
    var es: [Expr] = []
    var bs: [[Stmt]] = []
    switch s.kind {
    case .varDecl(_, _, _, let initial):
        if let e = initial {
            es = [e]
        }
    case .tupleDecl(_, _, let e), .expr(let e), .throwStmt(let e):
        es = [e]
    case .assign(let t, _, let v):
        es = [t, v]
    case .returnStmt(let value):
        if let e = value {
            es = [e]
        }
    case .ifStmt(let cs, let then, let els):
        es = condValues(cs)
        bs = [then, els ?? []]
    case .guardStmt(let cs, let els):
        es = condValues(cs)
        bs = [els]
    case .whileStmt(let cs, let body):
        es = condValues(cs)
        bs = [body]
    case .switchStmt(let subject, let cases):
        es = [subject]
        for c in cases {
            if let g = c.guardExpr {
                es.append(g)
            }
            bs.append(c.body)
        }
    case .repeatWhile(let body, let c):
        es = [c]
        bs = [body]
    case .forRange(_, let lo, let hi, _, let body):
        es = [lo, hi]
        bs = [body]
    case .forEach(_, _, let seq, let body):
        es = [seq]
        bs = [body]
    case .block(let b), .deferStmt(let b):
        bs = [b]
    case .doCatch(let body, let catches):
        bs = [body]
        for c in catches {
            bs.append(c.body)
        }
    case .labeled(_, let inner):
        return stmtParts(inner)
    default:
        break
    }
    return (es, bs)
}

func condValues(_ cs: [Cond]) -> [Expr] {
    var out: [Expr] = []
    for c in cs {
        switch c {
        case .expr(let x), .bind(_, _, let x, _), .match(_, let x):
            out.append(x)
        }
    }
    return out
}

// Whether a closure body throws: it has a `try` or `throw` that no
// exhaustive `do`/`catch` handles (nested closures aside).
func blockThrows(_ b: [Stmt]) -> Bool {
    for s in b {
        if case .throwStmt = s.kind {
            return true
        }
        if case .labeled(_, let inner) = s.kind {
            if blockThrows([inner]) {
                return true
            }
            continue
        }
        let (es, bs) = stmtParts(s)
        for e in es where exprThrows(e) {
            return true
        }
        var skip = -1
        if case .doCatch(_, let catches) = s.kind, catchesAll(catches) {
            skip = 0
        }
        for k in 0..<bs.count where k != skip && blockThrows(bs[k]) {
            return true
        }
    }
    return false
}

// Whether a closure body has an `await` outside nested closures.
func blockAwaits(_ b: [Stmt]) -> Bool {
    for s in b {
        let (es, bs) = stmtParts(s)
        for e in es where exprAwaits(e) {
            return true
        }
        for x in bs where blockAwaits(x) {
            return true
        }
    }
    return false
}

// Whether the last `catch` clause takes every error.
func catchesAll(_ catches: [CatchClause]) -> Bool {
    if let last = catches.last, last.type == nil, last.guardExpr == nil {
        guard let p = last.pattern else {
            return true
        }
        switch p.kind {
        case .bind, .wildcard:
            return true
        default:
            return false
        }
    }
    return false
}

// The arguments of a call with the default values it leaves out filled
// in, and their labels, from the first candidate the call then matches
// (unchanged if one matches already).
func withDefaults(_ cands: [Sig], _ args: [Arg], _ labels: [String]) -> ([Arg], [String]) {
    for c in cands where c.labels == labels && asWritten(c.passing) && takesClosure(c, args) {
        return (args, labels)
    }
    for c in closureCandidates(cands, args) {
        if let out = filledArgs(c, args) {
            return (out, c.labels)
        }
    }
    return (args, labels)
}

// Those of `cands` that take the trailing closure in `args`, if there is
// one: the ones with a function of as many arguments, if any has.
func closureCandidates(_ cands: [Sig], _ args: [Arg]) -> [Sig] {
    let takes = cands.filter { takesClosure($0, args) }
    let fits = takes.filter { fitsClosure($0, args) }
    return fits.isEmpty ? takes : fits
}

// Whether `s` has a parameter for a function of as many arguments as the
// trailing closure in `args` has, if there is one.
func fitsClosure(_ s: Sig, _ args: [Arg]) -> Bool {
    guard let last = args.last, isTrailingClosure(last), case .closure(let c) = last.value.kind else {
        return true
    }
    let count = c.implicitParams ? c.usedParams : c.params.count
    for t in s.params {
        if case .function(let params, _, _) = optionalInner(t) ?? t {
            if params.count == count {
                return true
            }
            if params.count == 1, case .tuple = params[0] {
                return true
            }
        }
    }
    return false
}

// The arguments of a call of `c`, with the default values it leaves out, if
// it takes `args`.
func filledArgs(_ c: Sig, _ args: [Arg]) -> [Arg]? {
    var out: [Arg] = []
    var next = 0
    var ok = true
    for i in 0..<c.labels.count where ok {
        let passing = c.passing.isEmpty ? Passing.value : c.passing[i]
        if passing == .pack {
            // The argument with its label and the unlabeled ones after
            // it (none: an empty array).
            var taken: [Expr] = []
            if next < args.count && args[next].label == c.labels[i] {
                if let all = givenElements(args[next].value) {
                    out.append(Arg(label: c.labels[i], value: all))
                    next += 1
                    continue
                }
                taken.append(args[next].value)
                next += 1
                while next < args.count && args[next].label.isEmpty && !isTrailingClosure(args[next]) {
                    taken.append(args[next].value)
                    next += 1
                }
            }
            out.append(Arg(label: c.labels[i], value: .array(taken)))
        } else if (passing == .data || passing == .autoclosure) && !c.defaults.isEmpty && next < args.count
            && isTrailingClosure(args[next]), let d = c.defaults[i]
        {
            // A closure is for one of the parameters after it.
            out.append(Arg(label: c.labels[i], value: d))
        } else if !c.defaults.isEmpty && next < args.count && isTrailingClosure(args[next])
            && !restGiven(c, i + 1, args, next + 1), let d = c.defaults[i]
        {
            // One of them needs it.
            out.append(Arg(label: c.labels[i], value: d))
        } else if next < args.count && args[next].label == c.labels[i] {
            let given = args[next]
            out.append(passing == .autoclosure ? Arg(label: given.label, value: delayed(given.value)) : given)
            next += 1
        } else if next < args.count && isTrailingClosure(args[next]) && restGiven(c, i + 1, args, next + 1) {
            // `t.keep { ... }` for `keep(where:)`.
            out.append(Arg(label: c.labels[i], value: args[next].value))
            next += 1
        } else if !c.defaults.isEmpty, let d = c.defaults[i] {
            out.append(Arg(label: c.labels[i], value: d))
        } else {
            ok = false
        }
    }
    return ok && next == args.count ? out : nil
}

// Whether a parameter of `s` can take the closure after a call with
// `args`, if there is one: `f { ... }` is not `f(_: Int)`.
func takesClosure(_ s: Sig, _ args: [Arg]) -> Bool {
    guard let last = args.last, isTrailingClosure(last), !s.params.isEmpty else {
        return true
    }
    for t in s.params {
        switch optionalInner(t) ?? t {
        case .int, .bool, .string, .character, .double, .sized, .array:
            continue
        default:
            return true
        }
    }
    return false
}

// An unlabeled closure written after the call's parentheses.
func isTrailingClosure(_ a: Arg) -> Bool {
    if a.label.isEmpty, case .closure(let c) = a.value.kind {
        return c.trailing
    }
    return false
}

// The body of a loop over tuples, which the variable `name` holds:
// `let (a, b) = element` comes first.
func tupleBody(_ vars: [String], _ name: String, _ body: [Stmt], _ namesAt: [Int]) -> [Stmt] {
    var first = Stmt(kind: .tupleDecl(false, vars, .name(name)))
    first.namesAt = namesAt.isEmpty ? [Int](repeating: noPlace, count: vars.count) : namesAt
    return [first] + body
}

// Whether every parameter of `c` from `start` on has a default value or an
// argument with its label, from the one at `next` on.
func restGiven(_ c: Sig, _ start: Int, _ args: [Arg], _ next: Int) -> Bool {
    var i = start
    while i < c.labels.count {
        if (c.defaults.isEmpty || c.defaults[i] == nil) && !args[next...].contains(where: { $0.label == c.labels[i] }) {
            return false
        }
        i += 1
    }
    return true
}

// Signatures in the order of their argument labels.
func sortedByLabels(_ sigs: [Sig]) -> [Sig] {
    var out = sigs
    var i = 1
    while i < out.count {
        var j = i
        while j > 0 && labelsBefore(out[j].labels, out[j - 1].labels) {
            out.swapAt(j, j - 1)
            j -= 1
        }
        i += 1
    }
    return out
}

func labelsBefore(_ a: [String], _ b: [String]) -> Bool {
    var k = 0
    while k < a.count && k < b.count {
        if a[k] != b[k] {
            return a[k] < b[k]
        }
        k += 1
    }
    return a.count < b.count
}

// A contextual type without its optional wrapper.
func plainOf(_ t: Ty?) -> Ty? {
    if let x = t, let inner = optionalInner(x) {
        return inner
    }
    return t
}

func mismatch(_ got: Ty, _ want: Ty) -> CheckError {
    return CheckError(message: "cannot convert value of type '\(display(got))' to specified type '\(display(want))'")
}

// Whether `e` is a number whose type the context says: one that is written,
// or the choice of one (`big ? 10 : 1`).
func givesNumber(_ e: Expr) -> Bool {
    switch e.kind {
    case .paren(let inner):
        return givesNumber(inner)
    case .ternary(_, let a, let b):
        return givesNumber(a) && givesNumber(b)
    default:
        return isLiteral(e)
    }
}

// Literal expressions take their type from context.
func isLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .int, .bigInt, .float:
        return true
    case .paren(let inner):
        return isLiteral(inner)
    case .unary(let op, let inner):
        return (op == "-" || op == "~") && isLiteral(inner)
    case .binary(let op, let l, let r):
        if ["==", "!=", "<", "<=", ">", ">=", "===", "!==", "&&", "||"].contains(op) {
            return false
        }
        return isLiteral(l) && (["<<", ">>", "&<<", "&>>"].contains(op) || isLiteral(r))
    default:
        return false
    }
}

// A number in the literal expression `e`, one with a fraction if there is
// one; `e` itself if it is another expression.
func literalLeaf(_ e: Expr) -> Expr {
    return isLiteral(e) ? leafOf(e) : e
}

func leafOf(_ e: Expr) -> Expr {
    switch e.kind {
    case .paren(let x), .unary(_, let x):
        return leafOf(x)
    case .binary(let op, let a, let b):
        let first = leafOf(a)
        if ["<<", ">>", "&<<", "&>>"].contains(op) {
            return first
        }
        if case .float = first.kind {
            return first
        }
        return leafOf(b)
    default:
        return e
    }
}

// A text, which may have interpolations.
func isText(_ e: Expr) -> Bool {
    if case .str = e.kind {
        return true
    }
    return false
}

func isBoolLiteral(_ e: Expr) -> Bool {
    if case .bool = e.kind {
        return true
    }
    return false
}

func isStrLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .str(let pieces):
        for p in pieces {
            switch p {
            case .interp:
                return false
            default:
                break
            }
        }
        return true
    default:
        return false
    }
}

// An array or dictionary literal.
func isArrayLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .array, .dict:
        return true
    case .paren(let inner):
        return isArrayLiteral(inner)
    default:
        return false
    }
}

// Whether what `e` is depends on where it stands: a literal or an implicit
// member.
func takesType(_ e: Expr) -> Bool {
    if case .paren(let inner) = e.kind {
        return takesType(inner)
    }
    if case .ternary(_, let a, let b) = e.kind {
        return (isNilLiteral(a) || takesType(a)) && (isNilLiteral(b) || takesType(b))
    }
    return isArrayLiteral(e) || givesNumber(e) || isStrLiteral(e) || isImplicitMember(e)
}

// `-` as a function of one value: `{ $0 - $1 }`, as the parser takes it,
// is `{ -$0 }` where one parameter is wanted.
func negation(_ c: Closure, _ expected: Ty?) -> Closure {
    guard c.implicitParams, c.usedParams == 2, c.body.count == 1, let t = expected,
        case .function(let ps, _, _) = optionalInner(t) ?? t, ps.count == 1
    else {
        return c
    }
    if case .tuple = ps[0] {
        return c
    }
    // (A written closure has braces around its body.)
    guard case .expr(let e) = c.body[0].kind, case .binary("-", let x, let y) = e.kind, case .name("$0") = x.kind,
        case .name("$1") = y.kind, c.body[0].end <= c.body[0].at + 1
    else {
        return c
    }
    var one = c
    one.usedParams = 1
    one.body = [Stmt.expr(Expr.unary("-", x).placed(e.at, end: e.end)).placed(c.body[0].at, end: c.body[0].end)]
    return one
}

// Whether `e` is `.member`, or a chain that starts with one (`.member.next()`) or
// one in a calculation with numbers: `-.infinity`, `.pi / 2`.
func isImplicitMember(_ e: Expr) -> Bool {
    switch e.kind {
    case .implicitMember, .call(.implicit, _):
        return true
    case .paren(let x), .member(let x, _), .field(let x, _), .subscriptExpr(let x, _), .force(let x), .bind(let x), .optional(let x),
            .call(.method(let x, _), _), .call(.value(let x), _):
        return isImplicitMember(x)
    case .unary(let op, let x):
        return op == "-" && isImplicitMember(x)
    case .binary(let op, let a, let b):
        // `.pi / 2`
        let (ofA, ofB) = (isImplicitMember(a), isImplicitMember(b))
        return (ofA || ofB) && (ofA || givesNumber(a)) && (ofB || givesNumber(b)) && ["+", "-", "*", "/"].contains(op)
    default:
        return false
    }
}

// Whether `e` is the literal of an array or a dictionary.
func isCollectionLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .array, .dict:
        return true
    default:
        return false
    }
}

// Whether `t` is a type with a name, or an optional of one.
func isNamedType(_ t: Ty) -> Bool {
    if case .named = optionalInner(t) ?? t {
        return true
    }
    return false
}

// Whether a part of the literal `e` is `.member`, or an empty literal.
func hasOpenPart(_ e: Expr) -> Bool {
    switch e.kind {
    case .tuple(_, let parts):
        return parts.contains { isImplicitMember($0) || isEmptyLiteral($0) || hasOpenPart($0) }
    case .array(let elems):
        return !elems.isEmpty && elems.allSatisfy { isNilLiteral($0) || isImplicitMember($0) || isEmptyLiteral($0) || hasOpenPart($0) }
    case .paren(let x):
        return isImplicitMember(x) || isEmptyLiteral(x) || hasOpenPart(x)
    default:
        return false
    }
}

// The chain `e` (see `isImplicitMember`), started with a member of the type
// `type`, or a call of `function`.
func chainOf(_ e: Expr, _ type: String, _ function: String = "") -> Expr? {
    let base = Expr.name(type).placed(e.nameAt, end: e.nameAt)
    let made: Expr
    switch e.kind {
    case .implicitMember(let m):
        made = Expr.member(base, m)
    case .call(.implicit(let m), let args):
        made = Expr.call(function.isEmpty ? .method(base, m) : .name(function), args)
    case .member(let x, let m):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr.member(start, m)
    case .field(let x, let i):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr(kind: .field(start, i))
    case .subscriptExpr(let x, let i):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr(kind: .subscriptExpr(start, i))
    case .force(let x):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr(kind: .force(start))
    case .bind(let x):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr(kind: .bind(start))
    case .optional(let x):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr(kind: .optional(start))
    case .call(.method(let x, let m), let args):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr.call(.method(start, m), args)
    case .call(.value(let x), let args):
        guard let start = chainOf(x, type, function) else {
            return nil
        }
        made = Expr.call(.value(start), args)
    default:
        return nil
    }
    return made.placed(like: e)
}

func isNilLiteral(_ e: Expr) -> Bool {
    switch e.kind {
    case .null:
        return true
    case .paren(let inner):
        return isNilLiteral(inner)
    default:
        return false
    }
}

func isTrue(_ conds: [Cond]) -> Bool {
    if conds.count != 1 {
        return false
    }
    switch conds[0] {
    case .expr(let e):
        switch e.kind {
        case .bool(let b):
            return b
        default:
            return false
        }
    default:
        return false
    }
}

// Which calls do not return, and what follows from that for the code around
// them.
final class NeverCalls {
    // Where checked calls of functions with the result `Never` start and
    // end.
    var ends: [Int: Int] = [:]
    // The names of functions and methods with that result.
    var names: [String: Bool] = [:]

    // Whether the checked expression `e` calls what does not return.
    func isFatalCall(_ e: Expr) -> Bool {
        guard case .call(let callee, _) = e.kind else {
            return false
        }
        if case .name("fatalError") = callee {
            return true
        }
        // (The library's code has no places.)
        if case .name("preconditionFailure") = callee, e.at == noPlace {
            return true
        }
        return e.at != noPlace && ends[e.at] == e.end
    }

    // Conservative "all paths return" analysis, as in the Rust checker.
    func blockReturns(_ b: [Stmt]) -> Bool {
        for s in b where stmtReturns(s) {
            return true
        }
        return false
    }

    func stmtReturns(_ s: Stmt) -> Bool {
        switch s.kind {
        case .returnStmt, .throwStmt:
            return true
        case .expr(let e):
            return isFatalCall(e)
        case .ifStmt(_, let then, let els):
            if let e = els {
                return blockReturns(then) && blockReturns(e)
            }
            return false
        case .block(let b):
            return blockReturns(b)
        case .doCatch(let body, let catches):
            for c in catches where !blockReturns(c.body) {
                return false
            }
            return blockReturns(body)
        case .whileStmt(let conds, let body):
            return isTrue(conds) && !breaksOut(body, "", true)
        case .switchStmt(_, let cases):
            for c in cases where !blockReturns(c.body) {
                return false
            }
            return true
        case .labeled(let label, let body):
            switch body.kind {
            case .whileStmt(let conds, let b):
                return isTrue(conds) && !breaksOut(b, label, true)
            case .switchStmt, .ifStmt, .block:
                return stmtReturns(body) && !breaksOut([body], label, false)
            default:
                return false
            }
        default:
            return false
        }
    }

    // Whether control cannot fall off the end of the block (for `guard`).
    func blockExits(_ b: [Stmt]) -> Bool {
        for s in b {
            switch s.kind {
            case .breakStmt, .continueStmt:
                return true
            case .labeled(_, let body):
                if blockExits([body]) {
                    return true
                }
            case .ifStmt(_, let then, let els):
                if let e = els, blockExits(then) && blockExits(e) {
                    return true
                }
            case .block(let inner):
                if blockExits(inner) {
                    return true
                }
            default:
                if stmtReturns(s) {
                    return true
                }
            }
        }
        return false
    }
}

// True if `b` can break out of the enclosing statement: with an unlabeled
// `break` (when `unlabeled` holds at this level) or a `break label`.
func breaksOut(_ b: [Stmt], _ label: String, _ unlabeled: Bool) -> Bool {
    for s in b {
        switch s.kind {
        case .breakStmt(let l):
            if l.isEmpty ? unlabeled : l == label {
                return true
            }
        case .ifStmt(_, let then, let els):
            if breaksOut(then, label, unlabeled) {
                return true
            }
            if let e = els, breaksOut(e, label, unlabeled) {
                return true
            }
        case .guardStmt(_, let els):
            if breaksOut(els, label, unlabeled) {
                return true
            }
        case .block(let inner):
            if breaksOut(inner, label, unlabeled) {
                return true
            }
        case .doCatch(let body, let catches):
            if breaksOut(body, label, unlabeled) {
                return true
            }
            for c in catches where breaksOut(c.body, label, unlabeled) {
                return true
            }
        case .labeled(_, let body):
            if breaksOut([body], label, unlabeled) {
                return true
            }
        case .whileStmt(_, let body), .repeatWhile(let body, _), .forRange(_, _, _, _, let body),
                .forEach(_, _, _, let body):
            if breaksOut(body, label, false) {
                return true
            }
        case .switchStmt(_, let cases):
            for c in cases where breaksOut(c.body, label, false) {
                return true
            }
        default:
            break
        }
    }
    return false
}

// `break` and `continue` outside a loop: the Rust parser reports these,
// before any type checking.
func isSuperInit(_ s: Stmt) -> Bool {
    guard case .expr(var e) = s.kind else {
        return false
    }
    if case .tryExpr(_, let inner) = e.kind {
        e = inner
    } else if case .force(let inner) = e.kind {
        e = inner
    }
    if case .awaitExpr(let inner) = e.kind {
        e = inner
    }
    if case .call(.method(let base, "init"), _) = e.kind, case .name("super") = base.kind {
        return true
    }
    return false
}

// What `self.init(...)`, perhaps after `try`, gives `self` in type `t`:
// `T(...)`.
func selfInitValue(_ e: Expr, _ t: String) -> Expr? {
    if case .tryExpr(let kind, let inner) = e.kind, kind != "optional", let value = selfInitValue(inner, t) {
        return Expr.tryExpr(kind, value).placed(like: e)
    }
    if case .awaitExpr(let inner) = e.kind, let value = selfInitValue(inner, t) {
        return Expr(kind: .awaitExpr(value)).placed(like: e)
    }
    if case .force(let inner) = e.kind, let value = selfInitValue(inner, t) {
        return Expr(kind: .force(value)).placed(like: e)
    }
    if case .call(.method(let base, "init"), let args) = e.kind, isSelf(base) {
        return Expr.call(selfInitializer(t), args).placed(like: e)
    }
    return nil
}

func givesNil(_ s: Stmt) -> Bool {
    if case .returnStmt(let value) = s.kind, let e = value, case .null = e.kind {
        return true
    }
    return false
}

// Whether a statement anywhere in `b` calls `super.init(...)`.
func hasStmt(_ b: [Stmt], _ pred: (Stmt) -> Bool) -> Bool {
    for s in b {
        if pred(s) {
            return true
        }
        switch s.kind {
        case .ifStmt(_, let then, let els):
            if hasStmt(then, pred) || hasStmt(els ?? [], pred) {
                return true
            }
        case .guardStmt(_, let els):
            if hasStmt(els, pred) {
                return true
            }
        case .whileStmt(_, let body):
            if hasStmt(body, pred) {
                return true
            }
        case .repeatWhile(let body, _):
            if hasStmt(body, pred) {
                return true
            }
        case .forRange(_, _, _, _, let body):
            if hasStmt(body, pred) {
                return true
            }
        case .forEach(_, _, _, let body):
            if hasStmt(body, pred) {
                return true
            }
        case .block(let body):
            if hasStmt(body, pred) {
                return true
            }
        case .deferStmt(let body):
            if hasStmt(body, pred) {
                return true
            }
        case .switchStmt(_, let cases):
            for c in cases where hasStmt(c.body, pred) {
                return true
            }
        case .doCatch(let body, let catches):
            if hasStmt(body, pred) {
                return true
            }
            for c in catches where hasStmt(c.body, pred) {
                return true
            }
        case .labeled(_, let body):
            if hasStmt([body], pred) {
                return true
            }
        default:
            break
        }
    }
    return false
}

func callsSuperInit(_ b: [Stmt]) -> Bool {
    return hasStmt(b) { isSuperInit($0) }
}

// What `self.init(...)` calls in an extension or a declaration of the type
// `n`. (`Self` for `[Int]` and the like, which have no plain name.)
func selfInitializer(_ n: String) -> Callee {
    return n.hasPrefix("Array<") || n.hasPrefix("Optional<") || n.hasPrefix("Dictionary<")
        ? .type(.name("Self")) : .name(n)
}

// The callee of `self.init(...)`.
func isOwnInit(_ callee: Callee) -> Bool {
    if case .method(let base, "init") = callee {
        return isSelf(base)
    }
    return false
}

// `self.init(...)`, before it is checked.
func isSelfInit(_ s: Stmt) -> Bool {
    if case .expr(let e) = s.kind {
        return selfInitValue(e, "") != nil
    }
    return false
}

let builtinProtocols = [
    "Equatable", "Hashable", "Comparable", "CustomStringConvertible", "Sequence", "IteratorProtocol", "Sendable",
    "CaseIterable", "BitwiseCopyable", "AnyObject",
]

// Those whose extensions give members to the types that conform to them.
let extendedProtocols = [
    "Equatable", "Hashable", "Comparable", "CustomStringConvertible", "Sequence", "IteratorProtocol",
]

// Rust's `is_builtin_type`.
func isBuiltinTypeName(_ n: String) -> Bool {
    return [
        "Bool", "String", "Character", "Void", "Array", "Optional", "Dictionary", "UnsafeMutablePointer",
        "UnsafePointer", "Int", "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64",
        "Float", "Double", "UnsafeMutableRawPointer", "UnsafeRawPointer", "OpaquePointer",
    ].contains(n)
}

// The array methods a `Sequence` gets by collecting its elements.
let sequenceMethods = [
    "map", "filter", "reduce", "forEach", "reversed", "sorted", "compactMap", "flatMap", "enumerated", "contains",
    "allSatisfy", "first", "last", "min", "max", "joined", "shuffled",
]

// What the library's functions for arrays do for other sequences, too.
let arraySequenceMethods = [
    "elementsEqual", "starts", "lexicographicallyPrecedes", "split", "prefix", "suffix", "dropFirst", "dropLast", "drop",
]

func isBuiltinFuncName(_ n: String) -> Bool {
    return ["print", "abs", "min", "max", "precondition", "fatalError", "Character"].contains(n)
}

func methodLabels(_ f: FuncDecl) -> [String] {
    var out: [String] = []
    for p in f.params {
        out.append(p.label ?? "")
    }
    return out
}

// What a bare name refers to.
enum Resolved {
    case variable(VarInfo)
    case selfField(Ty)
    case none
}

// A generic function's body, to check with these type arguments.
// A generic method, with the generic parameters of its type's instance.
struct GenericMethod {
    let decl: FuncDecl
    let outer: [String: Ty]
}

let mismatchedResults =
    "function declares an opaque return type, but the return statements in its body do not have matching underlying types"

struct PendingBody {
    let decl: FuncDecl
    var sig: Sig
    let types: [String: Ty]
    var owner: String? = nil
    // Whether it settles what the names in it refer to (see
    // staticchoice.swift).
    var settles = false
}

// A generic type's instance whose field defaults and method bodies are
// still to check.
// A static stored property or a field default value still to check.
struct Job {
    let owner: String
    let staticDecl: StaticDecl?
    let field: Field?
}

// A nominal type's member declarations, kept for inferring its associated
// types (with the type arguments of a generic instance).
struct TypeMembers {
    var methods: [FuncDecl]
    let fields: [Field]
    var params: [String: Ty]
    // What names mean inside the type, with those of its aliases.
    var names: [String: Ty] = [:]
}

// Whether `body` has a `return value` outside nested closures and
// functions (and labeled statements, as in the Rust checker).
func hasValueReturn(_ body: [Stmt], _ onlyNil: Bool = false) -> Bool {
    for s in body {
        switch s.kind {
        case .returnStmt(let v):
            if let e = v {
                if !onlyNil {
                    return true
                }
                if case .null = e.kind {
                    return true
                }
            }
        case .ifStmt(_, let a, let b):
            if hasValueReturn(a, onlyNil) || hasValueReturn(b ?? [], onlyNil) {
                return true
            }
        case .guardStmt(_, let b), .whileStmt(_, let b), .repeatWhile(let b, _), .forRange(_, _, _, _, let b),
                .forEach(_, _, _, let b), .block(let b), .deferStmt(let b):
            if hasValueReturn(b, onlyNil) {
                return true
            }
        case .switchStmt(_, let cases):
            for c in cases where hasValueReturn(c.body, onlyNil) {
                return true
            }
        case .doCatch(let b, let catches):
            if hasValueReturn(b, onlyNil) {
                return true
            }
            for c in catches where hasValueReturn(c.body, onlyNil) {
                return true
            }
        default:
            break
        }
    }
    return false
}

// The result type of a closure whose first `return value` gives it.
let closureInferred = Ty.existential(["$closure"])

struct InstanceWork {
    let name: String
    let fields: [Field]
    let methods: [FuncDecl]
    let types: [String: Ty]
}

// The library function that starts the task of an `async let`, and what the
// task does.
struct AsyncTask {
    let start: String
    let operation: Closure
}

// The type of something that the program names.
struct NamedType {
    // Where the name, or the expression that ends in it, is. The end may be
    // `noPlace`: that of the token at `at`.
    let at: Int
    let end: Int
    let name: String
    let type: String
}

// Keeps the types that the checker gives to names and members, and to
// variables where they are declared.
final class TypeRecorder {
    var isOn = true
    var types: [NamedType] = []

    init() {}

    func add(_ name: String, _ t: Ty, _ at: Int, _ end: Int) {
        // (`#function` is a literal.)
        if isOn && at >= 0 && !name.hasPrefix("#") {
            types.append(NamedType(at: at, end: end, name: plain(name), type: plain(display(t))))
        }
    }

    func add(_ e: Expr, _ t: Ty) {
        switch e.kind {
        case .name(let n), .member(_, let n), .implicitMember(let n):
            add(n, t, e.at, e.end)
        default:
            break
        }
    }
}

struct EarlierClauses {
    var depth = 0
    var names: Set<String> = []
}

struct Checker {
    var scopes: [[String: VarInfo]] = [[:]]
    // The variables of the clauses before the one of a condition being
    // checked, which may declare others of the same names.
    var earlierClauses = EarlierClauses()
    var funcs: [Sig] = []
    // Generic functions, checked per instance.
    var genericFuncs: [FuncDecl] = []
    // `f(` for the functions and methods `f` with `@autoclosure` parameters.
    var delaying: [String: Bool] = [:]
    // The type arguments in scope, by parameter name.
    var typeParams: [String: Ty] = [:]
    // Instances made so far ("name(labels)<types>"), and the bodies still
    // to check.
    var instances: [String] = []
    var pending: [PendingBody] = []
    // Members of generic types that may not be needed.
    let unneeded = Unneeded()
    // The bodies and types of the user's generics that were checked.
    var checkedBodies: [PendingBody] = []
    var typeInstances: [String] = []
    // Generic struct and enum declarations, by name, and the instances
    // still to finish.
    var genericStructs: [String: TypeDecl] = [:]
    var genericEnums: [String: EnumDecl] = [:]
    var instanceWork: [InstanceWork] = []
    // The types declared inside functions.
    var localTypes: [LocalType] = []
    // Where the first `Any` is, if there is one.
    var anyPlace = noPlace
    var erased = Erased()
    // Whether a generic initializer may get what an `any P` holds.
    var opensInit = false
    var genericsOK = false
    // Conditionally `Copyable` types, with the parameters that decide.
    var copyableWhen: [String: [String]] = [:]
    // Type aliases by full name ("Owner.Name" when nested), member
    // declarations for associated type inference, the bindings inferred so
    // far ("Type.Member"), the ones being inferred, and the protocols of
    // generic parameters checked with stand-in types.
    var aliases: [String: Ty] = [:]
    var typeMembers: [String: TypeMembers] = [:]
    var assocBindings: [String: Ty] = [:]
    var assocInferring: [String] = []
    var placeholders: [String: [String]] = [:]
    // Whether the type arguments resolved last name one of those.
    var openArgs = false
    // Types with an initializer in their own body (no memberwise one).
    var ownInit: [String] = []
    // The continuation whose type is being looked for, and that type.
    var resumedName = ""
    var resumedType: Ty? = nil
    // What the program's own methods are called.
    // (See `File`.)
    var saysAsAny = false
    // Whether the program has values of any type.
    var hasAny = false
    // Where the last collection literal that is no part of another value is.
    var alone = -2
    var ownMembers: [String: Bool] = [:]
    // The functions that take C's pointers (see pointerarguments.swift).
    // See `slots.swift`.
    var stored: [String: StoredFields] = [:]
    var takePointers: [String: [[PointerParameter]]] = [:]
    // Concurrency: whether each enclosing function (or task closure)
    // supports it, how many `await`s enclose the expression, whether it is
    // an assignment's target, and whether the program declares its own
    // `Task`.
    var asyncCtx: [Bool] = [true]
    var awaitDepth = 0
    var assignTarget = false
    var userTask = false
    // The library (see library.swift): its sources, its types' names, its
    // functions not used yet, and the names of the generic ones in use.
    let library: Library
    var libraryTypes: [String: Bool] = [:]
    // An extension says how `\(x)` shows some values.
    var shownByProgram = false
    // The library's protocols.
    var givenProtocols: [String: Bool] = [:]
    var libraryFuncs: [String: [FuncDecl]] = [:]
    // Those for members of built-in types, all the time.
    var memberFuncs: [String: [FuncDecl]] = [:]
    var libraryGenerics: [String: Bool] = [:]
    // The types of the values in `Expr.checked`, and where they come from.
    var checkedTypes: [Ty] = []
    var checkedSources: [Expr] = []
    // For the lowering to tinyIR: whether to keep the functions' bodies, by
    // symbol; what the expression checked last stands for; how many
    // expressions enclose the one being checked; the types a binary
    // operator's operands were given; and how a subscript was resolved.
    var keepBodies = false
    // The last `async let`, or nothing.
    var asyncTask: [AsyncTask] = []
    var bodies: [String: PendingBody] = [:]
    // The static properties, by full name, and enums' raw values (as text:
    // `i3` or `sname`).
    var staticDecls: [String: StaticDecl] = [:]
    var rawValues: [String: [String]] = [:]
    var rewrite: Rewrite? = nil
    // The operators that the program has functions for.
    var operatorNames: [String: Bool] = [:]
    var exprDepth = 0
    var operands: (Ty, Ty) = (.void, .void)
    var lastSubscript: CallRecord? = nil
    // The next closure is `withLock`'s: its parameter is the mutex's value.
    var lockClosure = false
    // Inferred opaque result types by `opaqueKey`, the functions still to
    // infer, and while inferring one: the first return's type.
    var opaque: [String: Ty] = [:]
    var opaquePending: [OpaqueWork] = []
    // The ones whose bodies are being looked at, and whether all
    // declarations are known.
    var opaqueOpen: [String] = []
    var opaqueReady = false
    // What `do` statements throw, if that is one type (see `catchKey`).
    var caughtTypes: [String: Ty] = [:]
    // Types to check once the `some P` that their associated types are is
    // known.
    var lateConformances: [String] = []
    // Those of the instances of generic types, which are not looked at before
    // a program uses them: each may make another instance.
    var opaqueMembers: [String: OpaqueWork] = [:]
    // The instances of generic types whose members are being registered.
    var filling = 0
    // The instances around the one whose members are being registered: the
    // generic type and the name of each.
    var around: [(String, String)] = []
    var inferring = false
    // How the result type is written that is inferred.
    var inferredShape: TypeRef? = nil
    var inferred: Ty? = nil
    var inferredAt = noPlace
    var inferredEnd = noPlace
    // The names of all local functions so far.
    var localNames: Set<String> = []
    // Local function signatures, by unique name, and the scopes a local
    // function's body cannot see.
    var localSigs: [String: Sig] = [:]
    // Set just before checking the body of a local function, which sees the
    // scopes and the `self` around it.
    var localFunction = false
    // Set just before checking an operand where an array slice may stand
    // for a copy (`Array(xs[1...])`, `xs[..<n].count`).
    // Whether the program imports Foundation.
    var foundation = false
    // Whether a protocol has an extension (whose members `any P` values have).
    // The members protocol extensions add, by protocol.
    var protoMembers: [String: [FuncDecl]] = [:]
    // Checking a `nonisolated` method: its actor's state is outside.
    var nonisolatedCtx = false
    var uncheckedSendable: [String] = []
    var sendableNames: [String: Bool] = [:]
    var finalClasses: [String] = []
    // How many optional chains (`a?.b`) enclose the expression.
    var optDepth = 0
    // What is declared with a type `T!` (see implicitunwrap.swift).
    var implicitNames: [String: Bool] = [:]
    // Where the name `mutableSpan` is, if the initial value of the variable
    // being declared is `place.mutableSpan`: the span uses the place while
    // it lasts, which selfhost/access.swift can only tell for a variable.
    // `noPlace - 1` once all of them are known to be right.
    var declaredSpan = noPlace
    // Numbers hidden temporaries.
    var counter = 0
    // How the call checked last was resolved, for the ownership checker,
    // and how many calls enclose the expression.
    var lastCall: CallRecord? = nil
    var callDepth = 0
    var structs: [String: StructInfo] = [:]
    // The result type of the function being checked; nil at the top level.
    var ret: Ty? = nil
    // The closure being checked infers an optional result (in `compactMap`).
    var nilReturns = false
    // Whether `return nil` before a value of a known type is no error yet.
    var skipNilReturns = false
    // Set for the closure argument of `compactMap`.
    var optionalResult = false
    var chainedCount = 0
    // For the language server: where the types of expressions and variables
    // go.
    var recorder: TypeRecorder? = nil
    // The rules of `--no-alloc` and `--strict-memory-safety`.
    var safety: SafetyRules? = nil
    // The struct whose method is being checked, and whether `self` is
    // mutable there.
    var selfType: String? = nil
    var selfMutating = false
    var throwCtx: [ThrowCtx] = [ThrowCtx(kind: "top")]
    // In a `rethrows` function, outside closures and `catch`: only what its
    // parameters throw may leave it.
    var rethrowing = false
    // For each closure being checked: the number of scopes outside it.
    var closureBases: [Int] = []
    // The property with observers that the function being checked uses
    // without those ("*" for all of them).
    var direct = ""
    // For each closure in `closureBases`: whether it captures anything.
    var closureCaptures: [Bool] = []
    // And where it starts and ends (nowhere, for a local function).
    var closurePlaces: [(Int, Int)] = []
    // What the local functions being checked capture, outermost first, with
    // how many closures and local functions enclose each.
    var localCaptures: [[Captured]] = []
    var localDepths: [Int] = []
    // The local functions being checked that were called from their bodies.
    var recursiveLocals: [String] = []
    var checkedLocals: [String] = []
    // Whether the closure checked last captures anything.
    var lastClosureCaptured = false
    // For each closure in `closureBases`: whether it is a non-escaping
    // argument, which may use `inout` parameters.
    var closureNonescaping: [Bool] = []
    // The next closure is an argument for a parameter that is not `@escaping`.
    var nonescapingArg = false
    // How many instances of generic types are inside many others.
    var deepInstances = 0
    // For `Step { $0 * 2 }` as the argument for a `Step<Int, N>`: the type
    // arguments that are known.
    var toldArguments: (String, [Ty?])? = nil
    // How many `try`s enclose the expression being checked.
    var tryDepth = 0
    // Whether a local variable has a property wrapper.
    var wrappedLocals = false
    // The type whose static member is being checked.
    var staticCtx: String? = nil
    var inInit = false
    // What the function being checked may not use yet, if it is an
    // initializer.
    var starting = Starting()
    // Whether the program has values of a type `T.Type`.
    var hasMetatypes = false
    // The functions that give the mirrors of types.
    var mirrors: [String: Sig] = [:]
    // The types whose number `__tsTypeId()` gave.
    var typeNumbers: [String] = []
    // The type of the last expression used as a statement.
    var lastValue = Ty.void
    // The structs in declaration order.
    var structOrder: [String] = []
    // The classes, superclasses first.
    var classOrder: [String] = []
    // Declared protocols, in declaration order.
    var protocols: [String: ProtocolDecl] = [:]
    var protocolOrder: [String] = []
    // Each type's protocols, inherited ones included.
    var conformances: [String: [String]] = [:]
    // The program extends `String` (see builtinextensions.swift), and the
    // members of it that only stand for the built-in ones.
    var extendedTypes: [String] = []
    // See protocolstatics.swift.
    var protocolStatics: [ProtocolStatic] = []
    // What holds the members that extensions add to the generic ones of
    // those, and the instances of that, by name.
    var extendedGenerics: [String: TypeDecl] = [:]
    var builtinInstances: [String: Ty] = [:]
    var forwarded: [String] = []
    // Where the names of types and (as `Type.case`) enum cases are.
    var typePlaces: [String: Int] = [:]
    var casePlaces: [String: Int] = [:]
    // Types whose `==` the compiler writes.
    var synthesizedEq: [String] = []
    // Whether the program uses the library's `Codable`, and which stored
    // properties and cases the members that codable.swift writes code, by
    // type and protocol.
    var addsCoding = false
    // The enums whose `<` is a synthesized one.
    var ownOrder: [String] = []
    var coded: [String: [String]] = [:]
    // What `Self` means in a signature being resolved.
    var resolveSelf: String? = nil
    // Whether some subscript is a function (see subscripts.swift).
    var functionSubscripts = false
    // Whether a property's getter is a method (see effects.swift).
    var getterMethods = false
    // The properties whose getter changes the value, beside a setter.
    var placedGetters: Set<String> = []
    // Whether a type has a method `callAsFunction` or `dynamicallyCall`
    // (see callable.swift).
    var callableTypes = false
    // The functions that take key paths (see keypaths.swift).
    var pathTakers: [String: Bool] = [:]
    // Whether a type has members that it finds out about (see
    // dynamicmembers.swift).
    var dynamicMembers = false
    // Whether there are pointers to what can't be copied (see slots.swift).
    var ownedPointers = false
    // Whether a protocol asks for subclasses of a class.
    var classBounds = false
    // The variable of a result builder whose type is looked for.
    var builtVariable = ""
    // Whether the program declares nested types.
    var hasNested = false
    // Whether the program uses `consume`.
    var sawConsume = false
    // Generic methods by type.
    var genericMethods: [String: [GenericMethod]] = [:]
    // Struct pointee types of pointer types.
    var pointerStructs: [Ty] = []
    // Where they are, and where the generic type being resolved is.
    var pointerPlaces: [Int] = []
    var pointerEnds: [Int] = []
    // The functions that `@_cdecl` exports (see exports.swift).
    var cExports: [CExport] = []
    var typeAt = noPlace
    var typeEnd = noPlace
    // Who can use what (see accesslevels.swift).
    let access = AccessRules()
    // What names in generic code refer to.
    var choice = StaticChoice()
    let never = NeverCalls()
    let escapes = Escapes()
    // Aliases declared in generic types, by the type's name.
    var genericAliases: [String: [(String, TypeRef)]] = [:]
    // The names of all associated types.
    var assocNames: [String: Bool] = [:]
    // `typealias` members of protocols and their extensions.
    var protocolAliases: [String: [(String, TypeRef)]] = [:]
    // Where the initializers are that every subclass has, too: those marked
    // `required` and those that protocols' extensions add; and those of
    // classes, by `requiredKey`.
    var requiredPlaces: [Int: Bool] = [:]
    // Where initializers marked `convenience` are named.
    var conveniencePlaces: [Int: Bool] = [:]
    // Initializers in extensions of protocols, which every class that
    // conforms gets, by where they are named.
    var givenInits: [Int: Bool] = [:]
    var requiredInits: [String: Bool] = [:]
    var facts = ClassFacts()
    // Where the function being checked is named.
    var current = noPlace
    // What `#function` is.
    var function = ""
    // The initializer being checked calls another one (`self.init`).
    var delegates = false
    // Whether the initializer being checked may give `nil` (`init?`).
    var failable = true
    // Where calls of initializers `init?` are that throw instead of giving
    // `nil`: in other initializers, and in the functions that stand for calls.
    var directInits: [Int: Bool] = [:]
    // Whether the function at hand stands for such calls. (Those of the
    // library all have the same place.)
    var standsForInit = false
    // What constrained extensions depend on (see constraints.swift).
    let constraints = Constraints()

    // A type C functions take: integers, floating point, Bool and pointers.
    func isFunction(_ t: Ty) -> Bool {
        if case .function = t {
            return true
        }
        return false
    }

    // A C function pointer's type: C scalars and raw pointers, optional or
    // not.
    func isCCallback(_ t: Ty) -> Bool {
        guard case .function(let ps, let r, "") = t else {
            return false
        }
        for p in ps where !isCallbackValue(p) {
            return false
        }
        return same(r, .void) || isCallbackValue(r)
    }

    func isCallbackValue(_ t: Ty) -> Bool {
        if case .pointer(.void, _) = t {
            return true
        }
        if case .optional(.pointer(.void, _)) = t {
            return true
        }
        return isNumeric(t) || same(t, .bool)
    }

    func isCType(_ t: Ty) -> Bool {
        if case .pointer = t {
            return true
        }
        return isNumeric(t) || same(t, .bool)
    }

    // A struct C has too: stored properties of C scalars and such structs.
    func isPointer(_ t: Ty) -> Bool {
        if case .pointer = t {
            return true
        }
        return false
    }

    // A pointer that may be NULL, as C struct fields may hold.
    func isOptionalPointer(_ t: Ty) -> Bool {
        if case .optional(let p) = t {
            return isPointer(p)
        }
        return false
    }

    func isCStruct(_ t: Ty) -> Bool {
        guard case .named(let n) = t, let info = structs[n], !info.isEnum, !info.isClass else {
            return false
        }
        for f in info.fields {
            guard let ft = f.ty, !f.weak, isCField(ft) else {
                return false
            }
        }
        return true
    }

    // What a C struct may hold; C arrays are tuples.
    func isCField(_ t: Ty) -> Bool {
        if case .tuple(_, let elems) = t {
            return !elems.isEmpty && elems.allSatisfy { isCField($0) }
        }
        return isNumeric(t) || same(t, .bool) || isPointer(t) || isOptionalPointer(t) || isCStruct(t)
    }

    // `UnsafeMutablePointer<T>.allocate(capacity: n)` (also as
    // `.allocate(capacity:)` with a pointer type expected),
    // `UnsafePointer(p)` and `UnsafeMutablePointer(mutating: p)`.
    mutating func pointerStaticCall(_ callee: Callee, _ args: [Arg], _ labels: [String], _ expected: Ty?) throws -> Ty? {
        var pt = Ty.void
        var name = ""
        // `UnsafePointer<Int>(p)`
        if case .type(let t) = callee, case .generic(let n, _) = t.kind, n == "UnsafeMutablePointer" || n == "UnsafePointer" {
            return try redirect(.name(n), args, expected)
        }
        switch callee {
        case .method(let recv, let m):
            if case .name("UnsafeMutableRawPointer") = recv.kind, m == "allocate" {
                return try redirect(.name("__tsRawAllocate"), args, expected)
            }
            guard case .typeExpr(let tr) = recv.kind, case .generic(let n, _) = tr.kind,
                n == "UnsafeMutablePointer" || n == "UnsafePointer"
            else {
                return nil
            }
            pt = try resolveValue(tr)
            name = m
        case .implicit(let m):
            var want = expected
            if let t = expected, let inner = optionalInner(t) {
                want = inner
            }
            guard let t = want, case .pointer = t else {
                return nil
            }
            pt = t
            name = m
        case .name(let n):
            if ["UnsafeMutableRawPointer", "UnsafeRawPointer", "OpaquePointer"].contains(n) && !isVariable(n) {
                return try rawPointer(n, args, labels)
            }
            if n != "UnsafeMutablePointer" && n != "UnsafePointer" {
                return nil
            }
            let mutable = n == "UnsafeMutablePointer"
            try expectArgs(n, labels, [mutable ? "mutating" : ""])
            let at = try expr(args[0].value, nil)
            if isOwnedSlots(at) {
                return try redirect(.name("__OwnedSlots"), args, expected)
            }
            if let kind = slotsName(at) {
                if mutable {
                    return try redirect(.name("__MutableSlots"), args, expected)
                }
                let label = kind == "__MutableSlots" ? "__of" : ""
                return try redirect(.name("__Slots"), [Arg(label: label, value: args[0].value)], expected)
            }
            guard case .pointer(let p, let m) = at else {
                throw CheckError(message: "cannot convert value of type '\(display(at))' to a pointer")
            }
            if mutable && m {
                throw CheckError(message: "'UnsafeMutablePointer(mutating:)' takes an 'UnsafePointer'")
            }
            return .pointer(p, mutable)
        default:
            return nil
        }
        guard case .pointer(_, let mutable) = pt else {
            return nil
        }
        if name != "allocate" || !mutable {
            throw CheckError(message: "type '\(display(pt))' has no member '\(name)'")
        }
        try expectArgs("allocate", labels, ["capacity"])
        try exprOf(args[0].value, .int)
        return pt
    }

    // The full name of the nested type `n` refers to here: `n` declared
    // in the type whose code is being checked (`Outer.n`), or in a type
    // enclosing it.
    func nestedTypeName(_ n: String) -> String? {
        if !hasNested {
            return nil
        }
        guard var scope = resolveSelf ?? selfType ?? staticCtx else {
            return nil
        }
        while true {
            let full = scope + "." + n
            if structs[full] != nil || genericStructs[full] != nil || genericEnums[full] != nil {
                return full
            }
            if let inner = genericInside(scope, n) {
                return inner
            }
            // (`S.SubSequence` of a parameter `S` is not in a type `S`.)
            guard !isStandIn(scope), let parts = splitLastDot(scope) else {
                return nil
            }
            scope = parts[0]
        }
    }

    // `T.Inner` for a type `T` (no variable shadowing it) with a nested
    // type `Inner`: the nested type's full name.
    mutating func nestedMember(_ base: Expr, _ m: String) -> String? {
        var owner = ""
        switch base.kind {
        case .name(let b) where !isVariable(b):
            owner = b
            // The name of a generic type inside itself.
            if let t = param(b), case .named(let n) = t {
                owner = n
            }
        case .typeExpr(let t) where m.first?.isUppercase == true && genericName(t) != nil:
            // `Stack<Int>.Node`
            if let found = try? resolveValue(t), case .named(let n) = found {
                owner = n
            }
        default:
            break
        }
        if structs[owner] == nil {
            return nil
        }
        let full = owner + "." + m
        if structs[full] != nil || genericStructs[full] != nil || genericEnums[full] != nil {
            return full
        }
        return nil
    }

    // Spells out nested type names in `e`: `Inner` (inside `Outer`) and
    // `Outer.Inner` both become the name `Outer.Inner`.
    mutating func qualifyNested(_ e: Expr) -> Expr {
        return qualified(e).placed(like: e)
    }

    mutating func qualified(_ e: Expr) -> Expr {
        switch e.kind {
        case .name(let n):
            if !isVariable(n), let full = nestedTypeName(n) {
                return .name(full)
            }
        case .member(let base, let m):
            let b = qualifyNested(base)
            if let full = nestedMember(b, m) {
                return .name(full)
            }
            return .member(b, m)
        case .call(let callee, let args):
            switch callee {
            case .name(let n):
                if !isVariable(n), let full = nestedTypeName(n) {
                    return .call(.name(full), args)
                }
            case .method(let recv, let m):
                let r = qualifyNested(recv)
                if let full = nestedMember(r, m) {
                    return .call(.name(full), args)
                }
                return .call(.method(r, m), args)
            default:
                break
            }
        default:
            break
        }
        return e
    }

    // ---- types -----------------------------------------------------------

    mutating func resolve(_ t: TypeRef) throws -> Ty {
        do {
            return try resolveType(t)
        } catch let error as CheckError {
            throw error.within(t.at, end: t.end)
        }
    }

    // Whether `n` is a member type of a generic parameter, as `T.Item`.
    func isOfParam(_ n: String) -> Bool {
        if let dot = n.firstIndex(of: ".") {
            return param(String(n[..<dot])) != nil
        }
        return false
    }

    mutating func resolveType(_ t: TypeRef) throws -> Ty {
        switch t.kind {
        case .name(let n):
            if let t = param(n) {
                return t
            }
            // (`S.Item` of a generic parameter `S`, also with a type `S` around.)
            let ofParam = isOfParam(n)
            if !ofParam, let t = aliases[n] {
                return t
            }
            // A stand-in for an associated type has a name like `T.Item`.
            if isStandIn(n), structs[n] != nil {
                return .named(n)
            }
            if !ofParam, let full = nestedTypeName(n) {
                // The full name of a nested type.
                if structs[full] == nil {
                    throw CheckError(message: "reference to generic type '\(full)' requires arguments in <...>")
                }
                return .named(full)
            }
            switch n {
            case "Int":
                return .int
            case "Double":
                return .double
            case "Bool":
                return .bool
            case "String":
                return .string
            case "Character":
                return .character
            case "Unicode.Scalar", "UnicodeScalar":
                return .named("Unicode.Scalar")
            case "Int8", "Int16", "Int32", "Int64", "UInt", "UInt8", "UInt16", "UInt32", "UInt64", "Float":
                return .sized(n)
            case "Void":
                return .void
            case "UnsafeMutableRawPointer", "OpaquePointer":
                return .pointer(.void, true)
            case "UnsafeRawPointer":
                return .pointer(.void, false)
            case "Any":
                return .existential([])
            default:
                // An associated type hides other types of its name.
                if assocNames[n] != nil, let owner = resolveSelf ?? selfType ?? staticCtx,
                    let t = try assocBinding(owner, n)
                {
                    return t
                }
                if !ofParam && structs[n] != nil {
                    return .named(n)
                }
                if let parts = splitLastDot(n) {
                    let base = parts[0]
                    let member = parts[1]
                    let known = placeholders[splitFirstDot(base).0] ?? []
                    if known.contains(anyMember) {
                        return .int
                    }
                    if let protos = placeholders[base] {
                        if member == "Magnitude" && protocolClosure(protos).contains(where: { hasMagnitude($0) }) {
                            return .sized("UInt")
                        }
                        if member == "Stride" && protocolClosure(protos).contains(where: { hasStride($0) }) {
                            return .int
                        }
                        // A generic parameter checked with a stand-in type:
                        // the member must be an associated type of one of
                        // its protocols.
                        var has = false
                        for p in protocolClosure(protos) {
                            if let d = protocols[p] {
                                for a in d.assoc where a.name == member {
                                    has = true
                                }
                            }
                            if member == "Element" && (p == "Sequence" || p == "IteratorProtocol") {
                                has = true
                            } else if member == "Iterator" && p == "Sequence" {
                                has = true
                            }
                        }
                        if !has {
                            throw CheckError(message: "'\(member)' is not a member type of type '\(base)'")
                        }
                        return .int
                    }
                    let bt = try resolve(.name(base))
                    // (`T.Iterator.Element`: the stand-ins say whether it is there.)
                    if same(bt, .int) && base.contains(".") && placeholders[splitFirstDot(base).0] != nil {
                        return .int
                    }
                    return try memberType(bt, member)
                }
                if n == "Self" {
                    guard let s = resolveSelf ?? selfType ?? staticCtx else {
                        throw CheckError(message: "'Self' is only available in a type")
                    }
                    return selfTypeOf(s)
                }
                if isProtocolName(n) {
                    // A bare protocol name is the existential `any P`.
                    return try existentialType([n], [t.at])
                }
                if genericStructs[n] != nil || genericEnums[n] != nil {
                    throw CheckError(message: "reference to generic type '\(n)' requires arguments in <...>")
                }
                // Inside a type, its associated types and nested aliases.
                if let owner = resolveSelf ?? selfType {
                    let bound = try assocBinding(owner, n)
                    if let t = bound {
                        return t
                    }
                    if ["Element", "Iterator", "Index", "SubSequence", "Indices"].contains(n) {
                        let me = selfTypeOf(owner)
                        if let t = try? memberType(me, n) {
                            return t
                        }
                        // (No type is made for the signature of a template.)
                        if !placeholders.isEmpty, conforms(me, "Sequence") || conforms(me, "IteratorProtocol") {
                            return .unknown
                        }
                    }
                    if t.at == noPlace, let error = unboundMember(owner, n) {
                        throw error
                    }
                }
                if n == placeholderType {
                    throw CheckError(message: "type placeholder not allowed here")
                }
                throw CheckError(message: "cannot find type '\(n)' in scope")
            }
        case .optional(let inner):
            return .optional(try resolveValue(inner))
        case .array(let elem):
            return .array(try resolveValue(elem))
        case .existential(let ps):
            return try constrainedType(ps, t.namesAt, t.primary)
        case .dict(let k, let v):
            let kt = try resolveValue(k)
            if !isHashable(kt) {
                throw CheckError(message: "type '\(display(kt))' does not conform to protocol 'Hashable'", at: k.at, end: k.end)
                    .noted("dictionary keys can be integers, 'Bool', 'String' or enums without payloads")
            }
            return .dict(kt, try resolveValue(v))
        case .tuple(let labels, let elems):
            var ts: [Ty] = []
            for e in elems {
                ts.append(try resolveValue(e))
            }
            return .tuple(labels, ts)
        case .generic(inoutName, let args):
            return .inoutOf(try resolveValue(args[0]))
        case .generic(let n, let args):
            var types: [Ty] = []
            // (`Task<Void, Never>` has a library type of its own.)
            let voidOK = ["Task", "CheckedContinuation", "UnsafeContinuation"].contains(n)
            for a in args {
                types.append(voidOK ? try resolve(a) : try resolveValue(a))
            }
            if n == "__Metatype", case .existential = types[0] {
                // (A generic parameter that stands for it is fine.)
                if case .name(let given) = args[0].kind, typeParams[given] != nil {
                } else {
                    return try anyMetatype(types[0])
                }
            }
            if n == "__Metatype", let any = try classMetatype(types[0]) {
                if case .name(let given) = args[0].kind, typeParams[given] != nil {
                } else {
                    return any
                }
            }
            typeAt = t.at
            typeEnd = t.end
            openArgs = args.contains { a in placeholders.contains { mentionsName(a, $0.key) } }
            defer { openArgs = false }
            return try genericType(n, types)
        case .function(let ps, let r, let effects):
            var pts: [Ty] = []
            for p in ps {
                pts.append(try resolveValue(p))
            }
            let (result, thrown) = splitThrows(r)
            let error = try thrown.map { try errorNamed($0) }
            // (`throws(Never)` is a function that does not throw.)
            var throwing = throwsIn(effects)
            if let e = error, case .named("Never") = e {
                throwing = false
            }
            return .function(pts, asResult(try resolve(result)), effectsOf(effects.hasPrefix("async"), throwing, error))
        case .member(let outer, let m):
            let base = try resolve(outer)
            if case .generic(let n, _) = outer.kind, onlyParameter(n, base, m, t.at) {
                throw CheckError(message: "'\(m)' is not a member type of '\(display(base))'", at: t.at, end: t.end)
            }
            return hasUnknown(base) ? base : try memberType(base, m, t.at, t.end)
        case .opaque:
            throw CheckError(message: "'some' types are only supported for function parameters and results")
        }
    }

    // `any P & Q`: checks that each name is a protocol that can be used
    // as a type.
    mutating func existentialType(_ ps: [String], _ places: [Int]) throws -> Ty {
        for k in 0..<ps.count {
            let p = ps[k]
            let place = k < places.count ? places[k] : noPlace
            if !isProtocolName(p) {
                if structs[p] != nil || isBuiltinTypeName(p) {
                    throw CheckError(message: "'any' requires a protocol, but '\(p)' is not one", at: place)
                }
                throw CheckError(message: "cannot find type '\(p)' in scope", at: place)
            }
            if selfProtocols.contains(p) {
                throw CheckError(message: "'any \(p)' is not supported yet", at: place)
                    .noted("use a generic parameter such as '<T: \(p)>'")
            }
        }
        var once: [String] = []
        for p in ps where !once.contains(p) {
            once.append(p)
        }
        for p in protocolClosure(once) where constraints.known[p] == nil {
            try findKnown(p)
        }
        return .existential(once.sorted())
    }

    // The requirements callable on an `any P` value, as signatures (a
    // property's has kind "getter").
    mutating func existentialReqs(_ ps: [String]) throws -> [Sig] {
        var out: [Sig] = []
        let bounds = writtenBounds(ps)
        for p in protocolClosure(ps) {
            if p == "CustomStringConvertible" {
                var sig = Sig(name: "description", labels: [], params: [], ret: .string)
                sig.kind = "getter"
                out.append(sig)
                continue
            }
            guard let d = protocols[p] else {
                continue
            }
            // (`openedMember` calls the others.)
            for f in d.funcs.map({ withBounds($0, bounds) }) where f.kind == "normal" && isSimple(f, ps) {
                var sig = try signature(f, nil)
                sig.kind = "normal"
                out.append(sig)
            }
            for r in d.props where !r.isStatic {
                let type = replacedNames(r.type, bounds)
                if isOfSelf(type, ps) {
                    continue
                }
                var sig = Sig(name: r.name, labels: [], params: [], ret: asResult(try resolve(type)))
                sig.kind = "getter"
                sig.isImplicit = r.type.isForced
                out.append(sig)
            }
        }
        // Members a protocol extension adds are called the same way.
        for p in protocolClosure(ps) {
            // An `any P` does not know whether it meets requirements.
            for f in protoMembers[p] ?? [] where f.requires.isEmpty && !isNamed(f.name, "subscript")
                && (f.kind == "normal" || f.kind == "getter") {
                let f = withBounds(f, bounds)
                if isSimple(f, ps) {
                    var sig = try signature(f, nil)
                    sig.kind = f.kind
                    out.append(sig)
                }
            }
        }
        var seen: [Sig] = []
        for r in out {
            var dup = false
            for x in seen where x.kind == r.kind && x.name == r.name && x.labels == r.labels {
                if r.kind == "getter" || sameTypes(x.params, r.params) && same(x.ret, r.ret) {
                    dup = true
                }
            }
            if !dup {
                seen.append(r)
            }
        }
        return seen
    }

    // Whether every `any P` calls the member `f` alike.
    func isSimple(_ f: FuncDecl, _ any: [String]) -> Bool {
        if !f.generics.isEmpty || f.isMutating || f.isAsync {
            return false
        }
        for x in f.params where isOfSelf(x.type, any) || x.isInout || x.variadic {
            return false
        }
        return f.ret.map { !isOfSelf($0, any) } ?? true
    }

    // `x.name` or `x.name(...)` on an `any P` value. Nil for what
    // `openedMember` calls.
    mutating func existentialMember(
        _ ps: [String], _ name: String, _ kind: String, _ labels: [String], _ args: [Arg] = [], _ expected: Ty? = nil
    ) throws -> Sig? {
        if name.hasPrefix("__w"), let n = Int(name.dropFirst(3)), n < erased.opened.count {
            return Sig(name: name, labels: [], params: [], ret: erased.opened[n].ret)
        }
        let reqs = try existentialReqs(ps)
        let all = reqs.filter { $0.kind == kind && $0.name == name && (kind == "getter" || $0.labels == labels) }
        return all.count > 1 ? try overload(all, all[0], args, "", expected) : all.first
    }

    // The error for a member that the values of an `any P` do not have.
    mutating func noExistentialMember(_ ps: [String], _ name: String, _ kind: String) throws -> CheckError {
        let reqs = try existentialReqs(ps)
        var note = "only protocol requirements can be used on an 'any' value"
        if reqs.contains(where: { $0.name == name }) {
            note = "'\(name)' is a requirement with different argument labels or a property"
            if kind == "getter" {
                note = methodNote(name)
            }
        }
        return CheckError(message: "value of type '\(display(.existential(ps)))' has no member '\(name)'", at: namePlace)
            .noted(note)
    }

    // Whether nominal type `t` (or a superclass) conforms to `p`.
    func conformsTo(_ t: String, _ p: String) -> Bool {
        if p.hasSuffix(".Type") {
            return conforms(.named(t), p)
        }
        if p == "Equatable" || p == "Hashable", structs[t]!.isEnum && equatable(.named(t)) {
            return true
        }
        if p == "__Integer" {
            return counts(.named(t))
        }
        // `T: SomeClass`
        let ofClass = constraints.userClasses[p] != nil
        if p == "AnyObject" {
            return structs[t]!.isClass && !structs[t]!.noncopyable
        }
        var cur: String? = t
        while let c = cur {
            if conformances[c]?.contains(p) == true || (ofClass && c == p) {
                return true
            }
            cur = structs[c]!.superclass
        }
        return false
    }

    // Whether a value of type `have` can be wrapped as `want` (`any P`).
    func erasable(_ have: Ty, _ want: Ty) -> Bool {
        guard case .existential(var ps) = want else {
            return false
        }
        // `any P<Int>.Type`
        if let t = metatypeOf(have), let of = anyOfMetatype(ps), !bounds(of).isEmpty {
            return erasable(t, .existential(of))
        }
        if !constraints.known.isEmpty && !same(have, want) {
            for k in 0..<ps.count {
                if let known = constraints.known[ps[k]] {
                    if !hasBounds(have, known) {
                        return false
                    }
                    ps[k] = known.base
                }
            }
        }
        if case .existential(let held) = have {
            let all = protocolClosure(held)
            return !same(have, want) && ps.allSatisfy { all.contains($0) }
        }
        if ps.isEmpty {
            switch have {
            case .named(let n):
                return structs[n]!.isClass || !isNoncopyable(have)
            case .string, .character, .bool, .dict, .tuple, .function, .void:
                return true
            case .array(.existential), .optional(.existential):
                return true
            case .array(let part), .optional(let part):
                return memberOwner(part) != nil || isCollection(part) || genericParts(part)?.0 == otherValue
            default:
                return isNumeric(have)
            }
        }
        if extended && (extendedName(have) != nil || genericParts(have) != nil) {
            // What an extension declares counts, and what the library's
            // protocols say.
            return ps.contains(where: { extensionConforms(have, $0) || protocols[$0] == nil })
                && ps.allSatisfy { conforms(have, $0) }
        }
        guard case .named(let n) = have else {
            return false
        }
        for p in ps where !conformsTo(n, p) {
            return false
        }
        return true
    }

    // The type of a value.
    mutating func resolveValue(_ t: TypeRef) throws -> Ty {
        return asValue(try resolve(t))
    }

    // Checks `e`, whose value is used.
    mutating func value(_ e: Expr, _ expected: Ty?) throws -> Ty {
        return valueType(e, try expr(e, expected))
    }

    // Notes that the value `e` is no part of another: a collection literal
    // needs its type written there if that has `Any`.
    mutating func noteAlone(_ e: Expr) {
        switch e.kind {
        case .paren(let inner), .tryExpr(_, let inner):
            noteAlone(inner)
        case .array, .dict:
            alone = e.at
        default:
            break
        }
    }

    // Makes `elems`, with these `types`, the elements of the literal at `at`,
    // which have nothing else in common, values of `Any`, or of `Any?`.
    // `key`: the type of the keys, if they are the values of a dictionary.
    mutating func elementsAsAny(_ elems: [Expr], _ types: [Ty], _ at: Int, _ key: Ty?) throws -> Ty {
        let hasNil = types.contains { t in
            if case .null = t {
                return true
            }
            return optionalInner(t) != nil
        }
        if alone == at || !hasAny {
            let of = key.map { display($0) + " : " } ?? ""
            throw CheckError(
                message:
                "heterogeneous collection literal could only be inferred to '[\(of)\(hasNil ? "Any?" : "Any")]'; add explicit type annotation if this is intentional"
            )
        }
        var any = try resolveValue(.name("Any"))
        if hasNil {
            any = .optional(any)
        }
        for (k, x) in elems.enumerated() {
            try convert(types[k], any, x)
        }
        return any
    }

    // The element type of a collection literal without context: the
    // elements' common type.
    mutating func unifyElements(_ elems: [Expr], _ at: Int, _ key: Ty? = nil) throws -> Ty {
        // `.a` has the type of the others: `[E.b, .a]`.
        // (And `[]` that of the others: `[[1], []]`.)
        // (So have their parts: `[(1, E.b), (2, .a)]`.)
        if let t = try tuplesWithNil(elems) {
            return t
        }
        let open = elems.map { isImplicitMember($0) || isEmptyLiteral($0) || hasOpenPart($0) }
        let own = zip(open, elems).contains { !$0 && !isNilLiteral($1) }
        var types: [Ty] = []
        for (k, x) in elems.enumerated() {
            types.append(own && open[k] ? .unknown : try value(x, nil))
        }
        // `[shelf, [1, 2]]` with a `shelf` that a literal can be.
        let literals = elems.map { isLiteral($0) || isStrLiteral($0) || isCollectionLiteral($0) }
        if literals.contains(true), let i = elems.indices.first(where: { !literals[$0] && isNamedType(types[$0]) }) {
            let want = types[i]
            for k in elems.indices where literals[k] && !open[k] && !same(types[k], want) {
                if let t = try? expr(elems[k], want) {
                    types[k] = t
                } else {
                    _ = try value(elems[k], nil)
                }
            }
        }
        var found: Ty? = nil
        for t in types where found == nil {
            switch t {
            case .null, .unknown:
                continue
            default:
                found = t
            }
        }
        if own {
            for k in 0..<elems.count where open[k] {
                types[k] = try value(elems[k], found)
            }
        }
        guard var t = found else {
            throw CheckError(message: "'nil' requires a contextual type")
        }
        // Integer literals join a floating-point type, as in `[1, 2.5]`.
        if same(t, .int) {
            for x in types where same(x, .double) {
                t = .double
            }
        }
        // Those in a literal, too, as in `[[1], [2.5]]`.
        for x in types {
            t = joinedNumbers(t, x) ?? t
        }
        var hasNil = false
        for x in types {
            if case .null = x {
                hasNil = true
            }
            if let inner = optionalInner(x), same(inner, t) {
                hasNil = true
            }
        }
        t = commonClass(t, types)
        let classType = try commonClassType(types)
        t = classType ?? t
        if hasNil && optionalInner(t) == nil {
            t = .optional(t)
        }
        let natural = types
        for k in 0..<elems.count {
            var have = types[k]
            if classType != nil {
                try convert(have, t, elems[k])
            } else if !same(have, t)
                && (isLiteral(elems[k]) || (joinedNumbers(have, t).map { same($0, t) } == true && plainExpr(elems[k])))
            {
                have = try expr(elems[k], t)
            }
            if !convertible(have, t) {
                return try elementsAsAny(elems, natural, at, key)
            }
        }
        return t
    }

    // The type of the tuples `elems` where some have a `nil`:
    // `[(1, nil), (2, "b")]`. Nil if none has, or no other says of what type.
    mutating func tuplesWithNil(_ elems: [Expr]) throws -> Ty? {
        var labels: [String] = []
        var types: [Ty?] = []
        var nils: [Bool] = []
        // The columns that have literals, and those that have others.
        var mixed = (literals: [Int](), others: [Int]())
        for x in elems {
            guard case .tuple(let names, let values) = x.kind else {
                return nil
            }
            for i in 0..<values.count {
                if types.count <= i {
                    labels.append(names[i])
                    types.append(nil)
                    nils.append(false)
                }
                if isNilLiteral(values[i]) {
                    nils[i] = true
                } else if isLiteral(values[i]) || isStrLiteral(values[i]) {
                    mixed.literals.append(i)
                } else if !isImplicitMember(values[i]) && !isEmptyLiteral(values[i]) {
                    mixed.others.append(i)
                }
            }
        }
        let columns = mixed
        let isMixed = columns.literals.contains { columns.others.contains($0) }
        if !nils.contains(true) {
            return isMixed ? try? tuplesJoined(elems, labels, types, nils) : nil
        }
        return try tuplesJoined(elems, labels, types, nils)
    }

    mutating func tuplesJoined(_ elems: [Expr], _ labels: [String], _ empty: [Ty?], _ nils: [Bool]) throws -> Ty? {
        var types = empty
        // Whether the type so far is that of a literal.
        var byLiteral = nils.map { _ in false }
        for x in elems {
            guard case .tuple(_, let values) = x.kind else {
                continue
            }
            for i in 0..<values.count {
                let value = values[i]
                if isImplicitMember(value) || isEmptyLiteral(value) || isNilLiteral(value) {
                    continue
                }
                let literal = isLiteral(value) || isStrLiteral(value)
                if let t = types[i], literal ? !byLiteral[i] || !same(t, .int) : !byLiteral[i] {
                    continue
                }
                types[i] = try self.value(value, nil)
                byLiteral[i] = literal
            }
        }
        var all: [Ty] = []
        for i in 0..<types.count {
            guard let t = types[i] else {
                return nil
            }
            all.append(nils[i] && optionalInner(t) == nil ? .optional(t) : t)
        }
        let t = Ty.tuple(labels, all)
        for x in elems {
            try exprOf(x, t)
        }
        return t
    }

    // The type of literals of the types `a` and `b` where the integers in one
    // can become the floating-point numbers of the other: `(2.5, 1)` and
    // `(2, 0)`. Nil if they differ in more than that.
    func joinedNumbers(_ a: Ty, _ b: Ty) -> Ty? {
        if same(a, b) {
            return a
        }
        switch (a, b) {
        case (.int, _) where isFloat(b):
            return b
        case (_, .int) where isFloat(a):
            return a
        case (.array(let x), .array(let y)):
            return joinedNumbers(x, y).map { .array($0) }
        case (.dict(let k, let x), .dict(let l, let y)):
            guard let key = joinedNumbers(k, l), let value = joinedNumbers(x, y) else {
                return nil
            }
            return .dict(key, value)
        case (.tuple(let ls, let xs), .tuple(let ms, let ys)) where xs.count == ys.count:
            var labels: [String] = []
            var all: [Ty] = []
            for k in 0..<xs.count {
                guard let t = joinedNumbers(xs[k], ys[k]), ls[k] == ms[k] || ls[k].isEmpty || ms[k].isEmpty else {
                    return nil
                }
                labels.append(ls[k].isEmpty ? ms[k] : ls[k])
                all.append(t)
            }
            return .tuple(labels, all)
        default:
            return nil
        }
    }

    // Objects of several classes are of the one that all inherit from.
    func commonClass(_ t: Ty, _ types: [Ty]) -> Ty {
        guard isClass(t) else {
            return t
        }
        for name in ancestors(t) where types.allSatisfy({ isClass($0) && ancestors($0).contains(name) }) {
            return .named(name)
        }
        return t
    }

    // Whether two tuple types differ at most in labels that one of them
    // leaves out.
    func relabeled(_ have: Ty, _ want: Ty) -> Bool {
        guard case .tuple(let ls, let xs) = have, case .tuple(let ms, let ys) = want, xs.count == ys.count, xs.count > 0 else {
            return false
        }
        for k in 0..<xs.count where !same(xs[k], ys[k]) || (ls[k] != ms[k] && ls[k] != "" && ms[k] != "") {
            return false
        }
        return true
    }

    func convertible(_ have: Ty, _ want: Ty) -> Bool {
        if same(have, want) || upcastable(have, want) || erasable(have, want) {
            return true
        }
        if case .void = have {
            return convertible(unitType, want)
        }
        if pathConversion(.null, have, want) != nil {
            return true
        }
        // A tuple is usable as one with or without labels.
        if relabeled(have, want) {
            return true
        }
        if fittingFunction(have, want) || fittingTuple(have, want) || fittingCollection(have, want) || superBound(have, want) != nil {
            return true
        }
        // A mutable pointer is usable as an immutable one.
        if case .pointer(let to, true) = have, case .pointer(let what, false) = want, same(to, what) {
            return true
        }
        // A function that does not throw can be used where one may.
        if case .function(let ps, let r, let has) = have, case .function(let qs, let q, let may) = want {
            if throwsIn(has), let e = errorIn(may), errorIn(has).map({ same($0, e) }) != true {
                return false
            }
            return sameTypes(ps, qs) && same(r, q) && (throwsIn(may) || !throwsIn(has))
                && has.hasPrefix("async") == may.hasPrefix("async")
        }
        guard let inner = optionalInner(want) else {
            return false
        }
        switch have {
        case .null:
            return true
        case .optional(let x):
            return convertible(have, inner) || erasable(x, inner) || fittingCollection(x, inner)
        default:
            return convertible(have, inner)
        }
    }

    // Checks that a value of type `have` can be used as a `want`, wrapping
    // it in optionals where Swift does so implicitly.
    // Checks that `value`, which is a `have`, can be used as a `want`; the
    // error says where that is needed (`note`).
    mutating func convert(_ from: Ty, _ want: Ty, _ value: Expr? = nil, _ note: String = "") throws {
        let have = value == nil || same(from, want) ? from : valueType(value!, from)
        noteErased(have, want)
        // (What `checked` notes stays: only for what may need it.)
        if case .named = want, pathFamily(have) != nil,
            let made = pathConversion(checked(have, value ?? .null), have, want)
        {
            // (So that it is there.)
            _ = try expr(made, nil)
        }
        if fittingFunction(have, want) {
            _ = try expr(fittedFunction(checked(have, value ?? .null), have), want)
        }
        if fittingTuple(have, want) {
            _ = try expr(fittedTuple(checked(have, value ?? .null), have, want), want)
        }
        try checkCollection(have, want, value)
        if extended && erasable(have, want) {
            try instantiateExtended(have)
        }
        if let rules = safety, rules.isOn, rules.noAlloc, let e = value, access.isUser(e.at), erases(have, want) {
            rules.allocates("wrapping a value in an 'any' type", e.at, e.end)
        }
        if !convertible(have, want) {
            if let e = value, let inner = optionalInner(have), isImplicit(e, want) {
                try convert(inner, want, Expr.force(e).placed(like: e), note)
                return
            }
            do {
                try convertFunction(have, want)
            } catch let error as CheckError {
                throw (note.isEmpty ? error : error.noted(note)).within(value?.at ?? noPlace, end: value?.end ?? noPlace)
            }
        }
    }

    // Checks the collection that takes the place of `value`, if one does.
    mutating func checkCollection(_ have: Ty, _ want: Ty, _ value: Expr?) throws {
        if fittingCollection(have, want) {
            _ = try expr(fittedCollection(checked(have, value ?? .null), want), want)
        } else if let inner = optionalInner(want) {
            if let x = optionalInner(have), fittingCollection(x, inner) {
                _ = try expr(fittedCollection(checked(x, value ?? .null), inner), inner)
            } else {
                try checkCollection(have, inner, value)
            }
        }
    }

    // Checks the value `e`, which must be a `want`.
    mutating func exprOf(_ e: Expr, _ want: Ty) throws {
        try convert(try expr(e, want), want, e)
    }

    func convertFunction(_ have: Ty, _ want: Ty) throws {
        // A function that does not throw can be used where one may.
        if case .function(let hp, let hr, let he) = have, case .function(let wp, let wr, let we) = want,
            sameTypes(hp, wp), same(hr, wr)
        {
            if throwsIn(he) && !throwsIn(we) {
                throw CheckError(
                    message:
                    "invalid conversion from throwing function of type '\(display(have))' to non-throwing function type '\(display(want))'"
                )
            }
            if throwsIn(he), let e = errorIn(we), errorIn(he).map({ same($0, e) }) != true {
                let given = errorIn(he).map { display($0) } ?? "any Error"
                throw CheckError(message: "invalid conversion of thrown error type '\(given)' to '\(display(e))'")
            }
            if he.hasPrefix("async") && !we.hasPrefix("async") {
                throw CheckError(
                    message:
                    "invalid conversion from 'async' function of type '\(display(have))' to synchronous function type '\(display(want))'"
                )
            }
            return
        }
        switch have {
        case .null:
            throw CheckError(
                message: "'nil' cannot initialize or be assigned to non-optional type '\(display(want))'")
        default:
            break
        }
        if case .existential(let ps) = optionalInner(want) ?? want, ps.isEmpty {
            switch have {
            case .named, .unknown:
                break
            default:
                throw CheckError(message: "values of type '\(display(have))' as 'Any' are not supported yet")
            }
        }
        if let inner = optionalInner(have), same(inner, want) {
            throw CheckError(
                message:
                "value of optional type '\(display(have))' must be unwrapped to a value of type '\(display(want))'"
            )
                .noted("use 'if let', 'guard let', '??' or '!' to unwrap it")
        }
        throw mismatch(have, want)
    }

    // ---- scopes ----------------------------------------------------------

    mutating func declare(_ name: String, _ ty: Ty, _ mutable: Bool, _ place: Int = noPlace, end: Int = noPlace) throws {
        recorder?.add(name, ty, place, end)
        let last = scopes.count - 1
        if scopes[last][name] != nil {
            if earlierClauses.depth != scopes.count || !earlierClauses.names.contains(name) {
                throw CheckError(message: "invalid redeclaration of '\(name)'", at: place, end: end)
            }
            earlierClauses.names.remove(name)
        }
        scopes[last][name] = VarInfo(ty: ty, mutable: mutable)
    }

    // Swift's lookup order: locals, then members of `self`, then globals.
    func lookup(_ name: String) -> Resolved {
        if isLocalFunction(name) {
            return .none
        }
        if let near = lookupNear(name) {
            return near
        }
        if let v = scopes[0][name] {
            return .variable(v)
        }
        // Globals declared outside `main.swift`.
        if let g = structs[globalsEnum] {
            if var v = g.statics[name] {
                v.label = nil
                return .variable(v)
            }
            for get in g.staticGetters where get.name == name {
                var v = VarInfo(ty: get.ret, mutable: false)
                v.isImplicit = get.isImplicit
                return .variable(v)
            }
        }
        return .none
    }

    // The type of the literal `base` in `["+": 1, "-": 2][c]` with a `c` that
    // is no `String`: its keys are what `c` is.
    mutating func keysOfIndex(_ base: Expr, _ index: Expr) -> Ty? {
        guard case .dict(let keys, _) = base.kind, !keys.isEmpty else {
            return nil
        }
        for k in keys {
            guard case .str = k.kind else {
                return nil
            }
        }
        guard let key = try? expr(index, nil), !same(key, .string), let all = try? expr(base, nil), case .dict(_, let value) = all else {
            return nil
        }
        return .dict(key, value)
    }

    // Reports a use, at `place`, of what is declared around a local type in
    // that type.
    func checkOuter(_ name: String, _ place: Int, _ end: Int) throws {
        if localTypes.isEmpty {
            return
        }
        for t in localTypes where t.at <= place && place < t.end {
            guard let outer = t.names.first(where: { $0.name == name }), lookupNear(name) == nil else {
                continue
            }
            if t.kind == "func" {
                throw CheckError(
                    message: "using '\(name)' in a generic function declared next to it is not supported yet", at: place, end: end)
            }
            throw CheckError(
                message: outer.isFunc
                    ? "using the local function '\(name)' in a type declared next to it is not supported yet"
                    : "\(t.kind) declaration cannot close over value '\(name)' defined in outer scope", at: place, end: end)
        }
    }

    // Local variables and members.
    func lookupNear(_ name: String) -> Resolved? {
        var i = scopes.count - 1
        while i >= 1 {
            if let v = scopes[i][name] {
                return .variable(v)
            }
            i -= 1
        }
        if let s = selfType, let info = structs[s], let f = fieldNamed(info, name), let t = f.ty {
            return .selfField(t)
        }
        if let s = selfType, let g = getterNamed(s, name) {
            return .selfField(g.ret)
        }
        if let s = selfType, let me = builtinSelf(s), let t = builtinProperty(me, name) {
            return .selfField(t)
        }
        if let s = staticCtx {
            if let v = structs[staticHolder(s, name)]!.statics[name] {
                return .variable(v)
            }
            for g in structs[s]!.staticGetters where g.name == name {
                var v = VarInfo(ty: g.ret, mutable: false)
                v.isImplicit = g.isImplicit
                return .variable(v)
            }
        }
        return nil
    }

    func displayName(_ name: String) -> String {
        switch lookup(name) {
        case .variable(let v):
            return v.label ?? name
        default:
            return name
        }
    }

    // `T` in `T.member`: a type name that no variable shadows.
    func typeNamed(_ e: Expr) -> String? {
        guard case .name(let n) = e.kind, !isVariable(n) else {
            return nil
        }
        if n == "Self" {
            return selfType ?? staticCtx
        }
        if let t = param(n) {
            return memberOwner(t)
        }
        return structs[n] != nil ? n : nil
    }

    // The number type that `n` names: `Int`, or `T` in a function that is
    // checked for one.
    func numberNamed(_ n: String) -> Ty? {
        if let t = param(n) {
            return isNumeric(t) ? t : nil
        }
        if n == "Self", let s = selfType ?? staticCtx {
            return numericByName(s)
        }
        return numericByName(n)
    }

    // Whether the library protocol `p` asks for a `Magnitude`.
    func hasMagnitude(_ p: String) -> Bool {
        return [
            "Numeric", "SignedNumeric", "BinaryInteger", "FixedWidthInteger", "SignedInteger", "UnsignedInteger",
            "FloatingPoint", "BinaryFloatingPoint",
        ].contains(p)
    }

    // Whether the library protocol `p` asks for a `Stride`.
    func hasStride(_ p: String) -> Bool {
        return p == "Strideable" || (hasMagnitude(p) && p != "Numeric" && p != "SignedNumeric")
    }

    // The type that `e`, written `T.Magnitude` or `T.Stride`, names.
    func magnitudeNamed(_ e: Expr) -> Ty? {
        guard case .member(let base, let member) = e.kind else {
            return nil
        }
        return magnitudeOf(base, member)
    }

    // The type `base.Magnitude` or `base.Stride` of a number type.
    func magnitudeOf(_ base: Expr, _ member: String) -> Ty? {
        guard member == "Magnitude" || member == "Stride", case .name(let n) = base.kind, !isVariable(n),
            let t = numberNamed(n)
        else {
            return nil
        }
        return member == "Stride" ? strideType(t) : magnitudeType(t)
    }

    // The `Stride` of the number type `t`.
    func strideType(_ t: Ty) -> Ty {
        return isInteger(t) ? .int : t
    }

    // The `Magnitude` of the number type `t`.
    func magnitudeType(_ t: Ty) -> Ty {
        let name = display(t)
        return name.hasPrefix("Int") ? numericByName("U" + name) ?? t : t
    }

    // The type of `Int.max`, `Double.pi` and the like.
    func numberMember(_ t: Ty, _ field: String) throws -> Ty {
        let integer = isInteger(t)
        if field == "zero" || (integer && (field == "max" || field == "min")) {
            return t
        }
        if integer && field == "bitWidth" {
            return .int
        }
        let constants = [
            "pi", "infinity", "nan", "signalingNaN", "greatestFiniteMagnitude", "ulpOfOne", "leastNormalMagnitude",
            "leastNonzeroMagnitude",
        ]
        if !integer && constants.contains(field) {
            return t
        }
        throw CheckError(message: "type '\(display(t))' has no member '\(field)'", at: namePlace)
    }

    // The type that has the static stored property `n` of `s`: `s`, or a class
    // it inherits from.
    func staticHolder(_ s: String, _ n: String) -> String {
        var at: String? = s
        while let t = at, let info = structs[t] {
            if info.statics[n] != nil {
                return t
            }
            at = info.superclass
        }
        return s
    }

    // `T.member`: a static property or computed static property.
    func staticMember(_ t: String, _ field: String) -> VarInfo? {
        if let v = structs[staticHolder(t, field)]!.statics[field] {
            return v
        }
        for g in structs[t]!.staticGetters where g.name == field {
            var v = VarInfo(ty: g.ret, mutable: false, label: "\(t).\(field)")
            v.isImplicit = g.isImplicit
            return v
        }
        return nil
    }

    // The functions of `items`, and the generic ones checked, that mention
    // a global declared without a value, and where they are.
    func lateUsers(_ items: [Item]) -> [(Int, [String])] {
        var late: [String] = []
        for item in items {
            if case .statement(let s) = item, case .varDecl(let mutable, let n, let ty, nil) = s.kind {
                if mutable, let t = ty, case .optional = t.kind {
                    continue
                }
                late.append(n)
            }
        }
        var out: [(Int, [String])] = []
        if late.isEmpty {
            return out
        }
        var c = self
        c.scopes = [scopes[0]]
        func add(_ f: FuncDecl, _ owner: String?) {
            var used: [String] = []
            collectNames(f.body, f.params.map { $0.name }, &used)
            let isStatic = f.kind == "static" || f.kind == "staticGetter"
            c.selfType = isStatic ? nil : owner
            c.staticCtx = isStatic ? owner : nil
            var globals: [String] = []
            for n in used where late.contains(n) {
                if case .variable = c.lookup(n) {
                    globals.append(n)
                }
            }
            if !globals.isEmpty {
                out.append((f.nameAt, globals))
            }
        }
        for item in items {
            switch item {
            case .function(let f) where f.generics.isEmpty:
                add(f, nil)
            case .typeDecl(let d) where d.generics.isEmpty:
                for m in d.body.methods where m.generics.isEmpty {
                    add(m, d.name)
                }
            case .enumDecl(let d) where d.generics.isEmpty:
                for m in d.body.methods where m.generics.isEmpty {
                    add(m, d.name)
                }
            default:
                break
            }
        }
        for p in checkedBodies {
            add(p.decl, p.owner)
        }
        return out
    }

    // The type (or the hidden one of globals) whose computed static property
    // `e` is, and its name.
    func staticComputed(_ e: Expr) -> (String, String)? {
        switch e.kind {
        case .name(let n):
            for k in 1..<scopes.count where scopes[k][n] != nil {
                return nil
            }
            if case .selfField = lookup(n) {
                return nil
            }
            if let s = staticCtx {
                if structs[staticHolder(s, n)]!.statics[n] != nil {
                    return nil
                }
                if structs[s]!.staticGetters.contains(where: { $0.name == n }) {
                    return (s, n)
                }
            }
            if scopes[0][n] == nil, let g = structs[globalsEnum], g.staticGetters.contains(where: { $0.name == n }) {
                return (globalsEnum, n)
            }
            return nil
        case .member(let base, let n):
            var owner = typeNamed(base)
            if case .typeExpr(let t) = base.kind {
                var c = self
                if let bt = try? c.resolveValue(t) {
                    owner = memberOwner(bt)
                }
            }
            if let s = owner, let info = structs[s], info.statics[n] == nil,
                info.staticGetters.contains(where: { $0.name == n })
            {
                return (s, n)
            }
            return nil
        default:
            return nil
        }
    }

    // `target op value` for a computed static property or global: a call of
    // what sets it.
    func staticSet(_ target: Expr, _ op: String, _ value: Expr) -> Expr? {
        guard let found = staticComputed(target) else {
            return nil
        }
        let (owner, n) = found
        let new = op == "=" ? value : Expr.binary(String(op.dropLast()), target, value).placed(target.at, end: value.end)
        let call = Expr.call(.method(.name(owner), staticSetter + n), [Arg(label: "", value: new)])
        return call.placed(target.at, end: value.end)
    }

    func isVariable(_ name: String) -> Bool {
        switch lookup(name) {
        case .none:
            return false
        default:
            return true
        }
    }

    func isProtocolName(_ n: String) -> Bool {
        return protocols[n] != nil || builtinProtocols.contains(n) || constraints.known[n] != nil
    }

    func checkProtocolName(_ n: String, _ userTypes: [String], _ place: Int) throws {
        if isProtocolName(n) {
            return
        }
        if isBuiltinTypeName(n) || userTypes.contains(n) {
            throw CheckError(message: "inheritance from non-protocol type '\(n)'", at: place)
        }
        throw CheckError(message: "cannot find type '\(n)' in scope", at: place)
    }

    // The protocols in `ps` and everything they inherit from.
    func protocolClosure(_ ps: [String]) -> [String] {
        var out: [String] = []
        var stack: [String] = ps.reversed()
        while !stack.isEmpty {
            let p = stack.removeLast()
            if out.contains(p) {
                continue
            }
            if let d = protocols[p] {
                stack += d.parents.reversed()
            } else if let k = constraints.known[p] {
                stack.append(k.base)
            }
            if p == "Hashable" || p == "Comparable" {
                stack.append("Equatable")
            }
            out.append(p)
        }
        return out
    }

    // Whether `item` stores what `m`, of a protocol's extension, computes.
    func isStored(_ m: FuncDecl, _ item: Item, _ statics: [StaticDecl]) -> Bool {
        if m.kind == "getter" || m.kind == "setter", case .typeDecl(let d) = item {
            return d.body.fields.contains { $0.name == m.name }
        }
        return m.kind == "staticGetter" && statics.contains { $0.name == m.name }
    }

    // Collects protocols, merges extensions into their types and copies
    // protocol extension members into conforming types. Runs first.
    mutating func resolveExtensions(_ items: [Item]) throws -> [Item] {
        var kept: [Item] = []
        var extensions: [TypeDecl] = []
        var conditional: [TypeDecl] = []
        var declaresError = false
        for item in items {
            switch item {
            case .protocolDecl(let p):
                if p.name == "Error" {
                    declaresError = true
                }
            default:
                break
            }
        }
        if !declaresError {
            protocols["Error"] = ProtocolDecl(name: "Error", parents: [], funcs: [], props: [], assoc: [])
            protocolOrder.append("Error")
        }
        for item in items {
            switch item {
            case .protocolDecl(let p):
                if protocols[p.name] != nil || builtinProtocols.contains(p.name) || isBuiltinFuncName(p.name)
                    || isBuiltinTypeName(p.name)
                {
                    throw CheckError(message: "invalid redeclaration of '\(p.name)'", at: p.nameAt)
                }
                protocols[p.name] = p
                erased.hasSetter = erased.hasSetter || p.props.contains { $0.settable } || p.funcs.contains { $0.kind == "setter" }
                for r in p.props {
                    _ = noteImplicit(r.name, r.type)
                }
                for f in p.funcs {
                    _ = noteImplicit(f.name, f.ret)
                }
                protocolOrder.append(p.name)
            case .extensionDecl(let e):
                if e.copyableWhere != nil {
                    conditional.append(e)
                } else {
                    extensions.append(e)
                }
            default:
                kept.append(item)
            }
        }
        for e in conditional {
            try conditionalCopyable(e, kept)
        }
        for e in extensions where isExtendable(e.name) && !extendedTypes.contains(e.name) {
            for item in kept {
                if case .enumDecl(let d) = item, d.name == e.name {
                    throw CheckError(message: "invalid redeclaration of '\(e.name)'", at: e.nameAt)
                }
            }
            extendedTypes.append(e.name)
            kept.append(.typeDecl(standIn(e.name, e.nameAt)))
        }
        // `extension Comparable { ... }` is about these types, too.
        for n in builtinsInAny where !extendedTypes.contains(n) {
            if let e = extensions.first(where: { givesMembers($0.name) && forBuiltins($0) && conformsAlready(n, $0.name) }) {
                extendedTypes.append(n)
                kept.append(.typeDecl(standIn(n, e.nameAt)))
            }
        }
        if anyPlace != noPlace {
            // An `Any` tells types apart as if each had an extension.
            for n in builtinsInAny where !extendedTypes.contains(n) {
                extendedTypes.append(n)
                kept.append(.typeDecl(standIn(n, anyPlace)))
            }
        }
        var userTypes: [String] = []
        for item in kept {
            switch item {
            case .typeDecl(let d):
                userTypes.append(d.name)
            case .enumDecl(let d):
                userTypes.append(d.name)
            default:
                break
            }
        }
        constraints.userTypes = userTypes
        // Protocol inheritance must name protocols and must not be circular.
        for n in protocolOrder {
            let decl = protocols[n]!
            for k in 0..<decl.parents.count {
                try checkProtocolName(decl.parents[k], userTypes, placeAt(decl.parentsAt, k))
            }
            var seen: [String] = []
            var stack = [n]
            while !stack.isEmpty {
                let x = stack.removeLast()
                let parents = protocols[x]?.parents ?? []
                for k in 0..<parents.count {
                    let p = parents[k]
                    if p == n {
                        throw CheckError(
                            message: "protocol '\(n)' refines itself", at: placeAt(protocols[x]!.parentsAt, k))
                    }
                    if !seen.contains(p) {
                        seen.append(p)
                        stack.append(p)
                    }
                }
            }
        }
        // `typealias Pair = (Item, Item)` in a protocol or its extension.
        var others: [Item] = []
        for item in kept {
            if case .typeAlias(let name, let ty, _) = item, let parts = splitLastDot(name), protocols[parts[0]] != nil {
                protocolAliases[parts[0], default: []].append((parts[1], ty))
            } else {
                others.append(item)
            }
        }
        kept = others
        var userClasses: [String] = []
        for item in kept {
            if case .typeDecl(let d) = item, d.kind == "class" || d.kind == "actor" {
                userClasses.append(d.name)
            }
        }
        for c in userClasses {
            constraints.userClasses[c] = true
        }
        for item in kept {
            if case .typeDecl(let d) = item, let up = d.superclass, constraints.userClasses[up] != nil {
                constraints.superclasses[d.name] = up
            }
        }
        try checkProtocolRequirements(userClasses)
        // A protocol's extension gives its initializers to every class. (All
        // of the library's code has the same place, `noPlace`.)
        for e in extensions where isProtocolName(e.name) {
            for m in e.body.methods where m.kind == "init" && m.nameAt != noPlace {
                givenInits[m.nameAt] = true
            }
        }
        separate(&kept, &extensions)
        // Class superclasses and enum raw types may name protocols instead;
        // extensions add members and conformances.
        var methods: [String: [FuncDecl]] = [:]
        var generics: [String: [GenericParam]] = [:]
        var statics: [String: [StaticDecl]] = [:]
        var conforms: [String: [String]] = [:]
        var places: [String: [Int]] = [:]
        for item in kept {
            switch item {
            case .typeDecl(let d) where conforms[d.name] == nil:
                var cs = d.conforms
                var ats = d.conformsAt
                if let sup = d.superclass, isProtocolName(sup) {
                    if !d.superclassArgs.isEmpty {
                        throw CheckError(
                            message: "cannot inherit from protocol type with generic argument '\(sup)'", at: d.nameAt)
                    }
                    cs.insert(sup, at: 0)
                    ats.insert(d.superclassAt, at: 0)
                }
                methods[d.name] = d.body.methods
                generics[d.name] = d.generics
                statics[d.name] = d.body.statics
                conforms[d.name] = cs
                places[d.name] = ats
            case .enumDecl(let d) where conforms[d.name] == nil:
                var cs = d.conforms
                var ats = d.conformsAt
                if let r = d.rawType, case .name(let n) = r.kind, isProtocolName(n) {
                    cs.insert(n, at: 0)
                    ats.insert(r.at, at: 0)
                } else if let r = d.rawType, !cs.contains(rawProtocol), givenProtocols[rawProtocol] != nil {
                    cs.append(rawProtocol)
                    ats.append(r.at)
                }
                methods[d.name] = d.body.methods
                generics[d.name] = d.generics
                statics[d.name] = d.body.statics
                conforms[d.name] = cs
                places[d.name] = ats
            default:
                break
            }
        }
        // Types that declare an initializer in their own body keep no
        // memberwise initializer; initializers added by extensions keep it.
        for item in kept {
            if case .typeDecl(let d) = item {
                for m in d.body.methods where m.kind == "init" && !ownInit.contains(d.name) {
                    ownInit.append(d.name)
                }
            }
        }
        for item in kept {
            let name = itemName(item)
            for k in 0..<(methods[name] ?? []).count where !methods[name]![k].requires.isEmpty {
                var requires = methods[name]![k].requires
                try checkRequirementNames(&requires, name, generics[name]!, methods[name]![k].generics)
                methods[name]![k].requires = requires
            }
        }
        var classes: [String: Bool] = [:]
        for item in kept {
            if case .typeDecl(let d) = item, d.kind == "class" {
                classes[d.name] = true
            }
        }
        for written in extensions {
            var ext = written
            if !ext.body.fields.isEmpty {
                throw CheckError(message: "extensions must not contain stored properties", at: ext.body.fields[0].at,
                    end: ext.body.fields[0].end)
            }
            try checkMembers(ext)
            if ext.name == "Sendable" && protocols["Sendable"] == nil {
                throw CheckError(message: "cannot extend protocol 'Sendable'", at: ext.nameAt)
            }
            if protocols[ext.name] != nil || givesMembers(ext.name) {
                if !ext.conforms.isEmpty {
                    throw CheckError(
                        message: "extension of protocol cannot have an inheritance clause",
                        at: ext.conformsAt.first ?? noPlace)
                }
                if !ext.body.statics.isEmpty {
                    throw CheckError(
                        message: "static stored properties not supported in protocol extensions",
                        at: ext.body.statics[0].nameAt)
                }
                ext = try constrained(ext, nil)
                for k in 0..<ext.body.methods.count {
                    constraints.defaultOf[ext.body.methods[k].nameAt] = ext.name
                    ext.body.methods[k].given = ext.name
                }
                protoMembers[ext.name] = (protoMembers[ext.name] ?? []) + ext.body.methods
                let changes = ext.nameAt != noPlace && ext.body.methods.contains { $0.kind == "setter" }
                erased.hasSetter = erased.hasSetter || changes
                continue
            }
            guard methods[ext.name] != nil else {
                if isBuiltinTypeName(ext.name) || builtinProtocols.contains(ext.name) {
                    throw CheckError(
                        message: "extensions of built-in type '\(ext.name)' are not supported yet", at: ext.nameAt)
                }
                throw CheckError(message: "cannot find type '\(ext.name)' in scope", at: ext.nameAt)
            }
            ext = try constrained(ext, generics[ext.name]!)
            if classes[ext.name] != nil,
                let f = ext.body.methods.first(where: { $0.kind == "init" && $0.nameAt != noPlace && conveniencePlaces[$0.nameAt] == nil })
            {
                throw CheckError(
                    message:
                    "designated initializer cannot be declared in an extension of '\(ext.name)'; did you mean this to be a convenience initializer?",
                    at: f.nameAt)
            }
            methods[ext.name]! += ext.body.methods
            statics[ext.name]! += ext.body.statics
            conforms[ext.name]! += ext.conforms
            places[ext.name]! += ext.conformsAt
        }
        // Check conformance lists, then give each conforming type the
        // protocol extension members it does not implement itself.
        var out: [Item] = []
        for item in kept {
            var name = ""
            var isClass = false
            var payloads = false
            switch item {
            case .typeDecl(let d):
                name = d.name
                isClass = d.kind == "class" || d.kind == "actor"
            case .enumDecl(let d):
                name = d.name
                for c in d.body.cases where !c.payload.isEmpty {
                    payloads = true
                }
            default:
                out.append(item)
                continue
            }
            let cs = conforms[name]!
            var hasEq = false
            for m in methods[name]! where m.kind == "static" && m.name == "==" && m.params.count == 2 {
                hasEq = true
            }
            let closure = protocolClosure(cs)
            let builtin = extendedTypes.contains(name)
            let raw = comparesRaw(item, closure)
            if closure.contains("Equatable") && !raw && !hasEq && !builtin {
                switch item {
                case .typeDecl:
                    if !isClass {
                        synthesizedEq.append(name)
                    }
                default:
                    if payloads {
                        synthesizedEq.append(name)
                    }
                }
            }
            var seen: [String] = []
            for k in 0..<cs.count {
                let p = cs[k]
                let place = placeAt(places[name]!, k)
                try checkProtocolName(p, userTypes, place)
                if seen.contains(p) || (builtin && hasConformance(name, p)) {
                    throw CheckError(message: "redundant conformance of '\(name)' to protocol '\(p)'", at: place)
                }
                seen.append(p)
            }
            var ms = methods[name]!
            if !cs.isEmpty {
                let at = placeAt(places[name]!, 0)
                try forwardFailable(name, &ms, memberwiseFields(item), closure, at, at + cs[0].count)
            }
            if !cs.isEmpty {
                let at = placeAt(places[name]!, 0)
                forwardGetters(item, &ms, closure, at, at + cs[0].count)
            }
            if builtin && !cs.isEmpty {
                let at = placeAt(places[name]!, 0)
                forwardRequirements(name, &ms, closure, at, at + cs[0].count)
            }
            constraints.declared[name] = cs
            try checkConditions(name, cs, places[name]!, generics[name]!)
            var givers = closure
            if raw {
                givers.append("__RawEquatable")
                if closure.contains("Hashable") {
                    givers.append("__RawHashable")
                }
            }
            var ownProtocols: [String] = []
            if builtin {
                ownProtocols = (extendedProtocols + collectionProtocols + numberProtocols).filter {
                    givesMembers($0) && conformsAlready(name, $0)
                }
            }
            givers += ownProtocols
            if closure.contains("Sequence") && closure.contains("IteratorProtocol") {
                givers.append("__OwnIterator")
            }
            for p in givers {
                let requires = ownProtocols.contains(p) ? ownCondition(name, p) : condition(name, cs, p)
                // (These types have what the library's members do.)
                let owned = ownProtocols.contains(p)
                for m in protoMembers[p] ?? [] where !owned || m.nameAt != noPlace || ofRangeSets(m) {
                    // (A constrained member may be missing in an instance,
                    // so both stay; see `applicable`.)
                    var own = false
                    for x in ms where x.kind == m.kind && x.name == m.name && methodLabels(x) == methodLabels(m) && alike(x, m)
                        && !distinct(x, m)
                    {
                        if x.requires.isEmpty && (m.requires.isEmpty || x.given != p) {
                            own = true
                        }
                    }
                    // `let count: Int` where the extension has a `count`, too.
                    if !own && !isStored(m, item, statics[name]!) {
                        var copy = m
                        copy.requires = requires + m.requires
                        ms.append(copy)
                    }
                }
            }
            conformances[name] = closure
            switch item {
            case .typeDecl(let d):
                var whole = d
                whole.body.methods = ms
                whole.body.statics = statics[name]!
                if let s = d.superclass, isProtocolName(s) {
                    whole.superclass = nil
                }
                whole.conforms = cs
                whole.conformsAt = places[name]!
                out.append(.typeDecl(whole))
            case .enumDecl(let d):
                var whole = d
                whole.body.methods = ms
                whole.body.statics = statics[name]!
                if let r = d.rawType, case .name(let n) = r.kind, isProtocolName(n) {
                    whole.rawType = nil
                }
                whole.conforms = cs
                whole.conformsAt = places[name]!
                out.append(.enumDecl(whole))
            default:
                break
            }
        }
        // `CaseIterable`: a synthesized `static let allCases`.
        for i in 0..<out.count {
            guard case .enumDecl(let d) = out[i], d.conforms.contains("CaseIterable"),
                !d.body.statics.contains(where: { $0.name == "allCases" }),
                !d.body.methods.contains(where: { $0.kind == "staticGetter" && $0.name == "allCases" })
            else {
                continue
            }
            var values: [Expr] = []
            let place = placeAt(d.conformsAt, d.conforms.firstIndex(of: "CaseIterable")!)
            for cs in d.body.cases {
                if !cs.payload.isEmpty {
                    throw CheckError(message: "type '\(d.name)' does not conform to protocol 'CaseIterable'", at: place)
                        .noted("only enums whose cases have no payloads get 'allCases'")
                }
                values.append(.implicitMember(cs.name))
            }
            var whole = d
            // A generic enum computes them.
            if !d.generics.isEmpty {
                var f = standInMember("staticGetter", "allCases", [], .array(.name("Self")), place)
                f.body = [Stmt.returnStmt(.array(values))]
                whole.body.methods.append(f)
                out[i] = .enumDecl(whole)
                continue
            }
            whole.body.statics.append(
                StaticDecl(
                    mutable: false, name: "allCases", type: .array(.name(d.name)), value: .array(values), nameAt: place))
            out[i] = .enumDecl(whole)
        }
        return out
    }

    // Whether the initializer named at `at` is marked `convenience`. (Those
    // that the extension of a protocol gives a class are such ones, too.)
    func isConvenience(_ at: Int) -> Bool {
        return conveniencePlaces[at] != nil || givenInits[at] != nil
    }

    func hasDesignated(_ name: String, _ info: StructInfo) -> Bool {
        return info.inits.contains { !isConvenience($0.decl) }
            || (genericMethods[name] ?? []).contains { $0.decl.kind == "init" && !isConvenience($0.decl.nameAt) }
    }

    // Whether initializers of the type `t` work on an object that stays the
    // same one.
    func initsObject(_ t: String?) -> Bool {
        guard let s = t, let info = structs[s] else {
            return false
        }
        return info.isClass && !info.noncopyable
    }

    // Whether the initializer `f` leaves giving `self` a value to another.
    func delegatesIn(_ f: FuncDecl) -> Bool {
        return f.kind == "init" && (conveniencePlaces[f.nameAt] != nil || hasStmt(f.body) { isSelfInit($0) })
    }

    // Of the two kinds of initializers in a class, only those marked
    // `convenience` call another one of the class, and they must.
    func checkDelegation(_ f: FuncDecl, _ info: StructInfo, _ name: String) throws {
        if !info.isClass || info.noncopyable || info.isActor {
            return
        }
        var both = (at: noPlace, end: noPlace)
        var delegating = false
        var chaining = false
        _ = hasStmt(f.body) { s in
            if both.end == noPlace && (isSelfInit(s) || isSuperInit(s)) {
                delegating = delegating || isSelfInit(s)
                chaining = chaining || isSuperInit(s)
                if delegating && chaining {
                    both = (s.at, s.end)
                }
            }
            return false
        }
        if both.end != noPlace {
            throw CheckError(
                message:
                "initializer cannot both delegate ('self.init') and chain to a superclass initializer ('super.init')",
                at: both.at, end: both.end)
        }
        if !isConvenience(f.nameAt) {
            if hasStmt(f.body, { isSelfInit($0) }) {
                throw CheckError(
                    message:
                    "designated initializer for '\(name)' cannot delegate (with 'self.init'); did you mean this to be a convenience initializer?",
                    at: f.nameAt)
            }
        } else if callsSuperInit(f.body) {
            throw CheckError(
                message:
                "convenience initializer for '\(name)' must delegate (with 'self.init') rather than chaining to a superclass initializer (with 'super.init')",
                at: f.nameAt)
        }
    }

    // Gives classes the `convenience` initializers of their superclasses, if
    // they have all the other ones of those, and the functions for the calls
    // of the inherited ones written `init?`.
    mutating func inheritInits(_ items: inout [Item]) throws {
        var at: [String: Int] = [:]
        for k in 0..<items.count {
            if case .typeDecl(let d) = items[k], d.kind == "class" {
                at[d.name] = k
            }
        }
        // The labels of the initializers of each class that are not marked.
        var labels: [String: [[String]]] = [:]
        for name in at.keys.sorted() {
            var chain: [String] = []
            var next: String? = name
            while let n = next, labels[n] == nil, let k = at[n], case .typeDecl(let d) = items[k], !chain.contains(n) {
                chain.append(n)
                next = d.superclass
            }
            for n in chain.reversed() {
                guard case .typeDecl(let d) = items[at[n]!] else {
                    continue
                }
                let inits = d.body.methods.filter { $0.kind == "init" }
                var own = inits.filter { !isConvenience($0.nameAt) }.map { methodLabels($0) }
                let designated = !own.isEmpty
                guard let p = d.superclass, let k = at[p], case .typeDecl(let parent) = items[k], let theirs = labels[p] else {
                    labels[n] = designated ? own : [[]]
                    continue
                }
                let all = inits.map { methodLabels($0) }
                if !designated {
                    own = theirs
                }
                labels[n] = own
                var whole = d
                var had = all + own
                if !designated || !theirs.contains(where: { !all.contains($0) }) {
                    for f in parent.body.methods where f.kind == "init" && isConvenience(f.nameAt) && !had.contains(methodLabels(f)) {
                        let level = access.initLevel(f.nameAt, methodLabels(f), parent.nameAt)
                        if access.checks && !access.allows(f.nameAt, level, d.nameAt) {
                            continue
                        }
                        var copy = f
                        copy.isOverride = false
                        whole.body.methods.append(copy)
                        had.append(methodLabels(f))
                    }
                }
                for f in parent.body.methods where isNamed(f.name, failableName) {
                    if had.contains(methodLabels(f)) && !all.contains(methodLabels(f)) {
                        whole.body.methods.append(f)
                    }
                }
                items[at[n]!] = .typeDecl(whole)
                typeMembers[n]!.methods = whole.body.methods
            }
        }
    }

    // `extension T: Copyable where P: Copyable {}`: `T`'s instances are
    // copyable when the parameters it names are.
    mutating func conditionalCopyable(_ e: TypeDecl, _ items: [Item]) throws {
        var found = false
        var noncopyable = false
        var generics: [GenericParam] = []
        var hasDeinit: Int? = nil
        for item in items where !found {
            switch item {
            case .typeDecl(let d) where d.name == e.name && d.kind == "struct":
                found = true
                noncopyable = d.noncopyable
                generics = d.generics
                hasDeinit = d.body.methods.first(where: { $0.kind == "deinit" })?.nameAt
            case .enumDecl(let d) where d.name == e.name:
                found = true
                noncopyable = d.noncopyable
                generics = d.generics
            default:
                break
            }
        }
        if !found {
            throw CheckError(
                message: "conditional 'Copyable' conformance requires a generic struct or enum, not '\(e.name)'", at: e.nameAt)
        }
        let redundant = CheckError(message: "redundant conformance of '\(e.name)' to 'Copyable'", at: e.nameAt)
        if !noncopyable {
            throw redundant
        }
        if let place = hasDeinit {
            throw CheckError(
                message: "deinitializer cannot be declared in generic struct '\(e.name)' that conforms to 'Copyable'", at: place)
        }
        let params = e.copyableWhere ?? []
        for k in 0..<params.count {
            let p = params[k]
            guard let g = generics.first(where: { $0.name == p }) else {
                throw CheckError(message: "cannot find type '\(p)' in scope", at: placeAt(e.copyableAt, k))
            }
            if !g.noncopyable {
                throw CheckError(
                    message: "generic parameter '\(p)' is already 'Copyable'", at: placeAt(e.copyableAt, k))
            }
        }
        if copyableWhen[e.name] != nil {
            throw redundant
        }
        copyableWhen[e.name] = params
    }

    // The operator function `name` taking operands of types `a` and `b`: a
    // static method of either type (or of a superclass) or a global
    // function.
    func operatorFunc(_ name: String, _ a: Ty, _ b: Ty? = nil) -> Sig? {
        let rhs = b ?? a
        var types = [a]
        if !same(a, rhs) {
            types.append(rhs)
        }
        for t in types {
            guard let n = memberOwner(t) else {
                continue
            }
            var c: String? = n
            while let x = c {
                for sig in structs[x]!.staticMethods
                where sig.name == name && sig.params.count == 2 && !isForwarded(x, sig) {
                    if (same(a, sig.params[0]) || upcastable(a, sig.params[0]))
                        && (same(rhs, sig.params[1]) || upcastable(rhs, sig.params[1]))
                    {
                        return sig
                    }
                }
                c = structs[x]!.superclass
            }
        }
        for sig in funcs where sig.name == name && sig.params.count == 2 {
            if (same(a, sig.params[0]) || upcastable(a, sig.params[0]))
                && (same(rhs, sig.params[1]) || upcastable(rhs, sig.params[1]))
            {
                return sig
            }
        }
        return nil
    }

    // The type of the literal `e` next to a value of type `other` that takes
    // such literals, where the program has an operator for what the literal
    // is by itself: `path / "name"`.
    func plainOperand(_ op: String, _ e: Expr, _ other: Ty, _ isLeft: Bool) -> Ty? {
        guard case .named = other, literalLabel(e, other) != nil else {
            return nil
        }
        var all: [Ty] = []
        if isStrLiteral(e) {
            all = [.string]
        } else if givesNumber(e) {
            all = hasFraction(e) ? [.double] : [.int, .double]
        }
        for t in all where userOperator(op, isLeft ? t : other, isLeft ? other : t) != nil {
            return t
        }
        return nil
    }

    // The result type of `a op b` on a user type through an operator
    // function, deriving `!=`, `>`, `<=` and `>=` from `==` and `<` as
    // Swift's protocols do.
    func userOperator(_ op: String, _ t: Ty, _ rt: Ty) -> Ty? {
        var nominal = false
        for x in [t, rt] where memberOwner(x) != nil {
            nominal = true
        }
        if !nominal {
            return nil
        }
        if !same(t, rt) {
            return operatorFunc(op, t, rt)?.ret
        }
        if let sig = operatorFunc(op, t) {
            return sig.ret
        }
        var base = ""
        switch op {
        case "!=":
            base = "=="
        case ">", "<=", ">=":
            base = "<"
        default:
            return nil
        }
        guard conforms(t, base == "==" ? "Equatable" : "Comparable") else {
            return nil
        }
        return operatorFunc(base, t)?.ret
    }

    // Checks that a type meets the requirements of its protocols.
    mutating func checkConformances(_ name: String) throws {
        if try awaitsOpaque(name) {
            lateConformances.append(name)
            return
        }
        do {
            try checkProtocols(name)
        } catch let error as CheckError {
            throw error.within(typePlaces[name] ?? noPlace)
        }
    }

    mutating func checkProtocols(_ name: String) throws {
        let info = structs[name]!
        let fail = CheckError(message: "type '\(name)' does not conform to protocol")
        checks: for p in conformances[name] ?? [] {
            let failP = CheckError(message: "\(fail.message) '\(p)'")
            if builtinSelf(name) != nil && inLibrary(p) && hasConformance(declaredName(name), p) {
                continue
            }
            if builtinSelf(name) != nil && protocols[p] == nil {
                if conformsAlready(declaredName(name), p) {
                    continue
                }
                if p != "CustomStringConvertible" {
                    throw CheckError(message: "conformance of '\(name)' to '\(p)' is not supported yet")
                }
            }
            switch p {
            case "Equatable":
                var simple = info.isEnum
                for c in info.cases where !c.payload.isEmpty {
                    simple = false
                }
                if simple {
                    continue
                }
                if !synthesizedEq.contains(name) {
                    guard let f = operatorFunc("==", .named(name)), same(f.ret, .bool) else {
                        throw failP.noted("protocol requires function '==' with type '(\(name), \(name)) -> Bool'")
                    }
                    continue
                }
                var members: [Ty] = []
                if info.isEnum {
                    for c in info.cases {
                        members += c.payload
                    }
                } else {
                    for f in info.fields {
                        members.append(f.ty!)
                    }
                }
                for t in members where !equatable(t) {
                    throw failP.noted(
                        "stored property type '\(display(t))' does not conform to protocol 'Equatable', preventing synthesized conformance of '\(name)' to 'Equatable'"
                    )
                }
            case "CustomStringConvertible":
                if let f = fieldNamed(info, "description"), let t = f.ty, same(t, .string) {
                    continue
                }
                if let g = getterNamed(name, "description"), same(g.ret, .string) {
                    continue
                }
                throw failP.noted("protocol requires property 'description' with type 'String'")
            case "Hashable":
                var simple = info.isEnum
                for c in info.cases where !c.payload.isEmpty {
                    simple = false
                }
                if simple {
                    continue
                }
                if ownHash(name).into || ownHash(name).value {
                    continue
                }
                if info.isClass {
                    throw failP.noted("protocol requires function 'hash(into:)' with type '(inout Hasher) -> ()'")
                }
                var held = info.fields.map { $0.ty! }
                for c in info.cases {
                    held += c.payload
                }
                for t in held where !isHashable(t) {
                    throw failP.noted(
                        "stored property type '\(display(t))' does not conform to protocol 'Hashable', preventing synthesized conformance of '\(name)' to 'Hashable'"
                    )
                }
            case "Comparable":
                guard let f = operatorFunc("<", .named(name)), same(f.ret, .bool) else {
                    throw failP.noted("protocol requires function '<' with type '(\(name), \(name)) -> Bool'")
                }
                let base = name.split(separator: "<").first.map { String($0) } ?? name
                if ownOrder.contains(base), info.cases.contains(where: { $0.payload.contains { !conforms($0, "Comparable") } }) {
                    throw failP.noted("protocol requires function '<' with type '(\(name), \(name)) -> Bool'")
                }
            case "IteratorProtocol":
                if iteratorElement(name) == nil {
                    throw failP.noted("protocol requires function 'next()' with type '() -> Element?'")
                }
            case "Sequence":
                if sequenceIterator(name) == nil {
                    throw failP.noted(
                        "protocol requires function 'makeIterator()' returning an 'IteratorProtocol' type")
                }
            case "Sendable":
                try checkSendable(name, info)
            case "AnyObject":
                for q in conformances[name] ?? [] where q != "AnyObject" && protocolClosure([q]).contains("AnyObject") {
                    if info.isClass {
                        continue checks
                    }
                    throw CheckError(message: "non-class type '\(name)' cannot conform to class protocol '\(q)'")
                }
                throw CheckError(message: "only protocols can inherit from 'AnyObject'")
            case "BitwiseCopyable":
                var held: [Ty] = []
                for f in info.fields {
                    held.append(f.ty ?? .void)
                }
                for c in info.cases {
                    held += c.payload
                }
                for t in held where !isBitwiseCopyable(t) {
                    throw failP.noted("it holds a '\(display(t))', which is not 'BitwiseCopyable'")
                }
                if info.isClass {
                    throw failP.noted("a class is a reference")
                }
            case "CaseIterable":
                break
            case "Encodable", "Decodable":
                try checkRequirements(name, p, failP)
                try checkCoded(name, p, failP)
            default:
                try checkRequirements(name, p, failP)
            }
        }
    }

    // Whether values of `t` are noncopyable: a `~Copyable` struct or enum,
    // or an optional of one.
    func isNoncopyable(_ t: Ty) -> Bool {
        switch t {
        case .named(let n):
            return structs[n]?.noncopyable == true
        case .optional(let inner):
            return isNoncopyable(inner)
        default:
            return false
        }
    }

    // Whether `t` is a noncopyable struct, which the Rust checker
    // represents as a class.
    func isNoncopyableStruct(_ t: Ty) -> Bool {
        if case .named(let n) = t, let info = structs[n] {
            return info.noncopyable && !info.isEnum
        }
        return false
    }

    // `base.Member`: an associated type or nested alias of a resolved type.
    mutating func memberType(_ base: Ty, _ member: String, _ place: Int = noPlace, _ end: Int = noPlace) throws -> Ty {
        // `member` can be one of another, as in `Iterator.Element`; the empty
        // name is `base` itself.
        if member.isEmpty {
            return base
        }
        if case .unknown = base {
            return base
        }
        let (first, rest) = memberPath(member)
        if !rest.isEmpty {
            return try memberType(try memberType(base, first, place, end), rest, place, end)
        }
        if member == "Element", let e = builtinElement(base) {
            return e
        }
        if member == "Index" {
            if case .array = base {
                return .int
            }
            if case .string = base {
                return .named("__StringIndex")
            }
        }
        if case .dict(let k, let v) = base, member == "Keys" || member == "Values" {
            return .array(member == "Keys" ? k : v)
        }
        if member == "Magnitude" && isNumeric(base) {
            return magnitudeType(base)
        }
        if member == "Stride" && isNumeric(base) {
            return strideType(base)
        }
        if member == "Iterator", let e = builtinElement(base) {
            return try genericType("__SliceIterator", [e])
        }
        if member == "SubSequence" || member == "Indices" {
            let indices = member == "Indices"
            if case .array(let e) = base {
                return try genericType(indices ? "Range" : "ArraySlice", [indices ? .int : e])
            }
            if case .string = base {
                return indices ? .array(.named("__StringIndex")) : .named("Substring")
            }
        }
        if let t = regexType(base, member) {
            return t
        }
        try instantiateExtended(base)
        if let n = memberOwner(base), structs[n + "." + member] != nil {
            return .named(n + "." + member)
        }
        if let n = memberOwner(base) {
            let bound = try assocBinding(n, member)
            if let t = bound {
                return t
            }
            if member == "Element", let it = sequenceIterator(n), case .named(let i) = it, let t = iteratorElement(i) {
                return t
            }
            if member == "Iterator", let it = sequenceIterator(n) {
                return it
            }
            // (The methods of a type that is being made may not be there yet.)
            if member == "Element" || member == "Iterator" {
                let it = writtenResult(n, "makeIterator") ?? base
                if case .named(let i) = it, let t = iteratorElement(i) ?? writtenResult(i, "next") {
                    return member == "Iterator" ? it : optionalInner(t) ?? t
                }
            }
        }
        throw CheckError(message: "'\(member)' is not a member type of '\(display(base))'", at: place, end: end)
    }

    // What the method `method` of the generic type's instance `n` gives, as
    // it is written.
    mutating func writtenResult(_ n: String, _ method: String) -> Ty? {
        let key = "written " + n + "." + method
        guard let members = typeMembers[n], !members.names.isEmpty, !assocInferring.contains(key),
            let f = members.methods.first(where: { $0.name == method && $0.params.isEmpty && $0.kind == "normal" }),
            f.generics.isEmpty, let r = f.ret
        else {
            return nil
        }
        assocInferring.append(key)
        let saved = (typeParams, resolveSelf)
        (typeParams, resolveSelf) = (members.names, n)
        let t = try? resolve(r)
        (typeParams, resolveSelf) = saved
        assocInferring.removeLast()
        return t
    }

    // The error for a library protocol's member that needs the associated
    // type `member`, which the type `name` does not say.
    func unboundMember(_ name: String, _ member: String) -> CheckError? {
        for p in conformances[genericBase(name)] ?? conformances[name] ?? [] {
            if protocols[p]?.assoc.contains(where: { $0.name == member }) == true {
                return CheckError(
                    message: "type '\(name)' does not conform to protocol '\(p)'", at: typePlaces[genericBase(name)] ?? noPlace)
                    .noted("protocol requires nested type '\(member)'")
                    .noted("add 'typealias \(member) = ...' to '\(name)'")
            }
        }
        return nil
    }

    // Whether `member` of the instance `t` of the program's generic type `n`
    // is a parameter of that and no associated type: `Box<Int>.T`.
    func onlyParameter(_ n: String, _ t: Ty, _ member: String, _ at: Int) -> Bool {
        guard at != noPlace, let d = genericDecl(n), d.generics.contains(where: { $0.name == member }) else {
            return false
        }
        if hasUnknown(t) || (member == "Element" && conforms(t, "Sequence")) {
            return false
        }
        for (p, d) in protocols where d.assoc.contains(where: { $0.name == member }) {
            if conforms(t, p) {
                return false
            }
        }
        return true
    }

    // The type that type `name` binds to the associated type (or alias)
    // `member`.
    mutating func assocBinding(_ name: String, _ member: String) throws -> Ty? {
        if member == "Magnitude" || member == "Stride", let t = numericByName(name) {
            return member == "Stride" ? strideType(t) : magnitudeType(t)
        }
        let key = name + "." + member
        if let t = aliases[key] {
            return t
        }
        // `enum State { ... }` in the type is its `State`.
        if structs[key] != nil {
            return .named(key)
        }
        if member == "RawValue", let raw = structs[name]?.rawType {
            return raw
        }
        if facts.copied[name] != nil, let c = facts.copies.first(where: { $0.name == name }),
            let here = c.names[member], member != lastPart(c.template), let t = facts.params[here]
        {
            return t
        }
        if let t = assocBindings[key] {
            return t
        }
        if assocInferring.contains(key) {
            return nil // inferring it already (a member mentions it)
        }
        assocInferring.append(key)
        var found: Ty? = nil
        do {
            found = try inferAssoc(name, member)
        } catch {
            assocInferring.removeLast()
            throw error
        }
        assocInferring.removeLast()
        if let t = found, !isOpaqueUnknown(t) {
            assocBindings[key] = t
        }
        return found
    }

    // Infers `member` from the members of type `name` that satisfy
    // requirements mentioning it, in the protocols the type conforms to.
    mutating func inferAssoc(_ name: String, _ member: String) throws -> Ty? {
        guard let decls = typeMembers[name] else {
            return nil
        }
        // A type parameter of that name is the associated type.
        if let t = decls.params[member], member != genericBase(name) {
            return t
        }
        // (`typealias Pair = (Item, Item)` stands for that.)
        let all = conformances[genericBase(name)] ?? conformances[name] ?? []
        var plain: Chosen = []
        for p in all {
            for (n, t) in protocolAliases[p] ?? [] {
                plain.append((n, replacedNames(t, plain)))
            }
        }
        var found: TypeRef? = nil
        // What Swift's own protocols say: the types of `next()` and
        // `makeIterator()`.
        func returned(_ name: String) -> TypeRef? {
            return decls.methods.first(where: { $0.name == name && $0.params.isEmpty && $0.ret != nil })?.ret
        }
        var madeIterator = false
        // `let id = 5`, whose type is that of its value.
        var valued: Field? = nil
        var valuedAs: TypeRef = .name(member)
        // The member whose `some P` it may be.
        var maker: FuncDecl? = nil
        let iterates = all.contains("IteratorProtocol")
        if iterates && member == "Element", let t = returned("next"), case .optional(let inner) = t.kind {
            found = inner
        }
        if found == nil && all.contains("Sequence") {
            let made = returned("makeIterator")
            madeIterator = made != nil
            if member == "Iterator" {
                if made == nil && iterates {
                    return .named(name)
                }
                found = made
                maker = decls.methods.first(where: { $0.name == "makeIterator" && $0.params.isEmpty && $0.ret != nil })
            }
        }
        for p in all where found == nil {
            guard let pd = protocols[p] else {
                continue
            }
            var declares = false
            for a in pd.assoc where a.name == member {
                declares = true
            }
            if !declares {
                continue
            }
            for f in pd.funcs where found == nil {
                for m in decls.methods where found == nil {
                    if m.name != f.name || m.kind != f.kind || paramLabels(m) != paramLabels(f)
                        || m.params.count != f.params.count || !alike(f, m)
                    {
                        continue
                    }
                    for k in 0..<f.params.count where found == nil {
                        found = matchRefs(replacedNames(f.params[k].type, plain), m.params[k].type, member)
                    }
                    if found == nil, let r = f.ret, let h = m.ret {
                        found = matchRefs(replacedNames(r, plain), h, member)
                        maker = found == nil ? nil : m
                    }
                    // `func load() throws(Failure)`
                    if found == nil, let r = f.throwsType {
                        let none: TypeRef = m.throwing ? TypeRef(kind: .existential(["Error"])) : .name("Never")
                        found = matchRefs(replacedNames(r, plain), m.throwsType ?? none.placed(m.nameAt, end: noPlace), member)
                    }
                }
            }
            for pr in pd.props where found == nil {
                var have: TypeRef? = nil
                for fd in decls.fields where fd.name == pr.name && have == nil {
                    have = fd.type
                }
                if have == nil {
                    for m in decls.methods where m.kind == "getter" && m.name == pr.name && have == nil {
                        have = m.ret
                        maker = m
                    }
                }
                if let h = have {
                    found = matchRefs(replacedNames(pr.type, plain), h, member)
                } else if valued == nil && mentions(pr.type, member) {
                    valued = decls.fields.first(where: { $0.name == pr.name && $0.defaultValue != nil })
                    valuedAs = replacedNames(pr.type, plain)
                }
            }
            if found != nil {
                break
            }
        }
        let waits = all.contains("AsyncSequence")
        if found == nil && member == "Element" && (madeIterator || waits),
            let t = try assocBinding(name, madeIterator ? "Iterator" : "AsyncIterator"), !same(t, .named(name))
        {
            if isOpaqueUnknown(t) {
                return t
            }
            return memberOwner(t) == nil ? nil : try memberType(t, "Element")
        }
        if found == nil, let fd = valued, let value = fd.defaultValue {
            // (`var all: [Item] { get }`)
            var bound: [String: Ty] = [:]
            if let known = fieldNamed(structs[name]!, fd.name)?.ty {
                try? unify(valuedAs, known, [member], &bound)
                if let t = bound[member] {
                    return t
                }
            }
            let owner = resolveSelf
            resolveSelf = name
            defer { resolveSelf = owner }
            if let t = try? expr(value, nil), !hasUnknown(t), !same(t, .null) {
                try? unify(valuedAs, t, [member], &bound)
                if let t = bound[member] {
                    return t
                }
            }
        }
        guard let tr = found ?? stated(all, member) else {
            return nil
        }
        let saved = (typeParams, resolveSelf)
        typeParams = decls.params
        resolveSelf = name
        defer { (typeParams, resolveSelf) = saved }
        if firstOpaque(tr) != nil, let m = maker {
            return try memberResult(m, name)
        }
        return try resolve(tr)
    }

    // Checks `where C.Item: P` and `where C.Item == T` for the bound type
    // arguments of `what`.
    mutating func checkAssocReqs(
        _ what: String, _ generics: [GenericParam], _ bound: [String: Ty], _ place: Int
    ) throws {
        for g in generics {
            let base = bound[g.name]!
            for req in g.assocReqs {
                switch req {
                case .conforms(let m, let at, let protos):
                    let t = try memberType(base, m, at)
                    for p in protos where !conforms(t, p) {
                        throw CheckError(
                            message: "\(what) requires that '\(display(t))' conform to '\(p)'", at: place)
                    }
                case .inherits(let m, let at, let tr):
                    let t = try memberType(base, m, at)
                    let saved = typeParams
                    typeParams = bound
                    defer { typeParams = saved }
                    let parent = try superclassConstraint(m.isEmpty ? g.name : "\(g.name).\(m)", tr)
                    if !ancestors(t).contains(parent) {
                        throw CheckError(
                            message: "\(what) requires that '\(display(t))' inherit from '\(display(.named(parent)))'", at: place)
                    }
                case .same(let m, let at, let tr):
                    let t = try memberType(base, m, at)
                    let saved = typeParams
                    typeParams = bound
                    defer { typeParams = saved }
                    let other = try resolve(tr)
                    if !same(asValue(t), asValue(other)) {
                        throw CheckError(
                            message:
                            "\(what) requires the types '\(display(t))' and '\(display(other))' be equivalent", at: place)
                    }
                }
            }
        }
    }

    // The element type of iterator type `n`: what its `next()` returns.
    func iteratorElement(_ n: String) -> Ty? {
        guard let info = structs[n] else {
            return nil
        }
        for sig in info.methods where sig.name == "next" && sig.labels.isEmpty {
            return optionalInner(sig.ret)
        }
        return nil
    }

    // The iterator type of sequence type `n`: what `makeIterator()`
    // returns, or the type itself if it is its own iterator.
    func sequenceIterator(_ n: String) -> Ty? {
        guard let info = structs[n] else {
            return nil
        }
        // (An asynchronous sequence may be its own iterator.)
        if info.methods.contains(where: { $0.name == "makeAsyncIterator" && $0.labels.isEmpty }) {
            return nil
        }
        for sig in info.methods where sig.name == "makeIterator" && sig.labels.isEmpty {
            guard case .named(let it) = sig.ret, iteratorElement(it) != nil else {
                return nil
            }
            return sig.ret
        }
        return iteratorElement(n) != nil ? .named(n) : nil
    }

    // Whether the memberwise initializer of `name` takes what `want` does.
    func memberwiseIs(_ name: String, _ want: Sig) -> Bool {
        let info = structs[name]!
        if info.isClass || info.isEnum || builtinSelf(name) != nil || ownInit.contains(genericBase(name)) {
            return false
        }
        // `init()` is made besides it.
        if want.labels.isEmpty && info.fields.allSatisfy({ $0.hasDefault }) {
            return true
        }
        var next = 0
        for f in info.fields where f.mutable || !f.hasDefault {
            guard next < want.labels.count, want.labels[next] == f.name, let t = f.ty, same(t, want.params[next])
            else {
                return false
            }
            next += 1
        }
        return next == want.labels.count
    }

    mutating func checkRequirements(_ name: String, _ proto: String, _ fail: CheckError) throws {
        try checkSuperclass(name, proto)
        let decl = protocols[proto]!
        let info = structs[name]!
        let saved = resolveSelf
        resolveSelf = name
        defer { resolveSelf = saved }
        // Each associated type must be bound (by a nested alias or by
        // inference from the members) to a type meeting its constraints.
        let savedParams = typeParams
        defer { typeParams = savedParams }
        for a in decl.assoc {
            guard let at = try assocBinding(name, a.name) else {
                throw fail.noted("protocol requires nested type '\(a.name)'")
                    .noted("add 'typealias \(a.name) = ...' to '\(name)'")
            }
            if isNoncopyable(at) {
                throw fail.noted("associated type '\(a.name)' ('\(display(at))') must conform to 'Copyable'")
            }
            for c in a.constraints where !conforms(at, c) {
                throw fail.noted("associated type '\(a.name)' ('\(display(at))') must conform to '\(c)'")
            }
            typeParams[a.name] = at
        }
        // Those it inherits, and type aliases.
        for n in associatedNames(proto) where !decl.assoc.contains(where: { $0.name == n }) {
            if let t = try assocBinding(name, n) {
                typeParams[n] = t
            } else if givenProtocols[proto] != nil {
                throw fail.noted("protocol requires nested type '\(n)'").noted("add 'typealias \(n) = ...' to '\(name)'")
            }
        }
        func crosses(_ member: String) -> CheckError {
            return CheckError(
                message:
                "conformance of '\(name)' to protocol '\(proto)' crosses into actor-isolated code and can cause data races"
            )
                .noted("'\(member)' is isolated to the actor; mark it 'nonisolated' to use it here")
        }
        if let unmet = try unmetRequirement(name, decl.wheres) {
            throw CheckError(message: "'\(proto)' \(unmet.0)").noted(unmet.1)
        }
        for f in decl.funcs {
            if !f.generics.isEmpty {
                if try !hasGeneric(name, f) {
                    throw fail.noted("protocol requires generic function '\(f.name)'")
                }
                continue
            }
            var want = try signature(f, nil)
            let wantInouts = want.inouts
            if isNamed(f.name, failableName) && want.labels == ["rawValue"], let raw = info.rawType, same(raw, want.params[0]) {
                continue
            }
            if f.kind == "init" {
                want = Sig(name: want.name, labels: want.labels, params: want.params, ret: selfTypeOf(name))
            }
            var kind = "function"
            if f.kind == "init" {
                kind = "initializer"
            } else if isNamed(f.name, failableName) {
                kind = "initializer"
            } else if f.kind == "static" {
                kind = "static function"
            }
            var failed = fail.noted("protocol requires \(kind) '\(want.shown)' with type '\(want.functionType)'")
            var candidates = f.kind == "init" ? info.inits : f.kind == "static" ? info.staticMethods : info.methods
            if f.kind == "getter" {
                failed = fail.noted("protocol requires subscript with type '\(want.functionType)'")
                candidates = info.getters
            } else if f.kind == "setter" {
                failed = fail.noted("protocol requires a subscript that can be set")
                candidates = info.setters
            }
            var have: Sig? = nil
            for s in candidates where s.name == want.name && s.labels == want.labels {
                if let h = have, sameTypes(h.params, want.params), !sameTypes(s.params, want.params) || same(h.ret, want.ret) {
                    continue
                }
                have = s
            }
            if have == nil && f.kind == "init" && memberwiseIs(name, want) {
                continue
            }
            guard let h = have else {
                throw failed
            }
            let mutatingOK = f.isMutating || !h.isMutating || f.kind == "init"
            if !sameTypes(h.params, want.params) || !same(h.ret, want.ret) || !mutatingOK {
                throw failed
            }
            // A requirement that throws may be met by a method that doesn't,
            // but not the other way around.
            if h.throwsType != nil && !f.throwing {
                throw failed.noted("candidate throws, but protocol does not allow it")
            }
            let required = f.kind == "init" || (isNamed(f.name, failableName) && isFailable(name, want.labels))
            if required && info.isClass && !info.noncopyable && !info.isActor
                && !finalClasses.contains(genericBase(name)) && requiredPlaces[h.decl] == nil && givenInits[h.decl] == nil
                && requiredInits[requiredKey(h.decl, h.labels)] == nil
            {
                // (An inherited one is where the class is named.)
                let written = typeMembers[name]!.methods.contains { $0.kind == "init" }
                throw CheckError(
                    message:
                    "initializer requirement '\(want.shown)' can only be satisfied by a 'required' initializer in non-final class '\(name)'",
                    at: written ? h.decl : typePlaces[name]!)
            }
            if h.isAsync && !f.isAsync {
                throw failed.noted("candidate is 'async', but protocol requirement is not")
            }
            if info.isActor && f.kind != "static" && f.kind != "init" && !f.isAsync && !isOutside(name, f.kind, h) {
                throw crosses(f.name)
            }
            // What returns `Self` must do so in classes that inherit it.
            if info.isClass && !finalClasses.contains(genericBase(name)) && givenInits[h.decl] == nil && returnsSelf(f),
                let own = typeMembers[name]?.methods.first(where: { $0.nameAt == h.decl && $0.kind == f.kind }),
                !returnsSelf(own)
            {
                throw CheckError(
                    message:
                    "method '\(want.shown)' in non-final class '\(name)' must return 'Self' to conform to protocol '\(proto)'",
                    at: h.decl)
            }
            if h.inouts != wantInouts {
                throw failed.noted("candidate has different 'inout' parameters")
            }
        }
        for p in decl.props {
            let want = try resolveValue(p.type)
            if p.name == "rawValue" && !p.isStatic && !p.settable, let raw = info.rawType, same(raw, want) {
                continue
            }
            let kind = p.isStatic ? "static property" : "property"
            let access = !p.settable ? "" : p.setsElsewhere ? " { get nonmutating set }" : " { get set }"
            let ofValue = p.setsElsewhere && !info.isClass
            let failed = fail.noted("protocol requires \(kind) '\(p.name)' with type '\(display(want))'\(access)")
            if p.isStatic {
                if let v = info.statics[p.name] {
                    if !same(v.ty, want) || (p.settable && !v.mutable) {
                        throw failed
                    }
                } else if let v = staticMember(name, p.name), !p.settable {
                    if !same(asValue(v.ty), want) {
                        throw failed
                    }
                } else {
                    throw failed
                }
                continue
            }
            if let f = fieldNamed(info, p.name), let t = f.ty {
                if !same(t, want) || (p.settable && (!f.mutable || ofValue)) {
                    throw failed
                }
                if info.isActor && f.mutable {
                    throw crosses(p.name)
                }
            } else if let g = getterNamed(name, p.name) {
                if !same(asValue(g.ret), want) || (p.settable && !(ofValue ? setsValueElsewhere(name, p.name) : hasSetter(name, p.name))) {
                    throw failed
                }
                if info.isActor && !isOutside(name, "getter", g) {
                    throw crosses(p.name)
                }
            } else {
                throw failed
            }
        }
    }

    // ---- declarations ----------------------------------------------------

    mutating func signature(_ f: FuncDecl, _ owner: String?) throws -> Sig {
        if isNamed(f.name, "subscript") && (f.kind == "normal" || f.kind == "static") {
            functionSubscripts = true
        }
        if f.name.hasPrefix(getterPrefix) {
            getterMethods = true
        }
        if let l = f.params.first?.label, l.hasPrefix(getterPrefix), f.name == "subscript" {
            getterMethods = true
            placedGetters.insert(String(l.dropFirst(getterPrefix.count)))
        }
        if owner != nil && makesCallable(f.name) {
            callableTypes = true
        }
        if !f.generics.isEmpty && !genericsOK {
            throw Unsupported(what: "this function")
        }
        let saved = resolveSelf
        if let o = owner {
            resolveSelf = o
        }
        defer { resolveSelf = saved }
        var labels: [String] = []
        var params: [Ty] = []
        var inouts: [Bool] = []
        var escaping: [Bool] = []
        var names: [String] = []
        for p in f.params {
            if names.contains(p.name) {
                throw CheckError(message: "invalid redeclaration of '\(p.name)'", at: p.at, end: p.end)
            }
            names.append(p.name)
            labels.append(p.label ?? "")
            params.append(try resolveValue(p.type))
            inouts.append(p.isInout)
            escaping.append(p.escaping)
        }
        var ret = Ty.void
        if let r = f.ret {
            if firstOpaque(r) != nil {
                try checkOpaqueNames(r)
                // Known once the body's return statements are inferred.
                ret = try opaqueResult(f, owner)
            } else {
                ret = asResult(try resolve(r))
            }
        }
        if f.kind == "init", let o = owner {
            ret = selfTypeOf(o)
        }
        for p in f.params where p.isInout && p.defaultValue != nil {
            throw CheckError(message: "cannot provide default value to inout parameter", at: p.at, end: p.end)
        }
        for k in 0..<f.params.count {
            let p = f.params[k]
            if isNoncopyable(params[k]) && !p.isInout && p.convention.isEmpty && f.kind != "init"
                && f.kind != "setter"
            {
                throw CheckError(
                    message: "parameter of noncopyable type '\(display(params[k]))' must specify ownership",
                    at: p.type.at, end: p.type.end)
                    .noted("add 'borrowing' for an immutable reference, or 'consuming' to take ownership")
            }
        }
        var throwsType: Ty? = nil
        var passesOn = false
        if f.throwing {
            throwsType = anyError
            if let tr = f.throwsType {
                if case .name("rethrows") = tr.kind {
                    // In an extension of `AsyncSequence` it also says that
                    // the sequence may throw.
                    let sequence = owner.flatMap { sequenceThrows($0) }
                    passesOn = takesThrowingFunction(f) && sequence != true
                    if !passesOn && sequence == false {
                        throwsType = nil
                    }
                    if !takesThrowingFunction(f) && sequence == nil {
                        throw CheckError(
                            message: "'rethrows' function must take a throwing function argument", at: f.nameAt)
                    }
                } else if case .name("Never") = tr.kind {
                    throwsType = nil
                } else {
                    let et = try errorNamed(tr)
                    // `throws(Failure)` in a `Result<Int, Never>`.
                    if case .named("Never") = et {
                        throwsType = nil
                    } else {
                        throwsType = et
                    }
                }
            }
        }
        if throwsType != nil {
            if f.kind != "normal" && f.kind != "static" && f.kind != "init" {
                throw CheckError(message: "only functions, methods and initializers can throw yet", at: f.nameAt)
            }
        }
        var sig = Sig(name: f.name, labels: labels, params: params, ret: ret)
        for p in f.params where p.defaultValue != nil {
            sig.defaults = paramDefaults(f)
        }
        if f.externC != nil {
            if !f.generics.isEmpty || throwsType != nil {
                throw CheckError(message: "an '@_extern(c)' function cannot be generic or throw", at: f.nameAt)
            }
            for k in 0..<params.count where !inouts[k] && isFunction(params[k]) && !isCCallback(params[k]) {
                throw CheckError(
                    message: "C function pointer type '\(display(params[k]))' cannot be represented in C",
                    at: f.params[k].type.at, end: f.params[k].type.end)
                    .noted("C callbacks take and return integers, floating-point numbers, Bool and raw pointers, and cannot throw or be async")
            }
            for k in 0..<params.count
            where inouts[k]
                || !(isCType(params[k]) || isCStruct(params[k]) || isFunction(params[k]) || isOptionalPointer(params[k]))
            {
                throw CheckError(
                    message: "'@_extern(c)' function parameter of type '\(display(params[k]))' cannot be represented in C", at: f.params[k].type.at, end: f.params[k].type.end)
                    .noted("C functions take integers, floating-point numbers, Bool, pointers and structs of those")
            }
            if !isCType(ret) && !isCStruct(ret) && !same(ret, .void) && !isOptionalPointer(ret) {
                throw CheckError(
                    message: "'@_extern(c)' function result of type '\(display(ret))' cannot be represented in C", at: f.ret?.at ?? f.nameAt,
                    end: f.ret?.end ?? noPlace)
            }
        }
        sig.isMutating = f.isMutating
        sig.isAsync = f.isAsync
        sig.isImplicit = noteImplicit(f.name, f.ret)
        sig.nonisolated = f.nonisolated
        sig.externC = f.externC != nil
        sig.throwsType = throwsType
        if throwsType != nil, let tr = f.throwsType, case .name("rethrows") = tr.kind {
            sig.isRethrows = passesOn
        }
        sig.passing = paramPassing(f)
        noteDelaying(f.name, sig.passing)
        if inouts.contains(true) {
            sig.inouts = inouts
        }
        sig.escaping = escaping
        for k in 0..<f.params.count {
            let p = f.params[k]
            let owns = p.convention == "consuming" || (p.convention.isEmpty && f.kind == "init")
            sig.owned.append(owns && !p.isInout && isNoncopyable(params[k]))
        }
        if let o = owner, f.consuming {
            sig.consumingSelf = structs[o]!.noncopyable
        }
        try operatorDecl(f, sig, owner)
        return sig
    }

    // Checks the program `source`. With `standIns` (see standins.swift), it
    // passed before, and only the uses of its generic declarations are
    // checked.
    mutating func checkProgram(_ source: File, _ standIns: StandInUses?) throws {
        if !source.tests.isEmpty {
            throw Unsupported(what: "tests")
        }
        access.start(source)
        localTypes = source.localTypes
        anyPlace = source.any
        try checkRedeclared(source.items, access)
        try checkSelfTypes(source.items)
        var source = source
        source.items = adoptComparisons(source.items)
        ownMembers = memberNames(source.items)
        saysAsAny = source.saysAsAny
        hasAny = anyPlace != noPlace
        takePointers = pointerFunctions(source.items)
        stored = storedFields(source.items)
        for (name, _) in takePointers {
            delaying[name + "(&"] = true
        }
        safety?.marked = source.unsafeSpans
        for at in source.unsafeFunctions {
            safety?.unsafeFunctions[at] = true
        }
        uncheckedSendable = source.uncheckedSendable
        sendableNames = source.sendableNames
        finalClasses = source.finalClasses
        for at in source.requiredInits {
            requiredPlaces[at] = true
        }
        for at in source.convenienceInits {
            conveniencePlaces[at] = true
        }
        for item in source.items {
            switch item {
            case .protocolDecl(let p):
                for a in p.assoc {
                    assocNames[a.name] = true
                }
            case .typeAlias(let name, _, _):
                if let parts = splitLastDot(name), source.items.contains(where: { isProtocol($0, parts[0]) }) {
                    assocNames[parts[1]] = true
                }
            default:
                break
            }
        }
        foundation = source.imports.contains("Foundation")
        try checkSpans(source.items)
        var kept: [Item] = []
        var items = source.items
        for item in items {
            switch item {
            case .typeDecl(let d) where d.name == "Task":
                userTask = true
            case .enumDecl(let d) where d.name == "Task":
                userTask = true
            default:
                break
            }
        }
        items = splitDefaults(items)
        let libraryDecls = try libraryItems(source)
        notePathTakers(items)
        notePathTakers(libraryDecls)
        noteDynamicMembers(items)
        for case .protocolDecl(let d) in items where boundClass(d) != nil {
            classBounds = true
        }
        addLibrary(libraryDecls, &items)
        if addsCoding {
            items = try synthesizeCoding(items, source.items.count)
        }
        let ordered = try withOrdering(items, source.items.count, source.unavailable)
        items = ordered.0
        ownOrder = ordered.1
        findLibraryOperators(items)
        let merged = try simplified(
            addFlags(try resolveExtensions(findProtocolStatics(try inheritGenerics(items, all: true)))))
        try checkExposure(merged)
        try checkGenericRules(merged)
        for item in merged {
            switch item {
            case .typeDecl(let d) where !d.generics.isEmpty && extendedTypes.contains(d.name):
                extendedGenerics[d.name] = d
                typePlaces[d.name] = d.nameAt
            case .typeDecl(let d) where !d.generics.isEmpty:
                if isBuiltinTypeName(d.name) || isBuiltinFuncName(d.name) {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                hasNested = hasNested || d.name.contains(".")
                if (d.kind != "struct" && d.kind != "class" && d.kind != "actor") || !d.body.cases.isEmpty {
                    throw Unsupported(what: "this type")
                }
                if genericStructs[d.name] != nil {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                genericStructs[d.name] = d
                typePlaces[d.name] = d.nameAt
            case .enumDecl(let d) where !d.generics.isEmpty:
                if isBuiltinTypeName(d.name) || isBuiltinFuncName(d.name) {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                hasNested = hasNested || d.name.contains(".")
                if !d.body.fields.isEmpty {
                    throw Unsupported(what: "this type")
                }
                if genericEnums[d.name] != nil || genericStructs[d.name] != nil {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                genericEnums[d.name] = d
                typePlaces[d.name] = d.nameAt
            default:
                kept.append(item)
            }
        }
        for item in kept {
            if case .typeAlias(let name, let ty, _) = item, let parts = splitLastDot(name),
                isGeneric(parts[0]) || extendedGenerics[parts[0]] != nil
            {
                genericAliases[parts[0]] = (genericAliases[parts[0]] ?? []) + [(parts[1], ty)]
            }
        }
        let copies = try classCopies()
        kept += copies
        var file = File(items: kept, imports: [], tests: [])
        let reserved = [
            "Int", "Double", "Bool", "String", "Character", "Void", "Array", "Optional", "Dictionary", "Error",
        ]
        for item in file.items {
            switch item {
            case .typeDecl(let d):
                hasNested = hasNested || d.name.contains(".")
            case .enumDecl(let d):
                hasNested = hasNested || d.name.contains(".")
            default:
                break
            }
        }
        // Pass 1a: type names.
        for item in file.items {
            switch item {
            case .typeDecl(let d):
                if (d.kind != "struct" && d.kind != "class" && d.kind != "actor") || !d.generics.isEmpty
                    || !d.body.cases.isEmpty
                {
                    throw Unsupported(what: "this type")
                }
                if structs[d.name] != nil || genericStructs[d.name] != nil || genericEnums[d.name] != nil
                    || ((isBuiltinTypeName(d.name) || isBuiltinFuncName(d.name)) && !extendedTypes.contains(d.name))
                {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                var info = StructInfo()
                info.isClass = d.kind == "class" || d.kind == "actor"
                info.isActor = d.kind == "actor"
                info.noncopyable = d.noncopyable
                structs[d.name] = info
                typePlaces[d.name] = d.nameAt
                structOrder.append(d.name)
                typeMembers[d.name] = TypeMembers(methods: d.body.methods, fields: d.body.fields, params: [:])
            case .enumDecl(let d):
                if !d.generics.isEmpty
                    || !d.body.fields.isEmpty
                {
                    throw Unsupported(what: "this type")
                }
                if structs[d.name] != nil || genericStructs[d.name] != nil || genericEnums[d.name] != nil
                    || isBuiltinTypeName(d.name) || isBuiltinFuncName(d.name)
                {
                    throw CheckError(message: "invalid redeclaration of '\(d.name)'", at: d.nameAt)
                }
                var info = StructInfo()
                info.isEnum = true
                info.noncopyable = d.noncopyable
                structs[d.name] = info
                typePlaces[d.name] = d.nameAt
                structOrder.append(d.name)
                typeMembers[d.name] = TypeMembers(methods: d.body.methods, fields: [], params: [:])
                if d.body.cases.contains(where: { !$0.payload.isEmpty }) {
                    constraints.payloadEnums.append(d.name)
                }
            default:
                break
            }
        }
        // Pass 1a': type aliases. One can name others that come later. The
        // copies of generic classes come before aliases that may use them.
        var unbound = facts.copies
        var waiting: [Item] = []
        for generic in [false, true] {
            for item in file.items {
                if case .typeAlias(_, let ty, _) = item, usesGenerics(ty) == generic || (unbound.isEmpty && !generic) {
                    if !generic || !unbound.isEmpty {
                        waiting.append(item)
                    }
                }
            }
        }
        while !waiting.isEmpty || !unbound.isEmpty {
            var failure: CheckError? = nil
            var again: [Item] = []
            let count = waiting.count + unbound.count
            var bound = false
            for k in 0...waiting.count {
                var generic = k == waiting.count
                if k < waiting.count, case .typeAlias(_, let ty, _) = waiting[k] {
                    generic = usesGenerics(ty)
                }
                if generic && !bound {
                    bound = true
                    var left: [ClassCopy] = []
                    for c in unbound {
                        do {
                            try bindCopy(c)
                        } catch let e as CheckError {
                            failure = failure ?? e
                            left.append(c)
                        }
                    }
                    unbound = left
                }
                guard k < waiting.count, case .typeAlias(let name, let ty, let place) = waiting[k] else {
                    continue
                }
                let item = waiting[k]
                if structs[name] != nil || aliases[name] != nil || isBuiltinTypeName(name) {
                    throw CheckError(message: "invalid redeclaration of '\(name)'", at: place)
                }
                if let parts = splitLastDot(name),
                    genericStructs[parts[0]] != nil || genericEnums[parts[0]] != nil || extendedGenerics[parts[0]] != nil
                {
                    continue
                }
                // (`typealias Link = Box<Self>?`)
                let saved = resolveSelf
                defer { resolveSelf = saved }
                if let parts = splitLastDot(name), let owner = structs[parts[0]], !owner.isClass {
                    resolveSelf = parts[0]
                }
                do {
                    aliases[name] = try resolve(ty)
                } catch let e as CheckError {
                    failure = failure ?? e
                    again.append(item)
                }
            }
            if let e = failure, again.count + unbound.count == count {
                throw e
            }
            waiting = again
        }
        try checkRequirementTypes()
        if standIns == nil {
            try checkSameTypes(Array(kept.prefix(kept.count - copies.count)))
        }
        // Pass 1a'': superclasses, and the classes in parent-first order.
        for k in 0..<file.items.count {
            switch file.items[k] {
            case .typeDecl(var d):
                guard let written = d.superclass else {
                    continue
                }
                let sup = try superclassNamed(d) ?? written
                if sup.isEmpty {
                    continue
                }
                if let p = structs[sup] {
                    if d.kind == "actor" && p.isClass {
                        throw CheckError(message: "actor types do not support inheritance", at: d.superclassAt)
                    }
                    if !p.isClass {
                        throw CheckError(message: "inheritance from non-class type '\(sup)'", at: d.superclassAt)
                            .noted("structs and enums cannot be inherited from")
                    }
                } else if reserved.contains(sup) || ["Int", "Double", "Bool", "String"].contains(sup) {
                    throw CheckError(message: "inheritance from non-class type '\(sup)'", at: d.superclassAt)
                } else {
                    throw CheckError(message: "cannot find type '\(sup)' in scope", at: d.superclassAt)
                }
                try access.checkSuperclass(d, genericBase(sup))
                if finalClasses.contains(genericBase(sup)) {
                    throw CheckError(message: "inheritance from a final class '\(genericBase(sup))'", at: d.nameAt)
                }
                var info = structs[d.name]!
                info.superclass = sup
                structs[d.name] = info
                d.superclass = sup
                file.items[k] = .typeDecl(d)
            default:
                break
            }
        }
        if !facts.missing.isEmpty {
            throw CheckError(message: missingCopy)
        }
        var depths: [String: Int] = [:]
        var maxDepth = 0
        for name in structOrder where structs[name]!.isClass {
            var depth = 0
            var c = structs[name]!.superclass
            while let p = c {
                depth += 1
                if p == name || depth > structOrder.count {
                    throw CheckError(message: "'\(name)' inherits from itself", at: typePlaces[name] ?? noPlace)
                }
                c = structs[p]!.superclass
            }
            depths[name] = depth
            if depth > maxDepth {
                maxDepth = depth
            }
        }
        for d in 0...maxDepth {
            for name in structOrder where depths[name] == d {
                classOrder.append(name)
            }
        }
        try inheritInits(&file.items)
        // Pass 1b: annotated field types.
        for item in file.items {
            switch item {
            case .typeDecl(let d):
                try declareFields(d.name, d.body.fields)
            default:
                break
            }
        }
        // Pass 1b'': a class without an initializer needs a default value for
        // every stored property.
        var allInits: [String: [(Int, [String])]] = [:]
        for name in classOrder {
            for item in file.items {
                switch item {
                case .typeDecl(let d) where d.name == name:
                    var hasInit = false
                    for m in d.body.methods where m.kind == "init" && !isConvenience(m.nameAt) {
                        hasInit = true
                    }
                    if !hasInit {
                        for f in structs[name]!.fields where !f.hasDefault && !f.weak {
                            throw CheckError(message: "class '\(name)' has no initializers", at: d.nameAt)
                                .noted("stored property '\(f.name)' has no default value; add one or write an 'init'")
                        }
                    }
                    try requiredInitializers(d, &allInits)
                default:
                    break
                }
            }
        }
        // Pass 1b''': members that depend on the class of the object.
        try copyDynamic(&file.items)
        // Pass 1b': enum cases.
        for item in file.items {
            switch item {
            case .enumDecl(let d):
                try declareCases(d.name, d)
            default:
                break
            }
        }
        // Pass 1c': generic methods leave their types; each call
        // instantiates a copy, like a generic function.
        var stripped: [Item] = []
        for item in file.items {
            switch item {
            case .typeDecl(let d):
                var plain = d
                plain.body.methods = try applicable(d.name, d.body.methods, d.name)
                typeMembers[d.name]!.methods = plain.body.methods
                plain.body.methods = try takeGenericMethods(d.name, plain.body.methods, [:])
                stripped.append(.typeDecl(plain))
            case .enumDecl(let d):
                var plain = d
                plain.body.methods = try applicable(d.name, d.body.methods, d.name)
                typeMembers[d.name]!.methods = plain.body.methods
                plain.body.methods = try takeGenericMethods(d.name, plain.body.methods, [:])
                stripped.append(.enumDecl(plain))
            default:
                stripped.append(item)
            }
        }
        file = File(items: stripped, imports: [], tests: [])
        // Pass 1c: function and method signatures.
        var asking: [(String, [FuncDecl])] = []
        for item in file.items {
            switch item {
            case .function(let f):
                if f.kind != "normal" {
                    throw Unsupported(what: "this function")
                }
                if !f.generics.isEmpty {
                    try declareGeneric(f)
                    continue
                }
                var sig = try signature(f, nil)
                sig.decl = f.nameAt
                for s in funcs where s.name == f.name && s.labels == sig.labels && sameTypes(s.params, sig.params) {
                    // (Another result tells them apart.)
                    if !same(s.ret, sig.ret) {
                        continue
                    }
                    throw CheckError(
                        message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: f.nameAt)
                }
                try checkFuncName(f)
                funcs.append(keep(f, sig, nil))
            case .typeDecl(let d):
                if d.body.methods.contains(where: { asksTheSequence($0) }) {
                    asking.append((d.name, d.body.methods))
                    continue
                }
                try registerMethods(d.name, d.body.methods)
            case .enumDecl(let d):
                try registerMethods(d.name, d.body.methods)
            default:
                break
            }
        }
        // (These look at the methods of the iterator.)
        for (name, methods) in asking {
            try registerMethods(name, methods)
        }
        try checkRedeclared()
        for s in funcs {
            noteNever(s)
        }
        for (_, info) in structs {
            for s in info.methods + info.staticMethods + info.getters + info.staticGetters {
                noteNever(s)
            }
        }
        try inherit(file)
        // Pass 1c': static stored properties, in declaration order.
        // Static stored properties and field default values may each need
        // the other's types, so a value that fails to check is tried again
        // once others have been checked.
        var jobs: [Job] = []
        for item in file.items {
            var name = ""
            var statics: [StaticDecl] = []
            switch item {
            case .typeDecl(let d):
                name = d.name
                statics = d.body.statics
            case .enumDecl(let d):
                name = d.name
                statics = d.body.statics
            default:
                continue
            }
            for j in 0..<statics.count {
                for k in 0..<j where statics[k].name == statics[j].name {
                    throw CheckError(message: "invalid redeclaration of '\(statics[j].name)'", at: statics[j].nameAt)
                }
                jobs.append(Job(owner: name, staticDecl: statics[j], field: nil))
            }
        }
        for item in file.items {
            if case .typeDecl(let d) = item {
                for f in d.body.fields where f.defaultValue != nil {
                    jobs.append(Job(owner: d.name, staticDecl: nil, field: f))
                }
            }
        }
        while !jobs.isEmpty {
            var left: [Job] = []
            var firstError: Error? = nil
            for job in jobs {
                do {
                    if let st = job.staticDecl {
                        try staticDecl(job.owner, st)
                    } else if let f = job.field {
                        try fieldDefault(job.owner, f)
                    }
                } catch {
                    staticCtx = nil
                    if firstError == nil {
                        firstError = error
                    }
                    left.append(job)
                }
            }
            // No progress: the first value's error is the answer.
            if left.count == jobs.count, let e = firstError {
                throw e
            }
            jobs = left
        }
        // Pass 1e: a subclass's stored properties follow its superclass's.
        for name in classOrder {
            guard let p = structs[name]!.superclass else {
                continue
            }
            let inherited = structs[p]!.fields
            var info = structs[name]!
            for f in info.fields where fieldNamed(structs[p]!, f.name) != nil || getterNamed(p, f.name) != nil {
                let own = typeMembers[name]!.fields.first(where: { $0.name == f.name })!
                throw CheckError(
                    message: "cannot override with a stored property '\(f.name)'",
                    at: own.at, end: own.end)
            }
            for item in file.items {
                switch item {
                case .typeDecl(let d) where d.name == name:
                    for m in d.body.methods where m.kind == "getter" || m.kind == "setter" {
                        // (Those that the parser found to be overridden have
                        // accessors.)
                        if let f = fieldNamed(structs[p]!, m.name), !f.observed {
                            throw CheckError(
                                message: "overriding the stored property '\(m.name)' is not supported", at: m.nameAt)
                        }
                    }
                default:
                    break
                }
            }
            info.ownStart = inherited.count
            info.fields = inherited + info.fields
            structs[name] = info
        }
        for name in structOrder {
            try checkConformances(name)
        }
        // Opaque result types (`-> some P`) come from the functions'
        // bodies, which may use globals: they are inferred as soon as they
        // can be.
        for item in file.items {
            switch item {
            case .function(let f) where f.generics.isEmpty:
                if isOpaque(f) {
                    opaquePending.append(OpaqueWork(f: f, owner: nil))
                }
            case .typeDecl(let d) where d.generics.isEmpty:
                for m in d.body.methods {
                    if isOpaque(m) {
                        opaquePending.append(OpaqueWork(f: m, owner: d.name))
                    }
                }
            case .enumDecl(let d) where d.generics.isEmpty:
                for m in d.body.methods {
                    if isOpaque(m) {
                        opaquePending.append(OpaqueWork(f: m, owner: d.name))
                    }
                }
            default:
                break
            }
        }
        opaqueReady = true
        var globalsSeen = -1
        // Pass 2: top-level statements, whose variables are globals.
        for item in file.items {
            switch item {
            case .statement(let s):
                if !opaquePending.isEmpty && scopes[0].count != globalsSeen {
                    globalsSeen = scopes[0].count
                    try inferOpaque(false)
                }
                try stmt(s)
            default:
                break
            }
        }
        try inferOpaque(true)
        while let name = lateConformances.popLast() {
            try checkConformances(name)
        }
        if let uses = standIns {
            try checkStandIns(uses, file.items)
            return
        }
        // Pass 3: function and method bodies.
        var i = 0
        for item in file.items {
            switch item {
            case .function(let f) where f.generics.isEmpty:
                try funcBody(f, funcs[i], nil)
                i += 1
            case .typeDecl(let d) where !isLibraryType(d.name):
                try methodBodies(d.name, d.body.methods)
            case .enumDecl(let d) where !isLibraryType(d.name):
                try methodBodies(d.name, d.body.methods)
            default:
                break
            }
        }
        // Pass 4: bodies of generic instances, which may instantiate more.
        try finishInstances()
        var more = true
        while more {
            while let p = pending.popLast() {
                typeParams = p.types
                try funcBody(p.decl, p.sig, p.owner)
                checkedBodies.append(p)
                typeParams = [:]
                try finishInstances()
            }
            pending = unneeded.takeUsed()
            more = try !pending.isEmpty || fillWitnesses()
        }
        try checkContainment()
        var own: [Item] = []
        for item in file.items where !isLibraryType(itemName(item)) {
            own.append(item)
        }
        // The types are known: what follows works some out again.
        recorder?.isOn = false
        safety?.isOn = false
        try checkCollectionCasts()
        try checkUses(own)
        try checkDefinite(own, checkedBodies, never, lateUsers(own))
        try checkTryPositions(own)
        var anyNoncopyable = false
        for (n, info) in structs where info.noncopyable && (!isLibraryType(n) || n.contains("<")) {
            anyNoncopyable = true
        }
        if anyNoncopyable || sawConsume {
            try checkMoves(own)
        }
        try escapes.check()
        if source.spans {
            try checkSpanUses(own)
        }
        try checkExports(source)
        for k in 0..<pointerStructs.count where !isCStruct(pointerStructs[k]) {
            let t = pointerStructs[k]
            throw CheckError(
                message:
                "pointers to '\(display(t))' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)", at: pointerPlaces[k],
                end: pointerEnds[k]
            )
        }
        cExports = try checkCDecls(source)
        if let rules = safety {
            try rules.finish()
        }
    }

    // Ownership checking for noncopyable values, as in src/sema/moves.rs:
    // after the whole program type-checks, structural rules first, then
    // every function body.
    func checkMoves(_ items: [Item]) throws {
        var m = Mover(self)
        for name in structOrder + typeInstances {
            let info = structs[name]!
            for cs in info.cases {
                let place = casePlaces["\(genericBase(name)).\(cs.name)"] ?? noPlace
                for t in cs.payload {
                    try m.checkCopyable(t, place)
                    if isNoncopyable(t) && !info.noncopyable {
                        throw CheckError(
                            message:
                            "associated value '\(cs.name)' of 'Copyable'-conforming enum '\(name)' has non-Copyable type '\(display(t))'", at: place
                        )
                            .noted("declare the enum as 'enum \(name): ~Copyable'")
                    }
                }
            }
        }
        for name in structOrder + typeInstances where !isLibraryType(name) {
            let info = structs[name]!
            for fi in info.fields {
                guard let t = fi.ty else {
                    continue
                }
                let decl = typeMembers[name]!.fields.first(where: { $0.name == fi.name })
                let place = decl?.at ?? noPlace
                let end = decl?.end ?? noPlace
                try m.checkCopyable(t, place, end: end)
                if !isNoncopyable(t) {
                    continue
                }
                if !info.noncopyable && !info.isClass {
                    throw CheckError(
                        message:
                        "stored property '\(fi.name)' of 'Copyable'-conforming struct '\(name)' has non-Copyable type '\(display(t))'", at: place, end: end
                    )
                }
                for f in typeMembers[name]!.fields where f.name == fi.name && !f.ownership.isEmpty {
                    throw CheckError(
                        message: "'weak' and 'unowned' cannot be applied to noncopyable type '\(display(t))'", at: place,
                        end: end)
                }
            }
        }
        // Top-level code, in order: its variables are globals.
        for item in items {
            if case .statement(let st) = item {
                _ = try m.stmt(st)
            }
        }
        var i = 0
        for item in items {
            switch item {
            case .function(let f) where f.generics.isEmpty:
                var fm = Mover(self)
                try fm.function(f, funcs[i], nil)
                i += 1
            case .typeDecl(let d) where d.generics.isEmpty:
                try memberMoves(d.name, d.body.methods)
            case .enumDecl(let d) where d.generics.isEmpty:
                try memberMoves(d.name, d.body.methods)
            default:
                break
            }
        }
        for p in checkedBodies {
            var fm = Mover(self)
            fm.c.typeParams = p.types
            try fm.function(p.decl, p.sig, p.owner)
        }
    }

    // The uses of spans, in the user's functions and top-level code.
    func checkSpanUses(_ items: [Item]) throws {
        if !structs.keys.contains(where: { spanType(.named($0)) != nil }) {
            return
        }
        let top = SpanWalk(Mover(self))
        for item in items {
            if case .statement(let st) = item {
                try top.stmt(st)
            }
        }
        var i = 0
        for item in items {
            switch item {
            case .function(let f) where f.generics.isEmpty:
                try spanUses(f, funcs[i], nil, [:])
                i += 1
            case .typeDecl(let d) where d.generics.isEmpty:
                try memberSpanUses(d.name, d.body.methods)
            case .enumDecl(let d) where d.generics.isEmpty:
                try memberSpanUses(d.name, d.body.methods)
            default:
                break
            }
        }
        for p in checkedBodies {
            try spanUses(p.decl, p.sig, p.owner, p.types)
        }
    }

    func spanUses(_ f: FuncDecl, _ sig: Sig, _ owner: String?, _ types: [String: Ty]) throws {
        var m = Mover(self)
        m.c.typeParams = types
        try m.enter(f, sig, owner)
        let walk = SpanWalk(m)
        try walk.block(f.body)
    }

    func memberSpanUses(_ name: String, _ methods: [FuncDecl]) throws {
        let sigs = methodSigs(name, methods)
        for k in 0..<methods.count {
            try spanUses(methods[k], sigs[k], name, [:])
        }
    }

    func memberMoves(_ name: String, _ methods: [FuncDecl]) throws {
        let sigs = methodSigs(name, methods)
        for k in 0..<methods.count {
            var m = Mover(self)
            try m.function(methods[k], sigs[k], name)
        }
    }

    // Pass 1c for one type: the signatures of its methods, initializers
    // and computed properties.
    // Records the stored properties of struct or class `name`.
    mutating func declareFields(_ name: String, _ fields: [Field]) throws {
        var info = structs[name]!
        let savedSelf = resolveSelf
        resolveSelf = name
        defer { resolveSelf = savedSelf }
        for f in fields {
            if fieldNamed(info, f.name) != nil {
                throw CheckError(message: "invalid redeclaration of '\(f.name)'", at: f.at, end: f.end)
            }
            if f.name.hasPrefix("$") && !isFlag(f.name) && !f.name.hasPrefix(lazyPrefix) && !isStandIn(name) {
                throw Unsupported(what: "this field")
            }
            var ty: Ty? = nil
            // (See `fieldDefault`.)
            if let r = f.type, f.defaultValue == nil || !isUnbound(r) {
                ty = try resolveValue(r)
            } else if f.type == nil, let d = f.defaultValue {
                // (A protocol may ask for it before the defaults are checked.)
                switch d.kind {
                case .int:
                    ty = .int
                case .float:
                    ty = .double
                case .bool:
                    ty = .bool
                case .str:
                    ty = .string
                case .call(.type(let r), let args) where args.isEmpty:
                    switch r.kind {
                    case .array, .dict:
                        ty = try resolveValue(r)
                    default:
                        break
                    }
                default:
                    break
                }
            }
            if !f.ownership.isEmpty {
                guard let t = ty else {
                    throw Unsupported(what: "this field")
                }
                do {
                    // (`__WeakHolder<T>`, with a stand-in for `T`.)
                    if f.at != noPlace || isReference(t) {
                        try ownership(f.ownership, t)
                    }
                } catch let error as CheckError {
                    throw error.within(f.at, end: f.end)
                }
            }
            // `var x: T?` starts out `nil`.
            var hasDefault = f.defaultValue != nil
            if f.mutable && !hasDefault, let t = ty, optionalInner(t) != nil {
                hasDefault = true
            }
            var fi = FieldInfo(name: f.name, ty: ty, mutable: f.mutable, hasDefault: hasDefault)
            fi.weak = f.ownership == "weak"
            fi.isImplicit = noteImplicit(f.name, f.type)
            fi.observed = f.observed
            info.fields.append(fi)
        }
        structs[name] = info
    }

    // Records the cases (and raw type) of enum `name`.
    mutating func declareCases(_ name: String, _ d: EnumDecl) throws {
        var info = structs[name]!
        let savedSelf = resolveSelf
        resolveSelf = name
        defer { resolveSelf = savedSelf }
        if let r = d.rawType {
            let rt = try resolve(r)
            switch rt {
            case .int, .string:
                info.rawType = rt
            default:
                throw CheckError(
                    message: "'\(display(rt))' is not supported as a raw type; use 'Int' or 'String'", at: r.at, end: r.end)
            }
        }
        var nextInt = 0
        var raws: [String] = []
        for c in d.body.cases {
            if caseNamed(info, c.name) != nil {
                // Exact repeats have been reported (see `checkRedeclared`).
                throw CheckError(message: "overloading enum case '\(c.name)' by its labels is not supported yet", at: c.at)
            }
            var payload: [Ty] = []
            for p in c.payload {
                payload.append(try resolveValue(p))
            }
            if info.rawType != nil && !payload.isEmpty {
                throw CheckError(message: "enum with raw type cannot have cases with arguments", at: c.at)
            }
            if info.rawType == nil && c.raw != nil {
                throw CheckError(
                    message: "enum case cannot have a raw value if the enum does not have a raw type", at: c.at)
            }
            if let rt = info.rawType {
                // The raw value, as text: `i3` or `sname`.
                var raw = ""
                let literal = CheckError(message: "raw value for enum case must be a literal", at: c.at)
                if isInteger(rt) {
                    if let e = c.raw {
                        guard case .int(let v) = e.kind else {
                            throw literal
                        }
                        nextInt = v
                    }
                    raw = "i\(nextInt)"
                    nextInt += 1
                } else if let e = c.raw {
                    guard case .str(let pieces) = e.kind, pieces.count == 1, case .lit(let text) = pieces[0] else {
                        throw literal
                    }
                    raw = "s" + text
                } else {
                    raw = "s" + c.name
                }
                if raws.contains(raw) {
                    throw CheckError(message: "raw value for enum case is not unique", at: c.at)
                }
                raws.append(raw)
            }
            casePlaces["\(genericBase(name)).\(c.name)"] = c.at
            info.cases.append(CaseInfo(
                name: c.name, labels: c.labels, payload: payload, defaults: c.defaults, indirect: c.indirect))
        }
        rawValues[name] = raws
        if info.cases.isEmpty && info.rawType != nil {
            throw CheckError(message: "an enum with no cases cannot declare a raw type", at: d.nameAt)
        }
        structs[name] = info
    }

    // Checks the default values of `name`'s stored properties.
    // Checks a static stored property's value and records its type.
    mutating func staticDecl(_ name: String, _ st: StaticDecl) throws {
        staticCtx = name
        // (The initial value of a property cannot wait.)
        asyncCtx.append(false)
        defer { asyncCtx.removeLast() }
        var annotated: Ty? = nil
        if let r = st.type {
            annotated = try resolveValue(try bindUnbound(r, st.value).0)
        }
        var t = try value(st.value, annotated)
        staticCtx = nil
        if let want = annotated {
            try convert(t, want, st.value)
            t = want
        }
        switch t {
        case .null:
            throw CheckError(message: "invalid initial value for a static property", at: st.value.at, end: st.value.end)
        default:
            break
        }
        var info = structs[name]!
        staticDecls["\(name).\(st.name)"] = st
        info.statics[st.name] = VarInfo(ty: t, mutable: st.mutable, label: "\(name).\(st.name)")
        info.statics[st.name]!.isImplicit = noteImplicit(st.name, st.type)
        structs[name] = info
    }

    mutating func fieldDefaults(_ name: String, _ fields: [Field]) throws {
        for f in fields {
            try fieldDefault(name, f)
        }
    }

    // Checks a stored property's default value (and so infers its type).
    mutating func fieldDefault(_ name: String, _ f: Field) throws {
        guard let value = f.defaultValue else {
            return
        }
        var info = structs[name]!
        var k = 0
        while info.fields[k].name != f.name {
            k += 1
        }
        var want = info.fields[k].ty
        asyncCtx.append(false)
        // (For the names of nested types.)
        let around = resolveSelf
        resolveSelf = name
        let outer = function
        function = plainMessage(name)
        defer {
            asyncCtx.removeLast()
            resolveSelf = around
            function = outer
        }
        if want == nil, let r = f.type {
            want = try resolveValue(try bindUnbound(r, value).0)
        }
        var t = try self.value(value, want)
        if let w = want {
            try convert(t, w, value)
            t = w
        }
        switch t {
        case .null:
            throw CheckError(message: "'nil' requires a contextual type", at: value.at, end: value.end)
        default:
            break
        }
        info.fields[k].ty = t
        structs[name] = info
    }

    // The signature for these arguments among `first` and the other
    // functions with its name and labels in `all` (overloads by parameter
    // type).
    // `set` is the name of an entry of `File.overloads`, if the functions
    // are its.
    mutating func overload(_ all: [Sig], _ first: Sig, _ args: [Arg], _ set: String = "", _ expected: Ty? = nil) throws -> Sig {
        var cands: [Sig] = []
        for s in all where (s.name == first.name || !set.isEmpty) && s.labels == first.labels {
            // (Two that a protocol gives can be the same in this type.)
            if constraints.defaultOf[s.decl] == nil
                || !cands.contains(where: { sameTypes($0.params, s.params) && same($0.ret, s.ret) })
            {
                cands.append(s)
            }
        }
        cands = usable(cands)
        if cands.count < 2 {
            return cands.first ?? first
        }
        // A candidate must accept the arguments; among those, the one whose
        // parameters equal the most of the arguments' own types wins.
        let natural = try naturalTypes(args)
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        var best: [Sig] = []
        for c in cands {
            do {
                try checkArgs(args, c)
                best.append(c)
            } catch let u as Unsupported {
                throw u
            } catch {}
        }
        // What is wrong in the closure of the only one it can be for.
        if best.isEmpty, let last = args.last, isTrailingClosure(last) {
            let fits = cands.filter { takesClosure($0, args) && fitsClosure($0, args) }
            if fits.count == 1 {
                try checkArgs(args, fits[0])
            }
        }
        best = giving(best, expected)
        var scores: [Int] = []
        for c in best {
            var score = 0
            for k in 0..<min(natural.count, c.params.count) {
                if let n = natural[k], same(n, c.params[k]) {
                    score += 1
                }
            }
            scores.append(score)
        }
        let most = scores.max() ?? 0
        var kept: [Sig] = []
        for k in 0..<best.count where scores[k] == most {
            kept.append(best[k])
        }
        if let want = expected, kept.contains(where: { same($0.ret, want) }) {
            kept = kept.filter { same($0.ret, want) }
        }
        best = kept
        best = nearest(set, best)
        if best.count == 1 {
            return best[0]
        }
        let isInit = isNamed(first.name, "init") || isNamed(first.name, failableName)
        if best.isEmpty && isInit {
            throw CheckError(message: "no exact matches in call to initializer").noted(all: candidateNotes(set, cands))
        }
        if best.isEmpty {
            throw CheckError(message: "no exact matches in call to '\(first.name)'").noted(all: candidateNotes(set, cands))
        }
        let name = isInit ? "init(\(labelsText(first.labels)))" : first.name
        throw CheckError(message: "ambiguous use of '\(name)'").noted(all: candidateNotes(set, best))
    }

    // The notes that list the overloads `all` of a function, which the name
    // `set` may stand for in several modules.
    func candidateNotes(_ set: String, _ all: [Sig]) -> [String] {
        var notes: [String] = []
        for s in set.isEmpty ? all : all.sorted(by: { $0.name < $1.name }) {
            var note = "found candidate '\(s.shownTyped)'"
            for o in access.overloads[set] ?? [] where o.name == s.name && !o.module.isEmpty {
                note += " in module '\(o.module)'"
            }
            notes.append(note)
        }
        return notes
    }

    // The arguments of an array initializer: `[T]()` or
    // `[T](repeating:count:)`.
    mutating func arrayInit(_ args: [Arg], _ labels: [String], _ t: Ty, _ elem: Ty) throws {
        if args.isEmpty {
            return
        }
        if labels == ["repeating", "count"] {
            try exprOf(args[0].value, elem)
            try exprOf(args[1].value, .int)
            return
        }
        throw CheckError(message: "no '\(display(t))' initializer matches this call").noted("arrays are created with '[]', '[T]()' or '[T](repeating:count:)'")
    }

    // `Unicode.Scalar(v)`: failable except from a `UInt8` (the library's
    // overloads of `__tsScalar`).

    // The instance of generic type `name` for `types`, created on first use.
    mutating func genericType(_ name: String, _ written: [Ty]) throws -> Ty {
        // (The result of a task is `Void`.)
        let results = ["Task", "__ThrowingTask", "CheckedContinuation", "UnsafeContinuation"].contains(name)
        let types = written.map { results ? asResult($0) : asValue($0) }
        let (place, end) = (typeAt, typeEnd)
        (typeAt, typeEnd) = (noPlace, noPlace)
        if name == metatypeName {
            hasMetatypes = true
            // (`type(of:)` of each type that `Any` can hold gives one more.)
            if let inner = metatypeOf(types[0]), metatypeOf(inner) != nil {
                return types[0]
            }
        }
        switch (name, types.count) {
        case ("Array", 1):
            return .array(types[0])
        case ("Optional", 1):
            return .optional(types[0])
        case ("Dictionary", 2):
            return .dict(types[0], types[1])
        case ("__Weakly", 1), ("__Unownedly", 1):
            // `weak var x: Int?` in a struct.
            var fits = isReference(types[0]) || hasUnknown(types[0])
            if case .named(let n) = types[0], isStandIn(n) {
                fits = true
            }
            if !fits {
                throw CheckError(
                    message: name == "__Weakly"
                        ? "'weak' may only be applied to class types, not '\(display(types[0]))?'"
                        : "'unowned' may only be applied to class types, not '\(display(types[0]))'", at: place, end: end)
            }
        case ("UnsafeMutablePointer", 1), ("UnsafePointer", 1):
            let t = types[0]
            let owned = isNoncopyable(t)
            if (owned || !hasCLayout(t)) && genericStructs["__Slots"] != nil {
                ownedPointers = ownedPointers || owned
                return try genericType(
                    owned ? "__OwnedSlots" : name == "UnsafePointer" ? "__Slots" : "__MutableSlots", [t])
            }
            if case .named(let n) = t, !structs[n]!.isEnum, !structs[n]!.isClass {
                // Checked at the end, once every field type is known.
                pointerStructs.append(t)
                pointerPlaces.append(place)
                pointerEnds.append(end)
            } else if !(isNumeric(t) || same(t, .bool) || isPointer(t)) {
                throw CheckError(
                    message:
                    "pointers to '\(display(t))' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)"
                )
            }
            return .pointer(t, name == "UnsafeMutablePointer")
        case ("VolatileMappedRegister", 1) where isLibraryType(name) && !isInteger(types[0]) && !hasUnknown(types[0]):
            throw CheckError(message: "volatile registers hold fixed-width integers, not '\(display(types[0]))'")
        default:
            break
        }
        if let t = try failureType(name, types) {
            return t
        }
        // While inferring, a type argument may still be unknown.
        for t in types where hasUnknown(t) && (genericStructs[name] != nil || genericEnums[name] != nil) {
            return .unknown
        }
        var generics: [GenericParam] = []
        if let d = genericStructs[name] {
            generics = d.generics
        } else if let d = genericEnums[name] {
            generics = d.generics
        } else {
            if structs[name] != nil || isBuiltinTypeName(name) {
                throw CheckError(message: "cannot specialize non-generic type '\(name)'")
            }
            throw CheckError(message: "cannot find type '\(name)' in scope")
        }
        if let parts = splitLastDot(name), isGeneric(parts[0]), !isRoot(name) {
            (typeAt, typeEnd) = (place, end)
            let outer = try genericType(parts[0], types)
            return hasUnknown(outer) ? outer : try memberType(outer, parts[1], place)
        }
        if generics.count != types.count {
            let how = types.count > generics.count ? "many" : "few"
            throw CheckError(
                message: "generic type '\(name)' specialized with too \(how) type parameters (got \(types.count), but expected \(generics.count))"
            )
        }
        for k in 0..<generics.count {
            if !generics[k].noncopyable && isNoncopyable(types[k]) {
                throw CheckError(
                    message:
                    "noncopyable type '\(display(types[k]))' cannot be substituted for copyable generic parameter '\(generics[k].name)' in '\(name)'", at: place,
                    end: end
                )
                    .noted("declare it as '\(generics[k].name): ~Copyable'")
            }
            // (An `Int` may stand for a parameter that conforms, as in
            // `f<T: P>(_: G<T>)` and the library's `Slice<Self>`.)
            let stands = openArgs || (!placeholders.isEmpty && same(types[k], .int) && generics[k].at == noPlace)
            for c in generics[k].constraints where !stands && !conforms(types[k], c) {
                if constraints.userClasses[c] != nil {
                    throw CheckError(
                        message: "'\(name)' requires that '\(display(types[k]))' inherit from '\(c)'", at: place, end: end)
                }
                if c == "__tsCount" {
                    let parameter = generics[k].at == noPlace ? "count" : generics[k].name
                    throw CheckError(
                        message: "cannot pass type '\(display(types[k]))' as a value for generic value '\(parameter)'",
                        at: place, end: end)
                }
                throw CheckError(message: "type '\(display(types[k]))' does not conform to protocol '\(c)'", at: place, end: end)
            }
        }
        if placeholders.isEmpty && generics.contains(where: { !$0.assocReqs.isEmpty }) {
            var bound: [String: Ty] = [:]
            for k in 0..<generics.count {
                bound[generics[k].name] = types[k]
            }
            do {
                try checkAssocReqs("'\(name)'", generics, bound, noPlace)
            } catch let e as CheckError {
                throw e.within(place, end: end)
            }
        }
        return try typeInstance(name, types, genericStructs[name], genericEnums[name], nil)
    }

    // The instance of the generic type `name`, declared by `decl` or
    // `enumDecl`, for `types`. (`builtin`: it only holds the members that
    // extensions add to this built-in type.)
    mutating func typeInstance(
        _ name: String, _ types: [Ty], _ decl: TypeDecl?, _ enumDecl: EnumDecl?, _ builtin: Ty?
    ) throws -> Ty {
        let generics = decl?.generics ?? enumDecl!.generics
        var shown: [String] = []
        for t in types {
            shown.append(swiftTypeName(t))
        }
        var inst = "\(name)<\(shown.joined(separator: ", "))>"
        // In an instance of the type around it, which comes first.
        var bound: [String: Ty] = [:]
        if let (around, count) = genericAround(name) {
            let outer = try genericType(around, Array(types[..<count]))
            guard case .named(let o) = outer else {
                return outer
            }
            inst = "\(o).\(splitLastDot(name)![1])<\(shown[count...].joined(separator: ", "))>"
            bound = typeMembers[o]!.names
        }
        if structs[inst] != nil {
            return .named(inst)
        }
        // A generic declaration's signature, checked with stand-in type
        // arguments (`Int`): only its shape matters, so no instance is made.
        if !placeholders.isEmpty {
            return .unknown
        }
        // A type that holds a bigger instance of itself would never end.
        var nesting = 0
        for ch in inst where ch == "<" {
            nesting += 1
        }
        let same = around.filter { $0.0 == name }
        let grows = same.count >= maxGrowth && same[same.count - 1].1.utf8.count < inst.utf8.count
        let owner = selfType ?? staticCtx ?? ""
        if nesting > (owner.hasPrefix(name + "<") ? 8 : 12) {
            deepInstances += 1
        }
        if grows || nesting > 32 || deepInstances > maxDeep {
            throw CheckError(
                message: "generic type '\(name)' \(tooDeep)", at: builtin == nil ? noPlace : typePlaces[name]!)
                .noted("a generic type cannot contain an instance of itself with a larger type argument")
        }
        if decl?.superclass != nil {
            askForCopy(name, types, inst)
            throw CheckError(message: missingCopy)
        }
        let made = withNested(Instance(template: name, name: inst, decl: decl, enumDecl: enumDecl))
        for m in made {
            declareInstance(m, types, generics)
        }
        if let t = builtin {
            builtinInstances[inst] = t
        }
        let saved = typeParams
        defer { typeParams = saved }
        filling += 1
        defer { filling -= 1 }
        for k in 0..<generics.count {
            bound[generics[k].name] = types[k]
        }
        var params: [[String: Ty]] = []
        for m in made {
            // With the aliases of the types around it.
            typeParams = bound
            if let parts = splitLastDot(m.template), let outer = made.firstIndex(where: { $0.template == parts[0] }) {
                typeParams = params[outer]
            }
            nestedNames(made, m, builtin, &typeParams)
            typeMembers[m.name] = TypeMembers(
                methods: m.decl?.body.methods ?? m.enumDecl!.body.methods, fields: m.decl?.body.fields ?? [],
                params: typeParams)
            let saved = resolveSelf
            resolveSelf = structs[m.name]!.isClass ? nil : m.name
            defer { resolveSelf = saved }
            try instanceAliases(m.template, m.name)
            typeMembers[m.name]!.names = typeParams
            params.append(typeParams)
        }
        for k in 0..<made.count {
            typeParams = params[k]
            conformances[made[k].name] = try metConformances(made[k].name, made[k].template)
        }
        noteDerived(inst)
        around.append((name, inst))
        defer { around.removeLast() }
        for k in 0..<made.count {
            // Those nested furthest in come first.
            let i = made.count - 1 - k
            typeParams = params[i]
            try fillInstance(made[i], params[i])
        }
        if filling == 1 && opaqueReady && !opaqueMembers.isEmpty {
            filling = 0
            defer { filling = 1 }
            for w in instanceWork {
                try settleMembers(w.name, w.types)
            }
        }
        return .named(inst)
    }

    // Registers the type `m`, an instance for `types`.
    mutating func declareInstance(_ m: Instance, _ types: [Ty], _ generics: [GenericParam]) {
        typePlaces[m.name] = typePlaces[m.template]
        var info = StructInfo()
        info.isEnum = m.enumDecl != nil
        info.isActor = m.decl?.kind == "actor"
        info.isClass = info.isActor || m.decl?.kind == "class"
        info.noncopyable = m.decl?.noncopyable ?? m.enumDecl!.noncopyable
        if info.noncopyable, let when = copyableWhen[m.template] {
            // Copyable when the parameters it names are.
            info.noncopyable = false
            for k in 0..<generics.count where when.contains(generics[k].name) && isNoncopyable(types[k]) {
                info.noncopyable = true
            }
        }
        structs[m.name] = info
        if !isLibraryType(m.template) {
            typeInstances.append(m.name)
        }
        if let d = m.enumDecl, d.body.cases.contains(where: { !$0.payload.isEmpty }) {
            constraints.payloadEnums.append(m.name)
        }
    }

    // Registers the members of the new instance `m`, whose type arguments
    // are in `typeParams`.
    mutating func fillInstance(_ m: Instance, _ params: [String: Ty]) throws {
        let (name, inst) = (m.template, m.name)
        var fields: [Field] = []
        var methods: [FuncDecl] = []
        if let d = m.decl {
            if !d.body.statics.isEmpty {
                throw CheckError(
                    message: "static stored properties not supported in generic types",
                    at: d.body.statics[0].nameAt)
            }
            methods = try meetRequirements(inst, name, d.body.methods)
            for m in methods where m.kind == "init" && requiredPlaces[m.nameAt] != nil {
                requiredInits[requiredKey(m.nameAt, paramLabels(m))] = true
            }
            try declareFields(inst, d.body.fields)
            fields = d.body.fields
            var hasInit = false
            for m in methods where m.kind == "init" && !isConvenience(m.nameAt) {
                hasInit = true
            }
            if d.kind == "class" && !hasInit {
                for f in structs[inst]!.fields where !f.hasDefault && !f.weak {
                    throw CheckError(message: "class '\(inst)' has no initializers", at: d.nameAt)
                        .noted("stored property '\(f.name)' has no default value; add one or write an 'init'")
                }
            }
        } else if let d = m.enumDecl {
            if !d.body.statics.isEmpty {
                throw CheckError(
                    message: "static stored properties not supported in generic types",
                    at: d.body.statics[0].nameAt)
            }
            methods = try meetRequirements(inst, name, d.body.methods)
            try declareCases(inst, d)
        }
        methods = try takeGenericMethods(inst, methods, params)
        if around.filter({ $0.0 == name }).count >= maxGrowth {
            // `func many() -> Parser<[Output]>` in `Parser<Output>`: each
            // instance has the method up to some depth.
            var kept: [FuncDecl] = []
            for f in methods {
                do {
                    _ = try signature(f, inst)
                } catch let e as CheckError {
                    if e.message.contains(tooDeep) {
                        continue
                    }
                }
                kept.append(f)
            }
            methods = kept
        }
        try registerMethods(inst, methods)
        if structs[inst]!.isClass && !hasDesignated(inst, structs[inst]!) && !structs[inst]!.inits.contains(where: { $0.labels.isEmpty }) {
            structs[inst]!.inits.append(implicitInit(inst))
        }
        try checkConformances(inst)
        instanceWork.append(InstanceWork(name: inst, fields: fields, methods: methods, types: params))
    }

    // What the aliases declared in the generic type `name` mean in its
    // instance `inst`, whose type arguments are in `typeParams`.
    mutating func instanceAliases(_ name: String, _ inst: String) throws {
        var left = genericAliases[name] ?? []
        while !left.isEmpty {
            // One can mention a later one.
            var waiting: [(String, TypeRef)] = []
            var first: Error? = nil
            for (member, type) in left {
                do {
                    let t = try resolve(type)
                    typeParams[member] = t
                    aliases["\(inst).\(member)"] = t
                } catch {
                    first = first ?? error
                    waiting.append((member, type))
                }
            }
            if waiting.count == left.count, let e = first {
                throw e
            }
            left = waiting
        }
    }

    // Finds out which protocols the instance `inst` of `name` conforms to,
    // and which of the declared `methods` it has.
    mutating func meetRequirements(_ inst: String, _ name: String, _ methods: [FuncDecl]) throws -> [FuncDecl] {
        conformances[inst] = try metConformances(inst, name)
        if synthesizedEq.contains(name) && conformances[inst]!.contains("Equatable") {
            synthesizedEq.append(inst)
        }
        let kept = try applicable(inst, methods, name)
        typeMembers[inst]!.methods = kept
        return kept
    }

    // Checks new instances' field defaults and queues their method bodies.
    mutating func finishInstances() throws {
        while !instanceWork.isEmpty {
            let w = instanceWork.removeFirst()
            let savedScopes = scopes
            scopes = [scopes[0]]
            let saved = (typeParams, selfType, staticCtx, ret)
            typeParams = w.types
            selfType = nil
            staticCtx = nil
            do {
                try fieldDefaults(w.name, w.fields)
            } catch {
                (typeParams, selfType, staticCtx, ret) = saved
                scopes = savedScopes
                throw error
            }
            (typeParams, selfType, staticCtx, ret) = saved
            scopes = savedScopes
            // (Of a library type, those are checked that the program's extensions
            // add.)
            let library = isLibraryType(w.name)
            if library && w.methods.allSatisfy({ $0.nameAt == noPlace }) {
                continue
            }
            let sigs = methodSigs(w.name, w.methods)
            for k in 0..<w.methods.count where !library || w.methods[k].nameAt != noPlace {
                let types = memberParams(w.methods[k], w.types)
                let body = PendingBody(decl: w.methods[k], sig: sigs[k], types: types, owner: w.name)
                if let key = opaqueMember(sigs[k].ret), opaqueMembers[key] != nil {
                    opaqueMembers[key]!.waiting = body
                    continue
                }
                if !waits(body) {
                    pending.append(body)
                }
            }
        }
    }

    // The instance a call `Name(args)` of generic struct `name` creates,
    // with type arguments from the expected type or from the arguments.
    mutating func inferGenericInit(_ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?) throws -> String {
        let told = toldArguments
        toldArguments = nil
        if let e = expected {
            let t = optionalInner(e) ?? e
            if let n = expectedInstance(name, e) {
                return n
            }
            for x in [e, t] {
                if let parts = genericParts(x), parts.0 == name {
                    try instantiateExtended(x)
                    return swiftTypeName(x)
                }
            }
        }
        guard let d = genericDecl(name) else {
            throw CheckError(message: "generic parameter could not be inferred in '\(name)'", at: calleePlace)
        }
        var suits: FuncDecl? = nil
        var args = args
        var inits: [FuncDecl] = []
        for hidden in [false, true] {
            for m in genericInits(d) {
                if access.allows(m.nameAt, access.level(m.nameAt), access.nameAt) != hidden {
                    inits.append(m)
                }
            }
        }
        for m in inits where suits == nil {
            var sig = Sig(name: "init", labels: methodLabels(m), params: [], ret: .void)
            sig.defaults = paramDefaults(m)
            sig.passing = paramPassing(m)
            noteDelaying(m.name, sig.passing)
            let (filled, filledLabels) = withDefaults([sig], args, labels)
            if filledLabels == sig.labels {
                suits = m
                args = filled
            }
        }
        guard let first = suits else {
            var params: [TypeRef?] = []
            for l in labels {
                // (No label: a trailing closure.)
                let f = d.body.fields.first {
                    if l.isEmpty, let t = $0.type, case .function = t.kind {
                        return !labels.contains($0.name)
                    }
                    return !l.isEmpty && ($0.name == l || $0.name == lazyPrefix + l)
                }
                params.append(f?.type)
            }
            toldArguments = told
            return try inferArguments(name, d.generics, [], params, [], args)
        }
        var made: [String] = []
        var failed: CheckError? = nil
        for m in inits where methodLabels(m) == methodLabels(first) {
            toldArguments = told
            do {
                let t = try inferArguments(name, d.generics, m.generics, m.params.map { Optional($0.type) }, m.requires, args)
                if !made.contains(t) {
                    made.append(t)
                }
            } catch let error as CheckError {
                failed = failed ?? error
            }
        }
        if made.count > 1 {
            throw CheckError(message: "choosing between initializers of '\(name)' is not supported here", at: calleePlace)
                .noted("write the type arguments, as in '\(name)<Int>(...)'")
        }
        if let error = failed, made.isEmpty {
            throw error
        }
        return made[0]
    }

    // The instance of the type `name`, with the type parameters `generics`,
    // for which a member (with its own `more`) whose parameters have the types
    // `paramTypes` takes `args`.
    mutating func inferArguments(
        _ name: String, _ generics: [GenericParam], _ more: [GenericParam], _ paramTypes: [TypeRef?], _ requires: [TypeRequirement],
        _ args: [Arg]
    ) throws -> String {
        let names = (generics + more).map { $0.name }
        var empty: Expr? = nil
        var bound: [String: Ty] = [:]
        if let (n, known) = toldArguments {
            if n == name {
                for (g, t) in zip(generics, known) {
                    bound[g.name] = t
                }
            }
            toldArguments = nil
        }
        // (Inside the type around it, its parameters are known.)
        if let (around, count) = genericAround(name), param(around) != nil {
            for g in generics[..<count] {
                bound[g.name] = param(g.name)
            }
        }
        // `typealias Pair = (T, T)` in the type says what a `Pair` argument tells about `T`.
        let aliases = genericAliases[name] ?? []
        // Closures come last: the others may say what they take.
        // (And numbers before them: `Pair(1, 2.5)` and `Pair(x, 1)`.)
        var order: [Int] = []
        var fractions: [Int] = []
        var numbers: [Int] = []
        var closures: [Int] = []
        for k in 0..<min(args.count, paramTypes.count) {
            if case .closure = args[k].value.kind {
                closures.append(k)
            } else if isLiteral(args[k].value) {
                if hasFraction(args[k].value) {
                    fractions.append(k)
                } else {
                    numbers.append(k)
                }
            } else {
                order.append(k)
            }
        }
        order += fractions
        order += numbers
        let plain = order.count
        order += closures
        for (i, k) in order.enumerated() {
            guard var pt = paramTypes[k] else {
                continue
            }
            if case .name(let n) = pt.kind, isLiteral(args[k].value), names.contains(n), let t = bound[n] {
                if takesLiteral(args[k].value, t) && !(isInteger(t) && hasFraction(args[k].value)) {
                    continue
                }
            }
            // An empty literal says nothing; what the others say types it.
            if isEmptyLiteral(args[k].value) {
                empty = empty ?? args[k].value
                continue
            }
            for _ in aliases {
                pt = replacedNames(pt, aliases)
            }
            if i == plain {
                toldByMembers(generics + more, names, &bound)
            }
            // `.left` for an `align: Align` has nothing to tell.
            if isImplicitMember(args[k].value) && !names.contains(where: { mentions(pt, $0) }) {
                continue
            }
            let hint = i >= plain ? closureHint(pt, bound, names) : nil
            nonescapingArg = hint != nil
            defer { nonescapingArg = false }
            let one = parameterStatic(args[k].value, pt, generics + more)
            // `max(x, .pi)`: what `x` is says what this is.
            if one == nil, isImplicitMember(args[k].value), case .name(let n) = pt.kind, names.contains(n) {
                continue
            }
            let t: Ty
            if case .generic(let family, let of) = pt.kind, isPathType(family), isKeyPath(args[k].value) {
                // `Lens(\.name)` where `Lens<Person, A>` is wanted.
                t = try keyPathType(args[k].value, partialType(of[0], bound, names), family)
            } else {
                t = try expr(one ?? args[k].value, hint)
            }
            do {
                try unify(pt, t, names, &bound)
            } catch let error as CheckError {
                throw error.within(args[k].value.at, end: args[k].value.end)
            }
        }
        toldByMembers(generics + more, names, &bound)
        // `extension Stack where Element == Int { init(upTo: Int) ... }`
        for r in requires where r.member.isEmpty && bound[r.name] == nil {
            if let written = r.same {
                let saved = typeParams
                typeParams = bound
                defer { typeParams = saved }
                do {
                    bound[r.name] = try resolve(written)
                } catch let u as Unsupported {
                    throw u
                } catch {
                }
            }
        }
        var types: [Ty] = []
        for g in generics {
            // `Result { 1 }`: nothing throws.
            if bound[g.name] == nil && paramTypes.contains(where: { $0.map { typeThrows($0, g.name) } ?? false }) {
                bound[g.name] = .named("Never")
            }
            guard let t = bound[g.name] else {
                if let e = empty {
                    throw CheckError(message: "empty collection literal requires an explicit type", at: e.at, end: e.end)
                }
                throw CheckError(message: "generic parameter '\(g.name)' could not be inferred", at: calleePlace)
                    .noted("write the type arguments, as in '\(name)<Int>(...)'")
            }
            types.append(t)
        }
        if !isGeneric(name) {
            let t = withArguments(name, types)
            try instantiateExtended(t)
            return swiftTypeName(t)
        }
        typeAt = calleePlace
        guard case .named(let inst) = try genericType(name, types) else {
            throw Unsupported(what: "this type")
        }
        return inst
    }

    // `init<S: Sequence>(_ s: S) where S.Element == Element`: what the
    // members of the known ones say about others.
    mutating func toldByMembers(_ generics: [GenericParam], _ names: [String], _ bound: inout [String: Ty]) {
        for g in generics {
            guard let base = bound[g.name] else {
                continue
            }
            for r in g.assocReqs {
                if let (tr, t) = toldType(r, base) {
                    // A type that differs is reported by the call.
                    var told = bound
                    do {
                        try unify(tr, t, names, &told)
                        bound = told
                    } catch {}
                }
            }
        }
    }

    // The signatures of a type's methods, in declaration order.
    func methodSigs(_ name: String, _ methods: [FuncDecl]) -> [Sig] {
        let info = structs[name]!
        var out: [Sig] = []
        var inits = 0
        var normal = 0
        var getters = 0
        var setters = 0
        var staticMethods = 0
        var staticGetters = 0
        for m in methods {
            switch m.kind {
            case "static":
                out.append(info.staticMethods[staticMethods])
                staticMethods += 1
            case "staticGetter":
                out.append(info.staticGetters[staticGetters])
                staticGetters += 1
            case "deinit":
                out.append(Sig(name: "deinit", labels: [], params: [], ret: .void))
            case "init":
                out.append(info.inits[inits])
                inits += 1
            case "getter":
                out.append(info.getters[getters])
                getters += 1
            case "setter":
                out.append(info.setters[setters])
                setters += 1
            default:
                out.append(info.methods[normal])
                normal += 1
            }
        }
        return out
    }

    // Whether `f` is declared `rethrows` for the sequence that it is a method
    // of, not for a function that it takes.
    func asksTheSequence(_ f: FuncDecl) -> Bool {
        if let t = f.throwsType, case .name("rethrows") = t.kind {
            return !takesThrowingFunction(f)
        }
        return false
    }

    mutating func registerMethods(_ name: String, _ methods: [FuncDecl]) throws {
        var info = structs[name]!
        var hasDeinit = false
        for m in methods {
            if m.kind == "deinit" && (info.isClass || info.noncopyable) {
                if hasDeinit {
                    throw CheckError(message: "invalid redeclaration of 'deinit()'", at: m.nameAt)
                }
                hasDeinit = true
                _ = keep(m, Sig(name: "deinit", labels: [], params: [], ret: .void), name)
                continue
            }
            if !["normal", "init", "getter", "setter", "static", "staticGetter"].contains(m.kind) {
                throw Unsupported(what: "this method")
            }
            if m.name.hasPrefix("~") && m.name != "~=" {
                throw Unsupported(what: "operators")
            }
            var m = m
            m.isMutating = m.isMutating && !(info.isClass && isNamed(m.name, subscriptSetter))
            if asksTheSequence(m) {
                // (`sequenceThrows` looks at those so far.)
                structs[name]!.methods = info.methods
            }
            var declared = try signature(m, name)
            declared.decl = m.nameAt
            declared.owner = name
            declared.kind = m.kind
            var sig = keep(m, declared, name)
            if m.kind == "static" || m.kind == "staticGetter" {
                let existing = m.kind == "static" ? info.staticMethods : info.staticGetters
                let repeated = isRepeated(existing, m, sig)
                for s in existing where s.name == m.name && s.labels == sig.labels && !repeated {
                    if m.kind == "staticGetter" || (sameTypes(s.params, sig.params) && same(s.ret, sig.ret)) {
                        throw CheckError(
                            message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: m.nameAt)
                    }
                }
                if m.kind == "static" {
                    info.staticMethods.append(sig)
                } else {
                    info.staticGetters.append(sig)
                }
                continue
            }
            if m.kind == "getter" || m.kind == "setter" {
                // A setter changes `self` in a struct or enum, not in a class.
                sig.isMutating = m.kind == "setter" && m.isMutating && !info.isClass
                let existing = m.kind == "getter" ? info.getters : info.setters
                for s in existing where s.name == m.name && s.labels == sig.labels {
                    // Subscripts can be overloaded by parameter type.
                    if !isNamed(m.name, "subscript") || sameTypes(s.params, sig.params) {
                        throw CheckError(
                            message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: m.nameAt)
                    }
                }
                if m.kind == "getter" {
                    if let f = fieldNamed(info, m.name), !f.observed {
                        throw CheckError(message: "invalid redeclaration of '\(m.name)'", at: m.nameAt)
                    }
                    info.getters.append(sig)
                } else {
                    info.setters.append(sig)
                }
                continue
            }
            let repeated = isRepeated(m.kind == "init" ? info.inits : info.methods, m, sig)
            for s in info.methods + info.inits where s.name == m.name && s.labels == sig.labels && !repeated {
                if sameTypes(s.params, sig.params) && same(s.ret, sig.ret) {
                    throw CheckError(
                        message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: m.nameAt)
                }
            }
            if m.kind == "init" {
                info.inits.append(sig)
            } else {
                info.methods.append(sig)
            }
        }
        structs[name] = info
    }

    // Keeps the body of the function `f`, a member of type `owner` if it has
    // one, under a symbol that no other function has: the result is `sig`
    // with it.
    mutating func keep(_ f: FuncDecl, _ sig: Sig, _ owner: String?) -> Sig {
        // (Without the bodies, symbols only say what is used.)
        if !keepBodies && unneeded.instances[owner ?? ""] == nil {
            return sig
        }
        var symbol = f.kind == "normal" ? "" : f.kind + " "
        if let o = owner {
            symbol = o + "." + symbol
        }
        symbol += "\(f.name)(\(labelsText(sig.labels)))"
        if !sig.params.isEmpty {
            symbol += "(\(sig.params.map { display($0) }.joined(separator: ", ")))"
        }
        if !f.generics.isEmpty {
            symbol += "<\(f.generics.map { display(typeParams[$0.name] ?? .unknown) }.joined(separator: ", "))>"
        }
        // (One that differs in its result or in what its parameters conform to.)
        if let other = bodies[symbol], other.decl.nameAt != f.nameAt, f.nameAt != noPlace {
            symbol += "#\(f.nameAt)"
        }
        // (All of the library's code has one place.)
        if let other = bodies[symbol], f.nameAt == noPlace, f.params.count == other.decl.params.count {
            for k in 0..<f.params.count where f.params[k].isInout && !other.decl.params[k].isInout {
                symbol += "#inout"
            }
            let needs = f.generics.map { $0.constraints }
            if needs != other.decl.generics.map({ $0.constraints }) {
                symbol += "#" + needs.map { $0.joined(separator: "&") }.joined(separator: ",")
            }
        }
        var kept = sig
        kept.symbol = symbol
        if !keepBodies {
            return kept
        }
        bodies[symbol] = PendingBody(decl: f, sig: kept, types: typeParams, owner: owner)
        return kept
    }

    // Pass 3 for one type: the bodies of its members.
    mutating func methodBodies(_ name: String, _ methods: [FuncDecl]) throws {
        let info = structs[name]!
        var inits = 0
        var normal = 0
        var getters = 0
        var setters = 0
        var staticMethods = 0
        var staticGetters = 0
        // (Those it inherits come after its own.)
        for s in info.inits.dropFirst(methods.filter { $0.kind == "init" }.count) where info.superclass != nil {
            try checkSuperMember("init", s.decl, typePlaces[name])
        }
        for m in methods {
            switch m.kind {
            case "static":
                try funcBody(m, info.staticMethods[staticMethods], name)
                staticMethods += 1
            case "staticGetter":
                try funcBody(m, info.staticGetters[staticGetters], name)
                staticGetters += 1
            case "deinit":
                try funcBody(m, Sig(name: "deinit", labels: [], params: [], ret: .void), name)
            case "init":
                try funcBody(m, info.inits[inits], name)
                inits += 1
            case "getter":
                try funcBody(m, info.getters[getters], name)
                getters += 1
            case "setter":
                try funcBody(m, info.setters[setters], name)
                setters += 1
            default:
                try funcBody(m, info.methods[normal], name)
                normal += 1
            }
        }
    }

    // A computed property of type `s` (its getter), if any.
    // For `base.name`, none if that is the stored property itself.
    func getterNamed(_ s: String, _ name: String, on base: Expr? = nil) -> Sig? {
        if let b = base, isDirect(b, s, name) {
            return nil
        }
        if isNamed(name, "subscript") {
            return nil
        }
        for g in structs[s]!.getters where g.name == name {
            return g
        }
        return nil
    }

    // Whether `base.name` is the stored property itself, though it has
    // observers.
    func isDirect(_ base: Expr, _ s: String, _ name: String) -> Bool {
        if direct.isEmpty || !isSelf(base) || !closureBases.isEmpty || selfType != s || direct != "*" && direct != name {
            return false
        }
        let info = structs[s]!
        return info.fields[info.ownStart...].contains { $0.observed && $0.name == name }
    }

    // The property with observers that `f`, a member, uses directly ("*" for
    // all of them).
    func directIn(_ f: FuncDecl) -> String {
        switch f.kind {
        case "init", "deinit":
            return "*"
        case "getter", "setter":
            return f.name
        case "normal":
            for word in ["$willSet_", "$didSet_"] where f.name.hasPrefix(word) {
                return String(f.name.dropFirst(word.count))
            }
            return ""
        default:
            return ""
        }
    }

    func hasSubscript(_ s: String) -> Bool {
        for g in structs[s]!.getters where isNamed(g.name, "subscript") {
            return true
        }
        return false
    }

    // The arguments of a user subscript `x[i]`, `g[a, b]` or `m[row: r]`.
    func subscriptArgs(_ index: Expr) -> [Arg] {
        if case .tuple(let labels, let elems) = index.kind {
            var args: [Arg] = []
            for k in 0..<elems.count {
                args.append(Arg(label: labels[k], value: elems[k]))
            }
            return args
        }
        return [Arg(label: "", value: index)]
    }

    // `x[i]` of a type with a subscript: a call of the subscript's getter.
    mutating func userSubscript(_ n: String, _ index: Expr) throws -> Sig {
        let args = subscriptArgs(index)
        var labels: [String] = []
        for a in args {
            labels.append(a.label)
        }
        let getters = structs[n]!.getters
        let place = access.at
        let name = memberName(n, false, "subscript", labels, place)
        for first in getters where first.name == name && first.labels == labels {
            let sig = try overload(getters, first, args)
            access.place.nameAt = place
            access.place.nameEnd = access.place.end
            try checkArgs(args, sig)
            // Not a call that is written as one.
            lastSubscript = lastCall
            lastCall = nil
            return sig
        }
        var shown = ""
        for l in labels {
            shown += (l.isEmpty ? "_" : l) + ":"
        }
        throw CheckError(message: "no subscript of '\(n)' accepts the argument labels '(\(shown))'")
    }

    // Whether `setter` of the type `s` leaves the value it is called on alone:
    // that of a class, or a `nonmutating` one.
    func setsElsewhere(_ s: String, _ setter: Sig) -> Bool {
        return structs[s]!.isClass || (!setter.isMutating && setter.kind == "setter" && !structs[s]!.noncopyable)
    }

    // Whether the property `name` of the value type `s` has a `nonmutating`
    // setter.
    func setsValueElsewhere(_ s: String, _ name: String) -> Bool {
        return structs[s]!.setters.contains { $0.name == name && !$0.isMutating }
    }

    func hasSetter(_ s: String, _ name: String) -> Bool {
        for g in structs[s]!.setters where g.name == name {
            return true
        }
        return false
    }

    // Checks `weak` and `unowned` stored properties.
    func ownership(_ word: String, _ ty: Ty) throws {
        // Noncopyable structs count as classes here, as they do in the
        // Rust checker (which reports them later).
        if word == "weak", let inner = optionalInner(ty),
            isClass(inner) || isNoncopyableStruct(inner) || holdsObjects(inner)
        {
            return
        }
        if word == "unowned" && (isClass(ty) || isNoncopyableStruct(ty)) {
            return
        }
        if word == "weak" && (isClass(ty) || isNoncopyableStruct(ty)) {
            throw CheckError(message: "'weak' variable should have optional type '\(display(ty))?'")
        }
        throw CheckError(message: "'\(word)' may only be applied to class types, not '\(display(ty))'")
    }

    func isClass(_ t: Ty) -> Bool {
        switch t {
        case .named(let n):
            return structs[n]?.isClass ?? false
        default:
            return false
        }
    }

    // Whether class `a` is `b` or inherits from it.
    // Whether the member `m` of the class `name` may override one of the type
    // `b` with its type `a`: a subclass.
    func isNarrower(_ name: String, _ m: FuncDecl, _ a: Ty, _ b: Ty) -> Bool {
        guard case .named(let x) = a, case .named(let y) = b, structs[x]!.isClass, structs[y]!.isClass else {
            return false
        }
        return isSubclass(x, y) && (m.kind != "getter" || !hasSetter(name, m.name))
    }

    // Which of `others`, the members of a superclass or subclass, `sig`
    // overrides or is overridden by.
    func counterpart(_ sig: Sig, _ others: [Sig]) -> Sig? {
        let property = ["getter", "setter", "staticGetter"].contains(sig.kind) && !isNamed(sig.name, "subscript")
        var found: Sig? = nil
        var rank = 0
        for s in others where s.name == sig.name && s.labels == sig.labels {
            // (There is one property with a name.)
            if property || (s.decl == sig.decl && sig.decl != noPlace) {
                return s
            }
            if !sameTypes(s.params, sig.params) {
                continue
            }
            if rank < 2 && same(s.ret, sig.ret) {
                found = s
                rank = 2
            } else if rank < 1, case .named(let a) = s.ret, case .named(let b) = sig.ret,
                isSubclass(a, b) || isSubclass(b, a)
            {
                found = s
                rank = 1
            }
        }
        return found
    }

    func isSubclass(_ a: String, _ b: String) -> Bool {
        var c: String? = a
        while let x = c {
            if x == b {
                return true
            }
            c = structs[x]?.superclass
        }
        return false
    }

    // `B` to `A` or `B?` to `A?`, where class `B` inherits from `A`.
    func upcastable(_ have: Ty, _ want: Ty) -> Bool {
        switch have {
        case .named(let a):
            if case .named(let b) = want {
                return a != b && (structs[a]?.isClass ?? false) && (structs[b]?.isClass ?? false) && isSubclass(a, b)
            }
            return false
        case .optional(let h):
            if let w = optionalInner(want), case .named = h, case .named = w {
                return upcastable(h, w)
            }
            return false
        default:
            return false
        }
    }

    // Pass 1c'': each subclass checks its overrides against its superclass,
    // then inherits the members it does not override. A class without an
    // initializer gets `init()`, or its superclass's initializers.
    mutating func inherit(_ file: File) throws {
        for name in classOrder {
            var decl: TypeDecl? = nil
            for item in file.items {
                switch item {
                case .typeDecl(let d) where d.name == name:
                    decl = d
                default:
                    break
                }
            }
            let parent = structs[name]!.superclass
            var info = structs[name]!
            try checkGenericOverrides(name)
            for m in decl!.body.methods where m.kind != "deinit" {
                var sig = try signature(m, name)
                sig.decl = m.nameAt
                sig.kind = m.kind
                var psig: Sig? = nil
                let property = m.kind == "getter" || m.kind == "setter"
                if let p = parent {
                    let pinfo = structs[p]!
                    var candidates = m.kind == "init" ? pinfo.inits : pinfo.methods
                    if m.kind == "getter" {
                        candidates = pinfo.getters
                    } else if m.kind == "setter" {
                        candidates = pinfo.setters
                    } else if m.kind == "static" {
                        candidates = pinfo.staticMethods
                    } else if m.kind == "staticGetter" {
                        candidates = pinfo.staticGetters
                    }
                    psig = counterpart(sig, candidates)
                    // (Others are overloads.)
                    if psig == nil && (m.isOverride || m.kind == "init") {
                        let named = candidates.filter { $0.name == sig.name && $0.labels == sig.labels }
                        psig = named.first { sameTypes($0.params, sig.params) } ?? named.first
                    }
                    if psig != nil && m.kind == "init" && !isCopied(name, m.nameAt) {
                        for all in [candidates, info.inits]
                        where all.filter({ $0.name == sig.name && $0.labels == sig.labels }).count > 1 {
                            throw CheckError(
                                message: "overriding an initializer that is overloaded by parameter type is not supported yet",
                                at: m.nameAt)
                        }
                    }
                }
                // A member of another module's class that this one cannot see
                // is not there to override.
                // Those marked `convenience` are replaced, not overridden.
                if let ps = psig, m.kind == "init", isConvenience(ps.decl) {
                    psig = nil
                }
                if let ps = psig, m.isOverride, m.kind != "init" {
                    if !access.seesParent(ps.decl, m.nameAt) {
                        psig = nil
                    } else if !access.canOverride(ps.decl, m.nameAt) {
                        throw CheckError(
                            message:
                            "overriding non-open \(property ? "property" : "instance method") outside of its defining module", at: m.nameAt
                        )
                            .noted("declare '\(m.name)' as 'open' in the superclass to allow it")
                    }
                }
                if isCopied(name, m.nameAt) {
                    continue
                }
                if let ps = psig {
                    // Each class has its own function for an `init?`.
                    if isNamed(m.name, failableName) {
                        continue
                    }
                    if isStaticKind(m.kind) && facts.ofClass[ps.decl] == nil {
                        throw CheckError(message: "cannot override static method '\(m.name)'", at: m.nameAt)
                    }
                    // Overriding a `required` initializer is said with
                    // `required`.
                    let isRequired = m.kind == "init" && requiredPlaces[m.nameAt] != nil
                        && requiredInits[requiredKey(ps.decl, ps.labels)] != nil
                    if !m.isOverride && !isRequired {
                        throw CheckError(message: "overriding declaration requires an 'override' keyword", at: m.nameAt)
                    }
                    if m.kind == "init", isFailable(name, sig.labels), !isFailable(info.superclass!, sig.labels) {
                        throw CheckError(
                            message: "failable initializer '\(sig.shown)' cannot override a non-failable initializer", at: m.nameAt)
                    }
                    if m.kind != "init"
                        && (!sameTypes(sig.params, ps.params)
                            || !same(sig.ret, ps.ret) && !isNarrower(name, m, sig.ret, ps.ret))
                    {
                        if property {
                            throw CheckError(
                                message:
                                "property '\(m.name)' with type '\(display(sig.ret))' cannot override a property with type '\(display(ps.ret))'", at: m.nameAt
                            )
                        }
                        throw CheckError(
                            message: "method does not override any method from its superclass", at: m.nameAt)
                            .noted("the superclass declares '\(ps.shown)' with different types")
                    }
                    if m.kind == "normal" {
                        var mismatch = ""
                        if sig.throwsType != nil && ps.throwsType == nil {
                            mismatch = "cannot override non-throwing instance method with throwing instance method"
                        } else if sig.isAsync && !ps.isAsync {
                            mismatch = "cannot override non-async instance method with async instance method"
                        } else if sig.escaping != ps.escaping || sig.inouts != ps.inouts {
                            mismatch = "method does not override any method from its superclass"
                        }
                        if !mismatch.isEmpty {
                            throw CheckError(message: mismatch, at: m.nameAt)
                        }
                    }
                    if m.kind == "getter", !isNamed(m.name, "subscript"),
                        structs[parent!]!.setters.contains(where: { $0.name == sig.name }),
                        !decl!.body.methods.contains(where: { $0.kind == "setter" && $0.name == m.name }) {
                        throw CheckError(
                            message: "cannot override mutable property with read-only property '\(m.name)'", at: m.nameAt)
                    }
                    if m.kind != "init" {
                        if facts.returnsSelf[ps.decl] != nil && facts.returnsSelf[m.nameAt] == nil && isOpenClass(name) {
                            throw CheckError(
                                message: "cannot override a Self return type with a non-Self return type", at: m.nameAt)
                        }
                        if facts.finals[ps.decl] != nil {
                            let what = property ? "property" : "instance method"
                            throw CheckError(message: "\(what) overrides a 'final' \(what)", at: m.nameAt)
                        }
                        try access.checkOverride(property ? "property" : "instance method", ps.decl, m.nameAt)
                    }
                } else if m.isOverride {
                    if property {
                        throw CheckError(
                            message: "property does not override any property from its superclass", at: m.nameAt)
                    }
                    if m.kind == "init" {
                        throw CheckError(
                            message: "initializer does not override a designated initializer from its superclass", at: m.nameAt)
                    }
                    throw CheckError(message: "method does not override any method from its superclass", at: m.nameAt)
                }
            }
            if let p = parent {
                let above = structs[p]!
                let own = info
                info.methods += above.methods.filter { counterpart($0, own.methods) == nil }
                info.getters += above.getters.filter { counterpart($0, own.getters) == nil }
                info.setters += above.setters.filter { counterpart($0, own.setters) == nil }
                info.staticMethods += above.staticMethods.filter {
                    !isNamed($0.name, failableName) && counterpart($0, own.staticMethods) == nil
                }
                info.staticGetters += above.staticGetters.filter { counterpart($0, own.staticGetters) == nil }
                if !hasDesignated(name, info) {
                    let own = info.inits.map { $0.labels }
                    for s in inheritedInits(name, p) where !own.contains(s.labels) {
                        info.inits.append(s)
                    }
                }
            } else if !hasDesignated(name, info) && !info.inits.contains(where: { $0.labels.isEmpty }) {
                info.inits.append(implicitInit(name))
            }
            structs[name] = info
        }
    }

    func noteNever(_ s: Sig) {
        if case .named("Never") = s.ret {
            never.names[s.name] = true
        }
    }

    // What `requiredInits` calls the initializer at `at` (if not written,
    // where the class is named).
    func requiredKey(_ at: Int, _ labels: [String]) -> String {
        return "\(at) \(labels.joined(separator: ":"))"
    }

    // Notes which initializers of the class `d` its subclasses must have,
    // too, and checks that it has those which its superclass wants. `all`:
    // the initializers of the classes before, by where they are, and their
    // labels.
    mutating func requiredInitializers(_ d: TypeDecl, _ all: inout [String: [(Int, [String])]]) throws {
        var own: [(Int, [String])] = []
        for m in d.body.methods where m.kind == "init" {
            own.append((m.nameAt, paramLabels(m)))
        }
        let parent = structs[d.name]!.superclass
        if !own.contains(where: { !isConvenience($0.0) }) {
            // The compiler gives it its superclass's, or `init()`.
            var given: [(Int, [String])] = [(d.nameAt, [])]
            if let p = parent {
                given = all[p]!.filter { !isConvenience($0.0) }.map { (d.nameAt, $0.1) }
            }
            for (at, labels) in given where !own.contains(where: { $0.1 == labels }) {
                own.append((at, labels))
            }
        }
        all[d.name] = own
        for (at, labels) in own where requiredPlaces[at] != nil {
            requiredInits[requiredKey(at, labels)] = true
        }
        guard let p = parent else {
            return
        }
        for (at, labels) in all[p]! where requiredInits[requiredKey(at, labels)] != nil {
            guard let mine = own.first(where: { $0.1 == labels })?.0 else {
                throw CheckError(
                    message:
                    "'required' initializer 'init(\(labelsText(labels)))' must be provided by subclass of '\(p)'",
                    at: d.nameAt)
            }
            if mine != d.nameAt && requiredPlaces[mine] == nil {
                throw CheckError(
                    message: "'required' modifier must be present on all overrides of a required initializer", at: mine)
            }
            requiredInits[requiredKey(mine, labels)] = true
        }
    }

    // The `init()` that class `name` gets from the compiler.
    func implicitInit(_ name: String) -> Sig {
        var sig = Sig(name: "init", labels: [], params: [], ret: .named(name))
        sig.kind = "init"
        sig.decl = typePlaces[name] ?? noPlace
        sig.owner = name
        return sig
    }

    // The initializers that class `name` inherits from `parent`: those it
    // can call, which are no more visible than it is.
    func inheritedInits(_ name: String, _ parent: String) -> [Sig] {
        if !access.checks {
            return structs[parent]!.inits.filter { !isConvenience($0.decl) }
        }
        let place = typePlaces[name] ?? noPlace
        var out: [Sig] = []
        for s in structs[parent]!.inits where !isConvenience(s.decl) {
            let level = access.initLevel(s.decl, s.labels, typePlaces[parent] ?? noPlace)
            if access.allows(s.decl, level, place) {
                access.implicitInits[access.initKey(place, s.labels)] = lower(access.level(place), level)
                var sig = s
                sig.decl = place
                sig.owner = name
                out.append(sig)
            }
        }
        return out
    }

    // `cands` without those that cannot be used here, unless none can.
    func usable(_ cands: [Sig]) -> [Sig] {
        if !access.checks {
            return cands
        }
        let out = cands.filter { hiddenMember($0, access.nameAt) == nil }
        return out.isEmpty ? cands : out
    }

    // `withDefaults` for members: one that cannot be used here counts only
    // if no other does.
    func withMemberDefaults(_ cands: [Sig], _ args: [Arg], _ labels: [String]) -> ([Arg], [String]) {
        if !access.checks {
            return withDefaults(cands, args, labels)
        }
        let seen = cands.filter { hiddenMember($0, access.nameAt) == nil }
        if seen.count == cands.count || cands.contains(where: { $0.labels == labels && asWritten($0.passing) }) {
            return withDefaults(seen, args, labels)
        }
        let first = withDefaults(seen, args, labels)
        if seen.contains(where: { $0.labels == first.1 }) {
            return first
        }
        return withDefaults(cands, args, labels)
    }

    // A struct may not contain itself, except through an array.
    func checkContainment() throws {
        var state: [String: Int] = [:]
        for s in structOrder where !structs[s]!.isClass && !isNoncopyableStruct(.named(s)) {
            try visit(s, &state)
        }
    }

    func visit(_ s: String, _ state: inout [String: Int]) throws {
        let st = state[s] ?? 0
        if st == 2 {
            return
        }
        let info = structs[s]!
        if st == 1 {
            if info.isEnum {
                throw CheckError(
                    message: "recursive enum '\(s)' is not marked 'indirect'", at: typePlaces[s] ?? noPlace)
            }
            throw CheckError(
                message: "value type '\(s)' cannot have a stored property that recursively contains it",
                at: typePlaces[s] ?? noPlace)
        }
        state[s] = 1
        var stack: [Ty] = []
        for f in info.fields {
            if let t = f.ty {
                stack.append(t)
            }
        }
        for c in info.cases where !c.indirect {
            stack += c.payload
        }
        while !stack.isEmpty {
            let t = stack.removeLast()
            switch t {
            case .named(let inner):
                // A class property holds a reference.
                if !structs[inner]!.isClass && !isNoncopyableStruct(t) {
                    try visit(inner, &state)
                }
            case .optional(let inner):
                stack.append(inner)
            case .tuple(_, let ts):
                stack += ts
            default:
                break
            }
        }
        state[s] = 2
    }

    mutating func funcBody(_ f: FuncDecl, _ sig: Sig, _ owner: String?) throws {
        if f.externC != nil {
            return // a C function: no body
        }
        let around = (current, function)
        current = f.nameAt
        function = functionName(f)
        defer { (current, function) = around }
        // A subclass initializer must call `super.init`; Swift calls a
        // superclass `init()` implicitly at the end, if that is its only one.
        if f.kind == "init", let o = owner {
            try checkDelegation(f, structs[o]!, o)
        }
        if f.kind == "init", let o = owner, let p = structs[o]!.superclass, !callsSuperInit(f.body), !isConvenience(f.nameAt) {
            var implicit = false
            let inits = structs[p]!.inits.filter { !isConvenience($0.decl) }
            for s in inits where s.labels.isEmpty && inits.count == 1 {
                implicit = true
                if s.isAsync {
                    throw CheckError(
                        message:
                        "missing call to superclass's initializer; 'super.init' is 'async' and requires an explicit call",
                        at: f.nameAt)
                }
                if s.throwsType != nil && (sig.throwsType == nil || sig.isRethrows) {
                    throw CheckError(
                        message:
                        "missing call to superclass's initializer; 'super.init' is a throwing initializer and requires either an explicit call or that this initializer is also marked as 'throws'",
                        at: f.nameAt)
                }
            }
            if !implicit {
                throw CheckError(
                    message: "'super.init' isn't called on all paths before returning from initializer", at: f.nameAt)
            }
        }
        var missing: [String] = []
        let outside = starting
        starting = Starting()
        if f.kind == "init", let o = owner {
            let found = try followInit(f, o)
            missing = found.0
            starting.unsetAt = found.2
        }
        starting.outerClosures = closureBases.count
        let saved = scopes
        let isLocal = localFunction
        localFunction = false
        let savedDirect = direct
        direct = isLocal || owner == nil ? "" : directIn(f)
        defer { direct = savedDirect }
        if isLocal {
            scopes.append([:])
        } else {
            scopes = [scopes[0], [:]]
        }
        // Default values are checked here once; each call that uses one
        // gets its own copy.
        for k in 0..<f.params.count {
            if let d = f.params[k].defaultValue {
                asyncCtx.append(false)
                defer { asyncCtx.removeLast() }
                try exprOf(d, sig.params[k])
            }
        }
        for k in 0..<f.params.count {
            try declare(f.params[k].name, sig.params[k], f.params[k].isInout || f.params[k].convention == "consuming",
                f.params[k].at, end: f.params[k].end)
            implicitVariable(f.params[k].name, f.params[k].type)
            if f.params[k].isInout {
                scopes[scopes.count - 1][f.params[k].name]!.isInout = true
            } else if case .function = f.params[k].type.kind, !f.params[k].escaping, f.kind != "setter" {
                scopes[scopes.count - 1][f.params[k].name]!.isLent = f.params[k].at != noPlace
            }
        }
        let isInit = f.kind == "init"
        ret = isInit ? Ty.void : sig.ret
        var body = f.body
        // A single-expression body returns its value implicitly.
        switch sig.ret {
        case .void:
            break
        default:
            if !isInit && body.count == 1 {
                switch body[0].kind {
                case .expr(let e) where !neverReturns(e):
                    body = [.returnStmt(e)]
                default:
                    body = returningBranches(body)
                }
            }
        }
        let isStatic = f.kind == "static" || f.kind == "staticGetter"
        if !isLocal {
            selfType = isStatic ? nil : owner
            staticCtx = isStatic ? owner : staticOf(owner)
            // A consuming method owns `self`.
            selfMutating = sig.isMutating || (f.consuming && owner != nil && structs[owner!]!.noncopyable)
        }
        inInit = isInit
        delegates = delegatesIn(f)
        standsForInit = isNamed(f.name, failableName)
        failable = isInit && (isFailable(owner!, sig) || isFailable(owner!, f))
        let savedThrows = (throwCtx, tryDepth)
        throwCtx = [ThrowCtx(kind: "func", ty: sig.throwsType)]
        let savedRethrowing = rethrowing
        rethrowing = sig.isRethrows && access.isUser(f.nameAt)
        defer { rethrowing = savedRethrowing }
        tryDepth = 0
        let savedAwait = awaitDepth
        awaitDepth = 0
        asyncCtx.append(sig.isAsync)
        nonisolatedCtx = sig.nonisolated
        defer { nonisolatedCtx = false }
        try block(body)
        nonisolatedCtx = false
        asyncCtx.removeLast()
        awaitDepth = savedAwait
        (throwCtx, tryDepth) = savedThrows
        selfType = nil
        staticCtx = nil
        selfMutating = false
        inInit = false
        standsForInit = false
        failable = true
        starting = outside
        ret = nil
        scopes = saved
        if isInit, let o = owner {
            if builtinSelf(o) != nil && never.leavesSelfUnset(f.body) {
                throw CheckError(
                    message: "'self.init' isn't called on all paths before returning from initializer", at: f.nameAt)
            }
            if !missing.isEmpty {
                throw CheckError(
                    message: "return from initializer without initializing all stored properties", at: f.nameAt)
                    .noted(all: structs[o]!.isEnum
                        ? ["assign 'self' to a case"] : missing.map { "'self.\($0)' not initialized" })
            }
            return
        }
        switch sig.ret {
        case .void:
            return
        default:
            // (`inferResult` reports an opaque result that nothing is
            // returned for.)
            if !isOpaqueUnknown(sig.ret) && !never.blockReturns(body) {
                let what = owner == nil ? "global function" : "instance method"
                throw CheckError(
                    message: "missing return in \(what) expected to return '\(display(sig.ret))'",
                    at: endingValue(body, sig.ret)?.at ?? f.endAt, end: endingValue(body, sig.ret)?.end ?? noPlace)
            }
        }
    }

    // Whether `e`, which is not checked yet, calls what does not return.
    func neverReturns(_ e: Expr) -> Bool {
        guard case .call(let callee, _) = e.kind else {
            return false
        }
        switch callee {
        case .name(let n), .method(_, let n):
            return n == "fatalError" || never.names[n] != nil
        default:
            return false
        }
    }

    // ---- statements ------------------------------------------------------

    // The type of the `if` or `switch` expression `s`, which all its branches
    // with a value have; `known` is that of the ones before it.
    mutating func branchType(_ s: Stmt, _ known: Ty? = nil) throws -> Ty? {
        scopes.append([:])
        defer { scopes.removeLast() }
        switch s.kind {
        case .expr(let e) where !neverReturns(e):
            let t = asValue(try expr(e, nil))
            if case .null = t {
                throw CheckError(message: "'nil' requires a contextual type", at: e.at, end: e.end)
            }
            if let first = known, !same(first, t) {
                throw CheckError(
                    message: "branches have mismatching types '\(display(first))' and '\(display(t))'", at: e.at, end: e.end)
            }
            return t
        case .ifStmt(let cs, let then, let els):
            scopes.append([:])
            defer { scopes.removeLast() }
            try conds(cs)
            let t = try branchType(then[0], known)
            scopes[scopes.count - 1] = [:]
            return try branchType((els ?? then)[0], t)
        case .switchStmt(let subject, let cases):
            let st = try value(subject, nil)
            var found = known
            for c in cases {
                scopes.append([:])
                defer { scopes.removeLast() }
                if !c.patterns.isEmpty {
                    try pattern(c.patterns[0], st)
                }
                found = try branchType(c.body[0], found)
            }
            return found
        default:
            return known
        }
    }

    // The type of the variable `name` that a result builder has, to which `s`
    // gives its values: that of the first.
    func builtType(_ name: String, _ s: Stmt) throws -> Ty {
        var trial = self
        trial.builtVariable = name
        do {
            try trial.stmt(s)
        } catch let found as BuiltType {
            return found.type
        }
        throw CheckError(message: "a variable without any value is not supported", at: s.at, end: s.end)
    }

    // A branch of an `if` or `switch` expression whose call never returns has
    // no value: only the call is left of the statement `s` that uses it.
    func withoutValue(_ s: Stmt) -> Stmt {
        switch s.kind {
        case .assign(_, _, let e) where e.at == s.at && e.end == s.end && neverReturns(e):
            return Stmt.expr(e).placed(like: s)
        case .returnStmt(let value):
            if let e = value, e.at == s.at, e.end == s.end, neverReturns(e) {
                return Stmt.expr(e).placed(like: s)
            }
        case .switchStmt, .repeatWhile:
            return withThrowingGuards(s)
        default:
            break
        }
        return s
    }

    mutating func block(_ stmts: [Stmt]) throws {
        scopes.append([:])
        for s in stmts {
            try stmt(s)
        }
        scopes.removeLast()
    }

    // `(a, b) = (b, a)`: evaluate the value, then assign each element.
    mutating func assignEach(_ targets: [Expr], _ value: Expr) throws {
        counter += 1
        let tmp = "tuple \(counter)"
        scopes.append([:])
        defer { scopes.removeLast() }
        let t = try expr(value, nil)
        if case .null = t {
            throw CheckError(message: "'nil' requires a contextual type", at: value.at, end: value.end)
        }
        try declare(tmp, t, false)
        for k in 0..<targets.count {
            try assign(targets[k], "=", Expr.field(.name(tmp), k))
        }
    }

    // The value that `body`, just checked, ends in, if it is a `t`: a `return` was likely forgotten there.
    func endingValue(_ body: [Stmt], _ t: Ty) -> Expr? {
        if let s = body.last, case .expr(let e) = s.kind, same(lastValue, t) {
            return e
        }
        return nil
    }

    mutating func stmt(_ s: Stmt) throws {
        let outer = starting.unset
        if !starting.unsetAt.isEmpty, let u = starting.unsetAt[s.at] {
            starting.unset = u
        }
        // `try bank[1].name = "x"` covers getters on the way, too.
        let (tries, awaits) = coveredBy(s)
        tryDepth += tries
        awaitDepth += awaits
        defer {
            starting.unset = outer
            tryDepth -= tries
            awaitDepth -= awaits
        }
        do {
            try checkStmt(s)
            if safety != nil {
                noteSafety(s)
            }
        } catch let error as CheckError {
            throw error.within(s.at, end: s.end)
        }
    }

    mutating func checkStmt(_ s0: Stmt) throws {
        let s = withoutValue(s0)
        switch s.kind {
        // (A type of any kind that is written there makes it one of another.)
        case .varDecl(_, _, nil, let e?), .expr(let e), .forEach(_, _, let e, _):
            noteAlone(e)
        default:
            break
        }
        switch s.kind {
        case .varDecl(let mutable, let name, let ty, let initial):
            if let e = initial, !userTask, case .asyncLet(let value) = e.kind {
                try asyncLet(name, ty, value, placeAt(s.namesAt, 0))
                break
            }
            var annotated: Ty? = nil
            var value = initial
            var declared = ty
            if let e = initial, let t = ty {
                let (whole, own) = try bindUnbound(t, e)
                (declared, value) = (whole, own)
            }
            if let t = declared {
                annotated = try resolveValue(t)
            }
            if annotated == nil, isBuilt(name), !s.branches.isEmpty {
                annotated = try builtType(name, s.branches[0])
            }
            guard let e = value else {
                if annotated == nil && !s.branches.isEmpty {
                    annotated = try branchType(s.branches[0])
                    if annotated == nil {
                        throw CheckError(
                            message: "a variable without any value is not supported", at: s.namesAt.first ?? noPlace)
                    }
                }
                guard let want = annotated else {
                    throw CheckError(message: "type annotation missing in pattern", at: s.namesAt.first ?? noPlace)
                }
                // `var x: T?` starts as `nil`; other values are assigned
                // later (`checkDefinite` checks the uses).
                try declare(name, want, mutable, s.namesAt.first ?? noPlace)
                implicitVariable(name, ty)
                if !mutable {
                    scopes[scopes.count - 1][name]!.deferred = true
                    scopes[scopes.count - 1][name]!.letAt = s.at
                }
                return
            }
            if declaredSpan != noPlace - 1, case .member(_, "mutableSpan") = e.kind {
                declaredSpan = e.nameAt
            }
            var actual = try self.value(e, annotated)
            if let want = annotated {
                try convert(actual, want, e)
                actual = want
            }
            switch actual {
            case .null:
                throw CheckError(message: "'nil' requires a contextual type", at: e.at, end: e.end)
            default:
                break
            }
            try declare(name, actual, mutable, s.namesAt.first ?? noPlace)
            implicitVariable(name, ty)
            if !mutable {
                scopes[scopes.count - 1][name]!.letAt = s.at
            }
        case .tupleDecl(let mutable, let names, let e):
            let t = try expr(e, nil)
            guard case .tuple(_, let ts) = t else {
                throw CheckError(message: "cannot destructure a value of type '\(display(t))' as a tuple", at: e.at, end: e.end)
            }
            if ts.count != names.count {
                throw CheckError(message: "tuple pattern has \(names.count) elements, but the value has \(ts.count)")
            }
            for k in 0..<names.count where names[k] != "_" {
                try declare(names[k], ts[k], mutable, s.namesAt[k])
            }
        case .assign(let target, let op, let value):
            if op == "=", let call = sliceAssignment(target, value) {
                _ = try expr(call, nil)
            } else if op == "=", case .tuple(_, let targets) = target.kind {
                try assignEach(targets, value)
            } else {
                try assign(target, op, value)
            }
        case .expr(let e):
            if case .closure = e.kind {
                throw CheckError(message: "closure expression is unused; use 'do { ... }' for a nested scope", at: e.at)
            }
            var inner = e
            var unwrapping = true
            while unwrapping {
                switch inner.kind {
                case .paren(let x):
                    inner = x
                default:
                    unwrapping = false
                }
            }
            inner = try chaining(inner)
            // `self.init(...)` delegates to another initializer: `self = T(...)`.
            // (In a class, the other one is called with this object.)
            if selfInitValue(inner, "") != nil && !(inInit && initsObject(selfType)) {
                guard inInit, let s = selfType else {
                    throw CheckError(message: "'self.init' can only be called inside an initializer", at: inner.nameAt)
                }
                let around = enter(inner)
                defer { access.place = around }
                let value = delegated(inner, s)!
                if !failable, rawValueMaker(value, s) {
                    throw CheckError(
                        message:
                        "a non-failable initializer cannot delegate to failable initializer 'init(rawValue:)' written with 'init?'",
                        at: inner.at, end: inner.end)
                }
                try stmt(.assign(.selfRef, "=", value))
                return
            }
            // `try? f()` ignores the result and any error, so `f` may return
            // nothing: `do { try f() } catch {}`.
            if case .tryExpr("optional", let call) = inner.kind {
                let all = CatchClause(type: nil, pattern: nil, guardExpr: nil, body: [])
                try stmt(.doCatch([.expr(.tryExpr("plain", call))], [all]))
                return
            }
            switch try expr(inner, nil) {
            case .null:
                while case .paren(let x) = inner.kind {
                    inner = x
                }
                throw CheckError(message: "'nil' requires a contextual type", at: inner.at, end: inner.end)
            case let t:
                lastValue = t
            }
        case .ifStmt(let conds, let then, let els):
            scopes.append([:])
            try self.conds(conds)
            try block(then)
            scopes.removeLast()
            if let e = els {
                try block(e)
            }
        case .guardStmt(let conds, let els):
            // Bindings are visible after the guard, but not in its else block.
            scopes.append([:])
            try self.conds(conds)
            let bound = scopes.removeLast()
            try block(els)
            if !never.blockExits(els) {
                throw CheckError(
                    message:
                    "'guard' body must not fall through, consider using a 'return' or 'break' to exit the scope")
            }
            let last = scopes.count - 1
            for (name, info) in bound {
                if scopes[last][name] != nil {
                    throw CheckError(message: "invalid redeclaration of '\(name)'")
                }
                scopes[last][name] = info
            }
        case .whileStmt(let conds, let body):
            scopes.append([:])
            try self.conds(conds)
            try block(body)
            scopes.removeLast()
        case .repeatWhile(let body, let c):
            try block(body)
            let outer = starting.unset
            if let u = starting.unsetAt[c.at] {
                starting.unset = u
            }
            try cond(c)
            starting.unset = outer
        case .forRange(let v, let lo, let hi, let closed, let body):
            var lt = Ty.int
            var ht = Ty.int
            if isLiteral(lo) && !isLiteral(hi) {
                ht = try expr(hi, nil)
                lt = try expr(lo, ht)
            } else {
                lt = try expr(lo, nil)
                ht = try expr(hi, lt)
            }
            if same(lt, ht) && counts(lt) {
                try stmt(eachStep(v, lo, hi, closed, body, s))
                return
            }
            for (t, bound) in [(lt, lo), (ht, hi)] where !isInteger(t) {
                throw CheckError(
                    message: "only integer ranges can be iterated for now; this bound has type '\(display(t))'", at: bound.at, end: bound.end)
            }
            if !same(lt, ht) {
                throw CheckError(message: "range bounds have different types '\(display(lt))' and '\(display(ht))'")
            }
            scopes.append([:])
            if v != "_" {
                try declare(v, lt, false, s.namesAt.first ?? noPlace)
            }
            try block(body)
            scopes.removeLast()
        case .forEach(let vars, let tuple, let seq, let body):
            if !tuple && vars.count != 1 {
                throw Unsupported(what: "tuple patterns")
            }
            // `for i in a.indices` iterates over `0..<a.count`.
            var ofArray = false
            if case .member(let base, "indices") = seq.kind {
                ofArray = arrayElem(try expr(base, nil)) != nil
            }
            if ofArray {
                if tuple {
                    throw CheckError(message: "a range's elements are integers, not tuples")
                }
                scopes.append([:])
                if vars[0] != "_" {
                    try declare(vars[0], .int, false, s.namesAt.first ?? noPlace)
                }
                try block(body)
                scopes.removeLast()
                return
            }
            let st = try expr(seq, nil)
            if case .named(let n) = st {
                // A user type conforming to `Sequence`: `var it =
                // seq.makeIterator(); while let x = it.next() { ... }`.
                guard let itTy = sequenceIterator(n) else {
                    throw CheckError(message: "for-in loop requires '\(n)' to conform to 'Sequence'", at: seq.at, end: seq.end)
                }
                counter += 1
                let it = "iterator \(counter)"
                var initial = seq
                if !same(itTy, st) {
                    initial = .call(.method(seq, "makeIterator"), [])
                }
                counter += 1
                var name = vars[0] == "_" ? "_unused \(counter)" : vars[0]
                var body = body
                if tuple {
                    name = "element \(counter)"
                    body = tupleBody(vars, name, body, s.namesAt)
                }
                let next = Expr.call(.method(.name(it), "next"), [])
                try stmt(
                        .block([.varDecl(true, it, nil, initial), .whileStmt([.bind(false, name, next, s.namesAt.first ?? noPlace)], body)]))
                return
            }
            if anySequence(st) {
                try stmt(Stmt(kind: .forEach(vars, tuple, collected(seq), body)).placed(like: s))
                return
            }
            guard let et = builtinElement(st) else {
                throw CheckError(message: "for-in loop requires '\(display(st))' to conform to 'Sequence'", at: seq.at, end: seq.end)
            }
            var types = [et]
            if tuple {
                guard case .tuple(_, let ts) = et, ts.count == vars.count else {
                    throw CheckError(message: "tuple pattern cannot match values of non-tuple type '\(display(et))'")
                }
                types = ts
            }
            scopes.append([:])
            for k in 0..<vars.count where vars[k] != "_" {
                try declare(vars[k], types[k], false, k < s.namesAt.count ? s.namesAt[k] : noPlace)
            }
            try block(body)
            scopes.removeLast()
        case .returnStmt(let value):
            guard let want = ret else {
                throw CheckError(message: "return invalid outside of a func")
            }
            // The first `return value` of a closure gives its result type.
            if case .existential(let ps) = want, ps == ["$closure"] {
                guard let e = value else {
                    throw CheckError(message: "non-void closure should return a value")
                }
                let t = try expr(e, nil)
                switch t {
                case .null:
                    if skipNilReturns {
                        return
                    }
                    throw CheckError(message: "'nil' requires a contextual type", at: e.at, end: e.end)
                case .optional, .void:
                    ret = t
                default:
                    ret = nilReturns ? .optional(t) : t
                }
                return
            }
            if inferring && isOpaqueUnknown(want) {
                // Inferring an opaque result type: every return must
                // produce the same underlying type.
                guard let e = value else {
                    throw CheckError(message: "non-void function should return a value")
                }
                var t = try expr(e, nil)
                if never.isFatalCall(e) {
                    return
                }
                if let r = inferredShape {
                    t = shaped(r, t)
                }
                if let first = inferred, !same(first, .null) {
                    // (`return nil` says nothing of `(some P)?`.)
                    if !same(first, t) && !same(t, .null) {
                        throw CheckError(
                            message:
                            mismatchedResults, at: e.at, end: e.end
                        )
                            .noted("return statement has underlying type '\(display(t))', another has '\(display(first))'")
                    }
                } else {
                    inferred = t
                    inferredAt = e.at
                    inferredEnd = e.end
                }
                return
            }
            if let e = value {
                let t = try expr(e, want)
                switch want {
                case .void where same(asResult(t), .void):
                    // `return f()` of a function without a result.
                    break
                case .void:
                    throw CheckError(message: "unexpected non-void return value in void function", at: e.at, end: e.end)
                default:
                    try convert(t, want, e, "in return statement")
                }
            } else {
                switch want {
                case .void:
                    break
                default:
                    throw CheckError(message: "non-void function should return a value of type '\(display(want))'")
                }
            }
        case .breakStmt, .continueStmt:
            break
        case .labeled(_, let body):
            try stmt(body)
        case .deferStmt(let b):
            // Errors cannot leave a `defer` body, and it cannot wait.
            throwCtx.append(ThrowCtx(kind: "func"))
            let outer = starting.inDefer
            starting.inDefer = true
            defer {
                throwCtx.removeLast()
                starting.inDefer = outer
            }
            asyncCtx.append(false)
            defer { asyncCtx.removeLast() }
            try block(b)
        case .block(let b):
            try block(b)
        case .switchStmt(let subject, let cases):
            try switchStmt(subject, cases)
        case .throwStmt(let e):
            // `throw .case` names a case of the function's error type.
            var want: Ty? = nil
            if let ctx = throwCtx.last, let t = ctx.ty, case .named = t {
                want = t
            }
            let t = try expr(e, want)
            if case .named("Never") = t {
                return // (There is no such value.)
            }
            if !isErrorType(t) {
                throw CheckError(
                    message: "thrown expression type '\(display(t))' does not conform to 'Error'", at: e.at, end: e.end)
            }
            noteErased(t, anyError)
            try thrownOK(t, false)
        case .doCatch(let body, let catches):
            try doCatch(body, catches)
        case .localFunc(let f):
            try localFunc(f)
        default:
            throw Unsupported(what: "this statement")
        }
    }

    // A nested function: its body can use the enclosing function's
    // variables, which its callers pass along.
    mutating func localFunc(_ f: FuncDecl) throws {
        if !f.generics.isEmpty {
            throw CheckError(message: "generic local functions are not supported yet", at: f.generics[0].at)
        }
        if let whole = f.ret, let r = firstOpaque(whole) {
            throw CheckError(message: "opaque result types on local functions are not supported yet", at: r.at, end: r.end)
        }
        var sig = try signature(f, nil)
        let key = "func \(sig.name)(\(labelsText(sig.labels)))"
        if scopes[scopes.count - 1][key] != nil {
            throw CheckError(message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: f.nameAt)
        }
        counter += 1
        let unique = "\(sig.name)_\(counter)"
        sig.unique = unique
        localSigs[unique] = sig
        localNames.insert(sig.name)
        wrappedLocals = wrappedLocals || sig.name.hasPrefix(localPlace)
        scopes[scopes.count - 1][key] = VarInfo(ty: .void, mutable: false, label: unique)
        let saved = (selfType, staticCtx, inInit, ret, selfMutating)
        let savedDepth = optDepth
        let savedScopes = scopes
        // A recursive function passes what it captures on to itself: check
        // it again until all of that is known.
        while true {
            optDepth = 0
            closureBases.append(scopes.count)
            closureNonescaping.append(true)
            closureCaptures.append(false)
            closurePlaces.append((noPlace, noPlace))
            localCaptures.append([])
            localDepths.append(closureBases.count - 1)
            localFunction = true
            checkedLocals.append(unique)
            var failure: Error? = nil
            do {
                try funcBody(f, sig, nil)
            } catch {
                failure = error
            }
            localFunction = false
            closureBases.removeLast()
            closureNonescaping.removeLast()
            closureCaptures.removeLast()
            closurePlaces.removeLast()
            localDepths.removeLast()
            checkedLocals.removeLast()
            let found = localCaptures.removeLast()
            (selfType, staticCtx, inInit, ret, selfMutating) = saved
            optDepth = savedDepth
            scopes = savedScopes
            if let e = failure {
                throw e
            }
            let known = localSigs[unique]!.captures.count
            localSigs[unique]!.captures = found
            if found.count == known || !recursiveLocals.contains(unique) {
                break
            }
        }
        var bound: [String] = []
        for p in f.params {
            bound.append(p.name)
        }
        var places: [Expr] = []
        collectPlaces(f.body, bound, &places)
        var uses: [Expr] = []
        for e in withLocalUses(places) {
            if let root = placeRoot(e), root == "self" || isLocalVariable(root) {
                uses.append(e)
            }
        }
        localSigs[unique]!.uses = uses
    }

    func isLocalVariable(_ n: String) -> Bool {
        if isLocalFunction(n) {
            return false
        }
        for k in 1..<scopes.count where scopes[k][n] != nil {
            return true
        }
        return false
    }

    // `places`, and those that the local functions among them use.
    func withLocalUses(_ places: [Expr]) -> [Expr] {
        var out = places
        for e in places {
            if case .name(let n) = e.kind, !isLocalVariable(n) {
                for sig in localFuncs(n) {
                    out += sig.uses
                }
            }
        }
        return out
    }

    // Whether `name` is a local function, which hides the variables and
    // members around it.
    func isLocalFunction(_ name: String) -> Bool {
        if !localNames.contains(name) {
            return false
        }
        let prefix = "func \(name)("
        var i = scopes.count - 1
        while i >= 1 {
            if scopes[i][name] != nil {
                return false
            }
            if scopes[i].contains(where: { $0.key.hasPrefix(prefix) }) {
                return true
            }
            i -= 1
        }
        return false
    }

    // The local functions called `name` in the innermost scope that has any.
    func localFuncs(_ name: String) -> [Sig] {
        let prefix = "func \(name)("
        var i = scopes.count - 1
        while i >= 1 {
            var out: [Sig] = []
            for (k, v) in scopes[i] where k.hasPrefix(prefix) {
                if let u = v.label, let sig = localSigs[u] {
                    out.append(sig)
                }
            }
            if !out.isEmpty {
                return out
            }
            i -= 1
        }
        return []
    }

    // The variables that a call of the local function `sig` passes along are
    // captured by the closures and local functions around the call.
    mutating func captureForCall(_ sig: Sig) throws {
        for c in sig.captures {
            if c.scope == 0 {
                try checkSelfSet("method call", sig.name, access.nameAt)
                try selfCapture()
            } else if let v = scopes[c.scope][c.name] {
                try capture(c.name, v, c.scope)
            }
        }
    }

    // The local function `name` with `labels`, innermost first.
    func localFuncSig(_ name: String, _ labels: [String]) -> Sig? {
        let key = "func \(name)(\(labelsText(labels)))"
        var i = scopes.count - 1
        while i >= 1 {
            if let v = scopes[i][key], let u = v.label {
                return localSigs[u]
            }
            i -= 1
        }
        return nil
    }

    // ---- switch and patterns ---------------------------------------------

    mutating func switchStmt(_ subject: Expr, _ cases: [SwitchCase]) throws {
        var st = try value(subject, nil)
        if needsAny(st) && onlyCasts(cases.flatMap { $0.patterns }) {
            st = try expr(boxed(subject, st), nil)
        }
        // `case .a(let x), .b(let x):` is checked as one case per pattern;
        // every pattern must bind the same names, with the same types. A
        // `where` clause belongs to the last pattern only.
        var split: [SwitchCase] = []
        var group: [Int] = []
        for i in 0..<cases.count {
            let c = cases[i]
            var binds = false
            for p in c.patterns where patternBinds(p) {
                binds = true
            }
            if c.patterns.count < 2 || (c.guardExpr == nil && !binds) {
                split.append(c)
                group.append(-1)
                continue
            }
            let first = boundNames(c.patterns[0])
            for k in 1..<c.patterns.count {
                let names = boundNames(c.patterns[k])
                for n in first + names where !first.contains(n) || !names.contains(n) {
                    throw CheckError(message: "'\(n)' must be bound in every pattern", at: c.patterns[k].at, end: c.patterns[k].end)
                }
            }
            for k in 0..<c.patterns.count {
                let guardExpr = k == c.patterns.count - 1 ? c.guardExpr : nil
                split.append(SwitchCase(patterns: [c.patterns[k]], guardExpr: guardExpr, body: c.body, at: c.at, end: c.end))
                group.append(i)
            }
        }
        var groupTypes: [Int: [String: Ty]] = [:]
        var seenDefault = false
        for ci in 0..<split.count {
            let c = split[ci]
            if seenDefault {
                throw CheckError(
                    message: "additional 'case' blocks cannot appear after the 'default' block of a 'switch'", at: c.at,
                    end: c.end)
            }
            scopes.append([:])
            for p in c.patterns {
                try pattern(p, st)
            }
            if group[ci] >= 0 {
                var bound: [String: Ty] = [:]
                for n in boundNames(c.patterns[0]) {
                    bound[n] = scopes[scopes.count - 1][n]!.ty
                }
                if let want = groupTypes[group[ci]] {
                    for n in boundNames(c.patterns[0]).sorted() where !same(bound[n]!, want[n]!) {
                        throw CheckError(
                            message:
                            "pattern variable bound to type '\(display(bound[n]!))', expected type '\(display(want[n]!))'", at: c.patterns[0].at, end: c.patterns[0].end
                        )
                    }
                } else {
                    groupTypes[group[ci]] = bound
                }
            }
            if let g = c.guardExpr {
                try cond(g)
            }
            for s in c.body {
                try stmt(s)
            }
            scopes.removeLast()
            if c.patterns.isEmpty {
                seenDefault = true
            }
        }
        if seenDefault {
            return
        }
        var pats: [Pattern] = []
        for c in cases where c.guardExpr == nil {
            pats += c.patterns
        }
        if !covers(pats, st) {
            throw CheckError(message: "switch must be exhaustive").noted(all: missingCases(pats, st))
        }
    }

    // Whether the unguarded patterns `pats` together match every value of `ty`.
    // The notes that say which cases a switch over a `ty` lacks.
    func missingCases(_ pats: [Pattern], _ ty: Ty) -> [String] {
        var missing: [String] = []
        switch ty {
        case .named(let n) where structs[n]!.isEnum:
            for c in structs[n]!.cases where !keyCovered(pats.map { [$0] }, [ty], c.name) {
                missing.append(".\(c.name)")
            }
        case .bool:
            for b in [false, true] {
                var seen = false
                for p in pats {
                    if case .expr(let e) = p.kind, case .bool(b) = e.kind {
                        seen = true
                    }
                }
                if !seen {
                    missing.append("\(b)")
                }
            }
        case .optional(let inner):
            if !pats.contains(where: { isNonePattern($0) }) {
                missing.append(".none")
            }
            if !covers(pats.compactMap { optionalSub($0) }, inner) {
                missing.append(".some(_)")
            }
        default:
            return ["add a default clause"]
        }
        return missing.map { "add missing case: '\($0)'" }
    }

    func covers(_ pats: [Pattern], _ ty: Ty) -> Bool {
        return rowsCover(pats.map { [$0] }, [ty])
    }

    // Whether the rows of patterns match every list of values of `types`.
    // The values of the first type are split by case (for `Bool`, enums and
    // optionals), with what the case holds in its place.
    func rowsCover(_ rows: [[Pattern]], _ types: [Ty]) -> Bool {
        if types.isEmpty || rows.isEmpty {
            return !rows.isEmpty
        }
        if rows.allSatisfy({ irrefutable($0[0]) }) {
            return rowsCover(rows.map { Array($0[1...]) }, Array(types[1...]))
        }
        var keys: [String] = []
        switch types[0] {
        case .bool:
            keys = ["false", "true"]
        case .optional:
            keys = ["none", "some"]
        case .named(let n) where structs[n]!.isEnum:
            keys = structs[n]!.cases.map { $0.name }
        default:
            keys = [""]
        }
        return keys.allSatisfy { keyCovered(rows, types, $0) }
    }

    // Whether `rows` match all lists whose first value has the case `key` (a
    // Bool, an enum case name, or "none"/"some" for optionals).
    func keyCovered(_ rows: [[Pattern]], _ types: [Ty], _ key: String) -> Bool {
        var held: [Ty] = []
        switch types[0] {
        case .optional(let inner) where key == "some":
            held = [inner]
        case .named(let n) where structs[n]!.isEnum:
            held = structs[n]!.cases.first(where: { $0.name == key })!.payload
        case .tuple(_, let elems):
            held = elems
        default:
            break
        }
        var inside: [[Pattern]] = []
        for r in rows {
            if irrefutable(r[0]) {
                inside.append(held.map { _ in Pattern(kind: .wildcard) } + r[1...])
            } else if let parts = partsMatched(inOptional(r[0], types[0]), key, held.count) {
                inside.append(parts + r[1...])
            }
        }
        return rowsCover(inside, held + types[1...])
    }

    // The patterns for the `n` parts of a value with the case `key` that `p`,
    // which can fail, matches. `nil` if it matches no such value.
    func partsMatched(_ p: Pattern, _ key: String, _ n: Int) -> [Pattern]? {
        let all = (0..<n).map { _ in Pattern(kind: .wildcard) }
        if isNonePattern(p) && key == "none" {
            return all
        }
        if key == "some", let sub = optionalSub(p) {
            return [sub]
        }
        switch withoutType(p).kind {
        case .expr(let e):
            if case .bool(let b) = e.kind, (b ? "true" : "false") == key {
                return all
            }
            return nil
        case .enumCase(_, let name, _, let subs):
            if name != key {
                return nil
            }
            if subs.count == n {
                return subs
            }
            return subs.allSatisfy { irrefutable($0) } ? all : nil
        case .tuple(let elems):
            return elems.count == n ? elems : nil
        default:
            return nil
        }
    }

    // `.leaf(let x)` for `Tree<Int>.leaf(let x)`, where a `Tree<Int>` is
    // matched.
    func withoutType(_ p: Pattern) -> Pattern {
        if case .cast(let sub, _) = p.kind, isCase(sub) {
            return sub
        }
        return p
    }

    func isCase(_ p: Pattern) -> Bool {
        if case .enumCase = p.kind {
            return true
        }
        return false
    }

    func equatable(_ t: Ty) -> Bool {
        switch t {
        case .named(let n):
            let info = structs[n]!
            // (Also what a class inherits.)
            if conformances[n]?.contains("Equatable") == true || info.isClass && conformsTo(n, "Equatable") {
                return true
            }
            if !info.isEnum || constraints.payloadEnums.contains(n) {
                return false
            }
            return true
        case .optional(let inner):
            return equatable(inner)
        case .array(let elem):
            return equatable(elem)
        case .dict(_, let v):
            return equatable(v)
        default:
            return isEquatable(t)
        }
    }

    mutating func pattern(_ p: Pattern, _ ty: Ty) throws {
        do {
            try matchPattern(p, ty)
        } catch let error as CheckError {
            throw error.within(p.at, end: p.end)
        }
    }

    // What the pattern `.name` is the value of, if that is a static property
    // of `t` and not a case.
    func staticPattern(_ type: String, _ name: String, _ t: Ty) -> Expr? {
        // (`case Limits.top:` for an `Int`)
        var owner = t
        if numberTypes.contains(type) {
            // `case Int.max:`
            return Expr.member(.name(type), name)
        }
        if case .named(let n) = t, let info = structs[n], caseNamed(info, name) != nil {
            return nil
        }
        if !type.isEmpty && structs[type] != nil {
            owner = .named(type)
        }
        guard case .named(let n) = owner, let info = structs[n], caseNamed(info, name) == nil,
            structs[staticHolder(n, name)]!.statics[name] != nil
            || info.staticGetters.contains(where: { $0.name == name })
        else {
            return nil
        }
        return type.isEmpty ? Expr.implicitMember(name) : Expr.member(.name(type), name)
    }

    mutating func matchPattern(_ p: Pattern, _ ty: Ty) throws {
        switch p.kind {
        case .wildcard:
            return
        case .bind(let mutable, let name):
            try declare(name, ty, mutable, p.at, end: p.end)
        case .optionalSome(let sub):
            guard let inner = optionalInner(ty) else {
                throw CheckError(message: "'?' pattern cannot match values of non-optional type '\(display(ty))'")
            }
            try pattern(sub, inner)
        case .cast(let sub, let ref):
            if try isCase(sub) && same(resolveValue(ref), ty) {
                try pattern(sub, ty)
                return
            }
            if let inner = optionalInner(ty) {
                // A type matches what an optional holds.
                try pattern(p, inner)
                return
            }
            let t = try resolveValue(ref)
            try checkCast(ty, t, ref.at, ref.end)
            try pattern(sub, t)
        case .tuple(let elems):
            guard case .tuple(_, let types) = ty else {
                throw CheckError(message: "tuple pattern cannot match values of non-tuple type '\(display(ty))'")
            }
            if types.count != elems.count {
                throw CheckError(
                    message: "tuple pattern has \(elems.count) elements, but the value has \(types.count)")
            }
            for k in 0..<elems.count {
                try pattern(elems[k], types[k])
            }
        case .expr(let e):
            if isNilLiteral(e) && optionalInner(ty) != nil {
                return
            }
            if matchedByOperator(e, ty) {
                return
            }
            let inner = optionalInner(ty)
            let t = try expr(e, isLiteral(e) ? inner ?? ty : ty)
            if let inner, same(t, inner), equatable(t) {
                // `case "a":` of a `String?`.
                return
            }
            if !same(t, ty) {
                throw CheckError(
                    message: "expression pattern of type '\(display(t))' cannot match values of type '\(display(ty))'", at: e.at, end: e.end)
            }
            if !equatable(t) {
                throw CheckError(
                    message: "cannot match values of type '\(display(t))' with an expression pattern", at: e.at, end: e.end)
            }
        case .range(let lo, let hi, _):
            if !isNumeric(ty) && !same(ty, .string) && !same(ty, .character) && !same(ty, scalarType) {
                throw CheckError(message: "range patterns cannot match values of type '\(display(ty))'")
            }
            for b in [lo, hi] where !isNoBound(b) {
                let t = try expr(b, ty)
                if !same(t, ty) {
                    throw mismatch(t, ty).within(b.at, end: b.end)
                }
            }
        case .enumCase(let tn, let c, let labels, let subs):
            if let inner = optionalInner(ty) {
                if let sub = optionalSub(p) {
                    try pattern(sub, inner)
                    return
                }
                if !isNonePattern(p) {
                    try pattern(p, inner)
                }
                return
            }
            if let e = staticPattern(tn, c, ty), subs.isEmpty {
                try matchPattern(Pattern(kind: .expr(e.placed(p.at, end: p.end)), at: p.at, end: p.end), ty)
                return
            }
            // `case E.a:` for an `any Error`.
            if case .existential = ty, !tn.isEmpty {
                try matchPattern(p.casting(tn), ty)
                return
            }
            guard case .named(let n) = ty, structs[n]!.isEnum else {
                throw CheckError(
                    message: "enum case pattern cannot match values of non-enum type '\(display(ty))'")
            }
            // (`Tree.leaf` for a `Tree<Int>`, too.)
            if !tn.isEmpty && tn != n && tn != genericBase(n) {
                throw CheckError(message: "pattern of type '\(tn)' cannot match values of type '\(n)'")
            }
            guard let info = caseNamed(structs[n]!, c) else {
                throw CheckError(message: "type '\(n)' has no member '\(c)'")
            }
            if subs.isEmpty {
                return
            }
            if subs.count != info.payload.count {
                throw CheckError(
                    message:
                    "enum case '\(c)' has \(info.payload.count) associated value(s), but the pattern has \(subs.count)"
                )
            }
            for k in 0..<subs.count {
                if !labels[k].isEmpty && labels[k] != info.labels[k] {
                    throw CheckError(message: "pattern label '\(labels[k]):' does not match case label", at: subs[k].at, end: subs[k].end)
                }
                try pattern(subs[k], info.payload[k])
            }
        }
    }

    // Whether `e` may be changed, in the Rust checker's words for `verb`
    // ("assign to", "use mutating member on immutable").
    // `whole` when `e` gets a new value, not a change of the one it has: an
    // initializer gives a constant its value that way.
    mutating func checkAssignable(_ e: Expr, _ verb: String, whole: Bool? = nil) throws {
        let e = withDynamicMember(e)
        let around = enter(e)
        defer { access.place = around }
        do {
            try checkPlace(intended(e), verb, whole ?? (verb == "assign to"))
        } catch let error as CheckError {
            throw error.within(expr: e)
        }
    }

    // Whether `e` is a value that a getter gives and a setter takes, so that
    // changing it in place changes a copy, which is written back.
    mutating func isWrittenBack(_ e: Expr) throws -> Bool {
        if try openedPlace(e) != nil {
            return true
        }
        switch e.kind {
        case .name, .member:
            if let found = staticComputed(e) {
                return structs[found.0]!.staticMethods.contains(where: { $0.name == staticSetter + found.1 })
            }
            guard case .member(let base, let field) = e.kind, typeNamed(base) == nil,
                let s = memberOwner(try expr(base, nil))
            else {
                return false
            }
            return !isDirect(base, s, field) && structs[s]!.setters.contains(where: { $0.name == field })
        case .subscriptExpr(let base, let index):
            if functionSubscripts, let settable = settableSubscript(e) {
                return settable
            }
            guard let s = try subscriptOwner(try expr(base, nil), index) else {
                return false
            }
            return structs[s]!.setters.contains(where: { isNamed($0.name, "subscript") })
        default:
            return false
        }
    }

    mutating func checkPlace(_ e: Expr, _ verb: String, _ whole: Bool) throws {
        if try isWrittenBack(e) {
            _ = try setterTarget(e)
            return
        }
        switch e.kind {
        case .name(let n):
            switch lookup(n) {
            case .variable(let v):
                // Only the top-level code may give a global constant its value.
                let elsewhere = v.deferred && ret != nil && !scopes[1...].contains { $0[n] != nil }
                if !v.mutable && (!v.deferred || !whole || elsewhere) {
                    let error = CheckError(message: "cannot \(verb) value: '\(v.label ?? n)' is a 'let' constant")
                    if elsewhere {
                        throw error
                    }
                    throw v.isReference ? error : error.letToVar(v.letAt)
                }
                if access.checks, let owner = staticOwner(n) {
                    try checkSetter(owner, n, verb, noPlace)
                }
            case .selfField:
                try checkAssignable(.member(.selfRef, n), verb, whole: whole)
            case .none:
                throw CheckError(message: "cannot \(verb) this expression: it is not a variable")
            }
        case .selfRef:
            if !selfMutating {
                throw CheckError(message: "cannot \(verb) value: 'self' is immutable")
                    .noted("mark method 'mutating' to make 'self' mutable")
            }
        case .paren(let inner), .field(let inner, _), .force(let inner), .bind(let inner):
            try checkAssignable(inner, verb, whole: whole)
        case .member(let base, let field):
            if let t = typeNamed(base) {
                guard let v = staticMember(t, field) else {
                    throw CheckError(message: "cannot \(verb) this expression: it is not a variable")
                }
                let holder = staticHolder(t, field)
                if structs[holder]!.statics[field] == nil {
                    throw CheckError(
                        message: "cannot \(verb) property: '\(field)' is a get-only property", at: namePlace)
                }
                if !v.mutable {
                    throw CheckError(message: "cannot \(verb) value: '\(v.label!)' is a 'let' constant")
                        .letToVar(noPlace)
                }
                try checkSetter(holder, field, verb, noPlace)
                return
            }
            let bt = try expr(base, nil)
            // Memory a pointer points to is not part of the pointer's value.
            if case .pointer(_, let m) = bt {
                if !m {
                    throw CheckError(message: "cannot \(verb) property: 'pointee' is a get-only property")
                        .noted("'\(display(bt))' is read-only; use UnsafeMutablePointer to write through a pointer")
                }
                return
            }
            if case .tuple = bt {
                try checkAssignable(base, verb, whole: false)
                return
            }
            var isSelf = false
            switch base.kind {
            case .selfRef:
                isSelf = true
            default:
                break
            }
            switch bt {
            case .named(let s):
                guard let f = fieldNamed(structs[s]!, field) else {
                    // A computed property (or `rawValue`) inside a target is
                    // a call, not a variable; `assign` handles a whole target.
                    throw CheckError(message: "cannot \(verb) this expression: it is not a variable")
                }
                if !f.mutable && !(whole && inInit && !delegates && isSelf && isOwn(field)) {
                    throw CheckError(message: "cannot \(verb) property: '\(field)' is a 'let' constant", at: namePlace)
                }
                try checkSetter(s, field, verb, namePlace)
                // A class property can change through any reference to the object.
                if structs[s]!.isClass {
                    return
                }
            default:
                if try extensionGetter(bt, field) != nil || (field == "mutableSpan" && arrayElem(bt) != nil) {
                    throw CheckError(message: "cannot \(verb) this expression: it is not a variable")
                }
                throw CheckError(message: "cannot \(verb) property: '\(field)' is a get-only property", at: namePlace)
            }
            do {
                try checkAssignable(base, verb, whole: false)
            } catch let err as CheckError {
                if isSelf {
                    throw CheckError(message: "cannot \(verb) property: 'self' is immutable")
                        .noted("mark method 'mutating' to make 'self' mutable")
                }
                switch base.kind {
                case .name(let u):
                    switch lookup(u) {
                    case .variable(let v):
                        throw CheckError(message: "cannot \(verb) property: '\(displayName(u))' is a 'let' constant")
                            .letToVar(v.letAt)
                    default:
                        throw err
                    }
                default:
                    throw err
                }
            }
        case .subscriptExpr(let base, let index) where pathIndex(index) != nil:
            try checkPath(e, base, pathIndex(index)!, verb, whole)
        case .subscriptExpr where settableSubscript(e) != nil:
            let what = verb == "assign to" ? "assign through subscript" : "\(verb) value"
            throw CheckError(message: "cannot \(what): subscript is get-only")
        case .subscriptExpr(let base, _), .subscriptDefault(let base, _, _):
            let bt = try expr(base, nil)
            if case .subscriptExpr(_, let index) = e.kind, try subscriptOwner(bt, index) != nil {
                // An assignment to a part changes a copy of the element and
                // assigns that.
                if verb == "assign to" {
                    _ = try setterTarget(e)
                    return
                }
                throw CheckError(message: "cannot \(verb) value: subscript is get-only")
            }
            if case .pointer(_, let m) = bt {
                if !m {
                    throw CheckError(message: "cannot \(verb) through subscript: subscript is get-only")
                        .noted("'\(display(bt))' is read-only; use UnsafeMutablePointer to write through a pointer")
                }
                return
            }
            do {
                try checkAssignable(base, verb, whole: false)
            } catch let err as CheckError {
                switch base.kind {
                case .name(let u):
                    if verb == "assign to" && isVariable(u) {
                        switch lookup(u) {
                        case .variable(let v):
                            throw CheckError(
                                message: "cannot assign through subscript: '\(displayName(u))' is a 'let' constant")
                                .letToVar(v.letAt)
                        default:
                            throw err
                        }
                    }
                    throw err
                default:
                    throw err
                }
            }
        default:
            throw CheckError(message: "cannot \(verb) this expression: it is not a variable")
        }
    }

    // An assignment to a computed property calls its setter. Returns false
    // when `target` is no computed property.
    mutating func setterTarget(_ target0: Expr) throws -> Bool {
        let around = enter(target0)
        defer { access.place = around }
        let target = intended(target0)
        if let (base, changes) = try openedPlace(target) {
            if changes {
                try checkAssignable(base, "assign to", whole: false)
            }
            return true
        }
        if let found = staticComputed(target) {
            let (s, n) = found
            if structs[s]!.staticMethods.contains(where: { $0.name == staticSetter + n }) {
                return true
            }
            let what = s == globalsEnum ? "value" : "property"
            throw CheckError(message: "cannot assign to \(what): '\(n)' is a get-only property")
        }
        var base = Expr.selfRef
        var field = ""
        if settableSubscript(target) == true {
            let t = try expr(target, nil)
            let recording = access.recording
            access.recording = false
            defer { access.recording = recording }
            _ = try expr(subscriptSet(target, checked(t, target)), nil)
            return true
        }
        if case .subscriptExpr(let b, let index) = target.kind, let s = try subscriptOwner(try expr(b, nil), index) {
            // A subscript's setter takes its index arguments first.
            var labels: [String] = []
            for a in subscriptArgs(index) {
                labels.append(a.label)
            }
            let name = memberName(s, false, "subscript", labels, access.at)
            let recording = access.recording
            access.recording = false
            let getter = try? userSubscript(s, index)
            access.recording = recording
            labels.append("")
            // Subscripts can be overloaded by parameter type.
            let params = getter?.params ?? []
            var found = false
            var elsewhere = false
            for g in structs[s]!.setters
            where g.name == name && g.labels == labels && sameTypes(Array(g.params[..<params.count]), params) {
                if !found {
                    try useSetter(g, getter, access.at, noPlace)
                }
                found = true
                elsewhere = setsElsewhere(s, g)
            }
            if !found {
                throw CheckError(message: "cannot assign through subscript: subscript is get-only")
            }
            if elsewhere {
                return true
            }
            do {
                try checkAssignable(b, "assign to")
            } catch let err as CheckError {
                if case .selfRef = b.kind {
                    throw CheckError(message: "cannot assign to property: 'self' is immutable")
                        .noted("mark method 'mutating' to make 'self' mutable")
                }
                throw err
            }
            return true
        }
        switch target.kind {
        case .member(let b, let f):
            base = b
            field = f
        case .name(let n):
            switch lookup(n) {
            case .selfField:
                field = n
            default:
                return false
            }
        default:
            return false
        }
        if typeNamed(base) != nil {
            return false
        }
        if case .typeExpr = base.kind {
            return false
        }
        let bt = try expr(base, nil)
        try instantiateExtended(bt)
        guard let s = memberOwner(bt), let getter = getterNamed(s, field, on: base) else {
            return false
        }
        if try extendedName(bt) != nil && extensionGetter(bt, field) == nil {
            return false
        }
        guard let setter = structs[s]!.setters.first(where: { $0.name == field }) else {
            throw CheckError(message: "cannot assign to property: '\(field)' is a get-only property", at: namePlace)
        }
        try useSetter(setter, getter, access.nameAt, namePlace)
        if setsElsewhere(s, setter) {
            return true
        }
        do {
            try checkAssignable(base, "assign to")
        } catch let err as CheckError {
            if case .selfRef = base.kind {
                throw CheckError(message: "cannot assign to property: 'self' is immutable")
                    .noted("mark method 'mutating' to make 'self' mutable")
            }
            throw err
        }
        return true
    }

    // Checks that `setter` can be called at `at`: an error (at `place`), or
    // noted for the end, before the use of the `getter`, if that cannot be
    // either.
    func useSetter(_ setter: Sig, _ getter: Sig?, _ at: Int, _ place: Int) throws {
        if hiddenMember(setter, at) == nil {
            return
        }
        if let g = getter, hiddenMember(g, at) != nil {
            if access.recording {
                access.note(at, setterError(setter.name, at, "assign to"))
                access.found.insert(access.found.removeLast(), at: 0)
            }
            return
        }
        throw setterError(setter.name, place, "assign to")
    }

    mutating func assign(_ written: Expr, _ op: String, _ value: Expr) throws {
        if !builtVariable.isEmpty, case .name(let n) = written.kind, n == builtVariable {
            builtVariable = ""
            throw BuiltType(type: asValue(try expr(value, nil)))
        }
        let written = withDynamicMember(withPlainPath(written))
        let target = op == "=" ? withForced(written) : forced(written)
        // `a?.b = v` is `if let t = a { t.b = v }`, writing a struct back
        // (`if var t = a { t.b = v; a = t }`).
        if case .optional(let inner) = target.kind {
            chainedCount += 1
            let tmp = "chained \(chainedCount)"
            guard let taken = takeBound(inner, tmp) else {
                throw CheckError(message: "cannot assign to this expression: it is not a variable", at: target.at, end: target.end)
            }
            let (rest, base) = taken
            let newTarget = containsBind(rest) ? Expr.optional(rest).placed(like: rest) : rest
            let bt = try expr(base, nil)
            var isClass = false
            if let i = optionalInner(bt), case .named(let n) = i, let info = structs[n], info.isClass {
                isClass = true
            } else if let i = optionalInner(bt), case .pointer = i {
                // (What it points to is not part of it.)
                isClass = true
            }
            // `a? = b` changes `a` itself, also when it holds an object.
            if case .name = newTarget.kind {
                isClass = false
            }
            if !isClass && !plainExpr(base) {
                throw CheckError(
                    message: "assigning through '?' to part of this value is not supported yet", at: base.at, end: base.end)
                    .noted("unwrap it into a variable with 'if var', change that, and assign it back")
            }
            guard let held = optionalInner(bt) else {
                throw CheckError(
                    message: "initializer for conditional binding must have Optional type, not '\(display(bt))'")
            }
            scopes.append([:])
            defer { scopes.removeLast() }
            try declare(tmp, held, !isClass)
            try assign(newTarget, op, value)
            if !isClass {
                try assign(base, "=", .name(tmp))
            }
            return
        }
        if let call = try ownAssignment(target, op, value) {
            do {
                _ = try expr(call, nil)
            } catch let error as CheckError {
                let prefix = "cannot pass immutable value: "
                if case .subscriptExpr(_, let index) = target.kind, pathIndex(index) != nil, error.message.hasPrefix(prefix) {
                    var error = error
                    error.message = "cannot assign through subscript: " + error.message.dropFirst(prefix.count)
                    throw error
                }
                throw error
            }
            return
        }
        if op == "=" {
            switch target.kind {
            case .name(let n):
                switch value.kind {
                case .name(let m):
                    if m == n {
                        if case .selfField = lookup(n) {
                            break
                        }
                        throw CheckError(message: "assigning a variable to itself")
                    }
                default:
                    break
                }
            default:
                break
            }
        }
        assignTarget = true
        let outer = starting.unset
        if op == "=" && maySet(target) {
            starting.unset = []
        }
        let tt: Ty
        do {
            tt = try expr(target, nil)
        } catch {
            assignTarget = false
            throw error
        }
        assignTarget = false
        // What follows looks at the target again.
        starting.unset = []
        var called = false
        do {
            called = try setterTarget(target)
        } catch let error as CheckError {
            throw error.within(expr: target)
        }
        if !called {
            if case .member(let base, let f) = target.kind, f == "$discarded", case .selfRef = base.kind {
                guard let me = selfType, selfMutating else {
                    throw CheckError(message: "'discard self' can only appear in a consuming method")
                }
                let info = structs[me]!
                let isBits = info.fields.allSatisfy { $0.name == f || isBitwiseCopyable($0.ty!) }
                    && info.cases.allSatisfy { $0.payload.allSatisfy { isBitwiseCopyable($0) } }
                if !inInit && !isBits {
                    throw CheckError(
                        message:
                        "can only 'discard' type '\(me)' if it contains trivially-destroyed stored properties at this time")
                }
            }
            try checkAssignable(target, "assign to")
        }
        starting.unset = outer
        if op != "=" {
            let chars = Array(op)
            var bop = ""
            for k in 0..<chars.count - 1 {
                bop.append(chars[k])
            }
            var ok = false
            switch bop {
            case "+":
                ok = isNumeric(tt) || display(tt) == "String" || arrayElem(tt) != nil
            case "-", "*", "/":
                ok = isNumeric(tt)
            default:
                ok = isInteger(tt)
            }
            if !ok {
                throw CheckError(message: "binary operator '\(op)' cannot be applied to type '\(display(tt))'", at: target.at,
                    end: target.end)
            }
            if bop == "<<" || bop == ">>" || bop == "&<<" || bop == "&>>" {
                let vt = try expr(value, nil)
                if !isInteger(vt) {
                    throw CheckError(message: "shift amount must be an integer, found '\(display(vt))'", at: value.at, end: value.end)
                }
                return
            }
        }
        let value = op == "=" ? value : arrayOfSequence(tt, value) ?? value
        let vt = try expr(value, tt)
        if op == "=" && samePlace(target, value) {
            throw CheckError(message: "assigning a property to itself", at: target.at, end: value.end)
        }
        try convert(vt, tt, value)
    }

    // Whether both are the same variable or stored property.
    mutating func samePlace(_ a: Expr, _ b: Expr) -> Bool {
        switch (ofSelf(a).kind, ofSelf(b).kind) {
        case (.name(let x), .name(let y)):
            return x == y
        case (.selfRef, .selfRef):
            return true
        case (.member(let x, let m), .member(let y, let n)):
            guard m == n && samePlace(x, y), let t = try? expr(x, nil), case .named(let s) = t else {
                return false
            }
            return fieldNamed(structs[s]!, m) != nil
        default:
            return false
        }
    }

    // `x` as a member, if it is one of `self`.
    func ofSelf(_ e: Expr) -> Expr {
        if case .name(let n) = e.kind, case .selfField = lookup(n) {
            return Expr.member(.selfRef, n)
        }
        return e
    }

    // Replaces the outermost `x?` in an assignment target's chain with the
    // variable `tmp`: the new target and `x`.
    func takeBound(_ e: Expr, _ tmp: String) -> (Expr, Expr)? {
        switch e.kind {
        case .bind(let inner):
            // (The first one of `a?.b?.c`, whose value the others are part of.)
            if let taken = takeBound(inner, tmp) {
                let (nb, x) = taken
                return (Expr(kind: .bind(nb)).placed(like: e), x)
            }
            return (Expr.name(tmp).placed(e.at, end: e.end), inner)
        case .member(let b, let f):
            guard let taken = takeBound(b, tmp) else { return nil }
            let (nb, x) = taken
            return (Expr.member(nb, f).placed(like: e), x)
        case .field(let b, let i):
            guard let taken = takeBound(b, tmp) else { return nil }
            let (nb, x) = taken
            return (Expr.field(nb, i).placed(like: e), x)
        case .paren(let b):
            guard let taken = takeBound(b, tmp) else { return nil }
            let (nb, x) = taken
            return (Expr.paren(nb).placed(like: e), x)
        case .subscriptExpr(let b, let i):
            guard let taken = takeBound(b, tmp) else { return nil }
            let (nb, x) = taken
            return (Expr.subscriptExpr(nb, i).placed(like: e), x)
        default:
            return nil
        }
    }

    func containsBind(_ e: Expr) -> Bool {
        switch e.kind {
        case .bind(_):
            return true
        case .member(let b, _), .field(let b, _), .paren(let b), .subscriptExpr(let b, _):
            return containsBind(b)
        default:
            return false
        }
    }

    // Expressions with no side effects and no closures.
    func plainExpr(_ e: Expr) -> Bool {
        switch e.kind {
        case .int(_), .float, .bool(_), .name(_), .selfRef:
            return true
        case .str(let pieces):
            for p in pieces {
                if case .lit(_) = p {
                } else {
                    return false
                }
            }
            return true
        case .member(let b, _), .paren(let b), .unary(_, let b), .force(let b), .bind(let b):
            return plainExpr(b)
        case .binary(_, let a, let b), .subscriptExpr(let a, let b), .coalesce(let a, let b):
            return plainExpr(a) && plainExpr(b)
        case .ternary(let c, let a, let b):
            return plainExpr(c) && plainExpr(a) && plainExpr(b)
        case .array(let elems), .tuple(_, let elems):
            return elems.allSatisfy { plainExpr($0) }
        case .call(let callee, let args):
            switch callee {
            case .method(let r, _):
                if !plainExpr(r) {
                    return false
                }
            case .name(keyPathName):
                return true
            case .value(_):
                return false
            default:
                break
            }
            for a in args {
                if !plainExpr(a.value) {
                    return false
                }
            }
            return true
        default:
            return false
        }
    }

    // Notes the variables that a condition has declared beside `before`:
    // each clause has a scope of its own.
    mutating func afterClauses(_ before: [String]) {
        earlierClauses.depth = scopes.count
        earlierClauses.names = []
        if scopes.count > 1 {
            for name in scopes[scopes.count - 1].keys where !before.contains(name) {
                earlierClauses.names.insert(name)
            }
        }
    }

    mutating func conds(_ cs: [Cond]) throws {
        let before = Array(scopes[scopes.count - 1].keys)
        for c in cs {
            switch c {
            case .expr(let e):
                try cond(e)
            case .bind(let mutable, let name, let value, let place):
                let t = try self.value(value, nil)
                guard let inner = optionalInner(t) else {
                    throw CheckError(
                        message: "initializer for conditional binding must have Optional type, not '\(display(t))'", at: value.at, end: value.end)
                }
                if cs.count > 1 {
                    afterClauses(before)
                }
                try declare(name, inner, mutable, place)
            case .match(let p, let value):
                var t = try self.value(value, nil)
                if onlyCasts([p]) && needsAny(t) {
                    t = try expr(boxed(value, t), nil)
                }
                if cs.count > 1 {
                    afterClauses(before)
                }
                try pattern(p, t)
            }
        }
    }

    mutating func cond(_ e: Expr) throws {
        let t = try expr(forced(e), .bool)
        switch t {
        case .bool:
            return
        default:
            throw CheckError(
                message: "type '\(display(t))' cannot be used as a boolean; test for '!= 0' instead", at: e.at, end: e.end)
        }
    }

    // ---- expressions -----------------------------------------------------

    mutating func expr(_ e0: Expr, _ expected: Ty?) throws -> Ty {
        exprDepth += 1
        let around = enter(e0)
        defer {
            exprDepth -= 1
            access.place = around
        }
        do {
            if case .name = e0.kind, let closure = spreadFunction(e0, expected) {
                let t = try expr(closure, expected)
                rewrite = Rewrite(depth: exprDepth, expr: closure, expected: expected)
                recorder?.add(e0, t)
                return t
            }
            let t = try settled(try exprType(intended(e0), expected))
            recorder?.add(e0, t)
            if case .function = t, case .name(let n) = e0.kind, case .variable(let v) = lookup(n), v.isLent {
                escapes.note(e0.at, e0.end, n, isCapture: false)
            }
            if case .named("Never") = t, case .call = e0.kind {
                never.ends[e0.at] = e0.end
            }
            if safety != nil {
                noteSafety(e0, t, expected)
            }
            return t
        } catch let error as CheckError {
            if mayBeMethod(e0, expected) {
                do {
                    if let closure = try methodValue(e0, expected) {
                        let t = try expr(closure, expected)
                        rewrite = Rewrite(depth: exprDepth, expr: closure, expected: expected)
                        recorder?.add(e0, t)
                        return t
                    }
                } catch let error as CheckError {
                    throw explainUnmet(error).within(expr: e0)
                }
            }
            throw explainUnmet(error).within(expr: e0)
        }
    }

    // The error for the name `n`, which means nothing here.
    func unknownName(_ n: String) -> CheckError {
        if n == "fallthrough" {
            return CheckError(message: "'fallthrough' is only allowed inside a switch")
        }
        let error = CheckError(message: "cannot find '\(n)' in scope")
        let names = functionNames(n)
        if funcs.contains(where: { names.contains($0.name) }) {
            return error.noted("'\(n)' is a function; call it with '\(n)(...)'")
        }
        if structs[n] != nil {
            return error.noted("'\(n)' is a type; create a value with '\(n)(...)'")
        }
        return similarName(error, n)
    }

    // `error`, which is about the unknown name `n`, with the variable in
    // scope or function whose name is closest to it, if one is close enough
    // to be a likely typo.
    func similarName(_ error: CheckError, _ n: String) -> CheckError {
        var best = ""
        var least = max(n.count / 3, 1)
        func consider(_ name: String) {
            if name == n || name.hasPrefix("$") || name.hasPrefix("__") || name.contains(" ") {
                return
            }
            let d = editDistance(n, name)
            if d < least || d == least && (best.isEmpty || name < best) {
                best = name
                least = d
            }
        }
        for scope in scopes {
            for name in scope.keys {
                consider(name)
            }
        }
        for f in funcs {
            consider(f.name)
        }
        for (name, declared) in libraryFuncs where declared.contains(where: { $0.generics.isEmpty }) {
            consider(name)
        }
        if best.isEmpty {
            return error
        }
        return error.noted("did you mean '\(best)'?")
            .fixed(FixIt(title: "Replace with '\(best)'", at: noPlace, end: noPlace, old: n, text: best))
    }

    // The function that the name `n` means as a value, of the type `t` if
    // there are several.
    func funcValue(_ n: String, _ t: Ty?) -> Sig? {
        let names = functionNames(n)
        var all: [Sig] = []
        for s in funcs where names.contains(s.name) {
            all.append(s)
        }
        // (A generic one may be meant.)
        if all.count == 1, let want = t, case .function(let ps, _, _) = want,
            !sameTypes(all[0].valueParams, ps) && genericFuncs.contains(where: { $0.name == n })
        {
            return nil
        }
        if all.count > 1 {
            guard let want = t, case .function(let ps, let r, _) = want else {
                return nil
            }
            all = nearest(n, all.filter { sameTypes($0.valueParams, ps) && same($0.ret, r) })
        }
        return all.first
    }

    // Notes where `e` is, for the uses in it. Returns where the code around
    // it is.
    func enter(_ e: Expr) -> ExprPlace {
        let around = access.place
        // (What the checker makes up is where it stands for something.)
        if access.isUser(e.at) {
            access.place = ExprPlace(
                at: e.at, end: e.end, nameAt: access.isUser(e.nameAt) ? e.nameAt : e.at, callAt: around.callAt,
                callEnd: around.callEnd, callArgs: around.callArgs)
            if case .call(let callee, let args) = e.kind {
                var open = access.place.nameAt
                switch callee {
                case .type(let t):
                    open = t.end
                    access.place.nameAt = e.at
                    access.place.nameEnd = t.end
                case .value(let v):
                    open = v.end
                    access.place.nameAt = e.at
                    access.place.nameEnd = e.end
                case .name(let n), .implicit(let n), .method(_, let n):
                    open += writtenName(plainMessage(n)).count
                }
                // A closure without parentheses before it.
                if let a = args.first, isTrailingClosure(a), a.value.at == open + 1 {
                    open += 1
                }
                access.place.callAt = e.at
                access.place.callEnd = e.end
                access.place.callArgs = open
            }
        }
        return around
    }

    // The type whose static property (or, for a global of another file, the
    // hidden type whose) the variable `n` is.
    func staticOwner(_ n: String) -> String? {
        for k in 1..<scopes.count where scopes[k][n] != nil {
            return nil
        }
        if let s = staticCtx {
            let holder = staticHolder(s, n)
            if structs[holder]!.statics[n] != nil {
                return holder
            }
        }
        if scopes[0][n] == nil && structs[globalsEnum]?.statics[n] != nil {
            return globalsEnum
        }
        return nil
    }

    // Notes the use of the name `n`, if it is a member of the type around
    // it.
    func useName(_ n: String) {
        if !access.checks && choice.names.isEmpty {
            return
        }
        for k in 1..<scopes.count where scopes[k][n] != nil {
            return
        }
        if let s = selfType {
            if fieldNamed(structs[s]!, n) != nil {
                useStored(s, "getter", n, access.at)
                return
            }
            if let g = getterNamed(s, n) {
                use(g, access.at)
                return
            }
        }
        if let s = staticCtx {
            useStatic(s, n)
        }
    }

    // Notes the use of the static property `n` of type `s`.
    func useStatic(_ s: String, _ n: String) {
        if !access.checks && choice.names.isEmpty {
            return
        }
        let holder = staticHolder(s, n)
        if structs[holder]!.statics[n] != nil {
            useStored(holder, "staticGetter", n, access.at)
        } else if let g = structs[s]!.staticGetters.first(where: { $0.name == n }) {
            use(g)
        }
    }

    // `e0` with what it stands for in place of what is only another way to
    // write it. (A function of its own to keep the frame of `exprType` small.)
    mutating func prepared(_ e0: Expr) throws -> Expr {
        var e = try withTypes(withKeyPaths(magic(hasNested ? qualifyNested(e0) : e0)))
        e = withOwnMember(withMatchMember(withDynamicMember(e)))
        if functionSubscripts, let call = staticSubscript(e) {
            e = call
        }
        if getterMethods {
            e = calledGetter(e)
        }
        if callableTypes {
            e = try calledValue(e)
        }
        // `Box<Int>.make()`, `Either<Int, String>.left(1)`: the members of
        // a generic type instance.
        switch e.kind {
        case .member(let base, let m):
            if case .typeExpr(let t) = base.kind {
                let bt = try resolveValue(t)
                try instantiateExtended(bt)
                guard let n = memberOwner(bt) else {
                    throw CheckError(
                        message: "type '\(display(bt))' cannot be used as a value here", at: base.at, end: base.end)
                }
                e = .member(.name(n), m)
            } else if usesExtensions, case .name(let n) = base.kind, let t = param(n) {
                // (`T.zero`, where `T` is `Int?`.)
                try instantiateExtended(t)
            }
        case .call(let callee, let args):
            if usesExtensions, case .method(let recv, _) = callee, case .name(let n) = recv.kind, let t = param(n) {
                try instantiateExtended(t)
            }
            if case .method(let recv, let m) = callee, case .typeExpr(let t) = recv.kind {
                let bt = try resolve(t)
                try instantiateExtended(bt)
                if m != "allocate" || !isPointer(bt), let n = memberOwner(bt) {
                    e = .call(.method(.name(n), m), args)
                } else if case .pointer = bt {
                    // `UnsafeMutablePointer<T>.allocate(...)` is built in.
                } else if m == "init" {
                    // `[Int].init(repeating: 0, count: 3)`
                    e = Expr(kind: .call(.type(t), args)).placed(like: e)
                } else {
                    throw CheckError(
                        message: "type '\(display(bt))' cannot be used as a value here", at: recv.at, end: recv.end)
                }
            }
        default:
            break
        }
        if !implicitNames.isEmpty {
            e = withForced(e)
        }
        return e
    }

    // `let x: T = { ... return y }()`: the closure, which gives a `T`, if it
    // can.
    func madeByClosure(_ f: Expr, _ expected: Ty?) -> Expr? {
        guard let t = expected, !same(t, .void), case .closure(let written) = f.kind, written.ret == nil, written.params.isEmpty else {
            return nil
        }
        var c = written
        c.ret = self.written(t).placed(f.at, end: f.end)
        let made = Expr(kind: .closure(c), at: f.at, nameAt: f.nameAt, end: f.end)
        var trial = self
        return (try? trial.expr(made, nil)) == nil ? nil : made
    }

    // `let x: T = .start.next()`: the chain starts with a member of the type
    // that it gives, `T.start`.
    func implicitChain(_ e: Expr, _ t: Ty) -> Expr? {
        switch e.kind {
        case .implicitMember, .call(.implicit, _), .paren:
            return nil
        default:
            break
        }
        if !isImplicitMember(e) {
            return nil
        }
        if let n = memberOwner(t) {
            return chainOf(e, n)
        }
        switch t {
        case .bool, .string, .character:
            return chainOf(e, display(t))
        default:
            return isNumeric(t) ? chainOf(e, display(t)) : nil
        }
    }

    mutating func exprType(_ e0: Expr, _ expected: Ty?) throws -> Ty {
        if !resumedName.isEmpty, noteResumed(e0) {
            return .void
        }
        if let t = try ownOrBuiltin(e0, expected) {
            return t
        }
        let e = try prepared(e0)
        var expected = expected
        if let t = expected, case .unknown = t {
            expected = nil
        }
        // A literal's context looks through optionals.
        let plain = withoutOptionals(expected)
        if let t = plain, let chain = conformingStatic(e, t) ?? implicitChain(e, t) {
            let given = try expr(chain, expected)
            rewrite = Rewrite(depth: exprDepth, expr: chain, expected: expected)
            return given
        }
        if let made = ownInterpolation(e, plain) {
            let t = try expr(made, expected)
            rewrite = Rewrite(depth: exprDepth, expr: made, expected: expected)
            return t
        }
        if let t = plain, let made = try ownLiteral(e, isNilLiteral(e) ? expected! : t) {
            return made
        }
        if let t = plain, let made = try asAnyHashable(e, t) {
            return made
        }
        if let made = try madeKeyPath(e, expected) {
            let t = try expr(made, expected)
            rewrite = Rewrite(depth: exprDepth, expr: made, expected: expected)
            return t
        }
        if let touched = touchingDefault(e) {
            let t = try expr(touched, expected)
            rewrite = Rewrite(depth: exprDepth, expr: touched, expected: expected)
            return t
        }
        if let made = try regexContent(e) {
            let t = try expr(made, expected)
            rewrite = Rewrite(depth: exprDepth, expr: made, expected: expected)
            return t
        }
        if let tuple = try regexTuple(e, expected) {
            let t = try expr(tuple, expected)
            rewrite = Rewrite(depth: exprDepth, expr: tuple, expected: expected)
            return t
        }
        if let t = try makeStream(e) {
            return t
        }
        if let named = try withInstance(e, expected) {
            let t = try expr(named, expected)
            rewrite = Rewrite(depth: exprDepth, expr: named, expected: expected)
            return t
        }
        if let want = expected, case .array = want, stepsLazily(e) {
            // The `map` that gives an array is the one of all sequences.
            // (`elements` needs nothing of what is expected.)
            let steps = Expr.member(e, "elements").placed(like: e)
            let all = Expr.call(.name("Array"), [unlabeled(steps)]).placed(like: e)
            let t = try expr(all, expected)
            rewrite = Rewrite(depth: exprDepth, expr: all, expected: expected)
            return t
        }
        if let t = try hashing(e) {
            return t
        }
        if let t = try printTo(e) {
            return t
        }
        if let t = try debugging(e, expected) {
            return t
        }
        switch e.kind {
        case .call(let callee, let args):
            callDepth += 1
            defer { callDepth -= 1 }
            if isEndlessZip(callee, args) {
                return try redirect(.name("__tsZipFrom"), args, expected)
            }
            lastCall = nil
            let t = try call(callee, args, expected)
            if let r = lastCall, r.depth != callDepth {
                // Only an argument's.
                lastCall = nil
            }
            return t
        case .closure(let c):
            return try closure(c, expected)
        case .checked(let i):
            return checkedTypes[i]
        case .tryExpr(let kind, let inner):
            tryDepth += 1
            if kind != "plain" {
                throwCtx.append(ThrowCtx(kind: "doAll"))
            }
            var want = expected
            if kind == "optional" {
                want = nil
                if let t = expected {
                    want = optionalInner(t)
                }
            }
            let r: Ty
            do {
                r = try expr(inner, want)
            } catch {
                if kind != "plain" {
                    throwCtx.removeLast()
                }
                tryDepth -= 1
                throw error
            }
            if kind != "plain" {
                throwCtx.removeLast()
            }
            tryDepth -= 1
            if kind == "optional" {
                if case .null = r {
                    throw CheckError(message: "'nil' requires a contextual type", at: inner.at, end: inner.end)
                }
                if case .void = r, isChain(inner) {
                    return .optional(unitType)
                }
                if optionalInner(r) != nil {
                    return r
                }
                return .optional(asValue(r))
            }
            return r
        case .awaitExpr(let inner), .asyncLet(let inner):
            awaitDepth += 1
            defer { awaitDepth -= 1 }
            return try expr(inner, expected)
        default:
            return try plainType(e, expected, plain)
        }
    }

    // The type of an expression other than those that calls and closures nest
    // in: `exprType` calls itself through those, so its frame is kept small.
    // `plain` is `expected` without optionals.
    mutating func plainType(_ e: Expr, _ expected: Ty?, _ plain: Ty?) throws -> Ty {
        switch e.kind {
        case .int(let v):
            var t = Ty.int
            if let p = plain, isNumeric(p) {
                t = p
            }
            if let info = intInfo(t), info.0 < 64 || !info.1 {
                let bits = info.0
                let signed = info.1
                if !signed && v < 0 {
                    throw CheckError(
                        message: "negative integer '\(v)' overflows when stored into unsigned type '\(display(t))'")
                }
                let hi = bits == 64 ? Int.max : (signed ? (1 << (bits - 1)) - 1 : (1 << bits) - 1)
                let lo = signed ? -(1 << (bits - 1)) : 0
                if v > hi || v < lo {
                    throw CheckError(message: "integer literal '\(v)' overflows when stored into '\(display(t))'")
                }
            }
            return t
        case .bigInt(let v):
            var t = Ty.int
            if let p = plain, isNumeric(p) {
                t = p
            }
            // Only `UInt64` and `UInt` hold values above `Int.max`.
            let fits = !v.hasPrefix("-") && v.count < 20 || (v.count == 20 && v <= "18446744073709551615")
            if let (_, signed) = intInfo(t), !signed, v.hasPrefix("-") {
                throw CheckError(
                    message: "negative integer '\(v)' overflows when stored into unsigned type '\(display(t))'")
            }
            if intInfo(t) != nil && !(fits && (same(t, .sized("UInt64")) || same(t, .sized("UInt")))) {
                throw CheckError(message: "integer literal '\(v)' overflows when stored into '\(display(t))'")
            }
            return t
        case .float:
            if let p = plain, same(p, .sized("Float")) {
                return p
            }
            return .double
        case .bool:
            return .bool
        case .null:
            if let t = expected, optionalInner(t) != nil {
                return t
            }
            return .null
        case .str(let pieces):
            if let t = plain, same(t, .named("Unicode.Scalar")), pieces.count == 1, case .lit(let text) = pieces[0] {
                // `let u: Unicode.Scalar = "a"`: a one-scalar literal.
                if text.unicodeScalars.count != 1 {
                    throw CheckError(message: "a 'Unicode.Scalar' literal must hold exactly one scalar")
                }
                return t
            }
            if let t = plain, same(t, .character), isStrLiteral(e) {
                // A Character literal: exactly one grapheme cluster.
                var text = ""
                for p in pieces {
                    if case .lit(let l) = p {
                        text += l
                    }
                }
                if Array(text).count != 1 {
                    throw CheckError(message: "cannot convert value of type 'String' to specified type 'Character'")
                        .noted("a Character literal holds exactly one character")
                }
                return .character
            }
            for p in pieces {
                switch p {
                case .interp(let x):
                    _ = try expr(x, nil)
                default:
                    break
                }
            }
            return .string
        case .selfRef:
            // `self` captured weakly, or bound by `guard let self = self`.
            var k = scopes.count - 1
            while k >= 1 {
                if scopes[k]["self"] != nil {
                    return try expr(.name("self"), expected)
                }
                k -= 1
            }
            guard let s = selfType else {
                try checkOuter("self", e.at, e.end)
                throw CheckError(message: "cannot find 'self' in scope; 'self' is only available in methods")
            }
            try checkSelfSet("", "", access.nameAt)
            try selfCapture()
            return selfTypeOf(s)
        case .name(let n):
            if n == nothingName, let any = expected {
                return any
            }
            useName(n)
            try checkOuter(n, e.at, e.end)
            switch lookup(n) {
            case .variable(let v):
                try noteCapture(n, v)
                if !v.asyncLet.isEmpty {
                    try asyncOp("call")
                    if v.asyncLet == "async throws" {
                        try tryMarked(anyError)
                    }
                }
                return v.ty
            case .selfField(let t):
                if nonisolatedCtx {
                    return try expr(.member(.selfRef, n), expected)
                }
                if case .named(let s) = t, structs[s] == nil {
                    // `span` in an extension of `Array`.
                    return try expr(.member(.selfRef, n), expected)
                }
                try checkSelfSet("property access", n, access.nameAt)
                try selfCapture()
                return t
            case .none:
                break
            }
            // A local function used as a value: a closure that calls it.
            let locals = localFuncs(n)
            if !locals.isEmpty {
                return try localFuncValue(n, locals, plain)
            }
            // `rawValue` inside an enum with raw values means `self.rawValue`.
            if n == "rawValue", let st = selfType, let rt = structs[st]!.rawType {
                return rt
            }
            // A function used as a value.
            try useLibrary(n)
            if let sig = funcValue(n, plain) {
                if sig.owned.contains(true) {
                    throw CheckError(
                        message:
                        "functions with 'consuming' parameters of noncopyable types cannot be used as values yet ('\(n)')")
                }
                let effects = effectsOf(sig.isAsync, sig.throwsType != nil, sig.throwsType)
                if access.recording {
                    choice.note(sig.name, access.at, sig.decl)
                }
                return .function(sig.valueParams, sig.ret, effects)
            }
            throw unknownName(n)
        case .paren(let inner):
            return try expr(inner, expected)
        case .unary(let op, let inner):
            if let t = try ownOperation(e, expected) {
                return t
            }
            let t = try expr(inner, expected)
            var ok = false
            switch op {
            case "-":
                ok = isFloat(t) || intInfo(t)?.1 == true
            case "!":
                ok = display(t) == "Bool"
            case "~":
                ok = isInteger(t)
            default:
                throw Unsupported(what: "operator \(op)")
            }
            if !ok {
                throw CheckError(
                    message: "unary operator '\(op)' cannot be applied to an operand of type '\(display(t))'")
            }
            return t
        case .binary(let op, let l, let r):
            if let t = try ownOperation(e, expected) {
                return t
            }
            return try binary(op, l, r, expected)
        case .ternary(let c, let a, let b):
            try cond(c)
            // A literal or an implicit member (`big ? 1 : size`) is what the
            // other one is, unless both fit what is wanted.
            let at: Ty
            let bt: Ty
            if takesType(a) && (!takesType(b) || isEmptyLiteral(a) && !isEmptyLiteral(b)) {
                bt = try expr(b, expected)
                var fits = expected.map { convertible(bt, $0) } ?? false
                if case .null = bt {
                    fits = expected != nil
                }
                at = try expr(a, fits ? expected : bt)
            } else {
                let first = try expr(a, expected)
                let fits = expected.map { !takesType(b) || convertible(first, $0) } ?? false
                bt = try expr(b, fits ? expected : first)
                // `big ? 1 : 2.5`
                at = same(first, .int) && isFloat(bt) && isLiteral(a) ? try expr(a, bt) : first
            }
            if let w = expected, convertible(at, w) && convertible(bt, w) {
                noteErased(at, w)
                noteErased(bt, w)
                return w
            }
            if same(at, bt) {
                return at
            }
            if case .null = bt {
                return optionalInner(at) != nil ? at : .optional(at)
            }
            if case .null = at {
                return optionalInner(bt) != nil ? bt : .optional(bt)
            }
            if convertible(bt, at) {
                try convert(bt, at, b)
                return at
            }
            if convertible(at, bt) {
                try convert(at, bt, a)
                return bt
            }
            throw CheckError(
                message: "result values in '? :' expression have mismatching types '\(display(at))' and '\(display(bt))'")
        case .coalesce(let l, let r):
            try operatorTry(l, r)
            let lt = try value(l, expected.map { .optional($0) })
            guard let inner = optionalInner(lt) else {
                throw CheckError(
                    message: "left side of nil coalescing operator '??' has non-optional type '\(display(lt))'", at: l.at, end: l.end)
            }
            let rt = try expr(r, inner)
            if same(rt, lt) {
                return lt
            }
            try convert(rt, inner, r)
            return inner
        case .force(let inner):
            var hint: Ty? = nil
            if let t = expected {
                hint = .optional(t)
            }
            let t = try expr(inner, hint)
            guard let i = optionalInner(t) else {
                throw CheckError(message: "cannot force unwrap value of non-optional type '\(display(t))'")
            }
            return i
        case .array(let elems):
            if let t = plain, case .named(let n) = t, let r = try arrayLiteral(elems, n) {
                return r
            }
            let elem: Ty
            if let t = plain, let h = arrayElem(t) {
                for x in elems {
                    try exprOf(x, h)
                }
                elem = h
            } else if elems.isEmpty {
                throw CheckError(message: "empty collection literal requires an explicit type")
            } else {
                elem = try unifyElements(elems, e.at)
            }
            return .array(elem)
        case .dict(let keys, let values):
            let k: Ty
            let v: Ty
            if let t = plain, case .dict(let hk, let hv) = t {
                for i in 0..<keys.count {
                    try exprOf(keys[i], hk)
                    try exprOf(values[i], hv)
                }
                k = hk
                v = hv
            } else if keys.isEmpty {
                throw CheckError(message: "empty collection literal requires an explicit type")
            } else {
                k = try unifyElements(keys, e.at)
                v = try unifyElements(values, e.at, k)
            }
            if !isHashable(k) {
                throw CheckError(message: "type '\(display(k))' does not conform to protocol 'Hashable'")
            }
            return .dict(k, v)
        case .subscriptDefault(let base, let key, let dflt):
            let bt = try expr(base, nil)
            guard case .dict(let k, let v) = bt else {
                if case .named = bt, ownMembers[ownDefault] == true {
                    // Of a type of the program: a subscript with two arguments.
                    let index = Expr.tuple(["", "default"], [key, dflt]).placed(like: e)
                    return try replaced(Expr.subscriptExpr(base, index).placed(like: e), expected)
                }
                throw CheckError(message: "value of type '\(display(bt))' has no subscript with 'default:'")
            }
            try exprOf(key, k)
            try exprOf(dflt, v)
            return v
        case .subscriptExpr(let base, let index):
            if let (callee, args) = try superSubscript(e, superGetter) {
                try checkSelfSet("property access", "subscript", base.at)
                return try redirect(callee, args, nil)
            }
            if case .call(let c, let bounds) = index.kind, case .name(let m) = c, m.hasPrefix("__tsSliceIndex") {
                if plainExpr(base), let bt = try? expr(base, nil),
                    extendableName(bt) != nil || (!extendedGenerics.isEmpty && genericParts(bt) != nil)
                {
                    if let range = rangeIndex(index, bounds), let sig = try extensionSubscript(bt, range) {
                        rewrite = Rewrite(depth: exprDepth, expr: .subscriptExpr(base, range), expected: nil)
                        return sig.ret
                    }
                    if case .string = bt {
                        return try stringSlice(bounds)
                    }
                }
                let bt = try expr(base, nil)
                if same(bt, .string) {
                    throw CheckError(
                        message:
                        "'subscript(_:)' is unavailable: cannot subscript String with an integer range, use a String.Index range instead"
                    )
                }
                guard let call = arraySlice(bt, base, bounds) ?? collectionSlice(bt, base, bounds) else {
                    return try typeSlice(bt, base, index, bounds)
                }
                // It is not the call around it.
                callDepth += 1
                defer { callDepth -= 1 }
                return try redirect(.name(call.0), call.1, nil)
            }
            let bt = try expr(base, keysOfIndex(base, index))
            if case .pointer(let pt, _) = bt {
                try exprOf(index, .int)
                return pt
            }
            if usesExtensions {
                try instantiateExtended(bt)
            }
            if functionSubscripts, let t = try functionSubscript(bt, base, index, expected) {
                return t
            }
            if case .named(let n) = bt, hasSubscript(n) {
                return try userSubscript(n, index).ret
            }
            if let sig = try extensionSubscript(bt, index) {
                return sig.ret
            }
            if case .existential(let ps) = bt {
                let args = subscriptArgs(index)
                access.place.nameAt = e.at
                access.place.nameEnd = e.end
                guard let sig = try openedMember(ps, "subscript", args.map { $0.label }, args) else {
                    throw CheckError(message: "value of type '\(display(bt))' has no subscripts", at: e.at, end: e.end)
                }
                return try redirectOpened(sig, base, args, expected)
            }
            if case .dict(let k, let v) = bt {
                try exprOf(index, k)
                lastSubscript = nil
                return .optional(v)
            }
            guard let elem = arrayElem(bt) else {
                if same(bt, .string) {
                    if let t = try? expr(index, nil), let part = stringPart(t) {
                        return part == "__tsStrCharAt" ? .character : .named("Substring")
                    }
                    throw CheckError(message: "'subscript(_:)' is unavailable: cannot subscript String with an Int")
                }
                throw CheckError(message: "value of type '\(display(bt))' has no subscripts")
            }
            let it = try expr(index, .int)
            if conforms(it, "RangeExpression") {
                // A range that is a value: `a[r]`.
                return try redirectValue(.name("__tsSliceBy"), [unlabeled(base), unlabeled(index)], nil)
            }
            if !same(it, .int) {
                throw CheckError(
                    message: "cannot convert value of type '\(display(it))' to expected argument type 'Int'",
                    at: index.at, end: index.end)
            }
            lastSubscript = nil
            return elem
        case .member(let base, let field):
            // `T.Magnitude.max`
            if let t = magnitudeNamed(base) {
                return try replaced(Expr.member(.name(display(t)), field), expected)
            }
            switch base.kind {
            case .name(let n):
                // `Int.max`, `Double.pi`, ...
                if !isVariable(n), let nt = numberNamed(n), !hasStatic(swiftTypeName(nt), field) {
                    return try numberMember(nt, field)
                }
                if n == "super" && !isVariable(n) {
                    let p = try superclassOfSelf()
                    try checkSelfSet("property access", field, access.nameAt)
                    if getterNamed(p, field) != nil {
                        return try redirect(.method(base, superGetter + field), [], nil)
                    }
                    // An inherited stored property is the same as `self.x`.
                    if let f = fieldNamed(structs[p]!, field), let t = f.ty {
                        useStored(p, "getter", field, access.nameAt)
                        return t
                    }
                    throw CheckError(message: "value of type '\(p)' has no member '\(field)'", at: namePlace)
                }
                if let t = typeNamed(base) {
                    if let v = staticMember(t, field) {
                        useStatic(t, field)
                        return v.ty
                    }
                    return try caseRef(t, structs[t]!, field)
                }
                if n == "Task" && (field == "currentPriority" || field == "basePriority") && !userTask && !isVariable(n) {
                    return try redirectValue(.name("__tsTaskPriority"), [], nil)
                }
                if n == "Task" && field == "isCancelled" && !userTask && !isVariable(n) {
                    return try redirectValue(.name("__tsTaskIsCancelled"), [], nil)
                }
            default:
                break
            }
            let outer = starting.unset
            if !starting.unset.isEmpty, case .selfRef = base.kind {
                try checkSelfSet("property access", field, access.nameAt)
                starting.unset = []
            }
            let bt = try expr(base, nil)
            starting.unset = outer
            if isTextMember(bt, field) {
                let text = Expr.member(checked(.string, substringText(base)), field).placed(like: e)
                let t = try expr(text, expected)
                rewrite = Rewrite(depth: exprDepth, expr: text, expected: expected)
                return t
            }
            if let g = try extensionGetter(bt, field) {
                use(g)
                return g.ret
            }
            if field == "description", extendableName(bt) != nil {
                return .string
            }
            if field == "description" && (genericParts(bt)?.0 ?? "Optional") != "Optional" {
                return try redirect(.name("String"), [Arg(label: "describing", value: base)], nil)
            }
            // The bytes and the scalars, as arrays (Swift's views, copied).
            if field == "utf8" && same(bt, .string) {
                return .array(.sized("UInt8"))
            }
            if field == "unicodeScalars" && (same(bt, .string) || same(bt, .character)) {
                return .array(.named("Unicode.Scalar"))
            }
            if field == "mutableSpan", let elem = arrayElem(bt) ?? inlineElem(bt) {
                let place = access.nameAt
                if declaredSpan != noPlace - 1, declaredSpan != place || place == noPlace, try inObject(base) {
                    throw CheckError(
                        message: "a 'MutableSpan' of an object's property must be the initial value of a variable",
                        at: namePlace)
                        .noted("declare one, as in 'var span = object.array.mutableSpan'")
                }
                try checkAssignable(base, "pass immutable")
                return try genericType("MutableSpan", [elem])
            }
            if let t = try libraryMember(bt, base, field) {
                return t
            }
            if case .pointer(let pt, _) = bt {
                if field != "pointee" || same(pt, .void) {
                    throw CheckError(message: "value of type '\(display(bt))' has no member '\(field)'", at: namePlace)
                }
                return pt
            }
            switch bt {
            case .character:
                switch field {
                case "isLetter", "isNumber", "isWhitespace", "isUppercase", "isLowercase", "isPunctuation", "isASCII",
                        "isNewline":
                    return .bool
                case "wholeNumberValue":
                    return .optional(.int)
                case "asciiValue":
                    return .optional(.sized("UInt8"))
                default:
                    throw CheckError(message: "value of type 'Character' has no member '\(field)'", at: namePlace)
                }
            case .string:
                switch field {
                case "count":
                    return .int
                case "isEmpty":
                    return .bool
                case "first", "last":
                    return .optional(.character)
                default:
                    throw CheckError(message: "value of type 'String' has no member '\(field)'", at: namePlace)
                }
            case .array(let elem):
                switch field {
                case "count", "__capacity":
                    return .int
                case "isEmpty":
                    return .bool
                case "first", "last":
                    return .optional(elem)
                default:
                    let error = CheckError(
                        message: "value of type '\(display(bt))' has no member '\(field)'", at: namePlace)
                    throw arrayMethods.contains(field) ? error.noted(methodNote(field)) : error
                }
            case .existential(let ps):
                noteMember(ps, field, nil, access.nameAt)
                if let sig = try existentialMember(ps, field, "getter", []) {
                    return sig.ret
                }
                guard let sig = try openedMember(ps, field, nil) else {
                    throw try noExistentialMember(ps, field, "getter")
                }
                return try redirectOpened(sig, base, [], expected)
            case .optional:
                throw CheckError(
                    message: "value of optional type '\(display(bt))' must be unwrapped to refer to member '\(field)'", at: namePlace)
                    .noted("use '?.' to access the member only when the value is not nil")
            case .dict(let k, let v):
                switch field {
                case "count":
                    return .int
                case "isEmpty":
                    return .bool
                case "keys":
                    return .array(k)
                case "values":
                    return .array(v)
                default:
                    throw CheckError(message: "value of type '\(display(bt))' has no member '\(field)'", at: namePlace)
                }
            case .tuple(let labels, let ts):
                guard let k = labels.firstIndex(of: field) else {
                    throw CheckError(
                        message: "value of tuple type '\(display(bt))' has no member '\(field)'", at: namePlace)
                }
                return ts[k]
            case .named(let s):
                if instanceWork.contains(where: { $0.name == s }), structs[s]!.fields.contains(where: { $0.ty == nil })
                    || fieldNamed(structs[s]!, field) == nil && getterNamed(s, field) == nil
                {
                    // Its fields without a type annotation are still to infer.
                    try finishInstances()
                }
                if let g = getterNamed(s, field, on: base) {
                    use(g)
                    return g.ret
                }
                if let rt = structs[s]!.rawType, field == "rawValue" {
                    return rt
                }
                if let f = fieldNamed(structs[s]!, field), let t = f.ty {
                    useStored(s, "getter", field, access.nameAt)
                    if foreignActor(bt) {
                        if assignTarget {
                            throw CheckError(
                                message: "actor-isolated property '\(field)' can not be mutated from outside the actor", at: namePlace)
                                .noted("add a method to the actor that changes it")
                        }
                        if f.mutable && nonisolatedCtx && selfType == s && !(asyncCtx.last ?? true) {
                            throw CheckError(
                                message:
                                "actor-isolated property '\(field)' can not be referenced from a nonisolated context", at: namePlace)
                        }
                        if f.mutable {
                            try asyncOp("actor-isolated property access")
                        }
                    }
                    return t
                }
                let error = CheckError(message: "value of type '\(s)' has no member '\(field)'", at: namePlace)
                throw structs[s]!.methods.contains(where: { $0.name == field }) ? error.noted(methodNote(field)) : error
            default:
                break
            }
            throw CheckError(message: "value of type '\(display(bt))' has no member '\(field)'", at: namePlace)
        case .cast(let given, "as", let target) where isOpaqueRef(target):
            // `let shape: some Shape = Square()` (see the parser).
            let t = try replaced(given, nil)
            try checkOpaque("some", target, t, given.at, given.end)
            return t
        case .cast(let given, let kind, let target):
            var (value, ty) = (given, target)
            if kind == "as" {
                (ty, value) = try bindUnbound(ty, value)
            }
            let t = try resolveValue(ty)
            if kind == "as" {
                if case .named("NSError") = t, let from = try? expr(value, nil), becomesFoundationError(from, t) {
                    return try redirectValue(.name("__tsNSError"), [unlabeled(value)], expected)
                }
                if let f = try stringCast(value, t) {
                    return try redirectValue(.name(f), [unlabeled(value)], expected)
                }
                // `x as T` only converts: literals, upcasts, optional wrapping.
                let vt = try expr(value, t)
                noteErased(vt, t)
                if !convertible(vt, t) {
                    if let inner = optionalInner(vt), isImplicit(value, t), convertible(inner, t) {
                        return t
                    }
                    let error = CheckError(
                        message: "cannot convert value of type '\(display(vt))' to type '\(display(t))' in coercion")
                    let from = optionalInner(vt) ?? vt
                    if isClass(from) && isClass(t) && upcastable(t, from) {
                        throw error.noted("use 'as!' to force a downcast, or 'as?' to try one")
                    }
                    throw error
                }
                try checkCollection(vt, t, value)
                return t
            }
            let vt = try expr(value, nil)
            if otherCast(value, kind, ty, vt, t, e) != nil {
                let source = checked(vt, value)
                return try expr(otherCast(source, kind, ty, vt, t, e)!, expected)
            }
            if typeParams["__X"] == nil, let made = try classTypeCast(checked(vt, value), vt, t, kind, e) {
                return try replaced(made, expected)
            }
            if case .existential(let ps) = vt {
                var between = false
                // (See `castElements` and `asAny`.)
                if typeParams["__X"] == nil || isParen(value) {
                    if case .existential = t {
                        between = true
                    } else {
                        let asks = kind != "as!" || isCollection(t) || isNamePattern(value)
                            || (saysAsAny && access.isUser(e.at)) || (isNumeric(t) && structs["__JSONNumber"] != nil)
                        between = ps.isEmpty && asks && optionalInner(t) == nil
                    }
                }
                if between {
                    if case .existential = t {
                    } else {
                        try checkRelated(vt, t, e.at, e.end)
                    }
                    return try castBetween(e, value, kind, vt, t)
                }
                try checkCast(vt, t, e.at, e.end)
                return kind == "is" ? .bool : kind == "as?" ? .optional(t) : t
            }
            let from = optionalInner(vt) ?? vt
            guard case .named(let a) = from, case .named(let b) = t, structs[a]!.isClass, structs[b]!.isClass else {
                throw CheckError(
                    message:
                    "cannot cast from '\(display(vt))' to '\(display(t))': only class types can be cast for now")
            }
            if !isSubclass(a, b) && !isSubclass(b, a) {
                throw CheckError(
                    message: "cast from '\(display(vt))' to unrelated type '\(display(t))' always fails")
            }
            if kind == "is" {
                return .bool
            }
            if kind == "as?" {
                return .optional(t)
            }
            return t
        case .tuple(let labels, let elems):
            // Look through optionals: `(1, 2)` for a `(q: Int, r: Int)?`.
            var want = expected
            while let w = want, let inner = optionalInner(w) {
                want = inner
            }
            var hints: [Ty]? = nil
            var hintLabels: [String] = []
            if let w = want, case .tuple(let hl, let ht) = w, ht.count == elems.count {
                hints = ht
                hintLabels = hl
            }
            var ls: [String] = []
            var ts: [Ty] = []
            for k in 0..<elems.count {
                let hint = hints?[k]
                var t = try value(elems[k], hint)
                if let h = hint, convertible(t, h) {
                    noteErased(t, h)
                    t = h
                }
                switch t {
                case .null:
                    throw CheckError(message: "tuple element cannot have type '\(display(t))'", at: elems[k].at, end: elems[k].end)
                default:
                    break
                }
                ls.append(labels[k].isEmpty && hints != nil ? hintLabels[k] : labels[k])
                ts.append(t)
            }
            return .tuple(ls, ts)
        case .field(let base, let i):
            let bt = try expr(base, nil)
            guard case .tuple(_, let ts) = bt else {
                throw CheckError(message: "value of type '\(display(bt))' has no member '\(i)'")
            }
            if i >= ts.count {
                throw CheckError(message: "value of tuple type '\(display(bt))' has no member '\(i)'")
            }
            return ts[i]
        case .implicitMember(let name0):
            if let base = try optionalWith(name0, expected) {
                return try replaced(Expr.member(base, name0).placed(like: e), expected)
            }
            var name = name0
            if let w = plain {
                try instantiateExtended(w)
            }
            if access.shared[name0] != nil, let w = plain, let n = memberOwner(w), caseNamed(structs[n]!, name0) == nil {
                name = memberName(n, true, name0, nil, access.nameAt)
            }
            // `.none` where an optional is expected is `nil`.
            if name == "none", let want = expected, optionalInner(want) != nil {
                return want
            }
            if let w = plain, isNumeric(w), !hasStatic(swiftTypeName(w), name) {
                return try numberMember(w, name)
            }
            guard let w = plain, let n = memberOwner(w) else {
                throw CheckError(
                    message: "cannot infer contextual base in reference to member '\(name)'", at: namePlace)
            }
            // `.member` of a struct, class or enum type: a static property.
            if caseNamed(structs[n]!, name) == nil, let v = staticMember(n, name) {
                useStatic(n, name)
                return v.ty
            }
            return try caseRef(n, structs[n]!, name)
        case .inOut:
            throw CheckError(message: "'&' may only be used to pass an argument to inout parameter")
        case .bind(let inner):
            if optDepth == 0 {
                throw CheckError(message: "'?' must be followed by a call, member lookup, or subscript")
            }
            let t = try expr(inner, nil)
            guard let i = optionalInner(t) else {
                throw CheckError(message: "cannot use optional chaining on non-optional value of type '\(display(t))'")
            }
            return i
        case .optional(let inner):
            optDepth += 1
            let t: Ty
            do {
                t = try expr(inner, nil)
            } catch {
                optDepth -= 1
                throw error
            }
            optDepth -= 1
            if case .void = t {
                // (With this context, the value is used.)
                if let w = expected, let i = optionalInner(w), case .void = asResult(i) {
                    return w
                }
                return t
            }
            if optionalInner(t) != nil {
                return t
            }
            return .optional(t)
        case .consume(let inner):
            sawConsume = true
            let t = try expr(inner, expected)
            var ok = false
            switch inner.kind {
            case .name(let n):
                var i = scopes.count - 1
                while i >= 1 && !ok {
                    ok = scopes[i][n] != nil
                    i -= 1
                }
            case .selfRef:
                ok = true
            default:
                break
            }
            if !ok {
                throw CheckError(message: "'consume' can only be applied to a local variable or parameter")
            }
            return t
        default:
            throw Unsupported(what: "this expression")
        }
    }

    // The element type of `InlineArray` type `t`.
    func inlineElem(_ t: Ty) -> Ty? {
        if case .named(let n) = t, n.hasPrefix("InlineArray<"), let f = structs[n]!.fields.first, let ft = f.ty {
            return arrayElem(ft)
        }
        return nil
    }

    // Whether the place `e` is part of an object.
    mutating func inObject(_ e: Expr) throws -> Bool {
        switch e.kind {
        case .name(let n):
            if case .selfField = lookup(n) {
                return try inObject(.member(.selfRef, n))
            }
            return false
        case .member(let b, _):
            if typeNamed(b) != nil {
                return false
            }
            return isClass(try expr(b, nil)) ? true : try inObject(b)
        case .paren(let b), .subscriptExpr(let b, _), .field(let b, _):
            return try inObject(b)
        default:
            return false
        }
    }

    func lookupCase(_ n: String, _ info: StructInfo, _ name: String) throws -> CaseInfo {
        if info.isEnum, let c = caseNamed(info, name) {
            return c
        }
        throw CheckError(message: "type '\(n)' has no member '\(name)'", at: namePlace)
    }

    // `.case` or `Enum.case` without arguments.
    func caseRef(_ n: String, _ info: StructInfo, _ name: String) throws -> Ty {
        let c = try lookupCase(n, info, name)
        if !c.payload.isEmpty {
            throw CheckError(
                message: "enum case '\(name)' has associated values; construct it with '.\(name)(...)'", at: namePlace)
        }
        return .named(n)
    }

    // `.case(args)` or `Enum.case(args)`.
    mutating func caseCall(_ n: String, _ info: StructInfo, _ name: String, _ args: [Arg], _ labels: [String]) throws
        -> Ty
    {
        if name == interpolateName {
            let given = labelsText([String](labels.dropFirst()))
            var end = namePlace
            for a in args {
                end = max(end, a.value.end)
            }
            throw CheckError(
                message: "no 'appendInterpolation' accepts the argument labels '(\(given))'", at: namePlace, end: end)
        }
        let c = try lookupCase(n, info, name)
        if c.payload.isEmpty {
            throw CheckError(message: "enum case '\(name)' has no associated values", at: namePlace)
        }
        guard let args = c.filled(args) else {
            throw CheckError(
                message:
                "enum case '\(name)' expects arguments '(\(labelsText(c.labels)))', got '(\(labelsText(labels)))'")
        }
        for k in 0..<args.count {
            let t = try expr(args[k].value, c.payload[k])
            try convert(t, c.payload[k], args[k].value)
        }
        noteCall(args, c.payload, true)
        return .named(n)
    }

    mutating func binary(_ op: String, _ l: Expr, _ r: Expr, _ expected: Ty?) throws -> Ty {
        if op == "<<" || op == ">>" || op == "&<<" || op == "&>>" {
            var hint: Ty? = nil
            if let t = expected, isInteger(t) {
                hint = t
            }
            let lt = try expr(l, hint)
            let rt = try expr(r, nil)
            if !isInteger(lt) || !isInteger(rt) {
                throw CheckError(
                    message:
                    "binary operator '\(op)' cannot be applied to operands of type '\(display(lt))' and '\(display(rt))'"
                )
            }
            return lt
        }
        if ![
            "+", "-", "*", "/", "%", "==", "!=", "<", "<=", ">", ">=", "&&", "||", "&", "|", "^", "===", "!==", "&+", "&-",
            "&*",
        ]
            .contains(op)
        {
            throw Unsupported(what: "operator \(op)")
        }
        if op == "&&" || op == "||" {
            try operatorTry(l, r)
        }
        let comparison = ["==", "!=", "<", "<=", ">", ">=", "===", "!=="].contains(op)
        var hint: Ty? = nil
        if op == "&&" || op == "||" {
            hint = .bool
        } else if !comparison, let t = expected {
            hint = optionalInner(t) ?? t
        }
        var lt: Ty
        var rt: Ty
        if op == "+" || op == "-", let (time, duration) = clockOperands(l, r, hint) {
            return try replaced(.binary(op, time, duration), expected)
        }
        // An implicit member (`.north`) or a literal takes its type from the other side.
        let rightFirst =
            (givesNumber(l) && !givesNumber(r)) || (isStrLiteral(l) && !isStrLiteral(r))
            || (isArrayLiteral(l) && !isArrayLiteral(r)) || (isBoolLiteral(l) && !isBoolLiteral(r))
        if wantsContext(l) || (rightFirst && !wantsContext(r)) {
            rt = try expr(r, hint)
            // `opt == 2`, `s.first == "a"`: the literal takes the optional's
            // wrapped type.
            let rbase = givesNumber(l) || isStrLiteral(l) || isBoolLiteral(l) ? optionalInner(rt) ?? rt : rt
            let lchar = (same(rbase, .character) || same(rbase, .named("Unicode.Scalar"))) && isStrLiteral(l)
            let plain = plainOperand(op, l, rbase, true)
            lt = try expr(
                l, plain != nil ? plain : wantsContext(l) || isNumeric(rbase) || isArrayLiteral(l) || lchar
                    || ((op != "+" || !isSubstring(rbase)) && literalLabel(l, rbase) != nil) ? rt : hint)
        } else {
            lt = try expr(l, hint)
            let lbase = givesNumber(r) || isStrLiteral(r) || isBoolLiteral(r) ? optionalInner(lt) ?? lt : lt
            var own = (op != "+" || !isSubstring(lbase)) && literalLabel(r, lbase) != nil
            // `Money<USD>(5) == Money(5)`
            if case .named = lt, makesOfNumbers(r) || makesOpen(r) {
                own = true
            }
            let rchar = (same(lbase, .character) || same(lbase, .named("Unicode.Scalar"))) && isStrLiteral(r)
            let plain = plainOperand(op, r, lbase, false)
            rt = try expr(
                r, plain != nil ? plain : wantsContext(r) || (givesNumber(r) && isNumeric(lbase)) || isArrayLiteral(r) || rchar || own ? lt : hint)
        }
        if comparison {
            lt = valueType(l, lt)
            rt = valueType(r, rt)
        }
        if op == "==" || op == "!=", !isNilLiteral(l) && !isNilLiteral(r), comparesTypes(lt, rt) {
            let args = [unlabeled(l), unlabeled(r)]
            let equal = Expr.call(.name("__tsSameType"), args)
            return try replaced(op == "==" ? equal : Expr(kind: .unary("!", equal)), nil)
        }
        // An array and another sequence make an array.
        if op == "+" && (arrayElem(lt) == nil) != (arrayElem(rt) == nil) {
            let other = arrayElem(lt) == nil ? lt : rt
            if !display(other).hasPrefix("ArraySlice<") && conforms(other, "Sequence") {
                var a = checked(lt, l)
                var b = checked(rt, r)
                if arrayElem(lt) == nil {
                    a = Expr.call(.name("__tsCollect"), [unlabeled(a)]).placed(like: l)
                } else {
                    b = Expr.call(.name("__tsCollect"), [unlabeled(b)]).placed(like: r)
                }
                return try replaced(.binary(op, a, b), expected)
            }
        }
        // A key path and one that says less.
        if op == "==" || op == "!=", !same(lt, rt) {
            if pathFamily(lt) != nil, pathFamily(rt) != nil, let made = pathConversion(checked(lt, l), lt, rt) {
                return try replaced(.binary(op, made, checked(rt, r)), nil)
            }
            if pathFamily(lt) != nil, pathFamily(rt) != nil, let made = pathConversion(checked(rt, r), rt, lt) {
                return try replaced(.binary(op, checked(lt, l), made), nil)
            }
        }
        // `T.self == Int.self`
        if op == "==" || op == "!=", let a = metatypeOf(lt), let b = metatypeOf(rt) {
            rewrite = Rewrite(depth: exprDepth, expr: .bool(same(a, b) == (op == "==")), expected: nil)
            return .bool
        }
        if case .pointer = lt, let made = pointerOrder(op, l, r, lt, rt) {
            return try replaced(made, expected)
        }
        // Pointer arithmetic and identity.
        if case .pointer = lt {
            operands = (lt, rt)
            if (op == "+" || op == "-") && same(rt, .int) {
                return lt
            }
            if (op == "==" || op == "!=") && same(rt, lt) {
                return .bool
            }
            throw CheckError(
                message:
                "binary operator '\(op)' cannot be applied to operands of type '\(display(lt))' and '\(display(rt))'")
        }
        // Integer literals adapt to a floating-point type on the other side.
        if same(lt, .int) && isFloat(rt) && isLiteral(l) {
            lt = try expr(l, rt)
        } else if same(rt, .int) && isFloat(lt) && isLiteral(r) {
            rt = try expr(r, lt)
        } else if same(rt, .int) && isLiteral(r) && isDate(lt) {
            // `date + 60`
            rt = try expr(r, .double)
        }
        // `(2.5, 1) > (2, 0)`
        if case .tuple = lt, !same(lt, rt), let t = joinedNumbers(lt, rt) {
            if !same(lt, t) && plainExpr(l) {
                lt = try expr(l, t)
            }
            if !same(rt, t) && plainExpr(r) {
                rt = try expr(r, t)
            }
        }
        // `opt == nil`, `opt == value`: the other side becomes optional.
        if !same(lt, rt) && (op == "==" || op == "!=") {
            if optionalInner(lt) != nil && convertible(rt, lt) {
                rt = lt
            } else if optionalInner(rt) != nil && convertible(lt, rt) {
                lt = rt
            }
        }
        // `a === b` compares references of related classes (or optionals).
        if !same(lt, rt) && (op == "===" || op == "!==") {
            let anys = holdsObjects(optionalInner(lt) ?? lt) || holdsObjects(optionalInner(rt) ?? rt)
            if anys && isReference(lt) && isReference(rt) {
                operands = (lt, rt)
                return .bool
            }
            if convertible(rt, lt) {
                rt = lt
            } else if convertible(lt, rt) {
                lt = rt
            }
        }
        switch lt {
        case .null:
            switch rt {
            case .null:
                throw CheckError(message: "'nil' requires a contextual type")
            default:
                break
            }
        default:
            break
        }
        if usesExtensions {
            try instantiateExtended(lt)
            try instantiateExtended(rt)
        }
        if op == "+", let want = expected, arrayElem(want) != nil, isSlice(lt) || isSlice(rt) {
            let (a, b) = (arrayOfSlice(l, lt), arrayOfSlice(r, rt))
            let t = try binary(op, a, b, want)
            rewrite = Rewrite(depth: exprDepth, expr: .binary(op, a, b), expected: want)
            return t
        }
        var mixed: Ty? = nil
        if !same(lt, rt) {
            mixed = userOperator(op, lt, rt)
            if mixed == nil, let t = try textOperands(op, l, lt, r, rt, expected) {
                return t
            }
        }
        if !same(lt, rt) && mixed == nil && !relabeled(lt, rt) {
            throw CheckError(
                message:
                "binary operator '\(op)' cannot be applied to operands of type '\(display(lt))' and '\(display(rt))'"
            )
                .noted("tinyswift never converts numbers implicitly; use Int(x) or Double(x)")
        }
        operands = (lt, rt)
        // An operator function on a user type: `a == b` calls `T.==(a, b)`.
        var simpleEq = false
        if case .named(let n) = lt, op == "==" || op == "!=" {
            simpleEq = structs[n]!.isEnum
            for c in structs[n]!.cases where !c.payload.isEmpty {
                simpleEq = false
            }
        }
        if !simpleEq, let r = mixed ?? userOperator(op, lt, rt) {
            return r
        }
        if ["<", "<=", ">", ">=", "==", "!="].contains(op), case .tuple(_, let a) = lt, case .tuple(_, let b) = rt, a.count == b.count,
            a.count >= 2 && a.count <= 6
        {
            let less = op == "==" || op == "!=" ? "equal" : op.hasPrefix("<") ? "less" : "greater"
            let args = [checked(lt, l), checked(rt, r), .bool(op != "!=" && op.hasSuffix("="))].map { unlabeled($0) }
            return try redirectValue(.name("__Tuple_\(less)\(a.count)"), args, nil)
        }
        var ok = false
        switch op {
        case "+":
            ok = isNumeric(lt) || display(lt) == "String" || arrayElem(lt) != nil
        case "-", "*", "/":
            ok = isNumeric(lt)
        case "==", "!=":
            ok = equatable(lt) || (optionalInner(lt) != nil && (isNilLiteral(l) || isNilLiteral(r)))
        case "<", "<=", ">", ">=":
            ok = isNumeric(lt) || ["String", "Character", "Unicode.Scalar"].contains(display(lt))
        case "&&", "||":
            ok = display(lt) == "Bool"
        case "===", "!==":
            ok = isClass(optionalInner(lt) ?? lt) || holdsObjects(optionalInner(lt) ?? lt)
        default:
            ok = isInteger(lt)
        }
        if !ok {
            let error = CheckError(
                message: "binary operator '\(op)' cannot be applied to two '\(display(lt))' operands")
            if op == "%" && isFloat(lt) {
                throw error.noted(
                    "'%' is unavailable for Double; use truncatingRemainder(dividingBy:) (not yet supported)")
            }
            if case .named(let n) = lt, op == "==" || op == "!=" {
                throw error.noted(
                    isClass(lt) || isNoncopyableStruct(lt)
                        ? "use '\(op)=' to test whether two references point to the same object"
                        : "declare the conformance, as in 'struct \(n): Equatable', to get a synthesized '=='")
            }
            throw error
        }
        if comparison || op == "&&" || op == "||" {
            return .bool
        }
        return lt
    }

    mutating func checkArgs(_ args: [Arg], _ sig: Sig) throws {
        use(sig)
        let throwingArg = try checkArgsOnly(args, sig)
        var changed: [Expr] = []
        for a in args {
            if case .inOut = a.value.kind {
                changed.append(a.value)
            }
        }
        try closureOverlaps(changed, args, sig)
        if sig.isAsync {
            try asyncOp("call")
        }
        try callThrows(sig, throwingArg)
        lastCall = CallRecord(
            depth: callDepth, name: sig.name, args: args, params: sig.params, owned: sig.owned, escaping: sig.escaping,
            captures: sig.captures, consumingSelf: sig.consumingSelf, changesSelf: sig.isMutating, unique: sig.unique,
            sig: sig)
    }

    // Notes a call that takes ownership of its arguments (`owns`), or only
    // borrows them.
    mutating func noteCall(_ args: [Arg], _ params: [Ty], _ owns: Bool) {
        var owned: [Bool] = []
        for _ in args {
            owned.append(owns)
        }
        lastCall = CallRecord(depth: callDepth, name: "", args: args, params: params, owned: owned, escaping: [])
    }

    // The errors of a call: a `rethrows` function throws only if a
    // function argument does.
    mutating func callThrows(_ sig: Sig, _ throwingArg: Bool) throws {
        if let tt = sig.throwsType, !sig.isRethrows || throwingArg {
            try tryMarked(tt, passedOn: sig.isRethrows)
        }
    }

    // A call that throws `t`: it must be marked with `try`, and its errors
    // handled.
    // (`passedOn`: they may be those of a parameter of a `rethrows` function.)
    mutating func tryMarked(_ t: Ty, passedOn: Bool = true) throws {
        if tryDepth == 0 {
            throw CheckError(message: "call can throw but is not marked with 'try'")
                .noted("mark the call with 'try', or use 'try?' or 'try!'")
        }
        try thrownOK(t, true, passedOn: passedOn)
    }

    // `a && (try f())`: the right side of `&&`, `||` and `??` is evaluated
    // only sometimes, so Swift wants `try` before the whole expression.
    func operatorTry(_ l: Expr, _ r: Expr) throws {
        if tryDepth == 0 && exprThrows(r) {
            // The operator sits between the two sides, usually after a space.
            let place = r.at > l.end + 1 ? l.end + 1 : l.end
            throw CheckError(
                message: "operator can throw but expression is not marked with 'try'", at: place, end: place + 1)
                .noted("write 'try' before the whole expression")
        }
    }

    // Something that must be awaited (an async call, an actor-isolated
    // access, a task's value).
    func asyncOp(_ what: String) throws {
        if !(asyncCtx.last ?? true) {
            throw CheckError(message: "'async' \(what) in a function that does not support concurrency")
                .noted("mark the enclosing function 'async'")
        }
        if awaitDepth == 0 {
            throw CheckError(message: "expression is 'async' but is not marked with 'await'")
                .noted("\(what) is 'async'")
        }
    }

    // Whether `t` is an actor we are outside of.
    func foreignActor(_ t: Ty) -> Bool {
        if case .named(let n) = t, let info = structs[n] {
            return info.isActor && (nonisolatedCtx || selfType != n)
        }
        return false
    }

    // The argument `e` for a parameter of type `want`, where one of the two
    // is `inout` (the parameter, if `inout`).
    mutating func inoutArg(_ e: Expr, _ want: Ty, _ isInout: Bool) throws {
        guard case .inOut(let written) = e.kind else {
            throw CheckError(
                message: "passing value of type '\(display(want))' to an inout parameter requires explicit '&'", at: e.at,
                end: e.end)
        }
        let inner = withForced(written)
        var t = try expr(inner, want)
        if !same(t, want), let u = optionalInner(t), isImplicit(inner) {
            t = u
        }
        if !isInout {
            throw CheckError(
                message: "'&' used with non-inout argument of type '\(display(t))'", at: e.at, end: e.end)
        }
        if !same(t, want) {
            throw CheckError(
                message:
                "inout argument could be set to a value with a type other than '\(display(t))'; use a value declared as type '\(display(want))' instead",
                at: inner.at, end: inner.end)
        }
        try checkAssignable(inner, "pass immutable")
    }

    // Checks the arguments of a call; the result is whether one of them is
    // a throwing function.
    mutating func checkArgsOnly(_ args: [Arg], _ sig: Sig) throws -> Bool {
        var throwingArg = false
        // Two `inout` arguments may not overlap (Swift's exclusivity rule):
        // distinct stored properties are fine, array elements are not.
        var paths: [[String]] = []
        var values: [Expr] = []
        for a in args {
            if case .inOut(let inner) = a.value.kind {
                paths.append(accessPath(inner))
                values.append(a.value)
            }
        }
        for i in 0..<paths.count {
            for j in (i + 1)..<paths.count where overlaps(paths[i], paths[j]) {
                throw CheckError(message: "overlapping accesses to '\(paths[i][0])'", at: values[j].at,
                    end: values[j].end)
                    .noted("pass a copy, or use a single inout argument")
            }
        }
        for k in 0..<args.count {
            let want = sig.params[k]
            let inout = k < sig.inouts.count && sig.inouts[k]
            if inout || isInoutExpr(args[k].value) {
                try inoutArg(args[k].value, want, inout)
                continue
            }
            if case .function = want, k < sig.escaping.count, !sig.escaping[k] {
                nonescapingArg = isClosureArg(args[k].value)
                escapes.lend(args[k].value)
            }
            let t: Ty
            do {
                t = try expr(args[k].value, want)
                nonescapingArg = false
            } catch {
                nonescapingArg = false
                throw error
            }
            // (The library's functions take a `Substring` for a `String`.)
            if !(isSubstring(t) && same(want, .string) && sig.name.hasPrefix("__")) {
                try convert(t, want, args[k].value, "in call to '\(sig.shown)'")
            }
            if case .null = args[k].value.kind {
            } else if case .function(_, _, let effects) = optionalInner(t) ?? t, throwsIn(effects) {
                throwingArg = true
            }
            if sig.externC, case .function = want, case .closure = args[k].value.kind {
                if lastClosureCaptured {
                    throw CheckError(
                        message: "a C function pointer cannot be formed from a closure that captures context",
                        at: args[k].value.at, end: args[k].value.end)
                }
            } else if sig.externC, case .function = want {
                var named = false
                if case .name(let n) = args[k].value.kind, case .none = lookup(n) {
                    let names = functionNames(n)
                    for f in funcs where names.contains(f.name) {
                        named = true
                    }
                }
                if !named {
                    throw CheckError(
                        message: "a C function pointer can only be formed from a reference to a 'func' or a literal closure",
                        at: args[k].value.at, end: args[k].value.end)
                        .noted("pass a function of type '\(display(want))' declared at the top level")
                }
            }
        }
        return throwingArg
    }

    // Whether values of `t` can be thrown.
    func isErrorType(_ t: Ty) -> Bool {
        switch t {
        case .existential(let ps):
            return ps.count == 1 && ps[0] == "Error"
        case .named(let n):
            return conformsTo(n, "Error")
        default:
            return extensionConforms(t, "Error")
        }
    }

    // Checks that an error of type `t` is handled or may propagate. `call`
    // tells a throwing call from a `throw` statement.
    mutating func thrownOK(_ thrown: Ty, _ call: Bool, passedOn: Bool = false) throws {
        var t = thrown
        var viaCatch = false
        var i = throwCtx.count - 1
        while i >= 0 {
            let c = throwCtx[i]
            if !viaCatch && (c.kind == "do" || c.kind == "doAll") {
                if let ft = c.ty, !same(ft, anyError), !same(ft, t) {
                    throw CheckError(
                        message: "thrown expression type '\(display(t))' cannot be converted to error type '\(display(ft))'")
                }
                // (A `throw` gives an `any Error`, a call what it throws.)
                noteThrown(call || c.ty != nil ? t : anyError, i)
            }
            i -= 1
            switch c.kind {
            case "top", "doAll":
                return
            case "do":
                // The catch clauses rethrow what they do not handle, of a type
                // that the end of the statement knows.
                t = anyError
                viaCatch = true
                if i >= 0, throwCtx[i].kind == "func", throwCtx[i].ty != nil, !rethrowing {
                    return
                }
            default:
                guard let ft = c.ty else {
                    if viaCatch {
                        throw CheckError(
                            message: "errors thrown from here are not handled because the enclosing catch is not exhaustive")
                    }
                    if call {
                        throw CheckError(message: "errors thrown from here are not handled")
                    }
                    throw CheckError(
                        message: "error is not handled because the enclosing function is not declared 'throws'")
                }
                if rethrowing && !passedOn {
                    throw CheckError(
                        message: (call ? "call can throw, but the error is not handled; " : "")
                            + "a function declared 'rethrows' may only throw if its parameter does")
                }
                if same(ft, anyError) || same(ft, t) {
                    return
                }
                // (An initializer `init?` only throws to return `nil`.)
                if display(ft) == noValue {
                    throw CheckError(
                        message: viaCatch
                            ? "errors thrown from here are not handled because the enclosing catch is not exhaustive"
                            : call
                            ? "errors thrown from here are not handled"
                            : "error is not handled because the enclosing function is not declared 'throws'")
                }
                throw CheckError(
                    message: "thrown expression type '\(display(t))' cannot be converted to error type '\(display(ft))'")
            }
        }
    }

    mutating func noteThrown(_ t: Ty, _ i: Int) {
        guard let all = throwCtx[i].caught else {
            throwCtx[i].caught = t
            return
        }
        if !same(all, t) {
            throwCtx[i].caught = anyError
        }
    }

    // Where `caughtTypes` has the type of the errors that `catches` see.
    func catchKey(_ catches: [CatchClause]) -> String {
        let bound = typeParams.map { "|\($0.key)=\(display($0.value))" }.sorted().joined()
        return "\(catches[0].at)\(bound)"
    }

    // What the `do` of the clauses `catches` says that it throws.
    mutating func thrownType(_ catches: [CatchClause]) throws -> Ty? {
        guard let tr = catches.first?.thrown else {
            return nil
        }
        return try errorNamed(tr)
    }

    // The type that `throws(E)` names.
    mutating func errorNamed(_ tr: TypeRef) throws -> Ty {
        if case .name(let n) = tr.kind {
            if n == "Error" && typeParams["Error"] == nil {
                return anyError
            }
            // A generic parameter checked with a stand-in type.
            if let ps = placeholders[splitFirstDot(n).0] {
                if n.contains(".") || protocolClosure(ps).contains("Error") {
                    return anyError
                }
                throw CheckError(
                    message: "thrown type '\(n)' does not conform to the 'Error' protocol", at: tr.at, end: tr.end)
            }
        }
        let t = try resolveValue(tr)
        if case .unknown = t {
            return t
        }
        if case .named("Never") = t {
            return t
        }
        if !isErrorType(t) {
            throw CheckError(
                message: "thrown type '\(display(t))' does not conform to the 'Error' protocol", at: tr.at, end: tr.end)
        }
        return t
    }

    // `do { ... } catch ... { ... }`.
    mutating func doCatch(_ body: [Stmt], _ catches: [CatchClause]) throws {
        let exhaustive = catchesAll(catches)
        let wants = try thrownType(catches)
        throwCtx.append(ThrowCtx(kind: exhaustive ? "doAll" : "do", ty: wants))
        do {
            try block(body)
        } catch {
            throwCtx.removeLast()
            throw error
        }
        // What the clauses see: what the statement says, or what all calls in
        // it throw.
        // (In a generic function whose `E` is `Never` nothing does.)
        let never = typeParams.values.first {
            if case .named("Never") = $0 {
                return true
            }
            return false
        }
        let caught = wants ?? throwCtx.removeLast().caught ?? never ?? anyError
        if wants != nil {
            throwCtx.removeLast()
        }
        if !same(caught, anyError) {
            caughtTypes[catchKey(catches)] = caught
        }
        let savedRethrowing = rethrowing
        rethrowing = false
        defer { rethrowing = savedRethrowing }
        for c in catches {
            scopes.append([:])
            defer { scopes.removeLast() }
            if let tr = c.type {
                let et = try resolveValue(tr)
                if !isErrorType(et) {
                    throw CheckError(
                        message: "type '\(display(et))' does not conform to the 'Error' protocol", at: tr.at, end: tr.end)
                }
                if let p = c.pattern {
                    try pattern(p, et)
                }
            } else if let p = c.pattern {
                try pattern(p, caught)
            } else {
                try declare("error", caught, false)
            }
            if let g = c.guardExpr {
                try cond(g)
            }
            // (`let error = error as NSError` is another variable.)
            scopes.append([:])
            defer { scopes.removeLast() }
            for s in c.body {
                try stmt(s)
            }
        }
        if !exhaustive {
            do {
                rethrowing = savedRethrowing
                try thrownOK(caught, true)
            } catch let error as CheckError where !error.message.hasPrefix("thrown expression type") {
                throw CheckError(
                    message: "errors thrown from here are not handled because the enclosing catch is not exhaustive")
                    .noted("add a 'catch' clause without a pattern")
            }
        }
    }

    // A mutating method has exclusive access to its receiver, like an
    // `inout` argument.
    func receiverOverlap(_ p: [String], _ args: [Arg]) throws {
        for a in args {
            if case .inOut(let inner) = a.value.kind, overlaps(p, accessPath(inner)) {
                throw CheckError(message: "overlapping accesses to '\(p[0])'", at: a.value.at, end: a.value.end)
                    .noted("a mutating method has exclusive access to its receiver")
            }
        }
    }

    // A method of array type `at`.
    mutating func arrayMethod(_ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ at: Ty, _ elem: Ty,
        _ expected: Ty?
    ) throws -> Ty {
        if let r = try arrayClosureMethod(recv, name, args, labels, at, elem, expected) {
            return r
        }
        let opt = Ty.optional(elem)
        var params: [Ty] = []
        var r = Ty.void
        var needs = ""
        var mutates = false
        switch (name, labels.joined(separator: ",")) {
        case ("append", ""):
            params = [elem]
            mutates = true
        case ("append", "contentsOf"):
            params = [at]
            mutates = true
        case ("insert", ",at"):
            params = [elem, .int]
            mutates = true
        case ("remove", "at"):
            params = [.int]
            r = elem
            mutates = true
        case ("removeFirst", "") where args.count == 1:
            params = [.int]
            mutates = true
        case ("removeLast", "") where args.count == 1:
            params = [.int]
            mutates = true
        case ("removeFirst", ""), ("removeLast", ""):
            r = elem
            mutates = true
        case ("removeAll", ""):
            mutates = true
        case ("popLast", ""):
            r = opt
            mutates = true
        case ("__reserve", ""):
            params = [.int]
            mutates = true
        case ("swapAt", ","):
            params = [.int, .int]
            mutates = true
        case ("contains", ""):
            params = [elem]
            r = .bool
            needs = "Equatable"
        case ("firstIndex", "of"):
            params = [elem]
            r = .optional(.int)
            needs = "Equatable"
        case ("reversed", ""):
            r = at
        case ("sorted", ""):
            r = at
            needs = "Comparable"
        case ("sort", ""):
            needs = "Comparable"
            mutates = true
        case ("min", ""), ("max", ""):
            r = opt
            needs = "Comparable"
        case ("joined", ""), ("joined", "separator"):
            if !same(elem, .string) {
                throw CheckError(message: "no 'joined' accepts the argument labels '(\(labelsText(labels)))'")
            }
            params = args.isEmpty ? [] : [.string]
            r = .string
        case ("enumerated", ""):
            r = .array(.tuple(["offset", "element"], [.int, elem]))
        default:
            if arrayMethods.contains(name) {
                throw CheckError(message: "no '\(name)' accepts the argument labels '(\(labelsText(labels)))'")
            }
            throw CheckError(message: "value of type '\(display(at))' has no member '\(name)'", at: namePlace)
        }
        if params.count != args.count {
            throw CheckError(message: "no '\(name)' accepts the argument labels '(\(labelsText(labels)))'")
        }
        if !needs.isEmpty && !conforms(elem, needs) {
            throw CheckError(
                message: "referencing instance method '\(name)' on 'Array' requires that '\(display(elem))' conform to '\(needs)'", at: isSelf(recv) ? access.nameAt : namePlace,
                end: isSelf(recv) ? access.nameAt + name.count : noPlace
            )
        }
        if mutates {
            try checkAssignable(recv, "use mutating member on immutable")
        }
        for k in 0..<args.count {
            try exprOf(args[k].value, params[k])
        }
        return r
    }

    // The type of `x` for the closure `{ $0 + x }`, the function of a
    // `reduce` over `elem`s.
    mutating func addedType(_ f: Expr, _ elem: Ty) -> Ty? {
        guard case .closure(var c) = f.kind, c.body.count == 1 else {
            return nil
        }
        var right: Expr? = nil
        switch c.body[0].kind {
        case .expr(let e), .returnStmt(let e?):
            if case .binary(_, _, let b) = e.kind {
                right = b
            }
        default:
            break
        }
        guard let added = right else {
            return nil
        }
        c.body = [Stmt(kind: .expr(added), at: added.at)]
        let whole = Expr.closure(c).placed(f.at, end: f.end)
        guard let made = try? expr(whole, .function([.int, elem], .unknown, "")), case .function(_, let r, _) = made,
            !hasUnknown(r)
        else {
            return nil
        }
        return r
    }

    // The type of a literal that `f` starts with, for `xs.reduce(0, f)`:
    // `plain`, or another where `f` does not take and make that.
    mutating func reducedType(_ f: Expr, _ elem: Ty, _ plain: Ty, _ literal: String) -> Ty? {
        var all = [plain]
        if let t = addedType(f, elem), isNumeric(t) || conforms(t, literal) {
            all.append(t)
        }
        if isNumeric(elem) {
            all.append(elem)
        }
        all += [.double, .sized("Float")]
        for name in ["Decimal", "UInt", "UInt64", "Int64", "UInt32", "Int32", "UInt8"] {
            if let t = numericByName(name) {
                all.append(t)
            } else if structs[name] != nil, conforms(.named(name), literal) {
                all.append(.named(name))
            }
        }
        for t in all where !same(plain, .double) || intInfo(t) == nil {
            let want = Ty.function([t, elem], t, "")
            do {
                let made = try expr(f, want)
                try convert(made, want, f)
                return t
            } catch {
                continue
            }
        }
        return nil
    }

    // Array methods that take a closure, such as `map` and `filter`.
    mutating func arrayClosureMethod(
        _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ at: Ty, _ elem: Ty, _ expected: Ty?
    ) throws -> Ty? {
        let pred = Ty.function([elem], .bool, "")
        var isClosure = false
        if let last = args.last, case .closure = last.value.kind {
            isClosure = true
        }
        var op = ""
        var want = pred
        switch (name, labels.joined(separator: ",")) {
        case ("map", ""), ("compactMap", ""):
            op = name
            // The closure decides the result type.
            want = .function([elem], .unknown, "")
            // `xs.map { .some($0) }`: the result says of what type.
            if let e = withoutOptionals(expected), let told = arrayElem(e), !hasUnknown(told),
                givesImplicitMember(args[0].value)
            {
                want = .function([elem], name == "map" ? told : .optional(told), "")
            }
        case ("filter", ""), ("allSatisfy", ""):
            op = name
        case ("forEach", ""):
            op = name
            want = .function([elem], .void, "")
        case ("contains", "where"):
            op = "containsWhere"
        case ("contains", ""):
            if !isClosure {
                return nil
            }
            op = "containsWhere"
        case ("first", "where"), ("first", ""):
            op = "firstWhere"
        case ("firstIndex", "where"), ("firstIndex", ""):
            op = "firstIndexWhere"
        case ("removeAll", "where"), ("removeAll", ""):
            op = "removeAllWhere"
        case ("sorted", "by"), ("sorted", ""):
            op = "sortedBy"
            want = .function([elem, elem], .bool, "")
        case ("sort", "by"), ("sort", ""):
            op = "sortBy"
            want = .function([elem, elem], .bool, "")
        case ("reduce", ","):
            // `[1.5, 2].reduce(0, +)`: a literal takes the element type if
            // the elements are added to it, or if it is an integer and the
            // function wants no `Int`.
            var hint: Ty? = nil
            var given: Ty? = nil
            var result: Ty? = nil
            var literal = "ExpressibleByFloatLiteral"
            // (`~0` and `1 << 3` are literals too.)
            let number = literalLeaf(args[0].value)
            switch number.kind {
            case .int, .bigInt:
                literal = "ExpressibleByIntegerLiteral"
            default:
                break
            }
            if let e = expected {
                let plain = optionalInner(e) ?? e
                given = isNumeric(plain) || conforms(plain, literal) ? plain : nil
                result = plain
            }
            // `.zero`, `[]` or a literal of a type of the program.
            let open = isImplicitMember(args[0].value) || isEmptyLiteral(args[0].value)
            var own = open
            switch number.kind {
            case .int, .bigInt:
                own = conforms(elem, "ExpressibleByIntegerLiteral")
            case .float:
                own = conforms(elem, "ExpressibleByFloatLiteral")
            default:
                break
            }
            own = own && !isNumeric(elem) && combines(args[1].value)
            switch number.kind {
            case .int, .bigInt:
                if given != nil {
                    hint = given
                } else if isNumeric(elem) && combines(args[1].value) {
                    hint = elem
                } else if !own {
                    hint = reducedType(args[1].value, elem, .int, literal)
                }
            case .float:
                hint = given ?? (isFloat(elem) && combines(args[1].value) ? elem : nil)
                if hint == nil && !own {
                    hint = reducedType(args[1].value, elem, .double, literal)
                }
            default:
                hint = open ? result : nil
                // `[1, nil].reduce(nil) { $0 ?? $1 }`
                if let e = expected, optionalInner(e) != nil {
                    if case .null = args[0].value.kind {
                        hint = e
                    } else if isImplicitMember(args[0].value) && same(e, elem) {
                        hint = e
                        own = false
                    }
                }
                // `numbers.reduce(.max, min)`
                if hint == nil && result == nil && isImplicitMember(args[0].value) && chooses(args[1].value) {
                    hint = elem
                }
                if hint == nil && !own && isImplicitMember(args[0].value) {
                    hint = addedType(args[1].value, elem)
                }
            }
            if own && given == nil {
                hint = elem
            }
            // `xs.reduce(Length(0, unit: .meters), +)`: the result says it.
            if hint == nil, let r = result, case .call = args[0].value.kind, (try? expr(args[0].value, nil)) == nil {
                hint = r
            }
            let rt = try value(args[0].value, hint)
            switch rt {
            case .null:
                throw CheckError(message: "'nil' requires a contextual type", at: args[0].value.at, end: args[0].value.end)
            default:
                break
            }
            op = "reduce"
            want = .function([rt, elem], asResult(rt), "")
        default:
            return nil
        }
        // `removeAll()`, `sorted()` and `first` without a closure are other methods.
        if args.isEmpty {
            return nil
        }
        if op == "removeAllWhere" || op == "sortBy" {
            try checkAssignable(recv, "use mutating member on immutable")
        }
        let f = args[args.count - 1].value
        // A multi-statement closure's inferred result is optional here.
        if op == "compactMap", case .closure = f.kind {
            optionalResult = true
        }
        nonescapingArg = isClosureArg(f)
        escapes.lend(f)
        var ft: Ty
        do {
            ft = try expr(f, want)
            optionalResult = false
            nonescapingArg = false
            if op == "map" || op == "compactMap", let wanted = wantedMap(op, elem, ft, expected) {
                nonescapingArg = isClosureArg(f)
                if let t = try? expr(f, wanted), convertible(t, wanted) {
                    want = wanted
                    ft = t
                }
                nonescapingArg = false
            }
        } catch {
            optionalResult = false
            nonescapingArg = false
            guard op == "map" || op == "compactMap", let wanted = wantedMap(op, elem, nil, expected) else {
                throw error
            }
            nonescapingArg = isClosureArg(f)
            let again = try? expr(f, wanted)
            nonescapingArg = false
            guard let t = again, convertible(t, wanted) else {
                throw error
            }
            want = wanted
            ft = t
        }
        if op == "removeAllWhere" || op == "sortBy" {
            try closureOverlaps([recv], args, nil)
        }
        guard case .function(_, let fr, _) = ft else {
            throw CheckError(
                message: "cannot convert value of type '\(display(ft))' to expected argument type '\(display(want))'", at: f.at, end: f.end)
        }
        if case .function(_, let wr, _) = want, !hasUnknown(wr) {
            try convert(ft, want, f)
        }
        var params: [Ty] = []
        for _ in 1..<args.count {
            params.append(.unknown)
        }
        lastCall = CallRecord(depth: callDepth, name: "", args: args, params: params + [ft], owned: nil, escaping: [])
        switch op {
        case "map":
            return .array(asValue(fr))
        case "compactMap":
            guard let inner = optionalInner(fr) else {
                throw CheckError(
                    message: "'compactMap' needs a closure that returns an optional, not '\(display(fr))'", at: f.at, end: f.end)
            }
            return .array(inner)
        case "filter", "sortedBy":
            return at
        case "forEach", "removeAllWhere", "sortBy":
            return .void
        case "allSatisfy", "containsWhere":
            return .bool
        case "firstWhere":
            return .optional(elem)
        case "firstIndexWhere":
            return .optional(.int)
        default:
            return fr
        }
    }

    // `let all: [any P] = xs.map { S($0) }`: the result says what the closure
    // of `map` or `compactMap` gives, if its own type `has` (nil for one that
    // can't be checked alone) does not lead to that.
    func wantedMap(_ op: String, _ elem: Ty, _ has: Ty?, _ expected: Ty?) -> Ty? {
        var gives: Ty? = nil
        if let t = has, case .function(_, let r, _) = t {
            gives = r
        }
        let compact = op == "compactMap"
        var item = gives
        if compact, let g = gives {
            item = optionalInner(g)
        }
        var told: Ty? = nil
        if let t = withoutOptionals(expected), case .array(let e) = t, !hasUnknown(e) {
            told = e
            if let i = item, convertible(.array(i), .array(e)) {
                told = nil
            }
        }
        // `compactMap { $0 }` of what is no optional.
        if told == nil, compact, item == nil, let g = gives, !hasUnknown(g) {
            told = g
        }
        guard let t = told else {
            return nil
        }
        return .function([elem], compact ? .optional(t) : t, "")
    }

    mutating func localFuncValue(_ n: String, _ cands: [Sig], _ want: Ty?) throws -> Ty {
        let nonescaping = nonescapingArg
        nonescapingArg = false
        var pick: Sig? = nil
        if cands.count == 1 {
            pick = cands[0]
        } else if let t = want, case .function(let ps, let r, _) = t {
            for c in cands where pick == nil && sameTypes(c.valueParams, ps) && same(c.ret, r) {
                pick = c
            }
        }
        guard let sig = pick else {
            throw CheckError(message: "ambiguous use of '\(n)'")
        }
        if sig.owned.contains(true) {
            throw CheckError(
                message:
                "functions with 'consuming' parameters of noncopyable types cannot be used as values yet ('\(n)')")
        }
        closureBases.append(scopes.count)
        closureNonescaping.append(nonescaping)
        closureCaptures.append(false)
        closurePlaces.append((access.place.at, access.place.end))
        defer {
            closureBases.removeLast()
            closureNonescaping.removeLast()
            lastClosureCaptured = closureCaptures.removeLast()
            closurePlaces.removeLast()
        }
        try captureForCall(sig)
        return .function(sig.valueParams, sig.ret, effectsOf(sig.isAsync, sig.throwsType != nil, sig.throwsType))
    }

    // Whether `e` is a closure, or a local function used as one.
    func isClosureArg(_ e: Expr) -> Bool {
        switch e.kind {
        case .closure:
            return true
        case .name(let n):
            return !isLocalVariable(n) && !localFuncs(n).isEmpty
        default:
            return false
        }
    }

    // `self` used inside a closure.
    mutating func selfCapture() throws {
        if selfMutating {
            // The copy that `[self]` makes.
            var k = scopes.count - 1
            while k >= 1 {
                if let v = scopes[k]["self"] {
                    try capture("self", v, k)
                    return
                }
                k -= 1
            }
        }
        for k in 0..<closureCaptures.count {
            closureCaptures[k] = true
        }
        for k in 0..<localCaptures.count {
            addCapture(k, Captured(name: "self", scope: 0))
        }
        if !closureBases.isEmpty && selfMutating && selfType.map({ structs[$0]!.isClass }) != true {
            // A mutating method works on a copy of `self` that non-escaping
            // closures may use (not an initializer or a noncopyable type).
            var copied = !inInit
            if let s = selfType, let info = structs[s], info.noncopyable {
                copied = false
            }
            if !copied || closureNonescaping.contains(false) {
                throw CheckError(message: "escaping closure captures mutating 'self' parameter")
                    .noted("copy the values the closure needs into local constants first")
            }
        }
    }

    // A variable used inside a closure: closures cannot capture `inout`
    // parameters.
    mutating func noteCapture(_ n: String, _ v: VarInfo) throws {
        if closureBases.isEmpty {
            return
        }
        var i = scopes.count - 1
        while i >= 1 {
            if scopes[i][n] != nil {
                break
            }
            i -= 1
        }
        // Globals (scope 0) are not captured.
        if i > 0 {
            try capture(n, v, i)
        }
    }

    mutating func addCapture(_ k: Int, _ c: Captured) {
        for old in localCaptures[k] where old.name == c.name && old.scope == c.scope {
            return
        }
        localCaptures[k].append(c)
    }

    // The variable `n` of scope `i` is used in the closures being checked.
    mutating func capture(_ n: String, _ v: VarInfo, _ i: Int) throws {
        for k in 0..<closureBases.count where closureBases[k] > i {
            closureCaptures[k] = true
        }
        if v.isLent, let k = closureBases.firstIndex(where: { $0 > i }) {
            // Closures around those that are kept are kept, too.
            for (at, end) in closurePlaces[k...] {
                escapes.note(at, end, n, isCapture: true)
            }
        }
        for k in 0..<localCaptures.count where closureBases[localDepths[k]] > i {
            addCapture(k, Captured(name: n, scope: i))
        }
        if !v.isInout {
            return
        }
        if v.isOfClosure && closureBases.contains(where: { $0 > i }) {
            throw CheckError(message: "capturing the 'inout' parameter '\(n)' of a closure is not supported yet")
        }
        for k in 0..<closureBases.count where closureBases[k] > i && !closureNonescaping[k] {
            throw CheckError(message: "escaping closure captures 'inout' parameter '\(n)'")
                .noted("closures cannot capture 'inout' parameters yet; copy the value into a local first")
        }
    }

    mutating func noteDelaying(_ name: String, _ passing: [Passing]) {
        if passing.contains(where: { $0 == .autoclosure }) {
            delaying[name + "("] = true
        }
    }

    // Checks a closure. The argument of an `@autoclosure` parameter in a
    // mutating method sees `self` as it is then, and cannot change it.
    mutating func closure(_ c: Closure, _ expected: Ty?) throws -> Ty {
        let around = selfMutating
        if c.delays && nonescapingArg, let s = selfType, let info = structs[s], !info.noncopyable {
            selfMutating = false
        }
        let t = try closureValue(c, expected)
        selfMutating = around
        return t
    }

    // `{ (x: T) -> R in ... }`, typed from its annotations and context.
    mutating func closureValue(_ c0: Closure, _ expected: Ty?) throws -> Ty {
        let takenOptional = optionalResult
        optionalResult = false
        let takenNonescaping = nonescapingArg
        nonescapingArg = false
        let place = (access.place.at, access.place.end)
        let ofLock = lockClosure
        lockClosure = false
        var c = negation(c0, expected)
        if !c.captureNames.isEmpty {
            // As `{ x, y in { ... in body } }(x, e)`, the values are
            // evaluated when the closure is made.
            var types: [Ty] = []
            var references: [String] = []
            for v in c.captureValues {
                // `[weak x]` is an optional reference, `[unowned x]` the
                // reference itself.
                if case .call(.name(let marker), let margs) = v.kind,
                    marker == "__tsWeakCapture" || marker == "__tsUnownedCapture"
                {
                    let weak = marker == "__tsWeakCapture"
                    let t = try expr(margs[0].value, nil)
                    var held = t
                    if weak, let inner = optionalInner(t) {
                        held = inner
                    }
                    var isClass = false
                    if case .named(let n) = held, let info = structs[n], info.isClass, !info.noncopyable {
                        isClass = true
                    }
                    if !isClass {
                        let w = weak ? "weak" : "unowned"
                        throw CheckError(
                            message: "'\(w)' may only be applied to class and class-bound protocol types, not '\(display(held))'", at: margs[0].value.at, end: margs[0].value.end
                        )
                    }
                    references.append(c.captureNames[types.count])
                    types.append(weak ? .optional(held) : held)
                    continue
                }
                let t = try value(v, nil)
                switch t {
                case .null:
                    throw CheckError(message: "'nil' requires a contextual type", at: v.at, end: v.end)
                default:
                    types.append(t)
                }
            }
            let names = c.captureNames
            let values = c.captureValues
            c.captureNames = []
            c.captureValues = []
            closureBases.append(scopes.count)
            closureNonescaping.append(takenNonescaping)
            closureCaptures.append(false)
            closurePlaces.append(place)
            scopes.append([:])
            defer {
                scopes.removeLast()
                closureBases.removeLast()
                closureNonescaping.removeLast()
                closureCaptures.removeLast()
                closurePlaces.removeLast()
            }
            for k in 0..<names.count {
                // (A weak or unowned reference has a type of its own.)
                let at = references.contains(names[k]) ? noPlace : values[k].at
                try declare(names[k], types[k], false, at, end: values[k].end)
                scopes[scopes.count - 1][names[k]]!.isReference = references.contains(names[k])
            }
            return try closure(c, expected)
        }
        var wantParams: [Ty]? = nil
        var wantRet: Ty? = nil
        var plainWant = expected
        if let t = expected, let inner = optionalInner(t) {
            plainWant = inner
        }
        var wantAsync = false
        // `throws(E)`, as it says or as its contextual type does.
        var wantError: Ty? = nil
        if let w = plainWant, case .function(let ps, let r, let effects) = w {
            wantParams = ps
            wantRet = r
            wantAsync = effects.hasPrefix("async")
            wantError = errorIn(effects)
        }
        let whole = wantParams
        let parts = unpacked(c, wantParams)
        wantParams = parts ?? wantParams
        var count = c.params.count
        if c.implicitParams {
            count = wantParams?.count ?? 0
        }
        if let wp = wantParams, c.implicitParams {
            // (`{ 1 }` for `(Void) -> Int`, as in `Result<Void, E>.map { 1 }`.)
            let nothing = wp.count == 1 && same(asValue(wp[0]), unitType)
            if c.usedParams == 0 && !wp.isEmpty && !nothing {
                throw CheckError(
                    message:
                    "contextual type for closure argument list expects \(wp.count) argument\(wp.count == 1 ? "" : "s"), which cannot be implicitly ignored")
            }
            count = nothing ? 1 : c.usedParams
        }
        if let wp = wantParams, wp.count != count {
            let s = wp.count == 1 ? "" : "s"
            let verb = count == 1 ? "was" : "were"
            throw CheckError(
                message: "contextual closure type '\(display(expected!))' expects \(wp.count) argument\(s), but \(count) \(verb) used in closure body"
            )
        }
        var ptys: [Ty] = []
        for i in 0..<count {
            if i < c.params.count, let tr = c.params[i].type {
                ptys.append(try resolveValue(tr))
            } else if let wp = wantParams {
                ptys.append(wp[i])
            } else {
                let n = i < c.params.count ? c.params[i].name : "$0"
                throw CheckError(
                    message: "unable to infer type of a closure parameter '\(n)' in the current context",
                    at: i < c.params.count ? c.params[i].at : noPlace)
                    .noted("write its type, as in '{ (x: Int) in ... }'")
            }
        }
        // `T?` while inferring `T` (`compactMapValues`): an optional of what
        // the body gives. `[U]` while inferring `U` (`flatMap`): the body's
        // type.
        var retTy: Ty? = wantRet
        var inferOptional = false
        if let t = wantRet, hasUnknown(t) {
            retTy = nil
            if let inner = optionalInner(t), case .unknown = inner {
                inferOptional = true
            }
        }
        if let tr = c.ret {
            retTy = asResult(try resolve(tr))
            inferOptional = false
        }
        closureBases.append(scopes.count)
        closureNonescaping.append(takenNonescaping)
        closureCaptures.append(false)
        closurePlaces.append(place)
        scopes.append([:])
        // A closure is async if it says so, its contextual type is, or its
        // body awaits (outside nested closures). A task's body is an async
        // context, though the closure is a plain one.
        let isAsync = !c.isTask && (c.isAsync || wantAsync || blockAwaits(c.body))
        let savedAsync = (asyncCtx, awaitDepth)
        asyncCtx.append(c.isTask || isAsync)
        awaitDepth = 0
        defer { (asyncCtx, awaitDepth) = savedAsync }
        let saved = (ret, inInit, throwCtx, tryDepth, optDepth)
        let savedNil = nilReturns
        nilReturns = false
        let savedSkip = skipNilReturns
        skipNilReturns = false
        // A closure throws if it says so or its body has a `try` or `throw`
        // that no `do`/`catch` handles.
        var throwing = c.throws || blockThrows(c.body)
        if let e = c.error {
            wantError = try errorNamed(e)
        }
        if let e = wantError, case .named("Never") = e {
            throwing = false
        }
        throwCtx = [ThrowCtx(kind: "func", ty: throwing ? wantError ?? anyError : nil)]
        let savedRethrowing = rethrowing
        rethrowing = false
        defer { rethrowing = savedRethrowing }
        tryDepth = 0
        optDepth = 0
        inInit = false
        do {
            for i in 0..<count {
                let name = i < c.params.count ? c.params[i].name : "$\(i)"
                if name != "_" {
                    var held = ptys[i]
                    var isInout = false
                    if case .inoutOf(let t) = held {
                        held = t
                        isInout = true
                    }
                    try declare(name, held, ofLock || isInout, i < c.params.count ? c.params[i].at : noPlace)
                    if isInout {
                        scopes[scopes.count - 1][name]!.isInout = true
                        scopes[scopes.count - 1][name]!.isOfClosure = true
                    }
                    implicitVariable(name, i < c.params.count ? c.params[i].type : nil)
                }
            }
            var body = c.body
            if let t = retTy, case .void = t {
            } else {
                body = returningBranches(body)
            }
            var single = false
            if body.count == 1, case .expr(let x) = body[0].kind, retTy == nil || !neverReturns(x) {
                single = true
            }
            if retTy == nil {
                retTy = .void
                if single, case .expr(let x) = body[0].kind {
                    let t = try expr(x, nil)
                    if case .null = t {
                        throw CheckError(message: "'nil' requires a contextual type", at: x.at, end: x.end)
                    }
                    retTy = inferOptional && optionalInner(t) == nil ? .optional(t) : t
                } else if hasValueReturn(body) {
                    retTy = closureInferred
                    // In `compactMap`, the first return's type made optional.
                    nilReturns = takenOptional || inferOptional
                }
            }
            var rt = retTy!
            var isVoid = false
            if case .void = rt {
                isVoid = true
            }
            if single && !isVoid, case .expr(let x) = body[0].kind {
                body = [.returnStmt(x)]
            }
            ret = rt
            // `guard more else { return nil }; return 1`: a later value says
            // the type.
            if nilReturns, !single, same(rt, closureInferred), hasStmt(body, { givesNil($0) }) {
                scopes.append([:])
                skipNilReturns = true
                defer { skipNilReturns = false }
                for st in body {
                    try stmt(st)
                }
                scopes.removeLast()
                if let t = ret, !same(t, closureInferred) {
                    rt = t
                    retTy = t
                }
            }
            // `var x = x` may hide a parameter.
            scopes.append([:])
            do {
                for st in body {
                    try stmt(st)
                }
            } catch {
                scopes.removeLast()
                throw error
            }
            scopes.removeLast()
            if case .existential(let ps) = rt, ps == ["$closure"] {
                rt = ret!
                if case .existential(let qs) = rt, qs == ["$closure"] {
                    throw CheckError(message: "'nil' requires a contextual type")
                }
                retTy = rt
            }
            if !isVoid && !never.blockReturns(body) {
                throw CheckError(message: "missing return in closure expected to return '\(display(rt))'",
                    at: endingValue(body, rt)?.at ?? c.endAt, end: endingValue(body, rt)?.end ?? noPlace)
            }
        } catch {
            (ret, inInit, throwCtx, tryDepth, optDepth) = saved
            (nilReturns, skipNilReturns) = (savedNil, savedSkip)
            // (Those of the statements around the error, too.)
            scopes = Array(scopes[..<closureBases.removeLast()])
            closureNonescaping.removeLast()
            closureCaptures.removeLast()
            closurePlaces.removeLast()
            throw error
        }
        (ret, inInit, throwCtx, tryDepth, optDepth) = saved
        (nilReturns, skipNilReturns) = (savedNil, savedSkip)
        scopes.removeLast()
        closureBases.removeLast()
        closureNonescaping.removeLast()
        lastClosureCaptured = closureCaptures.removeLast()
        closurePlaces.removeLast()
        if !takenNonescaping {
            try spanCapture(c)
        }
        return .function(parts == nil ? ptys : whole!, retTy!, effectsOf(isAsync, throwing, wantError))
    }

    // The types of `k` and `v` in `{ k, v in ... }` (or `$0` and `$1`), given
    // one tuple: a closure may name its parts.
    func unpacked(_ c: Closure, _ given: [Ty]?) -> [Ty]? {
        let count = c.implicitParams ? c.usedParams : c.params.count
        if let ps = given, ps.count == 1, count > 1, case .tuple(_, let ts) = ps[0], ts.count == count,
            c.params.allSatisfy({ $0.type == nil })
        {
            return ts
        }
        return nil
    }

    // An escaping closure may not use a span of the function around it.
    func spanCapture(_ c: Closure) throws {
        if structs.keys.contains(where: { spanType(.named($0)) != nil }) {
            var bound: [String] = []
            for p in c.params {
                bound.append(p.name)
            }
            var used: [String] = []
            collectNames(c.body, bound, &used)
            for n in used {
                if case .variable(let v) = lookup(n), spanType(v.ty) != nil, isLocalVariable(n) {
                    throw CheckError(message: "an escaping closure cannot capture the span '\(n)'")
                        .noted("a span may not outlive the value it views")
                }
            }
        }
    }

    // The function's name in the call being checked, as an expression.
    func calledName(_ name: String) -> Expr {
        var e = Expr.name(name)
        e.at = access.nameAt
        escapes.lend(e)
        e.nameAt = access.nameAt
        return e
    }

    // The arguments of a call to a closure of type `ft`.
    mutating func closureArgs(_ args: [Arg], _ ft: Ty) throws -> Ty {
        guard case .function(let ps, let r, let effects) = ft else {
            throw Unsupported(what: "this call")
        }
        for a in args where !a.label.isEmpty {
            throw CheckError(message: "extraneous argument label '\(a.label):' in call", at: a.value.at, end: a.value.end)
                .noted("closures are called without argument labels")
        }
        if args.count > ps.count {
            throw CheckError(message: "extra argument in call", at: args[ps.count].value.at, end: args[ps.count].value.end)
                .noted("the closure has type '\(display(ft))'")
        }
        if args.count < ps.count {
            throw CheckError(message: "missing argument #\(args.count + 1) in call")
                .noted("the closure has type '\(display(ft))'")
        }
        for k in 0..<args.count {
            if case .inoutOf(let t) = ps[k] {
                try inoutArg(args[k].value, t, true)
                continue
            }
            escapes.lend(args[k].value)
            try exprOf(args[k].value, ps[k])
        }
        noteCall(args, ps, false)
        if effects.hasPrefix("async") {
            try asyncOp("call")
        }
        if throwsIn(effects) {
            try tryMarked(errorIn(effects) ?? anyError)
        }
        return r
    }

    // The variable and stored-property path an `inout` argument accesses;
    // a subscript ends the path (any two elements may overlap).
    func accessPath(_ e: Expr) -> [String] {
        switch e.kind {
        case .name(let n):
            if case .selfField(_) = lookup(n) {
                return ["self", n]
            }
            return [n]
        case .selfRef:
            return ["self"]
        case .paren(let inner):
            return accessPath(inner)
        case .member(let b, let f):
            var p = accessPath(b)
            if !withinElement(b) {
                p.append(f)
            }
            return p
        case .subscriptExpr(let b, _), .subscriptDefault(let b, _, _):
            return accessPath(b)
        default:
            return []
        }
    }

    // Whether the place `e` is part of a local variable (and not of an
    // object).
    mutating func isLocalPlace(_ e: Expr) throws -> Bool {
        switch e.kind {
        case .name(let n):
            for i in 1..<scopes.count where scopes[i][n] != nil {
                return true
            }
            if case .selfField(_) = lookup(n), let s = selfType {
                return !structs[s]!.isClass
            }
            return false
        case .selfRef:
            return true
        case .paren(let b), .subscriptDefault(let b, _, _), .subscriptExpr(let b, _):
            return try isLocalPlace(b)
        case .member(let b, _):
            if typeNamed(b) != nil {
                return false
            }
            if case .named(let n) = try expr(b, nil), let info = structs[n], info.isClass {
                return false
            }
            return try isLocalPlace(b)
        default:
            return false
        }
    }

    // While a call changes a local variable in place, a closure passed
    // along may not use it. `changed` are the places it changes.
    // So may a local function that is called.
    mutating func closureOverlaps(_ changed: [Expr], _ args: [Arg], _ sig: Sig?) throws {
        if let s = sig {
            try usesOverlap(changed, s.uses, by: "the local function called")
        }
        for k in 0..<args.count {
            var used: [Expr] = []
            switch args[k].value.kind {
            case .closure(let cl):
                var bound: [String] = []
                for p in cl.params {
                    bound.append(p.name)
                }
                collectPlaces(cl.body, bound, &used)
            case .name where isClosureArg(args[k].value):
                used.append(args[k].value)
            default:
                continue
            }
            if let s = sig, k >= s.escaping.count || s.escaping[k] {
                continue
            }
            try usesOverlap(changed, withLocalUses(used), by: "a closure passed to the same call")
        }
    }

    mutating func usesOverlap(_ changed: [Expr], _ used: [Expr], by user: String) throws {
        for e in changed {
            var place = e
            if case .inOut(let inner) = e.kind {
                place = inner
            }
            let p = accessPath(place)
            for u in used where overlaps(p, accessPath(u)) {
                if try isLocalPlace(place) {
                    throw CheckError(message: "overlapping accesses to '\(p[0])'", at: e.at, end: e.end)
                        .noted("\(user) uses '\(p[0])'; let it use a copy in a local constant")
                }
                break
            }
        }
    }

    // `T(...)` for the type `t`, written from `at` to `end`.
    mutating func typeCall(_ t: Ty, _ args: [Arg], _ labels: [String], _ at: Int, _ end: Int) throws -> Ty {
        if genericParts(t) != nil, let made = try extensionInit(t, args, labels) {
            return made
        }
        // `Set<Int>(1...3)`: `Set(1...3)`, of that type.
        if case .named(let set) = t, set.hasPrefix("Set<"), labels == [""], !isArrayLiteral(args[0].value),
            let given = try? expr(args[0].value, nil), arrayElem(given) == nil
        {
            let made = try redirect(.name("Set"), args, t)
            if !same(made, t) {
                throw mismatch(made, t)
            }
            return t
        }
        if let made = numberInit(libraryInit(libraryPrefixes(t).first ?? "", args)) {
            return try redirect(.name(made.0), made.1, t)
        }
        if case .dict = t {
            if !args.isEmpty {
                throw CheckError(message: "no '\(display(t))' initializer matches this call").noted("dictionaries are created with '[:]' or '[K: V]()'")
            }
            return t
        }
        if case .array(let elem) = t {
            if labels == [""] {
                // `[Int](1...3)`: `Array(1...3)`, of that type.
                let made = try redirect(.name("Array"), args, t)
                if !same(made, t) {
                    throw mismatch(made, t)
                }
                return t
            }
            try arrayInit(args, labels, t, elem)
            return t
        }
        if isBuiltinTypeName(display(t)) {
            return try redirect(.name(display(t)), args, t)
        }
        // `Optional<Int>(3)`
        if optionalInner(t) != nil && args.count == 1 && args[0].label.isEmpty {
            return try redirect(.name("__tsOptional"), args, t)
        }
        // `Point(x: 1, y: 2)` of a tuple type.
        if case .tuple(_, let parts) = t, parts.count == args.count, args.count > 1 {
            let tuple = Expr(kind: .tuple(args.map { $0.label }, args.map { $0.value })).placed(at, end: end)
            return try replaced(Expr(kind: .cast(tuple, "as", try written(t))).placed(at, end: end), t)
        }
        guard case .named(let n) = t, let info = structs[n] else {
            throw CheckError(message: "type '\(display(t))' has no initializers here", at: at, end: end)
        }
        return try initCall(n, info, args, labels)
    }

    // The associated type `n` of the type around, as in `Element(count)`.
    mutating func ownAssociated(_ n: String) -> Ty? {
        guard let owner = selfType ?? staticCtx, let first = n.first, first >= "A", first <= "Z", structs[n] == nil, !isBuiltinTypeName(n)
        else {
            return nil
        }
        if ["Element", "Iterator", "Index", "SubSequence", "Indices"].contains(n) {
            return try? memberType(selfTypeOf(owner), n)
        }
        guard protocols.contains(where: { $0.value.assoc.contains(where: { $0.name == n }) }) else {
            return nil
        }
        return try? assocBinding(owner, n)
    }

    // `T(...)` makes a value of the type that `T` stands for.
    mutating func constructed(_ callee: Callee, _ args: [Arg]) -> Callee {
        if case .method(let base, let member) = callee, let t = magnitudeOf(base, member) {
            return .name(display(t))
        }
        // `[Int].init(repeating: 0, count: 3)`
        if case .method(let base, "init") = callee, mayNameType(base) {
            switch base.kind {
            case .array, .dict:
                if let t = namedType(base) {
                    return .type(t)
                }
            case .typeExpr(let t):
                if let r = try? resolve(t), memberOwner(r) == nil {
                    return .type(t)
                }
            default:
                break
            }
        }
        guard case .name(let n) = callee, n != "Self", let t = param(n) ?? ownAssociated(n), !isVariable(n) else {
            return callee
        }
        switch t {
        case .named(let s):
            // Its protocol asks for an `init?`.
            let labels = args.map { $0.label }
            if let info = structs[s], !isFailable(s, labels),
                info.staticMethods.contains(where: { isNamed($0.name, failableName) && $0.labels == labels })
            {
                return .method(Expr.name(s).placed(access.nameAt, end: access.nameAt), failableName)
            }
            return .name(s)
        case .string, .bool, .character:
            return .name(display(t))
        default:
            // `T()` and `T(from: decoder)` of an array.
            if !isNumeric(t), args.isEmpty || args.contains(where: { !$0.label.isEmpty }) {
                return .type(TypeRef.name(n).placed(access.nameAt, end: access.nameAt))
            }
            return isNumeric(t) ? .name(display(t)) : callee
        }
    }

    mutating func call(_ written: Callee, _ args: [Arg], _ expected: Ty?) throws -> Ty {
        let callee = constructed(written, args)
        if let (moved, given) = pointerArguments(callee, args) {
            return try redirect(moved, given, expected)
        }
        var labels: [String] = []
        for a in args {
            labels.append(a.label)
        }
        if let t = try pointerStaticCall(callee, args, labels, expected) {
            return t
        }
        var name = ""
        switch callee {
        case .name(let n):
            name = n
            if isOperator(n) {
                return try operatorCall(n, args, expected)
            }
            if n.hasPrefix("__") {
                if let sig = erased.functions[n] {
                    try checkArgs(args, sig)
                    return sig.ret
                }
                if n == asAnyName, args.count == 2, case .int(let k) = args[1].value.kind {
                    return try asAny(args[0].value, k)
                }
            }
            if !isVariable(n) {
                // `Int(x)` of an `Int128`.
                if structs["UInt128"] != nil, !args.isEmpty, n == "abs" || n == "String" || numericByName(n) != nil,
                    let t = try? expr(args[0].value, nil), case .named(let w) = t, w == "Int128" || w == "UInt128"
                {
                    if n != "String" || args.count > 1 {
                        return try redirect(.name("__tsWide_\(n)"), args, expected)
                    }
                }
                if ["Array", "Dictionary", "String", "Character", "Bool"].contains(n) || numericByName(n) != nil,
                    let made = numberInit(libraryInit(n, args))
                {
                    return try redirect(.name(made.0), made.1, expected)
                }
                if n == "__tsCollect" && args.count == 1, let t = try? expr(args[0].value, nil),
                    arrayElem(t) != nil || same(t, .string)
                {
                    // The library's generic code for sequences gets arrays, too.
                    return try redirect(.name("Array"), args, expected)
                }
                for f in functionNames(n) {
                    try useLibrary(f)
                }
                if let t = try inferredExtensionInit(n, args, labels, expected) {
                    return t
                }
                if let t = try libraryCall(n, args, labels, expected) {
                    return t
                }
            }
            if n == "Self" && !isVariable(n), let s = selfType ?? staticCtx {
                if builtinInstances[s] != nil {
                    return try redirect(.type(TypeRef.name("Self")), args, expected)
                }
                if builtinSelf(s) != nil {
                    return try redirect(.name(s), args, expected)
                }
                facts.dynamicInit = isOpenClass(s)
                name = s
            }
        case .method(let recv, let m):
            if m == "Index", case .name("String") = recv.kind, !isVariable("String") {
                // `String.Index(utf16Offset: 3, in: s)`
                return try redirect(.name("__StringIndex"), args, expected)
            }
            switch recv.kind {
            case .name(let n):
                if n == "super" && !isVariable(n) {
                    return try superCall(m, args, labels)
                }
                if m == "random" && !isVariable(n), let t = try random(n, args, labels) {
                    return t
                }
                if let t = typeNamed(recv) {
                    facts.dynamicInit = m == "init" && n == "Self" && isOpenClass(t)
                    return try staticCall(t, m, args, labels, expected)
                }
            default:
                break
            }
            // `x.init()` on a value; only `self.init(...)` in an initializer delegates.
            if m == "init" && !namesHeldType(recv) {
                switch recv.kind {
                case .selfRef:
                    if inInit, let s = selfType {
                        return try superCall(m, args, labels, s)
                    }
                default:
                    break
                }
                throw CheckError(
                    message:
                    "'init' is a member of the type; use 'type(of: ...)' to initialize a new object of the same dynamic type", at: namePlace
                )
            }
            if case .selfRef = recv.kind {
                try checkSelfSet("method call", m, access.nameAt)
            }
            return try methodCall(recv, m, args, labels, expected)
        case .implicit(let m):
            if let base = try optionalWith(m, expected) {
                return try redirect(.method(base, m), args, expected)
            }
            // `.some(x)` where an optional is expected wraps `x`.
            if m == "some" && args.count == 1 && args[0].label.isEmpty, let want = expected,
                let inner = optionalInner(want)
            {
                let t = try expr(args[0].value, inner)
                try convert(t, inner, args[0].value)
                noteCall(args, [want], true)
                return want
            }
            let plain = withoutOptionals(expected)
            if let w = plain {
                try instantiateExtended(w)
            }
            if let w = plain, m == "random" || m == "init" {
                // `.random()` where a `Bool` is expected.
                switch w {
                case .int, .bool, .string, .character, .double, .sized:
                    let base = Expr.name(display(w)).placed(access.nameAt, end: access.nameAt)
                    return try redirect(m == "init" ? .name(display(w)) : .method(base, m), args, expected)
                case .array, .dict:
                    if m == "init" {
                        // `.init(repeating: 0, count: 3)`
                        return try redirect(.type(written(w).placed(access.nameAt, end: access.nameAt)), args, expected)
                    }
                default:
                    break
                }
            }
            guard let w = plain, let n = memberOwner(w) else {
                throw CheckError(message: "cannot infer contextual base in reference to member '\(m)'", at: namePlace)
            }
            if m == "init" {
                let base = Expr.name(n).placed(access.nameAt, end: access.nameAt)
                return try redirect(.method(base, m), args, expected)
            }
            if caseNamed(structs[n]!, m) == nil {
                let name = memberName(n, true, m, labels, access.nameAt)
                return try staticCall(n, name, args, labels, expected)
            }
            return try caseCall(n, structs[n]!, m, args, labels)
        case .type(let tr):
            if let of = taskArguments(callee), let t = try startTask(args, of) {
                return t
            }
            if let t = try partlyGiven(tr, args, expected) {
                return t
            }
            return try typeCall(resolveValue(tr), args, labels, tr.at, tr.end)
        case .value(let f):
            if args.isEmpty, let made = madeByClosure(f, expected) {
                return try redirect(.value(made), args, expected)
            }
            // `{ $0 * $0 }(3)`
            if let names = untypedParams(f), names.count == args.count {
                var types: [TypeRef] = []
                for a in args {
                    types.append(written(try expr(a.value, nil)).placed(a.value.at, end: a.value.end))
                }
                return try redirect(.value(typedClosure(f, names, types)), args, expected)
            }
            escapes.lend(f)
            // `{ ... }()` is gone after the call.
            nonescapingArg = isClosure(f)
            defer { nonescapingArg = false }
            let ft = try expr(f, nil)
            guard case .function = ft else {
                throw CheckError(message: "cannot call value of non-function type '\(display(ft))'", at: f.at, end: f.end)
            }
            return try closureArgs(args, ft)
        default:
            throw Unsupported(what: "this call")
        }
        // A variable or property of function type.
        var variable: Ty? = nil
        switch lookup(name) {
        case .variable(let v):
            if case .function = v.ty {
                return try closureArgs(args, try expr(calledName(name), nil))
            }
            // A method of `self` wins over a global variable.
            var local = false
            for k in 1..<scopes.count where scopes[k][name] != nil {
                local = true
            }
            var method = false
            if let s = selfType {
                for sig in structs[s]!.methods where sig.name == name {
                    method = true
                }
            }
            if let s = staticCtx {
                for sig in structs[s]!.staticMethods where sig.name == name {
                    method = true
                }
            }
            if local || !method {
                variable = v.ty
            }
        case .selfField(let t):
            if case .function = t {
                return try closureArgs(args, try expr(calledName(name), nil))
            }
        case .none:
            // One whose getter is a method, as in `log("x")` with a `log`
            // that a `mutating get` gives.
            if getterMethods && localFuncSig(name, labels) == nil {
                let value = calledName(name)
                if case .name = calledGetter(withDynamicMember(value)).kind {
                } else {
                    return try redirect(.value(value), args, expected)
                }
            }
        }
        // A local function shadows everything else.
        var args = args
        (args, labels) = withDefaults(localFuncs(name), args, labels)
        if let sig = localFuncSig(name, labels) {
            try checkArgs(args, sig)
            if checkedLocals.contains(sig.unique) {
                recursiveLocals.append(sig.unique)
            }
            try captureForCall(sig)
            return sig.ret
        }
        // The built-in methods of an extended type, by themselves. (`max(a,
        // b)` stays the function.)
        let filters = name == "filter" && arrayElem(withoutOptionals(expected) ?? .int) != nil
        if let s = selfType, filters && filtersToItself(.named(s)) || isBuiltinMethod(s, name) || isSequenceMethod(s, name, args) || isLibraryMethod(s, name),
            !((name == "min" || name == "max") && args.count > 1)
        {
            let at = access.nameAt
            return try redirectMethod(Expr.selfRef.placed(at, end: at + name.count), name, args, labels, expected)
        }
        if let s = staticCtx {
            var cands: [Sig] = []
            for sig in structs[s]!.staticMethods where sig.name == name {
                cands.append(sig)
            }
            cands += genericCandidates(s, name, true)
            (args, labels) = try takingDefaults(cands, args, labels, s, name, true)
        }
        if let s = selfType {
            var cands: [Sig] = []
            for sig in structs[s]!.methods where sig.name == name {
                cands.append(sig)
            }
            cands += genericCandidates(s, name, false)
            (args, labels) = try takingDefaults(cands, args, labels, s, name, false)
        }
        // An unqualified static method inside a static context.
        if let s = staticCtx, !takesGeneric(structs[s]!.staticMethods, name, true, s, args, labels, expected) {
            for first in structs[s]!.staticMethods where first.name == name && first.labels == labels {
                let sig = try overload(structs[s]!.staticMethods, first, args, "", expected)
                try checkArgs(args, sig)
                return sig.ret
            }
        }
        // Implicit `self.method(...)` inside a method.
        if let s = selfType, !takesGeneric(structs[s]!.methods, name, false, s, args, labels, expected) {
            for first in structs[s]!.methods where first.name == name && first.labels == labels {
                let sig = try overload(structs[s]!.methods, first, args, "", expected)
                if sig.isMutating && !selfMutating {
                    throw CheckError(message: "cannot use mutating member on immutable value: 'self' is immutable", at: calleePlace)
                        .noted("mark method 'mutating' to make 'self' mutable")
                }
                try checkArgs(args, sig)
                try checkSelfSet("method call", name, calleePlace)
                lastCall?.onSelf = true
                if !sig.isAsync && !sig.nonisolated && foreignActor(.named(s)) {
                    try asyncOp("call to an actor-isolated method")
                }
                if sig.isMutating {
                    try receiverOverlap(["self"], args)
                }
                return sig.ret
            }
        }
        // Generic methods: `f(x)` is `self.f(x)` (or `T.f(x)` in a static
        // context).
        if let s = staticCtx {
            if let sig = try genericMethodCall(s, name, true, args, labels, expected) {
                try checkArgs(args, sig)
                return sig.ret
            }
            // `make()`, where `static var make: () -> Int { ... }`.
            if structs[s]!.staticGetters.contains(where: { $0.name == name }) {
                let at = access.nameAt
                return try redirect(.value(Expr.name(name).placed(at, end: at + name.count)), args, expected)
            }
        }
        if let s = selfType {
            if let sig = try genericMethodCall(s, name, false, args, labels, expected) {
                if sig.isMutating && !selfMutating {
                    throw CheckError(message: "cannot use mutating member on immutable value: 'self' is immutable", at: calleePlace)
                        .noted("mark method 'mutating' to make 'self' mutable")
                }
                try checkArgs(args, sig)
                lastCall?.onSelf = true
                return sig.ret
            }
        }
        if let info = structs[name], try builtinSelf(name) == nil || isExtensionInit(name, args, labels) {
            return try initCall(name, info, args, labels)
        }
        if genericStructs[name] != nil || genericEnums[name] != nil {
            let inst = try inferGenericInit(name, args, labels, expected)
            return try initCall(inst, structs[inst]!, args, labels)
        }
        if name == "Array" && !isVariable(name) && !(args.count == 1 && labels[0].isEmpty) {
            // `Array(repeating:count:)`, with the element type from context
            // or the value.
            var t: Ty? = nil
            if let h = plainOf(expected), arrayElem(h) != nil {
                t = h
            } else if !args.isEmpty && labels[0] == "repeating" {
                let et = try value(args[0].value, nil)
                switch et {
                case .null:
                    throw CheckError(message: "'nil' requires a contextual type", at: args[0].value.at, end: args[0].value.end)
                default:
                    t = .array(et)
                }
            }
            guard let at = t, case .array(let elem) = at else {
                throw CheckError(message: "generic parameter 'Element' could not be inferred", at: calleePlace)
                    .noted("write the element type, as in '[Int]()'")
            }
            try arrayInit(args, labels, at, elem)
            return at
        }
        if name == "Array" && !isVariable(name) && args.count == 1 && labels[0].isEmpty {
            if let want = withoutOptionals(expected), let range = try rangeOf(arrayElem(want), args[0].value) {
                _ = try expr(args[0].value, range)
                return try redirect(.name("__tsCollect"), [unlabeled(checked(range, args[0].value))], nil)
            }
            let t = try expr(args[0].value, expected)
            if same(t, .string) {
                return .array(.character)
            }
            if arrayElem(t) != nil {
                return t
            }
            if anySequence(t) {
                return try redirect(.name("__tsCollect"), args, nil)
            }
            if isDictionary(t) {
                return try redirect(.name("__tsCollect"), [unlabeled(checked(t, args[0].value))], nil)
            }
            if case .named(let s) = t, sequenceIterator(s) != nil {
                return try redirect(.name("__tsCollect"), [unlabeled(checked(t, args[0].value))], nil)
            }
            throw CheckError(message: "cannot make an array from '\(display(t))'", at: args[0].value.at, end: args[0].value.end)
        }
        if foundation && name == "String" && labels == ["contentsOfFile", "encoding"] {
            return try encodedCall("__tsContentsOfFile", [args[0].value], args[1].value)
        }
        if foundation && name == "String" && labels == ["contentsOf", "encoding"] {
            return try encodedCall("__tsContentsOfURL", [args[0].value], args[1].value)
        }
        if name == "abs" {
            try expectArgs(name, labels, [""])
            let t = try expr(args[0].value, plainOf(expected))
            if !(isFloat(t) || intInfo(t)?.1 == true) {
                throw CheckError(message: "'abs' requires a signed number, found '\(display(t))'", at: args[0].value.at, end: args[0].value.end)
            }
            return t
        }
        if name == "min" || name == "max" {
            try expectArgs(name, labels, ["", ""])
            let want = plainOf(expected)
            var ta: Ty
            var tb: Ty
            // `max(x, .pi)`
            let ofSecond = isImplicitMember(args[1].value)
            if isImplicitMember(args[0].value) && !ofSecond {
                tb = try expr(args[1].value, want)
                ta = try expr(args[0].value, tb)
            } else {
                ta = try expr(args[0].value, want)
                tb = try expr(args[1].value, ofSecond ? ta : want)
            }
            let la = isLiteral(args[0].value)
            let lb = isLiteral(args[1].value)
            if !same(ta, tb) && isNumeric(tb) && la && (!lb || (same(ta, .int) && isFloat(tb))) {
                ta = try expr(args[0].value, tb)
            } else if !same(ta, tb) && isNumeric(ta) && lb && (!la || (same(tb, .int) && isFloat(ta))) {
                tb = try expr(args[1].value, ta)
            }
            if !same(ta, tb) || !isNumeric(ta) {
                throw CheckError(
                    message:
                    "'\(name)' requires two numbers of the same type, found '\(display(ta))' and '\(display(tb))'")
            }
            return ta
        }
        if name == "precondition" {
            var labeled = false
            for l in labels where !l.isEmpty {
                labeled = true
            }
            if args.isEmpty || args.count > 2 || labeled {
                throw CheckError(message: "'precondition' takes a condition and an optional message")
            }
            try cond(args[0].value)
            if args.count == 2 {
                let t = try expr(args[1].value, .string)
                if !same(t, .string) {
                    throw mismatch(t, .string).within(args[1].value.at, end: args[1].value.end)
                }
            }
            return .void
        }
        if name == "fatalError" {
            var labeled = false
            for l in labels where !l.isEmpty {
                labeled = true
            }
            if args.count > 1 || labeled {
                throw CheckError(message: "'fatalError' takes an optional message")
            }
            if args.count == 1 {
                let t = try expr(args[0].value, .string)
                if !same(t, .string) {
                    throw mismatch(t, .string).within(args[0].value.at, end: args[0].value.end)
                }
            }
            return .void
        }
        if name == "String" && (labels == ["decoding", "as"] || labels == ["validating", "as"]) {
            var coding = ""
            if case .member(let b, "self") = args[1].value.kind {
                if case .name(let u) = b.kind {
                    coding = u.hasPrefix("Unicode.") ? String(u.dropFirst(8)) : u
                } else if case .member(let unicode, let u) = b.kind, case .name("Unicode") = unicode.kind {
                    coding = u
                }
            }
            if labels[0] == "validating" && ["UTF8", "UTF16", "UTF32"].contains(coding) {
                return try redirect(.name("__tsValid" + coding), [unlabeled(args[0].value)], expected)
            }
            if coding == "UTF16" || coding == "UTF32" {
                return try redirect(.name("__tsStringOf" + coding), [unlabeled(args[0].value)], expected)
            }
            if coding != "UTF8" {
                throw CheckError(
                    message: "only 'UTF8.self', 'UTF16.self' and 'UTF32.self' are supported here", at: args[1].value.at,
                    end: args[1].value.end)
            }
            let bytes = Ty.array(.sized("UInt8"))
            let t = try expr(args[0].value, bytes)
            if case .named = t, !same(t, .named("Data")), conforms(t, "Sequence") {
                return try redirect(.name("__tsStringOfBytes"), [Arg(label: "", value: args[0].value)], expected)
            }
            if !same(t, bytes) && !same(t, .named("Data")) {
                throw CheckError(
                    message: "'String(decoding:as:)' needs '[UInt8]' bytes, not '\(display(t))'", at: args[0].value.at, end: args[0].value.end)
            }
            return .string
        }
        if name == "Int" && labels == ["", "radix"] {
            // The library's `__tsParseInt(_:_:)`.
            let sig = Sig(name: "__tsParseInt", labels: ["", ""], params: [.string, .int], ret: .optional(.int))
            try checkArgs(args, sig)
            return sig.ret
        }
        if let target = numericByName(name) {
            let truncating = args.count == 1 && labels[0] == "truncatingIfNeeded"
            // `T(integerLiteral: 5)` in generic code.
            let ofLiteral = labels == ["integerLiteral"] || (labels == ["floatLiteral"] && !isInteger(target))
            if args.count != 1 || (!labels[0].isEmpty && !truncating && !ofLiteral) {
                throw CheckError(message: "'\(name)(_:)' takes exactly one unlabeled argument")
            }
            if truncating && !isInteger(target) {
                throw CheckError(
                    message: "'\(name)' has no initializer 'init(truncatingIfNeeded:)'", at: args[0].value.at, end: args[0].value.end)
            }
            // (`Double(xs.reduce(0, +))` says nothing about the sum.)
            let t = try expr(args[0].value, truncating || callsMethod(args[0].value) ? nil : target)
            if truncating && !isInteger(t) {
                throw CheckError(
                    message: "'\(name)(truncatingIfNeeded:)' requires an integer, found '\(display(t))'",
                    at: args[0].value.at, end: args[0].value.end)
            }
            if !truncating && isSubstring(t) {
                return try redirect(.name(name), [unlabeled(substringText(args[0].value))], expected)
            }
            if same(t, .string) && !truncating {
                // Parsing: `Int("42")` is an optional.
                return .optional(target)
            }
            if !isNumeric(t) {
                throw CheckError(
                    message: "no exact matches in call to initializer '\(name)(_:)' for type '\(display(t))'", at: args[0].value.at, end: args[0].value.end)
            }
            return target
        }
        if name == "String" {
            if labels == [""], let scalar = smallScalar(args[0].value) {
                return try redirect(.name("String"), [unlabeled(scalar)], expected)
            }
            if args.count == 1 && (labels[0].isEmpty || labels[0] == "describing") {
                let t = try value(args[0].value, nil)
                if isSubstring(t) {
                    return try redirect(.name("String"), [Arg(label: labels[0], value: substringText(args[0].value))], expected)
                }
                // `String(s.unicodeScalars.filter { ... })`: the text they make.
                if labels[0].isEmpty, let u = arrayElem(t), same(u, .named("Unicode.Scalar")) {
                    return try redirect(.name("__tsTextOfScalars"), [unlabeled(args[0].value)], expected)
                }
                if labels[0].isEmpty, case .named(let s) = t, sequenceIterator(s) != nil,
                    let elem = try? memberType(t, "Element"), same(elem, .character)
                {
                    let chars = Expr.call(.name("__tsCollect"), [unlabeled(args[0].value)])
                    return try redirect(.name("String"), [unlabeled(chars)], nil)
                }
                switch t {
                case .null:
                    throw CheckError(
                        message: "cannot convert a value of type '\(display(t))' to 'String'", at: args[0].value.at, end: args[0].value.end)
                default:
                    break
                }
            } else if labels == ["repeating", "count"] {
                try exprOf(args[0].value, .string)
                try exprOf(args[1].value, .int)
            } else {
                throw CheckError(message: "'String' initializers take one value, 'describing:', or 'repeating:count:'")
            }
            return .string
        }
        if name == "Character" {
            try expectArgs(name, labels, [""])
            if let scalar = smallScalar(args[0].value) {
                return try redirect(.name("Character"), [unlabeled(scalar)], expected)
            }
            let t = try expr(args[0].value, .character)
            if !same(t, .character) && !same(t, .string) && !same(t, .named("Unicode.Scalar")) {
                throw mismatch(t, .character).within(args[0].value.at, end: args[0].value.end)
            }
            return .character
        }
        if name == "print" {
            for a in args {
                if a.label.isEmpty {
                    switch try expr(a.value, nil) {
                    case .null:
                        throw CheckError(
                            message: "'nil' is not compatible with expected argument type 'Any'", at: a.value.at, end: a.value.end)
                    default:
                        break
                    }
                } else if a.label == "separator" || a.label == "terminator" {
                    let t = try expr(a.value, .string)
                    if !same(t, .string) {
                        throw mismatch(t, .string).within(a.value.at, end: a.value.end)
                    }
                } else {
                    throw CheckError(message: "extraneous argument label '\(a.label):' in call", at: a.value.at, end: a.value.end)
                }
            }
            return .void
        }
        try checkOuter(name, access.nameAt, access.place.nameEnd)
        var cands: [Sig] = []
        let names = functionNames(name)
        for s in funcs where names.contains(s.name) {
            cands.append(s)
        }
        let pool = cands
        cands = sortedByLabels(cands)
        for g in genericFuncs where names.contains(g.name) {
            var sig = Sig(name: name, labels: paramLabels(g), params: [], ret: .void)
            sig.defaults = paramDefaults(g)
            sig.passing = paramPassing(g)
            noteDelaying(g.name, sig.passing)
            cands.append(sig)
        }
        (args, labels) = try takingDefaults(cands, args, labels, nil, name, false)
        var named = false
        var generic: [GenericCandidate] = []
        for n in names {
            for g in genericFuncs where g.name == n && paramLabels(g) == labels {
                generic.append(GenericCandidate(decl: g))
            }
        }
        for first in pool {
            named = true
            if first.labels == labels {
                if !generic.isEmpty, try !takesPlain(pool, first, args, names.count > 1 ? name : "", expected, generic) {
                    break
                }
                let s = try overload(pool, first, args, names.count > 1 ? name : "", expected)
                try checkArgs(args, s)
                return s.ret
            }
        }
        if !generic.isEmpty {
            let sig = try genericCall(generic, args, expected)
            try checkArgs(args, sig)
            return sig.ret
        }
        if let t = variable {
            throw CheckError(message: "cannot call value of non-function type '\(display(t))'", at: calleePlace)
        }
        if !named {
            for g in genericFuncs where names.contains(g.name) {
                throw similarName(CheckError(message: "cannot find '\(name)' in scope", at: calleePlace), name)
            }
        }
        if named {
            throw CheckError(message: "no '\(name)' accepts the argument labels '(\(labelsText(labels)))'").noted(all: foundCandidates(pool.map { $0.shown }))
        }
        throw similarName(CheckError(message: "cannot find '\(name)' in scope", at: calleePlace), name)
    }

    // Records a generic function after checking its signature with
    // stand-in type arguments.
    func checkFuncName(_ f: FuncDecl) throws {
        let n = f.name
        if structs[n] != nil || isBuiltinTypeName(n) || isBuiltinFuncName(n) {
            throw CheckError(message: "'\(n)' is already declared and cannot be redeclared as a function", at: f.nameAt)
        }
    }

    mutating func declareGeneric(_ f: FuncDecl) throws {
        try checkFuncName(f)
        var stand: [String: Ty] = [:]
        for g in f.generics {
            if stand[g.name] != nil {
                throw CheckError(message: "invalid redeclaration of '\(g.name)'", at: g.at)
            }
            stand[g.name] = .int
            for k in 0..<g.constraints.count where !isConstraint(g.constraints[k]) {
                let c = g.constraints[k]
                throw CheckError(message: notConstraint(g.name, c), at: placeAt(g.constraintsAt, k))
            }
        }
        typeParams = stand
        genericsOK = true
        for g in f.generics {
            placeholders[g.name] = g.constraints
        }
        defer {
            typeParams = [:]
            genericsOK = false
            placeholders = [:]
        }
        let sig = try signature(f, nil)
        try noncopyableParams(f)
        for g in genericFuncs where g.name == f.name && paramLabels(g) == sig.labels && repeats(g, f) {
            throw CheckError(message: "invalid redeclaration of '\(redeclaredName(sig.name, sig.labels))'", at: f.nameAt)
        }
        genericFuncs.append(f)
    }

    // The type `t` with the parameters bound so far, or nil if it mentions
    // one that is not bound yet.
    // A parameter whose type is a `~Copyable` generic parameter must say
    // whether it borrows or consumes the value.
    func noncopyableParams(_ f: FuncDecl) throws {
        for p in f.params {
            if case .name(let n) = p.type.kind, !p.isInout, p.convention.isEmpty {
                for g in f.generics where g.noncopyable && g.name == n {
                    throw CheckError(
                        message: "parameter of noncopyable type '\(n)' must specify ownership", at: p.type.at, end: p.type.end)
                        .noted("add 'borrowing' for an immutable reference, or 'consuming' to take ownership")
                }
            }
        }
    }

    mutating func partialType(_ t: TypeRef, _ bound: [String: Ty], _ names: [String]) -> Ty? {
        for n in names where bound[n] == nil && mentionsName(t, n) {
            return nil
        }
        let saved = typeParams
        typeParams = bound
        defer { typeParams = saved }
        return try? resolve(t)
    }

    // The contextual type of a closure argument for parameter type `t`:
    // its parameter types must be known; an unknown result (`.null`) is
    // inferred from the closure's body.
    mutating func closureHint(_ t: TypeRef, _ bound: [String: Ty], _ names: [String]) -> Ty? {
        let saved = typeParams
        typeParams = bound
        for n in names where bound[n] == nil {
            typeParams[n] = .unknown
        }
        defer { typeParams = saved }
        return try? resolve(t)
    }

    // Moves the generic methods of type `name` out of `methods` into
    // `genericMethods`, after checking their signatures with stand-in type
    // arguments. `outer` binds the type's own generic parameters.
    mutating func takeGenericMethods(_ name: String, _ methods: [FuncDecl], _ outer: [String: Ty]) throws -> [FuncDecl] {
        var plain: [FuncDecl] = []
        for declared in methods {
            var m = declared
            m.isMutating = m.isMutating && !(structs[name]?.isClass == true && isNamed(m.name, subscriptSetter))
            if m.generics.isEmpty {
                plain.append(m)
                continue
            }
            let outer = memberParams(m, outer)
            var params = outer
            for g in m.generics {
                if outer[g.name] != nil {
                    throw CheckError(
                        message: "generic parameter '\(g.name)' shadows the type's generic parameter", at: g.at)
                }
                if params[g.name] != nil {
                    throw CheckError(message: "invalid redeclaration of '\(g.name)'", at: g.at)
                }
                params[g.name] = .int
                for k in 0..<g.constraints.count where !isConstraint(g.constraints[k]) {
                    let c = g.constraints[k]
                    throw CheckError(message: notConstraint(g.name, c), at: placeAt(g.constraintsAt, k))
                }
            }
            let saved = (typeParams, placeholders, genericsOK)
            typeParams = params
            placeholders = [:]
            for g in m.generics {
                placeholders[g.name] = g.constraints
            }
            genericsOK = true
            defer { (typeParams, placeholders, genericsOK) = saved }
            let sig = try signature(m, name)
            try noncopyableParams(m)
            for other in genericMethods[name] ?? [] where other.decl.kind == m.kind && other.decl.name == m.name {
                if paramLabels(other.decl) == sig.labels && repeats(other.decl, m) {
                    throw CheckError(
                        message: "invalid redeclaration of '\(redeclaredName(m.name, sig.labels))'", at: m.nameAt)
                }
            }
            genericMethods[name, default: []].append(GenericMethod(decl: m, outer: outer))
        }
        return plain
    }

    // The type that a closure argument for the parameter type `takes` of `g`
    // needs for the call to give a `expected`, if its own type `has` (nil for
    // one that can't be checked alone) does not lead to that.
    mutating func wantedClosure(
        _ takes: TypeRef, _ g: FuncDecl, _ expected: Ty?, _ has: Ty?, _ names: [String], _ bound: [String: Ty], _ owner: String?
    ) -> Ty? {
        guard case .function(_, let gives, _) = takes.kind, let ret = g.ret, let want = expected else {
            return nil
        }
        if !names.contains(where: { bound[$0] == nil && mentions(gives, $0) && mentions(ret, $0) }) {
            return nil
        }
        let savedSelf = resolveSelf
        resolveSelf = owner ?? resolveSelf
        defer { resolveSelf = savedSelf }
        if let t = has {
            var own = bound
            if (try? unify(takes, t, names, &own)) != nil, let gets = partialType(ret, own, names),
                hasUnknown(gets) || convertible(gets, want)
            {
                return nil
            }
        }
        var wants = [want]
        if let inner = withoutOptionals(want), !same(inner, want) {
            wants.append(inner)
        }
        for w in wants {
            var told = bound
            if (try? unify(ret, w, names, &told)) != nil, let t = partialType(takes, told, names), !hasUnknown(t) {
                if let h = has, same(t, h) {
                    continue
                }
                return t
            }
        }
        return nil
    }

    // The type of parameter `p` of `g` if the call is to be an `expected`.
    mutating func toldByResult(_ p: TypeRef, _ g: FuncDecl, _ expected: Ty?, _ names: [String], _ bound: [String: Ty]) -> Ty? {
        guard let r = g.ret, let want = expected else {
            return nil
        }
        var told = bound
        guard (try? unify(r, want, names, &told)) != nil else {
            return nil
        }
        return partialType(p, told, names)
    }

    // Whether a function's parameters are not all known.
    func hasOpenParams(_ t: Ty?) -> Bool {
        if case .function(let takes, _, _)? = t {
            return takes.contains(where: { hasUnknown($0) })
        }
        return false
    }

    // What is known of the type arguments of the type `p` of a parameter
    // whose argument `e` makes a value of that type.
    mutating func knownArguments(_ e: Expr, _ p: TypeRef, _ bound: [String: Ty], _ names: [String]) -> (String, [Ty?])? {
        guard case .generic(let n, let of) = p.kind, case .call(.name(let made), _) = e.kind, made == n else {
            return nil
        }
        var known: [Ty?] = []
        for t in of {
            var k = partialType(t, bound, names)
            if let found = k, hasUnknown(found) {
                k = nil
            }
            known.append(k)
        }
        return (n, known)
    }

    // Infers the type arguments of a call to generic function `g` (or a
    // generic method of `owner`, whose type binds `outer`), and returns
    // the instance's signature, queueing its body.
    mutating func instantiate(
        _ g: FuncDecl, _ args: [Arg], _ expected: Ty?, _ owner: String? = nil, _ outer: [String: Ty] = [:]
    ) throws -> Sig {
        // Errors are about the function's name, or the call of a method.
        let place = owner == nil ? calleePlace : noPlace
        var names: [String] = []
        for p in g.generics {
            names.append(p.name)
        }
        var bound = outer
        var empty: Expr? = nil
        // Plain arguments first, then key paths; closures then see the
        // parameter types those fixed, as in `apply(3) { $0 * 2 }`. What needs
        // its type from the others, such as `.some(1)`, is last.
        for turn in 0..<4 {
            let closures = turn == 2
            for k in 0..<args.count {
                var its = isKeyPath(args[k].value) ? 1 : 0
                if case .closure = args[k].value.kind {
                    its = 2
                }
                // `Int.init`, which the parameter types choose, too.
                var ofType = false
                if case .function = g.params[k].type.kind, case .member(let base, _) = args[k].value.kind, mayNameType(base) {
                    ofType = true
                    its = 2
                }
                // `apply(max, 1, 2)`: so do they for a generic function.
                if case .function = g.params[k].type.kind, isGenericFunction(args[k].value) {
                    its = 2
                }
                // (`set(\.tags, to: [])`: the key path says it.)
                if isImplicitMember(args[k].value) || takesType(args[k].value) && pathGives(g.params[k].type, args, g.params) {
                    its = 3
                }
                if its != turn {
                    continue
                }
                let p = g.params[k].type
                var probe = args[k].value
                if case .inOut(let inner) = probe.kind {
                    probe = inner
                }
                let savedSelf = resolveSelf
                resolveSelf = owner ?? resolveSelf
                var hint = closures ? closureHint(p, bound, names) : partialType(p, bound, names)
                // `let add: (Int) -> (Int) -> Int = curry(+)`: the result says it.
                if closures, hasOpenParams(hint), let r = g.ret, let whole = expected {
                    for want in [whole, withoutOptionals(whole) ?? whole] where hasOpenParams(hint) {
                        var told = bound
                        if (try? unify(r, want, names, &told)) != nil, let t = closureHint(p, told, names),
                            !hasOpenParams(t)
                        {
                            hint = t
                        }
                    }
                }
                if ofType && hasOpenParams(hint) {
                    hint = nil
                }
                // `reduce(into: [:]) { $0[$1] = 1 }`: the closure says it.
                if closures, let (r, literal) = unknownLiteral(p, g, args, bound), let want = hint {
                    resolveSelf = savedSelf
                    if let t = filledLiteral(literal, probe, want) {
                        bound[r] = t
                    }
                    resolveSelf = owner ?? resolveSelf
                    hint = closureHint(p, bound, names)
                }
                let range = isLiteralRange(probe)
                if hint == nil, range || isArrayLiteral(probe), case .name(let n) = p.kind {
                    // `[]` for an `S: Sequence` with `S.Element == T`: a `[T]`.
                    // And `0..<16` a range of `T`.
                    for q in g.generics where q.name == n {
                        for r in q.assocReqs {
                            if case .same("Element", _, let tr) = r, let elem = partialType(tr, bound, names) {
                                if !range {
                                    hint = .array(elem)
                                } else if isInteger(elem) && !same(elem, .int) {
                                    hint = try genericType(rangeType(probe), [elem])
                                }
                            }
                        }
                    }
                }
                if hint == nil && (isLiteral(probe) || isText(probe)) {
                    resolveSelf = savedSelf
                    hint = try literalHint(g, args, probe, p, expected, bound)
                    resolveSelf = owner ?? resolveSelf
                    if hint == nil, let t = combinedType(g, args, p, names, bound), takesLiteral(probe, t) {
                        hint = t
                    }
                    if hasFraction(probe), let t = hint, isInteger(t) {
                        hint = nil
                    }
                }
                // An empty literal says nothing: the result might, or a
                // closure's parameters.
                // (The bounds of `1...6` can be of any type of number.)
                if hint == nil && (range || saysNothing(probe)) {
                    if let r = g.ret, let want = expected {
                        var told = bound
                        if (try? unify(r, want, names, &told)) != nil {
                            hint = partialType(p, told, names)
                        }
                    }
                    if range {
                        var bounds: Ty? = nil
                        if let h = hint, case .named(let n) = h {
                            bounds = typeMembers[n]?.params["Bound"]
                        }
                        if bounds.map({ isNumeric($0) }) != true {
                            hint = nil
                        }
                    } else if hint == nil {
                        resolveSelf = savedSelf
                        empty = empty ?? probe
                        continue
                    }
                }
                // `mapped(xs) { .some($0) }`: the result says it.
                if closures, let h = hint, hasUnknown(h), givesImplicitMember(probe), let r = g.ret,
                    let want = withoutOptionals(expected)
                {
                    var told = bound
                    if (try? unify(r, want, names, &told)) != nil {
                        hint = closureHint(p, told, names)
                    }
                }
                // `\.name` for a `KeyPath<T, V>`: `T` may be known.
                var path: (String, Ty?)? = nil
                if turn == 1, case .generic(let family, let of) = p.kind, isPathType(family) {
                    var root = partialType(of[0], bound, names)
                    // `people.sorted(by: ascending(\.age))`: the result says it.
                    if root == nil, let r = g.ret, let want = withoutOptionals(expected) {
                        var told = bound
                        if (try? unify(r, want, names, &told)) != nil {
                            root = partialType(of[0], told, names)
                        }
                    }
                    path = (family, root)
                }
                toldArguments = hint == nil ? knownArguments(probe, p, bound, names) : nil
                resolveSelf = savedSelf
                if case .function = p.kind, !g.params[k].escaping {
                    nonescapingArg = isClosureArg(probe)
                    escapes.lend(probe)
                }
                defer { nonescapingArg = false }
                // `twice { $0 + 1 }`: the literals say it.
                if closures && hasOpenParams(hint) {
                    probe = closureWithTypes(probe)
                } else if hint == nil && g.params[k].variadic, case .array(let all) = probe.kind {
                    // (Those that say nothing get their types from the others.)
                    let typed = all.map { closureWithTypes($0) }
                    let known = typed.filter { untypedParams($0) == nil }
                    probe = Expr.array(known.isEmpty ? typed : known).placed(like: probe)
                }
                // `show(.warning)`: of a type that an extension of `P` says.
                if turn == 3, hint == nil, let chain = parameterStatic(probe, p, g.generics) {
                    probe = chain
                }
                var t: Ty
                if let (family, root) = path {
                    t = try keyPathType(probe, root, family)
                } else {
                    // `let all: [any P] = xs.map { S($0) }`: the result says
                    // what the closure gives.
                    do {
                        t = try expr(probe, hint)
                        if closures, let wanted = wantedClosure(p, g, expected, t, names, bound, owner),
                            (try? expr(probe, wanted)) != nil
                        {
                            t = wanted
                        }
                    } catch {
                        if closures {
                            guard let wanted = wantedClosure(p, g, expected, nil, names, bound, owner),
                                (try? expr(probe, wanted)) != nil
                            else {
                                throw error
                            }
                            t = wanted
                        } else {
                            // `people.sorted(by: by(\.age, then: by(\.name)))`:
                            // the result says it.
                            guard hint == nil, case .call = probe.kind,
                                let wanted = toldByResult(p, g, expected, names, bound), let found = try? expr(probe, wanted)
                            else {
                                throw error
                            }
                            t = found
                        }
                    }
                }
                if !isOpaqueUnknown(t) {
                    do {
                        try unify(p, t, names, &bound)
                    } catch let error as CheckError {
                        throw error.within(args[k].value.at, end: args[k].value.end)
                    }
                    // The `T.Type` of what an `any P.Type` holds.
                    if let n = metatypeParam(p), names.contains(n), bound[n] == nil, let any = heldByMetatype(t) {
                        bound[n] = any
                    }
                }
            }
            // `same(1, nil)`: `T` is an optional.
            for (a, q) in zip(args, g.params) where isNilLiteral(a.value) {
                guard case .name(let n) = q.type.kind, let t = bound[n], optionalInner(t) == nil,
                    let p = g.generics.first(where: { $0.name == n })
                else {
                    continue
                }
                let fits = ["Equatable", "Hashable", "Sendable", "Encodable", "Decodable"]
                if p.constraints.allSatisfy({ fits.contains($0) }) {
                    bound[n] = .optional(t)
                }
            }
            // `where S.Element == (K, V)` says what `K` and `V` are.
            for p in g.generics {
                if bound[p.name] == nil {
                    // `where T == S.Element` says what `T` is.
                    for r in p.assocReqs {
                        if case .same("", _, let tr) = r, bound[p.name] == nil, let t = partialType(tr, bound, names),
                            !hasUnknown(t)
                        {
                            bound[p.name] = t
                        }
                    }
                }
                guard let base = bound[p.name] else {
                    continue
                }
                for r in p.assocReqs {
                    if let (tr, t) = toldType(r, base) {
                        var told = bound
                        // A type that differs is reported with the other
                        // requirements.
                        do {
                            try unify(tr, t, names, &told)
                            bound = told
                        } catch {}
                    }
                }
            }
        }
        if let r = g.ret, let want = expected {
            var missing = false
            for n in names where bound[n] == nil {
                missing = true
            }
            if missing {
                try unify(r, want, names, &bound)
            }
        }
        // `run { 1 }` for a `() throws(E) -> T`: nothing throws.
        for p in g.generics where bound[p.name] == nil && throwsParam(g, p.name) {
            bound[p.name] = .named("Never")
        }
        for p in g.generics {
            // The type that an `any P.Type` holds.
            if hasMetatypes, let t = bound[p.name], case .existential(let ps) = t,
                let i = g.params.firstIndex(where: { metatypeParam($0.type) == p.name }), i < args.count,
                namesHeldType(args[i].value)
            {
                let all = protocolClosure(ps)
                if p.constraints.allSatisfy({ all.contains($0) }),
                    let sig = try openedGeneric(g, bound, owner, p.name, place)
                {
                    return sig
                }
            }
            guard let t = bound[p.name] else {
                if let e = empty {
                    throw CheckError(message: "empty collection literal requires an explicit type", at: e.at, end: e.end)
                }
                throw CheckError(message: "generic parameter '\(p.name)' could not be inferred", at: place)
            }
            if !p.noncopyable && isNoncopyable(t) {
                throw CheckError(
                    message: "noncopyable type '\(display(t))' cannot be substituted for copyable generic parameter '\(p.name)' in '\(g.name)'", at: place)
                    .noted("declare it as '\(p.name): ~Copyable'")
            }
            var what = "global function"
            if owner != nil {
                what = g.kind == "static" ? "static method" : g.kind == "init" ? "initializer" : "instance method"
            }
            let shown = g.kind == "init" ? "init(\(labelsText(paramLabels(g))))" : g.name
            // (`any Error` is an `Error` itself.)
            let isError = same(t, anyError) && throwsParam(g, p.name)
            for c in p.constraints where !(isError && c == "Error") && !conforms(t, c) {
                // The function gets what an `any P` holds, but not of
                // `x as any P`.
                var kept = false
                for (i, a) in args.enumerated() where i < g.params.count {
                    if case .cast(_, "as", _) = a.value.kind, mentions(g.params[i].type, p.name) {
                        kept = true
                    }
                }
                if !kept, case .existential(let ps) = t, protocolClosure(ps).contains(c),
                    let sig = try openedGeneric(g, bound, owner, p.name, place)
                {
                    return sig
                }
                let must = constraints.userClasses[c] != nil ? "inherit from" : "conform to"
                throw CheckError(message: "\(what) '\(shown)' requires that '\(display(t))' \(must) '\(c)'", at: place)
            }
        }
        return try instance(g, bound, owner, place)
    }

    // The signature of the instance of `g`, a member of `owner` if any, for
    // the type arguments `bound`, which meet its constraints.
    mutating func instance(_ g: FuncDecl, _ bound: [String: Ty], _ owner: String?, _ place: Int) throws -> Sig {
        var key = "\(g.name)(\(paramLabels(g).joined(separator: ":")))<"
        if let o = owner {
            key = o + "." + g.kind + " " + key
        }
        for p in g.generics {
            key += display(bound[p.name]!) + ","
        }
        // (Others can have the same name and labels.)
        key += "#\(g.nameAt)"
        if owner == "AnyHashable", g.nameAt == noPlace, let held = bound["H"] {
            try noteHashable(held)
        }
        if g.nameAt == noPlace {
            if g.name == "dump", let held = bound["T"] {
                noteErased(held, .existential([]))
            } else if owner == "Mirror", let all = bound["C"], let held = try? memberType(all, "Element") {
                noteErased(held, .existential([]))
            }
        }
        if g.nameAt == noPlace, let r = g.ret {
            key += typeText(r)
        }
        if g.nameAt == noPlace {
            key += g.params.map { $0.isInout ? "&" : "_" }.joined()
            key += g.generics.map { $0.constraints.joined(separator: "&") }.joined(separator: ",")
        }
        // (A method's can name associated types of its owner.)
        let around = resolveSelf
        resolveSelf = owner ?? around
        do {
            try checkAssocReqs("global function '\(g.name)'", g.generics, bound, place)
        } catch {
            resolveSelf = around
            throw error
        }
        resolveSelf = around
        let saved = (typeParams, genericsOK)
        typeParams = bound
        genericsOK = true
        defer { (typeParams, genericsOK) = saved }
        var declared = try signature(g, owner)
        declared.decl = g.nameAt
        if let o = owner {
            declared.owner = o
            declared.kind = g.kind
            declared.isInstance = true
        }
        let sig = keep(g, declared, owner)
        if !instances.contains(key) {
            if instances.count >= 10_000 {
                throw CheckError(
                    message: "too many generic instantiations (is a generic function recursive on ever larger types?)")
            }
            instances.append(key)
            if owner == nil ? libraryGenerics[g.name] == nil : !isLibraryType(owner!) {
                pending.append(PendingBody(decl: g, sig: sig, types: bound, owner: owner))
            }
        }
        return sig
    }

    // Matches parameter type `tr` against argument type `t`, binding the
    // generic parameters in `names`.
    func unify(_ tr: TypeRef, _ t: Ty, _ names: [String], _ bound: inout [String: Ty]) throws {
        switch tr.kind {
        case .name(let n) where names.contains(n):
            let t = asValue(t)
            switch t {
            case .null:
                return
            default:
                if hasUnknown(t) {
                    return
                }
            }
            if let old = bound[n] {
                // (A value can be an optional.)
                if let inner = optionalInner(old), same(inner, t) {
                    return
                }
                if let inner = optionalInner(t), same(inner, old) {
                    bound[n] = t
                    return
                }
                if case .named(let a) = old, case .named(let b) = t, a != b {
                    // The class that both are.
                    if isSubclass(b, a) {
                        return
                    }
                    if isSubclass(a, b) {
                        bound[n] = t
                        return
                    }
                }
                if !same(old, t) {
                    throw CheckError(
                        message:
                        "conflicting arguments to generic parameter '\(n)' ('\(display(old))' vs. '\(display(t))')")
                }
                return
            }
            bound[n] = t
        case .optional(let inner):
            try unify(inner, optionalInner(t) ?? t, names, &bound)
        case .array(let elem):
            if case .array(let te) = t {
                try unify(elem, te, names, &bound)
            }
        case .dict(let k, let v):
            if case .dict(let tk, let tv) = t {
                try unify(k, tk, names, &bound)
                try unify(v, tv, names, &bound)
            }
        case .tuple(_, let es):
            if case .tuple(_, let ts) = t, ts.count == es.count {
                for k in 0..<es.count {
                    try unify(es[k], ts[k], names, &bound)
                }
            }
        case .function(let ps, let written, _):
            if case .function(let tps, let tr2, let effects) = t, tps.count == ps.count {
                for k in 0..<ps.count {
                    try unify(ps[k], tps[k], names, &bound)
                }
                let (r, thrown) = splitThrows(written)
                // (One that does not throw says nothing: any `E` will do.)
                if throwsIn(effects), let e = thrown {
                    try unify(e, errorIn(effects) ?? anyError, names, &bound)
                }
                try unify(r, tr2, names, &bound)
            } else if case .function(let tps, let tr2, let effects) = t, ps.count == 1, tps.count > 1, !hasUnknown(t) {
                // `zip(a, b).map(add)`: one tuple for all parameters.
                var told = bound
                if (try? unify(ps[0], .tuple(tps.map { _ in "" }, tps), names, &told)) != nil {
                    bound = told
                }
                let (r, thrown) = splitThrows(written)
                if throwsIn(effects), let e = thrown {
                    try unify(e, errorIn(effects) ?? anyError, names, &bound)
                }
                try unify(r, tr2, names, &bound)
            }
        case .existential:
            // What `t` says about the parameters in `any P<T>`.
            for r in tr.primary {
                guard case .same(let a, _, let want) = r else {
                    continue
                }
                if case .existential(let ps) = t {
                    if let known = bounds(ps).first(where: { $0.0 == a }) {
                        try unify(want, known.1, names, &bound)
                    }
                } else {
                    var trial = self
                    if let known = try? trial.memberType(t, a) {
                        try unify(want, known, names, &bound)
                    }
                }
            }
        case .generic(inoutName, let args):
            if case .inoutOf(let given) = t {
                try unify(args[0], given, names, &bound)
            }
        case .generic(let n, let args) where args.count == 1 && (n == "UnsafePointer" || n == "UnsafeMutablePointer"):
            if case .pointer(let to, _) = t {
                try unify(args[0], to, names, &bound)
            } else if slotsName(t) != nil || isOwnedSlots(t), case .named(let n) = t, let to = typeMembers[n]?.params["Pointee"] {
                try unify(args[0], to, names, &bound)
            }
        case .generic, .member:
            // `Node<T>` against an instance `Node<Int>`.
            guard let written = genericName(tr), case .named(let inst) = t, inst.contains("<"),
                genericBase(inst) == written.name || isPathKind(genericBase(inst), written.name), let members = typeMembers[inst]
            else {
                return
            }
            let g = written.name
            let refs = written.args
            var generics: [GenericParam] = []
            if let d = genericStructs[g] {
                generics = d.generics
            } else if let d = genericEnums[g] {
                generics = d.generics
            }
            if generics.count != refs.count {
                return
            }
            for k in 0..<refs.count {
                if let at = members.params[generics[k].name] {
                    try unify(refs[k], at, names, &bound)
                }
            }
        default:
            return
        }
    }

    // Whether any type `t` conforms to protocol `p`.
    func conforms(_ t: Ty, _ p: String) -> Bool {
        if p.hasSuffix(".Type") {
            if let of = metatypeOf(t) {
                return conforms(of, String(p.dropLast(5)))
            }
            return false
        }
        if p == "Sendable" {
            return isSendable(t, [])
        }
        if p == "BitwiseCopyable" {
            return isBitwiseCopyable(t)
        }
        if p == "AnyObject" {
            return isClass(t) && !isNoncopyable(t)
        }
        // `Codable` only stands for the two.
        if p == "Codable" && givenProtocols[p] != nil {
            return conforms(t, "Encodable") && conforms(t, "Decodable")
        }
        if case .named(let n) = t {
            return conformsTo(n, p)
        }
        if extensionConforms(t, p) || numberConforms(t, p) || builtinLiteral(t, p)
            || (p == "CustomDebugStringConvertible" && givenProtocols[p] != nil && builtinDebug(t))
        {
            return true
        }
        switch p {
        case "Sequence":
            return builtinElement(t) != nil
        case "Collection", "BidirectionalCollection", "RandomAccessCollection", "MutableCollection",
                "RangeReplaceableCollection", "StringProtocol":
            return givenProtocols[p] != nil
                && ((arrayElem(t) != nil && p != "StringProtocol") || (same(t, .string) && conformsAlready("String", p)))
        case "Equatable":
            return equatable(t)
        case "Hashable":
            return isHashable(t)
        case "Comparable":
            return isNumeric(t) || same(t, .string) || same(t, .character) || isPointer(t)
        case "LosslessStringConvertible":
            return givenProtocols[p] != nil && (isNumeric(t) || same(t, .string) || same(t, .bool) || same(t, .character))
        case "CustomStringConvertible":
            return isNumeric(t) || same(t, .string) || same(t, .bool) || same(t, .character)
        case "Error":
            return same(t, anyError)
        default:
            return false
        }
    }

    // Whether a `Sendable` type `owner` may hold a `t` in its property or
    // enum case `name`: functions must be declared `@Sendable`.
    func isSendableMember(_ name: String, _ t: Ty, _ owner: String) -> Bool {
        if isSendable(t, [owner]) {
            return true
        }
        let written = name.hasPrefix("$") ? String(name.dropFirst()) : name
        return sendableNames[written] != nil && functionsIn(t, [owner])
    }

    // Whether values of type `t` hold functions, other than in objects.
    func functionsIn(_ t: Ty, _ seen: [String]) -> Bool {
        switch t {
        case .optional(let e), .array(let e):
            return functionsIn(e, seen)
        case .dict(let k, let v):
            return functionsIn(k, seen) || functionsIn(v, seen)
        case .tuple(_, let ts):
            for e in ts where functionsIn(e, seen) {
                return true
            }
            return false
        case .function:
            return true
        case .named(let n):
            guard let info = structs[n], !info.isClass, !info.isActor, !seen.contains(n), !n.hasPrefix("__") else {
                return false
            }
            for f in info.fields {
                if let ft = f.ty, functionsIn(ft, seen + [n]) {
                    return true
                }
            }
            for c in info.cases {
                for p in c.payload where functionsIn(p, seen + [n]) {
                    return true
                }
            }
            return false
        default:
            return false
        }
    }

    // Whether values of type `t` may cross concurrency domains: values of
    // `Sendable` members, actors and types declared `Sendable` (classes
    // and functions are not, implicitly).
    func isSendable(_ t: Ty, _ seen: [String]) -> Bool {
        switch t {
        case .optional(let e), .array(let e):
            return isSendable(e, seen)
        case .dict(let k, let v):
            return isSendable(k, seen) && isSendable(v, seen)
        case .tuple(_, let ts):
            for e in ts where !isSendable(e, seen) {
                return false
            }
            return true
        case .existential(let ps):
            let all = protocolClosure(ps)
            return all.contains("Sendable") || all.contains("Error")
        case .function, .pointer:
            return false
        case .named(let n):
            guard let info = structs[n] else {
                return true
            }
            if info.isActor || seen.contains(n) || conformsTo(n, "Sendable") {
                return true
            }
            // The library's handles for tasks and `Mutex` lock what they share.
            if isLibraryType(n), sharedHandles.contains(genericBase(n)) {
                for a in typeArguments(n) where !isSendable(a, seen + [n]) {
                    return false
                }
                return true
            }
            if info.isClass {
                return false
            }
            var members: [Ty] = []
            for f in info.fields {
                if let ft = f.ty {
                    members.append(ft)
                }
            }
            for c in info.cases {
                members += c.payload
            }
            for m in members where !isSendable(m, seen + [n]) {
                return false
            }
            return true
        default:
            return true
        }
    }

    // `S(...)`: a declared initializer, or else the memberwise one.
    // The notes that list `candidates`, each once.
    func foundCandidates(_ candidates: [String]) -> [String] {
        var out: [String] = []
        for c in candidates.sorted() where out.last != "found candidate '\(c)'" {
            out.append("found candidate '\(c)'")
        }
        return out
    }

    // The functions that stand for the calls of the initializers `init?` of
    // the type `t`.
    func failables(_ t: String) -> [Sig] {
        return structs[t]!.staticMethods.filter { isNamed($0.name, failableName) && !isForwarded(t, $0) }
    }

    func isFailable(_ t: String, _ labels: [String]) -> Bool {
        return failables(t).contains { $0.labels == labels } || genericMember(t, failableName, true, labels) != nil
    }

    // Whether the initializer `sig` of `t` is an `init?`. (All of the library
    // is at the same place.)
    func isFailable(_ t: String, _ sig: Sig) -> Bool {
        return failables(t).contains { $0.decl == sig.decl && $0.labels == sig.labels && sameTypes($0.params, sig.params) }
    }

    // The same for a generic one.
    func isFailable(_ t: String, _ f: FuncDecl) -> Bool {
        return genericCandidates(t, failableName, true).contains { $0.decl == f.nameAt && $0.labels == paramLabels(f) }
    }

    // Whether the initializer of `t` without `?` is meant by a call with these
    // arguments, where there are both kinds with the same labels.
    mutating func picksPlainInit(_ t: String, _ args: [Arg], _ labels: [String], _ expected: Ty?) -> Bool {
        let all = structs[t]!.inits.filter { $0.labels == labels }
        let generic = genericOnes(t, "init", false, labels)
        let plain = generic.filter { !isFailable(t, $0.decl) }
        if plain.isEmpty && all.allSatisfy({ isFailable(t, $0) }) {
            return false
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        do {
            if let first = all.first {
                let sig = try overload(all, first, args, "init", expected)
                try checkArgs(args, sig)
                if try generic.isEmpty || !prefersGeneric(sig, generic, args, expected) {
                    return !isFailable(t, sig)
                }
            }
        } catch {}
        do {
            if !plain.isEmpty {
                let sig = try genericCall(plain, args, expected)
                try checkArgs(args, sig)
                return true
            }
        } catch {}
        return false
    }

    // The properties of a struct that has a memberwise initializer.
    func memberwiseFields(_ item: Item) -> [Field] {
        if case .typeDecl(let d) = item, d.kind == "struct", !d.noncopyable, !ownInit.contains(d.name) {
            return d.body.fields
        }
        return []
    }

    // Gives the type `n` the functions of the requirements `init?` of the
    // protocols `all` that its initializers without `?` meet, among them the
    // memberwise one for `fields`.
    mutating func forwardFailable(
        _ n: String, _ methods: inout [FuncDecl], _ fields: [Field], _ all: [String], _ at: Int, _ end: Int
    ) throws {
        for p in all {
            for r in protocols[p]?.funcs ?? [] where isNamed(r.name, failableName) {
                let labels = methodLabels(r)
                let same = methods.filter { methodLabels($0) == labels }
                let own = same.first(where: { $0.kind == "init" && !$0.throwing })
                let params = own?.params ?? memberwiseInit(fields, at).params
                if params.map({ $0.label ?? "" }) != labels || same.contains(where: { isNamed($0.name, failableName) }) {
                    continue
                }
                // (Its access level is that of the initializer.)
                var made = try failableFactory(params, own?.isAsync ?? false, false, nil, false, own?.nameAt ?? at, own?.nameAt ?? end)
                made.requires = own?.requires ?? []
                forwarded.append("\(n) static \(failableName)(\(labelsText(labels)))")
                methods.append(made)
            }
        }
    }

    // Whether the type `t` has an initializer `init?` for a call with these
    // arguments.
    func callsFailable(_ t: String, _ args: [Arg], _ labels: [String]) -> Bool {
        let all = failables(t) + genericCandidates(t, failableName, true)
        if all.isEmpty || all.contains(where: { $0.labels == labels }) {
            return !all.isEmpty
        }
        let given = withDefaults(all, args, labels).1
        return !structs[t]!.inits.contains { $0.labels == labels } && all.contains { $0.labels == given }
    }

    // Whether `e` calls the initializer that the enum `t` with raw values has
    // by itself.
    func rawValueMaker(_ e: Expr, _ t: String) -> Bool {
        guard case .call(_, let args) = e.kind, args.count == 1, args[0].label == "rawValue", let info = structs[t],
            info.rawType != nil
        else {
            return false
        }
        return !info.inits.contains { $0.labels == ["rawValue"] } && !failables(t).contains { $0.labels == ["rawValue"] }
    }

    // What `self.init(...)` gives `self` in type `t`, which throws in an
    // `init?` if it is `nil`.
    func delegated(_ e: Expr, _ t: String) -> Expr? {
        guard let value = selfInitValue(e, t) else {
            return nil
        }
        if !failable || !rawValueMaker(value, t) {
            return value
        }
        let call = Expr.call(.name("__tsOrNone"), [Arg(label: "", value: value)]).placed(like: e)
        return Expr.tryExpr("plain", call).placed(like: e)
    }

    // The call `e` of an initializer in another, with `try` if it calls one
    // written `init?`: that one throws instead of giving `nil`, which only
    // another `init?` lets out.
    mutating func chaining(_ e: Expr) throws -> Expr {
        var inner = e
        while true {
            if case .tryExpr(_, let x) = inner.kind {
                inner = x
            } else if case .awaitExpr(let x) = inner.kind {
                inner = x
            } else {
                break
            }
        }
        // `super.init(...)!`: a trap instead of `nil`.
        if case .force(let call) = inner.kind, isSuperInit(.expr(call)) || (initsObject(selfType) && isSelfInit(.expr(call))) {
            return try chaining(Expr.tryExpr("forced", call).placed(like: e))
        }
        guard inInit, let s = selfType, case .call(.method(let base, "init"), let args) = inner.kind else {
            return e
        }
        var to = s
        var how = "delegate"
        switch base.kind {
        case .selfRef:
            break
        case .name("super"):
            guard let p = structs[s]!.superclass else {
                return e
            }
            to = p
            how = "chain"
        default:
            return e
        }
        let labels = args.map { $0.label }
        if !callsFailable(to, args, labels) || picksPlainInit(to, args, labels, nil) {
            return e
        }
        if case .tryExpr("forced", _) = e.kind {
            return e
        }
        // An initializer `init!` may be one that traps instead.
        if !failable && failables(to).contains(where: { $0.labels == labels && $0.isImplicit }) {
            directInits[inner.at] = true
            return Expr(kind: .tryExpr("forced", e)).placed(like: e)
        }
        if !failable {
            throw CheckError(
                message:
                "a non-failable initializer cannot \(how) to failable initializer 'init(\(labelsText(labels)))' written with 'init?'",
                at: e.at, end: e.end)
        }
        directInits[inner.at] = true
        if case .tryExpr = e.kind {
            return e
        }
        return Expr(kind: .tryExpr("plain", e)).placed(like: e)
    }

    mutating func initCall(_ name: String, _ info: StructInfo, _ args: [Arg], _ labels: [String]) throws -> Ty {
        if let rt = info.rawType, args.count == 1, labels[0] == "rawValue" {
            let t = try expr(args[0].value, rt)
            try convert(t, rt, args[0].value)
            return .optional(.named(name))
        }
        // (`Box<T>` of such a type has a marked name too.)
        let standsIn = info.superclass != nil && isStandIn(name) && !name.contains("<")
        let direct = standsForInit || directInits[access.place.at] != nil
        let dynamic = (facts.dynamicInit || standsIn) && !direct
        facts.dynamicInit = false
        var args = args
        var labels = labels
        var base = ""
        for ch in name {
            if ch == "<" {
                break
            }
            base.append(ch)
        }
        let keepsMemberwise = !info.isClass && !ownInit.contains(base)
        if !direct && callsFailable(name, args, labels) && !picksPlainInit(name, args, labels, nil) {
            if dynamic, let sig = info.inits.first(where: { $0.labels == labels }) {
                try checkDynamicInit(name, sig)
            }
            let type = Expr.name(name).placed(access.nameAt, end: access.nameAt)
            return try redirect(.method(type, failableName), args, .optional(selfTypeOf(name)))
        }
        // `S(x: 1)` with a `lazy var x`.
        for k in 0..<args.count where keepsMemberwise && fieldNamed(info, lazyPrefix + labels[k]) != nil {
            labels[k] = lazyPrefix + labels[k]
            args[k] = Arg(label: labels[k], value: args[k].value)
        }
        let generics = genericCandidates(name, "init", false)
        // `S()` is the initializer that a struct has by itself before one
        // whose arguments can all be left out.
        let plain = args.isEmpty && keepsMemberwise && !info.isEnum && info.fields.allSatisfy { $0.hasDefault }
        if !plain && (!info.inits.isEmpty || !generics.isEmpty) {
            (args, labels) = try takingDefaults(info.inits + generics, args, labels, name, "init", false)
        }
        // (Not for an initializer that calls this one.)
        let couldOpen = opensInit
        opensInit = !dynamic && !direct
        defer { opensInit = couldOpen }
        if !generics.isEmpty && takesGeneric(info.inits, "init", false, name, args, labels, nil),
            let sig = try genericMethodCall(name, "init", false, args, labels, nil)
        {
            if dynamic {
                try checkDynamicInit(name, sig)
            }
            try checkArgs(args, sig)
            return selfTypeOf(name)
        }
        let memberwise = keepsMemberwise && labels.allSatisfy { l in info.fields.contains(where: { $0.name == l }) }
        if !memberwise && !info.inits.contains(where: { $0.labels == labels }), let error = unmetInit(name, labels) {
            throw error
        }
        if !info.inits.isEmpty || !generics.isEmpty {
            var matching = false
            for sig in info.inits where sig.labels == labels {
                matching = true
            }
            if matching || !keepsMemberwise {
                let real = initName(name, labels, access.nameAt)
                let matches = info.inits.filter { $0.labels == labels }
                if let first = matches.first(where: { $0.name == real }) ?? matches.first {
                    let sig = try overload(matches, first, args)
                    if dynamic {
                        try checkDynamicInit(name, sig)
                    }
                    try checkArgs(args, sig)
                    return selfTypeOf(name)
                }
                throw CheckError(
                    message: "no '\(name)' initializer accepts the argument labels '(\(labelsText(labels)))'")
                    .noted(all: foundCandidates((info.inits + generics).map { "\(name)(\(labelsText($0.labels)))" }))
            }
        }
        if info.isEnum || info.isClass {
            throw CheckError(
                message: "'\(name)' cannot be constructed because it has no accessible initializers", at: calleePlace)
                .noted(info.isClass ? "its superclass has none that this class can use" : "create a value with a case, like '\(name).someCase'")
        }
        var next = 0
        var set: [String] = []
        for f in info.fields {
            if !f.mutable && f.hasDefault {
                continue
            }
            let given = next
            defer {
                if next > given || !f.hasDefault {
                    set.append(f.name)
                }
            }
            if next + 1 == args.count && isTrailingClosure(args[next]), let ft = f.ty, case .function = ft {
                args[next] = Arg(label: f.name, value: args[next].value)
            }
            if next < args.count && args[next].label == f.name {
                guard let ft = f.ty else {
                    throw Unsupported(what: "field type \(name).\(f.name)")
                }
                let t = try expr(args[next].value, ft)
                try convert(t, ft, args[next].value)
                next += 1
            } else if !f.hasDefault {
                let all = info.fields.filter { $0.mutable || !$0.hasDefault }.map { $0.name }
                let memberwise = "the memberwise initializer is '\(name)(\(labelsText(all)))'"
                if next < args.count {
                    let have = args[next].label.isEmpty ? "_" : args[next].label
                    throw CheckError(
                        message: "incorrect argument label in call (have '\(have):', expected '\(f.name):')", at: args[next].value.at, end: args[next].value.end)
                        .noted(memberwise)
                }
                throw CheckError(message: "missing argument for parameter '\(f.name)' in call").noted(memberwise)
            }
        }
        if next < args.count {
            throw CheckError(message: "extra argument in call", at: args[next].value.at, end: args[next].value.end)
        }
        var params: [Ty] = []
        for a in args {
            params.append(fieldNamed(info, a.label)?.ty ?? .unknown)
        }
        useMemberwise(name, labels, set)
        noteCall(args, params, true)
        return .named(name)
    }

    // `T.m(...)`: a static method, an initializer or an enum case.
    mutating func staticCall(_ t: String, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty? = nil) throws -> Ty {
        var cands: [Sig] = []
        for sig in structs[t]!.staticMethods where sig.name == name {
            cands.append(sig)
        }
        cands += genericCandidates(t, name, true)
        let (args, labels) = try takingDefaults(cands, args, labels, t, name, true)
        let isGeneric = takesGeneric(structs[t]!.staticMethods, name, true, t, args, labels, expected)
        for first in structs[t]!.staticMethods where first.name == name && first.labels == labels && !isGeneric {
            let sig = try overload(structs[t]!.staticMethods, first, args, "", expected)
            try checkArgs(args, sig)
            return sig.ret
        }
        if let sig = try genericMethodCall(t, name, true, args, labels, expected) {
            try checkArgs(args, sig)
            return sig.ret
        }
        if name == "init" {
            return try initCall(t, structs[t]!, args, labels)
        }
        // `Outer<Int>.Inner(...)`, a generic type in there.
        if let inner = genericInside(t, name) {
            let saved = typeParams
            for (n, x) in typeMembers[t]!.names {
                typeParams[n] = x
            }
            defer { typeParams = saved }
            let made = try inferGenericInit(inner, args, labels, expected)
            typeParams = saved
            return try redirect(.name(made), args, expected)
        }
        // `S.make()`, a closure in a static property.
        if staticMember(t, name) != nil {
            let at = access.nameAt
            let property = Expr.member(Expr.name(t).placed(at, end: at), name).placed(at, end: at + name.count)
            return try redirect(.value(property), args, expected)
        }
        return try caseCall(t, structs[t]!, name, args, labels)
    }

    // Inside a subclass member: the superclass, for `super`.
    func superclassOfSelf() throws -> String {
        guard let s = selfType ?? staticCtx, structs[s]!.isClass else {
            throw CheckError(message: "'super' cannot be used outside of class members", at: calleePlace)
        }
        let from = facts.origins["\(s) \(current)"] ?? s
        guard let p = structs[from]!.superclass else {
            throw CheckError(message: "'super' members cannot be referenced in a root class", at: calleePlace)
        }
        return p
    }

    // `super.m(...)` and `super.init(...)`.
    // (`own`: `self.init(...)` in the class `own`.)
    mutating func superCall(_ name: String, _ args: [Arg], _ labels: [String], _ own: String? = nil) throws -> Ty {
        let p = try own ?? superclassOfSelf()
        if name == "init" && !inInit {
            throw CheckError(message: "'super.init' cannot be called outside of an initializer", at: namePlace)
        }
        let info = structs[p]!
        var named = false
        let isInit = name == "init"
        if !isInit {
            try checkSelfSet("method call", name, access.nameAt)
        }
        var candidates = isInit ? info.inits : info.methods
        var name = isInit ? initName(p, labels, access.nameAt) : name
        for (word, all) in [(superGetter, info.getters), (superSetter, info.setters)] where name.hasPrefix(word) {
            name = String(name.dropFirst(word.count))
            candidates = all
        }
        var cands: [Sig] = []
        for sig in candidates where sig.name == name || isInit {
            cands.append(sig)
        }
        let base = isInit ? "init" : name
        cands += genericCandidates(p, base, false)
        let (args, labels) = try takingDefaults(cands, args, labels, p, base, false)
        if takesGeneric(candidates, base, false, p, args, labels, nil),
            let sig = try genericMethodCall(p, base, false, args, labels, nil)
        {
            if own == nil {
                try checkSuperMember(base, sig.decl)
            }
            try checkArgs(args, sig)
            return isInit ? Ty.void : sig.ret
        }
        for exact in isInit ? [true, false] : [true] {
            for sig in candidates where (sig.name == name) == exact {
                named = true
                if sig.labels == labels {
                    let sig = try overload(candidates, sig, args)
                    if isInit && own == nil && isConvenience(sig.decl) {
                        throw CheckError(
                            message: "must call a designated initializer of the superclass '\(p)'", at: access.place.at,
                            end: access.place.at + 5)
                    }
                    if own == nil {
                        try checkSuperMember(base, sig.decl)
                    }
                    try checkArgs(args, sig)
                    return isInit ? Ty.void : sig.ret
                }
            }
        }
        if named {
            throw CheckError(message: "no '\(name)' accepts the argument labels '(\(labelsText(labels)))'").noted(all: foundCandidates(candidates.filter { $0.name == name }.map { $0.shown }))
        }
        throw noMethod(p, name)
    }

    // The error for the call of a method `name`, which the type `t` lacks.
    func noMethod(_ t: String, _ name: String) -> CheckError {
        let error = CheckError(message: "value of type '\(t)' has no member '\(name)'", at: namePlace)
        return fieldNamed(structs[t]!, name) == nil ? error : error.noted("'\(name)' is a property, not a method")
    }

    mutating func methodCall(_ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty? = nil) throws -> Ty {
        if let range = literalBounds(recv, name, args, labels) {
            return try redirectMethod(range, name, args, labels, expected)
        }
        // `xs[2...].reverse()`: a function of the array changes that part.
        if name == "sort" || name == "reverse" || name == "shuffle", case .subscriptExpr(let base, let index) = recv.kind,
            case .call(let c, let bounds) = index.kind, case .name(let m) = c, m.hasPrefix("__tsSliceIndex"),
            arrayElem(try expr(base, nil)) != nil
        {
            return try redirectMethod(base, "__\(name)Part", bounds + args, bounds.map { $0.label } + labels, expected)
        }
        if let t = try extensionCall(recv, name, args, labels, expected) {
            return t
        }
        if let t = try libraryMethod(recv, name, args, labels, expected) {
            return t
        }
        let rt = try expr(recv, nil)
        // `pair.call(1)`, a closure in a tuple.
        if case .tuple(let all, _) = rt, all.contains(name) {
            let place = access.nameAt
            let closure = Expr.member(recv, name).placed(recv.at, place, end: place + name.count)
            return try redirect(.value(closure), args, expected)
        }
        var name = name
        if extendedName(rt) != nil {
            name = sourceMember(name)
        }
        if let t = try libraryMethodOn(rt, recv, name, args, labels, expected) {
            return t
        }
        if case .dict(let k, let v) = rt {
            var params: [Ty] = []
            var r = Ty.void
            switch (name, labels.joined(separator: ",")) {
            case ("removeValue", "forKey"):
                params = [k]
                r = .optional(v)
            case ("updateValue", ",forKey"):
                params = [v, k]
                r = .optional(v)
            case ("removeAll", ""):
                break
            default:
                throw CheckError(message: "value of type '\(display(rt))' has no member '\(name)'", at: namePlace)
            }
            try checkAssignable(recv, "use mutating member on immutable")
            for i in 0..<args.count {
                try exprOf(args[i].value, params[i])
            }
            return r
        }
        if case .array(let elem) = rt {
            return try arrayMethod(recv, name, args, labels, rt, elem, expected)
        }
        if case .pointer(.void, let mutable) = rt, name == "assumingMemoryBound" || name == "bindMemory" {
            return try bindMemory(name, mutable, args, labels)
        }
        if case .pointer(.void, _) = rt {
            throw CheckError(message: "value of type '\(display(rt))' has no member '\(name)'", at: namePlace)
        }
        if case .pointer(let pt, let mutable) = rt {
            var want: [String] = []
            var params: [Ty] = []
            var ret = Ty.void
            if name == "deallocate" {
                want = []
            } else if name == "advanced" {
                want = ["by"]
                params = [.int]
                ret = rt
            } else if name == "initialize" && mutable && args.count == 2 {
                want = ["repeating", "count"]
                params = [pt, .int]
            } else if name == "initialize" && mutable {
                want = ["to"]
                params = [pt]
            } else {
                throw CheckError(message: "value of type '\(display(rt))' has no member '\(name)'", at: namePlace)
            }
            try expectArgs(name, labels, want)
            for k in 0..<args.count {
                try exprOf(args[k].value, params[k])
            }
            return ret
        }
        if same(rt, .character) {
            if name != "uppercased" && name != "lowercased" {
                throw CheckError(message: "value of type 'Character' has no member '\(name)'", at: namePlace)
            }
            try expectArgs(name, labels, [])
            // (The built-in ones only know ASCII.)
            if recv.at != noPlace {
                let text = Expr.call(.name("String"), [unlabeled(recv)]).placed(recv.at, end: recv.end)
                return try redirect(.name("__Text_" + name), [unlabeled(text)], nil)
            }
            return .string
        }
        if same(rt, .string) {
            // A string's sequence methods are its characters' (`s.map`,
            // `s.enumerated()`, ...); `filter` gives a string back.
            var substringTest = false
            if name == "contains" && !args.isEmpty && args[0].label.isEmpty {
                substringTest = true
                if case .closure = args[0].value.kind {
                    substringTest = false
                }
            }
            if sequenceMethods.contains(name) && name != "reversed" && name != "joined" && !substringTest {
                let chars = Expr.call(.name("Array"), [unlabeled(recv)]).placed(recv.at, end: recv.end)
                let t = try redirectMethod(checked(.array(.character), chars), name, args, labels, expected)
                return name == "filter" ? .string : t
            }
            var want: [String] = []
            var r = Ty.string
            let arg = Ty.string
            switch name {
            case "hasPrefix", "hasSuffix", "contains":
                want = [""]
                r = .bool
            case "uppercased", "lowercased":
                break
            case "append":
                want = labels == ["contentsOf"] ? ["contentsOf"] : [""]
                r = .void
            case "reversed":
                r = .array(.character)
            default:
                throw CheckError(message: "value of type 'String' has no member '\(name)'", at: namePlace)
            }
            try expectArgs(name, labels, want)
            if name == "append" {
                try checkAssignable(recv, "use mutating member on immutable")
            }
            for a in args {
                // A Character argument is used as a one-character string.
                let t = try expr(a.value, arg)
                if !same(t, .character) && !isSubstring(t) {
                    try convert(t, arg, a.value)
                }
            }
            return r
        }
        if case .existential(let ps) = rt {
            noteMember(ps, name, labels, access.nameAt)
            if let sig = try existentialMember(ps, name, "normal", labels, args, expected) {
                // (One beyond the table may suit better.)
                if try !hasOpened(ps, name, labels) || accepts([sig], args) {
                    try checkArgs(args, sig)
                    return sig.ret
                }
            }
            guard let sig = try openedMember(ps, name, labels, args, expected) else {
                if (sequenceMethods.contains(name) || arraySequenceMethods.contains(name)) && anySequence(rt) {
                    // Of its elements, as an array.
                    return try redirect(.method(collected(recv), name), args, expected)
                }
                throw try noExistentialMember(ps, name, "normal")
            }
            guard case .call(let callee, let all) = try openedCall(sig, recv, args).kind else {
                return sig.ret
            }
            return try redirect(callee, all, expected)
        }
        guard case .named(let s) = rt else {
            if case .optional = rt {
                throw CheckError(
                    message: "value of optional type '\(display(rt))' must be unwrapped to refer to member '\(name)'", at: namePlace)
            }
            throw CheckError(message: "value of type '\(display(rt))' has no member '\(name)'", at: namePlace)
        }
        return try memberCall(recv, rt, s, name, args, labels, expected)
    }

    // `recv.name(...)`, a method of the type `s` or a stored property that
    // holds a closure, on a value of type `rt`.
    mutating func memberCall(
        _ recv: Expr, _ rt: Ty, _ s: String, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty {
        let info = structs[s]!
        var cands: [Sig] = []
        for sig in info.methods where sig.name == name {
            cands.append(sig)
        }
        cands += genericCandidates(s, name, false)
        let (args, labels) = try takingDefaults(cands, args, labels, s, name, false)
        // A stored property holding a closure: `obj.handler(x)`.
        var isMethod = false
        for sig in info.methods where sig.name == name && sig.labels == labels {
            isMethod = true
        }
        if !isMethod, let f = fieldNamed(info, name), let ft = f.ty, case .function = ft {
            return try closureArgs(args, ft)
        }
        // A computed property that gives a closure.
        if !isMethod, let g = getterNamed(s, name, on: recv), case .function = g.ret {
            return try redirect(.value(Expr.member(recv, name).placed(like: recv)), args, expected)
        }
        var named = false
        for first in info.methods where first.name == name {
            named = true
            if first.labels == labels {
                if takesGeneric(info.methods, name, false, s, args, labels, expected) {
                    break
                }
                let sig = try overload(info.methods, first, args, "", expected)
                if sig.isMutating && !isTouched(recv) {
                    try checkAssignable(recv, "use mutating member on immutable")
                }
                try checkArgs(args, sig)
                if !sig.isAsync && !sig.nonisolated && foreignActor(rt) {
                    try asyncOp("call to an actor-isolated method")
                }
                if sig.isMutating {
                    try receiverOverlap(accessPath(recv), args)
                    try closureOverlaps([recv], args, sig)
                }
                return sig.ret
            }
        }
        if let sig = try genericMethodCall(s, name, false, args, labels, expected) {
            if sig.isMutating {
                try checkAssignable(recv, "use mutating member on immutable")
            }
            try checkArgs(args, sig)
            if sig.isMutating {
                try receiverOverlap(accessPath(recv), args)
                try closureOverlaps([recv], args, sig)
            }
            return sig.ret
        }
        if named {
            throw CheckError(message: "no '\(name)' accepts the argument labels '(\(labelsText(labels)))'").noted(all: foundCandidates(info.methods.filter { $0.name == name }.map { $0.shown }))
        }
        throw noMethod(s, name)
    }
}

func methodNote(_ name: String) -> String {
    return "'\(name)' is a method; call it with '\(name)(...)'"
}

// The built-in array methods.
let arrayMethods = [
    "append", "insert", "remove", "removeFirst", "removeLast", "removeAll", "popLast", "swapAt", "contains", "firstIndex",
    "reversed", "sorted", "sort", "min", "max", "joined", "enumerated",
]

// Whether the place `e` is an element of a collection or part of one.
func withinElement(_ e: Expr) -> Bool {
    switch e.kind {
    case .subscriptExpr, .subscriptDefault:
        return true
    case .paren(let b), .member(let b, _):
        return withinElement(b)
    default:
        return false
    }
}

func overlaps(_ p: [String], _ q: [String]) -> Bool {
    let n = min(p.count, q.count)
    if n == 0 {
        return false
    }
    for i in 0..<n where p[i] != q[i] {
        return false
    }
    return true
}

// `src/sema/throwing.rs` moves throwing calls to the root of statements
// and rejects a `try` it cannot move: in the rest of an optional chain, the
// condition of a `repeat` or the guard of a case.
func containsTry(_ e: Expr) -> Bool {
    switch e.kind {
    case .tryExpr:
        return true
    case .closure:
        return false
    case .str(let pieces):
        for p in pieces {
            if case .interp(let x) = p, containsTry(x) {
                return true
            }
        }
        return false
    case .call(let callee, let args):
        switch callee {
        case .method(let r, _):
            if containsTry(r) {
                return true
            }
        case .value(let f):
            if containsTry(f) {
                return true
            }
        default:
            break
        }
        for a in args where containsTry(a.value) {
            return true
        }
        return false
    case .member(let x, _), .field(let x, _), .unary(_, let x), .awaitExpr(let x), .asyncLet(let x), .force(let x), .bind(let x),
            .optional(let x), .paren(let x), .cast(let x, _, _), .inOut(let x):
        return containsTry(x)
    case .binary(_, let a, let b), .coalesce(let a, let b), .subscriptExpr(let a, let b):
        return containsTry(a) || containsTry(b)
    case .ternary(let a, let b, let c), .subscriptDefault(let a, let b, let c):
        return containsTry(a) || containsTry(b) || containsTry(c)
    case .array(let xs), .tuple(_, let xs):
        for x in xs where containsTry(x) {
            return true
        }
        return false
    case .dict(let ks, let vs):
        for x in ks + vs where containsTry(x) {
            return true
        }
        return false
    default:
        return false
    }
}

func unsupportedTry(_ place: Int) -> CheckError {
    return CheckError(message: "'try' is not supported in this position yet", at: place)
        .noted("move the throwing call into its own 'let' first")
}

// `e` may not throw.
func checkNoTry(_ e: Expr) throws {
    if containsTry(e) {
        throw unsupportedTry(e.at)
    }
}

// Checks that every `try` in a statement's value can be moved out of it.
func checkTry(_ e: Expr) throws {
    switch e.kind {
    case .closure(let c):
        try checkTry(c.body)
    case .inOut(let x):
        try checkPathTry(x)
    case .optional(let x):
        // The value the chain starts from is always evaluated.
        if !(try checkChainTry(x)) {
            throw unsupportedTry(e.at)
        }
    case .subscriptDefault(let a, let b, let c):
        try checkTry(a)
        try checkTry(b)
        try checkNoTry(c)
    default:
        for x in children(e) {
            try checkTry(x)
        }
    }
}

// The target of an assignment: what it starts at and indices may contain a
// `try`.
func checkPathTry(_ e: Expr) throws {
    switch e.kind {
    case .optional(let b), .bind(let b), .member(let b, _), .field(let b, _), .paren(let b), .force(let b):
        try checkPathTry(b)
    case .subscriptExpr(let b, let index):
        try checkPathTry(b)
        try checkTry(index)
    case .subscriptDefault(let b, let key, let other):
        try checkPathTry(b)
        try checkTry(key)
        try checkNoTry(other)
    default:
        try checkTry(e)
    }
}

// An optional chain: only its innermost `x?` may contain a `try`.
func checkChainTry(_ e: Expr) throws -> Bool {
    let parts = children(e)
    guard let first = parts.first else {
        return true
    }
    for k in 1..<parts.count where containsTry(parts[k]) {
        return false
    }
    if case .bind(let x) = e.kind, !hasBind(x) {
        try checkTry(x)
        return true
    }
    return try checkChainTry(first)
}

func hasBind(_ e: Expr) -> Bool {
    switch e.kind {
    case .bind:
        return true
    case .optional, .closure:
        return false
    default:
        guard let first = children(e).first else {
            return false
        }
        return hasBind(first)
    }
}

func checkTry(_ b: [Stmt]) throws {
    for s in b {
        try checkTry(s)
    }
}

// Each condition after the first runs once the ones before hold, like the
// first condition of a nested `if`.
func checkTry(_ cs: [Cond]) throws {
    for c in cs {
        switch c {
        case .expr(let x), .bind(_, _, let x, _), .match(_, let x):
            try checkTry(x)
        }
    }
}

func checkTry(_ s: Stmt) throws {
    switch s.kind {
    case .varDecl(_, _, _, let initial):
        if let e = initial {
            try checkTry(e)
        }
    case .expr(let e), .throwStmt(let e), .tupleDecl(_, _, let e):
        try checkTry(e)
    case .assign(let target, _, let value):
        try checkPathTry(target)
        try checkTry(value)
    case .returnStmt(let e):
        if let x = e {
            try checkTry(x)
        }
    case .ifStmt(let conds, let then, let els):
        try checkTry(conds)
        try checkTry(then)
        try checkTry(els ?? [])
    case .guardStmt(let conds, let els):
        try checkTry(conds)
        try checkTry(els)
    case .switchStmt(let subject, let cases):
        try checkTry(subject)
        for c in cases {
            if let g = c.guardExpr {
                // (`withThrowingGuards` moves them into the bodies.)
                if containsTry(g) && cases.contains(where: { leaving($0.body, "", true) == nil }) {
                    throw unsupportedTry(g.at)
                }
                try checkTry(g)
            }
            try checkTry(c.body)
        }
    case .whileStmt(let conds, let body):
        try checkTry(conds)
        try checkTry(body)
    case .repeatWhile(let body, let c):
        if containsTry(c) && leaving(body, "", true) == nil {
            throw unsupportedTry(c.at)
        }
        try checkTry(c)
        try checkTry(body)
    case .forRange(_, let lo, let hi, _, let body):
        try checkTry(lo)
        try checkTry(hi)
        try checkTry(body)
    case .forEach(_, _, let seq, let body):
        try checkTry(seq)
        try checkTry(body)
    case .block(let b), .deferStmt(let b):
        try checkTry(b)
    case .doCatch(let body, let catches):
        try checkTry(body)
        for c in catches {
            if let g = c.guardExpr {
                try checkNoTry(g)
            }
            try checkTry(c.body)
        }
    case .localFunc(let f):
        try checkTry(f.body)
    case .labeled(_, let inner):
        try checkTry(inner)
    default:
        break
    }
}

func checkTryPositions(_ items: [Item]) throws {
    for item in items {
        var bodies: [[Stmt]] = []
        switch item {
        case .statement(let s):
            bodies.append([s])
        case .function(let f):
            bodies.append(f.body)
        case .typeDecl(let d), .extensionDecl(let d):
            for m in d.body.methods {
                bodies.append(m.body)
            }
        case .enumDecl(let d):
            for m in d.body.methods {
                bodies.append(m.body)
            }
        default:
            break
        }
        for b in bodies {
            try checkTry(b)
        }
    }
}

let anyError = Ty.existential(["Error"])

// How Swift names a type argument in a generic type's name.
func swiftTypeName(_ t: Ty) -> String {
    switch t {
    case .array(let e):
        return "Array<\(swiftTypeName(e))>"
    case .optional(let i):
        return "Optional<\(swiftTypeName(i))>"
    case .dict(let k, let v):
        return "Dictionary<\(swiftTypeName(k)), \(swiftTypeName(v))>"
    default:
        return display(t)
    }
}

// The checker's verdict on a whole file: "ok", "error: <message>", or
// "skip: <what>" when the file uses something not ported yet.
// ---- definite initialization (mirrors src/sema/definite.rs) ------------

// What is known at one program point about the variables declared without
// a value (by id): initialized on every path (`def`) or on some (`maybe`).
struct Flow {
    var live = true
    var def: [Int] = []
    var maybe: [Int] = []
}

let deadFlow = Flow(live: false, def: [], maybe: [])

func joinFlows(_ a: Flow, _ b: Flow) -> Flow {
    if !a.live {
        return b
    }
    if !b.live {
        return a
    }
    var out = Flow()
    for x in a.def where b.def.contains(x) {
        out.def.append(x)
    }
    out.maybe = a.maybe
    for x in b.maybe where !a.maybe.contains(x) {
        out.maybe.append(x)
    }
    return out
}

// `f` without the variables numbered `n` and above.
func trimFlow(_ f: Flow, _ n: Int) -> Flow {
    var out = Flow(live: f.live, def: [], maybe: [])
    for x in f.def where x < n {
        out.def.append(x)
    }
    for x in f.maybe where x < n {
        out.maybe.append(x)
    }
    return out
}

func sameFlow(_ a: Flow, _ b: Flow) -> Bool {
    if a.live != b.live || a.def.count != b.def.count || a.maybe.count != b.maybe.count {
        return false
    }
    for x in a.def where !b.def.contains(x) {
        return false
    }
    for x in a.maybe where !b.maybe.contains(x) {
        return false
    }
    return true
}

struct DITarget {
    let label: String
    let isLoop: Bool
    // An unlabeled `break` leaves this statement (loops and `switch`).
    let unlabeled: Bool
    // How many `defer`s are outside.
    let defers: Int
    var breaks = deadFlow
    var continues = deadFlow
}

struct Definite {
    let never: NeverCalls
    // Variables declared without a value, by id.
    var names: [String] = []
    var mutables: [Bool] = []
    // Names in scope: an id, or -1 for any other variable.
    var scopes: [[String: Int]] = [[:]]
    // Variables of enclosing functions (ids below `base`) are captured.
    var base = 0
    // The closures around the code: the first id of their own variables,
    // and the closures.
    var closures: [(Int, Expr)] = []
    // By local function, the variables it captures.
    var localUses: [String: [Int]] = [:]
    var targets: [DITarget] = []
    // For each enclosing `do` with `catch` clauses: the states where an
    // error can be thrown.
    var throwing: [(Flow, Int)] = []
    // The `defer` statements to run when the blocks they are in end, and
    // the names that they see.
    var defers: [([Stmt], [[String: Int]])] = []
    // The functions and methods still to reach in the top-level code (the
    // first one last), with the globals without a value that they mention.
    var functions: [(Int, [String])] = []

    func lookup(_ n: String) -> Int {
        var i = scopes.count - 1
        while i >= 0 {
            if let id = scopes[i][n] {
                return id
            }
            i -= 1
        }
        return -1
    }

    mutating func bind(_ n: String) {
        scopes[scopes.count - 1][n] = -1
    }

    // The outermost closure that captures variable `id`.
    func capturing(_ id: Int) -> Expr? {
        for (first, closure) in closures where id < first {
            return closure
        }
        return nil
    }

    func what(_ id: Int) -> String {
        return mutables[id] ? "variable" : "constant"
    }

    func uninit(_ n: String, _ st: Flow, _ verb: String, _ place: Int) throws {
        let id = lookup(n)
        if id < 0 || !st.live || st.def.contains(id) {
            return
        }
        let v = id < base ? "captured by a closure" : verb
        let closure = capturing(id)
        throw CheckError(
            message: "\(what(id)) '\(n)' \(v) before being initialized", at: closure?.at ?? place,
            end: closure?.end ?? noPlace)
    }

    // The top-level code is at `place`: the globals that the functions
    // before it mention must have a value, if they are declared already.
    mutating func reach(_ place: Int, _ st: Flow) throws {
        while !functions.isEmpty && functions[functions.count - 1].0 < place {
            let (at, used) = functions.removeLast()
            for n in used {
                try uninit(n, st, "used by function definition", at)
            }
        }
    }

    mutating func topLevel(_ b: [Stmt]) throws {
        var st = Flow()
        for s in b {
            try reach(s.at, st)
            try stmt(s, &st, "")
        }
        try reach(Int.max, st)
        try leave(0, &st)
    }

    // A whole function body.
    mutating func body(_ b: [Stmt]) throws {
        let saved = (scopes, base, targets, throwing, defers)
        let savedUses = localUses
        localUses = [:]
        scopes = [[:]]
        base = names.count
        targets = []
        throwing = []
        defers = []
        var st = Flow()
        try block(b, &st)
        (scopes, base, targets, throwing, defers) = saved
        localUses = savedUses
    }

    // A local function: what it captures must be initialized where it is
    // called, so its body takes that for granted.
    mutating func localFunc(_ f: FuncDecl) throws {
        bind(f.name)
        var bound: [String] = []
        for p in f.params {
            bound.append(p.name)
        }
        var used: [String] = []
        collectNames(f.body, bound, &used)
        var ids: [Int] = []
        for n in used {
            if lookup(n) >= 0 {
                ids.append(lookup(n))
            } else if n != f.name {
                ids += localUses[n] ?? []
            }
        }
        let saved = (base, targets, throwing, defers)
        base = names.count
        targets = []
        throwing = []
        defers = []
        var st = Flow()
        for id in 0..<names.count {
            st.def.append(id)
        }
        scopes.append([:])
        for p in f.params {
            bind(p.name)
        }
        localUses[f.name] = ids
        try block(f.body, &st)
        scopes.removeLast()
        (base, targets, throwing, defers) = saved
        localUses[f.name] = ids
    }

    // A use of the local function `n`.
    func localCall(_ n: String, _ st: Flow, _ user: String) throws {
        guard let ids = localUses[n], lookup(n) < 0, st.live else {
            return
        }
        for id in ids where !st.def.contains(id) {
            let by = id < base ? "closure" : user
            let closure = capturing(id)
            throw CheckError(
                message: "\(what(id)) '\(names[id])' captured by a \(by) before being initialized",
                at: closure?.at ?? noPlace, end: closure?.end ?? noPlace)
        }
    }

    mutating func block(_ b: [Stmt], _ st: inout Flow) throws {
        scopes.append([:])
        defer { scopes.removeLast() }
        let outside = defers.count
        for s in b {
            try stmt(s, &st, "")
        }
        try leave(outside, &st)
        defers.removeLast(defers.count - outside)
    }

    // Runs the `defer` statements after the first `outside` ones, the last
    // one first.
    mutating func leave(_ outside: Int, _ st: inout Flow) throws {
        let all = defers
        let inner = scopes
        defer { (defers, scopes) = (all, inner) }
        var k = all.count - 1
        while k >= outside {
            defers = Array(all[..<k])
            scopes = all[k].1
            try block(all[k].0, &st)
            k -= 1
        }
    }

    mutating func loopBody(_ label: String, _ b: [Stmt], _ entry: Flow) throws -> (Flow, Flow) {
        targets.append(DITarget(label: label, isLoop: true, unlabeled: true, defers: defers.count))
        // Variables declared in the body get the same ids on every pass,
        // and are out of scope after it.
        let outer = names.count
        var end = entry
        do {
            try block(b, &end)
        } catch {
            targets.removeLast()
            throw error
        }
        let t = targets.removeLast()
        while names.count > outer {
            names.removeLast()
            mutables.removeLast()
        }
        return (trimFlow(joinFlows(end, t.continues), outer), trimFlow(t.breaks, outer))
    }

    mutating func stmt(_ s: Stmt, _ st: inout Flow, _ label: String) throws {
        do {
            try flowStmt(s, &st, label)
        } catch let error as CheckError {
            throw error.within(s.at, end: s.end)
        }
    }

    // `target op ...`, after the new value.
    mutating func assigned(_ target: Expr, _ op: String, _ st: inout Flow) throws {
        if case .tuple(_, let targets) = target.kind {
            for t in targets {
                try assigned(t, op, &st)
            }
            return
        }
        guard case .name(let n) = target.kind else {
            try expr(target, &st)
            return
        }
        let id = lookup(n)
        if id < 0 {
            return
        }
        if op != "=" {
            try uninit(n, st, "passed by reference", target.at)
        } else if id < base {
            try uninit(n, st, "", target.at)
            if !mutables[id] {
                throw CheckError(message: "cannot assign to value: '\(n)' is a 'let' constant", at: target.at, end: target.end)
            }
        } else {
            if !mutables[id] && st.maybe.contains(id) {
                throw CheckError(message: "immutable value '\(n)' may only be initialized once", at: target.at, end: target.end)
            }
            if !st.def.contains(id) {
                st.def.append(id)
            }
            if !st.maybe.contains(id) {
                st.maybe.append(id)
            }
        }
    }

    mutating func flowStmt(_ s: Stmt, _ st: inout Flow, _ label: String) throws {
        if !st.live {
            return
        }
        switch s.kind {
        case .varDecl(let mutable, let name, let ty, let initial):
            var startsNil = false
            if mutable, let t = ty, case .optional = t.kind {
                // `var x: T?` starts as `nil`.
                startsNil = true
            }
            if let e = initial {
                try expr(e, &st)
                bind(name)
            } else if startsNil {
                bind(name)
            } else {
                scopes[scopes.count - 1][name] = names.count
                names.append(name)
                mutables.append(mutable)
            }
        case .tupleDecl(_, let ns, let e):
            try expr(e, &st)
            for n in ns {
                bind(n)
            }
        case .assign(_, _, let value) where value.at == s.at && value.end == s.end && never.isFatalCall(value):
            // A branch of an `if` expression that has no value.
            try expr(value, &st)
            st = deadFlow
        case .assign(let target, let op, let value):
            try expr(value, &st)
            try assigned(target, op, &st)
        case .expr(let e):
            try expr(e, &st)
            if never.isFatalCall(e) {
                st = deadFlow
            }
        case .ifStmt(let conds, let then, let els):
            scopes.append([:])
            defer { scopes.removeLast() }
            try self.conds(conds, &st)
            targets.append(DITarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            var t = st
            var e = st
            do {
                try block(then, &t)
                scopes.removeLast()
                scopes.append([:])
                if let b = els {
                    try block(b, &e)
                }
            } catch {
                targets.removeLast()
                throw error
            }
            let target = targets.removeLast()
            st = joinFlows(joinFlows(t, e), target.breaks)
        case .guardStmt(let conds, let els):
            var e = st
            try block(els, &e)
            try self.conds(conds, &st)
        case .switchStmt(let subject, let cases):
            try expr(subject, &st)
            let entry = st
            var ends = deadFlow
            targets.append(DITarget(label: label, isLoop: false, unlabeled: true, defers: defers.count))
            do {
                for c in cases {
                    var cs = entry
                    scopes.append([:])
                    for p in c.patterns {
                        try pattern(p, &cs)
                    }
                    if let g = c.guardExpr {
                        try expr(g, &cs)
                    }
                    try block(c.body, &cs)
                    scopes.removeLast()
                    ends = joinFlows(ends, cs)
                }
            } catch {
                targets.removeLast()
                throw error
            }
            st = joinFlows(ends, targets.removeLast().breaks)
        case .whileStmt(let conds, let body):
            var head = st
            while true {
                var hs = head
                scopes.append([:])
                try self.conds(conds, &hs)
                let (back, breaks) = try loopBody(label, body, hs)
                scopes.removeLast()
                let next = joinFlows(head, back)
                if sameFlow(next, head) {
                    st = joinFlows(isTrue(conds) ? deadFlow : hs, breaks)
                    break
                }
                head = next
            }
        case .forRange(let v, let lo, let hi, _, let body):
            try expr(lo, &st)
            try expr(hi, &st)
            try headLoop(label, [v], body, &st)
        case .forEach(let vs, _, let seq, let body):
            try expr(seq, &st)
            try headLoop(label, vs, body, &st)
        case .repeatWhile(let body, let cond):
            var head = st
            while true {
                var (back, breaks) = try loopBody(label, body, head)
                try expr(cond, &back)
                let next = joinFlows(head, back)
                if sameFlow(next, head) {
                    st = joinFlows(back, breaks)
                    break
                }
                head = next
            }
        case .returnStmt(let e):
            if let x = e {
                try expr(x, &st)
            }
            try leave(0, &st)
            st = deadFlow
        case .throwStmt(let e):
            try expr(e, &st)
            try leave(throwing.last?.1 ?? 0, &st)
            thrown(st)
            st = deadFlow
        case .breakStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if l.isEmpty ? targets[i].unlabeled : targets[i].label == l {
                    try leave(targets[i].defers, &st)
                    targets[i].breaks = joinFlows(targets[i].breaks, st)
                    break
                }
                i -= 1
            }
            st = deadFlow
        case .continueStmt(let l):
            var i = targets.count - 1
            while i >= 0 {
                if targets[i].isLoop && (l.isEmpty || targets[i].label == l) {
                    try leave(targets[i].defers, &st)
                    targets[i].continues = joinFlows(targets[i].continues, st)
                    break
                }
                i -= 1
            }
            st = deadFlow
        case .block(let b):
            targets.append(DITarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            do {
                try block(b, &st)
            } catch {
                targets.removeLast()
                throw error
            }
            st = joinFlows(st, targets.removeLast().breaks)
        case .deferStmt(let b):
            defers.append((b, scopes))
        case .doCatch(let body, let catches):
            var catchAll = false
            for c in catches where c.type == nil && c.pattern == nil && c.guardExpr == nil {
                catchAll = true
            }
            targets.append(DITarget(label: label, isLoop: false, unlabeled: false, defers: defers.count))
            throwing.append((deadFlow, defers.count))
            var end = st
            do {
                try block(body, &end)
            } catch {
                throwing.removeLast()
                targets.removeLast()
                throw error
            }
            let caught = throwing.removeLast().0
            if !catchAll {
                thrown(caught)
            }
            do {
                for c in catches {
                    var cs = caught
                    scopes.append([:])
                    if let p = c.pattern {
                        for n in boundNames(p) {
                            bind(n)
                        }
                    } else {
                        bind("error")
                    }
                    if let g = c.guardExpr {
                        try expr(g, &cs)
                    }
                    try block(c.body, &cs)
                    scopes.removeLast()
                    end = joinFlows(end, cs)
                }
            } catch {
                targets.removeLast()
                throw error
            }
            st = joinFlows(end, targets.removeLast().breaks)
        case .localFunc(let f):
            try localFunc(f)
        case .labeled(let l, let inner):
            try stmt(inner, &st, l)
        }
    }

    // A `for` loop: the body may run any number of times.
    mutating func headLoop(_ label: String, _ vars: [String], _ body: [Stmt], _ st: inout Flow) throws {
        var head = st
        while true {
            scopes.append([:])
            for v in vars {
                bind(v)
            }
            let (back, breaks) = try loopBody(label, body, head)
            scopes.removeLast()
            let next = joinFlows(head, back)
            if sameFlow(next, head) {
                st = joinFlows(head, breaks)
                return
            }
            head = next
        }
    }

    mutating func thrown(_ st: Flow) {
        if !throwing.isEmpty {
            let last = throwing.count - 1
            throwing[last].0 = joinFlows(throwing[last].0, st)
        }
    }

    mutating func conds(_ cs: [Cond], _ st: inout Flow) throws {
        for c in cs {
            switch c {
            case .expr(let e):
                try expr(e, &st)
            case .bind(_, let n, let e, _):
                try expr(e, &st)
                bind(n)
            case .match(let p, let e):
                try expr(e, &st)
                try pattern(p, &st)
            }
        }
    }

    mutating func pattern(_ p: Pattern, _ st: inout Flow) throws {
        switch p.kind {
        case .expr(let e):
            try expr(e, &st)
        case .range(let lo, let hi, _):
            try expr(lo, &st)
            try expr(hi, &st)
        case .enumCase(_, _, _, let subs):
            for sp in subs {
                try pattern(sp, &st)
            }
        case .optionalSome(let sub), .cast(let sub, _):
            try pattern(sub, &st)
        case .tuple(let elems):
            for sp in elems {
                try pattern(sp, &st)
            }
        case .bind(_, let n):
            bind(n)
        case .wildcard:
            break
        }
    }

    mutating func expr(_ e: Expr, _ st: inout Flow) throws {
        do {
            try flowExpr(e, &st)
        } catch let error as CheckError {
            throw error.within(expr: e)
        }
    }

    mutating func flowExpr(_ e: Expr, _ st: inout Flow) throws {
        if !st.live {
            return
        }
        switch e.kind {
        case .name(let n):
            try uninit(n, st, "used", e.at)
            try localCall(n, st, "closure")
        case .inOut(let x):
            if case .name(let n) = x.kind {
                try uninit(n, st, "passed by reference", x.at)
            } else {
                try expr(x, &st)
            }
        case .tryExpr(_, let x):
            try expr(x, &st)
            thrown(st)
        case .closure(let c):
            // Variables of the enclosing code are captured: they must be
            // initialized, and a `let` may not be assigned.
            let saved = (base, targets, throwing, defers)
            base = names.count
            targets = []
            throwing = []
            defers = []
            closures.append((base, e))
            defer { closures.removeLast() }
            scopes.append([:])
            for p in c.params {
                bind(p.name)
            }
            var inner = st
            do {
                try block(c.body, &inner)
            } catch {
                scopes.removeLast()
                (base, targets, throwing, defers) = saved
                throw error
            }
            scopes.removeLast()
            (base, targets, throwing, defers) = saved
        case .str(let pieces):
            for p in pieces {
                if case .interp(let x) = p {
                    try expr(x, &st)
                }
            }
        case .call(let callee, let args):
            switch callee {
            case .method(let r, _):
                try expr(r, &st)
            case .value(let f):
                try expr(f, &st)
            default:
                break
            }
            for a in args {
                try expr(a.value, &st)
            }
            if case .name(let n) = callee {
                try localCall(n, st, "local function")
            }
        case .member(let x, _), .field(let x, _), .unary(_, let x), .awaitExpr(let x), .asyncLet(let x), .force(let x), .bind(let x),
                .optional(let x), .paren(let x), .cast(let x, _, _):
            try expr(x, &st)
        case .binary(_, let a, let b), .coalesce(let a, let b), .subscriptExpr(let a, let b):
            try expr(a, &st)
            try expr(b, &st)
        case .ternary(let a, let b, let c), .subscriptDefault(let a, let b, let c):
            try expr(a, &st)
            try expr(b, &st)
            try expr(c, &st)
        case .array(let xs), .tuple(_, let xs):
            for x in xs {
                try expr(x, &st)
            }
        case .dict(let ks, let vs):
            for k in 0..<ks.count {
                try expr(ks[k], &st)
                try expr(vs[k], &st)
            }
        default:
            break
        }
    }
}

// Generic code is checked for the instances the program uses, `instances`.
// `users`: the functions that mention globals declared without a value.
func checkDefinite(
    _ items: [Item], _ instances: [PendingBody], _ never: NeverCalls, _ users: [(Int, [String])] = []
) throws {
    var di = Definite(never: never)
    var top: [Stmt] = []
    for item in items {
        switch item {
        case .statement(let s):
            top.append(s)
        case .function(let f) where f.generics.isEmpty:
            try di.body(f.body)
        case .typeDecl(let d) where d.generics.isEmpty:
            for m in d.body.methods where m.generics.isEmpty {
                try di.body(m.body)
            }
        case .enumDecl(let d) where d.generics.isEmpty:
            for m in d.body.methods where m.generics.isEmpty {
                try di.body(m.body)
            }
        default:
            break
        }
    }
    for p in instances {
        try di.body(p.decl.body)
    }
    di.functions = users.sorted { $0.0 > $1.0 }
    try di.topLevel(top)
}

// A variable or stored property (`x.field`) that a call borrows.
struct Lent {
    let path: String
    let name: String
    let at: Int
    let end: Int
}

// Whether `c` catches every error.
func catchesAll(_ c: CatchClause) -> Bool {
    if c.type != nil || c.guardExpr != nil {
        return false
    }
    switch c.pattern?.kind {
    case .none, .some(.bind), .some(.wildcard):
        return true
    default:
        return false
    }
}

// Whether `path` is `whole` or a part of it.
func isWithin(_ path: String, _ whole: String) -> Bool {
    return path == whole || path.hasPrefix(whole + ".")
}

// A variable as the ownership checker sees it. Storage is "owned" (a
// local, or a parameter the function owns), "global", "borrowed",
// "inout" or "captured" (a variable of an enclosing function).
struct MoveVar {
    let storage: String
    let nc: Bool
    let loopDepth: Int
}

struct MoveLoop {
    let label: String
    // A labeled `if`: only `break label` leaves it.
    let labeledOnly: Bool
    // `continue` starts it again (not an `if` or `switch`).
    let repeats: Bool
    // How many `defer`s there were before it.
    let defers: Int
    var breaks: [[String]] = []
}

// A `do` whose errors are caught.
struct Catching {
    // How many `defer`s there were before it.
    let defers: Int
    // What was consumed wherever an error may come from.
    var thrown: [[String]] = []
}

// How the checker resolved the call it checked last: the arguments (with
// default values filled in), and what the callee does with them.
// The library call an expression stands for.
struct Rewrite {
    // Its nesting depth (`Checker.exprDepth`).
    let depth: Int
    let expr: Expr
    let expected: Ty?
}

struct CallRecord {
    // The call's nesting depth (`Checker.callDepth`).
    let depth: Int
    let name: String
    let args: [Arg]
    let params: [Ty]
    // Which arguments the callee owns (it borrows the others); nil for what
    // the compiler provides, which copies its arguments.
    let owned: [Bool]?
    let escaping: [Bool]
    var captures: [Captured] = []
    // A method that ends the life of `self`.
    var consumingSelf = false
    // `m()` for `self.m()`.
    var onSelf = false
    // A mutating method.
    var changesSelf = false
    // A local function's key (`Sig.unique`).
    var unique = ""
    // The function called, if it has a signature.
    var sig: Sig? = nil
}

// A variable's name in the source, without the key's suffix.
func sourceName(_ k: String) -> String {
    let cs = Array(k)
    var out = ""
    for ch in cs {
        if ch == "#" {
            break
        }
        out.append(ch)
    }
    return out
}

// Joins the states of paths that reach the same point: a variable
// consumed on any of them counts as consumed.
func joinConsumed(_ states: [[String]]) -> [String] {
    var out: [String] = []
    for st in states {
        for n in st where !out.contains(n) {
            out.append(n)
        }
    }
    return out
}

// The ownership checker (src/sema/moves.rs). Every use of a noncopyable
// value is a borrow, a consume or (anywhere else) a copy, which is an
// error. The port's AST carries no types, so the checker `c` works them
// out again: it follows along, with the same variables in scope.
struct Mover {
    var c: Checker
    // Variables by unique key, and the keys of the names in scope (a
    // shadowing declaration gets a new key), one table for each of the
    // checker's scopes. A name with an empty key is not tracked.
    var vars: [String: MoveVar] = [:]
    var names: [[String: String]] = [[:]]
    var uniq = 0
    // The consumed variables, by key, and stored properties ("key.name").
    var consumed: [String] = []
    // Where they were.
    var consumedAt: [String: Int] = [:]
    // Noncopyable variables captured by a local function that was used. As
    // in Swift, it counts as an escaping closure, so they may not be
    // consumed afterwards.
    var escaped: [String] = []
    var loops: [MoveLoop] = []
    // The `defer`s of the blocks around, in order: the variables they use
    // when their blocks are left. As in Swift, that includes those they give
    // a new value.
    var defers: [[Lent]] = []
    // The `defer` being checked.
    var deferring: [Lent]? = nil
    var catching: [Catching] = []
    // The expression being checked.
    var exprAt = noPlace
    var exprEnd = noPlace
    var loopDepth = 0
    var pendingLabel = ""
    // Inside a `consuming` method (where `discard self` is allowed).
    var consumingMethod = false
    // The variable being used is the base of a stored property access,
    // which may be partially consumed.
    var memberBase = false
    // The closure being checked is an argument for a non-escaping
    // parameter, so it may borrow noncopyable variables.
    var nonescapingClosure = false
    // The function's result type.
    var ret: Ty? = nil

    init(_ checker: Checker) {
        c = checker
        c.declaredSpan = noPlace - 1
        // Everything was checked before: no expression is out of place now.
        c.tryDepth = 1
        c.awaitDepth = 1
        c.optDepth = 1
        c.asyncCtx = [true]
        c.throwCtx = [ThrowCtx(kind: "doAll")]
    }

    // Rejects noncopyable types inside collections, tuples and function
    // types (optionals may hold them, and a closure borrows its arguments).
    func checkCopyable(_ t: Ty, _ place: Int = noPlace, end: Int = noPlace) throws {
        var parts: [Ty] = []
        switch t {
        case .optional(let inner):
            try checkCopyable(inner, place, end: end)
        case .array(let inner):
            parts = [inner]
        case .dict(let k, let v):
            parts = [k, v]
        case .tuple(_, let ts):
            parts = ts
        case .function(let ps, let r, _):
            for p in ps {
                try checkCopyable(p, place, end: end)
            }
            parts = [r]
        default:
            break
        }
        for p in parts {
            if c.isNoncopyable(p) {
                throw CheckError(message: "type '\(display(p))' does not conform to protocol 'Copyable'", at: place, end: end)
                    .noted("noncopyable types cannot be used in '\(display(t))' yet")
            }
            try checkCopyable(p, place, end: end)
        }
    }

    // The type of `e`, nil when it needs a context that is not known here.
    mutating func typeOf(_ e: Expr, _ want: Ty? = nil) -> Ty? {
        switch e.kind {
        case .int, .bigInt, .float, .bool, .null:
            return nil
        case .closure:
            // What an escaping closure may not use was checked before.
            c.nonescapingArg = true
        default:
            break
        }
        let saved = c
        do {
            return try c.expr(e, want)
        } catch {
            c = saved
            c.nonescapingArg = false
            c.lastCall = nil
            return nil
        }
    }

    // ---- scopes and variables ----

    mutating func pushScope() {
        names.append([:])
        c.scopes.append([:])
    }

    mutating func popScope() {
        names.removeLast()
        c.scopes.removeLast()
    }

    // Whether top-level code outside any block is being checked: the
    // checker knows its variables already.
    func atTop() -> Bool {
        return c.scopes.count == 1
    }

    // The key of variable `n` in scope.
    func key(_ n: String) -> String? {
        var i = names.count - 1
        while i >= 0 {
            if let k = names[i][n] {
                return k.isEmpty ? nil : k
            }
            i -= 1
        }
        return nil
    }

    // Declares `name` in the innermost scope.
    mutating func bindVar(_ name: String, _ v: MoveVar) {
        var k = name
        if vars[k] != nil {
            uniq += 1
            k = name + "#" + String(uniq)
        }
        names[names.count - 1][name] = k
        vars[k] = v
    }

    // Starts tracking the variable `name` that the checker just declared.
    mutating func declare(_ name: String, _ storage: String = "owned") throws {
        guard let t = c.scopes[c.scopes.count - 1][name]?.ty else {
            return
        }
        try checkCopyable(t)
        let nc = c.isNoncopyable(t)
        let how = atTop() ? "global" : nc ? storage : "owned"
        bindVar(name, MoveVar(storage: how, nc: nc, loopDepth: loopDepth))
    }

    // The same checker for a closure or local function body, which sees
    // these variables as captured (or borrowed, with `lent`).
    func nested(_ lent: Bool) -> Mover {
        var m = self
        for (k, v) in vars {
            m.vars[k] = MoveVar(storage: v.nc && lent ? "borrowed" : "captured", nc: v.nc, loopDepth: 0)
        }
        m.consumed = []
        m.escaped = []
        m.loops = []
        m.defers = []
        m.deferring = nil
        m.catching = []
        m.loopDepth = 0
        m.pendingLabel = ""
        m.consumingMethod = false
        m.memberBase = false
        m.nonescapingClosure = false
        m.pushScope()
        return m
    }

    // ---- functions ----

    // The body of `f`, a global function or a member of type `owner`.
    mutating func function(_ f: FuncDecl, _ sig: Sig, _ owner: String?) throws {
        if f.externC != nil {
            return
        }
        try enter(f, sig, owner)
        try body(f)
    }

    // Declares the parameters of `f`, and `self`.
    mutating func enter(_ f: FuncDecl, _ sig: Sig, _ owner: String?) throws {
        c.scopes = [c.scopes[0], [:]]
        names = [[:], [:]]
        let isStatic = f.kind == "static" || f.kind == "staticGetter"
        c.selfType = isStatic ? nil : owner
        c.staticCtx = isStatic ? owner : c.staticOf(owner)
        c.inInit = f.kind == "init"
        try parameters(f, sig)
        if let o = owner, !isStatic {
            let nc = c.structs[o]!.noncopyable
            consumingMethod = f.consuming && nc
            c.selfMutating = sig.isMutating || consumingMethod
            bindVar("self", MoveVar(storage: consumingMethod ? "owned" : "borrowed", nc: nc, loopDepth: 0))
        }
    }

    mutating func parameters(_ f: FuncDecl, _ sig: Sig) throws {
        for k in 0..<f.params.count {
            let p = f.params[k]
            let t = sig.params[k]
            try checkCopyable(t)
            let owned = k < sig.owned.count && sig.owned[k]
            let storage = p.isInout ? "inout" : owned ? "owned" : "borrowed"
            c.scopes[c.scopes.count - 1][p.name] = VarInfo(ty: t, mutable: p.isInout || p.convention == "consuming")
            c.implicitVariable(p.name, p.type)
            bindVar(p.name, MoveVar(storage: storage, nc: c.isNoncopyable(t), loopDepth: 0))
        }
        if f.kind != "init" {
            try checkCopyable(sig.ret)
        }
        ret = f.kind == "init" ? .void : sig.ret
        c.ret = ret
    }

    mutating func body(_ f: FuncDecl) throws {
        var stmts = f.body
        // A single expression is the result.
        if stmts.count == 1, !same(ret!, .void), case .expr(let e) = stmts[0].kind {
            stmts = [.returnStmt(e)]
        }
        if try block(stmts) {
            try checkInouts()
        }
    }

    // The checker for the local function `f`: its callers lend it the
    // variables it uses.
    func localFunction(_ f: FuncDecl, _ sig: Sig) throws -> Mover {
        var m = nested(false)
        for cap in sig.captures {
            if let k = key(cap.name), let v = vars[k] {
                m.vars[k] = MoveVar(storage: v.nc ? "borrowed" : "captured", nc: v.nc, loopDepth: 0)
            }
        }
        try m.parameters(f, sig)
        return m
    }

    // At a function's exit, every consumed `inout` parameter must have a
    // value again.
    func checkInouts() throws {
        var first: String? = nil
        for k in consumed {
            if let v = vars[k], v.storage == "inout", first == nil || consumedAt[k]! < consumedAt[first!]! {
                first = k
            }
        }
        if let k = first {
            throw CheckError(
                message: "missing reinitialization of inout parameter '\(sourceName(k))' after consume", at: consumedAt[k]!)
                .noted("assign '\(sourceName(k))' a new value before the function returns")
        }
    }

    // ---- statements ----

    // Walks a block; returns whether control can reach its end.
    mutating func block(_ b: [Stmt]) throws -> Bool {
        pushScope()
        let before = defers.count
        defer {
            defers.removeLast(defers.count - before)
            popScope()
        }
        for st in b {
            if try !stmt(st) {
                return false
            }
        }
        try leave(before)
        return true
    }

    // The `defer`s after the first `kept` run here.
    func leave(_ kept: Int) throws {
        var i = defers.count
        while i > kept {
            i -= 1
            for u in defers[i] where consumed.contains(where: { isWithin($0, u.path) }) {
                throw CheckError(message: "'\(u.name)' used after consume", at: u.at, end: u.end)
                    .noted("'\(u.name)' is consumed before this 'defer' runs")
            }
        }
    }

    // An error may leave the enclosing `do` or function here.
    mutating func throwsHere() throws {
        try leave(catching.last?.defers ?? 0)
        if catching.isEmpty {
            try checkInouts()
        } else {
            catching[catching.count - 1].thrown.append(consumed)
        }
    }

    // Continues from the joined states; false if there are none.
    mutating func merge(_ states: [[String]]) -> Bool {
        if states.isEmpty {
            return false
        }
        consumed = joinConsumed(states)
        return true
    }

    // Declares what `s` declares in the checker.
    mutating func follow(_ s: Stmt) throws {
        if !atTop() {
            try c.stmt(s)
        }
    }

    // Declares what the condition `cd` binds.
    mutating func follow(_ cd: Cond) throws {
        if !atTop() {
            try c.conds([cd])
        }
        switch cd {
        case .expr:
            break
        case .bind(_, let name, _, _):
            try declare(name)
        case .match(let p, _):
            try pattern(p, "owned")
        }
    }

    mutating func declareAll(_ vs: [String], _ types: [Ty]) throws {
        for k in 0..<vs.count where vs[k] != "_" {
            c.scopes[c.scopes.count - 1][vs[k]] = VarInfo(ty: k < types.count ? types[k] : .int, mutable: false)
            try declare(vs[k])
        }
    }

    // The type that the patterns of a `switch` over `subject` see.
    mutating func switched(_ subject: Expr, _ cases: [SwitchCase]) -> Ty? {
        guard let t = typeOf(subject) else {
            return nil
        }
        guard c.needsAny(t) && onlyCasts(cases.flatMap { $0.patterns }) else {
            return t
        }
        return optionalInner(t) == nil ? .existential([]) : .optional(.existential([]))
    }

    // The patterns of a `switch` case on a value of type `t`.
    mutating func casePatterns(_ ps: [Pattern], _ t: Ty?) throws {
        for p in ps {
            if let st = t {
                // Every pattern of a case binds the same names.
                c.scopes[c.scopes.count - 1] = [:]
                try c.pattern(p, st)
            }
            try pattern(p, "borrowed")
        }
    }

    mutating func catchPattern(_ cl: CatchClause, _ caught: Ty) throws {
        if let p = cl.pattern {
            var t = caught
            if let tr = cl.type {
                t = try c.resolve(tr)
            }
            try c.pattern(p, t)
            try pattern(p, "borrowed")
        } else {
            c.scopes[c.scopes.count - 1]["error"] = VarInfo(ty: caught, mutable: false)
            names[names.count - 1]["error"] = ""
        }
    }

    mutating func rangeType(_ lo: Expr, _ hi: Expr) -> Ty {
        return (isLiteral(lo) ? typeOf(hi) : typeOf(lo)) ?? .int
    }

    // The type of the sequence `seq` in a `for` loop.
    mutating func sequenceType(_ seq: Expr) -> Ty {
        return typeOf(seq) ?? .void
    }

    // `for x in seq` over a user type is `var it = seq.makeIterator();
    // while let x = it.next() { ... }`.
    mutating func customSequence(_ vs: [String], _ tuple: Bool, _ seq: Expr, _ body: [Stmt]) -> Stmt? {
        let st = sequenceType(seq)
        guard case .named(let n) = st, let itTy = c.sequenceIterator(n) else {
            return nil
        }
        let initial = same(itTy, st) ? seq : .call(.method(seq, "makeIterator"), [])
        let name = tuple ? "element" : vs[0] == "_" ? "_unused" : vs[0]
        let body = tuple ? tupleBody(vs, name, body, []) : body
        let next = Expr.call(.method(.name("iterator"), "next"), [])
        return .block([.varDecl(true, "iterator", nil, initial), .whileStmt([.bind(false, name, next, noPlace)], body)])
    }

    // The types of the variables `vs` of a `for` loop over `seq`.
    mutating func elementTypes(_ vs: [String], _ tuple: Bool, _ seq: Expr) -> [Ty] {
        if case .member(let base, "indices") = seq.kind, arrayElem(sequenceType(base)) != nil {
            return [.int]
        }
        let st = sequenceType(c.anySequence(sequenceType(seq)) ? collected(seq) : seq)
        var elem = arrayElem(st) ?? .character
        if case .dict(let k, let v) = st {
            elem = .tuple(["key", "value"], [k, v])
        }
        if tuple, case .tuple(_, let ts) = elem {
            return ts
        }
        return [elem]
    }

    mutating func conds(_ cs: [Cond]) throws {
        for cd in cs {
            switch cd {
            case .expr(let e):
                try expr(e, "copy", .bool)
            case .bind(_, _, let value, _):
                // Binding a noncopyable optional consumes it.
                var nc = false
                if let t = typeOf(value) {
                    nc = c.isNoncopyable(t)
                }
                try expr(value, nc ? "consume" : "copy")
            case .match(let p, let value):
                // Unlike `switch`, `if case` consumes a noncopyable value,
                // and its bindings own the parts.
                do {
                    try expr(value, "consume")
                } catch let error as CheckError {
                    // Swift points at the pattern.
                    if error.message.hasSuffix("is borrowed and cannot be consumed") {
                        throw CheckError(message: error.message, at: p.at, end: p.end, notes: error.notes)
                    }
                    throw error
                }
            }
            try follow(cd)
        }
    }

    // The variables of `p`, which the checker has declared.
    mutating func pattern(_ p: Pattern, _ storage: String) throws {
        switch p.kind {
        case .bind(_, let name):
            try declare(name, storage)
        case .expr(let e):
            try expr(e, "copy")
        case .range(let lo, let hi, _):
            try expr(lo, "copy")
            try expr(hi, "copy")
        case .enumCase(_, _, _, let subs):
            for x in subs {
                try pattern(x, storage)
            }
        case .optionalSome(let sub), .cast(let sub, _):
            try pattern(sub, storage)
        case .tuple(let ps):
            for x in ps {
                try pattern(x, storage)
            }
        case .wildcard:
            break
        }
    }

    // Starts a loop body; `endLoop` finishes it.
    mutating func startLoop() -> [String] {
        loops.append(MoveLoop(label: pendingLabel, labeledOnly: false, repeats: true, defers: defers.count))
        pendingLabel = ""
        loopDepth += 1
        return consumed
    }

    mutating func endLoop(_ falls: Bool, _ before: [String], _ atLeastOnce: Bool) -> Bool {
        let end = consumed
        consumed = before
        loopDepth -= 1
        let lp = loops.removeLast()
        var states = lp.breaks
        if falls {
            states.append(end)
        }
        if !atLeastOnce {
            states.append(before)
        }
        return merge(states)
    }

    // A loop body whose variables `vs` have the types `types`.
    mutating func loopBody(_ vs: [String], _ types: [Ty], _ body: [Stmt]) throws -> Bool {
        let before = startLoop()
        pushScope()
        try declareAll(vs, types)
        let falls = try block(body)
        popScope()
        return endLoop(falls, before, false)
    }

    mutating func stmt(_ s: Stmt) throws -> Bool {
        do {
            return try moveStmt(s)
        } catch let error as CheckError {
            throw error.within(s.at, end: s.end)
        }
    }

    mutating func moveStmt(_ s0: Stmt) throws -> Bool {
        let s = c.withoutValue(s0)
        switch s.kind {
        case .varDecl(_, let name, let ty, let initial):
            if let e = initial {
                var want: Ty? = nil
                if let r = ty {
                    want = try? c.resolve(r)
                }
                try expr(e, "consume", want)
            }
            try follow(s)
            try declare(name)
        case .tupleDecl(_, let ns, let e):
            try expr(e, "copy")
            try follow(s)
            for n in ns where n != "_" {
                try declare(n)
            }
        case .assign(let target, let op, let value):
            try assign(target, op, value)
        case .expr(let e):
            if let t = c.selfType, !c.initsObject(t), let value = c.delegated(e, t) {
                try assign(Expr.selfRef.placed(e.at, end: e.end), "=", value)
                break
            }
            try expr(e, "borrow")
        case .ifStmt(let cs, let then, let els):
            let label = pendingLabel
            pendingLabel = ""
            pushScope()
            try conds(cs)
            loops.append(MoveLoop(label: label, labeledOnly: true, repeats: false, defers: defers.count))
            let saved = consumed
            var states: [[String]] = []
            if try block(then) {
                states.append(consumed)
            }
            popScope()
            consumed = saved
            if let e = els {
                if try block(e) {
                    states.append(consumed)
                }
                consumed = saved
            } else {
                states.append(saved)
            }
            let lp = loops.removeLast()
            return merge(states + lp.breaks)
        case .guardStmt(let cs, let els):
            let before = consumed
            try conds(cs)
            let after = consumed
            consumed = joinConsumed([before, after])
            _ = try block(els)
            consumed = after
        case .switchStmt(let subject, let cases):
            // `switch` borrows its subject, and bindings borrow parts of it.
            try expr(subject, "borrow")
            let st = switched(subject, cases)
            let label = pendingLabel
            pendingLabel = ""
            loops.append(MoveLoop(label: label, labeledOnly: false, repeats: false, defers: defers.count))
            let saved = consumed
            var states: [[String]] = []
            for cs in cases {
                consumed = saved
                pushScope()
                try casePatterns(cs.patterns, st)
                if let g = cs.guardExpr {
                    try expr(g, "copy", .bool)
                }
                if try block(cs.body) {
                    states.append(consumed)
                }
                popScope()
            }
            consumed = saved
            let lp = loops.removeLast()
            states += lp.breaks
            if cases.isEmpty {
                states.append(saved)
            }
            return merge(states)
        case .whileStmt(let cs, let body):
            let before = startLoop()
            pushScope()
            try conds(cs)
            let falls = try block(body)
            popScope()
            return endLoop(falls, before, false)
        case .repeatWhile(let body, let cond):
            let before = startLoop()
            let falls = try block(body)
            if falls {
                try expr(cond, "copy", .bool)
            }
            return endLoop(falls, before, true)
        case .forRange(let v, let lo, let hi, _, let body):
            try expr(lo, "copy")
            try expr(hi, "copy")
            return try loopBody([v], [rangeType(lo, hi)], body)
        case .forEach(let vs, let tuple, let seq, let body):
            if let rewritten = customSequence(vs, tuple, seq, body) {
                return try stmt(rewritten)
            }
            try expr(seq, "copy")
            return try loopBody(vs, elementTypes(vs, tuple, seq), body)
        case .returnStmt(let e):
            if let x = e {
                try expr(x, "consume", ret)
            }
            try leave(0)
            try checkInouts()
            return false
        case .breakStmt(let label):
            var i = loops.count - 1
            while i >= 0 {
                let hit = label.isEmpty ? !loops[i].labeledOnly : loops[i].label == label
                if hit {
                    try leave(loops[i].defers)
                    loops[i].breaks.append(consumed)
                    break
                }
                i -= 1
            }
            return false
        case .continueStmt(let label):
            var i = loops.count - 1
            while i >= 0 {
                if loops[i].repeats && (label.isEmpty || loops[i].label == label) {
                    try leave(loops[i].defers)
                    break
                }
                i -= 1
            }
            return false
        case .throwStmt(let e):
            try expr(e, "copy")
            try throwsHere()
            return false
        case .doCatch(let body, let catches):
            let before = consumed
            var states: [[String]] = []
            catching.append(Catching(defers: defers.count))
            if try block(body) {
                states.append(consumed)
            }
            // (Without errors, nothing reaches the `catch` clauses.)
            let thrown = catching.removeLast().thrown
            let start = thrown.isEmpty ? before : joinConsumed(thrown)
            for cl in catches {
                consumed = start
                pushScope()
                try catchPattern(cl, c.caughtTypes[c.catchKey(catches)] ?? anyError)
                if let g = cl.guardExpr {
                    try expr(g, "copy", .bool)
                }
                if try block(cl.body) {
                    states.append(consumed)
                }
                popScope()
            }
            if !catches.contains(where: { catchesAll($0) }) {
                consumed = start
                try throwsHere()
            }
            return merge(states)
        case .block(let b):
            return try block(b)
        case .deferStmt(let b):
            let before = consumed
            let outside = vars
            let around = deferring
            deferring = []
            _ = try block(b)
            let this = deferring!.filter { outside[$0.path] != nil }
            deferring = around
            if deferring != nil {
                deferring! += this
            }
            for k in consumed where !before.contains(k) {
                throw CheckError(message: "'\(sourceName(k))' cannot be consumed in a 'defer'", at: consumedAt[k]!)
            }
            // It runs later.
            consumed = before
            defers.append(this)
        case .localFunc(let f):
            try follow(s)
            if let sig = c.localFuncSig(f.name, paramLabels(f)) {
                var inner = try localFunction(f, sig)
                try inner.body(f)
            }
        case .labeled(let label, let body):
            pendingLabel = label
            let r = try stmt(body)
            pendingLabel = ""
            return r
        }
        return true
    }

    mutating func assign(_ target: Expr, _ op: String, _ value: Expr) throws {
        if case .tuple(_, let targets) = target.kind {
            // `(a, b) = (b, a)`
            try expr(value, "copy")
            for t in targets {
                if case .name(let n) = t.kind, let k = key(n) {
                    reinitialize(k)
                } else {
                    try expr(t, "borrow")
                }
            }
            return
        }
        let target = c.withDynamicMember(c.withPlainPath(target))
        if let call = try? c.ownAssignment(target, op, value) {
            try expr(call, "copy")
            return
        }
        c.assignTarget = true
        let want = typeOf(target)
        c.assignTarget = false
        let saved = c
        if let setter = try? c.setterTarget(target), setter {
            // A setter borrows the new value.
            switch target.kind {
            case .member(let b, _):
                try expr(b, "borrow")
            case .subscriptExpr(let b, let i):
                try expr(b, "borrow")
                for a in c.subscriptArgs(i) {
                    try expr(a.value, "borrow")
                }
            default:
                try expr(.selfRef, "borrow")
            }
            try expr(value, "borrow", want)
            return
        }
        c = saved
        if case .selfRef = target.kind, let t = want, c.isNoncopyableStruct(t) {
            // The new value's contents are swapped into `self`'s object.
            try expr(target, "borrow")
            try expr(value, "consume", want)
            return
        }
        try expr(value, "consume", want)
        switch target.kind {
        case .name(let n):
            if op == "=", let k = key(n) {
                if deferring != nil {
                    deferring!.append(Lent(path: k, name: n, at: target.at, end: target.end))
                }
                reinitialize(k)
                return
            }
        case .member(let base, "$discarded") where isSelf(base):
            if !consumingMethod {
                throw CheckError(message: "'discard self' can only appear in a consuming method")
            }
            try useVar("self", "borrow", false, noPlace)
            consume("self", noPlace)
            return
        case .member(let base, let f):
            // Like Swift, a partially consumed value may only be
            // reinitialized as a whole.
            if let root = variable(base), consumed.contains("\(key(root)!).\(f)") {
                throw CheckError(
                    message:
                    "cannot partially reinitialize '\(root)' after it has been consumed; only full reinitialization is allowed", at: target.at, end: target.end
                )
            }
        default:
            break
        }
        try expr(target, "borrow")
    }

    // The variable `k` has a new value.
    mutating func reinitialize(_ k: String) {
        let prefix = k + "."
        consumed.removeAll(where: { $0 == k || $0.hasPrefix(prefix) })
    }

    // The tracked variable that `e` is, if any (`self` for `self`).
    func variable(_ e: Expr) -> String? {
        switch e.kind {
        case .name(let n):
            return key(n) != nil ? n : nil
        case .selfRef:
            return key("self") != nil ? "self" : nil
        default:
            return nil
        }
    }

    // ---- expressions ----

    // A use of the variable `name` (`self` for `self`).
    mutating func useVar(_ name: String, _ ctx: String, _ explicit: Bool, _ place: Int) throws {
        guard let k = key(name), let v = vars[k] else {
            return
        }
        if v.storage == "captured" {
            if v.nc {
                throw CheckError(
                    message: "noncopyable '\(name)' cannot be captured by a closure or local function yet", at: place)
            }
            return
        }
        if deferring != nil {
            deferring!.append(Lent(path: k, name: name, at: exprAt, end: exprEnd))
        }
        if consumed.contains(k) {
            throw CheckError(message: "'\(name)' used after consume", at: place)
                .noted("assign it a new value first to use it again")
        }
        if !memberBase {
            if let part = consumed.filter({ $0.hasPrefix(k + ".") }).sorted().first {
                throw CheckError(message: "'\(name)' used after partial consume", at: place)
                    .noted("'\(name)\(String(part.dropFirst(k.count)))' was consumed")
            }
        }
        if ctx == "copy" && v.nc {
            throw CheckError(message: "noncopyable '\(name)' cannot be copied here", at: place)
        }
        if ctx != "consume" || !(v.nc || explicit) {
            return
        }
        if v.storage == "global" && v.nc {
            throw CheckError(message: "global variable '\(name)' of noncopyable type cannot be consumed", at: place)
        }
        if v.storage == "borrowed" && v.nc {
            throw CheckError(message: "'\(name)' is borrowed and cannot be consumed", at: place)
                .noted(name == "self"
                    ? "mark the method 'consuming' to take ownership of 'self'"
                    : "declare '\(name)' as a 'consuming' parameter to take ownership")
        }
        if escaped.contains(k) {
            throw CheckError(
                message:
                "noncopyable '\(name)' cannot be consumed when captured by an escaping closure or borrowed by a non-Escapable type", at: place
            )
                .noted("a local function captures it")
        }
        if v.loopDepth < loopDepth {
            throw CheckError(message: "'\(name)' consumed in a loop", at: place)
                .noted("it would be used again on the next iteration")
        }
        consume(k, place)
    }

    // The variable or stored property `k` is consumed at `place`.
    mutating func consume(_ k: String, _ place: Int) {
        consumed.append(k)
        consumedAt[k] = place
    }

    // Whether a stored property of the variable `name` (of type `t`) may be
    // consumed on its own (SE-0429): `name` must be owned storage of a
    // noncopyable struct without a `deinit`.
    func partiallyConsumable(_ name: String, _ t: Ty?) throws -> Bool {
        guard let bt = t, case .named(let n) = bt, c.isNoncopyableStruct(bt), let v = vars[key(name)!],
            v.storage == "owned"
        else {
            return false
        }
        if let tm = c.typeMembers[n], tm.methods.contains(where: { $0.kind == "deinit" }) {
            throw CheckError(message: "cannot partially consume '\(name)' when it has a deinitializer", at: namePlace)
        }
        if v.loopDepth < loopDepth {
            throw CheckError(message: "'\(name)' consumed in a loop", at: namePlace)
                .noted("it would be used again on the next iteration")
        }
        return true
    }

    // `base.field`, whose value is noncopyable if `nc`.
    mutating func member(_ base: Expr, _ field: String, _ ctx: String, _ nc: Bool, _ cannot: CheckError, _ place: Int) throws {
        if let n = c.typeNamed(base) {
            // A static property, or an enum case.
            if nc && ctx == "copy" && caseNamed(c.structs[n]!, field) != nil {
                throw cannot
            }
            return
        }
        if (field == "bytes" || field == "mutableBytes") && spanType(typeOf(base)) != nil {
            try expr(base, "borrow")
            return
        }
        if field == "mutableSpan" && nc {
            // It changes the array in place.
            try expr(base, "borrow")
            return
        }
        let bt = typeOf(base)
        if let t = bt, case .named(let n) = t, c.getterNamed(n, field, on: base) != nil {
            // A computed property is a call.
            try expr(base, "borrow")
            if nc && ctx == "copy" {
                throw cannot
            }
            return
        }
        let root = variable(base)
        if let r = root {
            let path = "\(key(r)!).\(field)"
            if consumed.contains(path) {
                throw CheckError(message: "'\(r).\(field)' used after consume")
                    .noted("assign it a new value first to use it again")
            }
            if nc && ctx == "consume" {
                if try partiallyConsumable(r, bt) {
                    memberBase = true
                    defer { memberBase = false }
                    try expr(base, "borrow")
                    consume(path, place)
                    return
                }
            }
        }
        if nc && ctx == "consume" {
            throw CheckError(message: "cannot consume noncopyable stored property '\(field)'", at: namePlace)
                .noted("only whole variables and parameters can be consumed")
        }
        if nc && ctx == "copy" {
            throw cannot
        }
        memberBase = root != nil
        defer { memberBase = false }
        try expr(base, "borrow")
    }

    // Where the arguments written in the call `args` start among those of
    // `r`: `x.m(a)` may be a call of the library's `__tsM(x, a)`.
    func firstArgument(_ args: [Arg], _ r: CallRecord) -> Int {
        return r.name.hasPrefix("__ts") && r.args.count > args.count ? r.args.count - args.count : 0
    }

    // The arguments of a call, with the types of their parameters.
    func arguments(_ args: [Arg], _ record: CallRecord?) -> [(Expr, Ty?)] {
        var out: [(Expr, Ty?)] = []
        guard let r = record else {
            for a in args {
                out.append((a.value, nil))
            }
            return out
        }
        for k in firstArgument(args, r)..<r.args.count {
            out.append((r.args[k].value, k < r.params.count ? r.params[k] : nil))
        }
        return out
    }

    // `callee(args)`; `record` is how the checker resolved it (nil for what
    // the compiler provides, which copies its arguments).
    mutating func call(_ callee: Callee, _ args: [Arg], _ record: CallRecord?) throws {
        var lent: [Lent] = []
        switch callee {
        case .name(let n):
            if record?.onSelf == true && record?.consumingSelf == false {
                lent += lentBy(.name("self"))
            }
            if c.isVariable(n) && record?.onSelf != true {
                try expr(.name(n), "borrow")
            }
            if record?.onSelf == true {
                try useVar("self", record!.consumingSelf ? "consume" : "borrow", false, noPlace)
            }
        case .method(let recv, _):
            var isValue = c.typeNamed(recv) == nil
            switch recv.kind {
            case .typeExpr, .name("super"):
                isValue = false
            default:
                break
            }
            if isValue {
                try expr(recv, record?.consumingSelf == true ? "consume" : "borrow")
                if record?.consumingSelf != true {
                    lent += lentBy(recv)
                }
            }
        case .value(let f):
            try expr(f, "borrow")
        case .type, .implicit:
            break
        }
        guard let r = record else {
            for a in args {
                if case .inOut = a.value.kind {
                    try expr(a.value, "borrow")
                } else {
                    try expr(a.value, "copy")
                }
            }
            return
        }
        // Consumed where the callee owns the parameter, borrowed otherwise.
        for k in firstArgument(args, r)..<r.args.count {
            let value = r.args[k].value
            var ctx = "copy"
            if let owned = r.owned {
                ctx = k < owned.count && owned[k] ? "consume" : "borrow"
            }
            switch value.kind {
            case .inOut:
                ctx = "borrow"
            case .closure, .name:
                nonescapingClosure = k < r.escaping.count && !r.escaping[k]
            default:
                break
            }
            try expr(value, ctx, k < r.params.count ? r.params[k] : nil)
            nonescapingClosure = false
            if case .closure = value.kind {
                lent += lentBy(value)
            } else if ctx == "borrow" {
                lent += lentBy(value)
            }
        }
        try checkLent(lent)
        try capture(r.captures, true)
    }

    // A call may not consume the variables `lent` to it.
    func checkLent(_ lent: [Lent]) throws {
        for l in lent {
            if consumed.contains(where: { isWithin($0, l.path) || isWithin(l.path, $0) }) {
                throw CheckError(message: "'\(l.name)' used after consume", at: l.at, end: l.end)
                    .noted("another argument of the same call consumes it")
            }
        }
    }

    // The noncopyable variables, or stored properties of them, that a call
    // borrows with the argument `e`.
    mutating func lentBy(_ e: Expr) -> [Lent] {
        switch e.kind {
        case .paren(let x), .inOut(let x), .force(let x), .bind(let x), .optional(let x):
            return lentBy(x)
        case .closure(let cl):
            var out: [Lent] = []
            for n in captures(cl.body, cl.captureNames + cl.params.map { $0.name }) {
                if let k = key(n), let v = vars[k], v.nc {
                    out.append(Lent(path: k, name: n, at: e.at, end: e.end))
                }
            }
            return out
        case .name(let n):
            if let k = key(n), let v = vars[k], v.nc {
                return [Lent(path: k, name: n, at: e.at, end: e.end)]
            }
        case .member(let base, let field):
            if let t = typeOf(e), c.isNoncopyable(t), let l = lentBy(base).last {
                return [Lent(path: "\(l.path).\(field)", name: l.name, at: e.at, end: e.end)]
            }
        default:
            break
        }
        return []
    }

    // A local function that captures `captured` is called, or used as a
    // value (`lent` to a non-escaping parameter, or not).
    mutating func capture(_ captured: [Captured], _ lent: Bool) throws {
        for cap in captured {
            try useVar(cap.name, "borrow", false, noPlace)
            if let k = key(cap.name), let v = vars[k], v.nc {
                if !lent {
                    throw CheckError(message: "noncopyable '\(cap.name)' cannot be captured by an escaping closure")
                        .noted("pass the closure directly to a non-escaping parameter to borrow it")
                }
                escaped.append(k)
            }
        }
    }

    mutating func closure(_ cl: Closure, _ t: Ty?) throws {
        // A closure passed for a non-escaping parameter borrows the
        // noncopyable variables it uses for the duration of the call.
        let nonescaping = nonescapingClosure
        nonescapingClosure = false
        var bound = cl.captureNames
        for v in cl.captureValues {
            if case .call(.name(let marker), let margs) = v.kind,
                marker == "__tsWeakCapture" || marker == "__tsUnownedCapture"
            {
                try expr(margs[0].value, "borrow")
            } else {
                try expr(v, "borrow")
            }
        }
        for p in cl.params {
            bound.append(p.name)
        }
        for n in captures(cl.body, bound) {
            guard let k = key(n), let v = vars[k], v.storage != "global" else {
                continue
            }
            try useVar(n, "borrow", false, noPlace)
            if !nonescaping && v.nc {
                throw CheckError(message: "noncopyable '\(n)' cannot be captured by an escaping closure")
                    .noted("pass the closure directly to a non-escaping parameter to borrow it")
            }
        }
        guard var inner = enter(cl, t, nonescaping) else {
            throw Unsupported(what: "the ownership of this closure's captures")
        }
        var body = cl.body
        if body.count == 1, !same(inner.ret!, .void), case .expr(let e) = body[0].kind {
            body = [.returnStmt(e)]
        } else if !same(inner.ret!, .void) {
            body = returningBranches(body)
        }
        if try inner.block(body) {
            try inner.checkInouts()
        }
    }

    // The checker for the body of the closure `cl` of type `t`.
    mutating func enter(_ cl: Closure, _ t: Ty?, _ lent: Bool) -> Mover? {
        guard let ft = t, case .function(let ps, let r, _) = optionalInner(ft) ?? ft else {
            return nil
        }
        var inner = nested(lent)
        let scope = inner.c.scopes.count - 1
        for k in 0..<cl.captureNames.count {
            var value = cl.captureValues[k]
            var marker = ""
            if case .call(.name(let n), let margs) = value.kind, n == "__tsWeakCapture" || n == "__tsUnownedCapture" {
                marker = n
                value = margs[0].value
            }
            var vt = typeOf(value) ?? .int
            if marker == "__tsWeakCapture" && optionalInner(vt) == nil {
                vt = .optional(vt)
            }
            var held = VarInfo(ty: vt, mutable: false)
            held.isReference = !marker.isEmpty
            inner.c.scopes[scope][cl.captureNames[k]] = held
            inner.names[scope][cl.captureNames[k]] = ""
        }
        let (given, inouts) = splitInouts(c.unpacked(cl, ps) ?? ps)
        for k in 0..<given.count {
            let name = k < cl.params.count ? cl.params[k].name : "$\(k)"
            inner.c.scopes[scope][name] = VarInfo(ty: given[k], mutable: true)
            inner.names[scope][name] = ""
            // A closure borrows its arguments.
            if c.isNoncopyable(given[k]) {
                let storage = inouts.isEmpty || !inouts[k] ? "borrowed" : "inout"
                inner.bindVar(name, MoveVar(storage: storage, nc: true, loopDepth: 0))
            }
        }
        inner.ret = r
        inner.c.ret = r
        return inner
    }

    // The variables of the enclosing function that a closure's body uses,
    // `self` and what local functions it calls capture included.
    func captures(_ body: [Stmt], _ bound: [String]) -> [String] {
        var used: [String] = []
        collectNames(body, bound, &used)
        var out: [String] = []
        for n in used {
            var found = [n]
            if key(n) == nil {
                switch c.lookup(n) {
                case .selfField:
                    found = ["self"]
                case .variable:
                    break
                case .none:
                    if let s = c.selfType, c.structs[s]!.methods.contains(where: { $0.name == n }) {
                        found = ["self"]
                    }
                    for sig in c.localFuncs(n) {
                        for cap in sig.captures {
                            found.append(cap.name)
                        }
                    }
                }
            }
            for x in found where !out.contains(x) {
                out.append(x)
            }
        }
        return out
    }

    // `e` used as `ctx` ("consume", "borrow" or "copy") where `want` is
    // expected.
    mutating func expr(_ e: Expr, _ ctx: String, _ want: Ty? = nil) throws {
        let around = (exprAt, exprEnd)
        (exprAt, exprEnd) = (e.at, e.end)
        defer { (exprAt, exprEnd) = around }
        do {
            try moveExpr(e, ctx, want)
        } catch let error as CheckError {
            throw error.within(expr: e)
        }
    }

    mutating func moveExpr(_ e: Expr, _ ctx: String, _ want: Ty?) throws {
        let t = typeOf(e, want)
        var nc = false
        var shown = ""
        if let ty = t {
            try checkCopyable(ty)
            nc = c.isNoncopyable(ty)
            shown = display(ty)
        }
        let cannot = CheckError(message: "noncopyable type '\(shown)' cannot be used here")
        // Like Swift, wrapping a noncopyable variable in an optional must be
        // marked with `consume`.
        if nc, let w = want, optionalInner(w) != nil, optionalInner(t!) == nil, variable(e) != nil {
            throw CheckError(message: "implicit conversion to '\(display(w))' is consuming")
                .noted("add 'consume' to make consumption explicit")
        }
        switch e.kind {
        case .name(let n):
            let lent = nonescapingClosure
            nonescapingClosure = false
            if key(n) == nil || c.isLocalFunction(n), case .none = c.lookup(n), let sig = c.localFuncs(n).first {
                try capture(sig.captures, lent)
                return
            }
            if key(n) == nil, case .selfField = c.lookup(n) {
                try member(.selfRef, n, ctx, nc, cannot, e.at)
                return
            }
            try useVar(n, nc ? ctx : "borrow", false, e.at)
        case .selfRef:
            try useVar("self", nc ? ctx : "borrow", false, e.at)
        case .consume(let x):
            if ctx == "copy" && nc {
                throw cannot
            }
            try useVar(variable(x) ?? "self", "consume", true, e.at)
        case .cast(let x, "as", _) where nc:
            try expr(x, ctx)
        case .member(let base, let field):
            try member(base, field, ctx, nc, cannot, e.at)
        case .call(let callee, let args):
            let record = c.lastCall
            if args.isEmpty, case .value(let f) = callee, let made = c.madeByClosure(f, want) {
                try call(.value(made), args, record)
            } else {
                try call(callee, args, record)
            }
            if nc && ctx == "copy" {
                throw cannot
            }
        case .closure(let cl):
            try closure(cl, t)
        case .paren(let x), .awaitExpr(let x), .asyncLet(let x):
            try expr(x, ctx, variable(x) == nil ? want : nil)
        case .tryExpr(let how, let x):
            if how != "plain" {
                catching.append(Catching(defers: defers.count))
            }
            try expr(x, ctx, variable(x) == nil ? want : nil)
            if how == "plain" {
                try throwsHere()
            } else {
                catching.removeLast()
            }
        case .force(let x), .bind(let x), .optional(let x):
            try expr(x, ctx)
        case .inOut(let x):
            try expr(x, "borrow")
        case .checked, .typeExpr:
            break
        case .coalesce(let a, let b) where nc:
            // `a ?? b` consumes both sides.
            try expr(a, "consume")
            try expr(b, "consume", t)
        case .subscriptExpr where c.subscriptCall(e) != nil:
            try expr(c.subscriptCall(e)!, ctx)
        case .subscriptExpr(let b, let i) where userSubscript(b):
            try expr(b, "borrow")
            var lent = lentBy(b)
            for a in c.subscriptArgs(i) {
                try expr(a.value, "borrow")
                lent += lentBy(a.value)
            }
            try checkLent(lent)
            if nc && ctx == "copy" {
                throw cannot
            }
        case .binary(let op, let a, let b):
            if (op == "==" || op == "!=") && (isNilLiteral(a) || isNilLiteral(b)) {
                // Comparing with `nil` borrows.
                try expr(a, "borrow")
                try expr(b, "borrow")
                return
            }
            var how = "copy"
            if let x = typeOf(a), let y = typeOf(b), c.operatorFunc(op == "!=" ? "==" : op, x, y) != nil {
                how = "borrow"
            }
            try expr(a, how)
            try expr(b, how)
        case .tuple(_, let elems):
            if nc && ctx == "copy" {
                throw cannot
            }
            var hints: [Ty] = []
            if let ty = t, case .tuple(_, let ts) = ty {
                hints = ts
            }
            for k in 0..<elems.count {
                try expr(elems[k], "copy", k < hints.count ? hints[k] : nil)
            }
        case .dict(let keys, let values):
            var hints: (Ty?, Ty?) = (nil, nil)
            if let ty = t, case .dict(let k, let v) = ty {
                hints = (k, v)
            }
            for k in 0..<keys.count {
                try expr(keys[k], "copy", hints.0)
                try expr(values[k], "copy", hints.1)
            }
        default:
            if nc && ctx == "copy" {
                throw cannot
            }
            var hint: Ty? = nil
            if case .array = e.kind, let ty = t {
                hint = arrayElem(ty)
            } else if case .ternary = e.kind {
                hint = t
            }
            for x in children(e) {
                try expr(x, "copy", hint)
            }
        }
    }

    mutating func userSubscript(_ b: Expr) -> Bool {
        if let t = typeOf(b), case .named(let n) = t {
            return c.hasSubscript(n)
        }
        return false
    }
}

// What a variable that holds a span views: a variable and the stored
// properties that lead to the array.
struct SpanView {
    let of: [String]
    // A `MutableSpan`.
    let mutable: Bool
}

struct SpanUse {
    let path: [String]
    let write: Bool
    // The expression that uses it.
    let at: Int
    let end: Int
}

// The array methods the compiler provides that change their receiver.
let mutatingMethods = [
    "append", "insert", "remove", "removeFirst", "removeLast", "removeAll", "popLast", "sort", "swapAt", "removeValue",
    "updateValue",
]

// Whether `t` is a span (nil if not), and one that changes the elements.
func spanType(_ t: Ty?) -> Bool? {
    guard let ty = t, case .named(let n) = ty else {
        return nil
    }
    if n.hasPrefix("Span<") || n == "RawSpan" {
        return false
    }
    return n.hasPrefix("MutableSpan<") || n == "MutableRawSpan" ? true : nil
}

// Rejects the use of a span after its array was changed, or, for a
// `MutableSpan`, used (src/sema/spans.rs). A class, because its methods call
// each other for nested statements, and each would otherwise take stack space
// for a copy of the `Checker` in it.
final class SpanWalk {
    // Follows along for the types and the variables in scope.
    var m: Mover
    // By the variables' keys.
    var views: [String: SpanView] = [:]
    // Spans a closure captures. As in Swift, they then last until the end
    // of their scope.
    var held: [String] = []
    // The spans whose array was used since; nil where the code does not run.
    var ended: [String]? = []
    // Where that use was.
    var endedAt: [String: SpanUse] = [:]
    // What the local functions use of the functions around them.
    var lent: [String: [SpanUse]] = [:]
    // Only collects the uses.
    var collecting = false
    var collected: [SpanUse] = []

    init(_ mover: Mover) {
        m = mover
    }

    func copy() -> SpanWalk {
        let new = SpanWalk(m)
        new.views = views
        new.held = held
        new.ended = ended
        new.endedAt = endedAt
        new.lent = lent
        new.collecting = collecting
        new.collected = collected
        return new
    }

    func joined(_ a: [String]?, _ b: [String]?) -> [String]? {
        guard let x = a else {
            return b
        }
        guard let y = b else {
            return a
        }
        return joinConsumed([x, y])
    }

    // The unique name of variable `n`.
    func unique(_ n: String) -> String {
        return m.key(n) ?? n
    }

    // ---- statements ----

    func block(_ b: [Stmt]) throws {
        m.pushScope()
        defer { m.popScope() }
        var deferred: [Stmt] = []
        for s in b {
            if case .deferStmt = s.kind {
                deferred.insert(s, at: 0)
            } else {
                try stmt(s)
            }
        }
        for s in deferred {
            try stmt(s)
        }
        for s in b {
            if case .varDecl(_, let name, _, _) = s.kind {
                release(unique(name))
            }
        }
    }

    func release(_ name: String) {
        held.removeAll(where: { $0 == name })
    }

    // The state after `b`, which runs from the state `start`.
    func branch(_ b: [Stmt], _ start: [String]?) throws -> [String]? {
        let saved = ended
        ended = start
        try block(b)
        let end = ended
        ended = saved
        return end
    }

    // A loop body, which may run again after itself.
    func repeated(_ b: [Stmt]) throws {
        for _ in 0..<2 {
            ended = joined(ended, try branch(b, ended))
        }
    }

    func conds(_ cs: [Cond], _ declares: Bool) throws {
        for cd in cs {
            switch cd {
            case .expr(let e), .bind(_, _, let e, _), .match(_, let e):
                try expr(e, false)
            }
            if declares {
                try m.follow(cd)
            }
        }
    }

    func loop(_ vs: [String], _ types: [Ty], _ body: [Stmt]) throws {
        m.pushScope()
        try m.declareAll(vs, types)
        try repeated(body)
        m.popScope()
    }

    func stmt(_ s: Stmt) throws {
        do {
            try walkStmt(s)
        } catch let error as CheckError {
            throw error.within(s.at, end: s.end)
        }
    }

    func walkStmt(_ s: Stmt) throws {
        switch s.kind {
        case .varDecl(_, let name, _, let initial):
            var view: SpanView? = nil
            if let e = initial {
                try expr(e, false)
                view = spanView(e)
            }
            try m.follow(s)
            try m.declare(name)
            bind(unique(name), view)
        case .tupleDecl(_, let ns, let e):
            try expr(e, false)
            try m.follow(s)
            for n in ns where n != "_" {
                try m.declare(n)
            }
        case .assign(let target, _, let value):
            try expr(value, false)
            if case .name(let n) = target.kind, spanType(m.typeOf(target)) != nil {
                bind(unique(n), spanView(value))
            } else {
                try expr(target, true)
            }
        case .ifStmt(let cs, let then, let els):
            m.pushScope()
            try conds(cs, true)
            let a = try branch(then, ended)
            m.popScope()
            let b = els == nil ? ended : try branch(els!, ended)
            ended = joined(a, b)
        case .guardStmt(let cs, let els):
            try conds(cs, true)
            _ = try branch(els, ended)
        case .whileStmt(let cs, let body):
            m.pushScope()
            try conds(cs, true)
            try repeated(body)
            try conds(cs, false)
            m.popScope()
        case .repeatWhile(let body, let cond):
            try repeated(body)
            try expr(cond, false)
        case .forRange(let v, let lo, let hi, _, let body):
            try expr(lo, false)
            try expr(hi, false)
            try loop([v], [m.rangeType(lo, hi)], body)
        case .forEach(let vs, let tuple, let seq, let body):
            if let rewritten = m.customSequence(vs, tuple, seq, body) {
                try stmt(rewritten)
                return
            }
            try expr(seq, false)
            try loop(vs, m.elementTypes(vs, tuple, seq), body)
        case .switchStmt(let subject, let cases):
            try expr(subject, false)
            let st = m.switched(subject, cases)
            let start = ended
            var end: [String]? = nil
            for cs in cases {
                m.pushScope()
                try m.casePatterns(cs.patterns, st)
                ended = start
                if let g = cs.guardExpr {
                    try expr(g, false)
                }
                end = joined(end, try branch(cs.body, ended))
                m.popScope()
            }
            ended = end
        case .doCatch(let body, let catches):
            let start = ended
            try block(body)
            let thrown = joined(start, ended)
            for cl in catches {
                m.pushScope()
                try m.catchPattern(cl, m.c.caughtTypes[m.c.catchKey(catches)] ?? anyError)
                ended = joined(ended, try branch(cl.body, thrown))
                m.popScope()
            }
        case .block(let b), .deferStmt(let b):
            try block(b)
        case .labeled(_, let body):
            try stmt(body)
        case .localFunc(let f):
            try m.follow(s)
            guard let sig = m.c.localFuncSig(f.name, paramLabels(f)) else {
                return
            }
            let inner = copy()
            inner.m = try m.localFunction(f, sig)
            inner.collecting = true
            inner.collected = []
            try inner.block(f.body)
            lent[sig.unique] = inner.collected
            if collecting {
                return
            }
            inner.collecting = false
            inner.ended = []
            try inner.block(f.body)
        case .breakStmt, .continueStmt:
            ended = nil
        case .returnStmt(let e):
            if let x = e {
                try expr(x, false, m.ret)
            }
            ended = nil
        case .throwStmt(let e):
            try expr(e, false)
            ended = nil
        case .expr(let e):
            try expr(e, false)
            if m.c.never.stmtReturns(s) {
                ended = nil
            }
        }
    }

    // The variable `name` holds a new value.
    func bind(_ name: String, _ view: SpanView?) {
        views[name] = view
        release(name)
        ended = ended?.filter { $0 != name }
    }

    // What the span `e` views, if that is (part of) a variable.
    func spanView(_ e: Expr) -> SpanView? {
        guard let mutable = spanType(m.typeOf(e)) else {
            return nil
        }
        switch e.kind {
        case .name(let n):
            return views[unique(n)]
        case .paren(let x), .consume(let x):
            return spanView(x)
        case .member(let b, _):
            return viewFrom(b, mutable)
        case .call(.method(let b, _), _):
            return viewFrom(b, mutable)
        default:
            return nil
        }
    }

    // What a span made from `b` views. A part of a `Span`, which is a copy,
    // views what that does, and that of a `MutableSpan` borrows it.
    func viewFrom(_ b: Expr, _ mutable: Bool) -> SpanView? {
        if spanType(m.typeOf(b)) != false, let p = path(b) {
            return SpanView(of: p.0, mutable: mutable)
        }
        guard let v = spanView(b) else {
            return nil
        }
        return SpanView(of: v.of, mutable: mutable)
    }

    // ---- expressions ----

    func expr(_ e: Expr, _ write: Bool, _ want: Ty? = nil) throws {
        do {
            try walkExpr(e, write, want)
        } catch let error as CheckError {
            throw error.within(expr: e)
        }
    }

    func walkExpr(_ e: Expr, _ write: Bool, _ want: Ty?) throws {
        if !collecting {
            try closures(e, want)
        }
        if ended == nil && !collecting || views.isEmpty {
            return
        }
        var used: [SpanUse] = []
        try uses(e, write, want, &used)
        if collecting {
            collected += used
            return
        }
        var now = ended ?? []
        for u in used {
            var name = u.path[0]
            while let v = views[name] {
                if now.contains(name) {
                    let array = sourceName(v.of[0])
                    let u = endedAt[name]!
                    throw CheckError(message: "overlapping accesses to '\(array)'", at: u.at, end: u.end)
                        .noted(
                        "'\(sourceName(name))' is a span of '\(array)' and is used after '\(array)' is \(v.mutable ? "used" : "changed") here"
                    )
                }
                name = v.of[0]
            }
            for (n, v) in views where (v.mutable || u.write) && overlaps(v.of, u.path) {
                if held.contains(n) {
                    let array = sourceName(v.of[0])
                    throw CheckError(message: "overlapping accesses to '\(array)'", at: u.at, end: u.end)
                        .noted(
                        "'\(sourceName(n))' is a span of '\(array)' that a closure captures, so it lasts until the end of its scope"
                    )
                }
                if !now.contains(n) {
                    now.append(n)
                    endedAt[n] = u
                }
            }
        }
        ended = now
    }

    // A closure captures these variables.
    func hold(_ names: [String]) {
        for n in names where views[unique(n)] != nil {
            held.append(unique(n))
        }
    }

    // The bodies of the closures in `e`, which run apart from it.
    func closures(_ e: Expr, _ want: Ty?) throws {
        switch e.kind {
        case .name(let n):
            if m.key(n) == nil || m.c.isLocalFunction(n), let sig = m.c.localFuncs(n).first {
                hold(sig.captures.map { $0.name })
            }
        case .closure(let cl):
            hold(m.captures(cl.body, cl.captureNames + cl.params.map { $0.name }))
            guard let inner = m.enter(cl, m.typeOf(e, want), false) else {
                return
            }
            let walk = copy()
            walk.m = inner
            walk.ended = []
            try walk.block(cl.body)
        case .call(let callee, let args):
            _ = m.typeOf(e, want)
            let record = m.c.lastCall
            switch callee {
            case .method(let r, _), .value(let r):
                try closures(r, nil)
            default:
                break
            }
            for (a, t) in m.arguments(args, record) {
                try closures(a, t)
            }
        default:
            for x in children(e) {
                try closures(x, nil)
            }
        }
    }

    // `span.bytes` and `span.mutableBytes`, which are calls.
    func isBytes(_ e: Expr) -> Bool {
        if case .member(let b, let f) = e.kind, f == "bytes" || f == "mutableBytes" {
            return m.c.typeNamed(b) == nil && spanType(m.typeOf(b)) != nil
        }
        return false
    }

    // The variable and stored properties that `e` is, and whether that is
    // the way to only a part of them.
    func path(_ e: Expr) -> ([String], Bool)? {
        switch e.kind {
        case .name(let n):
            if m.key(n) == nil, case .selfField = m.c.lookup(n) {
                return path(.member(.selfRef, n))
            }
            return ([unique(n)], false)
        case .selfRef:
            return (["self"], false)
        case .paren(let x):
            return path(x)
        case .member(let b, let f):
            if m.c.typeNamed(b) != nil || isBytes(e) {
                return nil
            }
            guard let bt = m.typeOf(b) else {
                return nil
            }
            switch bt {
            case .pointer:
                return nil
            case .named(let n):
                if m.c.structs[n]!.isClass || m.c.getterNamed(n, f, on: b) != nil {
                    return nil
                }
                return step(b, f)
            default:
                return step(b, "")
            }
        case .field(let b, let i):
            return step(b, String(i))
        case .subscriptExpr(let b, _):
            guard let bt = m.typeOf(b) else {
                return nil
            }
            switch bt {
            case .pointer, .named:
                return nil
            default:
                return step(b, "")
            }
        case .subscriptDefault(let b, _, _), .force(let b), .bind(let b), .optional(let b):
            return step(b, "")
        default:
            return nil
        }
    }

    // The path of `b`, then `name` (some part of it when empty).
    func step(_ b: Expr, _ name: String) -> ([String], Bool)? {
        guard let found = path(b) else {
            return nil
        }
        let (p, end) = found
        return end || name.isEmpty ? (p, true) : (p + [name], false)
    }

    // What `e` uses, in the order it runs.
    func uses(_ e: Expr, _ write: Bool, _ want: Ty?, _ out: inout [SpanUse]) throws {
        if case .member(let b, "mutableSpan") = e.kind, spanType(m.typeOf(e)) == true {
            try uses(b, true, nil, &out)
            return
        }
        if isBytes(e) {
            for b in children(e) {
                try uses(b, false, nil, &out)
            }
            return
        }
        if let p = path(e) {
            var place = e
            while case .paren(let inner) = place.kind {
                place = inner
            }
            out.append(SpanUse(path: p.0, write: write, at: place.at, end: place.end))
            var inner: [Expr] = []
            collectIndexes(e, &inner)
            for x in inner {
                try uses(x, false, nil, &out)
            }
            return
        }
        switch e.kind {
        case .inOut(let x):
            try uses(x, true, nil, &out)
        case .closure(let cl):
            guard let inner = m.enter(cl, m.typeOf(e, want), true) else {
                return
            }
            let walk = copy()
            walk.m = inner
            walk.collecting = true
            walk.collected = []
            try walk.block(cl.body)
            out += walk.collected
        case .call(let callee, let args):
            _ = m.typeOf(e, want)
            let record = m.c.lastCall
            if let r = record {
                for u in lent[r.unique] ?? [] {
                    out.append(SpanUse(path: u.path, write: u.write, at: e.at, end: e.end))
                }
                if r.onSelf {
                    out.append(SpanUse(path: ["self"], write: r.changesSelf, at: e.at, end: noPlace))
                }
            }
            for (a, t) in m.arguments(args, record) {
                try uses(a, false, t, &out)
            }
            switch callee {
            case .method(let r, let name):
                if m.c.typeNamed(r) == nil {
                    var changes = record?.changesSelf == true
                    if let t = m.typeOf(r), arrayElem(t) != nil || same(t, .string) {
                        changes = mutatingMethods.contains(name)
                    } else if let t = m.typeOf(r), case .dict = t {
                        changes = mutatingMethods.contains(name)
                    }
                    try uses(r, changes, nil, &out)
                }
            case .value(let f):
                try uses(f, false, nil, &out)
            case .name(let n):
                if m.c.isVariable(n) && record?.onSelf != true {
                    try uses(.name(n), false, nil, &out)
                }
            case .type, .implicit:
                break
            }
        case .member(let b, _) where m.c.typeNamed(b) != nil:
            break
        case .subscriptExpr(let b, let i):
            try uses(i, false, nil, &out)
            try uses(b, write, nil, &out)
        default:
            for x in children(e) {
                try uses(x, false, nil, &out)
            }
        }
    }
}

// The subscripts on the way to the place `e`.
func collectIndexes(_ e: Expr, _ out: inout [Expr]) {
    switch e.kind {
    case .subscriptExpr(let b, let i):
        collectIndexes(b, &out)
        out.append(i)
    case .subscriptDefault(let b, let i, let d):
        collectIndexes(b, &out)
        out += [i, d]
    default:
        for x in children(e) {
            collectIndexes(x, &out)
        }
    }
}

// Whether evaluating `e` may call a function.
func hasCall(_ e: Expr) -> Bool {
    switch e.kind {
    case .call, .closure:
        return true
    default:
        return children(e).contains(where: hasCall)
    }
}

// The direct subexpressions of `e` (not of closures, and not a call's
// callee name).
func children(_ e: Expr) -> [Expr] {
    switch e.kind {
    case .str(let pieces):
        var out: [Expr] = []
        for p in pieces {
            if case .interp(let x) = p {
                out.append(x)
            }
        }
        return out
    case .unary(_, let a), .member(let a, _), .field(let a, _), .tryExpr(_, let a), .awaitExpr(let a), .asyncLet(let a), .force(let a),
            .bind(let a), .optional(let a), .paren(let a), .inOut(let a), .cast(let a, _, _), .consume(let a):
        return [a]
    case .binary(_, let a, let b), .coalesce(let a, let b), .subscriptExpr(let a, let b):
        return [a, b]
    case .ternary(let a, let b, let x), .subscriptDefault(let a, let b, let x):
        return [a, b, x]
    case .tuple(_, let es), .array(let es):
        return es
    case .dict(let ks, let vs):
        return ks + vs
    case .call(let callee, let args):
        var out: [Expr] = []
        switch callee {
        case .method(let r, _):
            out.append(r)
        case .value(let v):
            out.append(v)
        default:
            break
        }
        for a in args {
            out.append(a.value)
        }
        return out
    default:
        return []
    }
}

// The variables `stmts` refer to, in order, skipping `outer` ones and
// those declared on the way, each with the properties and elements used.
func collectPlaces(_ stmts: [Stmt], _ outer: [String], _ out: inout [Expr]) {
    var bound = outer
    for st in stmts {
        var exprs: [Expr] = []
        var blocks: [[Stmt]] = []
        switch st.kind {
        case .varDecl(_, _, _, let initial):
            if let x = initial {
                exprs.append(x)
            }
        case .tupleDecl(_, _, let x), .expr(let x), .throwStmt(let x):
            exprs.append(x)
        case .assign(let a, _, let b):
            exprs += [a, b]
        case .ifStmt(let cs, let then, let els):
            for cd in cs {
                switch cd {
                case .expr(let x), .bind(_, _, let x, _), .match(_, let x):
                    exprs.append(x)
                }
            }
            blocks.append(then)
            if let e = els {
                blocks.append(e)
            }
        case .guardStmt(let cs, let els), .whileStmt(let cs, let els):
            for cd in cs {
                switch cd {
                case .expr(let x), .bind(_, _, let x, _), .match(_, let x):
                    exprs.append(x)
                }
            }
            blocks.append(els)
        case .switchStmt(let x, let cases):
            exprs.append(x)
            for cs in cases {
                blocks.append(cs.body)
            }
        case .repeatWhile(let b, let x):
            blocks.append(b)
            exprs.append(x)
        case .forRange(_, let lo, let hi, _, let b):
            exprs += [lo, hi]
            blocks.append(b)
        case .forEach(_, _, let x, let b):
            exprs.append(x)
            blocks.append(b)
        case .returnStmt(let x):
            if let v = x {
                exprs.append(v)
            }
        case .block(let b), .deferStmt(let b):
            blocks.append(b)
        case .doCatch(let b, let catches):
            blocks.append(b)
            for cl in catches {
                blocks.append(cl.body)
            }
        case .labeled(_, let body):
            blocks.append([body])
        case .localFunc(let f):
            var inner = bound + [f.name]
            for p in f.params {
                inner.append(p.name)
            }
            collectPlaces(f.body, inner, &out)
        default:
            break
        }
        for x in exprs {
            collectExprPlaces(x, bound, &out)
        }
        switch st.kind {
        case .varDecl(_, let n, _, _):
            bound.append(n)
        case .tupleDecl(_, let ns, _):
            bound += ns
        case .localFunc(let f):
            bound.append(f.name)
        default:
            break
        }
        for b in blocks {
            collectPlaces(b, bound, &out)
        }
    }
}

func collectExprPlaces(_ e: Expr, _ bound: [String], _ out: inout [Expr]) {
    switch e.kind {
    case .name(let n):
        if !bound.contains(n) {
            out.append(e)
        }
    case .selfRef:
        out.append(e)
    case .member, .subscriptExpr, .subscriptDefault:
        if let root = placeRoot(e) {
            if !bound.contains(root) {
                out.append(e)
            }
            collectIndexPlaces(e, bound, &out)
        } else {
            for x in children(e) {
                collectExprPlaces(x, bound, &out)
            }
        }
    case .call(.name(let n), let args):
        collectExprPlaces(.name(n), bound, &out)
        for a in args {
            collectExprPlaces(a.value, bound, &out)
        }
    case .closure(let cl):
        var inner = bound
        for p in cl.params {
            inner.append(p.name)
        }
        collectPlaces(cl.body, inner, &out)
    default:
        for x in children(e) {
            collectExprPlaces(x, bound, &out)
        }
    }
}

// The variable that the place `e` is part of.
func placeRoot(_ e: Expr) -> String? {
    switch e.kind {
    case .name(let n):
        return n
    case .selfRef:
        return "self"
    case .paren(let b), .member(let b, _), .subscriptExpr(let b, _), .subscriptDefault(let b, _, _):
        return placeRoot(b)
    default:
        return nil
    }
}

// The variables that the subscripts of the place `e` refer to.
func collectIndexPlaces(_ e: Expr, _ bound: [String], _ out: inout [Expr]) {
    switch e.kind {
    case .paren(let b), .member(let b, _):
        collectIndexPlaces(b, bound, &out)
    case .subscriptExpr(let b, let i):
        collectIndexPlaces(b, bound, &out)
        collectExprPlaces(i, bound, &out)
    case .subscriptDefault(let b, let i, let d):
        collectIndexPlaces(b, bound, &out)
        collectExprPlaces(i, bound, &out)
        collectExprPlaces(d, bound, &out)
    default:
        break
    }
}

// The names of the variables `stmts` refer to, in order, skipping `bound`
// ones.
func collectNames(_ stmts: [Stmt], _ bound: [String], _ out: inout [String]) {
    var places: [Expr] = []
    collectPlaces(stmts, bound, &places)
    for e in places {
        if let n = placeRoot(e), !out.contains(n) {
            out.append(n)
        }
    }
}

// The files of a module as one. As in Swift, only the file named
// `main.swift` may hold top-level code; a global elsewhere is initialized
// lazily, like a static stored property (of the hidden enum `__tsGlobals`).
func moduleFile(_ names: [String], _ files: [File]) throws -> File {
    if files.count == 1 {
        return files[0]
    }
    var main = -1
    for k in 0..<names.count where main < 0 {
        let parts = names[k].split(separator: "/")
        if parts.last == "main.swift" {
            main = k
        }
    }
    var mainGlobals: [String] = []
    if main >= 0 {
        for item in files[main].items {
            if case .statement(let st) = item, case .varDecl(_, let n, _, _) = st.kind {
                mainGlobals.append(n)
            }
        }
    }
    var items: [Item] = []
    var imports: [String] = []
    var tests: [TestDecl] = []
    var exposes: [String] = []
    var exposed: [String] = []
    var exposedAt: [Int] = []
    var cdecls: [CDecl] = []
    var unsafeSpans: [(Int, Int)] = []
    var unsafeFunctions: [Int] = []
    var unchecked: [String] = []
    var finals: [String] = []
    var codable = false
    var collections = false
    var more = false
    var moreCollections = false
    var buffers = false
    var spans = false
    var dates = false
    var decimals = false
    var urls = false
    var regex = false
    var mirrors = false
    var keyPaths = false
    var extras: [String] = []
    var dispatch = false
    var threads = false
    var asyncSequences = false
    var taskLocals = false
    var sendable: [String: Bool] = [:]
    var statics: [StaticDecl] = []
    var computed: [FuncDecl] = []
    var access: [Int: AccessMark] = [:]
    var bodies: [BodyMark] = []
    var required: [Int] = []
    var convenience: [Int] = []
    var mains: [Int] = []
    for k in 0..<files.count {
        for (at, mark) in files[k].access {
            access[at] = mark
        }
        bodies += files[k].bodies
        imports += files[k].imports
        codable = codable || files[k].codable
        collections = collections || files[k].collections
        more = more || files[k].more
        moreCollections = moreCollections || files[k].moreCollections
        buffers = buffers || files[k].buffers
        spans = spans || files[k].spans
        dates = dates || files[k].dates
        decimals = decimals || files[k].decimals
        urls = urls || files[k].urls
        regex = regex || files[k].regex
        mirrors = mirrors || files[k].mirrors
        keyPaths = keyPaths || files[k].keyPaths
        extras += files[k].extras.filter { !extras.contains($0) }
        dispatch = dispatch || files[k].dispatch
        threads = threads || files[k].threads
        asyncSequences = asyncSequences || files[k].asyncSequences
        taskLocals = taskLocals || files[k].taskLocals
        for (n, _) in files[k].sendableNames {
            sendable[n] = true
        }
        exposes += files[k].exposes
        exposed += files[k].exposed
        exposedAt += files[k].exposedAt
        cdecls += files[k].cdecls
        unsafeSpans += files[k].unsafeSpans
        unsafeFunctions += files[k].unsafeFunctions
        unchecked += files[k].uncheckedSendable
        finals += files[k].finalClasses
        required += files[k].requiredInits
        convenience += files[k].convenienceInits
        mains += files[k].mains
        tests += files[k].tests
        for item in files[k].items {
            if case .enumDecl(let d) = item, d.name == globalsEnum {
                computed += d.body.methods
                continue
            }
            guard case .statement(let st) = item, k != main else {
                items.append(item)
                continue
            }
            switch st.kind {
            case .varDecl(let mutable, let n, let ty, let value):
                guard let v = value else {
                    throw CheckError(message: "global variables outside 'main.swift' need an initial value", at: st.at, end: st.end)
                }
                var clash = mainGlobals.contains(n)
                for x in statics where x.name == n {
                    clash = true
                }
                if clash {
                    throw CheckError(message: "invalid redeclaration of '\(n)'", at: st.namesAt[0])
                }
                statics.append(StaticDecl(mutable: mutable, name: n, type: ty, value: v, nameAt: st.namesAt[0]))
            case .tupleDecl:
                throw CheckError(
                    message: "tuple destructuring of global variables outside 'main.swift' is not supported yet", at: st.at, end: st.end)
            default:
                if main < 0 {
                    throw CheckError(
                        message: "top-level code in a module of several files must be in 'main.swift'", at: st.at, end: st.end)
                }
                throw CheckError(message: "expressions are not allowed at the top level", at: st.at, end: st.end)
            }
        }
    }
    if !statics.isEmpty || !computed.isEmpty {
        var body = TypeBody()
        body.statics = statics
        body.methods = computed
        items.append(
                .enumDecl(
                EnumDecl(
                    name: globalsEnum, generics: [], rawType: nil, conforms: [], body: body,
                    nameAt: computed.isEmpty ? statics[0].nameAt : computed[0].nameAt)))
    }
    return File(
        items: items, imports: imports, tests: tests, exposes: exposes, exposed: exposed, exposedAt: exposedAt,
        cdecls: cdecls, uncheckedSendable: unchecked, finalClasses: finals, requiredInits: required, convenienceInits: convenience, mains: mains, codable: codable, saysAsAny: files.contains { $0.saysAsAny }, collections: collections, more: more, moreCollections: moreCollections, buffers: buffers, spans: spans, dates: dates, decimals: decimals, urls: urls, regex: regex, mirrors: mirrors, keyPaths: keyPaths, extras: extras, dispatch: dispatch, threads: threads, asyncSequences: asyncSequences, taskLocals: taskLocals, sendableNames: sendable, access: access,
        bodies: bodies, unsafeSpans: unsafeSpans, unsafeFunctions: unsafeFunctions, localTypes: files[0].localTypes, unavailable: files[0].unavailable, any: files[0].any, sources: files[0].sources, overloads: files[0].overloads)
}

// How many characters to insert, remove or replace to turn `a` into `b`.
func editDistance(_ a: String, _ b: String) -> Int {
    let to = Array(b)
    var row = Array(0...to.count)
    var i = 0
    for x in a {
        var before = row[0]
        i += 1
        row[0] = i
        for j in 0..<to.count {
            let above = row[j + 1]
            row[j + 1] = min(before + (x == to[j] ? 0 : 1), row[j] + 1, above + 1)
            before = above
        }
    }
    return row[to.count]
}

// Adds the library's declarations. Its computed global variables join those
// of the program.
func addLibrary(_ library: [Item], _ items: inout [Item]) {
    var globals: Int? = nil
    for (k, item) in items.enumerated() {
        if case .enumDecl(let d) = item, d.name == globalsEnum {
            globals = k
        }
    }
    for item in library {
        guard case .enumDecl(let more) = item, more.name == globalsEnum else {
            items.append(item)
            continue
        }
        guard let k = globals, case .enumDecl(var all) = items[k] else {
            globals = items.count
            items.append(item)
            continue
        }
        for m in more.body.methods where !all.body.methods.contains(where: { $0.name == m.name }) {
            all.body.methods.append(m)
        }
        items[k] = .enumDecl(all)
    }
}
