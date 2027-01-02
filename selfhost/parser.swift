// The tinyswift expression parser, ported from src/parser.rs to tinyswift
// itself: step 2 of the self-hosting study (see README.md here). It turns
// the ported lexer's tokens into an AST, and prints it as an
// S-expression that `tests/selfhost.rs` compares with the Rust parser's.
// Closures, casts and generic type expressions are not ported yet; they
// make the parser give up on an expression ("skip").

indirect enum ExprKind {
    case int(Int)
    // An integer literal above `Int.max`, in decimal.
    case bigInt(String)
    // A floating-point literal, in decimal.
    case float(String)
    case str([Piece])
    case bool(Bool)
    case null
    case selfRef
    case name(String)
    case call(Callee, [Arg])
    case member(Expr, String)
    case field(Expr, Int)
    case implicitMember(String)
    case unary(String, Expr)
    case inOut(Expr)
    case binary(String, Expr, Expr)
    case coalesce(Expr, Expr)
    case ternary(Expr, Expr, Expr)
    case tryExpr(String, Expr)
    case awaitExpr(Expr)
    // The value of an `async let`, which a task works out.
    case asyncLet(Expr)
    case consume(Expr)
    case force(Expr)
    case bind(Expr)
    case optional(Expr)
    case subscriptExpr(Expr, Expr)
    case subscriptDefault(Expr, Expr, Expr)
    case array([Expr])
    case dict([Expr], [Expr])
    case paren(Expr)
    case tuple([String], [Expr])
    case cast(Expr, String, TypeRef)
    case typeExpr(TypeRef)
    case closure(Closure)
    // A value the type checker has already checked: the index of its type
    // in `Checker.checkedTypes`. (Never made by the parser.)
    case checked(Int)
}

// An expression. `Expr.name("x")` makes one without a position.
struct Expr {
    let kind: ExprKind
    // Where it starts in the source.
    var at = noPlace
    // Where the name of a member, or of the function called, starts (the
    // operator in `a && b` and the like).
    var nameAt = noPlace
    // Where it ends.
    var end = noPlace

    // From `place` to `end`, with its name at `name`, unless it has
    // positions already.
    func placed(_ place: Int, _ name: Int = noPlace, end: Int) -> Expr {
        var x = self
        if x.at == noPlace {
            x.at = place
            x.end = end
        }
        if x.nameAt == noPlace {
            x.nameAt = name
        }
        return x
    }

    // Where `e` is, unless it has positions already.
    func placed(like e: Expr) -> Expr {
        return placed(e.at, e.nameAt, end: e.end)
    }

    static func int(_ a: Int) -> Expr {
        return Expr(kind: .int(a))
    }

    static func bigInt(_ a: String) -> Expr {
        return Expr(kind: .bigInt(a))
    }

    static func float(_ a: String) -> Expr {
        return Expr(kind: .float(a))
    }

    static func str(_ a: [Piece]) -> Expr {
        return Expr(kind: .str(a))
    }

    static func bool(_ a: Bool) -> Expr {
        return Expr(kind: .bool(a))
    }

    static var null: Expr {
        return Expr(kind: .null)
    }

    static var selfRef: Expr {
        return Expr(kind: .selfRef)
    }

    static func name(_ a: String) -> Expr {
        return Expr(kind: .name(a))
    }

    static func call(_ a: Callee, _ b: [Arg]) -> Expr {
        return Expr(kind: .call(a, b))
    }

    static func member(_ a: Expr, _ b: String) -> Expr {
        return Expr(kind: .member(a, b))
    }

    static func field(_ a: Expr, _ b: Int) -> Expr {
        return Expr(kind: .field(a, b))
    }

    static func implicitMember(_ a: String) -> Expr {
        return Expr(kind: .implicitMember(a))
    }

    static func unary(_ a: String, _ b: Expr) -> Expr {
        return Expr(kind: .unary(a, b))
    }

    static func inOut(_ a: Expr) -> Expr {
        return Expr(kind: .inOut(a))
    }

    static func binary(_ a: String, _ b: Expr, _ c: Expr) -> Expr {
        return Expr(kind: .binary(a, b, c))
    }

    static func coalesce(_ a: Expr, _ b: Expr) -> Expr {
        return Expr(kind: .coalesce(a, b))
    }

    static func ternary(_ a: Expr, _ b: Expr, _ c: Expr) -> Expr {
        return Expr(kind: .ternary(a, b, c))
    }

    static func tryExpr(_ a: String, _ b: Expr) -> Expr {
        return Expr(kind: .tryExpr(a, b))
    }

    static func awaitExpr(_ a: Expr) -> Expr {
        return Expr(kind: .awaitExpr(a))
    }

    static func asyncLet(_ a: Expr) -> Expr {
        return Expr(kind: .asyncLet(a))
    }

    static func consume(_ a: Expr) -> Expr {
        return Expr(kind: .consume(a))
    }

    static func force(_ a: Expr) -> Expr {
        return Expr(kind: .force(a))
    }

    static func bind(_ a: Expr) -> Expr {
        return Expr(kind: .bind(a))
    }

    static func optional(_ a: Expr) -> Expr {
        return Expr(kind: .optional(a))
    }

    static func subscriptExpr(_ a: Expr, _ b: Expr) -> Expr {
        return Expr(kind: .subscriptExpr(a, b))
    }

    static func subscriptDefault(_ a: Expr, _ b: Expr, _ c: Expr) -> Expr {
        return Expr(kind: .subscriptDefault(a, b, c))
    }

    static func array(_ a: [Expr]) -> Expr {
        return Expr(kind: .array(a))
    }

    static func dict(_ a: [Expr], _ b: [Expr]) -> Expr {
        return Expr(kind: .dict(a, b))
    }

    static func paren(_ a: Expr) -> Expr {
        return Expr(kind: .paren(a))
    }

    static func tuple(_ a: [String], _ b: [Expr]) -> Expr {
        return Expr(kind: .tuple(a, b))
    }

    static func cast(_ a: Expr, _ b: String, _ c: TypeRef) -> Expr {
        return Expr(kind: .cast(a, b, c))
    }

    static func typeExpr(_ a: TypeRef) -> Expr {
        return Expr(kind: .typeExpr(a))
    }

    static func closure(_ a: Closure) -> Expr {
        return Expr(kind: .closure(a))
    }

    static func checked(_ a: Int) -> Expr {
        return Expr(kind: .checked(a))
    }
}

// Whether `name` is written like a type (`Box`, or the library's `__Box`).
func startsUppercase(_ name: String) -> Bool {
    for c in name where c != "_" {
        return c.isUppercase
    }
    return false
}

struct Closure {
    var params: [Param]
    var implicitParams: Bool
    var ret: TypeRef?
    var body: [Stmt]
    // How many parameters its body uses, by the highest of `$0`, `$1`, ...
    var usedParams = 0
    // The body of `Task { ... }` (set by the type checker).
    var isTask = false
    // Marked `@MainActor`.
    var mainActor = false
    // Written `throws`.
    var throws = false
    // The `E` of `{ () throws(E) in ... }`.
    var error: TypeRef? = nil
    // Written `async`.
    var isAsync = false
    // Written after the call's parentheses: `f(x) { ... }`.
    var trailing = false
    // The argument of an `@autoclosure` parameter.
    var delays = false
    // `[x, y = e]`: values copied when the closure is made.
    var captureNames: [String] = []
    var captureValues: [Expr] = []
    // Its closing brace.
    var endAt = noPlace
}

// What a key path is a call of (see keypaths.swift).
let keyPathName = "__tsKeyPath"

// The closure that an `@autoclosure` parameter gets for `value`.
func delayed(_ value: Expr) -> Expr {
    let body = Stmt(kind: .expr(value), at: value.at, end: value.end)
    var closure = Closure(params: [], implicitParams: true, ret: nil, body: [body])
    closure.delays = true
    return Expr.closure(closure).placed(like: value)
}

// The operators that make a statement an assignment.
let assignmentMarks = [
    "=", "+=", "-=", "*=", "/=", "%=", "&<<=", "&>>=", "<<=", ">>=", "&+=", "&-=", "&*=", "&=", "|=", "^=",
]
// The hidden stored property of a type whose `deinit` must not always run
// (selfhost/initializers.swift).
let discardedFlag = "$discarded"

// Whether the hidden stored property `name` says that there is no value yet
// (or that `discard self` ended it).
func isFlag(_ name: String) -> Bool {
    return name.hasPrefix(discardedFlag)
}

// Adds the flag `name` to a type.
func addFlag(_ body: inout TypeBody, _ name: String, _ at: Int) {
    body.fields.append(
        Field(mutable: true, ownership: "", name: name, type: .name("Bool"), defaultValue: .bool(false), at: at))
}

// Makes the `deinit` of a type do nothing if the flag `name` is set.
func heedFlag(_ body: inout TypeBody, _ name: String) {
    for i in 0..<body.methods.count where body.methods[i].kind == "deinit" {
        let old = body.methods[i]
        let flag = Expr.unary("!", .member(.selfRef, name)).placed(old.at, end: noPlace)
        body.methods[i].body = [Stmt.ifStmt([.expr(flag)], old.body, nil).placed(old.at, end: noPlace)]
        return
    }
}

func hasDeinit(_ body: TypeBody) -> Bool {
    return body.methods.contains { $0.kind == "deinit" }
}

struct Param {
    let name: String
    let type: TypeRef?
    var at = noPlace
}

indirect enum StmtKind {
    case varDecl(Bool, String, TypeRef?, Expr?)
    case tupleDecl(Bool, [String], Expr)
    case assign(Expr, String, Expr)
    case expr(Expr)
    case ifStmt([Cond], [Stmt], [Stmt]?)
    case guardStmt([Cond], [Stmt])
    case switchStmt(Expr, [SwitchCase])
    case repeatWhile([Stmt], Expr)
    case whileStmt([Cond], [Stmt])
    case forRange(String, Expr, Expr, Bool, [Stmt])
    case forEach([String], Bool, Expr, [Stmt])
    case returnStmt(Expr?)
    case breakStmt(String)
    case continueStmt(String)
    case block([Stmt])
    case deferStmt([Stmt])
    case throwStmt(Expr)
    case doCatch([Stmt], [CatchClause])
    case labeled(String, Stmt)
    case localFunc(FuncDecl)
}

// Throws unless every branch of an `if` or `switch` gives a value, so that it
// can be used as an expression.
// `ends` says where blocks end, by where their last statements start.
func checkBranches(_ s: Stmt, _ ends: [Int: Int] = [:]) throws {
    switch s.kind {
    case .ifStmt(_, let then, let els):
        guard let other = els else {
            throw ParseError(message: "'if' must have an unconditional 'else' to be used as expression", at: s.at, end: s.end)
        }
        try checkBranch(then, "if", s, ends)
        try checkBranch(other, "if", s, ends)
    case .switchStmt(_, let cases):
        for c in cases {
            try checkBranch(c.body, "switch", s, ends)
        }
    default:
        break
    }
}

// The error for an `if` or `switch` (`word`) used as a part of an expression.
func misplacedBranches(_ word: String, _ at: Int, _ end: Int) -> ParseError {
    return ParseError(
        message: "'\(word)' may only be used as expression in return, throw, or as the source of an assignment", at: at,
        end: end)
}

func checkBranch(_ b: [Stmt], _ what: String, _ s: Stmt, _ ends: [Int: Int]) throws {
    let from = foundNames(b)
    if b.count == from + 1 {
        switch b[from].kind {
        case .expr, .throwStmt:
            return
        case .ifStmt, .switchStmt:
            try checkBranches(b[from], ends)
            return
        default:
            break
        }
    }
    guard let last = b.last else {
        throw ParseError(message: "expected expression in branch of '\(what)' expression", at: s.at, end: s.end)
    }
    let end = ends[last.at]
    throw ParseError(
        message:
        "non-expression branch of '\(what)' expression may only end with a 'throw'\(what == "switch" ? " or 'fallthrough'" : "")",
        at: end ?? last.at, end: end == nil ? last.end : noPlace)
}

// The `if` or `switch` `s` (see `checkBranches`), whose branches do with their
// values what `make` says. These statements are where the value is.
func usingBranches(_ s: Stmt, _ make: (Expr) -> Stmt) -> Stmt {
    var kind = s.kind
    switch s.kind {
    case .ifStmt(let conds, let then, let els):
        kind = .ifStmt(conds, usingBranch(then, make), usingBranch(els ?? [], make))
    case .switchStmt(let subject, let cases):
        var new: [SwitchCase] = []
        for c in cases {
            new.append(
                SwitchCase(patterns: c.patterns, guardExpr: c.guardExpr, body: usingBranch(c.body, make), at: c.at, end: c.end))
        }
        kind = .switchStmt(subject, new)
    default:
        break
    }
    return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end)
}

func usingBranch(_ b: [Stmt], _ make: (Expr) -> Stmt) -> [Stmt] {
    var out = b
    guard let last = b.last else {
        return b
    }
    switch last.kind {
    case .expr(let e):
        out[b.count - 1] = make(e).placed(e.at, end: e.end)
    case .ifStmt, .switchStmt:
        out[b.count - 1] = usingBranches(last, make)
    default:
        break
    }
    return out
}

// How many statements at the start of `b` only name what a pattern that asks
// for an `any P` has found (see anypatterns.swift).
func foundNames(_ b: [Stmt]) -> Int {
    var n = 0
    while n < b.count, case .varDecl(_, _, _, let value?) = b[n].kind, case .cast(let from, _, _) = value.kind,
        case .name("$c") = from.kind
    {
        n += 1
    }
    return n
}

// The values of the branches of an `if` or `switch` that is all of `body`
// are what the body returns.
func returningBranches(_ body: [Stmt]) -> [Stmt] {
    if body.count == 1 {
        switch body[0].kind {
        case .ifStmt, .switchStmt:
            do {
                try checkBranches(body[0])
                return [usingBranches(body[0]) { Stmt.returnStmt($0) }]
            } catch {
                return body
            }
        default:
            break
        }
    }
    return body
}

// A statement.
struct Stmt {
    let kind: StmtKind
    // Where it starts in the source.
    var at = noPlace
    // Where the names a declaration or loop introduces start.
    var namesAt: [Int] = []
    // Where it ends.
    var end = noPlace

    // From `place` to `end`, unless it has a position already.
    func placed(_ place: Int, end: Int) -> Stmt {
        var x = self
        if x.at == noPlace {
            x.at = place
            x.end = end
        }
        return x
    }

    // The `if` or `switch` whose branches give the variable declared here its
    // value, in the statement after this one.
    var branches: [Stmt] = []

    func placed(like s: Stmt) -> Stmt {
        return placed(s.at, end: s.end)
    }

    static func varDecl(_ a: Bool, _ b: String, _ c: TypeRef?, _ d: Expr?) -> Stmt {
        return Stmt(kind: .varDecl(a, b, c, d))
    }

    static func tupleDecl(_ a: Bool, _ b: [String], _ c: Expr) -> Stmt {
        return Stmt(kind: .tupleDecl(a, b, c))
    }

    static func assign(_ a: Expr, _ b: String, _ c: Expr) -> Stmt {
        return Stmt(kind: .assign(a, b, c))
    }

    static func expr(_ a: Expr) -> Stmt {
        return Stmt(kind: .expr(a))
    }

    static func ifStmt(_ a: [Cond], _ b: [Stmt], _ c: [Stmt]?) -> Stmt {
        return Stmt(kind: .ifStmt(a, b, c))
    }

    static func guardStmt(_ a: [Cond], _ b: [Stmt]) -> Stmt {
        return Stmt(kind: .guardStmt(a, b))
    }

    static func switchStmt(_ a: Expr, _ b: [SwitchCase]) -> Stmt {
        return Stmt(kind: .switchStmt(a, b))
    }

    static func repeatWhile(_ a: [Stmt], _ b: Expr) -> Stmt {
        return Stmt(kind: .repeatWhile(a, b))
    }

    static func whileStmt(_ a: [Cond], _ b: [Stmt]) -> Stmt {
        return Stmt(kind: .whileStmt(a, b))
    }

    static func forRange(_ a: String, _ b: Expr, _ c: Expr, _ d: Bool, _ e: [Stmt]) -> Stmt {
        return Stmt(kind: .forRange(a, b, c, d, e))
    }

    static func forEach(_ a: [String], _ b: Bool, _ c: Expr, _ d: [Stmt]) -> Stmt {
        return Stmt(kind: .forEach(a, b, c, d))
    }

    static func returnStmt(_ a: Expr?) -> Stmt {
        return Stmt(kind: .returnStmt(a))
    }

    static func breakStmt(_ a: String) -> Stmt {
        return Stmt(kind: .breakStmt(a))
    }

    static func continueStmt(_ a: String) -> Stmt {
        return Stmt(kind: .continueStmt(a))
    }

    static func block(_ a: [Stmt]) -> Stmt {
        return Stmt(kind: .block(a))
    }

    static func deferStmt(_ a: [Stmt]) -> Stmt {
        return Stmt(kind: .deferStmt(a))
    }

    static func throwStmt(_ a: Expr) -> Stmt {
        return Stmt(kind: .throwStmt(a))
    }

    static func doCatch(_ a: [Stmt], _ b: [CatchClause]) -> Stmt {
        return Stmt(kind: .doCatch(a, b))
    }

    static func labeled(_ a: String, _ b: Stmt) -> Stmt {
        return Stmt(kind: .labeled(a, b))
    }

    static func localFunc(_ a: FuncDecl) -> Stmt {
        return Stmt(kind: .localFunc(a))
    }
}

// `case pattern = value`; for `case let s as any P = value`, the condition
// `let s = value as? any P`.
func asked(_ pattern: Pattern, _ value: Expr) -> Cond {
    if case .cast(let inner, let type) = pattern.kind, isAskedFor(type) {
        switch inner.kind {
        case .wildcard:
            return .expr(Expr.cast(value, "is", type).placed(value.at, end: value.end))
        case .bind(let mutable, let name):
            return .bind(mutable, name, Expr.cast(value, "as?", type).placed(value.at, end: value.end), inner.at)
        default:
            break
        }
    }
    return .match(pattern, value)
}

// Whether `asked` changes a pattern for the type `t`.
func isAskedFor(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .existential(let all):
        return !all.isEmpty
    // (An `Any` that holds a `[Int]` matches `[Any]`, too.)
    case .array, .dict:
        return true
    default:
        return false
    }
}

// Types that only the programs that name one get (see more.swift).
let moreNames = [
    "AnyHashable", "TextOutputStream", "MemoryLayout", "Identifiable", "LosslessStringConvertible", "ObjectIdentifier", "isKnownUniquelyReferenced", "AnyIterator", "AnySequence", "IteratorSequence",
    "UnfoldSequence", "UnfoldFirstSequence", "sequence", "numericCast", "withExtendedLifetime",
    "StringInterpolation", "DefaultStringInterpolation", "StringInterpolationProtocol",
    "RandomNumberGenerator", "SystemRandomNumberGenerator", "unsafeBitCast", "Unmanaged", "withoutActuallyEscaping",
    "_isDebugAssertConfiguration", "withCString", "utf16Offset", "@__Weakly", "@__Unownedly", "cString", "validatingCString",
]

// Whether `t` is a literal with `\(x, label: y)` in it.
func interpolatesMore(_ t: Token) -> Bool {
    guard case .str(let parts) = t.tok else {
        return false
    }
    for p in parts {
        if case .interp(let inner) = p {
            if inner.count > 1 && isPunctToken(inner[1], ":") {
                return true
            }
            var depth = 0
            for x in inner {
                if isPunctToken(x, "(") || isPunctToken(x, "[") || isPunctToken(x, "{") {
                    depth += 1
                } else if isPunctToken(x, ")") || isPunctToken(x, "]") || isPunctToken(x, "}") {
                    depth -= 1
                }
                if (depth == 0 && isPunctToken(x, ",")) || interpolatesMore(x) {
                    return true
                }
            }
        }
    }
    return false
}

let moreCollectionNames = ["KeyValuePairs", "ContiguousArray", "CollectionOfOne", "Repeated", "repeatElement", "difference", "CollectionDifference"]
// Foundation's types for dates and for decimal numbers (src/sema/dates.swift,
// decimals.swift).
// What shows the parts of values (`mirror.swift`).
// What `key_paths.swift` and `comparators.swift` declare.
let keyPathNames = [
    "PartialKeyPath", "AnyKeyPath", "KeyPathComparator", "SortDescriptor", "SortComparator", "SortOrder",
    "ComparableComparator",
]
let mirrorNames = ["Mirror", "dump", "CustomReflectable"]
let dateNames = ["TimeZone", "Calendar", "DateComponents", "DateFormatter", "Locale"]
let decimalNames = ["Decimal", "NSNumber", "NSDecimalNumber", "NumberFormatter", "NSDecimalRound"]
// The names that give or make asynchronous sequences.
let asyncSequenceNames = [
    "AsyncStream", "AsyncThrowingStream", "AsyncSequence", "AsyncIteratorProtocol", "withTaskGroup", "withThrowingTaskGroup",
]
// Foundation's URLs (src/sema/urls.swift), and what gives or takes one.
let urlUsers = ["temporaryDirectory", "homeDirectoryForCurrentUser", "executableURL", "Pipe"]
let urlNames = ["URL", "URLComponents", "URLQueryItem"]
// Queues of jobs (src/sema/dispatch.swift).
let dispatchNames = [
    "DispatchQueue", "DispatchGroup", "DispatchSemaphore", "DispatchWorkItem", "DispatchWorkItemFlags",
    "DispatchTime", "DispatchWallTime", "DispatchTimeInterval", "DispatchTimeoutResult", "DispatchQoS",
    "DispatchPredicate", "dispatchMain", "dispatchPrecondition",
]
// Foundation's threads and locks (src/sema/threads.swift).
let threadNames = [
    "Thread", "QualityOfService", "NSLocking", "NSRecursiveLock", "NSCondition", "RunLoop", "Operation",
    "BlockOperation", "OperationQueue", "detachNewThread", "sleep", "usleep",
]
// What gives or names a span; `span` only after a `.`.
let spanNames = [
    "span", "mutableSpan", "utf8Span", "Span", "MutableSpan", "RawSpan", "MutableRawSpan", "UTF8Span", "__tsMutableSpan",
]

// What gives or names a buffer pointer (src/sema/buffers.swift).
let bufferNames = [
    "unsafeUninitializedCapacity",
    "UnsafeBufferPointer", "UnsafeMutableBufferPointer", "UnsafeRawBufferPointer", "UnsafeMutableRawBufferPointer",
    "withUnsafeBufferPointer", "withUnsafeMutableBufferPointer", "withUnsafeBytes", "withUnsafeMutableBytes",
    "withUnsafeTemporaryAllocation", "withUTF8", "withContiguousStorageIfAvailable", "withUnsafePointer",
    "withUnsafeMutablePointer",
]
// `Collection` and the library's protocols that refine it.
let collectionProtocols = [
    "Collection", "BidirectionalCollection", "RandomAccessCollection", "MutableCollection",
    "RangeReplaceableCollection", "StringProtocol",
]

struct FuncDecl {
    // "normal", "static", "init", "getter", "staticGetter", "setter" or
    // "deinit".
    var kind = "normal"
    var isMutating = false
    var isOverride = false
    // Marked `final`, and `class`.
    var isFinal = false
    var ofClass = false
    var consuming = false
    // `nonisolated`: an actor member used without `await`.
    var nonisolated = false
    // Marked `@MainActor`.
    var mainActor = false
    // The C symbol of an `@_extern(c)` function.
    var externC: String? = nil
    var name: String
    var generics: [GenericParam]
    var params: [FuncParam]
    var isAsync: Bool
    var throwing: Bool
    // The error type of `throws(E)`.
    var throwsType: TypeRef?
    var ret: TypeRef?
    var body: [Stmt]
    // Where it starts, where its name does, and its last character.
    var at = noPlace
    var nameAt = noPlace
    var endAt = noPlace
    // Where what declares it ends (for an accessor, its property).
    var end = noPlace
    // What the type arguments of the type it belongs to must meet for the
    // type to have this member: from `extension Box where T: P` or from the
    // member's own `where`.
    var requires: [TypeRequirement] = []
    // The protocol whose extension gives it.
    var given = ""
}

// `T: P & Q`, `T == Int`, `T.Item: P` or `T.Item == Int` in the `where` of
// an extension or a member.
struct TypeRequirement {
    var name: String
    var at = noPlace
    // `Item`, `Item.Element`, or "".
    var member = ""
    var memberAt = noPlace
    var protocols: [String] = []
    var protocolsAt: [Int] = []
    var same: TypeRef? = nil
    // `T: Base<Int>`, an instance of a generic class.
    var base: TypeRef? = nil

    var subject: String {
        return member.isEmpty ? name : "\(name).\(member)"
    }
}

struct GenericParam {
    var name: String
    var constraints: [String]
    var assocReqs: [AssocReq]
    // `T: ~Copyable`.
    var noncopyable = false
    var at = noPlace
    var constraintsAt: [Int] = []
}

// The `Int` is where the member's name starts, which can be one of another
// (`Iterator.Element`), or "": the parameter itself.
enum AssocReq {
    case conforms(String, Int, [String])
    case same(String, Int, TypeRef)
    // `T: Base<Int>`, an instance of a generic class.
    case inherits(String, Int, TypeRef)

    // The same as a requirement on `name`; nil for `P & Q`.
    func on(_ name: String, _ at: Int) -> TypeRequirement? {
        switch self {
        case .conforms:
            return nil
        case .same(let path, let memberAt, let t):
            return TypeRequirement(name: name, at: at, member: path, memberAt: memberAt, same: t)
        case .inherits(let path, let memberAt, let t):
            return TypeRequirement(name: name, at: at, member: path, memberAt: memberAt, base: t)
        }
    }
}

struct FuncParam {
    var label: String?
    var name: String
    var type: TypeRef
    var defaultValue: Expr?
    let isInout: Bool
    let convention: String
    // `@escaping`: a closure argument may outlive the call.
    var escaping = false
    // `xs: T...`, of type `[T]`.
    var variadic = false
    // `@autoclosure`: the argument is an expression that the function
    // evaluates by calling the parameter.
    var autoclosure = false
    // Written with one name, which is its label, too.
    var oneName = false
    var at = noPlace
    var end = noPlace
}

// A top-level declaration or statement.
enum Item {
    case function(FuncDecl)
    // The name, the type, and where the name starts.
    case typeAlias(String, TypeRef, Int)
    case statement(Stmt)
    case typeDecl(TypeDecl)
    case enumDecl(EnumDecl)
    case protocolDecl(ProtocolDecl)
    case extensionDecl(TypeDecl)
}

// A struct, class, actor or extension.
struct TypeDecl {
    // "struct", "class", "actor" or "extension".
    let kind: String
    var name: String
    var generics: [GenericParam]
    var superclass: String?
    // `Int` in `class B: A<Int>`.
    var superclassArgs: [TypeRef] = []
    var conforms: [String]
    let noncopyable: Bool
    var body: TypeBody
    // `extension T: Copyable where P: Copyable`: the parameters it names.
    var copyableWhere: [String]? = nil
    var copyableAt: [Int] = []
    var nameAt = noPlace
    // Where the name of an extension's type ends.
    var nameEnd = noPlace
    var superclassAt = noPlace
    var superclassEnd = noPlace
    var conformsAt: [Int] = []
    // Marked `@MainActor`.
    var mainActor = false
    // `extension Box where T: P`: what the type arguments must meet.
    var requires: [TypeRequirement] = []
    // `extension Box<Int>`, `extension [Int]`: the type arguments, and
    // where they end.
    var arguments: [TypeRef]? = nil
    var argumentsEnd = noPlace
}

struct TypeBody {
    var fields: [Field] = []
    var statics: [StaticDecl] = []
    var methods: [FuncDecl] = []
    var cases: [EnumCase] = []
}

struct Field {
    let mutable: Bool
    let ownership: String
    var name: String
    let type: TypeRef?
    var defaultValue: Expr?
    var at = noPlace
    var end = noPlace
    var nameAt = noPlace
    // Whether it has `willSet` or `didSet`.
    var observed = false
    // Whether it holds a property wrapper.
    var wrapped = false
}

struct StaticDecl {
    let mutable: Bool
    var name: String
    let type: TypeRef?
    let value: Expr
    var nameAt = noPlace
}

struct EnumCase {
    var name: String
    let labels: [String]
    let payload: [TypeRef]
    // The default values of the payload.
    let defaults: [Expr?]
    let raw: Expr?
    var indirect: Bool
    var at = noPlace
}

struct EnumDecl {
    var name: String
    var generics: [GenericParam]
    var rawType: TypeRef?
    var conforms: [String]
    var body: TypeBody
    // `enum E: ~Copyable`.
    var noncopyable = false
    var nameAt = noPlace
    var conformsAt: [Int] = []
    var mainActor = false
}

struct PropReq {
    var name: String
    var type: TypeRef
    let settable: Bool
    let isStatic: Bool
    var at = noPlace
    // `{ get nonmutating set }`
    var setsElsewhere = false
}

struct AssocType {
    var name: String
    let constraints: [String]
    var at = noPlace
    var constraintsAt: [Int] = []
    // `associatedtype Name = Int`
    var standard: TypeRef? = nil
}

struct ProtocolDecl {
    var name: String
    let parents: [String]
    let funcs: [FuncDecl]
    let props: [PropReq]
    let assoc: [AssocType]
    var nameAt = noPlace
    var parentsAt: [Int] = []
    // `protocol P<Name>`: the associated types that `P<Int>` is about.
    var primary: [String] = []
    var primaryAt: [Int] = []
    // The `where` of the protocol and those of its associated types: about
    // `Self` or an associated type (`Item`, `Self.Item`).
    var wheres: [TypeRequirement] = []
}

// A function that `@_cdecl("name")` exports to C.
struct CDecl {
    let name: String
    var function: String
    let at: Int
}

// The names that a program with `Codable` types uses.
let codableNames = [
    "Codable", "CodingKeyRepresentable", "Encodable", "Decodable", "CodingKey", "Encoder", "Decoder", "EncodingError", "DecodingError",
    "JSONEncoder", "JSONDecoder", "CodingKeys",
]

// A whole file.
struct File {
    var items: [Item]
    let imports: [String]
    var tests: [TestDecl]
    // The export names of `@_expose(wasm)` functions.
    var exposes: [String] = []
    // The functions they export.
    var exposed: [String] = []
    var exposedAt: [Int] = []
    var cdecls: [CDecl] = []
    // The types declared `@unchecked Sendable`, and the `final` classes.
    var uncheckedSendable: [String] = []
    var uncheckedAt: [Int] = []
    var finalClasses: [String] = []
    var finalAt: [Int] = []
    // Where the initializers marked `required` are, and `convenience`.
    var requiredInits: [Int] = []
    var convenienceInits: [Int] = []
    // Where `@main` is written.
    var mains: [Int] = []
    // Whether it names one of `codableNames`.
    var codable = false
    // Whether it has an `as Any`: what an `Any` holds may be an optional.
    var saysAsAny = false
    // Whether it names `Collection` or a protocol that refines it.
    var collections = false
    // Whether it needs the library's `more.swift`, `more_collections.swift` and
    // `buffers.swift`.
    var more = false
    var moreCollections = false
    var buffers = false
    // Whether it names a span.
    var spans = false
    // Whether it needs Foundation's `dates.swift` and `decimals.swift`.
    var dates = false
    var decimals = false
    // And `urls.swift`.
    var urls = false
    // Whether it needs `regex.swift`.
    var regex = false
    // Whether it needs `mirror.swift`.
    var mirrors = false
    // Whether it needs `key_paths.swift`.
    var keyPaths = false
    // The parts of the library it needs that `extras.swift` names.
    var extras: [String] = []
    // Whether it names something of Dispatch, or a thread or lock of
    // Foundation.
    var dispatch = false
    var threads = false
    // Whether it needs `async_sequences.swift` and `task_locals.swift`.
    var asyncSequences = false
    var taskLocals = false
    // The properties and cases with `@Sendable` functions in their types.
    var sendableNames: [String: Bool] = [:]
    // The dependencies it imports.
    var moduleImports: [String] = []
    var moduleImportsAt: [Int] = []
    // The access levels of declarations, by where their keywords and their
    // names are, and where the bodies of types and extensions are (without
    // access modifiers, none).
    var access: [Int: AccessMark] = [:]
    var bodies: [BodyMark] = []
    // Where the expressions marked `unsafe` start and end, and where the
    // names of `@unsafe` functions are (see safety.swift).
    var unsafeSpans: [(Int, Int)] = []
    var unsafeFunctions: [Int] = []
    var localTypes: [LocalType] = []
    var unavailable = UnavailableNames()
    // Where the first `Any` is.
    var any = noPlace
    // For the files of a program together: where they start and their
    // modules, and what the names made up for functions of one name in
    // several modules stand for (see modules.swift).
    var sources: SourceFiles? = nil
    var overloads: [String: [Overload]] = [:]
}

// A function that a name made up for several stands for, and how far away
// it is: 0 for the module's own, 1 for an imported one, 2 for the library's.
struct Overload {
    let name: String
    let distance: Int
    // The module that declares it, or "" for the library.
    let module: String
}

// The files of a program, in order: where the text of each starts, and the
// module it belongs to.
final class SourceFiles {
    let starts: [Int]
    let modules: [String]
    // The module being built, and the modules of its dependencies.
    let root: String
    let dependencies: [String]
    // Where each `Module.name`, which is one token, ends, by its start.
    var joinedEnds: [Int: Int] = [:]
    // For `#line` and the like: the names of the files, where all lines
    // start, and the module without dependencies.
    var names: [String] = []
    var lines: [Int] = []
    var mainModule = "main"

    init(starts: [Int], modules: [String], root: String, dependencies: [String]) {
        self.starts = starts
        self.modules = modules
        self.root = root
        self.dependencies = dependencies
    }

    // Files of one module without dependencies.
    init(starts: [Int]) {
        self.starts = starts
        modules = starts.map { _ in "" }
        root = ""
        dependencies = []
    }

    // The index of the file that holds position `at`.
    func fileOf(_ at: Int) -> Int {
        var low = 0
        var high = starts.count
        while high - low > 1 {
            let middle = (low + high) / 2
            if starts[middle] <= at {
                low = middle
            } else {
                high = middle
            }
        }
        return low
    }

    func moduleAt(_ at: Int) -> String {
        return modules[fileOf(at)]
    }

    var hasDependencies: Bool {
        return !dependencies.isEmpty
    }
}

// How far a declaration can be seen, from `private` to `open`.
enum AccessLevel: Int {
    case ownType
    case ownFile
    case ownModule
    case ownPackage
    case everywhere
    case overridable

    var word: String {
        switch self {
        case .ownType:
            return "private"
        case .ownFile:
            return "fileprivate"
        case .ownModule:
            return "internal"
        case .ownPackage:
            return "package"
        case .everywhere:
            return "public"
        case .overridable:
            return "open"
        }
    }

    // Whether this one is seen by less than `other` is.
    func isBelow(_ other: AccessLevel) -> Bool {
        return rawValue < other.rawValue
    }
}

func lower(_ a: AccessLevel, _ b: AccessLevel) -> AccessLevel {
    return a.isBelow(b) ? a : b
}

func higher(_ a: AccessLevel, _ b: AccessLevel) -> AccessLevel {
    return a.isBelow(b) ? b : a
}

// A declaration's access level, no higher than that of the type it is in.
struct AccessMark {
    var level = AccessLevel.ownModule
    // The level for changing it (`private(set)`).
    var set = AccessLevel.ownModule
    // Whether it is written.
    var explicit = false

    // Whether part of its own module cannot use it.
    var isRestricted: Bool {
        return lower(level, set).isBelow(.ownModule)
    }
}

// The body of a type, protocol or extension, from brace to brace, and where
// the type's name starts.
struct BodyMark {
    let name: Int
    let start: Int
    var end: Int
}

func accessLevel(_ word: String) -> AccessLevel? {
    switch word {
    case "private":
        return .ownType
    case "fileprivate":
        return .ownFile
    case "internal":
        return .ownModule
    case "package":
        return .ownPackage
    case "public":
        return .everywhere
    case "open":
        return .overridable
    default:
        return nil
    }
}

func identText(_ t: Token) -> String {
    if case .ident(let n) = t.tok {
        return n
    }
    return ""
}

// `(<)` as the closure that it is, which parameter types say more about.
func bareClosure(_ e: Expr) -> Expr {
    if case .paren(let inner) = e.kind, case .closure = inner.kind {
        return inner
    }
    return e
}

// What makes a `t`: for `Set<_>(...)`, whose type arguments come from the
// value, its name alone.
func calleeOf(_ t: TypeRef) -> Callee {
    func isOpen(_ t: TypeRef) -> Bool {
        if case .name(let n) = t.kind {
            return n == placeholderType
        }
        return false
    }
    switch t.kind {
    case .generic(let n, let args) where args.allSatisfy({ isOpen($0) }):
        return .name(n)
    case .array(let a) where isOpen(a):
        return .name("Array")
    case .dict(let k, let v) where isOpen(k) && isOpen(v):
        return .name("Dictionary")
    default:
        return .type(t)
    }
}

// The type `_`.
let placeholderType = "$_"

let declarationWords = [
    "class", "actor", "protocol", "extension", "typealias", "static", "final", "override", "subscript", "convenience",
    "required", "deinit", "weak", "unowned", "lazy", "nonisolated", "consuming", "borrowing", "nonmutating", "indirect",
]

// Whether a declaration (or another modifier of it) starts at `t`, after a
// modifier on the same line.
func continuesDecl(_ t: Token) -> Bool {
    if t.newlineBefore {
        return false
    }
    switch t.tok {
    case .punct(let p):
        return ["func", "var", "let", "struct", "enum", "init", "mutating"].contains(p)
    case .ident(let n):
        return declarationWords.contains(n) || accessLevel(n) != nil
    default:
        return false
    }
}

// The part of a type's name before the first dot, and the rest with it.
func splitFirstDot(_ name: String) -> (String, String) {
    let chars = Array(name)
    guard let k = chars.firstIndex(of: ".") else {
        return (name, "")
    }
    return (String(chars[..<k]), String(chars[k...]))
}

// Types for type parameters, by name.
typealias Chosen = [(String, TypeRef)]

func chosen(_ map: Chosen, _ name: String) -> TypeRef? {
    for (n, t) in map where n == name {
        return t
    }
    return nil
}

// `T` and `Item` of `T.Item`; `T` and "" of `T`.
func memberPath(_ path: String) -> (String, String) {
    let (first, rest) = splitFirstDot(path)
    return (first, String(rest.dropFirst()))
}

// `t` with the parameters in `map` replaced (`T`, and `T` in `T.Item`).
func replacedNames(_ t: TypeRef, _ map: Chosen) -> TypeRef {
    let kind: TypeRefKind
    switch t.kind {
    case .name(let n):
        let (first, rest) = memberPath(n)
        // (`Self.Item` can be in there itself.)
        if !rest.isEmpty, let to = chosen(map, n) {
            return TypeRef(kind: to.kind, at: t.at, namesAt: to.namesAt, primary: to.primary, end: t.end)
        }
        // (A stand-in is replaced already; two `some P` have the same name
        // in there.)
        guard let to = chosen(map, first), !isMarked(rest) else {
            return t
        }
        if rest.isEmpty {
            kind = to.kind
        } else if case .name(let owner) = to.kind {
            kind = .name("\(owner).\(rest)")
        } else {
            return t
        }
    case .optional(let a):
        kind = .optional(replacedNames(a, map))
    case .array(let a):
        kind = .array(replacedNames(a, map))
    case .member(let a, let m):
        if case .name(let n) = a.kind, let to = chosen(map, n + "." + m) {
            return TypeRef(kind: to.kind, at: t.at, namesAt: to.namesAt, primary: to.primary, end: t.end)
        }
        kind = .member(replacedNames(a, map), m)
    case .dict(let k, let v):
        kind = .dict(replacedNames(k, map), replacedNames(v, map))
    case .tuple(let labels, let ts):
        kind = .tuple(labels, ts.map { replacedNames($0, map) })
    case .function(let ps, let r, let effects):
        kind = .function(ps.map { replacedNames($0, map) }, replacedNames(r, map), effects)
    case .generic(let n, let args):
        var name = n
        if let to = chosen(map, n), case .name(let new) = to.kind {
            name = new
        }
        kind = .generic(name, args.map { replacedNames($0, map) })
    case .existential(let ps) where !t.primary.isEmpty:
        var out = TypeRef(kind: .existential(ps), at: t.at, namesAt: t.namesAt, end: t.end)
        for r in t.primary {
            if case .same(let a, let at, let x) = r {
                out.primary.append(.same(a, at, replacedNames(x, map)))
            }
        }
        return out
    case .opaque, .existential:
        return t
    }
    return TypeRef(kind: kind, at: t.at, namesAt: t.namesAt, end: t.end)
}

struct AccessModifier {
    let level: AccessLevel
    // `private(set)`
    let forSetter: Bool
    // Where the next token is.
    let next: Int
}

// The modifier that starts at `i`, if one does.
func accessModifier(_ tokens: [Token], _ i: Int) -> AccessModifier? {
    guard let level = accessLevel(identText(tokens[i])) else {
        return nil
    }
    let forSetter = i + 3 < tokens.count && isPunctToken(tokens[i + 1], "(") && isIdentToken(tokens[i + 2], "set")
        && isPunctToken(tokens[i + 3], ")")
    let next = forSetter ? i + 4 : i + 1
    for k in i + 1..<next where tokens[k].newlineBefore {
        return nil
    }
    return AccessModifier(level: level, forSetter: forSetter, next: next)
}

// The braces around a token: what declarations directly inside get.
struct AccessContext {
    // Whether it holds declarations.
    var declares = false
    // The level of those without a modifier, and the highest one possible.
    var level = AccessLevel.ownModule
    var most = AccessLevel.overridable
    // The entry of `bodies` it is.
    var body = -1
}

// The access levels of the declarations in types and at the top level
// (`File.access`), and `File.bodies`.
func accessMarks(_ tokens: [Token]) -> ([Int: AccessMark], [BodyMark]) {
    var marks: [Int: AccessMark] = [:]
    var bodies: [BodyMark] = []
    var any = false
    for t in tokens where accessLevel(identText(t)) != nil {
        any = true
    }
    if !any {
        return (marks, bodies)
    }
    var around = [AccessContext(declares: true)]
    var nextBody = AccessContext()
    var nextName = 0
    var level: AccessLevel? = nil
    var set: AccessLevel? = nil
    var i = 0
    while i < tokens.count {
        let t = tokens[i]
        if isPunctToken(t, "{") {
            if nextBody.declares {
                nextBody.body = bodies.count
                bodies.append(BodyMark(name: nextName, start: t.at, end: Int.max))
            }
            around.append(nextBody)
            nextBody = AccessContext()
            level = nil
            set = nil
        } else if isPunctToken(t, "}") {
            if around.count > 1, let closed = around.popLast(), closed.body >= 0 {
                bodies[closed.body].end = t.at
            }
            level = nil
            set = nil
        }
        var context = around[around.count - 1]
        if !context.declares && i + 1 < tokens.count && isMarked(identText(tokens[i + 1]))
            && (isPunctToken(t, "struct") || isPunctToken(t, "enum")
                || ["class", "actor", "protocol"].contains(identText(t)))
        {
            // A type declared inside a function, see localtypes.swift.
            context = AccessContext(declares: true)
        }
        if !context.declares {
            i += 1
            continue
        }
        if let m = accessModifier(tokens, i), m.next < tokens.count,
            continuesDecl(tokens[m.next]) || identText(tokens[m.next]).hasPrefix("@")
        {
            if m.forSetter {
                set = m.level
            } else {
                level = m.level
            }
            i = m.next
            continue
        }
        let word = identText(t)
        var keyword = ""
        if case .punct(let p) = t.tok {
            keyword = p
        }
        let named = i + 1 < tokens.count && !identText(tokens[i + 1]).isEmpty
        let isType = keyword == "struct" || keyword == "enum"
            || (named && ["class", "actor", "protocol", "extension"].contains(word))
        let tuple = i + 1 < tokens.count && isPunctToken(tokens[i + 1], "(")
        if isType || ["func", "let", "var", "init"].contains(keyword) || (word == "typealias" && named)
            || (word == "subscript" && (tuple || i + 1 < tokens.count && isPunctToken(tokens[i + 1], "<")))
        {
            let own = lower(level ?? context.level, context.most)
            let mark = AccessMark(level: own, set: lower(set ?? own, own), explicit: level != nil)
            level = nil
            set = nil
            marks[t.at] = mark
            if keyword != "init" && word != "subscript" && i + 1 < tokens.count {
                marks[tokens[i + 1].at] = mark
            }
            // `let (a, b) = ...`
            if tuple && (keyword == "let" || keyword == "var") {
                var k = i + 1
                while k < tokens.count && !isPunctToken(tokens[k], ")") {
                    marks[tokens[k].at] = mark
                    k += 1
                }
            }
            if isType {
                // What is in a `private` type is visible wherever the type is.
                let outer = higher(own, .ownFile)
                if word == "extension" {
                    // Its modifier is the default for its members.
                    nextBody = AccessContext(declares: true, level: mark.explicit ? outer : .ownModule)
                } else if word == "protocol" {
                    nextBody = AccessContext(declares: true, level: outer, most: outer)
                } else {
                    nextBody = AccessContext(declares: true, most: outer)
                }
            } else {
                nextBody = AccessContext()
            }
            nextName = i + 1 < tokens.count ? tokens[i + 1].at : 0
        }
        i += 1
    }
    return (marks, bodies)
}

// Parses a file, whose access modifiers are read before they are dropped.
// `modules` are the dependencies that it can import.
// `operators` are those of the whole program, whose declarations `all` no
// longer has (see `TokenRules` for what was checked before); without them, the
// file is the whole program.
func parseTokens(
    _ all: [Token], _ modules: [String] = [], _ source: SourceText? = nil, _ operators: OperatorTable? = nil
) throws -> File {
    var tokens = all
    var table = OperatorTable()
    var tests: [TestDecl] = []
    if let operators {
        table = operators
    } else {
        var plain = [all]
        if let source {
            tests = try expandTests(&plain, [source.name], source.chars, [source.start]).all
        } else {
            tests = try expandTests(&plain, [], [], []).all
        }
        try TokenRules(tokens: plain[0]).check()
        let (files, own) = try resolveOperators(plain)
        tokens = files[0]
        table = own
    }
    var (access, bodies) = accessMarks(tokens)
    var parser = Parser(toks: dropAccessModifiers(tokens), pos: 0)
    parser.modules = modules
    parser.operators = table
    parser.source = source
    do {
        var file = try parser.file()
        file.tests = tests
        for (from, to) in parser.sameAccess {
            if let mark = access[from] {
                access[to] = mark
            }
        }
        for (name, at) in parser.wrappedAt {
            if let mark = access[name] {
                access[at + 1] = mark
            }
            access[at] = AccessMark(level: .ownType, set: .ownType, explicit: true)
        }
        file.access = access
        file.bodies = bodies
        file.unsafeSpans = parser.unsafeSpans
        file.unsafeFunctions = unsafeFunctions(tokens)
        file.localTypes = table.localTypes
        file.unavailable = table.unavailable
        file.any = table.any
        file.saysAsAny = tokens.indices.contains { $0 > 0 && identText(tokens[$0]) == "Any" && identText(tokens[$0 - 1]) == "as" }
        file.codable = tokens.contains { codableNames.contains(identText($0)) }
        var importsFoundation = false
        var namesData = false
        var namesSet = false
        var namesIndex = false
        var ownDump = false
        for (i, t) in tokens.enumerated() where i > 0 && isPunctToken(tokens[i - 1], "func") && identText(t) == "dump" {
            ownDump = true
        }
        for (i, t) in tokens.enumerated() {
            let word = identText(t)
            if word == "Foundation" && i > 0 && identText(tokens[i - 1]) == "import" {
                importsFoundation = true
            }
            if word == "Data" || word == "JSONEncoder"
                || (word == "data" && i + 2 < tokens.count && isPunctToken(tokens[i + 1], "(") && identText(tokens[i + 2]) == "using")
            {
                namesData = true
            }
            if moreNames.contains(word) || interpolatesMore(t) || (word == "lazy" && i > 0 && isPunctToken(tokens[i - 1], "."))
                || (word == "to" && i + 2 < tokens.count && isPunctToken(tokens[i + 1], ":") && isPunctToken(tokens[i + 2], "&"))
            {
                file.more = true
            }
            if moreCollectionNames.contains(word) {
                file.moreCollections = true
            }
            if asyncSequenceNames.contains(word) {
                file.asyncSequences = true
            }
            if dateNames.contains(word) {
                file.dates = true
            }
            if decimalNames.contains(word) {
                file.decimals = true
            }
            if urlNames.contains(word) || urlUsers.contains(word) {
                file.urls = true
            }
            if mirrorNames.contains(word) && !(ownDump && word == "dump") {
                file.mirrors = true
                file.more = true
                file.moreCollections = true
            }
            if keyPathNames.contains(word) {
                file.keyPaths = true
            }
            // (`Task.sleep` is something else.)
            if i == 0 || !isPunctToken(tokens[i - 1], ".") {
                file.dispatch = file.dispatch || dispatchNames.contains(word)
                file.threads = file.threads || threadNames.contains(word)
            }
            if bufferNames.contains(word) {
                file.buffers = true
            }
            if spanNames.contains(word) && (word != "span" || (i > 0 && isPunctToken(tokens[i - 1], "."))) {
                file.spans = true
            }
            if collectionProtocols.contains(word) || word == "RangeExpression" || word == "relative" {
                file.collections = true
            }
            namesSet = namesSet || word == "Set"
            namesIndex = namesIndex || setIndexNames.contains(word)
                || word == "remove" && i + 2 < tokens.count && identText(tokens[i + 2]) == "at"
        }
        file.collections = file.collections || namesSet && namesIndex
        file.extras = extraSections(tokens)
        file.dates = file.dates || file.extras.contains("dateFormats") || file.extras.contains("normalForms")
            || file.extras.contains("dateIntervals") || file.extras.contains("logs") || file.extras.contains("numberLocales")
            || file.extras.contains("isoDates")
        file.urls = file.urls || file.extras.contains("encodings")
        file.regex = file.regex || file.extras.contains("nsRegex")
        file.codable = file.codable || file.extras.contains("jsonObjects")
        file.collections = file.collections || file.extras.contains("indexSets") || file.extras.contains("searching")
            || file.extras.contains("rangeSets") || file.extras.contains("indexPaths") || file.extras.contains("erasedCollections")
            || file.extras.contains("stringViews")
            || file.extras.contains("textSearches")
        file.more = file.more || file.extras.contains("notifications") || file.extras.contains("timers") || file.extras.contains("nsStrings")
            || file.extras.contains("objects")
        file.threads = file.threads || file.extras.contains("notifications") || file.extras.contains("timers")
        file.decimals = file.decimals || file.extras.contains("byteCounts")
        file.taskLocals = usesTaskLocals(tokens)
        file.sendableNames = sendableNames(tokens)
        file.regex = file.regex || usesRegex(tokens) || importsRegexBuilder(tokens)
        file.collections = file.collections || file.regex || file.moreCollections || file.buffers || (importsFoundation && namesData)
        return file
    } catch let e as ParseError {
        throw e.placed(parser.token())
    }
}

// What programs that use the positions in a `Set` name, next to `Set`.
let setIndexNames = ["startIndex", "endIndex", "firstIndex", "indices"]

// Modifiers the parser drops: they are about code that can be replaced
// while the program runs, constants, and how `self` is passed.
let noOpModifiers = ["dynamic", "_const", "__consuming"]

// Other names of types, most of them those of C.
let typeNames = [
    "Float32": "Float", "Float64": "Double", "CBool": "Bool", "CChar": "Int8", "CDouble": "Double",
    "CFloat": "Float", "CInt": "Int32",
    "CLong": "Int", "CLongLong": "Int64", "CShort": "Int16", "CSignedChar": "Int8", "CUnsignedChar": "UInt8",
    "CUnsignedInt": "UInt32", "CUnsignedLong": "UInt", "CUnsignedLongLong": "UInt64", "CUnsignedShort": "UInt16",
]

// Attributes the parser drops, as in the Rust parser.
let noOpAttributes = [
    "@concurrent", "@_eagerMove", "@_noEagerMove", "@_borrowed", "@_nonoverride", "@_weakLinked",
    "@dynamicCallable", "@dynamicMemberLookup", "@MainActor", "@Sendable", "@preconcurrency", "@discardableResult", "@inlinable", "@usableFromInline", "@frozen",
    "@inline", "@safe", "@unsafe", "@rethrows", "@_alwaysEmitIntoClient",
    "@_inheritActorContext", "@_implicitSelfCapture", "@_assemblyVision", "@_fixed_layout", "@_transparent",
    "@_marker", "@_disfavoredOverload", "@_spi",
]

// The systems `@available` and `#available` may name.
let platforms = [
    "macOS", "OSX", "iOS", "tvOS", "watchOS", "visionOS", "macCatalyst", "macOSApplicationExtension",
    "iOSApplicationExtension", "tvOSApplicationExtension", "watchOSApplicationExtension",
    "visionOSApplicationExtension", "macCatalystApplicationExtension", "Android",
]

func isNumberToken(_ tokens: [Token], _ i: Int) -> Bool {
    if i >= tokens.count {
        return false
    }
    switch tokens[i].tok {
    case .int(_), .float(_):
        return true
    default:
        return false
    }
}

// The end of a version (`13`, `10.15` or `10.15.4`) that starts at token `i`.
func versionEnd(_ tokens: [Token], _ i: Int) -> Int? {
    if !isNumberToken(tokens, i) {
        return nil
    }
    if i + 1 < tokens.count && isPunctToken(tokens[i + 1], ".") && isNumberToken(tokens, i + 2) {
        return i + 3
    }
    return isNumberToken(tokens, i + 1) && !tokens[i + 1].spaceBefore ? i + 2 : i + 1
}

// The end of `macOS 10.15, iOS 13,` at token `i`, with its last comma.
func platformVersions(_ tokens: [Token], _ i: Int) -> Int? {
    var at = i
    while at < tokens.count && platforms.contains(identText(tokens[at])) {
        guard let end = versionEnd(tokens, at + 1), end < tokens.count, isPunctToken(tokens[end], ",") else {
            return nil
        }
        at = end + 1
    }
    return at > i ? at : nil
}

// The end of the attribute at token `i`, if it has arguments and changes
// nothing: `@available` is about other platforms or, with `deprecated`,
// about warnings. (See unavailable.swift for what it makes unavailable.)
func noOpAttributeEnd(_ tokens: [Token], _ i: Int) -> Int? {
    let name = identText(tokens[i])
    if !name.hasPrefix("@") || i + 4 > tokens.count || !isPunctToken(tokens[i + 1], "(") {
        return nil
    }
    func closed(_ k: Int) -> Int? {
        k < tokens.count && isPunctToken(tokens[k], ")") ? k + 1 : nil
    }
    if name == "@_semantics" {
        // Hints for Swift's optimizer; others ask for checks.
        if case .str(let parts) = tokens[i + 2].tok, parts.count == 1, case .lit(let s) = parts[0],
            !s.hasPrefix("constant_evaluable") && !s.hasPrefix("oslog.")
        {
            return closed(i + 3)
        }
        return nil
    }
    if name == "@_optimize" || name == "@_effects" {
        return closed(i + 3)
    }
    if name != "@available" {
        return nil
    }
    var at = i + 2
    if !isPunctToken(tokens[at], "*") {
        // `macOS 10.15, iOS 13, *` or `swift 5.9`
        if let end = platformVersions(tokens, at), end < tokens.count, isPunctToken(tokens[end], "*") {
            return closed(end + 1)
        }
        let word = identText(tokens[at])
        if word == "swift" {
            var known = false
            if case .int(let v) = tokens[at + 1].tok {
                known = (Int(v) ?? 7) < 7
            } else if case .float(let v) = tokens[at + 1].tok {
                known = (Double(v) ?? 7) < 7
            }
            if known, let end = versionEnd(tokens, at + 1) {
                return closed(end)
            }
        } else if !platforms.contains(word) {
            return nil
        }
    }
    at += 1
    // The long form is about one platform: `macOS, introduced: 10.15`.
    let platform = at
    while at + 2 < tokens.count && isPunctToken(tokens[at], ",") {
        let word = identText(tokens[at + 1])
        let named = isPunctToken(tokens[at + 2], ":")
        if named && (word == "introduced" || word == "deprecated" || word == "obsoleted") {
            guard let end = versionEnd(tokens, at + 3) else {
                return nil
            }
            at = end
        } else if word == "deprecated" || (word == "unavailable" && !isPunctToken(tokens[i + 2], "*")) {
            at += 2
        } else if named && (word == "message" || word == "renamed") && at + 3 < tokens.count {
            guard case .str(_) = tokens[at + 3].tok else {
                return nil
            }
            at += 4
        } else {
            return nil
        }
    }
    return at > platform ? closed(at) : nil
}

// What comes before a name that is declared. (Not the `associatedtype` of
// `associatedtype Error: Swift.Error`.)
let declarers = ["struct", "enum", "func", "let", "var", "class", "actor", "protocol", "typealias"]

// `let shape: some Shape = value` has the type of its value, which
// `value as some Shape` checks.
func opaqueValue(_ type: TypeRef?, _ value: Expr?) -> (TypeRef?, Expr?) {
    if let t = type, let v = value, case .opaque = t.kind {
        return (nil, Expr.cast(v, "as", t).placed(v.at, end: v.end))
    }
    return (type, value)
}

// Drops the access modifiers, once `accessMarks` has read them: a modifier
// is followed on its line by a declaration keyword (or another modifier).
func dropAccessModifiers(_ tokens: [Token]) -> [Token] {
    var out: [Token] = []
    let marks = mainActorMarks(tokens).marks
    // The names that the program declares.
    var declared: [String: Bool] = [:]
    for i in 1..<max(tokens.count, 1) where declarers.contains(word(tokens[i - 1])) {
        declared[identText(tokens[i])] = true
    }
    var newline = false
    var i = 0
    while i < tokens.count {
        let t = tokens[i]
        let modifier = identText(t)
        // Attributes that change nothing here (`{ @MainActor in` loses
        // its `in` too).
        if noOpAttributes.contains(modifier) {
            var next = i + 1
            if (modifier == "@inline" || modifier == "@_spi") && next + 2 < tokens.count && isPunctToken(tokens[next], "("),
                isPunctToken(tokens[next + 2], ")")
            {
                next += 3
            }
            if let last = out.last, isPunctToken(last, "{"), next < tokens.count, isPunctToken(tokens[next], "in") {
                next += 1
            }
            newline = newline || t.newlineBefore
            i = next
            continue
        }
        if let next = noOpAttributeEnd(tokens, i) {
            newline = newline || t.newlineBefore
            i = next
            continue
        }
        // `#warning("...")`; `#error` is for the token rules.
        if modifier == "#warning" && i + 3 < tokens.count && isPunctToken(tokens[i + 1], "("), case .str = tokens[i + 2].tok,
            isPunctToken(tokens[i + 3], ")")
        {
            newline = newline || t.newlineBefore
            i += 4
            continue
        }
        // Methods do not change the value unless they say so.
        if i + 1 < tokens.count,
            (modifier == "nonmutating" && isPunctToken(tokens[i + 1], "func"))
            || (noOpModifiers.contains(modifier) && continuesDecl(tokens[i + 1]))
        {
            newline = newline || t.newlineBefore
            i += 1
            continue
        }
        // `Swift.Int` is `Int`, unless the program has a type of that name.
        if modifier == "Swift" && i + 2 < tokens.count && isPunctToken(tokens[i + 1], "."),
            declared[identText(tokens[i + 2])] == nil
        {
            var member = false
            if let last = out.last, isPunctToken(last, ".") {
                member = true
            }
            if !member {
                newline = newline || t.newlineBefore
                i += 2
                continue
            }
        }
        // `String.StringInterpolation` is `DefaultStringInterpolation`.
        if modifier == "String" && i + 2 < tokens.count && isPunctToken(tokens[i + 1], "."),
            identText(tokens[i + 2]) == "StringInterpolation"
        {
            var member = false
            if let last = out.last, isPunctToken(last, ".") {
                member = true
            }
            if !member {
                out.append(
                    Token(
                        tok: .ident(defaultInterpolation), newlineBefore: newline || t.newlineBefore, spaceBefore: t.spaceBefore,
                        at: t.at, end: tokens[i + 2].end))
                newline = false
                i += 3
                continue
            }
        }
        if let m = accessModifier(tokens, i), m.next < tokens.count, continuesDecl(tokens[m.next]) {
            newline = newline || t.newlineBefore
            i = m.next
            continue
        }
        var tok = t.tok
        if let name = typeNames[modifier], declared[modifier] == nil {
            var member = false
            if let last = out.last, isPunctToken(last, ".") {
                member = true
            }
            if !member {
                tok = .ident(name)
            }
        }
        out.append(Token(tok: tok, newlineBefore: t.newlineBefore || newline, spaceBefore: t.spaceBefore,
            at: t.at, end: t.end, mainActor: t.mainActor || marks[i] != nil))
        newline = false
        i += 1
    }
    return out
}

// Finds what is marked `@MainActor`, which only matters for the choice of
// the tasks that may run on other threads: the names of functions and
// types and the braces of closures, by their number, and whether anything
// else is.
func mainActorMarks(_ tokens: [Token]) -> (marks: [Int: Bool], others: Bool) {
    let modifiers = [
        "mutating", "final", "static", "override", "public", "private", "fileprivate", "internal", "open", "package",
    ]
    var marks: [Int: Bool] = [:]
    var others = false
    for i in 0..<tokens.count {
        // (`MainActor.run { ... }`)
        if identText(tokens[i]) == "MainActor" && i + 1 < tokens.count && isPunctToken(tokens[i + 1], ".") {
            others = true
        }
        if identText(tokens[i]) != "@MainActor" {
            continue
        }
        var next = i + 1
        while next < tokens.count && (word(tokens[next]).hasPrefix("@") || modifiers.contains(word(tokens[next]))) {
            next += 1
        }
        if next + 1 >= tokens.count {
            others = true
            continue
        }
        // Tasks that use a stored variable are found by that.
        var stored = ["var", "let"].contains(word(tokens[next]))
        if stored {
            var k = next + 1
            while k < tokens.count && !tokens[k].newlineBefore && !isPunctToken(tokens[k], "=") {
                if isPunctToken(tokens[k], "{") {
                    stored = false
                    break
                }
                k += 1
            }
        }
        if ["func", "struct", "enum", "class"].contains(word(tokens[next])) && !identText(tokens[next + 1]).isEmpty {
            marks[next + 1] = true
        } else if i > 0 && isPunctToken(tokens[i - 1], "{") && ["in", "(", "["].contains(word(tokens[i + 1])) {
            marks[i - 1] = true
        } else if !stored {
            others = true
        }
    }
    return (marks, others)
}

// A keyword, name or operator.
func word(_ t: Token) -> String {
    switch t.tok {
    case .ident(let n), .punct(let n):
        return n
    default:
        return ""
    }
}

// The names of the properties and enum cases whose types mention
// `@Sendable` functions, themselves or through a type alias: the checker
// lets types that are `Sendable` have those.
func sendableNames(_ tokens: [Token]) -> [String: Bool] {
    var names: [String: Bool] = [:]
    var aliases: [String: Bool] = ["@Sendable": true]
    for _ in 0..<2 {
        let known = aliases
        for i in 0..<tokens.count where known[identText(tokens[i])] != nil {
            var k = i - 1
            while k >= 0 && i - k <= 60 && !["let", "var", "case", "typealias"].contains(word(tokens[k])) {
                k = ["{", "}", ";", "func"].contains(word(tokens[k])) ? -1 : k - 1
            }
            if k < 0 || i - k > 60 {
                continue
            }
            if word(tokens[k]) == "typealias" {
                aliases[identText(tokens[k + 1])] = true
                continue
            }
            for n in k + 1..<i where isPunctToken(tokens[n + 1], ":") || isPunctToken(tokens[n + 1], "(") {
                names[identText(tokens[n])] = true
            }
        }
    }
    names[""] = nil
    return names
}

// The memberwise initializer of a noncopyable struct without one.
func memberwiseInit(_ fields: [Field], _ place: Int) -> FuncDecl {
    var params: [FuncParam] = []
    var stmts: [Stmt] = []
    for f in fields where f.name != "$discarded" && !(f.defaultValue != nil && !f.mutable) {
        guard let ty = f.type else {
            continue
        }
        var given = f.defaultValue
        if f.mutable && given == nil, case .optional = ty.kind {
            given = Expr.null.placed(f.at, end: f.end)
        }
        params.append(
            FuncParam(label: f.name, name: f.name, type: ty, defaultValue: given, isInout: false, convention: "",
                at: f.at, end: f.end))
        stmts.append(Stmt.assign(.member(.selfRef, f.name), "=", .name(f.name)).placed(f.at, end: noPlace))
    }
    var f = FuncDecl(
        name: "init", generics: [], params: params, isAsync: false, throwing: false, throwsType: nil, ret: nil,
        body: stmts, at: place, nameAt: place, endAt: place)
    f.kind = "init"
    f.isMutating = true
    return f
}

func isSelf(_ e: Expr) -> Bool {
    if case .selfRef = e.kind {
        return true
    }
    return false
}

// The hidden enum whose static properties hold the global variables of a
// module's files other than `main.swift` (Swift initializes those lazily),
// and the computed global variables.
let globalsEnum = "__tsGlobals"
// The static function that sets the static property (or computed global)
// whose name follows.
let staticSetter = "$set_"

// Starts the name of the method for a getter that throws, waits or changes
// the value, and of the function for a local variable's.
let getterPrefix = "$get_"

// The same for a local variable's setter.
let localSetter = "$set_"

// A local function `$put_2_x` says that the computed local variable `x`
// stands for `_x.wrappedValue.wrappedValue`.
let localPlace = "$put_"

// How many wrappers the value `e` is in: 1 for `_name.wrappedValue`, 0 if it
// is something else.
func wrapperCount(_ e: Expr, _ name: String) -> Int {
    guard case .member(let base, "wrappedValue") = e.kind else {
        return 0
    }
    if case .name(let n) = base.kind {
        return n == "_" + name ? 1 : 0
    }
    let inner = wrapperCount(base, name)
    return inner == 0 ? 0 : inner + 1
}

// That function, for a variable `name` with the accessors `all`, if they only
// read and set the value in its property wrapper.
func wrappedPlace(_ all: [FuncDecl], _ name: String) -> FuncDecl? {
    guard all.count == 2, all[0].body.count == 1, all[1].body.count == 1,
        case .returnStmt(let given) = all[0].body[0].kind, let read = given,
        case .assign(let target, "=", let value) = all[1].body[0].kind, case .name("newValue") = value.kind
    else {
        return nil
    }
    let count = wrapperCount(read, name)
    if count == 0 || wrapperCount(target, name) != count {
        return nil
    }
    var f = all[0]
    f.name = "\(localPlace)\(count)_\(name)"
    f.kind = "normal"
    f.ret = nil
    f.isMutating = false
    f.body = []
    return f
}

// What a getter does besides giving a value.
struct Effects {
    // `nonmutating set` of a requirement.
    var setsElsewhere = false
    var throwing = false
    var throwsType: TypeRef? = nil
    var isAsync = false
    var isMutating = false

    func any() -> Bool {
        return throwing || isAsync || isMutating
    }

    // Reports a setter, at `at`, that a getter with these effects cannot
    // have beside it in `what`.
    func besideSetter(_ at: Int, _ what: String) throws {
        if throwing || isAsync {
            throw ParseError(
                message: "'set' accessor is not allowed on property with 'get' accessor that is 'async' or 'throws'", at: at)
        }
        if isMutating && what == "property" {
            throw ParseError(message: "a setter beside a 'mutating get' is not supported yet", at: at)
        }
    }

    // Gives the getter `f` these effects. That of a property becomes a
    // method, which uses of the property call (see effects.swift).
    func put(_ f: inout FuncDecl) {
        if !any() {
            return
        }
        f.throwing = throwing
        f.throwsType = throwsType
        f.isAsync = isAsync
        f.isMutating = isMutating
        if f.name != "subscript" {
            f.name = getterPrefix + f.name
            f.kind = f.kind == "staticGetter" ? "static" : "normal"
        }
    }
}
// Starts the name of what stores a `lazy` property, as in Swift.
let lazyPrefix = "$__lazy_storage_$_"
// The function that sets a subscript which is not just a computed property
// (see subscripts.swift).
let subscriptSetter = "$set_subscript"
// What `return nil` throws in an initializer `init?`.
let noValue = "__NoValue"
// The static function that stands for the calls of an `init?`.
let failableName = "$init"

// The body `b` of an initializer, in which `return nil` throws if it is an
// `init?` (which gives up `self` whatever properties it has) and is an error
// if not.
func returningNil(_ b: [Stmt], _ failable: Bool) throws -> [Stmt] {
    var out: [Stmt] = []
    for s in b {
        out.append(try returningNil(s, failable))
    }
    return out
}

// The blocks that the statement `s` is made of.
func blocksOf(_ s: Stmt) -> [[Stmt]] {
    switch s.kind {
    case .ifStmt(_, let then, let els):
        return [then, els ?? []]
    case .guardStmt(_, let b), .repeatWhile(let b, _), .whileStmt(_, let b), .forRange(_, _, _, _, let b),
            .forEach(_, _, _, let b), .block(let b), .deferStmt(let b):
        return [b]
    case .switchStmt(_, let cases):
        return cases.map { $0.body }
    case .doCatch(let body, let catches):
        return [body] + catches.map { $0.body }
    case .labeled(_, let inner):
        return [[inner]]
    default:
        return []
    }
}

// Whether there is a `return nil` in `b`.
func returnsNil(_ b: [Stmt]) -> Bool {
    for s in b {
        if case .returnStmt(let e) = s.kind, let value = e, case .null = value.kind {
            return true
        }
        if blocksOf(s).contains(where: { returnsNil($0) }) {
            return true
        }
    }
    return false
}

func returningNil(_ s: Stmt, _ failable: Bool) throws -> Stmt {
    var kind = s.kind
    switch s.kind {
    case .returnStmt(let e):
        guard let value = e, case .null = value.kind else {
            return s
        }
        if !failable {
            throw ParseError(message: "only a failable initializer can return 'nil'", at: s.at, end: s.end)
        }
        kind = .throwStmt(Expr.call(.name(noValue), []).placed(s.at, end: s.end))
    case .ifStmt(let conds, let then, let els):
        var other: [Stmt]? = nil
        if let b = els {
            other = try returningNil(b, failable)
        }
        kind = .ifStmt(conds, try returningNil(then, failable), other)
    case .guardStmt(let conds, let els):
        kind = .guardStmt(conds, try returningNil(els, failable))
    case .switchStmt(let subject, let cases):
        var new: [SwitchCase] = []
        for c in cases {
            new.append(
                SwitchCase(
                    patterns: c.patterns, guardExpr: c.guardExpr, body: try returningNil(c.body, failable), at: c.at,
                    end: c.end))
        }
        kind = .switchStmt(subject, new)
    case .repeatWhile(let body, let cond):
        kind = .repeatWhile(try returningNil(body, failable), cond)
    case .whileStmt(let conds, let body):
        kind = .whileStmt(conds, try returningNil(body, failable))
    case .forRange(let name, let from, let to, let closed, let body):
        kind = .forRange(name, from, to, closed, try returningNil(body, failable))
    case .forEach(let names, let changes, let over, let body):
        kind = .forEach(names, changes, over, try returningNil(body, failable))
    case .block(let body):
        kind = .block(try returningNil(body, failable))
    case .deferStmt(let body):
        kind = .deferStmt(try returningNil(body, failable))
    case .doCatch(let body, let catches):
        var new: [CatchClause] = []
        // (None of the clauses is for that.)
        if !catches.isEmpty && returnsNil(body) {
            let none = Stmt.throwStmt(Expr.call(.name(noValue), []).placed(s.at, end: s.end)).placed(s.at, end: s.end)
            let type = TypeRef.name(noValue).placed(s.at, end: s.end)
            new.append(
                CatchClause(
                    type: type, pattern: nil, guardExpr: nil, body: [none], at: s.at, thrown: catches[0].thrown))
        }
        for c in catches {
            new.append(
                CatchClause(
                    type: c.type, pattern: c.pattern, guardExpr: c.guardExpr, body: try returningNil(c.body, failable),
                    at: c.at, thrown: c.thrown))
        }
        kind = .doCatch(try returningNil(body, failable), new)
    case .labeled(let label, let inner):
        kind = .labeled(label, try returningNil(inner, failable))
    case .expr(let e):
        guard let other = delegation(e, failable) else {
            return s
        }
        kind = other
    default:
        return s
    }
    return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end, branches: s.branches)
}

// What a call of another initializer, `e`, becomes: `try! self.init(x)!` is
// `try! self.init(x)`, and in an `init?` (`failable`) `try? self.init(x)` is
// `do { try self.init(x) } catch { return nil }`.
func delegation(_ e: Expr, _ failable: Bool) -> StmtKind? {
    guard case .tryExpr(let how, let inner) = e.kind else {
        return nil
    }
    if case .force(let call) = inner.kind, how == "forced", callsInitializer(call) {
        return .expr(Expr.tryExpr("forced", call).placed(like: e))
    }
    if how != "optional" || !failable || !callsInitializer(inner) {
        return nil
    }
    let call = Stmt.expr(Expr.tryExpr("plain", inner).placed(like: e)).placed(e.at, end: e.end)
    let none = Stmt.throwStmt(Expr.call(.name(noValue), []).placed(like: e)).placed(e.at, end: e.end)
    return .doCatch([call], [CatchClause(type: nil, pattern: nil, guardExpr: nil, body: [none], at: e.at)])
}

func callsInitializer(_ e: Expr) -> Bool {
    guard case .call(.method(let base, "init"), _) = e.kind else {
        return false
    }
    switch base.kind {
    case .selfRef, .name("super"):
        return true
    default:
        return false
    }
}

// Marks all the arguments of a variadic parameter, given as one array.
let elementsLabel = "$elements"

// What a call that stands for an interpolation with labels or with several
// values is named, and the static function next to each
// `appendInterpolation` that gives a changed copy (see
// src/sema/interpolation.rs).
let interpolateName = "$interpolate"
// The same for `appendLiteral`.
let interpolateLiteral = "$interpolateLiteral"
// The library's `String.StringInterpolation`.
let defaultInterpolation = "DefaultStringInterpolation"

// `methods` with the static functions that those named `appendInterpolation`
// and `appendLiteral` need.
func withCompanions(_ methods: [FuncDecl]) -> [FuncDecl] {
    var out = methods
    for f in methods where f.kind == "normal" {
        if f.name == "appendInterpolation" {
            out.append(companion(f, interpolateName))
        } else if f.name == "appendLiteral" {
            out.append(companion(f, interpolateLiteral))
        }
    }
    return out
}

// The declarations with the companions of their methods.
func withCompanions(_ items: [Item]) -> [Item] {
    var out: [Item] = []
    for item in items {
        switch item {
        case .typeDecl(let d):
            var new = d
            new.body.methods = withCompanions(d.body.methods)
            out.append(.typeDecl(new))
        case .extensionDecl(let d):
            var new = d
            new.body.methods = withCompanions(d.body.methods)
            out.append(.extensionDecl(new))
        case .enumDecl(let d):
            var new = d
            new.body.methods = withCompanions(d.body.methods)
            out.append(.enumDecl(new))
        default:
            out.append(item)
        }
    }
    return out
}

// `static func $interpolate(_ into: Self, _ x: T) -> Self {
// var copy = into; copy.appendInterpolation(x); return copy }`.
func companion(_ f: FuncDecl, _ name: String) -> FuncDecl {
    let at = f.nameAt
    func placed(_ e: Expr) -> Expr {
        return e.placed(at, end: at)
    }
    var args: [Arg] = []
    for p in f.params {
        var value = placed(Expr.name(p.name))
        if p.isInout {
            value = placed(Expr(kind: .inOut(value)))
        } else if p.autoclosure {
            value = placed(Expr.call(.name(p.name), []))
        } else if p.variadic {
            value = placed(Expr.tuple([elementsLabel], [value]))
        }
        args.append(Arg(label: p.label ?? "", value: value))
    }
    let (into, copy) = ("__into", "__copy")
    var call = placed(Expr.call(.method(placed(Expr.name(copy)), f.name), args))
    if f.isAsync {
        call = placed(Expr(kind: .awaitExpr(call)))
    }
    if f.throwing {
        call = placed(Expr(kind: .tryExpr("plain", call)))
    }
    let own = TypeRef.name("Self").placed(at, end: at)
    var first = Stmt.varDecl(f.isMutating, copy, nil, placed(Expr.name(into))).placed(at, end: at)
    first.namesAt = [at]
    var made = f
    made.kind = "static"
    made.name = name
    made.isMutating = false
    made.isOverride = false
    made.consuming = false
    made.params =
        [FuncParam(label: nil, name: into, type: own, defaultValue: nil, isInout: false, convention: "", at: at, end: at)] + f.params
    made.ret = own
    made.body = [first, Stmt.expr(call).placed(at, end: at), Stmt.returnStmt(placed(Expr.name(copy))).placed(at, end: at)]
    return made
}

// The function that stands for the calls of an initializer `init?`:
// `static func $init(x: Int) -> Self? { do { return try Self(x: x) } catch { return nil } }`.
func failableFactory(
    _ params: [FuncParam], _ isAsync: Bool, _ throwing: Bool, _ throwsType: TypeRef?, _ forced: Bool, _ at: Int, _ end: Int
) throws -> FuncDecl {
    var args: [Arg] = []
    for p in params {
        if p.variadic {
            throw ParseError(message: "variadic parameters of 'init?' are not supported yet", at: p.at, end: p.end)
        }
        var value = Expr.name(p.name).placed(at, end: at)
        if p.isInout {
            value = Expr(kind: .inOut(value)).placed(at, end: at)
        } else if p.autoclosure {
            value = Expr.call(.name(p.name), []).placed(at, end: at)
        }
        args.append(Arg(label: p.label ?? "", value: value))
    }
    var make = Expr.call(.name("Self"), args).placed(at, end: at)
    if isAsync {
        make = Expr(kind: .awaitExpr(make)).placed(at, end: at)
    }
    let made = Stmt.returnStmt(Expr(kind: .tryExpr("plain", make)).placed(at, end: at)).placed(at, end: at)
    let none = Stmt.returnStmt(Expr.null.placed(at, end: at)).placed(at, end: at)
    let type = TypeRef.name(noValue).placed(at, end: at)
    let all = CatchClause(type: throwing ? type : nil, pattern: nil, guardExpr: nil, body: [none], at: at)
    let own = TypeRef.name("Self").placed(at, end: at)
    var f = FuncDecl(
        name: failableName, generics: [], params: params, isAsync: isAsync, throwing: throwing, throwsType: throwsType,
        ret: TypeRef(kind: .optional(own)).placed(at, end: at), body: [Stmt.doCatch([made], [all]).placed(at, end: at)],
        at: at, nameAt: at, endAt: at, end: end)
    f.kind = "static"
    f.ret!.isForced = forced
    return f
}

func isPunctToken(_ t: Token, _ p: String) -> Bool {
    switch t.tok {
    case .punct(let q):
        return q == p
    default:
        return false
    }
}

// `inout T` as a parameter of a function type is the generic type `inout<T>`
// (no type can have that name).
let inoutName = "inout"

// The result of a `throws(E)` function type is written `throws<E, R>` in it.
let throwsName = "throws"

// `R` and `E` of such a result; other results have no `E`.
func splitThrows(_ result: TypeRef) -> (TypeRef, TypeRef?) {
    if case .generic(throwsName, let of) = result.kind {
        return (of[1], of[0])
    }
    return (result, nil)
}

func isIdentToken(_ t: Token, _ n: String) -> Bool {
    switch t.tok {
    case .ident(let q):
        return q == n
    default:
        return false
    }
}

enum Cond {
    case expr(Expr)
    // `let name = value`; the `Int` is where the name starts.
    case bind(Bool, String, Expr, Int)
    case match(Pattern, Expr)
}

struct SwitchCase {
    let patterns: [Pattern]
    let guardExpr: Expr?
    let body: [Stmt]
    var at = noPlace
    var end = noPlace
}

struct CatchClause {
    let type: TypeRef?
    let pattern: Pattern?
    let guardExpr: Expr?
    var body: [Stmt]
    var at = noPlace
    // In the first clause of `do throws(E) { ... }`.
    var thrown: TypeRef? = nil
}

indirect enum PatternKind {
    case wildcard
    case bind(Bool, String)
    case expr(Expr)
    case range(Expr, Expr, Bool)
    case enumCase(String, String, [String], [Pattern])
    case optionalSome(Pattern)
    case tuple([Pattern])
    // `p as T`, or `is T` with a wildcard.
    case cast(Pattern, TypeRef)
}

// A pattern.
struct Pattern {
    let kind: PatternKind
    // Where it starts in the source.
    var at = noPlace
    // Where it ends.
    var end = noPlace

    // It, of a value that may be of the type called `type`.
    func casting(_ type: String) -> Pattern {
        return Pattern(kind: .cast(self, TypeRef.name(type).placed(at, end: end)), at: at, end: end)
    }

    // From `place` to `end`, unless it has a position already.
    func placed(_ place: Int, end: Int) -> Pattern {
        var x = self
        if x.at == noPlace {
            x.at = place
            x.end = end
        }
        return x
    }

    static var wildcard: Pattern {
        return Pattern(kind: .wildcard)
    }

    static func bind(_ a: Bool, _ b: String) -> Pattern {
        return Pattern(kind: .bind(a, b))
    }

    static func expr(_ a: Expr) -> Pattern {
        return Pattern(kind: .expr(a))
    }

    static func range(_ a: Expr, _ b: Expr, _ c: Bool) -> Pattern {
        return Pattern(kind: .range(a, b, c))
    }

    static func enumCase(_ a: String, _ b: String, _ c: [String], _ d: [Pattern]) -> Pattern {
        return Pattern(kind: .enumCase(a, b, c, d))
    }

    static func optionalSome(_ a: Pattern) -> Pattern {
        return Pattern(kind: .optionalSome(a))
    }

    static func tuple(_ a: [Pattern]) -> Pattern {
        return Pattern(kind: .tuple(a))
    }

    static func cast(_ a: Pattern, _ b: TypeRef) -> Pattern {
        return Pattern(kind: .cast(a, b))
    }
}

indirect enum TypeRefKind {
    case name(String)
    case optional(TypeRef)
    case tuple([String], [TypeRef])
    case array(TypeRef)
    case dict(TypeRef, TypeRef)
    // Parameters, result and effects ("", "async", "throws" or both).
    case function([TypeRef], TypeRef, String)
    // `(A) throws -> R`.
    case generic(String, [TypeRef])
    // `Stack<Int>.Node`: a member type (`T.Item` is a name).
    case member(TypeRef, String)
    case opaque([String])
    case existential([String])
}

// A type, as written.
struct TypeRef {
    let kind: TypeRefKind
    // Where it starts in the source.
    var at = noPlace
    // Where the protocols of an `any` or `some` type start.
    var namesAt: [Int] = []
    // `some P<Int>` says what an associated type is.
    var primary: [AssocReq] = []
    // Where it ends.
    var end = noPlace
    // Whether it is written `T!` (and is a `T?`).
    var isForced = false

    // From `place` to `end`, unless it has a position already.
    func placed(_ place: Int, end: Int) -> TypeRef {
        var x = self
        if x.at == noPlace {
            x.at = place
            x.end = end
        }
        return x
    }

    static func name(_ a: String) -> TypeRef {
        return TypeRef(kind: .name(a))
    }

    static func optional(_ a: TypeRef) -> TypeRef {
        return TypeRef(kind: .optional(a))
    }

    static func tuple(_ a: [String], _ b: [TypeRef]) -> TypeRef {
        return TypeRef(kind: .tuple(a, b))
    }

    static func array(_ a: TypeRef) -> TypeRef {
        return TypeRef(kind: .array(a))
    }

    static func dict(_ a: TypeRef, _ b: TypeRef) -> TypeRef {
        return TypeRef(kind: .dict(a, b))
    }

    static func function(_ a: [TypeRef], _ b: TypeRef, _ c: String) -> TypeRef {
        return TypeRef(kind: .function(a, b, c))
    }

    static func generic(_ a: String, _ b: [TypeRef]) -> TypeRef {
        return TypeRef(kind: .generic(a, b))
    }

    static func opaque(_ a: [String]) -> TypeRef {
        return TypeRef(kind: .opaque(a))
    }

    static func existential(_ a: [String]) -> TypeRef {
        return TypeRef(kind: .existential(a))
    }
}

enum Piece {
    case lit(String)
    case interp(Expr)
}

indirect enum Callee {
    case name(String)
    case method(Expr, String)
    case value(Expr)
    case implicit(String)
    case type(TypeRef)
}

struct Arg {
    let label: String
    let value: Expr
}

// `Unicode.Scalar(65)` with the number as a `UInt8`, which always makes one.
func smallScalar(_ e: Expr) -> Expr? {
    guard case .call(let callee, let args) = e.kind, args.count == 1, args[0].label.isEmpty,
        let small = smallNumber(args[0].value)
    else {
        return nil
    }
    switch callee {
    case .name("Unicode.Scalar"), .name("UnicodeScalar"):
        break
    case .method(let base, "Scalar"):
        guard case .name("Unicode") = base.kind else {
            return nil
        }
    default:
        return nil
    }
    return Expr.call(callee, [unlabeled(small)]).placed(like: e)
}

// The `65` in `Unicode.Scalar(65)` as a `UInt8`, which always makes one.
func smallNumber(_ e: Expr) -> Expr? {
    guard case .int(let v) = e.kind, v >= 0, v <= 255 else {
        return nil
    }
    return Expr.call(.name("UInt8"), [unlabeled(e)]).placed(like: e)
}

func unlabeled(_ e: Expr) -> Arg {
    return Arg(label: "", value: e)
}

struct ParseError: Error {
    let message: String
    // Where, if not at the parser's next token.
    var at = noPlace
    // Where that ends, or `noPlace` for the end of the token at `at`.
    var end = noPlace
    var notes: [String] = []

    // This error, at `token` if it has no place yet.
    func placed(_ token: Token) -> ParseError {
        var e = self
        if e.at == noPlace {
            e.at = token.at
        }
        if e.at == token.at && e.end == noPlace {
            e.end = token.end
        }
        return e
    }
}

// Binary operators: the levels of their precedence groups.
enum Prec {
    static let or = 3 * OperatorTable.step
    static let and = 4 * OperatorTable.step
    static let cmp = 5 * OperatorTable.step
    static let coalesce = 6 * OperatorTable.step
    static let range = 8 * OperatorTable.step
    static let add = 9 * OperatorTable.step
    static let mul = 10 * OperatorTable.step
    static let shift = 11 * OperatorTable.step
}

// `a op b` or, without a `right`, `op a` or `a op`: a call of the function
// `name`, whose place is all of it.
func operatorCall(_ name: String, _ left: Expr, _ right: Expr?) -> Expr {
    var args = [Arg(label: "", value: left)]
    if let right {
        args.append(Arg(label: "", value: right))
    }
    return Expr.call(.name(name), args).placed(left.at, end: (right ?? left).end)
}

func binaryPrecedence(_ op: String) -> Int {
    switch op {
    case "||":
        return Prec.or
    case "&&":
        return Prec.and
    case "==", "!=", "<", "<=", ">", ">=", "===", "!==":
        return Prec.cmp
    case "+", "-", "|", "^", "&+", "&-":
        return Prec.add
    case "*", "/", "%", "&", "&*":
        return Prec.mul
    case "<<", ">>", "&<<", "&>>":
        return Prec.shift
    default:
        return 0
    }
}

// The decimal text of a literal above `Int.max`.
func bigLiteral(_ text: String) throws -> String {
    let hex = text.hasPrefix("0x") || text.hasPrefix("0b") || text.hasPrefix("0o")
    let tooLarge = ParseError(message: hex ? "invalid integer literal" : "integer literal is too large")
    guard let v = bigValue(text) else {
        throw tooLarge
    }
    return v
}

// The value of an integer literal's text (`1_000`, `0xFF`, `0b101`, `0o17`).
func intValue(_ text: String) throws -> Int {
    let digits = withoutUnderscores(text)
    var radix = 10
    let chars = Array(digits)
    if chars.count > 2 && chars[0] == "0" {
        if chars[1] == "x" {
            radix = 16
        } else if chars[1] == "b" {
            radix = 2
        } else if chars[1] == "o" {
            radix = 8
        }
    }
    let body = radix == 10 ? digits : String(chars[2...])
    guard let v = Int(body, radix: radix) else {
        throw ParseError(message: "unsupported: integer out of range")
    }
    return v
}

// Where a `break`, `continue` or `return` is: the enclosing statement
// labels (and which of them label loops), and whether it is in a loop, a
// `switch` or a `defer` body.
struct JumpContext {
    var inLoop = false
    var inSwitch = false
    var labels: [String] = []
    var loopLabels: [String] = []
    var inDefer = false
}

// The value of the floating-point literal `text` without an exponent and
// without a fraction of zero, as error messages show it.
func plainDecimal(_ text: String) -> String {
    guard let value = Double(text.replacing("_", with: "")) else {
        // A hexadecimal one.
        return text
    }
    let parts = value.description.split(separator: "e")
    let halves = parts[0].split(separator: ".")
    let fraction = halves.count > 1 && halves[1] != "0" ? halves[1] : ""
    var digits = Array(halves[0] + fraction)
    // Where the point is among the digits.
    var point = halves[0].count + (parts.count > 1 ? Int(parts[1]) ?? 0 : 0)
    while point <= 0 {
        digits.insert("0", at: 0)
        point += 1
    }
    while digits.count < point {
        digits.append("0")
    }
    let whole = String(digits[..<point])
    return point == digits.count ? whole : whole + "." + String(digits[point...])
}

// A file being parsed, which `#expect` quotes in its messages.
final class SourceText {
    let name: String
    let chars: [Character]
    // Where the file starts in `chars`.
    let start: Int

    init(_ name: String, _ chars: [Character], _ start: Int) {
        self.name = name
        self.chars = chars
        self.start = start
    }
}

struct Parser {
    var toks: [Token]
    var pos: Int
    var source: SourceText? = nil
    // Whether it is in a `mutating` method.
    var inMutating = false
    // Where the last name read starts, and the names of the last list.
    var nameAt = noPlace
    var namesAt: [Int] = []
    // After a declaration of a variable: its first token, and where its name
    // starts. A comma may follow, and another variable.
    var varsFrom: (Int, Int)? = nil
    // Statements that follow the one just parsed.
    var after: [Stmt] = []
    // Where blocks of several statements end, by where the last one starts.
    var blockEnds: [Int: Int] = [:]
    // Variables with the access level of another one: where the names of both
    // start.
    var sameAccess: [(Int, Int)] = []
    // Where wrapped variables and those that hold their wrappers are.
    var wrappedAt: [(Int, Int)] = []
    // Whether the statement that starts here is not in a function.
    var atTop = false
    // The accessors of global variables with observers.
    var observedGlobals = TypeBody()
    // Inside conditions and `switch`/`for` heads, `{` starts the body,
    // not a trailing closure.
    var noTrailing = false
    // In the expression of a pattern, which a `?` may follow (`case 1?:`).
    var inPattern = false
    // Whether the type being parsed starts an expression.
    var inExpr = false
    // How many types the type being read is inside of, and itself.
    var typeDepth = 0
    // Whether the last closure header said `throws`.
    var closureThrows = false
    var closureError: TypeRef? = nil
    var closureAsync = false
    var unsafeSpans: [(Int, Int)] = []
    var pendingExtern = false
    // The dependencies `import` may name, and those it does.
    var modules: [String] = []
    var moduleImports: [String] = []
    var moduleImportsAt: [Int] = []
    var jumps = JumpContext()
    // In a `_read` or `_modify` accessor: "read" or "modify", and where its
    // `yield`s start.
    var yielding = ""
    var yieldsAt: [Int] = []
    var sawDiscard = false
    var sawReplacedSelf = false
    // The type whose body is being parsed, and whether it is generic.
    var aliasOwner = ""
    // After `@_silgen_name`: the function may have no body.
    var pendingSilgen = false
    // Where the `?` of a ternary whose first value is an assignment is.
    var assignedBranch = noPlace
    // How many type aliases around this one are being expanded.
    var expanding = 0
    var nestPrefix = ""
    // Nested types and type aliases, hoisted to the top level.
    var nested: [Item] = []
    var imports: [String] = []
    var exposes: [String] = []
    var exposed: [String] = []
    var exposedAt: [Int] = []
    var cdecls: [CDecl] = []
    // Whether the conformance list just read said `@unchecked Sendable`.
    var unchecked = false
    var uncheckedSendable: [String] = []
    var uncheckedAt: [Int] = []
    var finalClasses: [String] = []
    var finalAt: [Int] = []
    var requiredInits: [Int] = []
    var convenienceInits: [Int] = []
    var mains: [Int] = []
    // Of the closure being parsed: see `Closure.usedParams`.
    // Whether it parses the value in a string's `\(...)`.
    var interpolated = false
    var usedParams = 0
    var operators = OperatorTable()
    // How many variables were made for result builders.
    var builtCount = 0
    // The precedence group of the operator to the left of the operand here.
    var leftGroup: Int? = nil

    func peek(_ n: Int) -> Tok {
        let i = pos + n
        return i < toks.count ? toks[i].tok : Tok.eof
    }

    func token() -> Token {
        return toks[pos < toks.count ? pos : toks.count - 1]
    }

    // Where the next token starts.
    func here() -> Int {
        return token().at
    }

    // Where the last token read starts.
    func lastPlace() -> Int {
        return toks[pos > 0 ? pos - 1 : 0].at
    }

    // Where the last token read ends.
    func lastEnd() -> Int {
        return toks[pos > 0 ? pos - 1 : 0].end
    }

    mutating func bump() -> Tok {
        let t = peek(0)
        if case .ident(let n) = t, n.hasPrefix("$"), let number = Int(String(n.dropFirst())), number >= usedParams {
            usedParams = number + 1
        }
        if pos < toks.count - 1 {
            pos += 1
        }
        return t
    }

    func isPunct(_ p: String) -> Bool {
        return isPunctAt(0, p)
    }

    func isPunctAt(_ n: Int, _ p: String) -> Bool {
        return punctAt(n) == p
    }

    // The punctuation or keyword at `n` tokens ahead, or "".
    func punctAt(_ n: Int) -> String {
        switch peek(n) {
        case .punct(let q):
            return q
        default:
            return ""
        }
    }

    // The identifier at `n` tokens ahead, or "".
    func identAt(_ n: Int) -> String {
        switch peek(n) {
        case .ident(let q):
            return q
        default:
            return ""
        }
    }

    func atEnd() -> Bool {
        switch peek(0) {
        case .eof:
            return true
        default:
            return false
        }
    }

    func isIdent(_ word: String) -> Bool {
        return identAt(0) == word
    }

    mutating func eat(_ p: String) -> Bool {
        if isPunct(p) {
            _ = bump()
            return true
        }
        return false
    }

    mutating func eatIdent(_ n: String) -> Bool {
        if isIdent(n) {
            _ = bump()
            return true
        }
        return false
    }

    mutating func expect(_ p: String, _ what: String = "") throws {
        if !eat(p) {
            throw ParseError(message: "expected '\(p)' \(what), found \(found())")
        }
    }

    // The next token, as error messages name it.
    func found() -> String {
        switch peek(0) {
        case .ident(let n):
            return "identifier '\(n)'"
        case .int(let v):
            return "integer literal '\(literalDecimal(v))'"
        case .float(let v):
            return "floating-point literal '\(plainDecimal(v))'"
        case .str, .regex:
            return "string literal"
        case .punct(let p):
            return "'\(p)'"
        case .custom(_, let op):
            return "'\(op)'"
        case .eof:
            return "end of file"
        }
    }

    // `await` is a plain name before a newline or a closing token.
    func awaitIsName() -> Bool {
        if pos + 1 < toks.count && toks[pos + 1].newlineBefore {
            return true
        }
        switch peek(1) {
        case .eof:
            return true
        case .punct(let p):
            return p == "=" || p == ")" || p == "," || p == ":" || p == "." || p == "]" || p == "}"
        default:
            return false
        }
    }

    // Whether `unsafe` (Swift 6.2) is the contextual keyword here: it is
    // followed, on the same line, by the start of an expression.
    func unsafeKeyword() -> Bool {
        if !isIdent("unsafe") || pos + 1 >= toks.count || toks[pos + 1].newlineBefore {
            return false
        }
        switch peek(1) {
        case .ident, .int, .float, .str:
            return true
        case .punct(let p):
            if p == "self" || p == "true" || p == "false" || p == "nil" {
                return true
            }
            return (p == "(" || p == "[" || p == "&") && toks[pos + 1].spaceBefore
        default:
            return false
        }
    }

    mutating func expr() throws -> Expr {
        let at = here()
        return try exprInner().placed(at, end: lastEnd())
    }

    mutating func exprInner() throws -> Expr {
        if unsafeKeyword() {
            // `unsafe` covers everything to its right and changes nothing.
            _ = bump()
            let e = try expr()
            unsafeSpans.append((e.at, e.end))
            return e
        }
        if isIdent("await") && !awaitIsName() {
            _ = bump()
            return .awaitExpr(try expr())
        }
        if isIdent("try") {
            _ = bump()
            var kind = "plain"
            if !token().spaceBefore {
                if eat("?") {
                    kind = "optional"
                } else if eat("!") {
                    kind = "forced"
                }
            }
            return .tryExpr(kind, try expr())
        }
        return try loose(try ternary(), 0)
    }

    // The operators after `start` that bind as loosely as the ternary one or
    // assignment, from the level `least` on.
    mutating func loose(_ start: Expr, _ least: Int) throws -> Expr {
        var lhs = start
        while true {
            guard case .custom(.infix, let op) = peek(0) else {
                return lhs
            }
            let group = operators.group(op)
            let level = operators.groups[group].level
            if level < least {
                return lhs
            }
            _ = bump()
            let isRight = operators.groups[group].assoc == "right"
            let rhs = try loose(try ternary(), isRight ? level : level + 1)
            lhs = operatorCall(op, lhs, rhs)
            if case .custom(.infix, let next) = peek(0), !isRight || operators.group(next) != group {
                try beside(group, operators.group(next))
            }
        }
    }

    mutating func ternary() throws -> Expr {
        let start = here()
        let cond = try binary(2 * OperatorTable.step + 1)
        if isPunct("?") && token().spaceBefore {
            let question = pos
            _ = bump()
            let a = try expr()
            if assignmentMarks.contains(punctAt(0)) {
                assignedBranch = question
            }
            try expect(":", "in ternary expression")
            let isMarked = isIdent("try") || (isIdent("await") && !awaitIsName()) || unsafeKeyword()
            let b = isMarked ? try expr() : try ternary()
            return Expr.ternary(cond, a, b).placed(start, end: lastEnd())
        }
        return cond
    }

    func binaryOperator() -> String? {
        let p = punctAt(0)
        return binaryPrecedence(p) > 0 ? p : nil
    }

    mutating func binary(_ minPrec: Int) throws -> Expr {
        // `..<b` and `...b` as values.
        if (isPunct("..<") || isPunct("...")) && minPrec <= Prec.range {
            let at = here()
            let name = isPunct("...") ? "PartialRangeThrough" : "PartialRangeUpTo"
            _ = bump()
            let bound = try binary(Prec.range + 1)
            return try binaryRest(oneSided(name, bound).placed(at, end: lastEnd()), minPrec)
        }
        let left = leftGroup
        leftGroup = nil
        let start = try unary()
        leftGroup = left
        return try binaryRest(start, minPrec)
    }

    // The operators after `start`, binding at least as tightly as `minPrec`.
    mutating func binaryRest(_ start: Expr, _ minPrec: Int) throws -> Expr {
        var lhs = start
        // The group of the operator to the left.
        var left = leftGroup
        leftGroup = nil
        while true {
            if case .custom(.infix, let op) = peek(0) {
                let group = operators.group(op)
                try beside(left, group)
                let level = operators.groups[group].level
                if level < minPrec {
                    break
                }
                _ = bump()
                leftGroup = group
                let rhs = try binary(operators.groups[group].assoc == "right" ? level : level + 1)
                leftGroup = nil
                lhs = operatorCall(op, lhs, rhs)
                left = group
                continue
            }
            if minPrec <= Prec.coalesce && (isIdent("is") || isIdent("as")) {
                var kind = identAt(0)
                _ = bump()
                if kind == "as" && !token().spaceBefore {
                    if eat("?") {
                        kind = "as?"
                    } else if eat("!") {
                        kind = "as!"
                    }
                }
                lhs = Expr.cast(lhs, kind, try typeRef()).placed(lhs.at, end: lastEnd())
                continue
            }
            // `a...` as a value.
            if isPunct("...") && Prec.range >= minPrec && endsRange() {
                // (A subscript takes it as it is.)
                if isPunctAt(1, "]") {
                    break
                }
                _ = bump()
                lhs = oneSided("PartialRangeFrom", lhs).placed(lhs.at, end: lastEnd())
                continue
            }
            // `a..<b` and `a...b` as values.
            if (isPunct("..<") || isPunct("...")) && Prec.range >= minPrec {
                let closed = isPunct("...")
                _ = bump()
                let rhs = try binary(Prec.range + 1)
                let ends = [Arg(label: "", value: lhs), Arg(label: "", value: rhs)]
                lhs = Expr.call(.name(closed ? "__tsClosedRange" : "__tsRange"), ends).placed(lhs.at, end: lastEnd())
                continue
            }
            if isPunct("??") && Prec.coalesce >= minPrec {
                let opAt = here()
                _ = bump()
                lhs = Expr.coalesce(lhs, try binary(Prec.coalesce)).placed(lhs.at, opAt, end: lastEnd())
                continue
            }
            guard let op = binaryOperator() else {
                break
            }
            let prec = binaryPrecedence(op)
            let group = OperatorTable.standard(prec)
            try beside(left, group)
            if prec < minPrec {
                break
            }
            let opAt = here()
            // `a/ b` and `a/` at the end of a line.
            let next = toks[min(pos + 1, toks.count - 1)]
            if !token().spaceBefore && !token().newlineBefore && (next.spaceBefore || endsRange()) {
                throw ParseError(message: "'\(op)' is not a postfix unary operator", at: opAt)
            }
            _ = bump()
            leftGroup = group
            let rhs = try binary(prec + 1)
            leftGroup = nil
            left = group
            if prec == Prec.cmp, let next = binaryOperator(), binaryPrecedence(next) == Prec.cmp {
                throw ParseError(
                    message: "adjacent operators are in non-associative precedence group 'ComparisonPrecedence'",
                    notes: ["add parentheses around the '\(op)' comparison"])
            }
            lhs = Expr.binary(op, lhs, rhs).placed(lhs.at, opAt, end: lastEnd())
        }
        return lhs
    }

    mutating func unary() throws -> Expr {
        let at = here()
        return try unaryInner().placed(at, end: lastEnd())
    }

    // Checks that an operator of `group` can follow one of the group `left`.
    func beside(_ left: Int?, _ group: Int) throws {
        guard let left else {
            return
        }
        let name = operators.groups[group].name
        if left == group {
            // Swift's own groups are looked at where they are parsed.
            if case .custom = peek(0), operators.groups[group].assoc == "none" {
                throw ParseError(message: "adjacent operators are in non-associative precedence group '\(name)'")
            }
        } else if !operators.related(left, group) {
            let other = operators.groups[left].name
            throw ParseError(message: "adjacent operators are in unordered precedence groups '\(other)' and '\(name)'")
        }
    }

    // An operator as a function: `reduce(0, +)` is `{ $0 + $1 }`.
    mutating func operatorValue() -> Expr? {
        if !isPunctAt(1, ")") && !isPunctAt(1, ",") && !isPunctAt(1, "]") {
            return nil
        }
        let start = here()
        var body = Expr.name("$0")
        var usedParams = 2
        var assignment: Stmt? = nil
        if case .custom(let fix, let op) = peek(0) {
            _ = bump()
            body = body.placed(start, end: lastEnd())
            if fix == .infix {
                body = operatorCall(op, body, Expr.name("$1").placed(start, end: lastEnd()))
            } else {
                body = operatorCall(fix.function(op), body, nil)
                usedParams = 1
            }
        } else if isPunct("!") || isPunct("~") {
            let op = isPunct("!") ? "!" : "~"
            _ = bump()
            body = .unary(op, body)
            usedParams = 1
        } else if punctAt(0) != "=" && assignmentMarks.contains(punctAt(0)) {
            let op = punctAt(0)
            // `reduce(into: 0, +=)`
            _ = bump()
            assignment = Stmt.assign(body, op, .name("$1")).placed(start, end: lastEnd())
        } else if let op = binaryOperator() {
            // (`-` can be of one value, too: see `negation` in checker.swift.)
            _ = bump()
            body = .binary(op, body, .name("$1"))
        } else {
            return nil
        }
        let statement = assignment ?? Stmt.expr(body).placed(start, end: lastEnd())
        let function = Closure(params: [], implicitParams: true, ret: nil, body: [statement], usedParams: usedParams)
        return Expr.closure(function).placed(start, end: lastEnd())
    }

    mutating func unaryInner() throws -> Expr {
        if let value = operatorValue() {
            return value
        }
        if case .custom(.prefix, let op) = peek(0) {
            let start = here()
            _ = bump()
            return operatorCall(Fix.prefix.function(op), try unary(), nil).placed(start, end: lastEnd())
        }
        var op = ""
        if isPunct("-") {
            op = "-"
        } else if isPunct("!") {
            op = "!"
        } else if isPunct("~") {
            op = "~"
        } else if isPunct("+") {
            _ = bump()
            return try unary()
        } else if isPunct("&") {
            _ = bump()
            return .inOut(try unary())
        } else if isIdent("copy") && (!identAt(1).isEmpty || isPunctAt(1, "self"))
            && !toks[pos + 1].newlineBefore
        {
            // `copy x` is `x`: values are copied where they need to be.
            _ = bump()
            return try postfix()
        } else if isIdent("consume") && (!identAt(1).isEmpty || isPunctAt(1, "self")) && !toks[pos + 1].newlineBefore {
            _ = bump()
            return .consume(try postfix())
        } else {
            return try postfix()
        }
        let start = here()
        _ = bump()
        if (isPunct("-") || isPunct("!") || isPunct("~") || isPunct("+")) && !token().spaceBefore {
            throw ParseError(
                message: "unary operators must not be juxtaposed; parenthesize inner expression", at: start)
        }
        // `-9223372036854775808` is `Int.min`.
        if op == "-" {
            switch peek(0) {
            case .int(let text) where withoutUnderscores(text) == "9223372036854775808":
                _ = bump()
                let tight = !token().spaceBefore
                let newline = token().newlineBefore
                if isPunct(".") || (tight && (isPunct("!") || isPunct("?")))
                    || (!newline && (isPunct("[") || isPunct("(")))
                {
                    throw ParseError(message: "unsupported: integer out of range")
                }
                return .int(Int.min)
            default:
                break
            }
        }
        let operand = try unary()
        if op == "-" {
            switch operand.kind {
            case .int(let v):
                return .int(-v)
            case .bigInt(let v):
                return .bigInt("-" + v)
            case .float(let v):
                return .float("-" + v)
            default:
                break
            }
        }
        return .unary(op, operand)
    }

    mutating func postfix() throws -> Expr {
        if isPunct("\\") {
            return try keyPath()
        }
        return try postfixOf(try primary())
    }

    // `\Person.name` or `\.name`: a call of `keyPathName` with the closure
    // that reads what it leads to.
    mutating func keyPath() throws -> Expr {
        let at = here()
        _ = bump()
        var params: [Param] = []
        var name = "$0"
        if !isPunct(".") {
            let place = here()
            name = "$root"
            params.append(Param(name: name, type: try typeRef(), at: place))
        }
        if !isPunct(".") {
            throw ParseError(message: "expected key path expression to have a component", at: at, end: lastEnd())
        }
        // `\.[0]`
        if isPunctAt(1, "[") || isPunctAt(1, "?") || isPunctAt(1, "!") {
            _ = bump()
        }
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        var body = try postfixOf(Expr.name(name).placed(at, end: at + 1))
        // `\.self`
        if case .member(let base, "self") = body.kind {
            body = base
        }
        var c = Closure(params: params, implicitParams: params.isEmpty, ret: nil, body: [])
        body = try held(body, &c)
        c.body = [Stmt(kind: .expr(body), at: at, end: lastEnd())]
        c.usedParams = 1
        let closure = Expr.closure(c).placed(at, end: lastEnd())
        return Expr.call(.name(keyPathName), [Arg(label: "", value: closure)]).placed(at, end: lastEnd())
    }

    // The part `e` of a key path, in which `c` has captured the indices: they
    // have the values of when the key path is made.
    func held(_ e: Expr, _ c: inout Closure) throws -> Expr {
        let kind: ExprKind
        switch e.kind {
        case .subscriptExpr(let x, let i):
            if case .tuple(let labels, let all) = i.kind {
                var elems: [Expr] = []
                for one in all {
                    elems.append(try heldIndex(one, &c))
                }
                kind = .subscriptExpr(try held(x, &c), Expr.tuple(labels, elems).placed(like: i))
            } else {
                let index = try heldIndex(i, &c)
                kind = .subscriptExpr(try held(x, &c), index)
            }
        case .subscriptDefault(let x, let i, let d):
            let index = try heldIndex(i, &c)
            let other = try heldIndex(d, &c)
            kind = .subscriptDefault(try held(x, &c), index, other)
        case .member(let x, let m):
            kind = .member(try held(x, &c), m)
        case .field(let x, let k):
            kind = .field(try held(x, &c), k)
        case .force(let x):
            kind = .force(try held(x, &c))
        case .bind(let x):
            kind = .bind(try held(x, &c))
        case .optional(let x):
            kind = .optional(try held(x, &c))
        case .call:
            throw ParseError(message: "key paths to methods are not supported yet", at: e.at, end: e.end)
        default:
            return e
        }
        return Expr(kind: kind, at: e.at, nameAt: e.nameAt, end: e.end)
    }

    func heldIndex(_ i: Expr, _ c: inout Closure) throws -> Expr {
        switch i.kind {
        case .int, .str:
            return i
        default:
            break
        }
        if !isSteady(i) {
            throw ParseError(message: "calls in the subscript of a key path are not supported yet", at: i.at, end: i.end)
        }
        let name = "$k\(c.captureNames.count)"
        c.captureNames.append(name)
        c.captureValues.append(i)
        return Expr.name(name).placed(like: i)
    }

    // Whether `e` has the same value, and does nothing else, when evaluated
    // twice in a row.
    func isSteady(_ e: Expr) -> Bool {
        switch e.kind {
        case .int, .str, .bool, .name, .selfRef, .implicitMember:
            return true
        case .member(let x, _), .paren(let x), .unary(_, let x):
            return isSteady(x)
        case .binary(_, let a, let b):
            return isSteady(a) && isSteady(b)
        default:
            return false
        }
    }

    // After the type `e`: `Int?.none` and `Optional<Int>.some(1)`, which are
    // `nil as Int?` and `1 as Int?`.
    mutating func optionalCase(_ e: Expr) throws -> Expr? {
        var type = TypeRef.name("")
        var dot = 0
        switch e.kind {
        case .name(let n):
            guard isPunct("?"), !token().spaceBefore, let c = n.first, c >= "A" && c <= "Z" else {
                return nil
            }
            type = TypeRef(kind: .optional(TypeRef.name(n).placed(e.at, end: e.end))).placed(e.at, end: e.end)
            dot = 1
        case .typeExpr(let t):
            switch t.kind {
            case .optional:
                type = t
            case .generic("Optional", let args):
                type = TypeRef(kind: .optional(args[0])).placed(t.at, end: t.end)
            default:
                return nil
            }
        default:
            return nil
        }
        let labeled = !identAt(dot + 1).isEmpty && isPunctAt(dot + 2, ":")
        let made = isPunctAt(dot, "(") && !toks[pos + dot].spaceBefore && !isPunctAt(dot + 1, ")") && !labeled
        let name = isPunctAt(dot, ".") ? identAt(dot + 1) : ""
        let some = made || name == "some" && isPunctAt(dot + 2, "(")
        if name != "none" && !some {
            return nil
        }
        for _ in 0..<(made ? dot : dot + 2) {
            _ = bump()
        }
        var value = Expr.null.placed(lastPlace(), end: lastEnd())
        if some {
            _ = bump()
            let saved = noTrailing
            noTrailing = false
            defer { noTrailing = saved }
            value = try expr()
            try expect(")", "to end argument list")
        }
        return Expr.cast(value, "as", type).placed(e.at, end: lastEnd())
    }

    mutating func postfixOf(_ start: Expr) throws -> Expr {
        var e = start
        var chained = false
        while true {
            let tight = !token().spaceBefore
            if let made = try optionalCase(e) {
                e = made
                continue
            }
            if case .custom(.postfix, let op) = peek(0) {
                _ = bump()
                e = operatorCall(Fix.postfix.function(op), e, nil).placed(e.at, end: lastEnd())
                continue
            }
            if isPunct("!") && tight {
                _ = bump()
                e = Expr.force(e).placed(e.at, end: lastEnd())
                continue
            }
            if isPunct("?") && tight && inPattern && [":", ",", ")", "where"].contains(punctAt(1)) {
                break
            }
            // `a??.b`, where `a` is an optional optional.
            if isPunct("??") && tight && (isPunctAt(1, ".") || isPunctAt(1, "[")) && !toks[pos + 1].spaceBefore {
                _ = bump()
                e = Expr.bind(e).placed(e.at, end: lastEnd())
                e = Expr.bind(e).placed(e.at, end: lastEnd())
                chained = true
                continue
            }
            if isPunct("?") && tight {
                _ = bump()
                e = Expr.bind(e).placed(e.at, end: lastEnd())
                chained = true
                // `a?.b`, `a?[i]` or `f?(x)`.
                let tightOpen = (isPunct("[") || isPunct("(")) && !token().spaceBefore
                // `a? += b` changes what `a` holds, when it holds something.
                if assignmentMarks.contains(punctAt(0)) {
                    continue
                }
                if !isPunct(".") && !tightOpen {
                    throw ParseError(message: "expected '.', '[' or '(' after '?' in optional chain")
                }
                continue
            }
            if isPunct("[") && !token().newlineBefore {
                let open = here()
                _ = bump()
                // `a[i]`, or `g[x, y]` / `m[row: 1]` (a user subscript's
                // arguments, as a tuple).
                var label = ""
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    _ = bump()
                    _ = bump()
                }
                // (A range among several is a value like any other.)
                let start = pos
                var index = label.isEmpty ? try subscriptIndex() : try expr()
                if label.isEmpty && isPunct(",") && !isPunctAt(1, "default") {
                    pos = start
                    index = try expr()
                }
                if !label.isEmpty || (isPunct(",") && !isPunctAt(1, "default")) {
                    var labels = [label]
                    var elems = [index]
                    while eat(",") {
                        var l = ""
                        if !identAt(0).isEmpty && isPunctAt(1, ":") {
                            l = identAt(0)
                            _ = bump()
                            _ = bump()
                        }
                        labels.append(l)
                        elems.append(try expr())
                    }
                    index = Expr.tuple(labels, elems).placed(open, end: lastEnd())
                }
                if eat(",") {
                    if !isPunct("default") {
                        throw ParseError(message: "expected 'default:' in subscript, found \(found())")
                    }
                    _ = bump()
                    try expect(":", "after 'default'")
                    let dflt = try expr()
                    try expect("]", "to end subscript")
                    e = Expr.subscriptDefault(e, index, dflt).placed(e.at, end: lastEnd())
                    continue
                }
                try expect("]", "to end subscript")
                e = Expr.subscriptExpr(e, index).placed(e.at, end: lastEnd())
                continue
            }
            if isPunct("(") && !token().newlineBefore {
                var isName = false
                switch e.kind {
                case .name:
                    isName = true
                default:
                    break
                }
                if isName {
                    break
                }
                _ = bump()
                let args = try callArgs()
                try expect(")", "to end argument list")
                e = Expr.call(.value(e), args).placed(e.at, end: lastEnd())
                continue
            }
            if isPunct("{") && !noTrailing && !token().newlineBefore && !observed() {
                // `grid[2] { ... }`: the last argument of it.
                if case .subscriptExpr(let base, let index) = e.kind {
                    _ = bump()
                    let closure = try trailingClosure()
                    var labels = [""]
                    var elems = [index]
                    if case .tuple(let l, let all) = index.kind {
                        labels = l
                        elems = all
                    }
                    let all = Expr.tuple(labels + [""], elems + [closure]).placed(index.at, end: index.end)
                    e = Expr.subscriptExpr(base, all).placed(e.at, end: lastEnd())
                    continue
                }
                var callee: Callee? = nil
                var args: [Arg] = []
                switch e.kind {
                case .call(let c, let a):
                    callee = c
                    args = a
                case .member(let base, let name):
                    callee = .method(base, name)
                case .name(let name):
                    callee = .name(name)
                case .implicitMember(let name):
                    callee = .implicit(name)
                case .paren:
                    // `(tag.class("x")) { ... }`: of what is in there.
                    callee = .value(e)
                default:
                    break
                }
                if let c = callee {
                    _ = bump()
                    args.append(Arg(label: "", value: try trailingClosure()))
                    // More of them, with labels: `f { ... } onCancel: { ... }`.
                    while (!identAt(0).isEmpty || isPunct("_")) && isPunctAt(1, ":") && isPunctAt(2, "{") {
                        let label = identAt(0)
                        _ = bump()
                        _ = bump()
                        _ = bump()
                        args.append(Arg(label: label, value: try trailingClosure()))
                    }
                    e = Expr(kind: .call(c, args), at: e.at, nameAt: e.nameAt, end: lastEnd())
                    continue
                }
            }
            if !isPunct(".") {
                break
            }
            _ = bump()
            var name = ""
            let next = found()
            let start = here()
            switch bump() {
            case .int(let text):
                e = Expr.field(e, try intValue(text)).placed(e.at, start, end: lastEnd())
                continue
            case .ident(let n):
                name = n
            case .punct(let p) where p == "init" || p == "default" || p == "self":
                name = p
            default:
                throw ParseError(message: "expected member name following '.', found \(next)", at: start)
            }
            name = withLabels(name)
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")", "to end argument list")
                e = Expr(kind: .call(.method(e, name), args), at: e.at, nameAt: start, end: lastEnd())
            } else {
                e = Expr(kind: .member(e, name), at: e.at, nameAt: start, end: lastEnd())
            }
        }
        return chained ? Expr.optional(e).placed(e.at, end: lastEnd()) : e
    }

    // A closure after a call, past its `{`.
    mutating func trailingClosure() throws -> Expr {
        let open = lastPlace()
        let saved = noTrailing
        noTrailing = false
        var closure = try closureExpr()
        noTrailing = saved
        if case .closure(var c) = closure.kind {
            c.trailing = true
            closure = Expr.closure(c)
        }
        closure.at = open
        closure.end = lastEnd()
        return closure
    }

    // `a[i]`, or a range (`i..<j`, `i...j`, `i...`, `..<j`, `...j`): a call
    // of the marker `__tsSliceIndex`, as in the Rust parser.
    mutating func subscriptIndex() throws -> Expr {
        let at = here()
        return try subscriptIndexInner().placed(at, end: lastEnd())
    }

    mutating func subscriptIndexInner() throws -> Expr {
        var args: [Arg] = []
        if !isPunct("..<") && !isPunct("...") {
            let lo = try expr()
            // `a[i..<j]` was parsed as a range value.
            if case .call(let c, let bounds) = lo.kind, case .name(let n) = c, n == "__tsRange" || n == "__tsClosedRange",
                bounds.count == 2
            {
                return .call(.name("__tsSliceIndex"), [
                    Arg(label: "from", value: bounds[0].value),
                    Arg(label: n == "__tsRange" ? "upTo" : "through", value: bounds[1].value),
                ])
            }
            if !isPunct("..<") && !isPunct("...") {
                return lo
            }
            args.append(Arg(label: "from", value: lo))
        }
        let closed = isPunct("...")
        _ = bump()
        if isPunct("]") {
            if !closed {
                throw ParseError(message: "expected an upper bound for the range")
            }
        } else {
            args.append(Arg(label: closed ? "through" : "upTo", value: try expr()))
        }
        return .call(.name("__tsSliceIndex"), args)
    }

    mutating func primary() throws -> Expr {
        optionalSome()
        let at = here()
        return try primaryParts().placed(at, end: lastEnd())
    }

    mutating func primaryParts() throws -> Expr {
        // Inside brackets and parentheses, `{` is a closure again.
        if isPunct("(") || isPunct("[") || isPunct("{") {
            let saved = noTrailing
            noTrailing = false
            defer { noTrailing = saved }
            return try primaryInner()
        }
        return try primaryInner()
    }

    mutating func primaryInner() throws -> Expr {
        let t = bump()
        switch t {
        case .int(let text):
            do {
                return .int(try intValue(text))
            } catch {
                return .bigInt(try bigLiteral(text))
            }
        case .float(let v):
            return .float(v)
        case .str(let parts):
            var pieces: [Piece] = []
            for p in parts {
                switch p {
                case .lit(let s):
                    pieces.append(.lit(s))
                case .interp(let inner):
                    var sub = Parser(toks: inner, pos: 0)
                    sub.interpolated = true
                    sub.operators = operators
                    if sub.atEnd() {
                        throw ParseError(message: "expected expression in interpolation", at: sub.here())
                    }
                    do {
                        let first = sub.pos
                        let args = try sub.callArgs()
                        if args.count == 1 && args[0].label.isEmpty {
                            pieces.append(.interp(args[0].value))
                        } else {
                            // `\(x, label: y)`
                            let at = sub.toks[first].at
                            pieces.append(.interp(Expr.call(.name(interpolateName), args).placed(at, at, end: sub.lastEnd())))
                        }
                        unsafeSpans += sub.unsafeSpans
                        usedParams = max(usedParams, sub.usedParams)
                    } catch let e as ParseError {
                        throw e.placed(sub.token())
                    }
                    if !sub.atEnd() {
                        throw ParseError(message: "expected ')' in interpolation, found \(sub.found())", at: sub.here())
                    }
                }
            }
            return .str(pieces)
        case .ident("#line") where toks[pos - 1].newlineBefore || pos == 1 && !interpolated:
            throw ParseError(message: "#line directive was renamed to #sourceLocation", at: lastPlace(), end: lastEnd())
        case .ident(let name):
            var last = 0
            while isPunctAt(last, ".") && startsUppercase(identAt(last + 1)) {
                last += 2
            }
            if isPunctAt(last, "<") && !toks[pos + last].spaceBefore && startsUppercase(name) {
                // `Stack<Int>(...)` calls a generic type's initializer.
                let save = pos
                let savedInExpr = inExpr
                inExpr = true
                defer { inExpr = savedInExpr }
                pos -= 1
                if let ty = try? typeRef(), isPunct("{"), !noTrailing, !token().newlineBefore {
                    // `Stack<Int> { ... }`: the caller adds the closure.
                    return .call(calleeOf(ty), [])
                }
                pos = save - 1
                if let ty = try? typeRef(), isPunct("("), !token().spaceBefore {
                    _ = bump()
                    let args = try callArgs()
                    try expect(")", "to end argument list")
                    return .call(calleeOf(ty), args)
                }
                pos = save - 1
                // (`(Int, Set<Int>).self`)
                if let ty = try? typeRef(), isPunct(".") || isPunct(")") || isPunct("]") || isPunct(",") {
                    return .typeExpr(ty)
                }
                pos = save
            }
            // `(any P).self`
            if name == "any" && identAt(0) != "" && !token().newlineBefore {
                let save = pos
                pos -= 1
                if let ty = try? typeRef(), isPunct(")") {
                    return .typeExpr(ty)
                }
                pos = save
            }
            let labeled = withLabels(name)
            if labeled != name {
                return .name(labeled)
            }
            // `typealias Id = Int`, `Id(5)` and `Id.max`.
            if isPunct(".") || isPunct("(") || isPunct("["), case .ident(let written) = toks[pos - 1].tok, written == name {
                let start = lastPlace()
                let end = lastEnd()
                let (name, alias) = plainType(name)
                let ty = TypeRef.name(name).placed(start, end: end)
                if alias && (isPunct(".") || isPunct("[")) {
                    return .typeExpr(ty)
                }
                if isPunct("(") && !token().newlineBefore {
                    _ = bump()
                    let args = try callArgs()
                    try expect(")", "to end argument list")
                    return .call(alias ? .type(ty) : .name(name), args)
                }
                return .name(name)
            }
            return .name(name)
        case .punct(let p):
            return try primaryPunct(p)
        case .regex:
            throw ParseError(message: "expected expression, found regular expression", at: lastPlace(), end: lastEnd())
        case .custom(_, let op):
            throw ParseError(message: "expected expression, found '\(op)'", at: lastPlace(), end: lastEnd())
        case .eof:
            throw ParseError(message: "expected expression, found end of file", at: here())
        }
    }

    mutating func primaryPunct(_ p: String) throws -> Expr {
        switch p {
        case "true":
            return .bool(true)
        case "false":
            return .bool(false)
        case "nil":
            return .null
        case "self":
            return .selfRef
        case "{":
            return try closureExpr()
        case ".":
            var name = identAt(0)
            let start = here()
            if isPunct("init") && (isPunctAt(1, "(") || isPunctAt(1, "{")) {
                // `.init(x)`, of the type that is expected here.
                name = "init"
            }
            if name.isEmpty {
                throw ParseError(message: "expected member name following '.', found \(found())")
            }
            _ = bump()
            if isPunct("(") && !token().newlineBefore {
                _ = bump()
                let args = try callArgs()
                try expect(")", "to end argument list")
                return Expr(kind: .call(.implicit(name), args), nameAt: start)
            }
            return Expr(kind: .implicitMember(name), nameAt: start)
        case "[":
            return try collection()
        case "(":
            let open = lastPlace()
            var labels: [String] = []
            var elems: [Expr] = []
            if eat(")") {
                return .tuple([], [])
            }
            while true {
                var label = ""
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    _ = bump()
                    _ = bump()
                }
                labels.append(label)
                // `(a, _) = f()` (see `apart`).
                if isPunct("_") && (isPunctAt(1, ",") || isPunctAt(1, ")")) {
                    _ = bump()
                    elems.append(Expr.name("_").placed(lastPlace(), end: lastEnd()))
                } else {
                    elems.append(try expr())
                }
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to match '('")
            if elems.count == 1 && labels[0].isEmpty {
                return .paren(elems[0])
            }
            if elems.count == 1 {
                throw ParseError(message: "cannot create a single-element tuple with an element label", at: open, end: lastEnd())
            }
            try distinctLabels(labels, open)
            return .tuple(labels, elems)
        case "if", "switch":
            throw misplacedBranches(p, lastPlace(), lastEnd())
        default:
            throw ParseError(message: "expected expression, found '\(p)'", at: lastPlace())
        }
    }

    // After `[`: an array or dictionary literal.
    mutating func collection() throws -> Expr {
        // `[T](...)` calls an array type's initializer.
        let save = pos
        pos -= 1
        if let ty = try? typeRef(), isPunct("("), !token().spaceBefore {
            _ = bump()
            let args = try callArgs()
            try expect(")", "to end argument list")
            return .call(calleeOf(ty), args)
        }
        // `[T?].self`
        pos = save - 1
        var named = save
        while isPunctAt(named - pos, "[") || isPunctAt(named - pos, "(") {
            named += 1
        }
        if identAt(named - pos).first?.isUppercase == true, let ty = try? typeRef(), isPunct("."), isPunctAt(1, "self") {
            return .typeExpr(ty)
        }
        pos = save
        if isPunct(":") && isPunctAt(1, "]") {
            _ = bump()
            _ = bump()
            return .dict([], [])
        }
        var elems: [Expr] = []
        var keys: [Expr] = []
        var values: [Expr] = []
        while !isPunct("]") {
            var x = try expr()
            // `a...` in front of the bracket, which a subscript takes as it is.
            if isPunct("...") && isPunctAt(1, "]") {
                _ = bump()
                x = oneSided("PartialRangeFrom", x).placed(x.at, end: lastEnd())
            }
            if (keys.isEmpty && elems.isEmpty && isPunct(":")) || !keys.isEmpty {
                try expect(":", "between dictionary key and value")
                keys.append(x)
                values.append(try expr())
            } else {
                elems.append(x)
            }
            if !eat(",") {
                break
            }
        }
        try expect("]", "to end collection literal")
        return keys.isEmpty ? .array(elems) : .dict(keys, values)
    }

    mutating func identName(_ what: String) throws -> String {
        let n = identAt(0)
        if n.isEmpty || isAttribute() {
            throw ParseError(message: "expected \(what), found \(found())")
        }
        if n == "try" && token().end - token().at == 3 {
            throw ParseError(message: "keyword 'try' cannot be used as an identifier here")
        }
        nameAt = here()
        _ = bump()
        return n
    }

    // A protocol in a conformance list: `@unchecked Sendable` is `Sendable`.
    mutating func protocolName() throws -> String {
        if isIdent("@unchecked") && identAt(1) == "Sendable" {
            _ = bump()
            unchecked = true
        }
        // (The type and the protocol are another module's: it changes nothing.)
        if isIdent("@retroactive") {
            _ = bump()
        }
        return unaliased(try identName("protocol name"))
    }

    // Records that type `name` was declared `@unchecked Sendable`, if its
    // conformance list said so.
    mutating func noteUnchecked(_ name: String, _ place: Int) {
        if unchecked {
            unchecked = false
            uncheckedSendable.append(name)
            uncheckedAt.append(place)
        }
    }

    // `nonisolated` or `nonisolated(unsafe)` before a declaration: "",
    // "nonisolated" or "unsafe".
    mutating func nonisolatedModifier() -> String {
        // `static nonisolated(unsafe) var x`: the other way round.
        if isIdent("static") && identAt(1) == "nonisolated" {
            let n = isPunctAt(2, "(") ? 5 : 2
            if pos + n < toks.count {
                var first = toks[pos]
                for i in 1..<n {
                    toks[pos + i - 1] = toks[pos + i]
                }
                toks[pos].newlineBefore = first.newlineBefore
                first.newlineBefore = false
                toks[pos + n - 1] = first
            }
        }
        if !isIdent("nonisolated") {
            return ""
        }
        let unsafe = isPunctAt(1, "(") && identAt(2) == "unsafe" && isPunctAt(3, ")")
        let next = unsafe ? 4 : 1
        let decl =
            ["func", "var", "let", "init"].contains(punctAt(next))
            || ["static", "subscript", "final"].contains(identAt(next))
        if !decl || toks[pos + next].newlineBefore {
            return ""
        }
        for _ in 0..<next {
            _ = bump()
        }
        return unsafe ? "unsafe" : "nonisolated"
    }

    mutating func protocolList(_ same: inout [AssocReq]) throws -> [String] {
        let out = try constraintList("", &same)
        for r in same {
            if case .inherits(_, let at, let t) = r, case .generic(let name, _) = t.kind {
                throw ParseError(message: "'\(name)<...>' is not supported as a constraint here yet", at: at)
            }
        }
        return out
    }

    // `P & Q<Int>`: what `subject` (an associated type, or empty for the
    // type itself) conforms to. What `Q`'s primary associated types are
    // goes to `same`.
    mutating func constraintList(_ subject: String, _ same: inout [AssocReq]) throws -> [String] {
        var out: [String] = []
        var places: [Int] = []
        while true {
            let names = try constraint(subject, &same)
            out += names
            places += names.map { _ in nameAt }
            if !eat("&") {
                break
            }
        }
        namesAt = places
        return out
    }

    // `P` or `P<Int>`, which starts at `nameAt` then.
    mutating func constraint(_ subject: String, _ same: inout [AssocReq]) throws -> [String] {
        let name = unaliased(try identName("protocol name"))
        let start = nameAt
        if let all = try several(name, subject, &same) {
            return all
        }
        if !eat("<") {
            return [name]
        }
        let at = lastPlace()
        var args = [try typeRef()]
        while eat(",") {
            args.append(try typeRef())
        }
        try closeAngle()
        nameAt = start
        guard let primary = operators.primary[name] else {
            // A generic class.
            same.append(.inherits(subject, start, TypeRef.generic(name, args).placed(start, end: lastEnd())))
            return []
        }
        if primary.isEmpty {
            throw ParseError(
                message: "protocol '\(name)' does not have primary associated types that can be constrained", at: start)
        }
        if primary.count != args.count {
            let how = args.count > primary.count ? "many" : "few"
            throw ParseError(
                message:
                "protocol type '\(name)' specialized with too \(how) type arguments (got \(args.count), but expected \(primary.count))",
                at: start)
        }
        // (Whether a sequence of the library fails is not known: it throws if
        // its iterator says so.)
        let hidden = name == "AsyncSequence" || name == "AsyncIteratorProtocol"
        for k in 0..<args.count where !(hidden && primary[k] == "Failure") {
            same.append(.same(subject.isEmpty ? primary[k] : "\(subject).\(primary[k])", at, args[k]))
        }
        return [name]
    }

    // The protocols that the alias `name`, which starts at `nameAt`, stands
    // for, if it is one for several.
    mutating func several(_ name: String, _ subject: String, _ same: inout [AssocReq]) throws -> [String]? {
        guard let m = operators.typeMacros[name], m.several else {
            return nil
        }
        let start = nameAt
        let saved = try enter(name, m, start)
        defer { leave(saved) }
        let all = try constraintList(subject, &same)
        nameAt = start
        return all
    }

    // The `>` closing generic arguments, splitting a `>>` token.
    mutating func closeAngle() throws {
        if isPunct(">>") {
            // Two tokens from now on, so that parsing again from an earlier
            // position sees both.
            let first = Token(
                tok: .punct(">"), newlineBefore: toks[pos].newlineBefore, spaceBefore: toks[pos].spaceBefore,
                at: toks[pos].at, end: toks[pos].at == noPlace ? noPlace : toks[pos].at + 1)
            toks[pos] = Token(
                tok: .punct(">"), newlineBefore: false, spaceBefore: false, at: first.end, end: toks[pos].end)
            toks.insert(first, at: pos)
            pos += 1
            return
        }
        try expect(">", "to end generic argument list")
    }

    // `(a: 1, a: 2)`: the elements of a tuple have names of their own.
    func distinctLabels(_ labels: [String], _ open: Int) throws {
        for k in 0..<labels.count where !labels[k].isEmpty && labels[..<k].contains(labels[k]) {
            throw ParseError(message: "cannot create a tuple with a duplicate element label", at: open, end: lastEnd())
        }
    }

    // Refuses `inout @escaping T`, after the `inout`.
    func noEscapingInout() throws {
        if isIdent("@escaping") {
            throw ParseError(message: "inout expression is implicitly escaping")
        }
    }

    // The type of a closure's parameter: `T` or `inout T`.
    mutating func parameterType() throws -> TypeRef {
        let at = here()
        if !isIdent("inout") {
            return try typeRef()
        }
        _ = bump()
        try noEscapingInout()
        let t = try typeRef()
        return TypeRef.generic(inoutName, [t]).placed(at, end: lastEnd())
    }

    mutating func typeRef() throws -> TypeRef {
        let at = here()
        typeDepth += 1
        defer { typeDepth -= 1 }
        return try typeRefInner().placed(at, end: lastEnd())
    }

    mutating func typeRefInner() throws -> TypeRef {
        let attributes = here()
        let attributesEnd = token().end
        var autoclosure = false
        var concurrent = false
        while identAt(0).hasPrefix("@") {
            let a = identAt(0)
            if !typeAttributes.contains(a) {
                throw ParseError(message: "unknown attribute '\(a.dropFirst())'")
            }
            autoclosure = autoclosure || a == "@autoclosure"
            concurrent = concurrent || a == "@concurrent"
            _ = bump()
            if a == "@convention" && isPunctAt(0, "(") && isPunctAt(2, ")") {
                _ = bump()
                let convention = try identName("the name of a convention")
                if !["c", "block", "thin", "swift"].contains(convention) {
                    throw ParseError(
                        message: "convention '\(convention)' not supported", at: attributes, end: attributesEnd)
                }
                _ = bump()
            }
        }
        if autoclosure || concurrent {
            let t = try typeRef()
            var message = ""
            if case .function(let params, _, let effects) = t.kind {
                if autoclosure && !params.isEmpty {
                    message = "argument type of '@autoclosure' parameter must be '()'"
                } else if concurrent && !effects.hasPrefix("async") {
                    message = "cannot use '@concurrent' on non-async function type"
                }
            } else if autoclosure {
                message = "'@autoclosure' only applies to function types"
            }
            if !message.isEmpty {
                throw ParseError(message: message, at: attributes, end: attributesEnd)
            }
            return t
        }
        // `sending T`
        if isIdent("sending") && (!identAt(1).isEmpty || isPunctAt(1, "(") || isPunctAt(1, "["))
            && !toks[pos + 1].newlineBefore
        {
            _ = bump()
        }
        let start = here()
        var t = TypeRef.name("")
        if eat("(") {
            var labels: [String] = []
            var elems: [TypeRef] = []
            var unnamed = noPlace
            var labeled = noPlace
            var inoutAt = noPlace
            var inoutEnd = noPlace
            while !isPunct(")") {
                var label = ""
                // `(_ name: T) -> R`
                var afterName = false
                if isPunct("_") {
                    let named = !identAt(1).isEmpty && isPunctAt(2, ":")
                    if named || isPunctAt(1, ":") {
                        unnamed = unnamed == noPlace ? here() : unnamed
                        afterName = named
                        _ = bump()
                        if !named {
                            _ = bump()
                        }
                    }
                }
                if !identAt(0).isEmpty && isPunctAt(1, ":") {
                    label = identAt(0)
                    if !afterName && labeled == noPlace {
                        labeled = here()
                    }
                    _ = bump()
                    _ = bump()
                }
                labels.append(label)
                if isIdent("consuming") && !identAt(1).isEmpty {
                    throw ParseError(message: "'consuming' parameters in function types are not supported yet")
                }
                // `(borrowing T) -> R`: closure parameters are borrowed anyway.
                if ["borrowing", "__shared", "__owned"].contains(identAt(0)) && !identAt(1).isEmpty {
                    _ = bump()
                }
                if isIdent("inout") && inoutAt == noPlace {
                    inoutAt = here()
                    inoutEnd = token().end
                }
                elems.append(try parameterType())
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to end tuple type")
            var effects = ""
            if isIdent("async") && (isPunctAt(1, "->") || identAt(1) == "throws") {
                _ = bump()
                effects = "async"
            }
            var error: TypeRef? = nil
            if isIdent("throws") && (isPunctAt(1, "->") || isPunctAt(1, "(")) {
                error = try throwsClause().1
                effects += effects.isEmpty ? "throws" : " throws"
            }
            if eat("->") {
                if labeled != noPlace {
                    let label = labels.first { !$0.isEmpty } ?? ""
                    throw ParseError(
                        message: "function types cannot have argument labels; use '_' before '\(label)'", at: labeled)
                }
                var result = try typeRef()
                if let e = error {
                    result = TypeRef.generic(throwsName, [e, result]).placed(result.at, end: result.end)
                }
                return TypeRef.function(elems, result, effects).placed(start, end: lastEnd())
            }
            if unnamed != noPlace {
                throw ParseError(message: "tuple element cannot have two labels", at: unnamed)
            }
            if inoutAt != noPlace {
                throw ParseError(message: "'inout' may only be used on parameters", at: inoutAt, end: inoutEnd)
            }
            if elems.isEmpty {
                t = .name("Void")
            } else if elems.count == 1 && labels[0].isEmpty {
                t = elems[0]
            } else if elems.count == 1 {
                throw ParseError(message: "cannot create a single-element tuple with an element label", at: start, end: lastEnd())
            } else {
                try distinctLabels(labels, start)
                t = .tuple(labels, elems)
            }
        } else if eat("[") {
            let elem = try typeRef()
            if eat(":") {
                let value = try typeRef()
                try expect("]", "to end dictionary type")
                t = .dict(elem, value)
            } else {
                try expect("]", "to end array type")
                t = .array(elem)
            }
            t = try memberTypes(t.placed(start, end: lastEnd()), start)
        } else if isIdent("any") && isPunctAt(1, "(") && !toks[pos + 1].newlineBefore {
            // `any (P & Q).Type`
            _ = bump()
            return try typeRef()
        } else if (isIdent("any") || isIdent("some")) && !identAt(1).isEmpty && !toks[pos + 1].newlineBefore {
            let any = isIdent("any")
            _ = bump()
            var same: [AssocReq] = []
            let protocols = any ? try protocolList(&same) : try constraintList("", &same)
            if !any && isPunct("?") {
                // (`(some P)?` is one.)
                throw ParseError(
                    message: "an 'opaque' type must specify only 'Any', 'AnyObject', protocols, and/or a base class",
                    at: start, end: start)
            }
            t = any ? .existential(protocols) : .opaque(protocols)
            t.namesAt = namesAt
            t.primary = same
        } else {
            // (The value of a `_` says which: see unbound.swift.)
            let name = eat("_") ? placeholderType : try identName("type name")
            let angle = isPunct("<") && !token().spaceBefore
            if name == "Dictionary" && angle {
                _ = bump()
                let k = try typeRef()
                try expect(",", "between dictionary key and value types")
                let v = try typeRef()
                try closeAngle()
                t = try memberTypes(TypeRef.dict(k, v).placed(start, end: lastEnd()), start)
            } else if (name == "Array" || name == "Optional") && angle {
                _ = bump()
                let arg = try typeRef()
                try closeAngle()
                t = name == "Array" ? .array(arg) : .optional(arg)
                t = try memberTypes(t.placed(start, end: lastEnd()), start)
            } else if angle {
                _ = bump()
                var args = [try typeRef()]
                while eat(",") {
                    args.append(try typeRef())
                }
                try closeAngle()
                if let t = try expandedMember(nil, name, args, start) {
                    return try postfixType(t, start)
                }
                t = try memberTypes(TypeRef.generic(name, args).placed(start, end: lastEnd()), start)
            } else {
                // `C.Item`: an associated or nested type.
                var full = name
                while isPunct(".") && !token().spaceBefore && identAt(1).first?.isUppercase == true
                    && (identAt(1) != "Type" || quoted(1))
                {
                    _ = bump()
                    full += "." + (try identName("member type name"))
                }
                // `Outer.Box<Int>`
                if full != name && isPunct("<") && !token().spaceBefore {
                    _ = bump()
                    var args = [try typeRef()]
                    while eat(",") {
                        args.append(try typeRef())
                    }
                    try closeAngle()
                    if let t = try expandedMember(nil, full, args, start) {
                        return try postfixType(t, start)
                    }
                    let made = TypeRef.generic(full, args).placed(start, end: lastEnd())
                    return try postfixType(try memberTypes(made, start), start)
                }
                if let m = operators.typeMacros[full], !m.params.isEmpty {
                    throw ParseError(
                        message: "reference to generic type '\(full)' requires arguments in <...>", at: start,
                        end: lastEnd())
                }
                var same: [AssocReq] = []
                if let all = try several(full, "", &same) {
                    t = .existential(all)
                    t.namesAt = all.map { _ in start }
                    t.primary = same
                    return try postfixType(t.placed(start, end: lastEnd()), start)
                }
                // `P & Q` is `any P & Q`.
                if isPunct("&") && !identAt(1).isEmpty {
                    pos -= 1
                    t = .existential(try protocolList(&same))
                    t.namesAt = namesAt
                    t.primary = same
                    return t.placed(start, end: lastEnd())
                }
                // `String.Index` is the library's `__StringIndex`.
                if full == "String.Index" || full == "Substring.Index" {
                    full = "__StringIndex"
                }
                t = .name(full)
            }
        }
        return try postfixType(t.placed(start, end: lastEnd()), start)
    }

    // The protocol or class that `written` stands for, or an alias for
    // several (`typealias Shown = CustomStringConvertible`).
    func unaliased(_ written: String) -> String {
        let (name, alias) = plainType(written)
        return !alias || operators.typeMacros[name]?.several == true ? name : written
    }

    // `name<args>`, if that is a generic type alias, perhaps of a type around
    // this place or of `base`, a type with arguments.
    mutating func expandedMember(_ base: TypeRef?, _ name: String, _ args: [TypeRef], _ start: Int) throws -> TypeRef? {
        func find(_ n: String) -> TypeMacro? {
            guard let m = operators.typeMacros[n], !m.params.isEmpty else {
                return nil
            }
            return m
        }
        var full = name
        var found = find(name)
        var around = aliasOwner
        let own = name.hasPrefix("Self.") ? String(name.dropFirst(5)) : name
        while found == nil && !around.isEmpty {
            full = around + "." + own
            found = find(full)
            around = splitLastDot(around)?[0] ?? ""
        }
        guard let m = found else {
            return nil
        }
        let end = lastEnd()
        let given = base.flatMap { genericName($0) }?.args
        if m.nested {
            // (Written in full already.)
            if name == full && base == nil && args.count == m.outer.count + m.params.count {
                return nil
            }
            if args.count != m.params.count {
                _ = try expanded(own, m, args, start)
            }
            let outer = given ?? m.outer.map { TypeRef.name($0).placed(start, end: end) }
            return TypeRef.generic(full, outer + args).placed(start, end: end)
        }
        if !own.contains(".") {
            return try expanded(full, m, args, start)
        }
        if args.count != m.params.count {
            return try expanded(full, m, args, start)
        }
        // What the names in that type mean here. (Not in the arguments.)
        var hidden: [TypeRef] = []
        var back: Chosen = []
        for k in 0..<args.count {
            hidden.append(TypeRef.name("$argument\(k)").placed(start, end: end))
            back.append(("$argument\(k)", args[k]))
        }
        var map: Chosen = []
        for n in m.members {
            let t = base.map { TypeRef(kind: .member($0, n)) } ?? .name(m.owner + "." + n)
            map.append((n, t.placed(start, end: end)))
        }
        if let given {
            for k in 0..<min(given.count, m.outer.count) {
                map.append((m.outer[k], given[k]))
            }
        }
        let t = replacedNames(replacedNames(try expanded(full, m, hidden, start), map), back)
        return TypeRef(kind: t.kind, namesAt: t.namesAt, primary: t.primary).placed(start, end: end)
    }

    // What the type alias `name`, which starts at `start`, stands for with
    // these arguments.
    mutating func expanded(_ name: String, _ m: TypeMacro, _ args: [TypeRef], _ start: Int) throws -> TypeRef {
        let end = lastEnd()
        if m.params.count != args.count {
            let how = args.count > m.params.count ? "many" : "few"
            throw ParseError(
                message:
                "generic type '\(name)' specialized with too \(how) type parameters (got \(args.count), but expected \(m.params.count))",
                at: start, end: end)
        }
        let saved = try enter(name, m, start)
        defer { leave(saved) }
        var map: Chosen = []
        for k in 0..<args.count {
            map.append((m.params[k], args[k]))
        }
        let t = replacedNames(try typeRef(), map)
        return TypeRef(kind: t.kind, namesAt: t.namesAt, primary: t.primary).placed(start, end: end)
    }

    // Goes on with the text of the type alias `name`, until `leave`.
    mutating func enter(_ name: String, _ m: TypeMacro, _ start: Int) throws -> ([Token], Int) {
        if expanding > 30 {
            throw ParseError(message: "type alias '\(name)' references itself", at: start)
        }
        let saved = (toks, pos)
        toks = m.body
        pos = 0
        expanding += 1
        return saved
    }

    mutating func leave(_ saved: ([Token], Int)) {
        (toks, pos) = saved
        expanding -= 1
    }

    // The type that the name `name` stands for, or the last alias on the way
    // there and `true` if that is not a type with just a name.
    func plainType(_ start: String) -> (String, Bool) {
        var name = start
        for _ in 0..<30 {
            guard let m = operators.typeMacros[name], m.params.isEmpty else {
                break
            }
            guard m.body.count == 2, case .ident(let n) = m.body[0].tok else {
                return (name, true)
            }
            name = n
        }
        return (name, false)
    }

    // Whether the name `n` tokens ahead is written in backticks.
    func quoted(_ n: Int) -> Bool {
        let t = toks[min(pos + n, toks.count - 1)]
        return t.end - t.at > identAt(n).count
    }

    // `t` with the `?` and `.Type` that follow it.
    mutating func postfixType(_ type: TypeRef, _ start: Int) throws -> TypeRef {
        var t = type
        // `Int??` lexes as the `??` operator.
        while !token().spaceBefore {
            // `T.Type`: see metatypes.swift.
            if !inExpr && isPunct(".") && identAt(1) == "Type" && !quoted(1) {
                _ = bump()
                _ = bump()
                if case .name("Any") = t.kind {
                    t = TypeRef(kind: .existential(["__AnyMetatype"])).placed(start, end: lastEnd())
                } else {
                    t = TypeRef.generic("__Metatype", [t]).placed(start, end: lastEnd())
                }
                continue
            }
            if !isPunct("?") && !isPunct("??") {
                break
            }
            let double = isPunct("??")
            _ = bump()
            if double {
                t = TypeRef.optional(t).placed(start, end: lastEnd())
            }
            t = TypeRef.optional(t).placed(start, end: lastEnd())
        }
        if isPunct("!") && !token().spaceBefore {
            if typeDepth > 1 {
                throw ParseError(message: "using '!' is not allowed here; perhaps '?' was intended?")
            }
            _ = bump()
            t = TypeRef.optional(t).placed(start, end: lastEnd())
            t.isForced = true
        }
        return t
    }

    // `f(x:_:)` names a function with its labels.
    mutating func withLabels(_ name: String) -> String {
        if !isPunct("(") || token().spaceBefore || isPunctAt(1, ")") {
            return name
        }
        var out = name + "("
        var k = 1
        while !isPunctAt(k, ")") {
            var label = identAt(k)
            if label.isEmpty {
                label = isPunctAt(k, "_") ? "_" : keywordLabel(k)
            }
            if label.isEmpty || !isPunctAt(k + 1, ":") {
                return name
            }
            out += label + ":"
            k += 2
        }
        pos += k + 1
        return out + ")"
    }

    mutating func callArgs() throws -> [Arg] {
        let saved = noTrailing
        noTrailing = false
        defer { noTrailing = saved }
        var args: [Arg] = []
        while !isPunct(")") {
            var label = ""
            if isPunctAt(1, ":") {
                switch peek(0) {
                case .ident(let n):
                    label = n
                case .punct(let k) where k.first!.isLetter && k != "inout" && k != "var" && k != "let":
                    label = k
                default:
                    break
                }
                if !label.isEmpty {
                    _ = bump()
                    _ = bump()
                }
            }
            args.append(Arg(label: label, value: try expr()))
            if !eat(",") {
                break
            }
        }
        return args
    }

    // A file's declarations and statements, up to the end of the input.
    // At `var name: T {`, a computed variable: goes to its `{`.
    mutating func computedGlobal() throws -> (String, Int, TypeRef)? {
        if !isPunct("var") || identAt(1).isEmpty || !isPunctAt(2, ":") {
            return nil
        }
        let name = identAt(1)
        let saved = pos
        let start = here()
        _ = bump()
        let place = here()
        _ = bump()
        _ = bump()
        if let ty = try? typeRef(), isPunct("{") {
            if let last = sameAccess.last, last.1 == place {
                throw severalComputed(start)
            }
            if observed() {
                throw ParseError(message: "non-member observing properties require an initializer", at: place)
            }
            return (name, place, ty)
        }
        pos = saved
        return nil
    }

    func severalComputed(_ place: Int) -> ParseError {
        return ParseError(message: "'var' declarations with multiple variables cannot have explicit getters/setters", at: place)
    }

    // Whether the `{` here starts property observers.
    func observed() -> Bool {
        return (identAt(1) == "willSet" || identAt(1) == "didSet") && (isPunctAt(2, "{") || isPunctAt(2, "("))
    }

    // A `typealias` that is not a member of a type. There is no item for
    // one whose uses are expanded, see `TypeMacro`.
    mutating func typeAlias() throws -> Item? {
        _ = bump()
        let name = try identName("type alias name")
        let place = nameAt
        var generics = try genericParams()
        try expect("=", "in type alias")
        let ty = try typeRef()
        if !generics.isEmpty || operators.typeMacros[name]?.several == true {
            try aliasRequirements(&generics)
            return nil
        }
        return .typeAlias(name, ty, place)
    }

    // What follows a generic type alias, whose parameters it checks.
    mutating func aliasRequirements(_ generics: inout [GenericParam]) throws {
        if generics.isEmpty {
            return
        }
        for i in 0..<generics.count {
            let g = generics[i]
            if generics[0..<i].contains(where: { $0.name == g.name }) {
                throw ParseError(message: "invalid redeclaration of '\(g.name)'", at: g.at)
            }
        }
        _ = try whereClause(&generics, false)
    }

    // A type declared inside a function, which has a name of its own (see
    // localtypes.swift) and moves to the top level.
    mutating func localType() throws {
        let (prefix, owner, saved, trailing) = (nestPrefix, aliasOwner, jumps, noTrailing)
        let (discard, replacedSelf, pending, inside) = (sawDiscard, sawReplacedSelf, after, inExpr)
        nestPrefix = ""
        aliasOwner = ""
        jumps = JumpContext()
        noTrailing = false
        inExpr = false
        let depth = typeDepth
        typeDepth = 0
        after = []
        var item: Item? = nil
        if isPunct("struct") {
            item = .typeDecl(try structDecl())
        } else if isPunct("func") {
            item = .function(try funcDecl())
        } else if atEnum() {
            item = .enumDecl(try enumDecl())
        } else if isIdent("typealias") {
            item = try typeAlias()
        } else if isIdent("protocol") {
            item = .protocolDecl(try protocolDecl())
        } else {
            item = .typeDecl(try classDecl())
        }
        nestPrefix = prefix
        aliasOwner = owner
        jumps = saved
        noTrailing = trailing
        sawDiscard = discard
        sawReplacedSelf = replacedSelf
        after = pending
        inExpr = inside
        typeDepth = depth
        if let item {
            nested.append(item)
        }
    }

    // Whether one starts here.
    func atLocalType() -> Bool {
        let next = isIdent("final") || isIdent("indirect") ? 1 : 0
        return isMarked(identAt(next + 1))
            && (isPunctAt(next, "struct") || isPunctAt(next, "enum")
                || (isPunctAt(next, "func") && isLocalName(identAt(next + 1)))
                || ["class", "actor", "protocol", "typealias"].contains(identAt(next)))
    }

    mutating func file() throws -> File {
        var out: [Item] = []
        // The computed variables.
        var globals = TypeBody()
        while !atEnd() {
            out += nested
            nested = []
            if eat(";") {
                continue
            }
            if try importDecl() {
                continue
            }
            _ = nonisolatedModifier()
            if isIdent("@main") {
                mains.append(here())
                _ = bump()
            }
            if isIdent("@_expose") {
                let start = here()
                _ = bump()
                try expect("(", "after '@_expose'")
                let target = try identName("'wasm'")
                if target != "wasm" {
                    throw ParseError(message: "unsupported '@_expose' target '\(target)' (expected 'wasm')", at: nameAt)
                }
                var ename = ""
                if eat(",") {
                    switch bump() {
                    case .str(let parts) where parts.count == 1:
                        switch parts[0] {
                        case .lit(let n) where !n.isEmpty:
                            ename = n
                        default:
                            throw ParseError(message: "expected a string literal naming the export", at: lastPlace())
                        }
                    default:
                        throw ParseError(message: "expected a string literal naming the export", at: lastPlace())
                    }
                }
                try expect(")", "to end '@_expose'")
                if !isPunct("func") {
                    throw ParseError(message: "'@_expose(wasm)' must be followed by a top-level 'func'", at: start)
                }
                let f = try funcDecl()
                if !f.generics.isEmpty {
                    throw ParseError(message: "'@_expose(wasm)' cannot export a generic function", at: f.nameAt)
                }
                exposes.append(ename.isEmpty ? f.name : ename)
                exposed.append(f.name)
                exposedAt.append(f.nameAt)
                out.append(.function(f))
                try endOfStmt()
                continue
            }
            if isIdent("@_cdecl") {
                let start = here()
                _ = bump()
                try expect("(", "after '@_cdecl'")
                var cname = ""
                if case .str(let parts) = bump(), parts.count == 1, case .lit(let n) = parts[0] {
                    cname = n
                }
                if cname.isEmpty {
                    throw ParseError(message: "expected a string literal naming the C symbol", at: lastPlace())
                }
                try expect(")", "to end '@_cdecl'")
                if !isPunct("func") {
                    throw ParseError(message: "'@_cdecl' must be followed by a top-level 'func'", at: start)
                }
                let f = try funcDecl()
                cdecls.append(CDecl(name: cname, function: f.name, at: f.nameAt))
                out.append(.function(f))
                try endOfStmt()
                continue
            }
            if isIdent("@_silgen_name") {
                // A function of that symbol: another one's, without a body.
                _ = bump()
                try expect("(", "after '@_silgen_name'")
                guard case .str(let parts) = bump() else {
                    throw ParseError(message: "expected a string literal naming the symbol", at: lastPlace())
                }
                try expect(")", "to end '@_silgen_name'")
                pendingSilgen = true
                var f = try funcDecl()
                pendingSilgen = false
                if f.externC != nil, parts.count == 1, case .lit(let n) = parts[0] {
                    f.externC = n
                }
                out.append(.function(f))
                try endOfStmt()
                continue
            }
            if isIdent("@_extern") {
                let start = here()
                _ = bump()
                try expect("(", "after '@_extern'")
                let convention = try identName("'c' or 'wasm'")
                if convention == "wasm" {
                    throw ParseError(message: "unsupported: WebAssembly imports")
                }
                if convention != "c" {
                    throw ParseError(
                        message: "unsupported '@_extern' convention '\(convention)' (expected 'c' or 'wasm')",
                        at: nameAt)
                }
                var cname = ""
                if eat(",") {
                    switch bump() {
                    case .str(let parts) where parts.count == 1:
                        switch parts[0] {
                        case .lit(let n) where !n.isEmpty:
                            cname = n
                        default:
                            throw ParseError(message: "expected a string literal naming the C symbol", at: lastPlace())
                        }
                    default:
                        throw ParseError(message: "expected a string literal naming the C symbol", at: lastPlace())
                    }
                }
                try expect(")", "to end '@_extern'")
                if !isPunct("func") {
                    throw ParseError(message: "'@_extern(c)' must be followed by a top-level 'func'", at: start)
                }
                pendingExtern = true
                var f = try funcDecl()
                f.externC = cname.isEmpty ? f.name : cname
                out.append(.function(f))
                try endOfStmt()
            } else if isPunct("func") {
                out.append(.function(try funcDecl()))
                try endOfStmt()
            } else if isPunct("mutating") {
                throw ParseError(message: "'mutating' is only valid on methods")
            } else if isIdent("typealias") {
                if let item = try typeAlias() {
                    out.append(item)
                }
                try endOfStmt()
            } else if isIdent("protocol") {
                out.append(.protocolDecl(try protocolDecl()))
                try endOfStmt()
            } else if isIdent("extension") {
                out.append(.extensionDecl(try extensionDecl()))
                try endOfStmt()
            } else if atEnum() {
                out.append(.enumDecl(try enumDecl()))
                try endOfStmt()
            } else if isPunct("struct") {
                out.append(.typeDecl(try structDecl()))
                try endOfStmt()
            } else if isIdent("class") || (isIdent("actor") && !identAt(1).isEmpty)
                || (isIdent("final") && identAt(1) == "class")
            {
                out.append(.typeDecl(try classDecl()))
                try endOfStmt()
            } else {
                if atWrapper() && !identAt(0).hasPrefix("@__") {
                    throw ParseError(
                        message: "property wrappers are not yet supported in top-level code", at: here(), end: token().end)
                }
                if let found = try computedGlobal() {
                    let (name, place, ty) = found
                    try computed(&globals, name, place, ty, true)
                    if isPunct(",") {
                        throw severalComputed(place)
                    }
                    try endOfStmt()
                    continue
                }
                atTop = true
                out.append(.statement(try stmt()))
                for s in after {
                    out.append(.statement(s))
                }
                after = []
            }
        }
        out += nested
        nested = []
        out = withCompanions(overriddenFields(out))
        globals.methods += observedGlobals.methods
        if !globals.methods.isEmpty {
            out.append(
                    .enumDecl(
                    EnumDecl(
                        name: globalsEnum, generics: [], rawType: nil, conforms: [], body: globals, nameAt: globals.methods[0].nameAt)))
        }
        return File(
            items: out, imports: imports, tests: [], exposes: exposes, exposed: exposed, exposedAt: exposedAt,
            cdecls: cdecls,
            uncheckedSendable: uncheckedSendable, uncheckedAt: uncheckedAt, finalClasses: finalClasses,
            finalAt: finalAt, requiredInits: requiredInits, convenienceInits: convenienceInits, mains: mains, moduleImports: moduleImports,
            moduleImportsAt: moduleImportsAt)
    }

    // `import M`; only the modules tinyswift provides parse.
    mutating func importDecl() throws -> Bool {
        let testable = isIdent("@testable") && identAt(1) == "import"
        if !testable && !isIdent("import") {
            return false
        }
        if testable {
            _ = bump()
        }
        _ = bump()
        let name = try identName("module name")
        if name == "Foundation" || name == "_Volatile" || name == "Synchronization" || name == "Dispatch"
            || name == "RegexBuilder"
        {
            imports.append(name)
        } else if modules.contains(name) {
            moduleImports.append(name)
            moduleImportsAt.append(nameAt)
        } else if !testable && !["Testing", "XCTest", "Swift", "_Concurrency", "_StringProcessing"].contains(name) {
            throw ParseError(message: "no such module '\(name)'", at: nameAt)
        }
        try endOfStmt()
        return true
    }

    func atEnum() -> Bool {
        return isPunct("enum") || (isIdent("indirect") && isPunctAt(1, "enum"))
    }

    mutating func nameList() throws -> [String] {
        var out: [String] = []
        var places: [Int] = []
        while true {
            try conformance(&out, &places)
            if !eat(",") {
                break
            }
        }
        namesAt = places
        return out
    }

    // Adds `A` or `A & B`, and where they are.
    mutating func conformance(_ out: inout [String], _ places: inout [Int]) throws {
        while true {
            let name = try protocolName()
            var same: [AssocReq] = []
            if let all = try several(name, "", &same) {
                for p in all where !out.contains(p) {
                    out.append(p)
                    places.append(nameAt)
                }
            } else {
                out.append(name)
                places.append(nameAt)
            }
            if !eat("&") {
                return
            }
        }
    }

    mutating func enumDecl() throws -> EnumDecl {
        let indirect = isIdent("indirect")
        if indirect {
            _ = bump()
        }
        try expect("enum")
        let name = nestPrefix + (try identName("enum name"))
        let marked = toks[pos - 1].mainActor
        let start = nameAt
        var conformsAt: [Int] = []
        var generics = try genericParams()
        var rawType: TypeRef? = nil
        var conforms: [String] = []
        var noncopyable = false
        if eat(":") {
            while true {
                if eat("~") {
                    let start = lastPlace()
                    let p = try identName("protocol name")
                    if p != "Copyable" {
                        throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is", at: start, end: lastEnd())
                    }
                    noncopyable = true
                } else if rawType == nil && conforms.isEmpty && !isPunctAt(1, "&")
                    && operators.typeMacros[identAt(0)]?.several != true
                {
                    let t = try typeRef()
                    rawType = t
                    if case .name(let n) = t.kind {
                        rawType = TypeRef.name(unaliased(n)).placed(t.at, end: t.end)
                    }
                } else {
                    try conformance(&conforms, &conformsAt)
                }
                if !eat(",") {
                    break
                }
            }
        }
        try typeWhere(&generics)
        noteUnchecked(name, start)
        aliasOwner = name
        var body = try typeBody("enum")
        for m in body.methods where m.kind == "deinit" {
            if noncopyable {
                throw ParseError(
                    message: "deinitializers are not yet supported on noncopyable enums", at: m.nameAt)
            }
            throw ParseError(
                message: "deinitializer cannot be declared in enum '\(name)' that conforms to 'Copyable'", at: m.nameAt)
        }
        if indirect {
            for c in body.cases where c.indirect {
                throw ParseError(message: "enum case in 'indirect' enum cannot also be 'indirect'", at: c.at)
            }
            for i in 0..<body.cases.count {
                body.cases[i].indirect = true
            }
        }
        if noncopyable {
            for c in body.cases where c.indirect {
                throw ParseError(
                    message: "noncopyable enum '\(name)' cannot be marked indirect or have indirect cases yet", at: start)
            }
        }
        var d = EnumDecl(name: name, generics: generics, rawType: rawType, conforms: conforms, body: body)
        d.noncopyable = noncopyable
        d.nameAt = start
        d.mainActor = marked
        d.conformsAt = conformsAt
        return d
    }

    mutating func structDecl() throws -> TypeDecl {
        try expect("struct")
        let name = nestPrefix + (try identName("struct name"))
        let marked = toks[pos - 1].mainActor
        let start = nameAt
        var conformsAt: [Int] = []
        var generics = try genericParams()
        var conforms: [String] = []
        var noncopyable = false
        if eat(":") {
            while true {
                if eat("~") {
                    let start = lastPlace()
                    let p = try identName("protocol name")
                    if p != "Copyable" {
                        throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is", at: start, end: lastEnd())
                    }
                    noncopyable = true
                } else {
                    try conformance(&conforms, &conformsAt)
                }
                if !eat(",") {
                    break
                }
            }
        }
        try typeWhere(&generics)
        noteUnchecked(name, start)
        aliasOwner = name
        sawDiscard = false
        sawReplacedSelf = false
        var body = try typeBody("struct")
        var deinitIndex = -1
        for i in 0..<body.methods.count where deinitIndex < 0 && body.methods[i].kind == "deinit" {
            deinitIndex = i
        }
        if deinitIndex >= 0 && !noncopyable {
            throw ParseError(
                message: "deinitializer cannot be declared in struct '\(name)' that conforms to 'Copyable'",
                at: body.methods[deinitIndex].nameAt)
        }
        let replaced = sawReplacedSelf && noncopyable && deinitIndex >= 0
        sawReplacedSelf = false
        if sawDiscard || replaced {
            sawDiscard = false
            if deinitIndex < 0 {
                throw ParseError(message: "'discard' requires a deinitializer in '\(name)'", at: start)
            }
            // `discard self` sets a hidden flag that the deinitializer checks first.
            heedFlag(&body, discardedFlag)
            addFlag(&body, discardedFlag, start)
        }
        if noncopyable {
            if let p = conforms.first {
                throw ParseError(
                    message: "noncopyable struct '\(name)' cannot conform to '\(p)' yet", at: conformsAt[0])
            }
            if !body.methods.contains(where: { $0.kind == "init" }) {
                body.methods.append(memberwiseInit(body.fields, start))
            }
        }
        return TypeDecl(
            kind: "struct", name: name, generics: generics, superclass: nil, conforms: conforms,
            noncopyable: noncopyable, body: body, nameAt: start, conformsAt: conformsAt, mainActor: marked)
    }

    mutating func classDecl() throws -> TypeDecl {
        let isFinal = isIdent("final")
        if isFinal {
            _ = bump()
        }
        let kind = identAt(0)
        _ = bump()
        let name = nestPrefix + (try identName("class name"))
        let marked = toks[pos - 1].mainActor
        let start = nameAt
        var superclassAt = noPlace
        var conformsAt: [Int] = []
        if isFinal {
            finalClasses.append(name)
            finalAt.append(start)
        }
        var generics = try genericParams()
        var conforms: [String] = []
        var superclassArgs: [TypeRef] = []
        if eat(":") {
            var places: [Int] = []
            try conformance(&conforms, &places)
            if conforms.count == 1 && eat("<") {
                superclassArgs.append(try typeRef())
                while eat(",") {
                    superclassArgs.append(try typeRef())
                }
                try closeAngle()
            }
            if eat(",") {
                conforms += try nameList()
                places += namesAt
            }
            namesAt = places
        }
        var superclass: String? = nil
        if !conforms.isEmpty {
            superclass = conforms.removeFirst()
            conformsAt = namesAt
            superclassAt = conformsAt.removeFirst()
        }
        try typeWhere(&generics)
        noteUnchecked(name, start)
        aliasOwner = name
        let body = try typeBody("class")
        return TypeDecl(
            kind: kind, name: name, generics: generics, superclass: superclass, superclassArgs: superclassArgs,
            conforms: conforms, noncopyable: false, body: body, nameAt: start, superclassAt: superclassAt, conformsAt: conformsAt,
            mainActor: marked)
    }

    // The `where` of a generic type.
    mutating func typeWhere(_ generics: inout [GenericParam]) throws {
        if isPunct("where") && generics.isEmpty {
            throw ParseError(message: "'where' clause cannot be applied to a non-generic top-level declaration")
        }
        _ = try whereClause(&generics, false)
    }

    mutating func extensionDecl() throws -> TypeDecl {
        _ = bump()
        let start = here()
        var conformsAt: [Int] = []
        var target = ""
        var arguments: [TypeRef]? = nil
        if isPunct("[") {
            // `extension [Int]`, `extension [String: Int]`
            let t = try typeRef()
            switch t.kind {
            case .array(let e):
                target = "Array"
                arguments = [e]
            case .dict(let k, let v):
                target = "Dictionary"
                arguments = [k, v]
            case .optional(let w):
                target = "Optional"
                arguments = [w]
            default:
                break
            }
        } else {
            target = try identName("type name")
        }
        while isPunct(".") && !identAt(1).isEmpty {
            _ = bump()
            target += "." + (try identName("type name"))
        }
        let end = lastEnd()
        if eat("<") {
            var args = [try typeRef()]
            while eat(",") {
                args.append(try typeRef())
            }
            try closeAngle()
            arguments = args
        }
        while eat("?") {
            // `extension Int?`
            var wrapped = TypeRef.name(target)
            if let args = arguments {
                wrapped = .generic(target, args)
            }
            arguments = [wrapped.placed(start, end: lastEnd() - 1)]
            target = "Optional"
        }
        let argumentsEnd = lastEnd()
        var conforms: [String] = []
        if eat(":") {
            conforms = try nameList()
            conformsAt = namesAt
        }
        noteUnchecked(target, start)
        if isPunct("where") && conforms == ["Copyable"] {
            // A conditional `Copyable` conformance.
            var paramsAt: [Int] = []
            _ = bump()
            var params: [String] = []
            while true {
                params.append(try identName("generic parameter name"))
                paramsAt.append(nameAt)
                try expect(":", "after the generic parameter")
                if try identName("protocol name") != "Copyable" {
                    throw ParseError(
                        message: "a conditional 'Copyable' conformance may only require 'Copyable'", at: nameAt)
                }
                if !eat(",") {
                    break
                }
            }
            try expect("{", "to start the extension body")
            if !isPunct("}") {
                throw ParseError(message: "members in a conditional 'Copyable' extension are not supported yet")
            }
            _ = bump()
            return TypeDecl(
                kind: "extension", name: target, generics: [], superclass: nil, conforms: conforms,
                noncopyable: false, body: TypeBody(), copyableWhere: params, copyableAt: paramsAt,
                nameAt: start, nameEnd: end, conformsAt: conformsAt)
        }
        var none: [GenericParam] = []
        let requires = try whereClause(&none, true)
        aliasOwner = target
        let body = try typeBody("extension")
        return TypeDecl(
            kind: "extension", name: target, generics: [], superclass: nil, conforms: conforms, noncopyable: false,
            body: body, nameAt: start, nameEnd: end, conformsAt: conformsAt, requires: requires, arguments: arguments,
            argumentsEnd: argumentsEnd)
    }

    // `throws`, `throws(E)`, `rethrows` or nothing: whether the function
    // throws, and its error type.
    mutating func throwsClause() throws -> (Bool, TypeRef?) {
        if isIdent("throws") {
            _ = bump()
            if isPunct("(") && !token().spaceBefore {
                _ = bump()
                let t = try typeRef()
                try expect(")", "after thrown error type")
                return (true, t)
            }
            return (true, nil)
        }
        if isIdent("rethrows") {
            // Marked with the error type name `rethrows`, as the compiler does.
            _ = bump()
            return (true, TypeRef.name("rethrows").placed(lastPlace(), end: lastEnd()))
        }
        return (false, nil)
    }

    mutating func protocolDecl() throws -> ProtocolDecl {
        _ = bump()
        let name = try identName("protocol name")
        let start = nameAt
        var primary: [String] = []
        var primaryAt: [Int] = []
        if eat("<") {
            while true {
                let n = try identName("primary associated type name")
                if primary.contains(n) {
                    throw ParseError(message: "duplicate primary associated type name '\(n)'", at: nameAt)
                }
                primary.append(n)
                primaryAt.append(nameAt)
                if !eat(",") {
                    break
                }
            }
            try expect(">", "to complete primary associated type list")
        }
        var parentsAt: [Int] = []
        var parents: [String] = []
        if eat(":") {
            parents = try nameList()
            parentsAt = namesAt
        }
        var none: [GenericParam] = []
        var wheres: [TypeRequirement] = []
        for r in try whereClause(&none, true) {
            // `where Self: P` is the same as inheriting from `P`.
            if r.name == "Self" && r.member.isEmpty && r.same == nil && r.base == nil {
                parents += r.protocols
                parentsAt += r.protocolsAt
            } else {
                wheres.append(r)
            }
        }
        for k in 0..<parents.count where parents[k] == "class" {
            if k > 0 {
                throw ParseError(
                    message: parents[0] == "AnyObject"
                        ? "redundant 'class' requirement" : "'class' must come first in the requirement list",
                    at: parentsAt[k])
            }
            parents[k] = "AnyObject"
        }
        // What an actor has takes `await` from elsewhere.
        var ofActors = false
        if let k = parents.firstIndex(of: "Actor") {
            var own = false
            for i in 1..<toks.count where identText(toks[i]) == "Actor" && identText(toks[i - 1]) == "protocol" {
                own = true
            }
            if !own {
                parents[k] = "AnyObject"
                ofActors = true
            }
        }
        try expect("{", "to start protocol body")
        var funcs: [FuncDecl] = []
        var props: [PropReq] = []
        var assoc: [AssocType] = []
        while true {
            if eat(";") {
                continue
            }
            if eat("}") {
                break
            }
            if isIdent("associatedtype") {
                _ = bump()
                let aname = try identName("associated type name")
                let place = nameAt
                var constraints: [String] = []
                var constraintsAt: [Int] = []
                var same: [AssocReq] = []
                if eat(":") {
                    constraints = try constraintList(aname, &same)
                    constraintsAt = namesAt
                    while eat(",") {
                        constraints += try constraintList(aname, &same)
                        constraintsAt += namesAt
                    }
                }
                wheres += same.compactMap { $0.on("Self", place) }
                let standard = eat("=") ? try typeRef() : nil
                let own = try whereClause(&none, true)
                for r in own where r.name == "Self" && r.member.isEmpty {
                    throw ParseError(
                        message:
                        "constraint with subject type of 'Self' is not supported; consider adding requirement to protocol inheritance clause instead",
                        at: r.at)
                }
                wheres += own
                assoc.append(
                    AssocType(
                        name: aname, constraints: constraints, at: place, constraintsAt: constraintsAt,
                        standard: standard))
                try endOfStmt()
                continue
            }
            if isIdent("typealias") {
                _ = bump()
                let alias = try identName("type alias name")
                let place = nameAt
                var generics = try genericParams()
                if !isPunct("=") {
                    throw ParseError(
                        message:
                        "type alias is missing an assigned type; use 'associatedtype' to define an associated type requirement",
                        at: place)
                }
                _ = bump()
                let ty = try typeRef()
                try aliasRequirements(&generics)
                if generics.isEmpty {
                    nested.append(.typeAlias("\(name).\(alias)", ty, place))
                }
                try endOfStmt()
                continue
            }
            let free = ofActors && eatIdent("nonisolated")
            let isStatic = isIdent("static")
            if isStatic {
                _ = bump()
            }
            let isMutating = eat("mutating")
            if eat("func") {
                let start = lastPlace()
                let fname = try functionName()
                let place = nameAt
                var generics = try genericParams()
                var params = try operandsOf(fname, try funcParams())
                let isAsync = eatIdent("async") || ofActors && !free && !isStatic
                let (throwing, throwsType) = try throwsClause()
                var ret: TypeRef? = nil
                if eat("->") {
                    ret = try typeRef()
                }
                if let r = try whereClause(&generics, true).first {
                    throw ParseError(
                        message: "requirements on associated types in protocol methods are not supported yet", at: r.at)
                }
                ownGenerics(&generics, &params)
                for p in params {
                    if let d = p.defaultValue {
                        throw ParseError(
                            message: "default argument not permitted in a protocol method", at: d.at, end: d.end)
                    }
                }
                if isPunct("{") {
                    throw ParseError(message: "protocol methods must not have bodies")
                }
                var f = FuncDecl(
                    name: fname, generics: generics, params: params, isAsync: isAsync, throwing: throwing,
                    throwsType: throwsType, ret: ret, body: [], at: start, nameAt: place)
                f.isMutating = isMutating
                f.kind = isStatic ? "static" : "normal"
                funcs.append(f)
            } else if isPunct("init") && !isStatic {
                let start = here()
                _ = bump()
                let forced = isPunct("!")
                let failable = eat("?") || eat("!")
                let params = try funcParams()
                let isAsync = eatIdent("async")
                let (throwing, throwsType) = try throwsClause()
                if failable {
                    // Every type that conforms has the function that stands
                    // for calls of `init?`.
                    var made = try failableFactory(params, isAsync, throwing, throwsType, forced, start, lastEnd())
                    made.body = []
                    funcs.append(made)
                    try endOfStmt()
                    continue
                }
                var f = FuncDecl(
                    name: "init", generics: [], params: params, isAsync: isAsync, throwing: throwing, throwsType: throwsType,
                    ret: nil, body: [], at: start, nameAt: start)
                f.isMutating = true
                f.kind = "init"
                funcs.append(f)
            } else if eat("var") {
                let pname = try identName("property name")
                let place = nameAt
                try expect(":", "after property name")
                let ty = try typeRef()
                var (settable, effects) = try requiredAccessors(place, "property")
                if ofActors && !free && !isStatic {
                    effects.isAsync = true
                }
                if effects.any() {
                    var f = accessorDecl(pname, ty, [], [], isStatic ? "staticGetter" : "getter", place, place)
                    effects.put(&f)
                    funcs.append(f)
                    try endOfStmt()
                    continue
                }
                props.append(
                    PropReq(
                        name: pname, type: ty, settable: settable, isStatic: isStatic, at: place,
                        setsElsewhere: effects.setsElsewhere))
            } else if atSubscript(0) {
                let place = here()
                _ = bump()
                var generics = try genericParams()
                let params = try indexParams()
                if let p = params.first(where: { $0.defaultValue != nil }) {
                    throw ParseError(
                        message: "default argument not permitted in a protocol subscript", at: p.at, end: p.end)
                }
                try expect("->", "after subscript parameters")
                let ty = try typeRef()
                let requires = try whereClause(&generics, true)
                let (settable, effects) = try requiredAccessors(place, "subscript")
                let from = funcs.count
                var getter = accessorDecl("subscript", ty, params, [], "getter", place, place)
                effects.put(&getter)
                funcs.append(getter)
                if settable {
                    let value = FuncParam(
                        label: nil, name: "newValue", type: ty, defaultValue: nil, isInout: false, convention: "", at: place)
                    var f = accessorDecl("subscript", nil, params + [value], [], "setter", place, place)
                    f.isMutating = !effects.setsElsewhere
                    funcs.append(f)
                }
                for k in from..<funcs.count {
                    if isStatic || !generics.isEmpty || params.contains(where: { $0.variadic }) || effects.any() {
                        subscriptFunction(&funcs[k], isStatic, false, generics)
                    }
                    funcs[k].requires = requires
                }
            } else if isPunct("let") {
                throw ParseError(
                    message:
                    "protocols cannot require properties to be immutable; declare read-only properties by using 'var' with a '{ get }' specifier"
                )
            } else {
                throw ParseError(message: "expected a requirement in protocol body, found \(found())")
            }
            try endOfStmt()
        }
        for t in funcs.compactMap({ $0.ret }) + props.map({ $0.type }) {
            if case .opaque = t.kind {
                throw ParseError(
                    message:
                    "'some' type cannot be the return type of a protocol requirement; did you mean to add an associated type?",
                    at: t.at, end: t.end)
            }
        }
        return ProtocolDecl(
            name: name, parents: parents, funcs: funcs, props: props, assoc: assoc, nameAt: start, parentsAt: parentsAt,
            primary: primary, primaryAt: primaryAt, wheres: wheres)
    }

    // `{ get }` or `{ get set }` after a requirement declared at `place`:
    // whether it can be set.
    mutating func requiredAccessors(_ place: Int, _ what: String) throws -> (Bool, Effects) {
        try expect("{", "for \(what) requirement ('{ get }' or '{ get set }')")
        var settable = false
        var gettable = false
        var effects = Effects()
        var setAt = place
        while true {
            if isPunct("mutating") && isAccessor(1) {
                _ = bump()
                effects.isMutating = effects.isMutating || isIdent("get")
            }
            let w = identAt(0)
            if w.isEmpty {
                break
            }
            if w == "set" {
                settable = true
                setAt = here()
            } else if w == "get" {
                gettable = true
                _ = bump()
                try getterEffects(&effects)
                _ = eat(";")
                continue
            } else if w == "nonmutating" && identAt(1) == "set" {
                effects.setsElsewhere = true
            } else {
                throw ParseError(message: "expected 'get' or 'set' in property requirement")
            }
            _ = bump()
            _ = eat(";")
        }
        try expect("}", "to end property requirement")
        if gettable {
            if settable {
                try effects.besideSetter(setAt, what)
            }
            return (settable, effects)
        }
        let named = what == "subscript" ? "subscript" : settable ? "variable" : "property"
        throw ParseError(
            message: settable
                ? "\(named) with a setter must also have a getter"
                : "\(named) in protocol must have explicit { get } or { get set } specifier", at: place)
    }

    // `async` and `throws` after `get`.
    mutating func getterEffects(_ effects: inout Effects) throws {
        if isIdent("async") {
            _ = bump()
            effects.isAsync = true
        }
        let (throwing, type) = try throwsClause()
        effects.throwing = throwing
        effects.throwsType = type
    }

    // Whether `get` or `set` is `k` tokens ahead.
    func isAccessor(_ k: Int) -> Bool {
        return ["get", "set", "_read", "_modify"].contains(identAt(k))
    }

    // The parameters of a subscript, which have no argument label unless one
    // is written: `subscript(row r: Int)`.
    mutating func indexParams() throws -> [FuncParam] {
        var params: [FuncParam] = []
        for p in try funcParams() {
            if p.isInout {
                throw ParseError(message: "this subscript parameter is not supported yet", at: p.at, end: p.end)
            }
            var own = p
            own.label = p.oneName ? nil : p.label
            if own.label == nil, let last = params.last, last.variadic {
                throw ParseError(message: "a parameter following a variadic parameter requires a label", at: p.at, end: p.end)
            }
            params.append(own)
        }
        return params
    }

    // Whether a subscript's declaration is `k` tokens ahead.
    func atSubscript(_ k: Int) -> Bool {
        return identAt(k) == "subscript" && (isPunctAt(k + 1, "(") || isPunctAt(k + 1, "<"))
    }

    // Makes the accessor `f` of a subscript a function.
    func subscriptFunction(_ f: inout FuncDecl, _ isStatic: Bool, _ inClass: Bool, _ generics: [GenericParam]) {
        if f.kind == "setter" {
            f.name = subscriptSetter
            f.isMutating = f.isMutating && !isStatic && !inClass
            let last = f.params.removeLast()
            f.params.append(
                FuncParam(
                    label: "newValue", name: last.name, type: last.type, defaultValue: nil, isInout: false,
                    convention: "", at: last.at, end: last.end))
        }
        f.kind = isStatic ? "static" : "normal"
        f.generics = generics
    }

    // Makes the accessor `f` of the property `x`, whose getter changes the
    // value, that of the subscript `[$get_x: 0]`, for which all of this works.
    // (`placedGetter` in effects.swift makes `v.x` that.)
    func placeAccessor(_ f: inout FuncDecl) {
        let int = TypeRef.name("Int").placed(f.nameAt, end: f.nameAt)
        let index = FuncParam(
            label: getterPrefix + f.name, name: "_", type: int, defaultValue: nil, isInout: false, convention: "",
            at: f.nameAt)
        f.params.insert(index, at: 0)
        f.name = "subscript"
        subscriptFunction(&f, false, false, [])
    }

    // `lazy var name: T = value` in a function, as a hidden variable and one
    // with accessors: puts their tokens in its place.
    mutating func lazyVariable() throws {
        let from = pos
        let (at, end) = (here(), token().end)
        _ = bump()
        _ = bump()
        let nameEnd = token().end
        let name = try identName("variable name")
        let place = nameAt
        let (next, nextEnd) = (here(), token().end)
        var type: [Token] = []
        if eat(":") {
            let start = pos
            _ = try typeRef()
            type = Array(toks[start..<pos])
        }
        try expect("=", "to give the 'lazy' variable its value")
        let start = pos
        let (used, spans, later) = (usedParams, unsafeSpans, after)
        let value = try expr()
        (usedParams, unsafeSpans, after) = (used, spans, later)
        if type.isEmpty, let t = valueType(value) {
            type = typeTokens(t, at, end)
        }
        if type.isEmpty {
            throw ParseError(message: "a 'lazy' variable needs a type annotation here", at: next, end: nextEnd)
        }
        let hidden = "ts__lazy_" + name
        var out = quotedTokens("var \(hidden): (", at, end) + type
        out += quotedTokens(")? = nil; var", at, end)
        out.append(nameToken(name, place, nameEnd, space: true))
        out += quotedTokens(":", at, end) + type
        out += quotedTokens("{ get { if \(hidden) == nil { let ts__lazyValue:", at, end) + type
        out += quotedTokens("=", at, end) + Array(toks[start..<pos])
        out += quotedTokens("; \(hidden) = ts__lazyValue }; return \(hidden)! } set { \(hidden) = newValue } }", at, end)
        toks.replaceSubrange(from..<pos, with: out)
        pos = from
    }

    // `lazy var x: T = e` in a class becomes a hidden `T?` property and a
    // computed one, which works the value out when it is first read.
    mutating func lazyProperty(_ inClass: Bool, _ body: inout TypeBody) throws {
        let start = here()
        _ = bump()
        _ = bump()
        let name = try identName("property name")
        let place = nameAt
        let (at, atEnd) = (here(), token().end)
        let given = eat(":") ? try typeRef() : nil
        try expect("=", "to give the 'lazy' property its value")
        let value = try expr()
        guard let ty = given ?? valueType(value) else {
            throw ParseError(message: "a 'lazy' property needs a type annotation here", at: at, end: atEnd)
        }
        let end = lastEnd()
        let slot = Expr.member(.selfRef, lazyPrefix + name).placed(start, end: end)
        let made = Expr.name("$lazyValue").placed(start, end: end)
        body.fields.append(
            Field(mutable: true, ownership: "", name: lazyPrefix + name, type: TypeRef.optional(ty).placed(ty.at, end: ty.end),
                defaultValue: .null, at: start, end: end))
        let getter: [Stmt] = [
                .ifStmt([.bind(false, "$lazyValue", slot, noPlace)], [.returnStmt(made)], nil),
                .varDecl(false, "$lazyValue", ty, value),
                .assign(slot, "=", made),
                .returnStmt(made),
        ]
        body.methods.append(accessorDecl(name, ty, [], getter, "getter", start, place))
        let param = FuncParam(
            label: nil, name: "newValue", type: ty, defaultValue: nil, isInout: false, convention: "", at: start, end: end)
        let store = Stmt.assign(slot, "=", .name("newValue")).placed(start, end: end)
        var setter = accessorDecl(name, nil, [param], [store], "setter", start, place)
        setter.isMutating = true
        body.methods.append(setter)
        if !inClass {
            // Reading it changes the value.
            let n = body.methods.count - 2
            body.methods[n].isMutating = true
            placeAccessor(&body.methods[n])
            placeAccessor(&body.methods[n + 1])
        }
    }

    // The `{ members }` of a struct, class, enum or extension.
    // Whether a `final class` comes next.
    func finalClassAhead() -> Bool {
        return isIdent("final") && identAt(1) == "class" && !identAt(2).isEmpty && identAt(2) != "subscript"
    }

    // The member types after `t`, as in `Stack<Int>.Node`. (In an
    // expression, what follows can also be an enum case.)
    mutating func memberTypes(_ t: TypeRef, _ start: Int) throws -> TypeRef {
        var t = t
        while (!inExpr || atGenericMember(t)) && isPunct(".") && !token().spaceBefore && identAt(1).first?.isUppercase == true
            && identAt(1) != "Type"
        {
            _ = bump()
            let m = try identName("member type name")
            // `Outer<Int>.Name<String>`
            if let outer = genericName(t), isPunct("<"), !token().spaceBefore {
                _ = bump()
                var args = [try typeRef()]
                while eat(",") {
                    args.append(try typeRef())
                }
                try closeAngle()
                guard let made = try expandedMember(t, outer.name + "." + m, args, start) else {
                    throw ParseError(
                        message: "generic types nested in generic types are not supported yet", at: start, end: lastEnd())
                }
                t = made
                continue
            }
            t = TypeRef(kind: .member(t, m)).placed(start, end: lastEnd())
        }
        return t
    }

    // Whether `.Name<` follows the type `t`, of which that is a generic
    // member.
    func atGenericMember(_ t: TypeRef) -> Bool {
        guard isPunctAt(2, "<"), let outer = genericName(t) else {
            return false
        }
        return operators.typeMacros[outer.name + "." + identAt(1)] != nil
    }

    // Whether `convenience`, which marks an initializer, comes next.
    func convenienceAhead() -> Bool {
        if !isIdent("convenience") {
            return false
        }
        var k = 1
        while identAt(k) == "override" || identAt(k) == "required" {
            k += 1
        }
        return isPunctAt(k, "init")
    }

    mutating func typeBody(_ kind: String) throws -> TypeBody {
        try expect("{", "to start \(kind) body")
        var body = TypeBody()
        var overriding = -1
        var finals = -1
        var ofClass = -1
        // Whether the previous member was `nonisolated`, and what it starts at.
        var nonisolated = ""
        var firstMethod = 0
        var firstField = 0
        var indirectCase = false
        var wrappers: [WrappedMember] = []
        while true {
            if atWrapper() {
                wrappers.append(try wrapped(true, kind == "struct" || kind == "enum"))
            }
            // Mark what the previous member (if it had `override`) declared.
            if overriding >= 0 {
                for i in overriding..<body.methods.count where body.methods[i].name != failableName {
                    body.methods[i].isOverride = true
                }
                overriding = -1
            }
            if finals >= 0 {
                for i in finals..<body.methods.count {
                    body.methods[i].isFinal = true
                }
                finals = -1
            }
            if ofClass >= 0 {
                for i in ofClass..<body.methods.count {
                    body.methods[i].ofClass = true
                }
                ofClass = -1
            }
            if !nonisolated.isEmpty {
                for k in firstField..<body.fields.count where body.fields[k].mutable && nonisolated != "unsafe" {
                    throw ParseError(
                        message: "'nonisolated' cannot be applied to mutable stored properties", at: body.fields[k].at,
                        end: body.fields[k].end)
                }
                for k in firstMethod..<body.methods.count {
                    body.methods[k].nonisolated = true
                }
            }
            let from = pos
            var isOverride = false
            var isRequired = false
            var isConvenience = false
            while !finalClassAhead()
                && ((kind == "class" && (isIdent("final") || isIdent("override") || isIdent("required"))) || convenienceAhead())
            {
                if isIdent("convenience") {
                    if kind == "struct" || kind == "enum" {
                        throw ParseError(message: "initializers in \(kind)s are not marked with 'convenience'")
                    }
                    isConvenience = true
                }
                isOverride = isOverride || isIdent("override")
                if isIdent("final") {
                    finals = body.methods.count
                }
                isRequired = isRequired || isIdent("required")
                _ = bump()
            }
            if isRequired {
                if !isPunct("init") {
                    throw ParseError(message: "'required' may only be used on 'init' declarations")
                }
                requiredInits.append(here())
            }
            if isConvenience {
                convenienceInits.append(here())
            }
            if isOverride {
                overriding = body.methods.count
            }
            nonisolated = nonisolatedModifier()
            firstMethod = body.methods.count
            firstField = body.fields.count
            if isIdent("typealias") {
                _ = bump()
                let name = try identName("type alias name")
                let place = nameAt
                var generics = try genericParams()
                try expect("=", "in type alias")
                let ty = try typeRef()
                try aliasRequirements(&generics)
                if !generics.isEmpty {
                    continue
                }
                nested.append(.typeAlias(aliasOwner + "." + name, ty, place))
                continue
            }
            let nestedClass = finalClassAhead() || (isIdent("class") || isIdent("actor")) && !identAt(1).isEmpty
                && !(isIdent("class") && atSubscript(1))
            if isPunct("struct") || atEnum() || nestedClass {
                if aliasOwner.isEmpty {
                    throw ParseError(message: "types cannot be nested here")
                }
                let owner = aliasOwner
                let prefix = nestPrefix
                nestPrefix = owner + "."
                let discard = sawDiscard
                let replacedSelf = sawReplacedSelf
                var item = Item.statement(.expr(.null))
                if isPunct("struct") {
                    item = .typeDecl(try structDecl())
                } else if atEnum() {
                    item = .enumDecl(try enumDecl())
                } else {
                    item = .typeDecl(try classDecl())
                }
                nestPrefix = prefix
                aliasOwner = owner
                sawDiscard = discard
                sawReplacedSelf = replacedSelf
                nested.append(item)
                try endOfStmt()
                continue
            }
            let isClassMember = isIdent("class")
                && (isPunctAt(1, "func") || isPunctAt(1, "var") || isPunctAt(1, "let") || identAt(1) == "subscript")
            if isClassMember && kind != "class" {
                let what = isPunctAt(1, "func") ? "method" : identAt(1) == "subscript" ? "subscript" : "property"
                let all = what == "property" ? "properties" : what + "s"
                throw ParseError(
                    message: "class \(all) are only allowed within classes; use 'static' to declare a static \(what)")
            }
            let isStatic = isClassMember || isIdent("static")
            if isStatic {
                _ = bump()
            }
            if isClassMember {
                ofClass = body.methods.count
            }
            if !isStatic && isIdent("lazy") && isPunctAt(1, "var") {
                try lazyProperty(kind == "class", &body)
                try endOfStmt()
                continue
            }
            var ownership = ""
            if !isStatic && (isIdent("weak") || isIdent("unowned")) && (isPunctAt(1, "var") || isPunctAt(1, "let")) {
                ownership = identAt(0)
                _ = bump()
                if kind != "class" {
                    throw ParseError(
                        message: "'\(ownership)' properties are only supported in classes for now", at: lastPlace())
                }
                if ownership == "weak" && isPunct("let") {
                    throw ParseError(message: "'weak' must be a mutable variable, because it may change at runtime")
                }
            }
            if isIdent("deinit") && !isStatic {
                let start = here()
                _ = bump()
                if kind != "class" && kind != "struct" && kind != "enum" {
                    throw ParseError(message: "deinitializers may only be declared within a class", at: start)
                }
                var f = FuncDecl(
                    name: "deinit", generics: [], params: [], isAsync: false, throwing: false, throwsType: nil,
                    ret: nil, body: try functionBody(), at: start, nameAt: start, endAt: lastPlace(),
                    end: lastEnd())
                f.kind = "deinit"
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("}") && !isStatic {
                if !wrappers.isEmpty {
                    try startWrapped(&body, kind == "struct", wrappers)
                }
                _ = bump()
                return body
            } else if isPunct(";") && !isStatic {
                _ = bump()
            } else if isIdent("indirect") && kind == "enum" && !isStatic && isPunctAt(1, "case") {
                _ = bump()
                indirectCase = true
                continue
            } else if isPunct("case") && kind == "enum" && !isStatic {
                _ = bump()
                let indirect = indirectCase
                indirectCase = false
                while true {
                    let cname = try identName("enum case name")
                    let place = nameAt
                    var labels: [String] = []
                    var payload: [TypeRef] = []
                    var defaults: [Expr?] = []
                    if isPunct("(") && !token().newlineBefore {
                        _ = bump()
                        while !isPunct(")") {
                            var label = ""
                            // `case a(_ name: Int)`
                            let unlabeled = isPunct("_") && !identAt(1).isEmpty && isPunctAt(2, ":")
                            if unlabeled {
                                _ = bump()
                            }
                            if !identAt(0).isEmpty && isPunctAt(1, ":") {
                                label = unlabeled ? "" : identAt(0)
                                _ = bump()
                                _ = bump()
                            } else if !keywordLabel(0).isEmpty && isPunctAt(1, ":") {
                                // `case missing(for: String)`
                                label = keywordLabel(0)
                                _ = bump()
                                _ = bump()
                            }
                            labels.append(label)
                            payload.append(try typeRef())
                            defaults.append(eat("=") ? try expr() : nil)
                            if !eat(",") {
                                break
                            }
                        }
                        try expect(")", "to end associated values")
                    }
                    var raw: Expr? = nil
                    if eat("=") {
                        raw = try unary()
                    }
                    body.cases.append(
                        EnumCase(
                            name: cname, labels: labels, payload: payload, defaults: defaults, raw: raw, indirect: indirect, at: place))
                    if !eat(",") {
                        break
                    }
                }
                try endOfStmt()
            } else if isPunct("let") || isPunct("var") {
                let mutable = isPunct("var")
                let start = here()
                _ = bump()
                let fname = try identName("property name")
                let place = nameAt
                let ty = try varType()
                if isPunct("{") && !observed() {
                    guard let t = ty else {
                        throw ParseError(message: "computed property must have an explicit type", at: place)
                    }
                    if !mutable {
                        throw ParseError(message: "'let' declarations cannot be computed properties", at: start)
                    }
                    try computed(&body, fname, place, t, isStatic)
                    try endOfStmt()
                    continue
                }
                var value: Expr? = nil
                if eat("=") {
                    value = try expr()
                }
                if ty == nil && value == nil {
                    throw ParseError(message: "type annotation missing in pattern", at: place)
                }
                if isPunct("{") && observed() {
                    if kind == "enum" && !isStatic {
                        throw ParseError(message: "enums must not contain stored properties", at: start)
                    }
                    if !mutable {
                        throw ParseError(message: letObserved)
                    }
                    guard let t = ty ?? valueType(value) else {
                        throw ParseError(message: "a property with observers needs a type annotation here", at: place)
                    }
                    if isOverride {
                        // `super.name` holds the value.
                        try makeAccessors(fname, place, .inherited)
                        try computed(&body, fname, place, t, false)
                        try endOfStmt()
                        continue
                    }
                    if isStatic {
                        if !isClassMember, let v = value {
                            try makeAccessors(fname, place, .type)
                            try computed(&body, fname, place, t, true)
                            body.statics.append(StaticDecl(mutable: true, name: "$" + fname, type: ty, value: v, nameAt: place))
                            try endOfStmt()
                            continue
                        }
                    } else {
                        var field = Field(
                            mutable: mutable, ownership: ownership, name: fname, type: t, defaultValue: value, at: start,
                            end: lastEnd(), nameAt: place)
                        field.observed = true
                        try observers(&body, fname, place, t, kind != "class")
                        body.fields.append(field)
                        try endOfStmt()
                        continue
                    }
                }
                if isStatic {
                    if isClassMember {
                        throw ParseError(
                            message: "class stored properties not supported in classes; did you mean 'static'?", at: place)
                    }
                    if value == nil, mutable, let t = ty, case .optional = t.kind {
                        // (`static var last: Int?` starts as `nil`.)
                        value = Expr(kind: .null).placed(place, end: place)
                    }
                    guard let v = value else {
                        throw ParseError(
                            message: "'static var' declaration requires an initializer expression", at: place)
                    }
                    let (shown, given) = opaqueValue(ty, v)
                    body.statics.append(
                        StaticDecl(mutable: mutable, name: fname, type: shown, value: given!, nameAt: place))
                } else if kind == "enum" {
                    throw ParseError(message: "enums must not contain stored properties", at: start)
                } else {
                    let (shown, given) = opaqueValue(ty, value)
                    body.fields.append(
                        Field(mutable: mutable, ownership: ownership, name: fname, type: shown, defaultValue: given,
                            at: start, end: lastEnd(), nameAt: place))
                }
                varsFrom = (from, place)
                try endOfStmt()
            } else if atSubscript(0) {
                // `subscript(i: Int) -> T { ... }`: a computed property with
                // parameters, named "subscript".
                let start = here()
                _ = bump()
                var generics = try genericParams()
                var params = try indexParams()
                ownGenerics(&generics, &params)
                try expect("->", "after subscript parameters")
                let ty = try typeRef()
                let requires = try whereClause(&generics, true)
                if !isPunct("{") {
                    throw ParseError(message: "expected '{' to start subscript body")
                }
                var plain = !isStatic && generics.isEmpty
                for p in params where p.defaultValue != nil || p.variadic || p.autoclosure {
                    plain = false
                }
                let from = body.methods.count
                try computed(&body, "subscript", start, ty, false, params)
                let getter = body.methods[from]
                plain = plain && !getter.throwing && !getter.isAsync && !getter.isMutating
                for k in from..<body.methods.count {
                    if !plain {
                        subscriptFunction(&body.methods[k], isStatic, kind == "class", generics)
                    }
                    body.methods[k].requires = requires
                }
                try endOfStmt()
            } else if isPunct("func") {
                var f = try funcDecl(member: true)
                if isStatic {
                    f.kind = "static"
                }
                body.methods.append(f)
                try endOfStmt()
            } else if (isIdent("consuming") || isIdent("borrowing")) && !isStatic && isPunctAt(1, "func") {
                let word = identAt(0)
                _ = bump()
                // (It makes a difference where a type can not be copied.)
                var f = try funcDecl(member: true)
                f.consuming = word == "consuming"
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("mutating") && !isStatic {
                _ = bump()
                if kind == "class" {
                    throw ParseError(message: "'mutating' is not valid on methods in classes", at: lastPlace())
                }
                if !isPunct("func") {
                    throw ParseError(message: "expected 'func' after 'mutating'")
                }
                var f = try funcDecl(member: true, mutates: true)
                f.isMutating = true
                body.methods.append(f)
                try endOfStmt()
            } else if isPunct("init") && !isStatic {
                let start = here()
                _ = bump()
                let forced = isPunct("!")
                let failable = eat("?") || eat("!")
                var generics = try genericParams()
                var params = try funcParams()
                ownGenerics(&generics, &params)
                let isAsync = eatIdent("async")
                var throwing = false
                var throwsType: TypeRef? = nil
                if isIdent("throws") {
                    _ = bump()
                    throwing = true
                    if isPunct("(") && !token().spaceBefore {
                        _ = bump()
                        throwsType = try typeRef()
                        try expect(")", "after thrown error type")
                    }
                } else if isIdent("rethrows") {
                    // Marked with the error type name `rethrows`, as the compiler does.
                    _ = bump()
                    throwing = true
                    throwsType = TypeRef.name("rethrows").placed(lastPlace(), end: lastEnd())
                }
                let requires = try whereClause(&generics, true)
                var written = try functionBody()
                // `init?(x: Int) { nil }`
                if failable, written.count == 1, case .expr(let e) = written[0].kind, case .null = e.kind {
                    written = [Stmt.returnStmt(e).placed(like: written[0])]
                }
                let block = try returningNil(written, failable)
                if failable {
                    var made = try failableFactory(params, isAsync, throwing, throwsType, forced, start, lastEnd())
                    made.requires = requires
                    made.generics = generics
                    body.methods.append(made)
                    if !throwing {
                        throwing = true
                        throwsType = TypeRef.name(noValue).placed(start, end: start)
                    }
                }
                var f = FuncDecl(
                    name: "init", generics: generics, params: params, isAsync: isAsync, throwing: throwing,
                    throwsType: throwsType, ret: nil, body: block, at: start, nameAt: start,
                    endAt: lastPlace(), end: lastEnd())
                f.requires = requires
                f.kind = "init"
                f.isMutating = kind != "class"
                body.methods.append(f)
                try endOfStmt()
            } else if atEnd() {
                throw ParseError(message: "expected '}' at end of \(kind)")
            } else {
                throw ParseError(message: "expected a declaration in \(kind), found \(found())")
            }
        }
    }

    // `var name: T { get-body }` or `{ get { } set { } }`.
    mutating func computed(
        _ body: inout TypeBody, _ name: String, _ place: Int, _ ty: TypeRef, _ isStatic: Bool, _ index: [FuncParam] = []
    ) throws {
        let start = here()
        var getterEnd = noPlace
        var setterEnd = noPlace
        var setterAt = noPlace
        let w = identAt(1)
        let special = w == "get" && (identAt(2) == "async" || identAt(2) == "throws")
            || (isPunctAt(1, "mutating") || w == "nonmutating" || w == "borrowing" || w == "__consuming") && isAccessor(2)
        if isAccessor(1) && (isPunctAt(2, "{") || isPunctAt(2, "(")) || special {
            _ = bump()
            var getter: [Stmt]? = nil
            var setter: [Stmt]? = nil
            var setterName = "newValue"
            var nonmutating = false
            var effects = Effects()
            while !isPunct("}") {
                if isPunct("mutating") && isAccessor(1) {
                    _ = bump()
                    effects.isMutating = effects.isMutating || isIdent("get")
                    continue
                }
                let acc = try identName("'get' or 'set'")
                if (acc == "nonmutating" || acc == "borrowing" || acc == "__consuming") && isAccessor(0) {
                    // The setter does not change the value itself.
                    nonmutating = nonmutating || acc == "nonmutating" && isIdent("set")
                    continue
                }
                if acc == "get" {
                    try getterEffects(&effects)
                    getter = try functionBody()
                    getterEnd = lastPlace()
                } else if acc == "_read" {
                    let block = try yieldingBody("read")
                    if getter == nil {
                        getter = try settled(block)
                        getterEnd = lastPlace()
                    }
                } else if acc == "_modify" {
                    let at = nameAt
                    let block = try yieldingBody("modify")
                    if setter == nil {
                        setter = block
                        setterName = yielded
                        setterAt = at
                        setterEnd = lastPlace()
                    }
                } else if acc == "set" {
                    setterAt = nameAt
                    setterName = "newValue"
                    if eat("(") {
                        setterName = try identName("setter parameter name")
                        try expect(")", "after setter parameter")
                    }
                    setter = try functionBody()
                    setterEnd = lastPlace()
                } else if acc == "willSet" || acc == "didSet" {
                    throw observerBeside(acc, nameAt, getter != nil)
                } else {
                    throw ParseError(message: "expected 'get' or 'set' accessor", at: nameAt)
                }
                _ = eat(";")
            }
            _ = bump()
            guard let g = getter else {
                throw ParseError(message: "computed property must have a getter", at: start)
            }
            if setter != nil {
                try effects.besideSetter(setterAt, name)
            }
            body.methods.append(accessorDecl(name, ty, index, g, isStatic ? "staticGetter" : "getter", start, place))
            body.methods[body.methods.count - 1].endAt = getterEnd
            // (One that a setter can follow stays a getter.)
            let inPlace = effects.isMutating && setter != nil && !isStatic && name != "subscript"
            if inPlace {
                body.methods[body.methods.count - 1].isMutating = true
                placeAccessor(&body.methods[body.methods.count - 1])
            } else {
                effects.put(&body.methods[body.methods.count - 1])
            }
            if let s = setter {
                let param = FuncParam(
                    label: nil, name: setterName, type: ty, defaultValue: nil, isInout: false, convention: "",
                    at: setterAt)
                var f = accessorDecl(
                    isStatic ? staticSetter + name : name, nil, index + [param], s, isStatic ? "static" : "setter", start, place)
                f.endAt = setterEnd
                f.isMutating = !isStatic && !nonmutating
                if inPlace {
                    placeAccessor(&f)
                }
                body.methods.append(f)
            }
        } else {
            let stmts = try functionBody()
            var f = accessorDecl(name, ty, index, stmts, isStatic ? "staticGetter" : "getter", start, place)
            f.endAt = lastPlace()
            body.methods.append(f)
        }
    }

    // A computed local variable, at its `{`: its getter and setter are local
    // functions (see effects.swift).
    mutating func computedLocal(_ name: String, _ place: Int, _ ty: TypeRef) throws -> Stmt {
        var body = TypeBody()
        try computed(&body, name, place, ty, false)
        var all: [Stmt] = []
        for m in body.methods {
            var f = m
            f.name = (f.kind == "setter" ? localSetter : getterPrefix) + name
            f.kind = "normal"
            f.isMutating = false
            all.append(Stmt.localFunc(f).placed(place, end: lastEnd()))
        }
        let getter = all.removeFirst()
        after += all
        if let f = wrappedPlace(body.methods, name) {
            after.append(Stmt.localFunc(f).placed(place, end: lastEnd()))
        }
        try endOfStmt()
        return getter
    }

    // `{ willSet { ... } didSet { ... } }`: a getter and a setter with the
    // name of the stored property, which only they, and the initializers,
    // use directly. The observers are methods that the setter calls.
    mutating func observers(
        _ body: inout TypeBody, _ name: String, _ place: Int, _ ty: TypeRef, _ changes: Bool
    ) throws {
        let start = here()
        _ = bump()
        let first = identAt(0)
        let firstAt = here()
        // Whether each uses its parameter.
        var found: [String: Bool] = [:]
        while !isPunct("}") {
            let word = try identName("'willSet' or 'didSet'")
            let at = nameAt
            if word == "get" || word == "set" {
                throw observerBeside(first, firstAt, word == "get")
            }
            if word != "willSet" && word != "didSet" {
                throw ParseError(message: "expected 'willSet' or 'didSet'", at: at)
            }
            if found[word] != nil {
                throw ParseError(message: "variable already has '\(word)'", at: at)
            }
            var param = word == "willSet" ? "newValue" : "oldValue"
            var used = false
            if eat("(") {
                param = try identName("parameter name")
                try expect(")", "after the parameter name")
                used = true
            }
            let from = pos
            let stmts = try functionBody()
            used = used || mentions(toks, from, pos, param)
            found[word] = used
            var f = accessorDecl("$\(word)_\(name)", nil, [valueParam(param, ty, at)], stmts, "normal", start, at)
            f.endAt = lastPlace()
            f.isMutating = changes
            body.methods.append(f)
            _ = eat(";")
        }
        _ = bump()
        aroundStored(&body, name, place, ty, start, lastEnd(), found)
    }

    // The getter and the setter of the stored property `name`, which has
    // these observers (and whether they use their parameter).
    func aroundStored(
        _ body: inout TypeBody, _ name: String, _ place: Int, _ ty: TypeRef, _ start: Int, _ end: Int,
        _ found: [String: Bool]
    ) {
        func placed(_ e: Expr) -> Expr {
            return e.placed(place, end: end)
        }
        func call(_ word: String, _ value: Expr) -> Stmt {
            let args = [Arg(label: "", value: value)]
            return Stmt.expr(placed(.call(.method(placed(.selfRef), "$\(word)_\(name)"), args))).placed(place, end: end)
        }
        let stored = placed(.member(placed(.selfRef), name))
        let new = placed(.name("$new"))
        var set: [Stmt] = []
        if found["willSet"] != nil {
            set.append(call("willSet", new))
        }
        // Without a use of the old value, the new one stands for it.
        var old = new
        if found["didSet"] == true {
            old = placed(.name("$old"))
            var keep = Stmt.varDecl(false, "$old", nil, stored).placed(place, end: end)
            keep.namesAt = [place]
            set.append(keep)
        }
        set.append(Stmt.assign(stored, "=", new).placed(place, end: end))
        if found["didSet"] != nil {
            set.append(call("didSet", old))
        }
        let get = [Stmt.returnStmt(stored).placed(place, end: end)]
        body.methods.append(accessorDecl(name, ty, [], get, "getter", start, place))
        var setter = accessorDecl(name, nil, [valueParam("$new", ty, place)], set, "setter", start, place)
        setter.isMutating = true
        body.methods.append(setter)
    }

    // The error for an observer beside a getter or a setter.
    func observerBeside(_ observer: String, _ at: Int, _ getter: Bool) -> ParseError {
        return ParseError(message: "'\(observer)' cannot be provided together with a \(getter ? "getter" : "setter")", at: at)
    }

    func valueParam(_ name: String, _ ty: TypeRef, _ at: Int) -> FuncParam {
        return FuncParam(label: nil, name: name, type: ty, defaultValue: nil, isInout: false, convention: "", at: at)
    }

    // The type of the value `e`, if that is plain to see.
    func valueType(_ e: Expr?) -> TypeRef? {
        guard let e = e else {
            return nil
        }
        var name = ""
        switch e.kind {
        case .int:
            name = "Int"
        case .float:
            name = "Double"
        case .bool:
            name = "Bool"
        case .str:
            name = "String"
        case .unary(let o, let x):
            return o == "-" ? valueType(x) : nil
        case .call(.type(let t), _):
            return t
        case .call(.name(let n), _):
            if let c = n.first, c.isUppercase {
                name = n
            } else {
                return toldType(e)
            }
        case .member(let base, let member), .call(.method(let base, let member), _):
            // `State.idle` and `Event.key("a")` are of that type, most of the
            // time.
            guard case .name(let n) = base.kind, let c = n.first, c.isUppercase, let found = staticType(n, member) else {
                return toldType(e)
            }
            name = found
        case .array(let elems):
            guard let t = valueType(elems.first) else {
                return nil
            }
            return TypeRef(kind: .array(t)).placed(e.at, end: e.end)
        default:
            return toldType(e)
        }
        return TypeRef.name(name).placed(e.at, end: e.end)
    }

    // The type of `e`, in the body of a type, from what it names: functions
    // and properties that say theirs, and what a closure gives.
    func toldType(_ e: Expr) -> TypeRef? {
        switch e.kind {
        case .name(let n):
            return declaredType(n, false)
        case .member(let base, let n):
            if case .selfRef = base.kind {
                return declaredType(n, false)
            }
            return nil
        case .call(.name(let n), _):
            return declaredType(n, true)
        case .call(.method(let base, let n), _):
            if case .selfRef = base.kind {
                return declaredType(n, true)
            }
            return nil
        case .binary(let op, let a, let b):
            guard let x = valueType(a), let y = valueType(b) else {
                return nil
            }
            if ["==", "!=", "<", ">", "<=", ">=", "&&", "||"].contains(op) {
                return TypeRef.name("Bool").placed(e.at, end: e.end)
            }
            // (`2 * width`: the number is what the other is.)
            if case .name("Int") = x.kind {
                return y
            }
            return x
        case .ternary(_, let a, _):
            return valueType(a)
        case .call(.value(let f), let args) where args.isEmpty:
            guard case .closure(let c) = f.kind else {
                return nil
            }
            if c.ret != nil || c.throws || c.isAsync {
                return c.ret
            }
            guard let last = c.body.last else {
                return nil
            }
            var value = f
            if case .returnStmt(let given) = last.kind, let x = given {
                value = x
            } else if case .expr(let x) = last.kind, c.body.count == 1 {
                value = x
            } else {
                return nil
            }
            if case .name(let n) = value.kind {
                for s in c.body {
                    if case .varDecl(_, let own, let type, let first) = s.kind, own == n {
                        return type ?? valueType(first)
                    }
                }
            }
            return valueType(value)
        default:
            return nil
        }
    }

    // The type that the property or function `name` says it has: one of the
    // type around the next token, or else a global one.
    func declaredType(_ name: String, _ function: Bool) -> TypeRef? {
        var depth = 0
        var open = pos - 1
        while open >= 0 {
            if isPunctToken(toks[open], "}") {
                depth += 1
            } else if isPunctToken(toks[open], "{") {
                if depth == 0 {
                    break
                }
                depth -= 1
            }
            open -= 1
        }
        guard let at = declaredPlace(open + 1, name, function) ?? declaredPlace(0, name, function) else {
            return nil
        }
        var there = self
        there.pos = at
        return try? there.typeRef()
    }

    // Where the type starts that `name`, declared in the block that starts
    // at `from`, says it has.
    func declaredPlace(_ from: Int, _ name: String, _ function: Bool) -> Int? {
        var depth = 0
        var found = -1
        var k = from
        while k + 2 < toks.count {
            let t = toks[k]
            if isPunctToken(t, in: ["{", "("]) {
                depth += 1
            } else if isPunctToken(t, in: ["}", ")"]) {
                if depth == 0 {
                    break
                }
                depth -= 1
            } else if depth == 0 && identText(toks[k + 1]) == name {
                if !function && isPunctToken(t, in: ["let", "var"]) {
                    return isPunctToken(toks[k + 2], ":") ? k + 3 : nil
                }
                if function && isPunctToken(t, "func") {
                    if found >= 0 || !isPunctToken(toks[k + 2], "(") {
                        return nil
                    }
                    var inside = 0
                    var i = k + 2
                    while i < toks.count {
                        if isPunctToken(toks[i], "(") {
                            inside += 1
                        } else if isPunctToken(toks[i], ")") {
                            inside -= 1
                            if inside == 0 {
                                break
                            }
                        }
                        i += 1
                    }
                    found = i + 1
                }
            }
            k += 1
        }
        if found < 0 || found >= toks.count || !isPunctToken(toks[found], "->") {
            return nil
        }
        return found + 1
    }

    // The name of the type of `owner.member`: what a `static let member` of
    // the program says, or else `owner`.
    func staticType(_ owner: String, _ member: String) -> String? {
        var k = 1
        while k < toks.count
            && !(identText(toks[k - 1]) == "static" && ["let", "var", "func"].contains(word(toks[k])) && k + 1 < toks.count
                && identText(toks[k + 1]) == member)
        {
            k += 1
        }
        if k >= toks.count {
            return owner
        }
        guard k + 3 < toks.count else {
            return nil
        }
        let value = toks[k + 3]
        var ends = true
        if k + 4 < toks.count {
            ends = toks[k + 4].newlineBefore || ["{", "}", "=", ";", ","].contains(word(toks[k + 4]))
        }
        let name = identText(value) == "Self" ? owner : identText(value)
        if isPunctToken(toks[k + 2], ":") {
            return ends && !name.isEmpty ? name : nil
        }
        guard isPunctToken(toks[k + 2], "=") else {
            return nil
        }
        if let c = name.first, c.isUppercase {
            return k + 4 < toks.count && isPunctToken(toks[k + 4], "(") && !toks[k + 4].newlineBefore ? name : nil
        }
        if !ends {
            return nil
        }
        switch value.tok {
        case .int:
            return "Int"
        case .float:
            return "Double"
        case .str:
            return "String"
        default:
            return ["true", "false"].contains(word(value)) ? "Bool" : nil
        }
    }

    func accessorDecl(
        _ name: String, _ ret: TypeRef?, _ params: [FuncParam], _ body: [Stmt], _ kind: String, _ at: Int, _ nameAt: Int
    ) -> FuncDecl {
        var f = FuncDecl(
            name: name, generics: [], params: params, isAsync: false, throwing: false, throwsType: nil, ret: ret,
            body: body, at: at, nameAt: nameAt, end: lastEnd())
        f.kind = kind
        return f
    }

    // The name of a function, which may be an operator:
    // `static func == (lhs: T, rhs: T) -> Bool`.
    mutating func functionName() throws -> String {
        if case .custom(let fix, let op) = peek(0) {
            nameAt = here()
            _ = bump()
            return fix.function(op)
        }
        return try identName("function name")
    }

    // The parameters `params` of the function `name`; those of an operator
    // have no labels.
    func operandsOf(_ name: String, _ params: [FuncParam]) throws -> [FuncParam] {
        var out = params
        if isOperator(name) {
            for i in 0..<out.count {
                if let l = out[i].label, l != out[i].name {
                    throw ParseError(
                        message: "operator cannot have keyword arguments", at: out[i].at, end: out[i].end)
                }
                out[i].label = nil
            }
        }
        return out
    }

    mutating func funcDecl(member: Bool = false, mutates: Bool = false) throws -> FuncDecl {
        let outer = inMutating
        inMutating = mutates
        defer { inMutating = outer }
        let start = here()
        try expect("func")
        let place = here()
        let placeEnd = toks[pos].end
        let marked = toks[pos].mainActor
        let name = try functionName()
        var generics = try genericParams()
        var params = try operandsOf(name, try funcParams())
        ownGenerics(&generics, &params)
        let isAsync = isIdent("async")
        if isAsync {
            _ = bump()
        }
        let (throwing, throwsType) = try throwsClause()
        var ret: TypeRef? = nil
        if eat("->") {
            ret = try typeRef()
        }
        let requires = try whereClause(&generics, member)
        var body: [Stmt] = []
        let silgen = pendingSilgen && !isPunct("{")
        pendingSilgen = false
        if silgen {
        } else if pendingExtern {
            pendingExtern = false
            if isOperator(name) {
                throw ParseError(message: "'@_extern(c)' operators are not supported yet", at: place, end: placeEnd)
            }
            if isPunct("{") {
                throw ParseError(message: "an '@_extern(c)' function cannot have a body")
            }
        } else {
            body = try functionBody()
        }
        var f = FuncDecl(
            name: name, generics: generics, params: params, isAsync: isAsync, throwing: throwing,
            throwsType: throwsType, ret: ret, body: body, at: start, nameAt: place, endAt: lastPlace(),
            end: lastEnd())
        f.mainActor = marked
        f.requires = requires
        if silgen {
            f.externC = name
        }
        return f
    }

    // `x: some P` is shorthand for a generic parameter `<T: P>`.
    func ownGenerics(_ generics: inout [GenericParam], _ params: inout [FuncParam]) {
        for i in 0..<params.count {
            params[i].type = withGenerics(params[i].type, &generics)
        }
    }

    // `t` with a new generic parameter for each `some P` in it.
    func withGenerics(_ t: TypeRef, _ generics: inout [GenericParam]) -> TypeRef {
        func each(_ ts: [TypeRef]) -> [TypeRef] {
            var out: [TypeRef] = []
            for x in ts {
                out.append(withGenerics(x, &generics))
            }
            return out
        }
        var made = TypeRef.name("")
        switch t.kind {
        case .optional(let x):
            made = .optional(withGenerics(x, &generics))
            made.isForced = t.isForced
        case .array(let x):
            made = .array(withGenerics(x, &generics))
        case .dict(let k, let v):
            let parts = each([k, v])
            made = TypeRef(kind: .dict(parts[0], parts[1]))
        case .tuple(let names, let ts):
            made = .tuple(names, each(ts))
        case .generic(let n, let ts):
            made = TypeRef(kind: .generic(n, each(ts)))
        case .opaque(let protocols):
            var g = "some " + protocols.joined(separator: " & ")
            while generics.contains(where: { $0.name == g }) {
                g += " "
            }
            generics.append(
                GenericParam(name: g, constraints: protocols, assocReqs: t.primary, at: t.at, constraintsAt: t.namesAt))
            return TypeRef.name(g).placed(t.at, end: t.end)
        default:
            return t
        }
        made.namesAt = t.namesAt
        made.primary = t.primary
        return made.placed(t.at, end: t.end)
    }

    // `<T, U: P & Q>` after a declaration's name, if present.
    mutating func genericParams() throws -> [GenericParam] {
        var out: [GenericParam] = []
        if !eat("<") {
            return out
        }
        while true {
            let name = try identName("generic parameter name")
            let place = nameAt
            var constraintsAt: [Int] = []
            var constraints: [String] = []
            var same: [AssocReq] = []
            var noncopyable = false
            if eat(":") {
                while true {
                    if eat("~") {
                        let start = lastPlace()
                        let p = try identName("protocol name")
                        if p != "Copyable" {
                            throw ParseError(message: "'~\(p)' is not supported; only '~Copyable' is", at: start, end: lastEnd())
                        }
                        noncopyable = true
                    } else {
                        let names = try constraint("", &same)
                        constraints += names
                        constraintsAt += names.map { _ in nameAt }
                    }
                    if !eat("&") {
                        break
                    }
                }
            }
            var g = GenericParam(name: name, constraints: constraints, assocReqs: same)
            g.noncopyable = noncopyable
            g.at = place
            g.constraintsAt = constraintsAt
            out.append(g)
            if !eat(",") {
                break
            }
        }
        try expect(">", "to end generic parameter list")
        return out
    }

    // `where T: P, C.Item == U`, adding the requirements to `generics`. In
    // a `member`, or an extension, there can be some on the type's own
    // parameters, too, which are returned.
    mutating func whereClause(_ generics: inout [GenericParam], _ inMember: Bool) throws -> [TypeRequirement] {
        var others: [TypeRequirement] = []
        if !eat("where") {
            return others
        }
        while true {
            let name = try identName("generic parameter name")
            let place = nameAt
            var member = ""
            var memberAt = nameAt
            while eat(".") {
                let part = try identName("associated type name")
                memberAt = member.isEmpty ? nameAt : memberAt
                member = member.isEmpty ? part : "\(member).\(part)"
            }
            var index = -1
            for i in 0..<generics.count where index < 0 && generics[i].name == name {
                index = i
            }
            if index < 0 {
                if !inMember {
                    throw ParseError(message: "cannot find type '\(name)' in scope", at: place)
                }
                var r = TypeRequirement(name: name, at: place, member: member, memberAt: memberAt)
                if eat("==") {
                    r.same = try typeRef()
                } else {
                    try expect(":", "in 'where' requirement")
                    var same: [AssocReq] = []
                    r.protocols = try constraintList(member, &same)
                    r.protocolsAt = namesAt
                    others += same.compactMap { $0.on(name, place) }
                }
                others.append(r)
                if !eat(",") {
                    return others
                }
                continue
            }
            if eat("==") {
                generics[index].assocReqs.append(.same(member, memberAt, try typeRef()))
            } else {
                try expect(":", "in 'where' requirement")
                var same: [AssocReq] = []
                let all = try constraintList(member, &same)
                generics[index].assocReqs += same
                if member.isEmpty {
                    generics[index].constraints += all
                    generics[index].constraintsAt += namesAt
                } else {
                    generics[index].assocReqs.append(.conforms(member, memberAt, all))
                }
            }
            if !eat(",") {
                return others
            }
        }
    }

    // A keyword used as an argument label (`in`, `default`), or "".
    func keywordLabel(_ n: Int) -> String {
        let k = punctAt(n)
        if k.isEmpty || k == "inout" || k == "var" || k == "let" {
            return ""
        }
        for c in k where !((c >= "a" && c <= "z") || (c >= "A" && c <= "Z")) {
            return ""
        }
        return k
    }

    // Whether the next token is one like `@escaping`, which is no name.
    func isAttribute() -> Bool {
        return identAt(0).hasPrefix("@")
    }

    mutating func funcParams() throws -> [FuncParam] {
        try expect("(", "to start parameter list")
        var params: [FuncParam] = []
        while !isPunct(")") {
            // `label name: T`, `_ name: T`, or `name: T`
            let start = here()
            var first: String? = nil
            if eat("_") {
            } else if !identAt(0).isEmpty && !isAttribute() {
                first = identAt(0)
                _ = bump()
            } else if !identAt(1).isEmpty && !keywordLabel(0).isEmpty {
                first = keywordLabel(0)
                _ = bump()
            } else {
                throw ParseError(message: "expected parameter name, found \(found())")
            }
            var label: String? = first
            var name = ""
            var oneName = false
            if !identAt(0).isEmpty && !isAttribute() {
                name = identAt(0)
                _ = bump()
            } else if first == nil && !isPunct(":") {
                throw ParseError(message: "expected parameter name after '_'")
            } else if let n = first, !eat("_") {
                name = n
                oneName = true
            } else {
                // `_: T` and `label _: T`: nothing in the body names it.
                name = "$unused\(params.count)"
            }
            try expect(":", "after parameter name")
            let isInout = isIdent("inout")
            if isInout {
                _ = bump()
                try noEscapingInout()
            }
            var convention = ""
            if isIdent("isolated") && (!identAt(1).isEmpty || isPunctAt(1, "(") || isPunctAt(1, "[")) {
                throw ParseError(message: "'isolated' parameters are not supported yet")
            }
            if ["borrowing", "consuming", "__shared", "__owned"].contains(identAt(0)) && !isInout {
                convention = isIdent("borrowing") || isIdent("__shared") ? "borrowing" : "consuming"
                _ = bump()
            }
            var escaping = false
            var autoclosure = false
            var k = 0
            while identAt(k).hasPrefix("@") {
                escaping = escaping || identAt(k) == "@escaping"
                autoclosure = autoclosure || identAt(k) == "@autoclosure"
                k += 1
            }
            if escaping && isInout {
                throw ParseError(message: "inout expression is implicitly escaping")
            }
            var ty = try typeRef()
            if convention == "consuming" && !escaping, case .function = ty.kind {
                throw ParseError(
                    message: "'consuming' cannot be applied to nonescaping closure", at: start, end: lastEnd())
            }
            // `xs: Int...`: an array of the arguments.
            let variadic = eat("...")
            if variadic {
                if isInout || autoclosure {
                    let word = isInout ? "'inout'" : "'@autoclosure'"
                    throw ParseError(
                        message: "\(word) must not be used on variadic parameters", at: start, end: lastEnd())
                }
                if isPunct("=") {
                    throw ParseError(message: "variadic parameter cannot have a default value")
                }
                ty = TypeRef.array(ty).placed(ty.at, end: lastEnd())
            }
            let end = lastEnd()
            var value: Expr? = nil
            if eat("=") {
                value = bareClosure(try expr())
            }
            if autoclosure, let e = value {
                value = delayed(e)
            }
            // Where a variadic parameter's arguments end shows by the next
            // label.
            if label == nil, let last = params.last, last.variadic {
                throw ParseError(message: "a parameter following a variadic parameter requires a label", at: start)
            }
            params.append(
                FuncParam(
                    label: label, name: name, type: ty, defaultValue: value, isInout: isInout,
                    convention: convention, escaping: escaping, variadic: variadic, autoclosure: autoclosure,
                    oneName: oneName, at: start, end: end))
            if !eat(",") {
                break
            }
        }
        try expect(")", "to end parameter list")
        return params
    }

    // After `{`: `{ params in body }` or `{ body }`.
    // `Optional.some(x)` is `Optional(x)`, and `Optional.some` by itself is
    // `{ Optional($0) }`, as `Result.success` is `{ Result.success($0) }`.
    mutating func optionalSome() {
        if !isPunctAt(1, ".") {
            return
        }
        let ofResult = isIdent("Result") && ["success", "failure"].contains(identAt(2))
        if !ofResult && (!isIdent("Optional") || identAt(2) != "some") {
            return
        }
        let (from, next) = (pos, pos + 3)
        if isPunctAt(3, "(") {
            if !ofResult && !isPunctAt(4, "let") && !isPunctAt(4, "var") {
                toks.removeSubrange((from + 1)..<next)
            }
        } else if isPunctAt(3, ")") || isPunctAt(3, ","), from > 0, case .punct(let before) = toks[from - 1].tok,
            ["(", ",", ":"].contains(before)
        {
            var all: [Token] = []
            // (The closure, the call and its argument have places of their own.)
            var made: [(Tok, Int)] = [(.punct("{"), from - 1), (toks[from].tok, from)]
            if ofResult {
                made += [(.punct("."), from + 1), (toks[from + 2].tok, from + 2), (.punct("("), from + 2)]
            } else {
                made.append((.punct("("), from + 1))
            }
            made += [(.ident("$0"), from + 1), (.punct(")"), from + 2), (.punct("}"), from + 2)]
            for (tok, i) in made {
                let place = toks[i]
                all.append(Token(tok: tok, newlineBefore: false, spaceBefore: place.spaceBefore, at: place.at, end: place.end))
            }
            toks = Array(toks[..<from]) + all + Array(toks[next...])
        }
    }

    // `withTaskGroup(of: Int.self) { group in add(&group) }`: the group is a
    // reference, which a variable of the closure holds then.
    mutating func groupVariable() {
        let name = identAt(0)
        if name.isEmpty || !isPunctAt(1, "in") || pos == 0 {
            return
        }
        var at = pos - 1
        if at > 0, case .punct(")") = toks[at - 1].tok {
            var depth = 0
            while true {
                at -= 1
                if case .punct(")") = toks[at].tok {
                    depth += 1
                } else if case .punct("(") = toks[at].tok {
                    depth -= 1
                }
                if depth == 0 || at == 0 {
                    break
                }
            }
        }
        guard at > 0, case .ident(let callee) = toks[at - 1].tok, callee.hasPrefix("with"), callee.hasSuffix("TaskGroup") else {
            return
        }
        var depth = 0
        var end = pos
        var passed = false
        while depth >= 0 && end + 1 < toks.count {
            switch toks[end].tok {
            case .punct("{"):
                depth += 1
            case .punct("}"):
                depth -= 1
            case .punct("&"):
                if case .ident(let n) = toks[end + 1].tok, n == name {
                    passed = true
                }
            default:
                break
            }
            end += 1
        }
        if !passed {
            return
        }
        let (head, first) = (toks[pos], toks[pos + 1])
        func made(_ tok: Tok) -> Token {
            return Token(
                tok: tok, newlineBefore: false, spaceBefore: first.spaceBefore, at: first.at, end: first.end)
        }
        let hidden = Tok.ident("__group")
        toks[pos] = Token(
            tok: hidden, newlineBefore: head.newlineBefore, spaceBefore: head.spaceBefore, at: head.at, end: head.end)
        let stmt = [
            made(.punct("var")), made(.ident(name)), made(.punct("=")), made(hidden), made(.punct(";")),
        ]
        toks = Array(toks[..<(pos + 2)]) + stmt + Array(toks[(pos + 2)...])
    }

    mutating func closureExpr() throws -> Expr {
        let open = lastPlace()
        let marked = pos > 0 && toks[pos - 1].mainActor
        var names: [String] = []
        var values: [Expr] = []
        let listed = isPunct("[") && isCaptureList()
        if listed {
            _ = bump()
            while true {
                // `[weak x]` and `[unowned x]` wrap the value in a marker
                // call, as the compiler does.
                if isIdent("weak") || isIdent("unowned") {
                    let marker = isIdent("weak") ? "__tsWeakCapture" : "__tsUnownedCapture"
                    _ = bump()
                    if isPunct("(") {
                        throw ParseError(message: "'unowned(safe)' and 'unowned(unsafe)' are not supported yet")
                    }
                    var name = "self"
                    let place = here()
                    var value = Expr.selfRef
                    if !eat("self") {
                        name = try identName("captured variable name")
                        value = .name(name)
                    }
                    value.at = place
                    if eat("=") {
                        value = try expr()
                    }
                    if names.contains(name) {
                        throw ParseError(message: "invalid redeclaration of '\(name)'", at: place)
                    }
                    names.append(name)
                    values.append(Expr.call(.name(marker), [Arg(label: "", value: value)]).placed(place, end: noPlace))
                } else if isPunct("self") {
                    // `[self]` only allows implicit `self` in the body, except
                    // in a method that may change `self` later.
                    let place = here()
                    _ = bump()
                    if inMutating {
                        names.append("self")
                        values.append(Expr.selfRef.placed(place, end: noPlace))
                    }
                } else {
                    let name = try identName("captured variable name")
                    let place = nameAt
                    var value = Expr.name(name).placed(place, end: noPlace)
                    if eat("=") {
                        value = try expr()
                    }
                    if names.contains(name) {
                        throw ParseError(message: "invalid redeclaration of '\(name)'", at: place)
                    }
                    names.append(name)
                    values.append(value)
                }
                if !eat(",") {
                    break
                }
            }
            try expect("]", "to end the capture list")
        }
        groupVariable()
        let save = pos
        var params: [Param] = []
        var ret: TypeRef? = nil
        var implicitParams = false
        var throwing = false
        var error: TypeRef? = nil
        var isAsync = false
        if listed && eat("in") {
        } else if let header = closureHeader() {
            params = header.0
            ret = header.1
            throwing = closureThrows
            error = closureError
            isAsync = closureAsync
        } else {
            pos = save
            implicitParams = true
        }
        let saved = noTrailing
        noTrailing = false
        let savedJumps = jumps
        jumps = JumpContext()
        defer {
            noTrailing = saved
            jumps = savedJumps
        }
        let outerParams = usedParams
        usedParams = 0
        let body = try builtBody(open, try blockRest())
        var c = Closure(params: params, implicitParams: implicitParams, ret: ret, body: body)
        c.usedParams = usedParams
        // (`{ [x] in $0 + x }` is written with `in` too.)
        if listed && params.isEmpty && ret == nil && usedParams > 0 {
            c.implicitParams = true
        }
        usedParams = outerParams
        c.throws = throwing
        c.error = error
        c.isAsync = isAsync
        c.mainActor = marked
        c.captureNames = names
        c.captureValues = values
        c.endAt = lastPlace()
        return .closure(c)
    }

    func isCaptureList() -> Bool {
        if identAt(1) == "weak" || identAt(1) == "unowned" {
            return true
        }
        var depth = 0
        var i = 0
        while true {
            switch peek(i) {
            case .eof:
                return false
            case .punct(let p):
                if p == "[" {
                    depth += 1
                } else if p == "]" {
                    depth -= 1
                    if depth == 0 {
                        return isPunctAt(i + 1, "in") || isPunctAt(i + 1, "(") || isPunctAt(i + 1, "_")
                            || !identAt(i + 1).isEmpty && !toks[pos + i + 1].newlineBefore
                    }
                }
            default:
                break
            }
            i += 1
        }
    }

    mutating func closureParamName() -> String? {
        let n = identAt(0)
        if !n.isEmpty && !n.hasPrefix("$") {
            _ = bump()
            return n
        }
        if isPunct("_") {
            _ = bump()
            return "_"
        }
        return nil
    }

    // `(a: Int, b) -> R in` or `a, b in`; nil if there is no header.
    mutating func closureHeader() -> ([Param], TypeRef?)? {
        var params: [Param] = []
        if eat("(") {
            while !isPunct(")") {
                let place = here()
                guard let n = closureParamName() else {
                    return nil
                }
                var ty: TypeRef? = nil
                if eat(":") {
                    guard let t = try? parameterType() else {
                        return nil
                    }
                    ty = t
                }
                params.append(Param(name: n, type: ty, at: place))
                if !eat(",") {
                    break
                }
            }
            if !eat(")") {
                return nil
            }
        } else {
            while true {
                let place = here()
                guard let n = closureParamName() else {
                    return nil
                }
                params.append(Param(name: n, type: nil, at: place))
                if !eat(",") {
                    break
                }
            }
        }
        closureAsync = isIdent("async") && (isPunctAt(1, "->") || isPunctAt(1, "in") || identAt(1) == "throws")
        if closureAsync {
            _ = bump()
        }
        closureThrows = isIdent("throws") && (isPunctAt(1, "->") || isPunctAt(1, "in") || isPunctAt(1, "("))
        closureError = nil
        if closureThrows {
            guard let clause = try? throwsClause() else {
                return nil
            }
            closureError = clause.1
        }
        var ret: TypeRef? = nil
        if eat("->") {
            guard let t = try? typeRef() else {
                return nil
            }
            ret = t
        }
        return eat("in") ? (params, ret) : nil
    }

    // A function's body, where the jumps around it mean nothing.
    mutating func functionBody() throws -> [Stmt] {
        let open = here()
        let body = try blockIn(JumpContext())
        return try builtBody(open, body)
    }

    mutating func loopBody() throws -> [Stmt] {
        var inner = jumps
        inner.inLoop = true
        return try blockIn(inner)
    }

    mutating func blockIn(_ context: JumpContext) throws -> [Stmt] {
        let saved = jumps
        jumps = context
        defer { jumps = saved }
        return try block()
    }

    // `break` or `continue` (to `label`, unless that is empty) must have
    // a place to go.
    func checkJump(_ isBreak: Bool, _ label: String, _ place: Int, _ labelAt: Int) throws {
        let word = isBreak ? "break" : "continue"
        let known = label.isEmpty ? jumps.inLoop || (isBreak && jumps.inSwitch) : jumps.labels.contains(label)
        if known {
            if !isBreak && !label.isEmpty && !jumps.loopLabels.contains(label) {
                throw ParseError(message: "'continue' label '\(label)' does not refer to a loop", at: labelAt)
            }
            return
        }
        if jumps.inDefer {
            throw ParseError(message: "'\(word)' cannot transfer control out of a defer statement", at: place)
        }
        if label.isEmpty {
            let labeled = word == "break" && !jumps.labels.isEmpty
            throw ParseError(
                message: "'\(word)' is only allowed inside a loop", at: place,
                notes: labeled ? ["use a labeled 'break' to leave an 'if' or 'do' statement"] : [])
        }
        throw ParseError(message: "cannot find label '\(label)' in scope", at: labelAt)
    }

    mutating func block() throws -> [Stmt] {
        try expect("{", "to start block")
        let saved = noTrailing
        noTrailing = false
        defer { noTrailing = saved }
        return try blockRest()
    }

    // Statements up to and including the closing `}`.
    mutating func blockRest() throws -> [Stmt] {
        var stmts: [Stmt] = []
        while true {
            if eat("}") {
                endsWith(stmts)
                return stmts
            }
            if atEnd() {
                throw ParseError(message: "expected '}' at end of block")
            }
            if !eat(";") {
                stmts.append(try stmt())
                stmts += after
                after = []
            }
        }
    }

    // Statements up to the end of the input.
    mutating func statements() throws -> [Stmt] {
        var stmts: [Stmt] = []
        while !atEnd() {
            if !eat(";") {
                stmts.append(try stmt())
                stmts += after
                after = []
            }
        }
        return stmts
    }

    // The type of a variable: `: T`, or for `a` in `var a, b: T` the one
    // that follows the last name.
    mutating func varType() throws -> TypeRef? {
        if eat(":") {
            return try typeRef()
        }
        var n = 0
        while isPunctAt(n, ",") && !identAt(n + 1).isEmpty {
            n += 2
        }
        if n == 0 || !isPunctAt(n, ":") {
            return nil
        }
        let saved = pos
        pos += n + 1
        let ty = try typeRef()
        // In `var a, b: T = e`, `a` has no type.
        let alone = !isPunct("=")
        pos = saved
        return alone ? ty : nil
    }

    mutating func endOfStmt() throws {
        let from = varsFrom
        varsFrom = nil
        if let vars = from, isPunct(",") {
            // `let a = 1, b = 2` is `let a = 1; let b = 2`.
            var again: [Token] = []
            var k = vars.0
            while true {
                let t = toks[k]
                again.append(Token(tok: t.tok, newlineBefore: false, spaceBefore: t.spaceBefore, at: t.at, end: t.end,
                    mainActor: t.mainActor))
                if isPunctToken(t, "let") || isPunctToken(t, "var") {
                    break
                }
                k += 1
            }
            let comma = token()
            toks[pos] = Token(tok: .punct(";"), newlineBefore: false, spaceBefore: false, at: comma.at, end: comma.end)
            _ = bump()
            sameAccess.append((vars.1, here()))
            toks.insert(contentsOf: again, at: pos)
            return
        }
        if eat(";") {
            return
        }
        if jumps.inSwitch && (isPunct("case") || isPunct("default")) {
            return
        }
        if !token().newlineBefore && !isPunct("}") && !atEnd() {
            throw ParseError(message: "consecutive statements on a line must be separated by ';'")
        }
    }

    mutating func conds() throws -> [Cond] {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        var out: [Cond] = []
        while true {
            if isPunct("let") || isPunct("var") {
                let mutable = isPunct("var")
                _ = bump()
                // `if let (a, b) = x` is `if case let (a, b)? = x`.
                // (`if let _ = x` only asks whether there is a value.)
                if isPunct("(") || (isPunct("_") && isPunctAt(1, "=")) {
                    let p = try pattern(mutable ? "var" : "let")
                    try expect("=", "after tuple pattern")
                    out.append(.match(Pattern.optionalSome(p).placed(p.at, end: p.end), try expr()))
                    if !eat(",") {
                        return out
                    }
                    continue
                }
                // `guard let self = self`, in a closure that captures `self`
                // weakly.
                let place = here()
                var name = "self"
                if !eat("self") {
                    name = try identName("variable name")
                }
                var type: TypeRef? = nil
                if eat(":") {
                    type = try typeRef()
                }
                var value = Expr.name(name)
                if name == "self" {
                    value = .selfRef
                }
                value.at = place
                if eat("=") {
                    value = try expr()
                }
                if let t = type {
                    // `if let x: T = v` is `if let x = v as T?`.
                    let some = TypeRef.optional(t).placed(t.at, end: t.end)
                    value = Expr.cast(value, "as", some).placed(value.at, end: value.end)
                }
                out.append(.bind(mutable, name, value, place))
            } else if eat("case") {
                let p = try pattern("")
                try expect("=", "after 'case' pattern")
                out.append(asked(p, try expr()))
            } else if isIdent("#available") || isIdent("#unavailable") {
                // `#available(macOS 13, *)`: there are no versions to check here.
                let available = isIdent("#available")
                let place = here()
                _ = bump()
                try expect("(", "in availability query")
                if available {
                    if let end = platformVersions(toks, pos) {
                        pos = end
                    }
                    try expect("*", "after the platforms of an availability query")
                } else {
                    repeat {
                        let name = try identName("platform name")
                        guard let end = versionEnd(toks, pos) else {
                            throw ParseError(message: "expected version number")
                        }
                        if !platforms.contains(name) {
                            throw ParseError(message: "unrecognized platform name '\(name)'", at: nameAt)
                        }
                        pos = end
                    } while eat(",")
                }
                try expect(")", "to end availability query")
                out.append(.expr(Expr.bool(available).placed(place, end: lastEnd())))
            } else {
                out.append(.expr(try expr()))
            }
            if !eat(",") {
                return out
            }
        }
    }

    mutating func exprNoTrailing() throws -> Expr {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        return try expr()
    }

    /// `try`/`await` in front of a range operand, as in `for x in try items()`.
    mutating func prefixed() throws -> Expr {
        let at = here()
        return try prefixedInner().placed(at, end: lastEnd())
    }

    mutating func prefixedInner() throws -> Expr {
        if unsafeKeyword() {
            _ = bump()
            let e = try prefixed()
            unsafeSpans.append((e.at, e.end))
            return e
        }
        if isIdent("await") && !awaitIsName() {
            _ = bump()
            return .awaitExpr(try prefixed())
        }
        if isIdent("try") {
            _ = bump()
            var kind = "plain"
            if !token().spaceBefore {
                if eat("?") {
                    kind = "optional"
                } else if eat("!") {
                    kind = "forced"
                }
            }
            return .tryExpr(kind, try prefixed())
        }
        return try rangeOperand()
    }

    // Whether the `...` here has nothing after it: `case 1...:`, `(1...)`.
    func endsRange() -> Bool {
        let next = toks[min(pos + 1, toks.count - 1)]
        if next.newlineBefore {
            return true
        }
        switch next.tok {
        case .eof:
            return true
        case .punct(let p):
            return [")", "]", ",", ":", "{", "}", ";", "where"].contains(p)
        default:
            return false
        }
    }

    // `1...`, `..<1` or `...1` as a value: the library's `name` of `bound`.
    func oneSided(_ name: String, _ bound: Expr) -> Expr {
        return Expr.call(.name(name), [Arg(label: "", value: bound)])
    }

    mutating func rangeOperand() throws -> Expr {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        return try binary(Prec.range + 1)
    }

    // Notes where the block `stmts` ends: at the last token.
    mutating func endsWith(_ stmts: [Stmt]) {
        if stmts.count > 1 {
            blockEnds[stmts[stmts.count - 1].at] = lastPlace()
        }
    }

    // Whether a line starts with an expression, which belongs to a `return`
    // on the line before.
    func atValue() -> Bool {
        switch token().tok {
        case .int, .float, .str:
            return true
        case .punct(let p):
            return ["true", "false", "nil", "self", "(", "[", ".", "-", "!", "~"].contains(p)
        case .ident(let n):
            let starts = [
                "defer", "do", "throw", "fallthrough", "class", "actor", "protocol", "extension", "typealias", "import",
                "static", "async",
            ]
            return quoted(0) || (!starts.contains(n) && !n.hasPrefix("#") && !n.hasPrefix("@") && !isPunctAt(1, ":"))
        default:
            return false
        }
    }

    // At an `if` or `switch`, where an expression goes.
    func atBranches() -> Bool {
        return isPunct("if") || isPunct("switch")
    }

    // An `if` or `switch` used as an expression: a statement whose branches
    // do with their values what `make` says.
    mutating func branches(_ make: (Expr) -> Stmt) throws -> Stmt {
        return usingBranches(try branchStmt(), make)
    }

    // An `if` or `switch` whose branches all have values. `as T` after it
    // applies to each of them.
    mutating func branchStmt() throws -> Stmt {
        let start = here()
        let word = isPunct("if") ? "if" : "switch"
        let end = token().end
        var s = try word == "if" ? ifStmt() : switchStmt().placed(start, end: lastEnd())
        try checkBranches(s, blockEnds)
        while isIdent("as") && !token().newlineBefore && !isPunctAt(1, "?") && !isPunctAt(1, "!") {
            _ = bump()
            let ty = try typeRef()
            s = usingBranches(s) { Stmt.expr(Expr.cast($0, "as", ty).placed($0.at, end: $0.end)) }
        }
        let ends = isPunct("}") || isPunct(";") || isPunct(",") || isPunct("case") || isPunct("default") || atEnd()
        if !token().newlineBefore && !ends {
            throw misplacedBranches(word, start, end)
        }
        return s
    }

    // `let name: ty = if ...`: a variable without a value, and then the
    // statement whose branches each give it one.
    mutating func branchesVar(_ mutable: Bool, _ name: String, _ place: Int, _ ty: TypeRef?) throws -> Stmt {
        let from = pos
        let s = try branchStmt()
        // Inside, the name may mean something else: then the value goes
        // through a variable with another name.
        var hidden = false
        for k in from..<pos where identText(toks[k]) == name {
            hidden = true
        }
        let first = hidden ? "$branches_\(name)" : name
        var target = Expr.name(first).placed(place, end: place + name.utf8.count)
        target.nameAt = place
        let to = target
        after.append(usingBranches(s) { Stmt.assign(to, "=", $0) })
        var declared = Stmt.varDecl(hidden ? false : mutable, first, ty, nil)
        declared.namesAt = [place]
        declared.branches = [s]
        if hidden {
            var last = Stmt.varDecl(mutable, name, nil, to).placed(place, end: place + name.utf8.count)
            last.namesAt = [place]
            after.append(last)
        }
        return declared
    }

    mutating func stmt() throws -> Stmt {
        let at = here()
        let s = try stmtInner()
        // Without the `;` after it.
        let ends = isPunctToken(toks[pos - 1], ";") ? toks[pos - 2].end : lastEnd()
        return s.placed(at, end: ends)
    }

    // Reads a statement's last `()`, which is no value here.
    mutating func eatUnit() -> Bool {
        if !isPunct("(") || !isPunctAt(1, ")") {
            return false
        }
        var ends = isPunctAt(2, "}") || isPunctAt(2, ";")
        let next = toks[min(pos + 2, toks.count - 1)]
        if case .eof = next.tok {
            ends = true
        }
        if next.newlineBefore {
            ends = true
            if case .custom = next.tok {
                ends = false
            } else if case .punct(let p) = next.tok, p == "." || (binaryPrecedence(p) > 0 && p != "&") {
                ends = false
            }
        }
        if ends {
            _ = bump()
            _ = bump()
        }
        return ends
    }

    mutating func stmtInner() throws -> Stmt {
        if atWrapper() {
            _ = try wrapped(false, false)
        }
        let onTop = atTop
        atTop = false
        if !onTop && isIdent("lazy") && isPunctAt(1, "var") {
            try lazyVariable()
        }
        if !yielding.isEmpty && isIdent("yield") {
            return try yieldStmt()
        }
        if atLocalType() {
            let start = here()
            try localType()
            // (The block still counts it.)
            let s = Stmt.block([]).placed(start, end: lastEnd())
            try endOfStmt()
            return s
        }
        if isIdent("extension") && !identAt(1).isEmpty {
            throw ParseError(message: "declaration is only valid at file scope")
        }
        if isIdent("async") && isPunctAt(1, "let") {
            _ = bump()
            let s = try stmt()
            switch s.kind {
            case .varDecl(let m, let n, let ty, let initial):
                if let e = initial {
                    return Stmt(kind: .varDecl(m, n, ty, Expr.asyncLet(e).placed(like: e)), at: s.at, namesAt: s.namesAt, end: s.end)
                }
                return s
            default:
                return s
            }
        }
        if isIdent("discard") && isPunctAt(1, "self") {
            _ = bump()
            _ = bump()
            sawDiscard = true
            return .assign(.member(.selfRef, "$discarded"), "=", .bool(true))
        }
        if isPunct("self") && (isPunctAt(1, "=") || (isPunctAt(1, ".") && isPunctAt(2, "init"))) {
            sawReplacedSelf = true
        }
        let start = here()
        let label = identAt(0)
        if !label.isEmpty && isPunctAt(1, ":") {
            let isLoop = isPunctAt(2, "while") || isPunctAt(2, "for") || isPunctAt(2, "repeat")
            if !isLoop && !isPunctAt(2, "switch") && !isPunctAt(2, "if") && identAt(2) != "do" {
                throw ParseError(
                    message: "labels are only valid on loops, 'if', 'switch' and 'do' statements", at: start)
            }
            if jumps.labels.contains(label) {
                throw ParseError(message: "label '\(label)' cannot be reused on an inner statement", at: start)
            }
            _ = bump()
            _ = bump()
            let saved = jumps
            defer { jumps = saved }
            jumps.labels.append(label)
            if isLoop {
                jumps.loopLabels.append(label)
            }
            let body = try stmt()
            // A `for await` loop is a block around a `while`: the label goes on the loop.
            switch body.kind {
            case .block(let stmts):
                if stmts.count == 2 {
                    switch stmts[0].kind {
                    case .varDecl(_, let name, _, _):
                        if name == "$asyncIterator" {
                            return Stmt.block([stmts[0], .labeled(label, stmts[1])]).placed(body.at, end: body.end)
                        }
                    default:
                        break
                    }
                }
            default:
                break
            }
            return .labeled(label, body)
        }
        var s = Stmt.expr(.null)
        var from = pos
        if pos > 0 && identText(toks[pos - 1]) == "async" && isPunct("let") {
            from -= 1
        }
        var vars: Int? = nil
        if (isPunct("let") || isPunct("var")) && isPunctAt(1, "(") {
            let mutable = isPunct("var")
            _ = bump()
            vars = here()
            var inner: [Stmt] = []
            let (names, places) = try tupleNames(mutable, &inner)
            // `let (a, b): (Int, String) = e` checks `e` against the type.
            var ty: TypeRef? = nil
            if eat(":") {
                ty = try typeRef()
            }
            if let t = ty, !isPunct("="), inner.isEmpty, case .tuple(_, let types) = t.kind, types.count == names.count {
                s = separateVariables(mutable, names, places, types)
                try endOfStmt()
                return s
            }
            try expect("=", "after tuple pattern")
            var e = try expr()
            if let t = ty {
                e = Expr.cast(e, "as", t).placed(e.at, end: lastEnd())
            }
            after += inner
            s = .tupleDecl(mutable, names, e)
            s.namesAt = places
        } else if isPunct("let") || isPunct("var") {
            let mutable = isPunct("var")
            let start = here()
            _ = bump()
            if eat("_") {
                // `let _: T = e` checks `e` against the type and drops it.
                vars = toks[pos - 1].at
                var ty: TypeRef? = nil
                if eat(":") {
                    ty = try typeRef()
                }
                try expect("=", "after '_'")
                let start = here()
                var e = try expr()
                if let t = ty {
                    e = Expr.cast(e, "as", t).placed(start, end: lastEnd())
                }
                s = .block([Stmt.expr(e).placed(start, end: lastEnd())])
            } else {
                let name = try identName("variable name")
                let place = nameAt
                let ty = try varType()
                if mutable, isPunct("{"), !observed(), let t = ty {
                    return try computedLocal(name, place, t)
                }
                var initial: Expr? = nil
                let assigned = eat("=")
                if assigned && atBranches() {
                    s = try branchesVar(mutable, name, place, ty)
                    varsFrom = (from, place)
                    try endOfStmt()
                    return s
                }
                if assigned {
                    initial = try expr()
                }
                if ty == nil, let e = initial {
                    initial = closureWithTypes(e)
                }
                if ty == nil && initial == nil {
                    throw ParseError(message: "type annotation missing in pattern", at: place)
                }
                if isPunct("{") && observed() {
                    return try observedVar(mutable, name, place, ty, initial, start, onTop)
                }
                let (shown, value) = opaqueValue(ty, initial)
                s = .varDecl(mutable, name, shown, value)
                s.namesAt = [place]
                vars = place
            }
        } else if isPunct("if") {
            return try ifStmt()
        } else if isPunct("switch") {
            return try switchStmt()
        } else if eat("guard") {
            let cs = try conds()
            try expect("else", "after 'guard' condition")
            s = .guardStmt(cs, try block())
        } else if eat("repeat") {
            let body = try loopBody()
            try expect("while", "after 'repeat' body")
            s = .repeatWhile(body, try expr())
        } else if eat("while") {
            let cs = try conds()
            return .whileStmt(cs, try loopBody())
        } else if eat("for") {
            return try forStmt()
        } else if eat("return") {
            if jumps.inDefer {
                throw ParseError(message: "'return' cannot transfer control out of a defer statement", at: start)
            }
            if atBranches() {
                // On the next line, too.
                return try branches { Stmt.returnStmt($0) }
            } else if isPunct("}") || isPunct(";") || atEnd() || (token().newlineBefore && !atValue()) {
                s = .returnStmt(nil)
            } else {
                s = .returnStmt(try expr())
            }
        } else if isPunct("break") || isPunct("continue") {
            let isBreak = isPunct("break")
            let start = here()
            _ = bump()
            let labelAt = here()
            var target = ""
            if !identAt(0).isEmpty && !token().newlineBefore {
                target = identAt(0)
                _ = bump()
            }
            try checkJump(isBreak, target, start, labelAt)
            s = isBreak ? .breakStmt(target) : .continueStmt(target)
        } else if isPunct("{") {
            // A closure; the checker rejects it unless it is a
            // single-expression body's value: `{ x in { x + 1 } }`.
            s = .expr(try expr())
        } else if isPunct("func") {
            return .localFunc(try funcDecl())
        } else if isIdent("defer") && isPunctAt(1, "{") {
            _ = bump()
            var inner = JumpContext()
            inner.inDefer = true
            return .deferStmt(try blockIn(inner))
        } else if isIdent("do") && (isPunctAt(1, "{") || identAt(1) == "throws") {
            _ = bump()
            let at = here()
            let (throwing, type) = try throwsClause()
            let body = try block()
            var catches: [CatchClause] = []
            while isIdent("catch") {
                catches += try catchClause()
            }
            if catches.isEmpty {
                if throwing {
                    throw ParseError(
                        message: "a 'do' statement with a 'throws' clause must have at least one 'catch'", at: at)
                }
                return .block(body)
            }
            if throwing {
                catches[0].thrown = type ?? TypeRef.name("Error").placed(at, end: at)
            }
            return .doCatch(body, catches)
        } else if isIdent("throw") {
            _ = bump()
            s = .throwStmt(try expr())
        } else if isPunct("(") && eatUnit() {
            s = .block([])
        } else if isPunct("_") && isPunctAt(1, "=") {
            _ = bump()
            _ = bump()
            let start = here()
            if eatUnit() {
                s = .block([])
            } else {
                var value = try expr()
                // (`{ ... }` alone is no statement.)
                if case .closure = value.kind {
                    value = Expr.paren(value).placed(start, end: lastEnd())
                }
                let e = Stmt.expr(value).placed(start, end: lastEnd())
                // In a block: it is no value of the body it is alone in.
                s = .block([e])
            }
        } else {
            let first = pos
            let seen = (usedParams, unsafeSpans.count, after.count)
            let marked = unsafeKeyword()
            var read: Expr? = nil
            do {
                read = try expr()
            } catch {
                if assignedBranch == noPlace {
                    throw error
                }
                let question = assignedBranch
                assignedBranch = noPlace
                forgetSince(seen)
                if !(try assignedBranches(first, question)) {
                    throw error
                }
                return try stmt()
            }
            let e = read!
            let op = punctAt(0)
            if assignmentMarks.contains(op) {
                _ = bump()
                if op == "=" && atBranches() {
                    return try branches {
                        // `state = if busy { .busy } else { state }` is no mistake.
                        switch $0.kind {
                        case .name, .member:
                            return Stmt.assign(e, op, Expr.paren($0).placed(like: $0))
                        default:
                            return Stmt.assign(e, op, $0)
                        }
                    }
                }
                let value = try expr()
                var (target, covered) = covering(e, value)
                var first = withoutDefault(&target, op, &covered)
                if op == "=", let parts = apart(target, covered) {
                    s = .block(parts)
                } else {
                    s = .assign(target, op, covered)
                }
                if !first.isEmpty {
                    first.append(s.placed(start, end: lastEnd()))
                    s = .block(first)
                }
                if marked {
                    // `unsafe` in front of an assignment covers both sides.
                    unsafeSpans.append((e.at, lastEnd()))
                }
            } else {
                s = .expr(e)
            }
        }
        if let name = vars {
            varsFrom = (from, name)
        }
        try endOfStmt()
        return s
    }

    // Drops what parsing an expression noted, before it is parsed again.
    mutating func forgetSince(_ seen: (Int, Int, Int)) {
        usedParams = seen.0
        while unsafeSpans.count > seen.1 {
            unsafeSpans.removeLast()
        }
        while after.count > seen.2 {
            after.removeLast()
        }
    }

    // `c ? x += 1 : f()`, which starts at token `from`, as
    // `if (c) { x += 1 } else { f() }`: puts those tokens in its place, if
    // it is one.
    mutating func assignedBranches(_ from: Int, _ question: Int) throws -> Bool {
        var depth = 0
        var nested = 0
        var colon = noPlace
        for k in from..<toks.count {
            guard case .punct(let p) = toks[k].tok else {
                continue
            }
            if ["(", "[", "{"].contains(p) {
                depth += 1
            } else if [")", "]", "}"].contains(p) {
                depth -= 1
            }
            if depth < 0 || (k == question && depth != 0) {
                break
            }
            if k > question && depth == 0 {
                if p == "?" && toks[k].spaceBefore {
                    nested += 1
                } else if p == ":" && nested > 0 {
                    nested -= 1
                } else if p == ":" {
                    colon = k
                    break
                }
            }
        }
        if colon == noPlace {
            return false
        }
        let seen = (usedParams, unsafeSpans.count, after.count)
        pos = colon + 1
        _ = try expr()
        forgetSince(seen)
        let at = toks[question].at
        let end = toks[question].end
        var new = quotedTokens("if (", at, end)
        new[0].newlineBefore = toks[from].newlineBefore
        new += Array(toks[from..<question])
        new += quotedTokens(") {", at, end)
        new += Array(toks[question + 1..<colon])
        new += quotedTokens("} else {", at, end)
        new += Array(toks[colon + 1..<pos])
        new += quotedTokens("}", at, end)
        toks.replaceSubrange(from..<pos, with: new)
        pos = from
        return true
    }

    // `let (a, b): (A, B)` without a value: each is a variable of its own.
    mutating func separateVariables(_ mutable: Bool, _ names: [String], _ places: [Int], _ types: [TypeRef]) -> Stmt {
        var all: [Stmt] = []
        for (i, name) in names.enumerated() where name != "_" {
            var s = Stmt.varDecl(mutable, name, types[i], nil).placed(places[i], end: lastEnd())
            s.namesAt = [places[i]]
            all.append(s)
        }
        if all.isEmpty {
            return .block([])
        }
        let first = all.removeFirst()
        after += all
        return first
    }

    mutating func ifStmt() throws -> Stmt {
        let at = here()
        return try ifStmtInner().placed(at, end: lastEnd())
    }

    mutating func ifStmtInner() throws -> Stmt {
        try expect("if")
        let cs = try conds()
        let then = try block()
        var els: [Stmt]? = nil
        if eat("else") {
            if isPunct("if") {
                els = [try ifStmt()]
            } else {
                els = try block()
            }
        }
        return .ifStmt(cs, then, els)
    }

    mutating func forStmt() throws -> Stmt {
        let start = lastPlace()
        // `for try await x in seq`: an async sequence.
        let tried = isIdent("try") && identAt(1) == "await"
        if tried {
            _ = bump()
        }
        let awaited = isIdent("await") && (!identAt(1).isEmpty || isPunctAt(1, "_") || isPunctAt(1, "("))
        if awaited {
            _ = bump()
        }
        // `for unsafe x in seq`.
        if isIdent("unsafe") && (!identAt(1).isEmpty || isPunctAt(1, "_") || isPunctAt(1, "(")) {
            _ = bump()
        }
        let varsAt = here()
        var places: [Int] = []
        var vars: [String] = []
        var tuple = false
        var first: [Stmt] = []
        if isPunct("case") || isPunct("var") || isPunct("let") || isPunctAt(1, ":") || (isPunct("(") && nestedLoopPattern()) {
            let name = "$element\(varsAt)"
            first.append(try loopPattern(name))
            places.append(varsAt)
            vars.append(name)
        } else if eat("(") {
            tuple = true
            places.append(here())
            vars.append(try loopVar())
            while eat(",") {
                places.append(here())
                vars.append(try loopVar())
            }
            try expect(")", "to end tuple pattern")
        } else {
            places.append(here())
            vars.append(try loopVar())
        }
        try expect("in", "after for-in pattern")
        var lo = try prefixed()
        // The sequence was parsed tighter than `??`, comparisons and
        // ternaries, to find a range operator. Without one, the rest of the
        // expression follows: `for x in a ?? b`, `for x in c ? a : b`.
        if !isPunct("..<") && !isPunct("...") {
            let saved = noTrailing
            noTrailing = true
            lo = try binaryRest(lo, Prec.or)
            noTrailing = saved
        }
        if isPunct("?") && token().spaceBefore {
            _ = bump()
            let a = try exprNoTrailing()
            try expect(":", "in ternary expression")
            lo = Expr.ternary(lo, a, try exprNoTrailing()).placed(lo.at, end: lastEnd())
        }
        var hi: Expr? = nil
        var inclusive = false
        if isPunct("..<") || isPunct("...") {
            if tuple {
                throw ParseError(message: "a range's elements are integers, not tuples", at: varsAt)
            }
            inclusive = isPunct("...")
            let open = inclusive && endsRange()
            let at = here()
            _ = bump()
            // `for i in 1...`
            hi = open ? Expr.int(Int.max).placed(at, end: lastEnd()) : try rangeOperand()
        }
        // `for x: Int64 in [1, 2]`: the literals have the type, too.
        if let t = writtenElement(first.first) {
            if case .array = lo.kind, hi == nil {
                lo = Expr.cast(lo, "as", TypeRef.array(t).placed(t.at, end: t.end)).placed(lo.at, end: lo.end)
            } else if let h = hi, isNumber(lo), isNumber(h) {
                lo = Expr.cast(lo, "as", t).placed(lo.at, end: lo.end)
                hi = Expr.cast(h, "as", t).placed(h.at, end: h.end)
            }
        }
        var filter: Expr? = nil
        if eat("where") {
            filter = try exprNoTrailing()
        }
        var body = try loopBody()
        // `for x in r where c { ... }` runs the body only when `c` holds.
        if let c = filter {
            let skip = Stmt.ifStmt([.expr(Expr.unary("!", .paren(c)).placed(c.at, end: c.end))], [.continueStmt("")], nil)
            body.insert(skip.placed(c.at, end: c.end), at: 0)
        }
        var names: [String] = []
        for s in first {
            declaredNames(s, &names)
        }
        body = first + apart(body, names)
        if awaited {
            return try forAwait(start, tried, vars, tuple, lo, body, places)
        }
        var s = Stmt.forEach(vars, tuple, lo, body)
        if let h = hi {
            s = .forRange(vars[0], lo, h, inclusive, body)
        }
        s.at = start
        s.end = lastEnd()
        s.namesAt = places
        return s
    }

    // `T` in `for x: T in xs`, whose body starts with `s`.
    func writtenElement(_ s: Stmt?) -> TypeRef? {
        var value: Expr? = nil
        switch s?.kind {
        case .varDecl(_, _, _, let v):
            value = v
        case .guardStmt(let conds, _):
            if case .match(_, let v) = conds[0] {
                value = v
            }
        default:
            break
        }
        if let v = value, case .cast(_, _, let t) = v.kind {
            return t
        }
        return nil
    }

    func isNumber(_ e: Expr) -> Bool {
        switch e.kind {
        case .int, .bigInt, .float:
            return true
        default:
            return false
        }
    }

    // Whether the tuple pattern of a `for` loop here has more in it than
    // names, or a type after it.
    func nestedLoopPattern() -> Bool {
        var i = 1
        while !identAt(i).isEmpty || isPunctAt(i, "_") || isPunctAt(i, ",") {
            i += 1
        }
        return !isPunctAt(i, ")") || isPunctAt(i + 1, ":")
    }

    // `case P`, `var x`, `x: T` and nested patterns, after `for`: what the
    // body starts with to take the element, `name`, apart.
    mutating func loopPattern(_ name: String) throws -> Stmt {
        let place = here()
        let filters = eat("case")
        var bind = filters ? "" : "let"
        if !filters && (isPunct("let") || isPunct("var")) {
            bind = punctAt(0)
            _ = bump()
        }
        let p = try pattern(bind)
        var value = Expr.name(name).placed(place, end: lastEnd())
        if eat(":") {
            value = Expr.cast(value, "as", try typeRef()).placed(place, end: lastEnd())
        }
        if case .bind(let mutable, let n) = p.kind {
            var s = Stmt.varDecl(mutable, n, nil, value).placed(place, end: lastEnd())
            s.namesAt = [p.at]
            return s
        }
        let skip = Stmt.continueStmt("").placed(place, end: lastEnd())
        return Stmt.guardStmt([.match(p, value)], [skip]).placed(place, end: lastEnd())
    }

    // `(a, _, (b, c))` after `let`, with where its names are. The inner tuple
    // gets a hidden name here and a declaration of its own in `inner`, for
    // after this one.
    mutating func tupleNames(_ mutable: Bool, _ inner: inout [Stmt]) throws -> ([String], [Int]) {
        try expect("(", "to start tuple pattern")
        var places: [Int] = []
        var names: [String] = []
        while !isPunct(")") {
            let start = here()
            places.append(start)
            if eat("_") {
                names.append("_")
            } else if isPunct("(") {
                let name = "$tuple\(start)"
                let at = inner.count
                let end = token().end
                let (own, ownPlaces) = try tupleNames(mutable, &inner)
                let value = Expr.name(name).placed(start, end: end)
                var s = Stmt.tupleDecl(mutable, own, value).placed(start, end: lastEnd())
                s.namesAt = ownPlaces
                inner.insert(s, at: at)
                names.append(name)
            } else {
                names.append(try identName("a name in tuple pattern"))
            }
            if !eat(",") {
                break
            }
        }
        try expect(")", "to end tuple pattern")
        return (names, places)
    }

    // `for [try] await x in seq { body }` is
    // `{ var it = seq.makeAsyncIterator(); while let x = [try] await it.next() { body } }`
    // (with `try`, `while true { guard let x = try await it.next() else { break } ... }`).
    func forAwait(
        _ start: Int, _ tried: Bool, _ vars: [String], _ tuple: Bool, _ seq: Expr, _ body: [Stmt], _ places: [Int]
    ) throws -> Stmt {
        var vars = vars
        var body = body
        if tuple {
            // `for await (k, v) in g { ... }`: `let (k, v) = x` comes first.
            let element = Expr.name("$asyncElement").placed(seq.at, end: seq.end)
            var names = Stmt.tupleDecl(false, vars, element).placed(seq.at, end: seq.end)
            names.namesAt = places
            body.insert(names, at: 0)
            vars = ["$asyncElement"]
        }
        let it = "$asyncIterator"
        let make = Expr.call(.method(seq, "makeAsyncIterator"), []).placed(seq.at, end: seq.end)
        var value = Expr.awaitExpr(.call(.method(.name(it), "next"), [])).placed(seq.at, end: seq.end)
        if tried {
            value = .tryExpr("plain", value)
        }
        let name = vars[0] == "_" ? "$asyncElement" : vars[0]
        let cond = Cond.bind(false, name, value, places.first ?? noPlace)
        var loop: Stmt
        if tried {
            loop = .whileStmt([.expr(.bool(true))], [.guardStmt([cond], [.breakStmt("")])] + body)
        } else {
            loop = .whileStmt([cond], body)
        }
        return .block([Stmt.varDecl(true, it, nil, make).placed(seq.at, end: seq.end), loop.placed(start, end: noPlace)])
    }

    mutating func loopVar() throws -> String {
        if eat("_") {
            return "_"
        }
        if isIdent("try") {
            _ = bump()
            return "try"
        }
        return try identName("loop variable")
    }

    // At `@unknown default` or `@unknown case`.
    func atUnknownCase() -> Bool {
        return isIdent("@unknown") && (isPunctAt(1, "case") || isPunctAt(1, "default"))
    }

    mutating func switchStmt() throws -> Stmt {
        let start = here()
        try expect("switch")
        let subject = try exprNoTrailing()
        try expect("{", "after 'switch' subject")
        let saved = jumps
        jumps.inSwitch = true
        defer { jumps = saved }
        var cases: [SwitchCase] = []
        var allTests: [[(Int, Expr)]] = []
        while !isPunct("}") {
            let place = here()
            var patterns: [Pattern] = []
            var guardExpr: Expr? = nil
            var tests: [(Int, Expr)] = []
            // `@unknown default`: there are no cases to come that it could
            // warn about.
            let unknown = atUnknownCase()
            let mark = token().end
            if unknown {
                _ = bump()
            }
            if eat("default") {
                if !isPunct(":") && !isPunct("where") {
                    throw ParseError(message: "expected ':' after 'default'", at: lastPlace(), end: lastEnd())
                }
            } else if eat("case") {
                while true {
                    let start = here()
                    let first = token().end
                    let p = try pattern("")
                    patterns.append(p)
                    if unknown {
                        guard case .wildcard = p.kind else {
                            throw ParseError(
                                message: "'@unknown' is only supported for catch-all cases (\"case _\")", at: start, end: first)
                        }
                    }
                    // `where` is about the pattern before it.
                    if eat("where") {
                        let test = try expr()
                        if eat(",") {
                            tests.append((patterns.count, test))
                            continue
                        }
                        guardExpr = test
                        break
                    }
                    if !eat(",") {
                        break
                    }
                }
            } else {
                if atEnd() {
                    throw ParseError(message: "expected '}' at end of 'switch'")
                }
                throw ParseError(
                    message: "all statements inside a switch must be covered by a 'case' or 'default', found \(found())")
            }
            try expect(":", "after case pattern")
            let end = lastEnd()
            var stmts: [Stmt] = []
            while !isPunct("case") && !isPunct("default") && !isPunct("}") && !atEnd() && !atUnknownCase() {
                if !eat(";") {
                    stmts.append(try stmt())
                    stmts += after
                    after = []
                }
            }
            endsWith(stmts)
            if stmts.isEmpty {
                let label = patterns.isEmpty ? "default" : "case"
                throw ParseError(
                    message: "'\(label)' label in a 'switch' must have at least one executable statement", at: place,
                    end: end, notes: ["add 'break' to do nothing"])
            }
            if unknown && !isPunct("}") {
                throw ParseError(
                    message: "'@unknown' can only be applied to the last case in a switch", at: place, end: mark)
            }
            var names: [String] = []
            for p in patterns {
                boundNames(p, &names)
            }
            let own = apart(stmts, names)
            cases.append(SwitchCase(patterns: patterns, guardExpr: guardExpr, body: own, at: place, end: end))
            allTests.append(tests)
        }
        _ = bump()
        if cases.isEmpty {
            throw ParseError(
                message: "'switch' statement body must have at least one 'case' or 'default' block", at: start)
        }
        var rest = Fallthrough(tokens: toks, end: pos)
        cases = try rest.cases(cases)
        for c in cases where c.patterns.count > 1 {
            let before = boundKinds(c.patterns[0])
            for p in c.patterns[1...] {
                for (n, mutable) in boundKinds(p) where before.contains(where: { $0.0 == n && $0.1 != mutable }) {
                    let (this, that) = mutable ? ("var", "let") : ("let", "var")
                    throw ParseError(
                        message: "'\(this)' pattern binding must match previous '\(that)' pattern binding", at: p.at, end: p.end)
                }
            }
        }
        // `case .a(let x) where x > 1, .b(let x) where x > 5:` is two cases.
        if allTests.contains(where: { !$0.isEmpty }) {
            let whole = cases
            cases = []
            for (c, tests) in zip(whole, allTests) {
                var from = 0
                for (to, test) in tests {
                    cases.append(
                        SwitchCase(patterns: Array(c.patterns[from..<to]), guardExpr: test, body: c.body, at: c.at, end: c.end))
                    from = to
                }
                cases.append(
                    SwitchCase(
                        patterns: Array(c.patterns[from...]), guardExpr: c.guardExpr, body: c.body, at: c.at, end: c.end))
            }
        }
        return .switchStmt(subject, cases)
    }

    // A pattern; `bind` is "let" or "var" inside one, where bare names
    // introduce variables, and "" outside.
    mutating func pattern(_ bind: String) throws -> Pattern {
        let at = here()
        if isIdent("is") {
            _ = bump()
            let any = Pattern(kind: .wildcard).placed(at, end: at)
            return Pattern.cast(any, try typeRef()).placed(at, end: lastEnd())
        }
        var p = try patternInner(bind).placed(at, end: lastEnd())
        while isIdent("as") {
            _ = bump()
            p = Pattern.cast(p, try typeRef()).placed(at, end: lastEnd())
        }
        return p
    }

    mutating func patternInner(_ bind: String) throws -> Pattern {
        var p = try patternBase(bind)
        // `let x?` matches a non-nil optional.
        while (isPunct("?") || isPunct("??")) && !token().spaceBefore && optionalBase(p) {
            let double = isPunct("??")
            _ = bump()
            if double {
                p = Pattern.optionalSome(p).placed(p.at, end: lastEnd())
            }
            p = Pattern.optionalSome(p).placed(p.at, end: lastEnd())
        }
        return p
    }

    func optionalBase(_ p: Pattern) -> Bool {
        switch p.kind {
        case .wildcard, .bind, .enumCase, .optionalSome, .tuple, .expr, .cast:
            return true
        default:
            return false
        }
    }

    mutating func patternBase(_ bind: String) throws -> Pattern {
        let at = here()
        return try patternBaseInner(bind).placed(at, end: lastEnd())
    }

    mutating func patternBaseInner(_ bind: String) throws -> Pattern {
        if eat("_") {
            return .wildcard
        }
        if (isPunct("let") || isPunct("var")) && bind.isEmpty {
            let b = punctAt(0)
            _ = bump()
            return try pattern(b)
        }
        // `(p, q)`: a tuple pattern; `(p)` is just `p`.
        if isPunct("(") && parenPattern() {
            _ = bump()
            var elems: [Pattern] = []
            while !isPunct(")") {
                elems.append(try pattern(bind))
                if !eat(",") {
                    break
                }
            }
            try expect(")", "to end tuple pattern")
            return elems.count == 1 ? Pattern(kind: elems[0].kind) : .tuple(elems)
        }
        if eat(".") {
            let c = try identName("enum case name")
            let subs = try subpatterns(bind)
            return .enumCase("", c, subs.0, subs.1)
        }
        var n = identAt(0)
        // `Tree<Int>.leaf(let x)` is `.leaf(let x) as Tree<Int>`.
        if !n.isEmpty && n.first! >= "A" && n.first! <= "Z" && isPunctAt(1, "<"), let t = typeBeforeCase() {
            _ = bump()
            let at = here()
            let c = try identName("enum case name")
            let subs = try subpatterns(bind)
            return .cast(Pattern.enumCase("", c, subs.0, subs.1).placed(at, end: lastEnd()), t)
        }
        if !n.isEmpty && n.first! >= "A" && n.first! <= "Z" && isPunctAt(1, ".") && !identAt(2).isEmpty {
            _ = bump()
            _ = bump()
            // `Outer.Inner.case`
            while let first = identAt(0).first, first >= "A" && first <= "Z", isPunctAt(1, "."), !identAt(2).isEmpty {
                n += "." + identAt(0)
                _ = bump()
                _ = bump()
            }
            let c = try identName("enum case name")
            let subs = try subpatterns(bind)
            return .enumCase(plainType(n).0, c, subs.0, subs.1)
        }
        if !n.isEmpty && !bind.isEmpty {
            _ = bump()
            return .bind(bind == "var", n)
        }
        if isPunct("..<") || isPunct("...") {
            let inclusive = isPunct("...")
            let lo = noBound(here())
            _ = bump()
            return .range(lo, try binary(Prec.range + 1), inclusive)
        }
        let outer = inPattern
        inPattern = true
        defer { inPattern = outer }
        let lo = try binary(Prec.range + 1)
        if isPunct("...") && endsRange() {
            _ = bump()
            return .range(lo, noBound(lastEnd()), true)
        }
        if isPunct("..<") || isPunct("...") {
            let inclusive = isPunct("...")
            _ = bump()
            return .range(lo, try binary(Prec.range + 1), inclusive)
        }
        return .expr(lo)
    }

    // The generic type here, if a case of it follows.
    mutating func typeBeforeCase() -> TypeRef? {
        let start = pos
        if toks[pos + 1].spaceBefore {
            return nil
        }
        if let t = try? typeRef(), isPunct("."), !identAt(1).isEmpty {
            return t
        }
        pos = start
        return nil
    }

    // Whether the `(` here starts a tuple pattern rather than a
    // parenthesized expression: it holds a top-level comma, `_`, `let`
    // or `var`.
    func parenPattern() -> Bool {
        var depth = 0
        var k = 0
        while true {
            if case .eof = peek(k) {
                return false
            }
            let p = punctAt(k)
            if p == "(" || p == "[" || p == "{" {
                depth += 1
            } else if p == ")" || p == "]" || p == "}" {
                depth -= 1
                if depth == 0 {
                    // `()`
                    return k == 1
                }
            } else if depth == 1 && (p == "," || p == "_" || p == "let" || p == "var") {
                return true
            } else if depth <= 1 && p == ":" {
                return false
            }
            k += 1
        }
    }

    mutating func subpatterns(_ bind: String) throws -> ([String], [Pattern]) {
        var labels: [String] = []
        var subs: [Pattern] = []
        if !isPunct("(") || token().newlineBefore {
            return (labels, subs)
        }
        _ = bump()
        while !isPunct(")") {
            var label = ""
            if !(identAt(0) + keywordLabel(0)).isEmpty && isPunctAt(1, ":") {
                label = identAt(0).isEmpty ? keywordLabel(0) : identAt(0)
                _ = bump()
                _ = bump()
            }
            labels.append(label)
            subs.append(try pattern(bind))
            if !eat(",") {
                break
            }
        }
        try expect(")", "to end pattern")
        return (labels, subs)
    }

    // The pattern of a `catch`: a `{` after it starts the body.
    mutating func catchPattern() throws -> Pattern {
        let saved = noTrailing
        noTrailing = true
        defer { noTrailing = saved }
        return try pattern("")
    }

    // `catch A, B { ... }`: a clause for each pattern, with the same body.
    mutating func catchClause() throws -> [CatchClause] {
        let start = here()
        _ = bump()
        var heads = [try caught(start)]
        while eat(",") {
            heads.append(try caught(start))
        }
        let body = try block()
        for k in 0..<heads.count {
            heads[k].body = body
        }
        return heads
    }

    // The clause of one pattern, without its body.
    mutating func caught(_ start: Int) throws -> CatchClause {
        var ty: TypeRef? = nil
        var pat: Pattern? = nil
        if !isPunct("{") && !isPunct("where") {
            if isIdent("is") {
                _ = bump()
                ty = try typeRef()
            } else {
                var p = try catchPattern()
                switch p.kind {
                case .cast(let sub, let t):
                    ty = t
                    p = sub
                case .enumCase(let typeName, _, _, _) where !typeName.isEmpty:
                    // `catch let E.case(x)`
                    ty = TypeRef.name(typeName).placed(p.at, end: p.end)
                default:
                    break
                }
                pat = p
            }
        }
        var guardExpr: Expr? = nil
        if eat("where") {
            guardExpr = try exprNoTrailing()
        }
        return CatchClause(type: ty, pattern: pat, guardExpr: guardExpr, body: [], at: start)
    }
}

// The S-expression form that tests/selfhost.rs prints for the Rust AST.
func sexpr(_ e: Expr) -> String {
    switch e.kind {
    case .checked(_):
        return ""
    case .int(let v):
        return "(int \(v))"
    case .bigInt(let v):
        return "(int \(v))"
    case .float:
        return "(float)"
    case .str(let pieces):
        var out = "(str"
        for p in pieces {
            switch p {
            case .lit(let s):
                out += " (lit \(escaped(s)))"
            case .interp(let x):
                out += " " + sexpr(x)
            }
        }
        return out + ")"
    case .bool(let b):
        return "(bool \(b))"
    case .null:
        return "(nil)"
    case .selfRef:
        return "(self)"
    case .name(let n):
        return "(name \(n))"
    case .call(let callee, let args):
        var out = "(call "
        switch callee {
        case .name(let n):
            out += "(name \(n))"
        case .method(let recv, let m):
            out += "(method \(sexpr(recv)) \(m))"
        case .value(let f):
            out += "(value \(sexpr(f)))"
        case .implicit(let m):
            out += "(implicit \(m))"
        case .type(let ty):
            out += "(type \(typeSexpr(ty)))"
        }
        for a in args {
            out += " (\(a.label.isEmpty ? "_" : a.label) \(sexpr(a.value)))"
        }
        return out + ")"
    case .member(let base, let m):
        return "(member \(sexpr(base)) \(m))"
    case .field(let base, let i):
        return "(field \(sexpr(base)) \(i))"
    case .implicitMember(let m):
        return "(implicit \(m))"
    case .unary(let op, let x):
        return "(\(op) \(sexpr(x)))"
    case .inOut(let x):
        return "(& \(sexpr(x)))"
    case .consume(let x):
        return "(consume \(sexpr(x)))"
    case .binary(let op, let a, let b):
        return "(\(op) \(sexpr(a)) \(sexpr(b)))"
    case .coalesce(let a, let b):
        return "(?? \(sexpr(a)) \(sexpr(b)))"
    case .ternary(let c, let a, let b):
        return "(?: \(sexpr(c)) \(sexpr(a)) \(sexpr(b)))"
    case .tryExpr(let kind, let x):
        return "(try \(kind) \(sexpr(x)))"
    case .awaitExpr(let x), .asyncLet(let x):
        return "(await \(sexpr(x)))"
    case .force(let x):
        return "(force \(sexpr(x)))"
    case .bind(let x):
        return "(bind \(sexpr(x)))"
    case .optional(let x):
        return "(chain \(sexpr(x)))"
    case .subscriptExpr(let base, let i):
        return "(sub \(sexpr(base)) \(sexpr(i)))"
    case .subscriptDefault(let base, let i, let d):
        return "(sub \(sexpr(base)) \(sexpr(i)) (default \(sexpr(d))))"
    case .array(let elems):
        var out = "(array"
        for x in elems {
            out += " " + sexpr(x)
        }
        return out + ")"
    case .dict(let keys, let values):
        var out = "(dict"
        for i in 0..<keys.count {
            out += " (\(sexpr(keys[i])) \(sexpr(values[i])))"
        }
        return out + ")"
    case .paren(let x):
        return "(paren \(sexpr(x)))"
    case .tuple(let labels, let elems):
        var out = "(tuple"
        for i in 0..<elems.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(sexpr(elems[i])))"
        }
        return out + ")"
    case .cast(let x, let kind, let ty):
        return "(\(kind) \(sexpr(x)) \(typeSexpr(ty)))"
    case .typeExpr(let ty):
        return "(type \(typeSexpr(ty)))"
    case .closure(let c):
        var out = "(closure (params"
        for p in c.params {
            out += " (\(p.name) \(optionalType(p.type)))"
        }
        out += ")\(c.implicitParams ? " implicit" : "") \(optionalType(c.ret)) "
        return out + blockSexpr(c.body) + ")"
    }
}

func optionalType(_ t: TypeRef?) -> String {
    if let x = t {
        return typeSexpr(x)
    }
    return "_"
}

func optionalExpr(_ prefix: String, _ e: Expr?) -> String {
    if let x = e {
        return prefix + sexpr(x)
    }
    return ""
}

func blockSexpr(_ stmts: [Stmt]) -> String {
    var out = "(block"
    for s in stmts {
        out += " " + stmtSexpr(s)
    }
    return out + ")"
}

func condsSexpr(_ conds: [Cond]) -> String {
    var out = "(conds"
    for c in conds {
        switch c {
        case .expr(let e):
            out += " " + sexpr(e)
        case .bind(let mutable, let name, let e, _):
            out += " (\(mutable ? "var" : "let") \(name) \(sexpr(e)))"
        case .match(let p, let e):
            out += " (case \(patternSexpr(p)) \(sexpr(e)))"
        }
    }
    return out + ")"
}

// What stands for the missing bound of a one-sided range pattern.
func noBound(_ at: Int) -> Expr {
    return Expr(kind: .null, at: at, end: at)
}

func isNoBound(_ e: Expr) -> Bool {
    if case .null = e.kind {
        return e.at == e.end
    }
    return false
}

func patternSexpr(_ p: Pattern) -> String {
    switch p.kind {
    case .wildcard:
        return "_"
    case .bind(let mutable, let name):
        return "(bind \(mutable ? "var" : "let") \(name))"
    case .expr(let e):
        return "(expr \(sexpr(e)))"
    case .range(let lo, let hi, let inclusive):
        return "(range \(sexpr(lo)) \(sexpr(hi)) \(inclusive ? "closed" : "open"))"
    case .enumCase(let typeName, let name, let labels, let subs):
        var out = "(case \(typeName.isEmpty ? "_" : typeName) \(name)"
        for i in 0..<subs.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(patternSexpr(subs[i])))"
        }
        return out + ")"
    case .optionalSome(let sub):
        return "(some \(patternSexpr(sub)))"
    case .tuple(let elems):
        var out = "(tuple"
        for e in elems {
            out += " " + patternSexpr(e)
        }
        return out + ")"
    case .cast(let sub, let t):
        return "(as \(patternSexpr(sub)) \(typeSexpr(t)))"
    }
}

func stmtSexpr(_ s: Stmt) -> String {
    switch s.kind {
    case .varDecl(let mutable, let name, let ty, let initial):
        var value = "_"
        if let e = initial {
            value = sexpr(e)
        }
        return "(\(mutable ? "var" : "let") \(name) \(optionalType(ty)) \(value))"
    case .tupleDecl(let mutable, let names, let e):
        return "(\(mutable ? "var" : "let") (\(names.joined(separator: " "))) \(sexpr(e)))"
    case .assign(let target, let op, let value):
        return "(\(op) \(sexpr(target)) \(sexpr(value)))"
    case .expr(let e):
        return "(expr \(sexpr(e)))"
    case .ifStmt(let conds, let then, let els):
        var out = "(if \(condsSexpr(conds)) \(blockSexpr(then))"
        if let b = els {
            out += " " + blockSexpr(b)
        }
        return out + ")"
    case .guardStmt(let conds, let els):
        return "(guard \(condsSexpr(conds)) \(blockSexpr(els)))"
    case .switchStmt(let subject, let cases):
        var out = "(switch \(sexpr(subject))"
        for c in cases {
            out += " (case ("
            var first = true
            for p in c.patterns {
                out += (first ? "" : " ") + patternSexpr(p)
                first = false
            }
            out += ")" + optionalExpr(" (where) ", c.guardExpr) + " " + blockSexpr(c.body) + ")"
        }
        return out + ")"
    case .repeatWhile(let body, let cond):
        return "(repeat \(blockSexpr(body)) \(sexpr(cond)))"
    case .whileStmt(let conds, let body):
        return "(while \(condsSexpr(conds)) \(blockSexpr(body)))"
    case .forRange(let v, let lo, let hi, let inclusive, let body):
        return "(for-range \(v) \(sexpr(lo)) \(sexpr(hi)) \(inclusive ? "closed" : "open") \(blockSexpr(body)))"
    case .forEach(let vars, let tuple, let seq, let body):
        let names = vars.joined(separator: " ")
        return "(for \(tuple ? "(\(names))" : names) \(sexpr(seq)) \(blockSexpr(body)))"
    case .returnStmt(let e):
        return "(return\(optionalExpr(" ", e)))"
    case .breakStmt(let label):
        return label.isEmpty ? "(break)" : "(break \(label))"
    case .continueStmt(let label):
        return label.isEmpty ? "(continue)" : "(continue \(label))"
    case .block(let body):
        return "(do \(blockSexpr(body)))"
    case .deferStmt(let body):
        return "(defer \(blockSexpr(body)))"
    case .throwStmt(let e):
        return "(throw \(sexpr(e)))"
    case .doCatch(let body, let catches):
        var out = "(do \(blockSexpr(body))"
        for c in catches {
            var pat = "_"
            if let p = c.pattern {
                pat = patternSexpr(p)
            }
            out += " (catch \(optionalType(c.type)) \(pat)\(optionalExpr(" (where) ", c.guardExpr)) \(blockSexpr(c.body)))"
        }
        return out + ")"
    case .labeled(let label, let body):
        return "(label \(label) \(stmtSexpr(body)))"
    case .localFunc(let f):
        return funcSexpr(f)
    }
}

func funcSexpr(_ f: FuncDecl) -> String {
    var out = "(func \(f.name) (generics"
    for g in f.generics {
        out += " (\(g.name)"
        for c in g.constraints {
            out += " " + c
        }
        for r in g.assocReqs {
            switch r {
            case .conforms(let m, _, let ps):
                out += " (conforms \(m) \(ps.joined(separator: " ")))"
            case .same(let m, _, let ty):
                out += " (same \(m) \(typeSexpr(ty)))"
            case .inherits(let m, _, let ty):
                out += " (inherits \(m) \(typeSexpr(ty)))"
            }
        }
        out += ")"
    }
    out += ") (params"
    for p in f.params {
        var label = "_"
        if let l = p.label {
            label = l
        }
        out += " (\(label) \(p.name)\(p.isInout ? " inout" : "")"
        out += "\(p.convention.isEmpty ? "" : " " + p.convention) \(typeSexpr(p.type))\(optionalExpr(" ", p.defaultValue)))"
    }
    out += ")"
    if f.isAsync {
        out += " async"
    }
    if f.throwing {
        out += " (throws \(optionalType(f.throwsType)))"
    }
    return out + " \(optionalType(f.ret)) \(blockSexpr(f.body)))"
}

// A method: its kind and flags, then the function.
func methodSexpr(_ f: FuncDecl) -> String {
    var flags = ""
    if f.isMutating {
        flags += " mutating"
    }
    if f.isOverride {
        flags += " override"
    }
    if f.consuming {
        flags += " consuming"
    }
    return "(method \(f.kind)\(flags) \(funcSexpr(f)))"
}

func namesSexpr(_ label: String, _ names: [String]) -> String {
    var out = "(" + label
    for n in names {
        out += " " + n
    }
    return out + ")"
}

func bodySexpr(_ b: TypeBody) -> String {
    var out = "(fields"
    for f in b.fields {
        var value = "_"
        if let v = f.defaultValue {
            value = sexpr(v)
        }
        let own = f.ownership.isEmpty ? "" : " " + f.ownership
        out += " (\(f.mutable ? "var" : "let") \(f.name)\(own) \(optionalType(f.type)) \(value))"
    }
    out += ") (statics"
    for s in b.statics {
        out += " (\(s.mutable ? "var" : "let") \(s.name) \(optionalType(s.type)) \(sexpr(s.value)))"
    }
    out += ") (cases"
    for c in b.cases {
        out += " (\(c.name)\(c.indirect ? " indirect" : "")"
        for i in 0..<c.payload.count {
            out += " (\(c.labels[i].isEmpty ? "_" : c.labels[i]) \(typeSexpr(c.payload[i])))"
        }
        out += optionalExpr(" = ", c.raw) + ")"
    }
    out += ") (methods"
    for m in b.methods {
        out += " " + methodSexpr(m)
    }
    return out + ")"
}

func genericsSexpr(_ generics: [GenericParam]) -> String {
    var out = "(generics"
    for g in generics {
        out += " (\(g.name)"
        for c in g.constraints {
            out += " " + c
        }
        out += ")"
    }
    return out + ")"
}

func fileSexpr(_ f: File) -> String {
    var out = "(file \(namesSexpr("imports", f.imports)) (tests"
    for t in f.tests {
        out += " (\(t.name)\(t.waits ? " async" : ""))"
    }
    out += ")"
    for item in f.items {
        out += " " + itemSexpr(item)
    }
    return out + ")"
}

func itemSexpr(_ item: Item) -> String {
    switch item {
    case .function(let f):
        if let c = f.externC {
            return "(extern \(c) \(funcSexpr(f)))"
        }
        return funcSexpr(f)
    case .typeDecl(let d):
        return typeDeclSexpr(d)
    case .extensionDecl(let d):
        return typeDeclSexpr(d)
    case .enumDecl(let d):
        return enumSexpr(d)
    case .protocolDecl(let p):
        return protocolSexpr(p)
    case .typeAlias(let name, let ty, _):
        return "(typealias \(name) \(typeSexpr(ty)))"
    case .statement(let s):
        return stmtSexpr(s)
    }
}

func typeDeclSexpr(_ d: TypeDecl) -> String {
    var sup = "_"
    if let s = d.superclass {
        sup = s
    }
    return "(\(d.kind) \(d.name) \(genericsSexpr(d.generics)) \(sup) \(namesSexpr("conforms", d.conforms))"
        + "\(d.noncopyable ? " noncopyable" : "") \(bodySexpr(d.body)))"
}

func enumSexpr(_ d: EnumDecl) -> String {
    return "(enum \(d.name) \(genericsSexpr(d.generics)) \(optionalType(d.rawType)) "
        + "\(namesSexpr("conforms", d.conforms)) \(bodySexpr(d.body)))"
}

func protocolSexpr(_ p: ProtocolDecl) -> String {
    var out = "(protocol \(p.name) \(namesSexpr("parents", p.parents)) (assoc"
    for a in p.assoc {
        out += " " + namesSexpr(a.name, a.constraints)
        if let t = a.standard {
            out += " (default \(typeSexpr(t)))"
        }
    }
    out += ") (primary"
    for n in p.primary {
        out += " " + n
    }
    out += ") (where"
    for r in p.wheres {
        out += " (\(r.subject)"
        for q in r.protocols {
            out += " " + q
        }
        if let t = r.same {
            out += " == " + typeSexpr(t)
        }
        if let t = r.base {
            out += " inherits " + typeSexpr(t)
        }
        out += ")"
    }
    out += ") (props"
    for r in p.props {
        out += " (\(r.name) \(typeSexpr(r.type))\(r.settable ? " set" : "")\(r.isStatic ? " static" : ""))"
    }
    out += ") (funcs"
    for f in p.funcs {
        out += " " + methodSexpr(f)
    }
    return out + "))"
}

func typeSexpr(_ t: TypeRef) -> String {
    switch t.kind {
    case .name(let n):
        return n
    case .optional(let x):
        return "(\(t.isForced ? "iuo" : "opt") \(typeSexpr(x)))"
    case .tuple(let labels, let elems):
        var out = "(tuple"
        for i in 0..<elems.count {
            out += " (\(labels[i].isEmpty ? "_" : labels[i]) \(typeSexpr(elems[i])))"
        }
        return out + ")"
    case .array(let x):
        return "(array \(typeSexpr(x)))"
    case .dict(let k, let v):
        return "(dict \(typeSexpr(k)) \(typeSexpr(v)))"
    case .function(let params, let ret, let effects):
        var out = "(func" + (effects.isEmpty ? "" : " " + effects)
        for p in params {
            out += " " + typeSexpr(p)
        }
        return out + " -> \(typeSexpr(ret)))"
    case .generic(let n, let args):
        var out = "(generic \(n)"
        for a in args {
            out += " " + typeSexpr(a)
        }
        return out + ")"
    case .member(let t, let m):
        return "(member \(typeSexpr(t)) \(m))"
    case .opaque(let ps):
        return "(some \(ps.joined(separator: " ")))"
    case .existential(let ps):
        return "(any \(ps.joined(separator: " ")))"
    }
}

// Where the names of the functions marked `@unsafe` are (`init` itself, for
// an initializer).
func unsafeFunctions(_ tokens: [Token]) -> [Int] {
    var out: [Int] = []
    for i in 0..<tokens.count where identText(tokens[i]) == "@unsafe" {
        var k = i + 1
        while k + 1 < tokens.count {
            let w = word(tokens[k])
            if w == "func" || w == "init" {
                out.append(tokens[w == "func" ? k + 1 : k].at)
                break
            }
            if ["{", "}", "var", "let", "struct", "enum"].contains(w) {
                break
            }
            k += 1
        }
    }
    return out
}

// The names a pattern binds, and whether with `var`.
func boundKinds(_ p: Pattern) -> [(String, Bool)] {
    switch p.kind {
    case .bind(let mutable, let n):
        return [(n, mutable)]
    case .enumCase(_, _, _, let subs), .tuple(let subs):
        var out: [(String, Bool)] = []
        for s in subs {
            out += boundKinds(s)
        }
        return out
    case .optionalSome(let sub), .cast(let sub, _):
        return boundKinds(sub)
    default:
        return []
    }
}
