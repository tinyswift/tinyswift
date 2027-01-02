// The library's part of the ported type checker (checker.swift): the
// declarations the compiler writes in Swift (`tinyswift library-source`
// prints them), and the calls and members that stand for calls of them,
// as in src/sema.rs, src/sema/stdlib.rs and src/sema/concurrency.rs. The
// checker trusts the library's function bodies and only uses its
// signatures.

// How the values of a type are laid out in memory, in bytes. `stride` is
// from one element of an array to the next.
struct RawLayout {
    let size: Int
    let stride: Int
    let alignment: Int
    let scalar: Bool
}

// The declarations of the sections that were needed.
final class ParsedSections {
    var items: [String: [Item]] = [:]
}

struct Library {
    // The sources of the declarations of each section.
    var parts: [String: String] = [:]
    // The part of the runtime that is written in tinyIR.
    var runtime = ""
    // The rest of it, for programs with tasks on one thread or on several.
    var runtimeOne = ""
    var runtimeParallel = ""
    // The top-level declarations, whichever modules a program imports:
    // whether each is a function.
    var names: [String: Bool] = [:]
    let parsed = ParsedSections()
    // What its conditions see.
    var conditions = Conditions()

    // The declarations of a section. (A program needs few of them.)
    func items(_ name: String) throws -> [Item] {
        if let items = parsed.items[name] {
            return items
        }
        guard let source = parts[name] else {
            return []
        }
        let operators = ["arithmetic", "decimals", "simd", "int128"].contains(name)
        let items = try parseItems(source, operators: operators, conditions)
        parsed.items[name] = items
        return items
    }
}

// (`operators` if it declares `prefix` ones.)
func parseItems(_ text: String, operators: Bool = false, _ conditions: Conditions = Conditions()) throws -> [Item] {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false, library: true)
    if operators {
        lexer.operators = DeclaredOperators(chars)
    }
    var tokens = try lexer.run()
    if operators {
        tokens = try resolveOperators([tokens]).0[0]
    }
    var parser = Parser(toks: try parserTokens(tokens, conditions), pos: 0)
    return try parser.file().items
}

// Reads what `tinyswift library-source` prints: sections that start with
// a line `// === <name> ===`.
func parseLibrary(_ text: String) throws -> Library {
    var library = Library()
    var name = ""
    var lines: [String] = []
    for line in text.split(separator: "\n") + ["// === end ==="] {
        if !line.hasPrefix("// === ") {
            lines.append(String(line))
            continue
        }
        let source = lines.joined(separator: "\n")
        if name == "runtime" {
            library.runtime = source
        } else if name == "runtimeOne" {
            library.runtimeOne = source
        } else if name == "runtimeParallel" {
            library.runtimeParallel = source
        } else if name == "names" {
            for line in lines {
                let parts = line.split(separator: " ")
                library.names[String(parts[0])] = parts[1] == "true"
            }
        } else if !name.isEmpty {
            library.parts[name] = source
        }
        name = String(line.split(separator: " ")[2])
        lines = []
    }
    return library
}

// The name of a type or function declaration.
func itemName(_ item: Item) -> String {
    switch item {
    case .function(let f):
        return f.name
    case .typeDecl(let d):
        return d.name
    case .enumDecl(let d):
        return d.name
    default:
        return ""
    }
}

// Spans may not outlive the value they view, so functions do not return
// them and types do not store them.
func checkSpans(_ items: [Item]) throws {
    // The program's own types may have these names.
    var own: [String] = []
    for item in items {
        own.append(itemName(item))
    }
    for item in items {
        switch item {
        case .function(let f):
            try checkSpanResult(f, own)
        case .typeDecl(let d):
            for f in d.body.fields {
                if let t = f.type, spanName(t, own) != nil {
                    let kind = d.kind == "struct" ? "struct" : "class"
                    throw CheckError(
                        message:
                        "stored property '\(f.name)' of 'Escapable'-conforming \(kind) '\(d.name)' has non-Escapable type '\(typeText(t))'", at: t.at, end: t.end
                    )
                }
            }
            for m in d.body.methods {
                try checkSpanResult(m, own)
            }
        default:
            break
        }
    }
}

// The name of the span type that `t` is.
func spanName(_ t: TypeRef, _ own: [String]) -> String? {
    switch t.kind {
    case .generic(let n, _):
        return (n == "Span" || n == "MutableSpan") && !own.contains(n) ? n : nil
    case .name(let n):
        return (n == "RawSpan" || n == "MutableRawSpan") && !own.contains(n) ? n : nil
    default:
        return nil
    }
}

func checkSpanResult(_ f: FuncDecl, _ own: [String]) throws {
    if let t = f.ret, let n = spanName(t, own) {
        throw CheckError(
            message: "a function cannot return a '\(n)': a span may not outlive the value it views", at: t.at, end: t.end)
    }
}

// How `t` is written: `Span<Int>`.
func typeText(_ t: TypeRef) -> String {
    switch t.kind {
    case .name(let n):
        return n
    case .generic(let n, let args):
        var parts: [String] = []
        for a in args {
            parts.append(typeText(a))
        }
        return "\(n)<\(parts.joined(separator: ", "))>"
    case .array(let e):
        return "[\(typeText(e))]"
    case .member(let e, let m):
        return "\(typeText(e)).\(m)"
    case .dict(let k, let v):
        return "[\(typeText(k)): \(typeText(v))]"
    case .optional(let e):
        return typeText(e) + "?"
    default:
        return "Span"
    }
}

// The type `T` of the expression `T.self`.
func typeSelf(_ e: Expr) -> TypeRef? {
    switch e.kind {
    case .optional(let x):
        // `Int?.self` reads like a member of an optional value.
        return typeSelf(x)
    case .member(let base, "self"):
        return namedTypeOf(base)
    default:
        return nil
    }
}

// The type that `e` names, which may have a `?` or be a dictionary's.
func namedTypeOf(_ e: Expr) -> TypeRef? {
    var t: TypeRef? = nil
    switch e.kind {
    case .array(let elems):
        if let first = elems.first, let x = namedTypeOf(first) {
            t = .array(x)
        }
    case .dict(let ks, let vs):
        if !ks.isEmpty, let k = namedTypeOf(ks[0]), let v = namedTypeOf(vs[0]) {
            t = .dict(k, v)
        }
    case .tuple(let labels, let elems):
        var ts: [TypeRef] = []
        for x in elems {
            guard let m = namedTypeOf(x) else {
                return nil
            }
            ts.append(m)
        }
        t = .tuple(labels, ts)
    case .paren(let x):
        return namedTypeOf(x)
    case .bind(let x):
        if let m = namedTypeOf(x) {
            t = .optional(m)
        }
    default:
        t = typeRefOf(e)
    }
    return t?.placed(e.at, end: e.end)
}

func typeRefOf(_ e: Expr) -> TypeRef? {
    switch e.kind {
    case .name(let n):
        return TypeRef.name(n).placed(e.at, end: e.end)
    case .typeExpr(let t):
        return t
    case .member(let base, let m):
        guard let t = typeRefOf(base) else {
            return nil
        }
        if case .name(let n) = t.kind {
            return .name(n + "." + m)
        }
        return genericName(t) == nil ? nil : TypeRef(kind: .member(t, m))
    case .array(let elems):
        if elems.count == 1, let t = typeRefOf(elems[0]) {
            return .array(t)
        }
        return nil
    case .tuple(let labels, let elems):
        var parts: [TypeRef] = []
        for x in elems {
            guard let t = typeRefOf(x) else {
                return nil
            }
            parts.append(t)
        }
        return .tuple(labels, parts)
    default:
        return nil
    }
}

func isVoidRef(_ t: TypeRef) -> Bool {
    switch t.kind {
    case .name(let n):
        return n == "Void"
    case .tuple(_, let ts):
        return ts.isEmpty
    default:
        return false
    }
}

// Whether `e` is `&x`.
func isInoutExpr(_ e: Expr) -> Bool {
    if case .inOut = e.kind {
        return true
    }
    return false
}

func isClosure(_ e: Expr) -> Bool {
    if case .closure = e.kind {
        return true
    }
    return false
}

// `args`, all without labels.
func withoutLabels(_ args: [Arg]) -> [Arg] {
    var out: [Arg] = []
    for a in args {
        out.append(unlabeled(a.value))
    }
    return out
}

// The library functions for methods of a string: those that take the
// string first and keep the other arguments' labels.
func stringMethod(_ name: String, _ labels: String, _ foundation: Bool) -> String? {
    switch (name, labels) {
    case ("dropFirst", ""):
        return "__tsStrDropFirst"
    case ("dropLast", ""):
        return "__tsStrDropLast"
    case ("starts", "with"):
        return "__tsStrStarts"
    case ("index", "after"):
        return "__tsStrIndexAfter"
    case ("index", "before"):
        return "__tsStrIndexBefore"
    case ("index", ",offsetBy"):
        return "__tsStrIndexOffset"
    case ("index", ",offsetBy,limitedBy"):
        return "__tsStrIndexOffsetLimited"
    case ("distance", "from,to"):
        return "__tsStrDistance"
    case ("firstIndex", "of"):
        return "__tsStrFirstIndexOf"
    case ("firstIndex", "where"):
        return "__tsStrFirstIndexWhere"
    case ("lastIndex", "of"):
        return "__tsStrLastIndexOf"
    case ("prefix", "upTo"):
        return "__tsStrPrefixUpTo"
    case ("prefix", "through"):
        return "__tsStrPrefixThrough"
    case ("suffix", "from"):
        return "__tsStrSuffixFrom"
    case ("replacing", ",with"):
        return "__tsStrReplacing"
    case ("trimmingCharacters", "in"):
        return foundation ? "__tsStrTrimming" : nil
    case ("replacingOccurrences", "of,with"):
        return foundation ? "__tsStrReplacingOccurrences" : nil
    case ("components", "separatedBy"):
        return foundation ? "__tsStrComponents" : nil
    default:
        return nil
    }
}

// The library functions for methods of an array that have no built-in
// version.
func arrayLibraryMethod(_ name: String, _ labels: String, _ count: Int) -> String? {
    switch (name, labels, count) {
    case ("randomElement", "", 0):
        return "__tsRandomElement"
    case ("shuffled", "", 0):
        return "__tsShuffled"
    case ("flatMap", "", 1):
        return "__tsFlatMap"
    case ("lastIndex", "of", 1):
        return "__tsLastIndexOf"
    case ("lastIndex", "where", 1), ("lastIndex", "", 1):
        return "__tsLastIndexWhere"
    case ("last", "where", 1), ("last", "", 1):
        return "__tsLastWhere"
    case ("min", "by", 1), ("min", "", 1):
        return "__tsMinBy"
    case ("max", "by", 1), ("max", "", 1):
        return "__tsMaxBy"
    default:
        return nil
    }
}

// Whether `items` extend or refine one of the protocols `names`.
func extends(_ items: [Item], oneOf names: [String]) -> Bool {
    return items.contains { item in
        switch item {
        case .extensionDecl(let d):
            return names.contains(d.name)
        case .protocolDecl(let d):
            return d.parents.contains { names.contains($0) }
        default:
            return false
        }
    }
}

// Whether a type in `items` conforms to one of the protocols `names`, or an
// extension or another protocol is about one.
func conforms(_ items: [Item], toOneOf names: [String]) -> Bool {
    return items.contains { item in
        switch item {
        case .typeDecl(let d):
            return d.conforms.contains { names.contains($0) }
        case .enumDecl(let d):
            return d.conforms.contains { names.contains($0) }
        case .extensionDecl(let d):
            return names.contains(d.name) || d.conforms.contains { names.contains($0) }
        case .protocolDecl(let d):
            return d.parents.contains { names.contains($0) }
        default:
            return false
        }
    }
}

// The library's versions of the array methods whose closure may throw.
func rethrowingArrayMethod(_ name: String, _ labels: String) -> String? {
    switch (name, labels) {
    case ("map", ""):
        return "__tsMap"
    case ("compactMap", ""):
        return "__tsCompactMap"
    case ("filter", ""):
        return "__tsFilter"
    case ("forEach", ""):
        return "__tsForEach"
    case ("allSatisfy", ""):
        return "__tsAllSatisfy"
    case ("contains", "where"), ("contains", ""):
        return "__tsContainsWhere"
    case ("first", "where"), ("first", ""):
        return "__tsFirstWhere"
    case ("reduce", ","):
        return "__tsReduce"
    case ("removeAll", "where"), ("removeAll", ""):
        return "__tsRemoveAllWhere"
    case ("sort", "by"), ("sort", ""):
        return "__tsSortBy"
    case ("sorted", "by"), ("sorted", ""):
        return "__tsSortedBy"
    default:
        return nil
    }
}

// The methods of `AsyncSequence` (`async_sequences.swift`).
let pipeMethods = [
    "map", "compactMap", "flatMap", "filter", "prefix", "dropFirst", "drop", "first", "contains", "allSatisfy", "reduce",
    "min", "max",
]

extension Checker {
    // `x` in `{ c in c.resume(returning: x) }`.
    func resumedWith(_ c: Closure) -> Expr? {
        guard c.body.count == 1 else {
            return nil
        }
        var body = Expr.null
        switch c.body[0].kind {
        case .expr(let e), .returnStmt(.some(let e)):
            body = e
        default:
            return nil
        }
        guard case .call(.method(let recv, "resume"), let args) = body.kind, case .name(let n) = recv.kind,
            n == (c.params.first?.name ?? "$0"), args.count == 1, args[0].label == "returning", plainExpr(args[0].value)
        else {
            return nil
        }
        return args[0].value
    }

    // The type of `x` in `{ c in read { c.resume(returning: x) } }`, where
    // `read` says what its closure takes.
    func resumedInside(_ c: Closure) -> Ty? {
        guard c.body.count == 1 else {
            return nil
        }
        switch c.body[0].kind {
        case .expr(let e), .returnStmt(.some(let e)):
            var trial = self
            trial.resumedName = c.params.first?.name ?? "$0"
            _ = try? trial.expr(e, nil)
            return trial.resumedType
        default:
            return nil
        }
    }

    // Notes the type of `x` in `c.resume(returning: x)`, or of the value in
    // the result `x` in `c.resume(with: x)`, for the continuation `c` whose
    // type is being looked for. Whether `e` is such a call.
    mutating func noteResumed(_ e: Expr) -> Bool {
        guard case .call(.method(let recv, "resume"), let args) = e.kind, case .name(let n) = recv.kind, n == resumedName,
            args.count == 1
        else {
            return false
        }
        // (Without `c`, in case the value has another one.)
        resumedName = ""
        let t = try? expr(args[0].value, nil)
        resumedName = n
        if args[0].label == "returning" {
            resumedType = t
        } else if args[0].label == "with", let result = t, case .named(let r) = result {
            resumedType = typeMembers[r]?.params["Success"]
        }
        if let found = resumedType, hasUnknown(found) {
            resumedType = nil
        }
        return true
    }

    // Whether the program has `async_sequences.swift`.
    var hasPipes: Bool {
        return libraryFuncs["__tsAsyncPipe"] != nil || libraryGenerics["__tsAsyncPipe"] != nil
    }

    // Whether type `n` (or what it is an instance of) is the library's.
    func isLibraryType(_ n: String) -> Bool {
        return libraryTypes[genericBase(n)] != nil
    }

    // `Set` for `Set<Int>`.
    func genericBase(_ n: String) -> String {
        // (`List<Int>.Node` is an instance of `List.Node`.)
        var base = ""
        var depth = 0
        var last: Character = " "
        for c in n {
            if c == "<" {
                depth += 1
            } else if c == ">" && last != "-" {
                depth -= 1
            } else if depth == 0 {
                base.append(c)
            }
            last = c
        }
        return base
    }

    // Whether `t` is an instance of the library's generic type `n` (or
    // the plain type `n`).
    func isInstance(_ t: Ty, _ n: String) -> Bool {
        if case .named(let s) = t {
            return genericBase(s) == n && isLibraryType(s)
        }
        return false
    }

    // The library's types and protocols for a program, without what the
    // program declares itself. The functions are kept until they are used.
    mutating func libraryItems(_ source: File) throws -> [Item] {
        shownByProgram = showsValues(source.items)
        var own: [String: Bool] = [:]
        for item in source.items {
            own[itemName(item)] = true
            if case .protocolDecl(let p) = item {
                own[p.name] = true
            }
        }
        // (Its global variables are joined with those of the library, and
        // checked as its own.)
        let ownGlobals = own[globalsEnum] != nil
        own[globalsEnum] = nil
        var names = ["prelude", "members", "literals"]
        if keepBodies {
            names.append("lowering")
        }
        if foundation {
            names += ["foundation", "foundationText", "format", "foundationData"]
        }
        // (Not next to types of the program with one of the names.)
        let ownsDates = dateNames.contains { own[$0] != nil }
        let decimals = foundation && source.decimals && !ownsDates && !decimalNames.contains { own[$0] != nil }
        if decimals || (foundation && source.dates && !ownsDates) {
            names.append("dates")
        }
        if decimals {
            names.append("decimals")
        }
        let urls = foundation && source.urls && !urlNames.contains { own[$0] != nil }
        if urls {
            names.append("urls")
        }
        addsCoding = usesCodable(source, own)
        if addsCoding {
            names += foundation ? ["json", "foundationJSON"] : ["json"]
            if decimals {
                names.append("decimalsJSON")
            }
            if urls {
                names.append("urlsJSON")
            }
        }
        if source.collections && own["Collection"] == nil && own["Sequence"] == nil {
            names.append("collections")
            if source.moreCollections {
                names.append("moreCollections")
            }
            if source.buffers {
                names.append("buffers")
            }
            if foundation {
                names.append("dataCollection")
                if source.buffers {
                    names.append("dataBuffers")
                }
            }
        }
        let numbers = extends(source.items, oneOf: integerProtocols)
            && !numberProtocols.contains(where: { own[$0] != nil })
        let strides = numbers || (own["Strideable"] == nil && conforms(source.items, toOneOf: ["Strideable"]))
        let simple = ["AdditiveArithmetic", "Numeric", "SignedNumeric"]
        let vectors = source.extras.contains("simd")
        if decimals || strides || vectors || conforms(source.items, toOneOf: simple) {
            names.append("arithmetic")
        }
        if strides {
            names.append("strideable")
        }
        if numbers {
            names.append("numberProtocols")
        }
        if source.more {
            names.append("more")
        }
        if source.regex && !regexNames.contains(where: { own[$0] != nil }) {
            names.append("regex")
            if source.imports.contains("RegexBuilder") {
                names.append("regex_builder")
            }
        }
        if source.mirrors && own["Mirror"] == nil && own["CustomReflectable"] == nil {
            names.append("mirror")
        }
        if source.keyPaths && !keyPathNames.contains(where: { own[$0] != nil }) {
            names.append("keyPaths")
            if foundation {
                names.append("comparators")
            }
        }
        for x in libraryExtras where source.extras.contains(x.section) && (foundation || !x.foundation) {
            // (Only methods and labels of the views have names that a program
            // can use.)
            if x.section == "stringViews" || !x.names.contains(where: { own[$0] != nil }) {
                names.append(x.section)
            }
        }
        if urls && names.contains("files") {
            names.append("filesURLs")
        }
        if source.imports.contains("_Volatile") {
            names.append("volatile")
        }
        let threads = foundation && source.threads
        if threads || (source.dispatch && (foundation || source.imports.contains("Dispatch"))) {
            names.append("dispatch")
        }
        if threads {
            names.append("threads")
        }
        if source.imports.contains("Synchronization") {
            names.append("synchronization")
        }
        if !userTask {
            names.append("concurrency")
            if source.taskLocals {
                names.append("taskLocals")
            }
            if source.asyncSequences {
                names.append("asyncSequences")
            }
        }
        var items: [Item] = []
        for n in names {
            items += try library.items(n)
        }
        var types: [Item] = []
        // Protocols the program declares, and those that refine them.
        var replaced: [String: Bool] = [:]
        for item in items {
            switch item {
            case .protocolDecl(let p):
                if own[p.name] != nil || p.parents.contains(where: { replaced[$0] != nil }) {
                    replaced[p.name] = true
                    continue
                }
                givenProtocols[p.name] = true
            case .extensionDecl(let e):
                if replaced[e.name] != nil
                    || (!e.conforms.isEmpty && e.conforms.allSatisfy { replaced[$0] != nil })
                {
                    continue
                }
            default:
                break
            }
            let name = itemName(item)
            if let first = name.split(separator: ".").first, own[String(first)] != nil {
                continue
            }
            if case .function(let f) = item {
                libraryFuncs[name, default: []].append(f)
                if name.hasPrefix("__") && !name.hasPrefix("__ts") {
                    memberFuncs[name, default: []].append(f)
                }
                continue
            }
            if !name.isEmpty && !(name == globalsEnum && ownGlobals) {
                libraryTypes[name] = true
            }
            types.append(item)
        }
        return types
    }

    // The library's function for a member of a built-in type (see
    // src/sema/library_members.rs): `xs.prefix(2)` on an array is a call of
    // `__Array_prefix(xs, 2)`, `xs.indices` one of `__Array_get_indices(xs)`
    // and `Dictionary(grouping: xs, by: f)` one of
    // `__Dictionary_init(grouping: xs, by: f)`. Gives its name, the
    // arguments with the label of a closure after the call, and whether it
    // changes its first argument. It has `skip` parameters before `args`.
    func libraryFunction(
        _ type: String, _ member: String, _ args: [Arg], _ skip: Int
    ) -> (name: String, args: [Arg], changes: Bool)? {
        if type.isEmpty {
            return nil
        }
        let name = "__\(type)_\(member)"
        guard let all = memberFuncs[name] else {
            return nil
        }
        for f in all {
            var given: [Arg] = []
            var fits = true
            for p in f.params.dropFirst(skip) where fits {
                let label = p.label ?? ""
                var takes = false
                if given.count < args.count {
                    let a = args[given.count]
                    if case .closure = a.value.kind {
                        if case .function = p.type.kind {
                            takes = a.label.isEmpty || a.label == label
                        }
                    } else {
                        takes = a.label == label
                    }
                }
                if takes {
                    given.append(Arg(label: label, value: args[given.count].value))
                } else if p.defaultValue == nil {
                    fits = false
                }
            }
            if fits && given.count == args.count {
                return (name, given, f.params.first?.isInout ?? false)
            }
        }
        return nil
    }

    // The library function for an initializer of the type called `type`.
    func libraryInit(_ type: String, _ args: [Arg]) -> (String, [Arg])? {
        guard let f = libraryFunction(type, "init", args, 0) else {
            return nil
        }
        return (f.name, f.args)
    }

    // The function for an initializer that depends on what it is given:
    // `Int(exactly: x)` with a fraction is `__Int_init_exact`, which takes
    // a `Double`, and `Int(bitPattern: p)` with a pointer none of these.
    mutating func numberInit(_ made: (String, [Arg])?) -> (String, [Arg])? {
        if let m = made, m.0 == "__String_init", m.1.count == 1, m.1[0].label.isEmpty {
            // Those of views of a string that need not be text, which may
            // give nil.
            if let t = try? expr(m.1[0].value, nil), same(t, .named("__UTF8Part")) || same(t, .named("__UTF16View")) {
                return made
            }
            return nil
        }
        guard let m = made, m.1.count == 1, ["exactly", "bitPattern"].contains(m.1[0].label),
            let t = try? expr(m.1[0].value, nil)
        else {
            return made
        }
        if m.1[0].label == "bitPattern" {
            return isNumeric(t) ? made : nil
        }
        if !isNumeric(t) || isInteger(t) {
            return made
        }
        return (m.0 + "_exact", [unlabeled(.call(.name("Double"), [unlabeled(m.1[0].value)]))])
    }

    // What the library's functions for the members of `t` start with: its
    // own, then those of all integer types.
    func libraryPrefixes(_ t: Ty) -> [String] {
        switch t {
        case .string:
            return ["String"]
        case .character:
            return ["Character"]
        case .array:
            return ["Array"]
        case .dict:
            return ["Dictionary"]
        case .optional:
            return ["Optional"]
        case .pointer(let to, let mutable):
            var raw = ""
            if case .void = to {
                raw = "Raw"
            }
            return (mutable ? ["UnsafeMutable\(raw)Pointer"] : []) + ["Unsafe\(raw)Pointer"]
        default:
            return isInteger(t) ? [display(t), "Integer"] : isNumeric(t) ? [display(t)] : []
        }
    }

    // The library function for the member `name` of `t`.
    func libraryFunctionOn(_ t: Ty, _ name: String, _ args: [Arg]) -> (name: String, args: [Arg], changes: Bool)? {
        for p in libraryPrefixes(t) {
            if let f = libraryFunction(p, name, args, 1) {
                return f
            }
        }
        return nil
    }

    // Whether `base[index]` is an array and a range that is a value.
    mutating func isRangeOfArray(_ base: Expr, _ index: Expr) -> Bool {
        switch index.kind {
        case .paren(let inner):
            return isRangeOfArray(base, inner)
        case .name, .member:
            break
        case .call(let callee, _):
            if case .name(let n) = callee, n.hasPrefix("__tsSliceIndex") {
                return false
            }
        default:
            return false
        }
        guard plainExpr(base), let t = try? expr(index, nil), conforms(t, "RangeExpression") else {
            return false
        }
        guard let whole = try? expr(base, nil) else {
            return false
        }
        return arrayElem(whole) != nil
    }

    // `a[i..<j] = xs` on an array as a call of the library, or nil; and
    // `a[r] = xs`, where `r` is a range.
    mutating func sliceAssignment(_ target: Expr, _ value: Expr) -> Expr? {
        if case .subscriptExpr(let base, let index) = target.kind, isRangeOfArray(base, index) {
            let args = [unlabeled(index), Arg(label: "with", value: value)]
            return Expr.call(.method(base, "replaceSubrange"), args).placed(like: target)
        }
        guard case .subscriptExpr(let base, let index) = target.kind, case .call(.name(let marker), let bounds) = index.kind,
            marker.hasPrefix("__tsSliceIndex"), let t = try? expr(base, nil), arrayElem(t) != nil
        else {
            return nil
        }
        var from = Expr.int(0)
        var end: Expr? = nil
        for b in bounds {
            switch b.label {
            case "from":
                from = b.value
            case "upTo":
                end = b.value
            default:
                end = Expr.binary("+", b.value, .int(1))
            }
        }
        var args = [Expr.inOut(base), from]
        if let end {
            args.append(end)
        }
        args.append(value)
        let name = end == nil ? "__tsReplaceFrom" : "__tsReplace"
        return Expr.call(.name(name), args.map { unlabeled($0) }).placed(like: target)
    }

    // What a range with literals as its bounds, like `0..<5`, is where it is
    // to give `element`s: they can be of any type of number.
    mutating func rangeOf(_ element: Ty?, _ e: Expr) throws -> Ty? {
        guard let t = element, isLiteralRange(e), isInteger(t) else {
            return nil
        }
        return try genericType(rangeType(e), [t])
    }

    // Where an array of type `t` takes the elements of `e`: an array of
    // them, if `e` is another kind of sequence.
    mutating func arrayOfSequence(_ t: Ty, _ e: Expr) -> Expr? {
        if arrayElem(t) == nil {
            return nil
        }
        if case .array = e.kind {
            return nil
        }
        if let range = try? rangeOf(arrayElem(t), e), (try? expr(e, range)) != nil {
            return Expr.call(.name("__tsCollect"), [unlabeled(checked(range, e))]).placed(like: e)
        }
        guard let vt = try? expr(e, t), arrayElem(vt) == nil, conforms(vt, "Sequence") else {
            return nil
        }
        return Expr.call(.name("__tsCollect"), [unlabeled(e)]).placed(like: e)
    }

    // The library call for `base[i..<j]` on an array of type `t`, whose
    // result shares the array, or on a slice: its name and arguments.
    func arraySlice(_ t: Ty, _ base: Expr, _ bounds: [Arg]) -> (String, [Arg])? {
        var ofSlice = false
        if case .named(let n) = t {
            ofSlice = n.hasPrefix("ArraySlice<")
        }
        if !ofSlice && arrayElem(t) == nil {
            return nil
        }
        var args = [unlabeled(base)]
        let fromStart = bounds.isEmpty || bounds[0].label != "from"
        if fromStart && !ofSlice {
            args.append(unlabeled(.int(0)))
        }
        for b in bounds {
            args.append(unlabeled(b.value))
        }
        var name = "Slice"
        if bounds.isEmpty {
            name = ofSlice ? "SliceAll" : "SliceFrom"
        } else if bounds.count == 1 && !fromStart {
            name = "SliceFrom"
        } else if bounds.last!.label == "through" {
            name = ofSlice && fromStart ? "SliceUpThrough" : "SliceThrough"
        } else if ofSlice && fromStart {
            name = "SliceUpTo"
        }
        return ((ofSlice ? "__tsSub" : "__ts") + name, args)
    }

    // Declares the library's functions called `name`, before the first use.
    mutating func useLibrary(_ name: String) throws {
        guard let fs = libraryFuncs[name] else {
            return
        }
        libraryFuncs[name] = nil
        let saved = (typeParams, selfType, staticCtx, resolveSelf)
        typeParams = [:]
        selfType = nil
        staticCtx = nil
        resolveSelf = nil
        defer { (typeParams, selfType, staticCtx, resolveSelf) = saved }
        for f in fs {
            if f.generics.isEmpty {
                funcs.append(keep(f, try signature(f, nil), nil))
            } else {
                genericFuncs.append(f)
                libraryGenerics[f.name] = true
            }
        }
    }

    // An expression for the value of `source`, of type `t`, that has been
    // checked.
    mutating func checked(_ t: Ty, _ source: Expr) -> Expr {
        checkedTypes.append(t)
        checkedSources.append(source)
        return Expr.checked(checkedTypes.count - 1).placed(source.at, end: source.end)
    }

    // The expression being checked stands for this call, which the lowering
    // to tinyIR uses in its place. The outermost redirection is noted last.
    mutating func redirect(_ callee: Callee, _ args: [Arg], _ expected: Ty?) throws -> Ty {
        let t = try call(callee, args, expected)
        rewrite = Rewrite(depth: exprDepth, expr: .call(callee, args), expected: expected)
        return t
    }

    // `redirect` for what is not a call itself: the calls around it keep
    // their records.
    mutating func redirectValue(_ callee: Callee, _ args: [Arg], _ expected: Ty?) throws -> Ty {
        callDepth += 1
        defer { callDepth -= 1 }
        return try redirect(callee, args, expected)
    }

    mutating func redirectMethod(
        _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty? = nil
    ) throws -> Ty {
        let t = try methodCall(recv, name, args, labels, expected)
        rewrite = Rewrite(depth: exprDepth, expr: .call(.method(recv, name), args), expected: expected)
        return t
    }

    // The type of library type `name`, for a value of type `t` if it is
    // generic.
    mutating func libraryType(_ name: String, _ t: Ty) throws -> Ty {
        if case .void = t {
            return .named(name)
        }
        return try genericType(name, [t])
    }

    // The closure of a task. `Task<Int, any Error> { .. }` says what it gives.
    func taskBody(_ c: Closure, _ of: [TypeRef]) -> Closure {
        var body = c
        body.isTask = true
        if of.count == 2 {
            body.ret = c.ret ?? of[0]
            if case .name("Never") = of[1].kind {
            } else {
                body.throws = true
            }
        }
        return body
    }

    // The type arguments of `Task<Int, Never>`.
    func taskArguments(_ callee: Callee) -> [TypeRef]? {
        if case .type(let t) = callee, case .generic("Task", let of) = t.kind, of.count == 2, !userTask {
            return of
        }
        return nil
    }

    // `Task { ... }`, `Task.detached { ... }`: a task of its own library
    // type for each kind of result.
    mutating func startTask(_ args: [Arg], _ of: [TypeRef] = []) throws -> Ty? {
        var kept: [Arg] = []
        for a in args where a.label != "priority" {
            kept.append(a)
        }
        guard kept.count == 1, case .closure(let c) = kept[0].value.kind, kept[0].label.isEmpty || kept[0].label == "operation"
        else {
            return nil
        }
        let body = taskBody(c, of)
        guard case .function(_, let r, let effects) = try closure(body, nil) else {
            return nil
        }
        let throwing = throwsIn(effects)
        if case .void = r {
            return .named(throwing ? "__ThrowingVoidTask" : "__VoidTask")
        }
        // Where the task's value is.
        typeAt = kept[0].value.at
        typeEnd = kept[0].value.end
        if let last = c.body.last {
            switch last.kind {
            case .expr(let e), .returnStmt(.some(let e)):
                typeAt = e.at
                typeEnd = e.end
            default:
                break
            }
        }
        return try genericType(throwing ? "__ThrowingTask" : "Task", [r])
    }

    // `.seconds(1)` in `clock.now + .seconds(1)` is a `Duration`.
    mutating func clockOperands(_ l: Expr, _ r: Expr, _ hint: Ty?) -> (Expr, Expr)? {
        guard case .call(.implicit(let name), let args) = r.kind else {
            return nil
        }
        let duration = Expr.call(.method(Expr.name("Duration").placed(like: r), name), args).placed(like: r)
        // `.now + .seconds(1)`
        if case .implicitMember(let m) = l.kind, let t = hint, isClockInstant(t) {
            let clock = same(t, .named("ContinuousClock.Instant")) ? "ContinuousClock" : "SuspendingClock"
            let base = Expr.member(Expr.name(clock).placed(like: l), "Instant").placed(like: l)
            return (Expr.member(base, m).placed(like: l), duration)
        }
        return isClockInstant(l) ? (l, duration) : nil
    }

    // `deadline += .seconds(1)` and `total *= 2`, for times and durations,
    // are calls of functions of the library.
    mutating func changeMoment(_ target: Expr, _ op: String, _ value: Expr) -> Expr? {
        let names = ["+=": "__add", "-=": "__subtract", "*=": "__multiply", "/=": "__divide"]
        var plain = plainExpr(target)
        if case .subscriptDefault(let base, let key, _) = target.kind {
            plain = plainExpr(base) && plainExpr(key)
        }
        guard let name = names[op], plain, let t = try? expr(target, nil), case .named(let of) = t else {
            return nil
        }
        let duration = of == "Duration" && isLibraryType("Duration")
        if !duration && !((op == "+=" || op == "-=") && (isClockInstant(t) || isDate(t))) {
            return nil
        }
        var base = Expr.name(of).placed(like: target)
        if of.hasSuffix(".Instant") {
            base = Expr.member(Expr.name(String(of.dropLast(8))).placed(like: target), "Instant").placed(like: target)
        }
        let args = [unlabeled(Expr.inOut(target).placed(like: target)), unlabeled(value)]
        return Expr.call(.method(base, name), args).placed(target.at, end: value.end)
    }

    // Whether `t` is Foundation's `Date`.
    func isDate(_ t: Ty) -> Bool {
        return same(t, .named("Date")) && isLibraryType("Date")
    }

    // `(1...9).contains(x)` for an `x` of another type than `Int`: the range
    // with bounds of that type, or nil.
    mutating func literalBounds(_ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String]) -> Expr? {
        // `[.left, .right].contains(side)`: the elements are what `side` is.
        if case .array(let all) = recv.kind, name == "contains" && labels == [""] || (name == "firstIndex" || name == "lastIndex") && labels == ["of"],
            !all.isEmpty, all.allSatisfy({ isImplicitMember($0) })
        {
            if case .closure = args[0].value.kind {
                return nil
            }
            guard let t = try? expr(args[0].value, nil), !hasUnknown(t), !same(t, .null) else {
                return nil
            }
            return Expr(kind: .cast(recv, "as", written(.array(t)).placed(recv.at, end: recv.end))).placed(like: recv)
        }
        // `("0"..."9").contains(c)`, too.
        let text = isTextRange(recv)
        if name != "contains" || labels != [""] || (!text && !isLiteralRange(recv)) || !plainExpr(args[0].value) {
            return nil
        }
        guard let t = try? expr(args[0].value, nil) else {
            return nil
        }
        if text ? (!same(t, .character) && !same(t, .named("Unicode.Scalar"))) : (!isNumeric(t) || same(t, .int)) {
            return nil
        }
        var range = recv
        while case .paren(let inner) = range.kind {
            range = inner
        }
        guard case .call(let make, let bounds) = range.kind else {
            return nil
        }
        var new: [Arg] = []
        for b in bounds {
            let type = TypeRef.name(display(t)).placed(b.value.at, end: b.value.end)
            new.append(unlabeled(Expr(kind: .cast(b.value, "as", type)).placed(like: b.value)))
        }
        return Expr.call(make, new).placed(like: recv)
    }

    mutating func isClockInstant(_ e: Expr) -> Bool {
        guard plainExpr(e), let t = try? expr(e, nil) else {
            return false
        }
        return isClockInstant(t)
    }

    func isClockInstant(_ t: Ty) -> Bool {
        return same(t, .named("ContinuousClock.Instant")) || same(t, .named("SuspendingClock.Instant"))
    }

    // Whether `e` is a `SuspendingClock`.
    mutating func isSuspending(_ e: Expr) -> Bool {
        if case .implicitMember(let m) = e.kind {
            return m == "suspending"
        }
        return plainExpr(e) && isInstance((try? expr(e, nil)) ?? .void, "SuspendingClock")
    }

    // `MainActor.run { ... }` and `MainActor.assumeIsolated { ... }`: a
    // program with those has one thread (see `mainActorMarks`).
    mutating func mainActorStatic(_ name: String, _ args: [Arg], _ expected: Ty?) throws -> Ty? {
        switch name {
        case "run":
            return try redirect(.name("__tsMainActorRun"), args.filter { $0.label != "resultType" }, expected)
        case "assumeIsolated":
            return try redirect(.name("__tsMainActorAssume"), args, expected)
        default:
            return nil
        }
    }

    // Whether iterating over an `n` may throw; nil if that isn't an
    // asynchronous sequence.
    func sequenceThrows(_ n: String) -> Bool? {
        guard let make = structs[n]?.methods.first(where: { $0.name == "makeAsyncIterator" && $0.labels.isEmpty }),
            case .named(let it) = make.ret,
            let next = structs[it]?.methods.first(where: { $0.name == "next" && $0.labels.isEmpty })
        else {
            return nil
        }
        return next.throwsType != nil
    }

    // The library function that makes a pipe of a `t` before its method
    // `name` is called with `args`, if `t` is an `AsyncSequence`: one that
    // throws if the sequence or a closure does (`async_sequences.swift`).
    mutating func asyncPipe(_ t: Ty, _ name: String, _ args: [Arg]) -> String? {
        guard case .named(let n) = t, pipeMethods.contains(name), hasPipes, let failing = sequenceThrows(n)
        else {
            return nil
        }
        let isPipe = isInstance(t, "__AsyncPipe") || isInstance(t, "__AsyncThrowingPipe")
        if isPipe ? failing : namesMethod(n, name, false) {
            return nil
        }
        if failing {
            return "__tsAsyncThrowingPipe"
        }
        if let last = args.last, throwsErrors(last.value) {
            return "__tsAsyncThrowingPipe"
        }
        return isPipe ? nil : "__tsAsyncPipe"
    }

    // The name of the method that `name` stands for when its closure waits:
    // Swift has these twice.
    func waitingMethod(_ t: Ty, _ name: String, _ args: [Arg]) -> String? {
        guard case .named(let n) = t, name == "withValue" || name == "measure", let last = args.last,
            case .closure(let c) = last.value.kind, c.isAsync || blockAwaits(c.body), namesMethod(n, "__" + name, false)
        else {
            return nil
        }
        return "__" + name
    }

    // `Task.sleep(for:)`, `Task.yield()`, ...
    mutating func taskStatic(_ name: String, _ args: [Arg], _ labels: [String]) throws -> Ty? {
        switch (name, labels.joined(separator: ",")) {
        case ("detached", _):
            return try startTask(args)
        case ("sleep", "nanoseconds"):
            return try redirect(.name("__tsTaskSleep"), args, nil)
        case ("sleep", "for"), ("sleep", "for,clock"), ("sleep", "for,tolerance"), ("sleep", "for,tolerance,clock"):
            return try redirect(.name("__tsTaskSleepFor"), [unlabeled(args[0].value)], nil)
        case ("sleep", "until,clock"), ("sleep", "until,tolerance,clock"):
            let suspending = isSuspending(args[args.count - 1].value)
            return try redirect(.name(suspending ? "__tsTaskSuspendUntil" : "__tsTaskSleepUntil"), args, nil)
        case ("yield", "") where args.isEmpty:
            return try redirect(.name("__tsTaskYield"), [], nil)
        case ("checkCancellation", "") where args.isEmpty:
            return try redirect(.name("__tsTaskCheckCancellation"), [], nil)
        default:
            return nil
        }
    }

    // `withCheckedContinuation { c in ... }` (and the throwing and unsafe
    // forms): the closure takes a continuation of the expected result type,
    // or of the type its parameter is annotated with.
    mutating func continuation(_ name: String, _ args: [Arg], _ expected: Ty?) throws -> Ty? {
        var kept: [Arg] = []
        for a in args where a.label != "isolation" && a.label != "function" {
            kept.append(a)
        }
        guard kept.count == 1, case .closure(let c) = kept[0].value.kind else {
            return nil
        }
        var t = Ty.void
        if let want = expected, !hasUnknown(want), !same(want, unitType) {
            t = want
        }
        if let p = c.params.first, let pt = p.type, case .generic(_, let targs) = pt.kind, !targs.isEmpty {
            t = try resolve(targs[0])
        } else if case .void = t, let x = resumedWith(c), let given = try? expr(x, nil) {
            // `{ c in c.resume(returning: 3) }` says it, too.
            t = given
        } else if case .void = t, let given = resumedInside(c) {
            t = given
        }
        let throwing = name.contains("Throwing") ? "Throwing" : ""
        if case .void = t {
            return try redirect(.name("__tsWithVoid\(throwing)Continuation"), [unlabeled(kept[0].value)], nil)
        }
        // A value of type `T?` tells the generic function its `T`.
        let seed = checked(.optional(t), Expr.null.placed(args[0].value.at, end: args[0].value.end))
        return try redirect(
                .name("__tsWith\(throwing)Continuation"), [unlabeled(seed), unlabeled(kept[0].value)], nil)
    }

    // `withTaskGroup(of: T.self, returning: R.self) { group in ... }`: a
    // closure that takes a `TaskGroup<T>`.
    mutating func taskGroup(_ name: String, _ args: [Arg]) throws -> Ty {
        // Such a group's tasks have no results.
        let discarding = name.contains("Discarding")
        var child: TypeRef? = discarding ? .name("Void") : nil
        var result: TypeRef? = nil
        var body: Closure? = nil
        for a in args {
            if a.label == "of" || a.label == "returning" {
                guard let t = typeSelf(a.value) else {
                    throw CheckError(message: "expected a type, as in 'Int.self'", at: a.value.at, end: a.value.end)
                }
                if a.label == "of" {
                    child = t
                } else {
                    result = t
                }
            } else if case .closure(let c) = a.value.kind, a.label.isEmpty || a.label == "body" {
                body = c
            } else if a.label != "isolation" {
                throw CheckError(message: "unexpected argument in call to '\(name)'", at: a.value.at, end: a.value.end)
            }
        }
        guard let element = child, var c = body else {
            throw CheckError(
                message:
                "'\(name)' takes the child tasks' type and a closure, as in '\(name)(of: Int.self) { group in ... }'")
        }
        // Groups of `Void` tasks have no results to keep.
        let throwing = name.contains("Throwing")
        var group = throwing ? "ThrowingTaskGroup" : "TaskGroup"
        var type = TypeRef.generic(group, [element])
        if isVoidRef(element) {
            group = "Void" + group
            type = .name("__" + group)
        }
        if c.implicitParams {
            c.implicitParams = false
            c.params = [Param(name: "$0", type: type)]
        } else if c.params.count == 1 && c.params[0].type == nil {
            c.params = [Param(name: c.params[0].name, type: type, at: c.params[0].at)]
        }
        c.ret = c.ret ?? result
        if discarding && throwing {
            group = "DiscardingThrowingTaskGroup"
        }
        return try redirect(.name("__tsWith" + group), [unlabeled(.closure(c))], nil)
    }

    // `AsyncStream(Int.self) { ... }`.
    mutating func asyncStream(_ name: String, _ args: [Arg], _ expected: Ty?) throws -> Ty? {
        guard let first = args.first, first.label.isEmpty, let t = typeSelf(first.value) else {
            return nil
        }
        var kept: [Arg] = []
        for k in 1..<args.count {
            if args[k].label == "throwing" {
                throw CheckError(message: "typed stream failures are not supported yet", at: args[k].value.at, end: args[k].value.end)
            }
            kept.append(args[k])
        }
        var targs = [t]
        if name == "AsyncThrowingStream" {
            targs.append(.name("Error"))
        }
        return try redirect(.type(.generic(name, targs)), kept, expected)
    }

    // `AsyncStream.makeStream(of: Int.self)`, `AsyncStream<Int>.makeStream()`
    // and the same for `AsyncThrowingStream`; `nil` for something else.
    mutating func makeStream(_ e: Expr) throws -> Ty? {
        guard case .call(.method(let recv, "makeStream"), let args) = e.kind, !userTask,
            let type = namedType(recv)
        else {
            return nil
        }
        var t = Ty.void
        var name = ""
        if case .name(let n) = type.kind, structs[n] == nil {
            name = n
        } else if let known = try? resolve(type), case .named(let n) = known {
            name = genericBase(n)
            t = known
        }
        if name != "AsyncStream" && name != "AsyncThrowingStream" {
            return nil
        }
        if same(t, .void) {
            var item: Ty? = nil
            var failure = anyError
            for a in args {
                if let given = typeSelf(a.value) {
                    if a.label == "of" {
                        item = try resolve(given)
                    } else if a.label == "throwing" {
                        failure = try resolve(given)
                    }
                }
            }
            guard let one = item else {
                throw CheckError(message: "expected the element type, as in 'makeStream(of: Int.self)'")
            }
            t = try genericType(name, name == "AsyncStream" ? [one] : [one, failure])
        }
        var limit = Expr.implicitMember("unbounded").placed(like: e)
        for a in args where a.label == "bufferingPolicy" {
            limit = a.value
        }
        guard case .named(let stream) = t else {
            return nil
        }
        let source = Expr.call(.name(stream), [Arg(label: "__empty", value: limit)]).placed(like: e)
        let make = name == "AsyncStream" ? "__tsMakeStream" : "__tsMakeThrowingStream"
        return try redirectValue(.name(make), [unlabeled(source)], nil)
    }

    // `Int.random(in: a..<b)`, `Double.random(in: r)`, `Bool.random()`, with
    // `using: &generator` or not.
    mutating func random(_ type: String, _ args: [Arg], _ labels: [String]) throws -> Ty? {
        let known = param(type) ?? numericByName(type)
        if type == "Bool" || known.map({ same($0, .bool) }) == true {
            if args.isEmpty {
                return type == "Bool" ? .bool : try redirect(.name("__tsRandomBool"), [], nil)
            }
            return labels == ["using"] ? try redirect(.name("__tsRandomBool"), args, nil) : nil
        }
        guard let n = known, isNumeric(n), labels == ["in"] || labels == ["in", "using"] else {
            return nil
        }
        let isInt = same(n, .int)
        let isDouble = same(n, .double)
        if args.count == 1, isInt || isDouble, case .call(.name(let r), let bounds) = args[0].value.kind,
            r == "__tsRange" || r == "__tsClosedRange", bounds.count == 2
        {
            let f = isInt ? "__tsRandomInt" : "__tsRandomDouble"
            return try redirect(.name(f), bounds + [unlabeled(.bool(r == "__tsClosedRange"))], nil)
        }
        var f = "__tsRandomIn"
        if isInt && args.count == 1 {
            f = "__tsRandomIntIn"
        } else if isDouble {
            f = "__tsRandomDoubleIn"
        } else if same(n, .sized("Float")) {
            f = "__tsRandomFloatIn"
        }
        return try redirect(.name(f), [unlabeled(args[0].value)] + [Arg](args.dropFirst()), n)
    }

    // Calls by name that stand for library calls, or nil.
    mutating func libraryCall(_ n: String, _ args: [Arg], _ labels: [String], _ expected: Ty?) throws -> Ty? {
        if (n == "__tsRange" || n == "__tsClosedRange") && args.count == 2 {
            guard let typed = rangeBounds(args, expected) else {
                return nil
            }
            return try redirect(.name(n), typed, expected)
        }
        if !userTask {
            switch n {
            case "Task":
                // `Task { 1 }` where a `Task<Int, any Error>` is expected is one.
                if let want = withoutOptionals(expected) {
                    let anyError = TypeRef(kind: .existential(["Error"]))
                    if same(want, .named("__ThrowingVoidTask")) {
                        return try redirect(.type(.generic("Task", [.name("Void"), anyError])), args, expected)
                    }
                    if isInstance(want, "__ThrowingTask"), case .named(let of) = want {
                        let result = written(typeArguments(of)[0])
                        return try redirect(.type(.generic("Task", [result, anyError])), args, expected)
                    }
                }
                if let t = try startTask(args) {
                    return t
                }
            case "withTaskGroup", "withThrowingTaskGroup", "withDiscardingTaskGroup", "withThrowingDiscardingTaskGroup":
                return try taskGroup(n, args)
            case "AsyncStream", "AsyncThrowingStream":
                if let t = try asyncStream(n, args, expected) {
                    return t
                }
            case "withCheckedContinuation", "withUnsafeContinuation", "withCheckedThrowingContinuation",
                    "withUnsafeThrowingContinuation":
                if let t = try continuation(n, args, expected) {
                    return t
                }
            default:
                break
            }
        }
        if foundation {
            if let t = try foundationCall(n, args, labels) {
                return t
            }
        }
        if n == "Set" && isLibraryType("Set") && labels == [""] {
            // `Set(1...5)`, `Set("abc")`: the set of a sequence's elements.
            if case .array = args[0].value.kind {
                return nil
            }
            var hint: Ty? = nil
            if isLiteralRange(args[0].value), let want = withoutOptionals(expected), case .named(let set) = want,
                set.hasPrefix("Set<")
            {
                hint = try rangeOf(typeMembers[set]?.params["Element"], args[0].value)
            }
            let t = try expr(args[0].value, hint)
            if arrayElem(t) == nil {
                let elems = try redirect(.name("Array"), [unlabeled(checked(t, args[0].value))], nil)
                return try redirect(.name("Set"), [unlabeled(checked(elems, Expr.call(.name("Array"), args).placed(args[0].value.at, end: args[0].value.end)))], expected)
            }
        }
        // `abs(x)` of a number type of the program.
        if n == "abs" && labels == [""] && plainExpr(args[0].value) {
            let t = try expr(args[0].value, nil)
            if !isNumeric(t) && conforms(t, "SignedNumeric") {
                let size = Expr.member(args[0].value, "magnitude").placed(args[0].value.at, end: args[0].value.end)
                let got = try expr(size, expected)
                rewrite = Rewrite(depth: exprDepth, expr: size, expected: expected)
                return got
            }
        }
        if (n == "max" || n == "min") && args.count >= 2 && labels.allSatisfy({ $0.isEmpty }) {
            // `max(a, b, c)`: `max(max(a, b), c)`.
            if args.count > 2 {
                var rest: [Arg] = [unlabeled(.call(.name(n), [args[0], args[1]]))]
                for k in 2..<args.count {
                    rest.append(args[k])
                }
                return try redirect(.name(n), rest, expected)
            }
            // `max(a, b)` of other `Comparable` values.
            let implicit = args.map { isImplicitMember($0.value) }
            if (plainExpr(args[0].value) || implicit[0]) && (plainExpr(args[1].value) || implicit[1]),
                !(implicit[0] && implicit[1]) || expected != nil
            {
                let t = implicit[0] && implicit[1] ? plainOf(expected)! : try expr(args[implicit[0] ? 1 : 0].value, nil)
                var number = isNumeric(t)
                if case .null = t {
                    number = true
                }
                if !number {
                    var given = args
                    if implicit[0] && implicit[1] {
                        try convert(try expr(args[0].value, t), t, args[0].value)
                        given[0] = unlabeled(checked(t, args[0].value))
                    }
                    return try redirect(.name(n == "max" ? "__tsMaxComparable" : "__tsMinComparable"), given, expected)
                }
            }
        }
        if n == "Double" && labels == ["bitPattern"] {
            return try redirect(.name("__tsDoubleFromBitPattern"), withoutLabels(args), expected)
        }
        if (n == "Int" || n == "UInt") && labels == ["bitPattern"], case .pointer = try expr(args[0].value, nil) {
            return n == "Int" ? .int : .sized("UInt")
        }
        if let target = numericByName(n), isInteger(target), labels == ["clamping"] {
            let t = try expr(args[0].value, nil)
            if !isInteger(t) {
                throw CheckError(
                    message: "'\(n)(clamping:)' requires an integer, found '\(display(t))'", at: args[0].value.at, end: args[0].value.end)
            }
            return target
        }
        if n == "String" && labels.count > 1 && labels[0].isEmpty && labels[1] == "radix" && !ownRadix(args[0].value) {
            return try redirect(.name("__tsRadixString"), args, expected)
        }
        if n == "Unicode.Scalar" || n == "UnicodeScalar", labels == [""] {
            // `Character(Unicode.Scalar(65))`: where no optional can be, a
            // small number is a `UInt8`.
            if let t = expected, optionalInner(t) == nil, !hasUnknown(t), let small = smallNumber(args[0].value) {
                return try redirect(.name("__tsScalar"), [unlabeled(small)], expected)
            }
            return try redirect(.name("__tsScalar"), args, expected)
        }
        return nil
    }

    // Foundation's initializers of `Data` and `String`.
    mutating func foundationCall(_ n: String, _ args: [Arg], _ labels: [String]) throws -> Ty? {
        if n == "String" && labels == ["data", "encoding"] && !otherEncoding(args[1].value) {
            return try redirect(.name("__tsStringFromData"), [unlabeled(args[0].value)], nil)
        }
        if n == "String" && labels.count > 1 && labels[0] == "format" && labels[1] == "locale" {
            // There are only English texts.
            return try foundationCall(n, [args[0]] + args.dropFirst(2), [labels[0]] + labels.dropFirst(2))
        }
        if n == "String" && labels == ["format", "arguments"] {
            let list = args[1].value
            let all = Expr.call(.name("__tsFormatArgs"), [unlabeled(list)]).placed(like: list)
            return try redirect(.name("__tsFormat"), [unlabeled(args[0].value), unlabeled(all)], nil)
        }
        if n == "String" && labels.first == "format" {
            for k in 1..<labels.count where !labels[k].isEmpty {
                return nil
            }
            var parts: [Expr] = []
            for k in 1..<args.count {
                parts.append(Expr.call(.name("__tsFormatArg"), [unlabeled(args[k].value)]).placed(args[k].value.at, end: args[k].value.end))
            }
            return try redirect(.name("__tsFormat"), [unlabeled(args[0].value), unlabeled(.array(parts))], nil)
        }
        return nil
    }

    // Method calls that stand for library calls by how they are written,
    // before their receiver is checked, or nil.
    mutating func libraryMethod(
        _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty? {
        if case .name(let u) = recv.kind, !isVariable(u) {
            if name == "random", let t = try random(u, args, labels) {
                return t
            }
            if u == "Task" && !userTask, let t = try taskStatic(name, args, labels) {
                return t
            }
            if u == "MainActor" && !userTask, let t = try mainActorStatic(name, args, expected) {
                return t
            }
            if u == "Unicode" && name == "Scalar" {
                return try libraryCall("Unicode.Scalar", args, labels, expected)
            }
        }
        if foundation && name == "data" && labels == ["using"] {
            return try encodedCall("__tsDataOfString", [recv], args[0].value)
        }
        if foundation && name == "write"
            && (labels == ["toFile", "atomically", "encoding"] || labels == ["to", "atomically", "encoding"])
        {
            let write = labels[0] == "to" ? "__tsWriteStringTo" : "__tsWriteString"
            return try encodedCall(write, [recv, args[0].value], args[2].value)
        }
        return nil
    }

    // Whether the encoding `e` is not `.utf8`.
    func otherEncoding(_ e: Expr) -> Bool {
        switch e.kind {
        case .implicitMember("utf8"), .member(_, "utf8"):
            return false
        default:
            return true
        }
    }

    // A call of the library's `function` for texts in UTF-8, or the one in
    // encodings.swift for the encoding `e`.
    mutating func encodedCall(_ function: String, _ args: [Expr], _ e: Expr) throws -> Ty {
        var all = args.map { unlabeled($0) }
        if !otherEncoding(e) {
            return try redirect(.name(function), all, nil)
        }
        if case .implicitMember(let m) = e.kind, !encodingNames.contains(m) {
            throw CheckError(message: "the encoding '.\(m)' is not supported", at: e.at, end: e.end)
        }
        let data = function == "__tsDataOfString"
        all.append(data ? Arg(label: "using", value: e) : unlabeled(e))
        return try redirect(.name(data ? "__String_data" : function + "In"), all, nil)
    }

    // Whether `filter` of a `t` gives a `t` where no array is wanted.
    func filtersToItself(_ t: Ty) -> Bool {
        if case .dict = t {
            return true
        }
        return same(t, .string) || isSubstring(t) || display(t).hasPrefix("Set<")
    }

    // The type of `e` if the literals `all` can be of it, too.
    mutating func soughtIn(_ all: [Expr], _ e: Expr) -> Ty? {
        if all.isEmpty || isLiteral(e) || isStrLiteral(e) || isClosure(e)
            || !all.allSatisfy({ isLiteral($0) || isStrLiteral($0) })
        {
            return nil
        }
        guard let t = try? expr(e, nil) else {
            return nil
        }
        for x in all where !takesLiteral(x, t) || (isInteger(t) && hasFraction(x)) {
            return nil
        }
        return t
    }

    // Method calls on a receiver of type `rt` that stand for library calls,
    // or nil.
    mutating func libraryMethodOn(
        _ rt: Ty, _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty? {
        let key = labels.joined(separator: ",")
        // `["a", "b"].contains(letter)`: what it looks for says what these are.
        if name == "contains" || name == "firstIndex" || name == "lastIndex", args.count == 1,
            case .array(let all) = recv.kind, let t = soughtIn(all, args[0].value)
        {
            _ = try expr(recv, .array(t))
            return try redirectMethod(checked(.array(t), recv), name, args, labels, expected)
        }
        if let new = waitingMethod(rt, name, args) {
            return try redirectMethod(checked(rt, recv), new, args, labels, expected)
        }
        if let pipe = asyncPipe(rt, name, args) {
            let made = Expr.call(.name(pipe), [unlabeled(checked(rt, recv))]).placed(like: recv)
            return try redirectMethod(made, name, args, labels, expected)
        }
        // `let some: [Character] = text.filter { ... }`: of its characters.
        if name == "filter", labels == [""], let e = withoutOptionals(expected), arrayElem(e) != nil, filtersToItself(rt) {
            let all = Expr.call(.name("Array"), [unlabeled(checked(rt, recv))]).placed(like: recv)
            return try redirectMethod(all, name, args, labels, expected)
        }
        // An array of strings makes a string.
        let ofStrings = name == "joined" && same(rt, .array(.string))
        if let t = try substringMethod(rt, recv, name, args, labels, expected) {
            return t
        }
        if !ofStrings, let f = libraryFunctionOn(rt, name, args) {
            let first = f.changes ? Expr.inOut(recv) : checked(rt, recv)
            return try redirect(.name(f.name), [unlabeled(first)] + f.args, expected)
        }
        switch rt {
        case .optional:
            // `x.take()` on an optional variable.
            if name == "take" && args.isEmpty && plainExpr(recv) {
                return try redirect(.name("__tsTake"), [unlabeled(.inOut(recv))], expected)
            }
            if (name == "map" || name == "flatMap") && labels == [""] {
                let f = name == "map" ? "__tsOptionalMap" : "__tsOptionalFlatMap"
                return try redirect(.name(f), [unlabeled(checked(rt, recv))] + args, expected)
            }
        case .array:
            if name == "shuffle" && args.isEmpty {
                return try redirect(.name("__tsShuffle"), [unlabeled(.inOut(recv))], nil)
            }
            if name == "append" && labels == ["contentsOf"], let xs = arrayOfSequence(rt, args[0].value) {
                return try redirectMethod(recv, name, [Arg(label: "contentsOf", value: xs)], labels, expected)
            }
            if (name == "removeFirst" || name == "removeLast") && labels == [""] {
                let f = name == "removeFirst" ? "__tsArrayRemoveFirstN" : "__tsArrayRemoveLastN"
                return try redirect(.name(f), [unlabeled(.inOut(recv))] + args, nil)
            }
            if let f = arrayLibraryMethod(name, key, args.count) {
                return try redirect(.name(f), [unlabeled(checked(rt, recv))] + withoutLabels(args), expected)
            }
            if let f = rethrowingArrayMethod(name, key), let last = args.last, throwsErrors(last.value) {
                let changes = f == "__tsRemoveAllWhere" || f == "__tsSortBy"
                let first = changes ? Expr.inOut(recv) : checked(rt, recv)
                return try redirect(.name(f), [unlabeled(first)] + withoutLabels(args), expected)
            }
        case .string:
            var all = args
            var key = key
            if key.isEmpty && args.count == 1 && name == "firstIndex" && isClosure(args[0].value) {
                all = [Arg(label: "where", value: args[0].value)]
                key = "where"
            }
            var f = stringMethod(name, key, foundation)
            if name == "components" && f != nil && isArrayLiteral(args[0].value) {
                f = "__tsStrComponentsSet"
            }
            // (The built-in ones only know ASCII.)
            if args.isEmpty && (name == "uppercased" || name == "lowercased") && recv.at != noPlace {
                f = "__Text_" + name
            }
            if key.isEmpty && args.count == 1 && (name == "prefix" || name == "suffix") {
                f = name == "prefix" ? "__tsStrPrefix" : "__tsStrSuffix"
            }
            if name == "split" && !args.isEmpty && labels[0] == "separator" {
                f = "__tsStrSplit"
            } else if name == "split", let last = args.last {
                if last.label == "whereSeparator" {
                    f = "__tsStrSplitWhere"
                } else if last.label.isEmpty && isClosure(last.value) {
                    all.removeLast()
                    all.append(Arg(label: "whereSeparator", value: last.value))
                    f = "__tsStrSplitWhere"
                }
            }
            if let f = f {
                return try redirect(.name(f), [unlabeled(checked(rt, recv))] + all, expected)
            }
        case .named(let owner) where owner == "RawSpan" || owner == "MutableRawSpan":
            if name == "unsafeLoad" || name == "unsafeLoadUnaligned" {
                return try rawLoad(checked(rt, recv), name, args)
            }
            if name == "storeBytes" && owner == "MutableRawSpan" {
                return try rawStore(recv, args)
            }
        case .dict:
            switch (name, key) {
            case ("mapValues", "") where args.count == 1:
                return try redirect(.name("__tsDictMapValues"), [unlabeled(checked(rt, recv))] + args, expected)
            case ("compactMapValues", "") where args.count == 1:
                return try redirect(.name("__tsDictCompactMapValues"), [unlabeled(checked(rt, recv))] + args, expected)
            case ("filter", "") where args.count == 1:
                return try redirect(.name("__tsDictFilter"), [unlabeled(checked(rt, recv))] + args, expected)
            case ("sorted", _), ("map", _), ("compactMap", _), ("flatMap", _), ("forEach", _), ("first", _),
                    ("reduce", _), ("min", _), ("max", _), ("allSatisfy", _), ("contains", _):
                if name == "contains" && args.isEmpty {
                    return nil
                }
                // Over the `(key:, value:)` pairs.
                let pairs = try redirect(.name("__tsDictPairs"), [unlabeled(checked(rt, recv))], nil)
                return try redirectMethod(checked(pairs, Expr.call(.name("__tsDictPairs"), [unlabeled(recv)]).placed(recv.at, end: recv.end)), name, args, labels, expected)
            default:
                break
            }
        case .bool:
            if name == "toggle" && args.isEmpty && plainExpr(recv) {
                try checkAssignable(recv, "use mutating member on immutable")
                return try redirect(.name("__tsToggle"), [unlabeled(.inOut(recv))], nil)
            }
        case .double:
            switch (name, key) {
            case ("rounded", "") where args.isEmpty:
                return .double
            case ("rounded", ""):
                return try redirect(.name("__tsRoundedBy"), [unlabeled(checked(rt, recv))] + args, nil)
            case ("squareRoot", "") where args.isEmpty:
                return .double
            case ("truncatingRemainder", "dividingBy"):
                return try redirect(.name("__tsTruncatingRemainder"), [unlabeled(checked(rt, recv))] + args, nil)
            default:
                break
            }
        case .int:
            switch (name, key) {
            case ("isMultiple", "of"):
                return try redirect(.name("__tsIsMultiple"), [unlabeled(checked(rt, recv))] + args, nil)
            case ("signum", "") where args.isEmpty:
                return .int
            case ("quotientAndRemainder", "dividingBy"):
                return try redirect(.name("__tsQuotientAndRemainder"), [unlabeled(checked(rt, recv))] + args, nil)
            default:
                break
            }
        case .named(let s):
            if name == "withLock" && isInstance(rt, "Mutex") && labels == [""],
            case .closure(let c) = args[0].value.kind
            {
                escapes.lend(args[0].value)
                return try withLock(rt, c, expected)
            }
            // A sequence's other methods are an array's, on its elements.
            if (sequenceMethods.contains(name) || arraySequenceMethods.contains(name)) && sequenceIterator(s) != nil {
                if hasMethod(s, name, args) {
                    return nil
                }
                if let f = endingSequenceMethod(name, args) {
                    // It may go on forever.
                    return try redirect(.name(f), [unlabeled(checked(rt, recv))] + args.map { unlabeled($0.value) }, expected)
                }
                let elems = try redirect(.name("__tsCollect"), [unlabeled(checked(rt, recv))], nil)
                return try redirectMethod(checked(elems, Expr.call(.name("__tsCollect"), [unlabeled(recv)]).placed(recv.at, end: recv.end)), name, args, labels, expected)
            }
        default:
            break
        }
        return nil
    }

    // Whether `String(e, radix: n)` is an initializer of the program's own,
    // for other values than integers.
    func ownRadix(_ e: Expr) -> Bool {
        guard let n = memberOwner(.string), let info = structs[n], info.inits.contains(where: { $0.labels == ["", "radix"] })
        else {
            return false
        }
        var trial = self
        if let t = try? trial.exprType(e, nil) {
            return !isInteger(t)
        }
        return true
    }

    // `m.withLock { v in ... }`: in the closure, `v` is the value in the
    // mutex.
    mutating func withLock(_ mutex: Ty, _ c: Closure, _ expected: Ty?) throws -> Ty? {
        var c = c
        if c.implicitParams {
            c.implicitParams = false
            c.params = [Param(name: "$0", type: nil)]
        }
        guard c.params.count == 1, case .named(let s) = mutex, let f = fieldNamed(structs[s]!, "__value"), let value = f.ty
        else {
            return nil
        }
        c.params = [Param(name: c.params[0].name, type: nil)]
        lockClosure = true
        nonescapingArg = true
        let t = try closure(c, .function([value], .unknown, ""))
        guard case .function(_, let r, let effects) = t else {
            return nil
        }
        if throwsIn(effects) {
            try tryMarked(anyError)
        }
        return r
    }

    // Whether `f` is a function that throws.
    mutating func throwsErrors(_ f: Expr) -> Bool {
        if case .closure(let c) = f.kind {
            return c.throws || blockThrows(c.body)
        }
        if plainExpr(f), let t = try? expr(f, nil), case .function(_, _, let effects) = t {
            return throwsIn(effects)
        }
        return false
    }

    // Members of a value of type `bt` that stand for library calls, or nil.
    mutating func libraryMember(_ bt: Ty, _ base: Expr, _ field: String) throws -> Ty? {
        // Its calls are not the call around it.
        callDepth += 1
        defer { callDepth -= 1 }
        if field == "lazy", let call = lazyCall(bt, base) {
            return try redirect(call.0, call.1, nil)
        }
        if let f = libraryFunctionOn(bt, "get_" + field, []) {
            return try redirect(.name(f.name), [unlabeled(checked(bt, base))], nil)
        }
        switch bt {
        case .array(let elem):
            if field == "span" {
                return try genericType("Span", [elem])
            }
        case .string:
            if field == "startIndex" || field == "endIndex" {
                return .named("__StringIndex")
            }
            if field == "capitalized" && foundation {
                return .string
            }
        case .double:
            switch field {
            case "isNaN", "isInfinite", "isFinite", "isZero":
                return .bool
            case "magnitude":
                return .double
            case "sign":
                return .named("FloatingPointSign")
            case "bitPattern":
                return .sized("UInt64")
            case "description":
                return .string
            default:
                break
            }
        case .int, .sized:
            if isInteger(bt)
                && ["leadingZeroBitCount", "trailingZeroBitCount", "nonzeroBitCount", "bitWidth"].contains(field)
            {
                return .int
            }
            if field == "description", case .int = bt {
                return .string
            }
        case .named:
            if field == "bytes" || field == "mutableBytes", let elem = spanElement(bt) {
                return try spanBytes(bt, base, elem, field)
            }
            // `task.value` waits for the task.
            if (field == "value" || field == "result") && !userTask {
                for n in ["Task", "__VoidTask", "__ThrowingTask", "__ThrowingVoidTask"] where isInstance(bt, n) {
                    return try redirectMethod(checked(bt, base), field == "value" ? "__value" : "__outcome", [], [])
                }
            }
        default:
            break
        }
        return nil
    }

    // ---- the bytes of spans (src/sema/spans.rs) ----

    // Whether values of type `t` are nothing but bits, without references.
    func isBitwiseCopyable(_ t: Ty, _ outer: [String] = []) -> Bool {
        switch t {
        case .optional(let e):
            return isBitwiseCopyable(e, outer)
        case .tuple(_, let elems):
            return elems.allSatisfy { isBitwiseCopyable($0, outer) }
        case .named(let n):
            guard let info = structs[n], !info.isClass, !info.noncopyable, spanType(t) == nil else {
                return false
            }
            if slotsName(t) != nil || isOwnedSlots(t) {
                return true
            }
            // One that contains itself is an error found later.
            if outer.contains(n) {
                return true
            }
            for c in info.cases where c.indirect || !c.payload.allSatisfy({ isBitwiseCopyable($0, outer + [n]) }) {
                return false
            }
            for f in info.fields {
                guard let ft = f.ty, isBitwiseCopyable(ft, outer + [n]) else {
                    return false
                }
            }
            return true
        default:
            return isNumeric(t) || same(t, .bool) || isPointer(t)
        }
    }

    // How a `t` is laid out in memory, if raw spans can tell: numbers,
    // `Bool`s and structs of those.
    func rawLayout(_ t: Ty, _ outer: [String] = []) -> RawLayout? {
        if isNumeric(t) || same(t, .bool) {
            var size = 8
            if let info = intInfo(t) {
                size = info.0 / 8
            } else if same(t, .bool) {
                size = 1
            } else if same(t, .sized("Float")) {
                size = 4
            }
            return RawLayout(size: size, stride: size, alignment: size, scalar: true)
        }
        guard case .named(let n) = t, let info = structs[n], !info.isEnum, !info.isClass, !info.noncopyable,
            !outer.contains(n)
        else {
            return nil
        }
        var size = 0
        var alignment = 1
        for f in info.fields {
            // Swift puts what follows a struct right after its last
            // property, C after its padding.
            guard let ft = f.ty, let l = rawLayout(ft, outer + [n]), l.size == l.stride else {
                return nil
            }
            size = (size + l.alignment - 1) / l.alignment * l.alignment + l.size
            alignment = max(alignment, l.alignment)
        }
        if size == 0 {
            return nil
        }
        let stride = (size + alignment - 1) / alignment * alignment
        return RawLayout(size: size, stride: stride, alignment: alignment, scalar: false)
    }

    func noRawLayout(_ t: Ty, _ at: Int, _ end: Int) -> CheckError {
        return CheckError(message: "raw spans of '\(display(t))' values are not supported yet", at: at, end: end)
            .noted("they can hold integers, floating point, Bool and structs of those")
    }

    // The type of the elements of span type `t` (not of a raw span).
    func spanElement(_ t: Ty) -> Ty? {
        guard spanType(t) != nil, case .named(let n) = t else {
            return nil
        }
        return typeMembers[n]?.params["Element"]
    }

    // `span.bytes` and `span.mutableBytes`.
    mutating func spanBytes(_ bt: Ty, _ base: Expr, _ elem: Ty, _ field: String) throws -> Ty? {
        if !isBitwiseCopyable(elem) {
            throw CheckError(
                message: "property '\(field)' requires that '\(display(elem))' conform to 'BitwiseCopyable'",
                at: namePlace)
        }
        let mutable = spanType(bt) == true
        let change = field == "mutableBytes"
        if change && !mutable {
            throw CheckError(message: "value of type '\(display(bt))' has no member '\(field)'", at: namePlace)
        }
        guard let layout = rawLayout(elem), layout.scalar || !change else {
            throw noRawLayout(elem, namePlace, noPlace)
        }
        let stride = unlabeled(.int(layout.stride))
        if change {
            try checkAssignable(base, "use mutating getter on")
            return try redirect(.name("__tsMutableBytes"), [unlabeled(checked(bt, base)), stride], nil)
        }
        let f = layout.scalar ? "__tsSpanBytes" : "__tsStructSpanBytes"
        let span = mutable ? Expr.member(checked(bt, base), "span") : checked(bt, base)
        return try redirect(.name(f), [unlabeled(span), stride], nil)
    }

    // The arguments of `unsafeLoad(fromByteOffset:as:)` and the like, of
    // which the offset may be left out, and the type that the last one is.
    mutating func rawArguments(_ name: String, _ args: [Arg], _ want: [String]) throws -> ([Arg], TypeRef, Ty, RawLayout) {
        var args = args
        let at = want.count - 2
        if args.count > at && args[at].label == "as" {
            args.insert(Arg(label: want[at], value: .int(0)), at: at)
        }
        try expectArgs(name, args.map { $0.label }, want)
        let of = args.removeLast().value
        guard let tr = typeSelf(of) else {
            throw CheckError(message: "expected a type, as in 'UInt8.self'", at: of.at, end: of.end)
        }
        let t = try resolve(tr)
        guard let layout = rawLayout(t) else {
            throw noRawLayout(t, of.at, of.end)
        }
        return (withoutLabels(args), tr, t, layout)
    }

    mutating func rawLoad(_ recv: Expr, _ name: String, _ args: [Arg]) throws -> Ty {
        let (all, _, t, layout) = try rawArguments(name, args, ["fromByteOffset", "as"])
        let alignment = name == "unsafeLoad" ? layout.alignment : 1
        return try redirect(
                .method(recv, layout.scalar ? "__load" : "__loadStruct"),
            all + [unlabeled(.int(layout.size)), unlabeled(.int(alignment))], t)
    }

    mutating func rawStore(_ recv: Expr, _ args: [Arg]) throws -> Ty {
        let (all, tr, _, layout) = try rawArguments("storeBytes", args, ["of", "toByteOffset", "as"])
        let value = Expr.cast(all[0].value, "as", tr).placed(all[0].value.at, end: all[0].value.end)
        return try redirect(
                .method(recv, layout.scalar ? "__store" : "__storeStruct"),
            [unlabeled(value), all[1], unlabeled(.int(layout.size))], nil)
    }

    // The library type a generic type written with a failure type stands
    // for, such as `Task<Int, Never>`, or nil.
    mutating func failureType(_ name: String, _ types: [Ty]) throws -> Ty? {
        if types.count != 2 || userTask {
            return nil
        }
        let t = types[0]
        var isVoid = false
        if case .void = t {
            isVoid = true
        }
        var never = false
        if case .named("Never") = types[1] {
            never = true
        }
        switch name {
        case "Task":
            if isVoid {
                return .named(never ? "__VoidTask" : "__ThrowingVoidTask")
            }
            return try genericType(never ? "Task" : "__ThrowingTask", [t])
        case "CheckedContinuation", "UnsafeContinuation":
            if genericStructs[name] != nil {
                return nil
            }
            if isVoid {
                return .named(never ? "__VoidContinuation" : "__VoidThrowingContinuation")
            }
            return try genericType(never ? "__Continuation" : "__ThrowingContinuation", [t])
        case "ThrowingTaskGroup" where isLibraryType(name):
            return try genericType(name, [t])
        default:
            return nil
        }
    }

    // `UnsafeRawPointer(raw)`, `UnsafeMutableRawPointer(mutating: raw)`,
    // `OpaquePointer(raw)`: raw pointers convert only to each other.
    mutating func rawPointer(_ n: String, _ args: [Arg], _ labels: [String]) throws -> Ty {
        let mutable = n != "UnsafeRawPointer"
        if args.count != 1 {
            throw CheckError(message: "'\(n)' takes one pointer argument")
        }
        if labels == ["bitPattern"] && n != "OpaquePointer" {
            let f = mutable ? "__tsRawFromBitsOpt" : "__tsConstRawFromBitsOpt"
            return try redirect(.name(f), withoutLabels(args), nil)
        }
        let at = try expr(args[0].value, nil)
        if let kind = slotsName(at), !access.isUser(args[0].value.at) {
            let f = kind == "__Slots" ? "__tsSlotsAddress" : "__tsMutableSlotsAddress"
            return try redirect(.name(f), withoutLabels(args), nil)
        }
        guard case .pointer(let p, let m) = at else {
            throw CheckError(message: "cannot convert value of type '\(display(at))' to '\(n)'", at: args[0].value.at, end: args[0].value.end)
        }
        var raw = false
        if case .void = p {
            raw = true
        }
        if !raw && (n == "OpaquePointer" || (!m && mutable)) {
            throw CheckError(message: "cannot convert value of type '\(display(at))' to '\(n)'", at: args[0].value.at, end: args[0].value.end)
        }
        try expectArgs(n, labels, [raw && n == "UnsafeMutableRawPointer" && !m ? "mutating" : ""])
        return .pointer(.void, mutable)
    }

    // `raw.assumingMemoryBound(to: T.self)`,
    // `raw.bindMemory(to: T.self, capacity: n)`.
    mutating func bindMemory(_ name: String, _ mutable: Bool, _ args: [Arg], _ labels: [String]) throws -> Ty {
        try expectArgs(name, labels, name == "bindMemory" ? ["to", "capacity"] : ["to"])
        guard let tr = typeSelf(args[0].value) else {
            throw CheckError(message: "expected a type, as in 'UInt8.self'", at: args[0].value.at, end: args[0].value.end)
        }
        let t = try resolve(tr)
        if !isNumeric(t) && !same(t, .bool) && !isPointer(t) && !isCStruct(t) {
            throw CheckError(
                message:
                "pointers to '\(display(t))' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)", at: namePlace
            )
        }
        if args.count > 1 {
            try exprOf(args[1].value, .int)
        }
        return .pointer(t, mutable)
    }

    // `[.a, .b]` for a library type made from an array literal (`Set`,
    // option sets), or nil.
    mutating func arrayLiteral(_ elems: [Expr], _ n: String) throws -> Ty? {
        for sig in structs[n]!.staticMethods where sig.name == "__fromArrayLiteral" {
            // (Not the call that the literal is an argument of.)
            callDepth += 1
            defer { callDepth -= 1 }
            return try staticCall(n, "__fromArrayLiteral", [unlabeled(.array(elems))], [""])
        }
        return nil
    }

    // The library function that gives the character or the part of a string
    // at an index of type `t`.
    func stringPart(_ t: Ty) -> String? {
        guard case .named(let n) = t else {
            return nil
        }
        switch n {
        case "__StringIndex":
            return "__tsStrCharAt"
        case "Range<__StringIndex>":
            return "__tsStrInRange"
        case "ClosedRange<__StringIndex>":
            return "__tsStrInClosedRange"
        default:
            return nil
        }
    }

    // `s[i..<j]`, `s[i...]`, ... with `String.Index` bounds: a
    // `Substring`. Nil for integer bounds.
    mutating func stringSlice(_ bounds: [Arg]) throws -> Ty {
        for b in bounds where plainExpr(b.value) {
            if let t = try? expr(b.value, nil), isInteger(t) {
                throw CheckError(
                    message:
                    "'subscript(_:)' is unavailable: cannot subscript String with an integer range, use a String.Index range instead"
                )
            }
        }
        for b in bounds {
            try exprOf(b.value, .named("__StringIndex"))
        }
        try useLibrary("__tsStrSliceAll")
        return .named("Substring")
    }
}

// Library types that tasks may share.
let sharedHandles = [
    "__AsyncLet", "__VoidAsyncLet", "__ThrowingAsyncLet", "__ThrowingVoidAsyncLet", "Task", "__VoidTask",
    "__ThrowingTask", "__ThrowingVoidTask", "__Continuation", "__VoidContinuation", "__ThrowingContinuation",
    "__VoidThrowingContinuation", "AsyncStream", "__AsyncStreamContinuation", "AsyncThrowingStream",
    "__AsyncThrowingStreamContinuation", "Mutex", "Atomic",
]

// Concurrency: `async let` and `Sendable`.
extension Checker {
    // `async let name = value`: a task works the value out, as the closure
    // `{ await value }` would; reading `name` waits for it.
    mutating func asyncLet(_ name: String, _ ty: TypeRef?, _ value: Expr, _ place: Int) throws {
        if !(asyncCtx.last ?? true) {
            throw CheckError(message: "'async let' in a function that does not support concurrency", at: place)
                .noted("mark the enclosing function 'async'")
        }
        var ret = ty
        if let t = ty, case .name("Void") = t.kind {
            ret = nil
        }
        func operation(_ e: Expr, _ throwing: Bool, _ ret: TypeRef?) -> Closure {
            return Closure(
                params: [], implicitParams: false, ret: ret, body: [.expr(e)], throws: throwing, isAsync: true)
        }
        var throwing = exprThrows(value)
        let saved = self
        var result = Ty.void
        var task = operation(.awaitExpr(value), throwing, ret)
        do {
            result = try closure(task, nil)
        } catch {
            // `try` may be left out here: an error is thrown where the value
            // is used.
            let first = error
            self = saved
            if throwing {
                throw first
            }
            throwing = true
            do {
                task = operation(.tryExpr("plain", .awaitExpr(value)), true, ret)
                result = try closure(task, nil)
            } catch {
                throw first
            }
        }
        guard case .function(_, let t, _) = result else {
            return
        }
        try declare(name, t, false, place)
        scopes[scopes.count - 1][name]!.asyncLet = throwing ? "async throws" : "async"
        var start = throwing ? "__tsThrowing" : "__ts"
        if case .void = t {
            start += "Void"
        }
        asyncTask = [AsyncTask(start: start + "AsyncLet", operation: task)]
    }

    // A type declared `Sendable` must be: its stored members `Sendable`,
    // and a class `final` with only `let` properties (unless declared
    // `@unchecked Sendable`).
    func checkSendable(_ name: String, _ info: StructInfo) throws {
        let base = genericBase(name)
        if info.isActor || uncheckedSendable.contains(base) || isLibraryType(name) {
            return
        }
        let kind = info.isClass ? "class" : (info.isEnum ? "enum" : "struct")
        if info.isClass && !finalClasses.contains(base) {
            throw CheckError(
                message: "non-final class '\(name)' cannot conform to 'Sendable'; use '@unchecked Sendable'")
        }
        for c in info.cases {
            for t in c.payload where !isSendableMember(c.name, t, name) {
                throw CheckError(
                    message:
                    "associated value '\(c.name)' of 'Sendable'-conforming enum '\(name)' has non-Sendable type '\(display(t))'"
                )
            }
        }
        for f in info.fields {
            if info.isClass && f.mutable {
                throw CheckError(
                    message: "stored property '\(f.name)' of 'Sendable'-conforming class '\(name)' is mutable")
            }
            if let t = f.ty, !isSendableMember(f.name, t, name) {
                throw CheckError(
                    message:
                    "stored property '\(f.name)' of 'Sendable'-conforming \(kind) '\(name)' has non-Sendable type '\(display(t))'"
                )
            }
        }
    }
}

// `@_expose(wasm)` functions: what the component model's canonical ABI can
// carry.
extension Checker {
    func isScalar(_ t: Ty) -> Bool {
        return isNumeric(t) || same(t, .bool)
    }

    func canExport(_ t: Ty) -> Bool {
        switch t {
        case .string, .void:
            return true
        case .array(let e):
            return isScalar(e) || same(e, .string)
        case .named(let n):
            guard let info = structs[n], !info.isClass, !info.noncopyable else {
                return false
            }
            if info.isEnum {
                for c in info.cases
                where c.indirect || c.payload.count > 1 || (c.payload.count == 1 && !isScalar(c.payload[0])) {
                    return false
                }
                return !info.cases.isEmpty
            }
            for f in info.fields where !isScalar(f.ty ?? .void) {
                return false
            }
            return !info.fields.isEmpty && info.fields.count <= 16
        default:
            return isScalar(t)
        }
    }

    // How many values the canonical ABI passes for a parameter.
    func flatCount(_ t: Ty) -> Int {
        switch t {
        case .string, .array:
            return 2
        case .named(let n):
            let info = structs[n]!
            if !info.isEnum {
                return info.fields.count
            }
            for c in info.cases where !c.payload.isEmpty {
                return 2
            }
            return 1
        default:
            return 1
        }
    }

    func checkExports(_ source: File) throws {
        if source.exposed.isEmpty {
            return
        }
        for item in source.items {
            if case .statement(let s) = item, case .varDecl(_, let n, _, _) = s.kind, !n.hasPrefix("$") {
                throw CheckError(
                    message:
                    "a program with '@_expose(wasm)' functions cannot have top-level variables, which only '_start' initializes", at: placeAt(s.namesAt, 0)
                )
                    .noted("a 'static' property or a global in another file is initialized lazily")
            }
        }
        var names: [String] = []
        for k in 0..<source.exposed.count {
            let name = source.exposed[k]
            let place = placeAt(source.exposedAt, k)
            var decls: [Sig] = []
            for s in funcs where s.name == name {
                decls.append(s)
            }
            guard decls.count == 1 else {
                throw CheckError(message: "'@_expose(wasm)' cannot export overloaded function '\(name)'", at: place)
            }
            let sig = decls[0]
            if sig.throwsType != nil || sig.isAsync || sig.inouts.contains(true) {
                throw CheckError(
                    message: "'@_expose(wasm)' functions cannot throw, be async or take 'inout' parameters", at: place)
            }
            var flat = 0
            for t in sig.params + [sig.ret] where !canExport(t) {
                throw CheckError(
                    message:
                    "'@_expose(wasm)' functions may only take and return integers, floating point, 'Bool', 'String', arrays of those, structs of numbers and 'Bool', and enums whose cases carry at most one number or 'Bool' for now, not '\(display(t))'", at: place
                )
            }
            for t in sig.params {
                flat += flatCount(t)
            }
            if flat > 16 {
                throw CheckError(
                    message:
                    "'@_expose(wasm)' functions may take at most 16 values (counting each field of a struct, and strings and arrays as 2)", at: place
                )
            }
            let export = source.exposes[k]
            if export == "_start" || export == "memory" || names.contains(export) {
                throw CheckError(message: "duplicate Wasm export name '\(export)'", at: place)
            }
            names.append(export)
        }
    }
}
