// Extensions of built-in types (`extension Int { ... }`), as in
// src/sema/builtin_extensions.rs.
//
// The members belong to a type of the built-in type's name in
// `Checker.structs`, which has no fields, so that they are declared, looked
// up and lowered like those of the program's own types; `self` in them has
// the built-in type. What the type can do by itself stays with the checker:
// an extension's member is preferred to a built-in one if it accepts the
// arguments.

// `String`'s own properties.
let stringProperties = ["count", "isEmpty", "first", "last", "utf8", "unicodeScalars", "startIndex", "endIndex"]

let characterProperties = [
    "isLetter", "isNumber", "isWhitespace", "isUppercase", "isLowercase", "isPunctuation", "isASCII", "isNewline",
    "asciiValue", "wholeNumberValue", "unicodeScalars",
]
let integerProperties = ["leadingZeroBitCount", "trailingZeroBitCount", "nonzeroBitCount", "bitWidth"]
let doubleProperties = ["isNaN", "isInfinite", "isFinite", "isZero", "magnitude", "sign", "bitPattern"]

// `String`'s own methods, besides those of sequences.
let stringMethods = [
    "hasPrefix", "hasSuffix", "uppercased", "lowercased", "contains", "append", "reversed", "split", "dropFirst",
    "dropLast", "prefix", "suffix", "starts", "index", "distance", "firstIndex", "lastIndex", "replacing",
]

// Those that Foundation adds.
let foundationMethods = ["trimmingCharacters", "replacingOccurrences", "components", "write"]

let dictionaryMethods = [
    "removeValue", "updateValue", "removeAll", "mapValues", "compactMapValues", "filter", "sorted", "map",
    "compactMap", "flatMap", "forEach", "contains", "first", "reduce", "min", "max", "allSatisfy",
]

// What a tuple or a function in an `Any` is an instance of, with its type
// as the argument.
let otherValue = "__Value"

func isPointerName(_ n: String) -> Bool {
    return n == "UnsafePointer" || n == "UnsafeMutablePointer"
}

// `p < q` and `p == q` for pointers that differ in `Mutable`, as a
// comparison of their addresses, and `p - q`.
func pointerOrder(_ op: String, _ l: Expr, _ r: Expr, _ lt: Ty, _ rt: Ty) -> Expr? {
    guard case .pointer(let to, _) = lt else {
        return nil
    }
    if same(rt, .int) && same(to, .void) && (op == "+" || op == "-") {
        // `raw + n` and `raw - n`
        let by = op == "+" ? r : Expr.binary("-", .int(0), r)
        return Expr.call(.method(l, "advanced"), [Arg(label: "by", value: by)])
    }
    guard case .pointer(let other, _) = rt, same(to, other) else {
        return nil
    }
    if op == "-" {
        let gap = same(to, .void) ? "__tsRawGap" : "__tsPointerGap"
        return Expr.call(.name(gap), [unlabeled(l), unlabeled(r)])
    }
    if !["<", "<=", ">", ">="].contains(op) && ((op != "==" && op != "!=") || same(lt, rt)) {
        return nil
    }
    let a = Expr.call(.name("UInt"), [Arg(label: "bitPattern", value: l)])
    let b = Expr.call(.name("UInt"), [Arg(label: "bitPattern", value: r)])
    return .binary(op, a, b)
}

// Whether the built-in type called `n` conforms to `p` by itself.
func conformsAlready(_ n: String, _ p: String) -> Bool {
    if n == otherValue {
        return false
    }
    switch p {
    case "Equatable", "Hashable", "Sendable":
        return true
    case "CustomStringConvertible":
        return n != "Optional" && !isPointerName(n)
    case "Comparable":
        return n != "Bool" && genericParameters(n).isEmpty
    case "Sequence":
        return n == "String" || n == "Array" || n == "Dictionary"
    case "Collection", "BidirectionalCollection", "RangeReplaceableCollection":
        return n == "String" || n == "Array"
    case "RandomAccessCollection", "MutableCollection":
        return n == "Array"
    case "StringProtocol":
        return n == "String"
    case "ExpressibleByIntegerLiteral":
        return numericByName(n) != nil
    case "ExpressibleByFloatLiteral":
        return n == "Float" || n == "Double"
    default:
        return numberProtocols.contains(p) && isNumber(n, p)
    }
}

// Whether the built-in type called `n` is a number that conforms to
// Swift's number protocol `p`.
func isNumber(_ n: String, _ p: String) -> Bool {
    guard let t = numericByName(n) else {
        return false
    }
    let info = intInfo(t)
    switch p {
    case "SignedNumeric":
        return info == nil || info!.1
    case "__Integer", "BinaryInteger", "FixedWidthInteger":
        return info != nil
    case "SignedInteger":
        return info != nil && info!.1
    case "UnsignedInteger":
        return info != nil && !info!.1
    case "FloatingPoint", "BinaryFloatingPoint":
        return info == nil
    default:
        return true
    }
}

// Whether built-in types conform to `p` where the library declares it.
func inLibrary(_ p: String) -> Bool {
    return collectionProtocols.contains(p) || numberProtocols.contains(p) || p == "ExpressibleByIntegerLiteral"
        || p == "ExpressibleByFloatLiteral"
}

extension Checker {
    // Whether the built-in type called `n` conforms to the library's `p`.
    func hasConformance(_ n: String, _ p: String) -> Bool {
        return conformsAlready(n, p) && (!inLibrary(p) || givenProtocols[p] != nil)
    }

    // Whether extensions of the protocol `p` give members to built-in types.
    func givesMembers(_ p: String) -> Bool {
        return extendedProtocols.contains(p) || (inLibrary(p) && givenProtocols[p] != nil)
    }
}

// Whether the members that `ext` gives to conforming types are for the
// built-in ones, too: those of a program, and the library's for `RangeSet`s.
func forBuiltins(_ ext: TypeDecl) -> Bool {
    return ext.nameAt != noPlace || ext.body.methods.contains { ofRangeSets($0) }
}

// Whether the library's member `m` gives or takes a `RangeSet`.
func ofRangeSets(_ m: FuncDecl) -> Bool {
    return m.kind == "normal" && m.name == "indices" || m.params.first?.name == "subranges"
}

// When the built-in type called `n`, which can conform to `p`, does.
func ownCondition(_ n: String, _ p: String) -> [TypeRequirement] {
    if p == "Sequence" || p == "CustomStringConvertible" || collectionProtocols.contains(p) || isPointerName(n) {
        return []
    }
    guard let about = n == "Dictionary" ? "Value" : genericParameters(n).first else {
        return []
    }
    return [TypeRequirement(name: about, protocols: [p])]
}

// The generic parameters of the built-in type called `n`, if it is generic
// and can be extended.
func genericParameters(_ n: String) -> [String] {
    switch n {
    case "Array":
        return ["Element"]
    case "Optional":
        return ["Wrapped"]
    case "Dictionary":
        return ["Key", "Value"]
    case "UnsafePointer", "UnsafeMutablePointer":
        return ["Pointee"]
    case otherValue:
        return ["Value"]
    default:
        return []
    }
}

// The name and type arguments of a generic built-in type.
func genericParts(_ t: Ty) -> (String, [Ty])? {
    switch t {
    case .array(let e):
        return ("Array", [e])
    case .optional(let w):
        return ("Optional", [w])
    case .dict(let k, let v):
        return ("Dictionary", [k, v])
    case .pointer(.void, _):
        return nil
    case .pointer(let to, let mutable):
        return (mutable ? "UnsafeMutablePointer" : "UnsafePointer", [to])
    case .tuple, .function, .void:
        return (otherValue, [t])
    default:
        return nil
    }
}

// The name of the instance that stands for the generic built-in type `t`.
func instanceName(_ t: Ty) -> String {
    switch t {
    case .tuple, .function, .void:
        return "\(otherValue)<\(swiftTypeName(t))>"
    default:
        return swiftTypeName(t)
    }
}

// The built-in type called `n`, if it can be extended and is not generic.
func extendable(_ n: String) -> Ty? {
    switch n {
    case "String":
        return .string
    case "Character":
        return .character
    case "Bool":
        return .bool
    default:
        return numericByName(n)
    }
}

func isExtendable(_ n: String) -> Bool {
    return n != otherValue && (extendable(n) != nil || !genericParameters(n).isEmpty)
}

// The name of the built-in type `t`, if it can be extended and is not
// generic.
func extendableName(_ t: Ty) -> String? {
    switch t {
    case .string, .character, .bool, .int, .double, .sized:
        return display(t)
    default:
        return nil
    }
}

// What the members in the first extension of a built-in type are added to.
func standIn(_ name: String, _ at: Int) -> TypeDecl {
    var generics: [GenericParam] = []
    for n in genericParameters(name) {
        generics.append(
            GenericParam(name: n, constraints: n == "Key" ? ["Hashable"] : [], assocReqs: [], at: at))
    }
    return TypeDecl(
        kind: "struct", name: name, generics: generics, superclass: nil, conforms: [], noncopyable: false,
        body: TypeBody(), nameAt: at)
}

// Rejects what extensions of generic built-in types cannot contain.
func checkMembers(_ e: TypeDecl) throws {
    if genericParameters(e.name).isEmpty {
        return
    }
    if let s = e.body.statics.first {
        throw CheckError(message: "static stored properties not supported in generic types", at: s.nameAt)
    }
}

func isDictionary(_ t: Ty) -> Bool {
    if case .dict = t {
        return true
    }
    return false
}

// How control can leave a block with `self` not given a value yet.
struct Unset {
    var falls = false
    var returns = false
}

extension NeverCalls {
    // Whether the body of an extension's initializer can end without giving
    // `self` a value.
    func leavesSelfUnset(_ b: [Stmt]) -> Bool {
        let end = unsetAfter(b)
        return end.falls || end.returns
    }

    func unsetAfter(_ b: [Stmt]) -> Unset {
        var returns = false
        for s in b {
            let end = unsetAfter(statement: s)
            returns = returns || end.returns
            if !end.falls {
                return Unset(falls: false, returns: returns)
            }
        }
        return Unset(falls: true, returns: returns)
    }

    func unsetAfter(any blocks: [[Stmt]]) -> Unset {
        var out = Unset()
        for b in blocks {
            let end = unsetAfter(b)
            out = Unset(falls: out.falls || end.falls, returns: out.returns || end.returns)
        }
        return out
    }

    func unsetAfter(statement s: Stmt) -> Unset {
        if isSelfInit(s) {
            return Unset()
        }
        switch s.kind {
        case .assign(let target, "=", _):
            return Unset(falls: !isSelf(target))
        case .returnStmt:
            return Unset(falls: false, returns: true)
        case .ifStmt(_, let then, let els):
            if let e = els {
                return unsetAfter(any: [then, e])
            }
            return Unset(falls: true, returns: unsetAfter(then).returns)
        case .guardStmt(_, let b), .whileStmt(_, let b), .forRange(_, _, _, _, let b), .forEach(_, _, _, let b):
            return Unset(falls: !stmtReturns(s), returns: unsetAfter(b).returns)
        case .block(let b), .repeatWhile(let b, _):
            return unsetAfter(b)
        case .switchStmt(_, let cases):
            return unsetAfter(any: cases.map { $0.body })
        case .doCatch(let body, let catches):
            return unsetAfter(any: [body] + catches.map { $0.body })
        case .labeled(_, let body):
            return unsetAfter(statement: body)
        default:
            return Unset(falls: !stmtReturns(s))
        }
    }
}

extension Checker {
    // The declared type that `t` is, or what holds the members that
    // extensions add to the built-in type `t`.
    func memberOwner(_ t: Ty) -> String? {
        switch t {
        case .named(let n):
            return n
        default:
            return extendedName(t)
        }
    }

    // Whether extensions add to a built-in type.
    var extended: Bool {
        return !extendedTypes.isEmpty
    }

    // What holds the members that extensions add to the built-in type `t`.
    // For a generic one, only `instantiateExtended` makes that.
    func extendedName(_ t: Ty) -> String? {
        if !extended {
            return nil
        }
        if let n = extendableName(t) {
            return extendedTypes.contains(n) ? n : nil
        }
        if extendedGenerics.isEmpty || genericParts(t) == nil {
            return nil
        }
        let n = instanceName(t)
        return builtinInstances[n] != nil ? n : nil
    }

    // Makes what `extendedName` finds for a generic built-in type `t`, if
    // the program extends that.
    mutating func instantiateExtended(_ t: Ty) throws {
        if extendedGenerics.isEmpty || hasUnknown(t) {
            return
        }
        guard let parts = genericParts(t), let d = extendedGenerics[parts.0] else {
            return
        }
        if builtinInstances[instanceName(t)] == nil {
            do {
                _ = try typeInstance(parts.0, parts.1, d, nil, t)
            } catch let error as CheckError {
                // `func chunked() -> [[Element]]` works with arrays of its
                // arrays, and so on: those at some depth go without it.
                if !error.message.contains(tooDeep) {
                    throw error
                }
            }
        }
    }

    // `Optional<Int>` in `.unit` where an `Int?` is wanted, if an extension of
    // `Optional` has it: `Int.unit` is another one.
    mutating func optionalWith(_ name: String, _ expected: Ty?) throws -> Expr? {
        guard let t = expected, optionalInner(t) != nil, extendedGenerics["Optional"] != nil else {
            return nil
        }
        try instantiateExtended(t)
        guard let n = memberOwner(t), let info = structs[n],
            staticMember(n, name) != nil || info.staticMethods.contains(where: { $0.name == name })
        else {
            return nil
        }
        return Expr.name(n).placed(access.nameAt, end: access.nameAt)
    }

    // The type of `self` in the members of the type `n`.
    func selfTypeOf(_ n: String) -> Ty {
        return builtinSelf(n) ?? .named(n)
    }

    // The built-in type whose extensions' members `n` holds.
    func builtinSelf(_ n: String) -> Ty? {
        return extended ? extendable(n) ?? builtinInstances[n] : nil
    }

    // The type `n` without its type arguments, if it stands for a built-in
    // type.
    func declaredName(_ n: String) -> String {
        return builtinInstances.isEmpty || builtinInstances[n] == nil ? n : genericBase(n)
    }

    // Whether the extended built-in type `t` conforms to `p` because an
    // extension says so.
    func extensionConforms(_ t: Ty, _ p: String) -> Bool {
        if let parts = genericParts(t) {
            return extendedGenerics[parts.0] != nil && extensionMeets(parts.0, parts.1, p)
        }
        guard let n = extendedName(t), let ps = conformances[n] else {
            return false
        }
        return ps.contains(p)
    }

    // The type of the built-in property `name` of the type `t`.
    func builtinProperty(_ t: Ty, _ name: String) -> Ty? {
        switch t {
        case .array(let e):
            switch name {
            case "count":
                return .int
            case "isEmpty":
                return .bool
            case "first", "last":
                return .optional(e)
            case "span":
                return .named("Span<\(swiftTypeName(e))>")
            case "description":
                return .string
            default:
                return nil
            }
        case .dict(let k, let v):
            switch name {
            case "count":
                return .int
            case "isEmpty":
                return .bool
            case "keys":
                return .array(k)
            case "values":
                return .array(v)
            case "description":
                return .string
            default:
                return nil
            }
        case .optional:
            return nil
        case .pointer(let to, _):
            return name == "pointee" ? to : nil
        default:
            if name == "description" {
                return .string
            }
        }
        if same(t, .sized("Float")) {
            let found = builtinProperty(.double, name)
            return name == "magnitude" ? t : name == "bitPattern" ? .sized("UInt32") : found
        }
        switch t {
        case .string:
            return stringProperty(name)
        case .character:
            if !characterProperties.contains(name) {
                return nil
            }
            switch name {
            case "asciiValue":
                return .optional(.sized("UInt8"))
            case "wholeNumberValue":
                return .optional(.int)
            case "unicodeScalars":
                return .array(.named("Unicode.Scalar"))
            default:
                return .bool
            }
        case .double:
            if !doubleProperties.contains(name) {
                return nil
            }
            switch name {
            case "magnitude":
                return .double
            case "sign":
                return .named("FloatingPointSign")
            case "bitPattern":
                return .sized("UInt64")
            default:
                return .bool
            }
        default:
            return isInteger(t) && integerProperties.contains(name) ? .int : nil
        }
    }

    func stringProperty(_ name: String) -> Ty? {
        switch name {
        case "count":
            return .int
        case "isEmpty":
            return .bool
        case "first", "last":
            return .optional(.character)
        case "utf8":
            return .array(.sized("UInt8"))
        case "unicodeScalars":
            return .array(.named("Unicode.Scalar"))
        case "startIndex", "endIndex":
            return .named("__StringIndex")
        case "capitalized":
            return foundation ? .string : nil
        default:
            return nil
        }
    }

    // Whether the sequence `n` gets the method `name` from an array.
    func isSequenceMethod(_ n: String, _ name: String, _ args: [Arg]) -> Bool {
        if pipeMethods.contains(name) && sequenceThrows(n) != nil {
            return !namesMethod(n, name, false)
        }
        return (sequenceMethods.contains(name) || arraySequenceMethods.contains(name)) && sequenceIterator(n) != nil
            && !hasMethod(n, name, args)
    }

    // Whether `n` has a method `name` of its own, which may take a closure.
    // (`{ ... }` is not for the `contains(_:)` of a range or a set.)
    func namesMethod(_ n: String, _ name: String, _ closure: Bool) -> Bool {
        let hides = closure && name == "contains"
        return structs[n]!.methods.contains(where: { $0.name == name && !(hides && $0.labels.first != "where") })
            || (genericMethods[n] ?? []).contains(where: {
            $0.decl.name == name && !(hides && $0.decl.params.first?.label != "where")
        })
    }

    // Whether `n` has a method `name` of its own that the labels (and
    // closures) in `args` fit.
    func hasMethod(_ n: String, _ name: String, _ args: [Arg]) -> Bool {
        if !namesMethod(n, name, !args.isEmpty && isClosureArg(args[0].value)) {
            return false
        }
        for m in structs[n]!.methods where m.name == name {
            var optional: [Bool] = []
            var takes: [Bool] = []
            for k in 0..<m.labels.count {
                optional.append(k < m.defaults.count && m.defaults[k] != nil)
                let t = m.params[k]
                takes.append(!isNumeric(t) && !same(t, .string) && !same(t, .bool) && !display(t).contains("KeyPath<"))
            }
            if argumentsFit(args, m.labels, optional, takes) {
                return true
            }
        }
        for m in genericMethods[n] ?? [] where m.decl.name == name {
            let ps = m.decl.params
            if argumentsFit(args, ps.map { $0.label ?? "" }, ps.map { $0.defaultValue != nil }, ps.map { !namesKeyPath($0.type) }) {
                return true
            }
        }
        return false
    }

    func namesKeyPath(_ t: TypeRef) -> Bool {
        if case .generic(let n, _) = t.kind {
            return n.hasSuffix("KeyPath")
        }
        return false
    }

    // Whether `args` fit parameters with these labels, which may have a
    // default value or take a closure.
    func argumentsFit(_ args: [Arg], _ labels: [String], _ optional: [Bool], _ takes: [Bool]) -> Bool {
        var next = 0
        for k in 0..<labels.count {
            if next < args.count {
                let label = args[next].label
                let fits = isClosureArg(args[next].value) ? takes[k] && (label.isEmpty || label == labels[k]) : label == labels[k]
                if fits {
                    next += 1
                    continue
                }
            }
            if !optional[k] {
                return false
            }
        }
        return next == args.count
    }

    // The library's version of a sequence's method that stops as soon as it
    // knows enough: the sequence may go on forever.
    func endingSequenceMethod(_ name: String, _ args: [Arg]) -> String? {
        if name == "dropFirst" && args.count < 2 {
            return "__Sequence_dropFirst"
        }
        guard args.count == 1 else {
            return nil
        }
        let label = args[0].label
        let closure = isClosureArg(args[0].value)
        switch name {
        case "prefix":
            if label == "while" || (label.isEmpty && closure) {
                return "__Sequence_prefixWhile"
            }
            return label.isEmpty ? "__Sequence_prefix" : nil
        case "first":
            return label == "where" || label.isEmpty ? "__Sequence_firstWhere" : nil
        case "allSatisfy":
            return label.isEmpty ? "__Sequence_allSatisfy" : nil
        case "contains":
            if label == "where" || (label.isEmpty && closure) {
                return "__Sequence_containsWhere"
            }
            return label.isEmpty ? "__Sequence_contains" : nil
        default:
            return nil
        }
    }

    // Whether `e` is `xs.lazy.map { ... }`, perhaps with more steps between.
    func stepsLazily(_ e: Expr) -> Bool {
        guard case .call(.method(let base, let name), _) = e.kind,
            ["map", "filter", "compactMap", "flatMap"].contains(name)
        else {
            return false
        }
        var from = base
        while true {
            switch from.kind {
            case .member(_, let n) where n == "lazy":
                return true
            case .call(.method(let x, let n), _):
                if !["map", "filter", "compactMap", "flatMap", "prefix", "dropFirst", "drop", "reversed"].contains(n) {
                    return false
                }
                from = x
            default:
                return false
            }
        }
    }

    // `xs.lazy` as a call of the library's `__tsLazy(xs)`.
    mutating func lazyCall(_ t: Ty, _ base: Expr) -> (Callee, [Arg])? {
        var isSequence = builtinElement(t) != nil
        if case .named(let n) = t, sequenceIterator(n) != nil {
            isSequence = fieldNamed(structs[n]!, "lazy") == nil && !namesMethod(n, "lazy", false)
        }
        guard isSequence, libraryTypes["LazySequence"] != nil else {
            return nil
        }
        return (.name("__tsLazy"), [unlabeled(checked(t, base))])
    }

    // Whether `n` stands for a built-in type to which the library gives a
    // method `name`.
    func isLibraryMethod(_ n: String, _ name: String) -> Bool {
        guard let t = builtinSelf(n) else {
            return false
        }
        return libraryPrefixes(t).contains { memberFuncs["__\($0)_\(name)"] != nil }
    }

    // A property of `self` by its name alone that is no declared one:
    // `indices` is `self.indices`.
    func withOwnMember(_ e: Expr) -> Expr {
        guard case .name(let n) = e.kind, let s = selfType, structs[s] != nil, lookupNear(n) == nil else {
            return e
        }
        if n == "hashValue" ? !isHashable(selfTypeOf(s)) : builtinSelf(s) == nil || !isLibraryMethod(s, "get_" + n) {
            return e
        }
        return Expr.member(Expr.selfRef.placed(e.at, end: e.end), n).placed(e.at, end: e.end)
    }

    // Whether the built-in type called `n` has a method `name` by itself.
    func isBuiltinMethod(_ n: String, _ name: String) -> Bool {
        switch declaredName(n) {
        case "String":
            return stringMethods.contains(name) || (sequenceMethods.contains(name) && name != "joined")
                || (foundation && foundationMethods.contains(name))
        case "Array":
            return arrayMethods.contains(name) || sequenceMethods.contains(name)
                || ["last", "lastIndex", "randomElement", "shuffle"].contains(name)
        case "Dictionary":
            return dictionaryMethods.contains(name)
        case "Optional":
            return name == "map" || name == "flatMap" || name == "take"
        case "Character":
            return name == "uppercased" || name == "lowercased"
        case "Bool":
            return name == "toggle"
        case "UnsafePointer", "UnsafeMutablePointer":
            return name == "initialize" || name == "deallocate" || name == "advanced"
        case "Double", "Float":
            return ["rounded", "squareRoot", "truncatingRemainder"].contains(name)
        default:
            return numericByName(n) != nil && ["isMultiple", "signum", "quotientAndRemainder"].contains(name)
        }
    }

    // Whether `sig` only stands for a built-in member of the type `n`.
    func isForwarded(_ n: String, _ sig: Sig) -> Bool {
        if forwarded.isEmpty {
            return false
        }
        let kind = sig.name == "init" ? "init" : sig.kind
        return forwarded.contains("\(declaredName(n)) \(kind) \(sig.name)(\(labelsText(sig.labels)))")
    }

    // Whether the expression being checked can use what extensions add to a
    // built-in type. The library only knows the built-in members.
    var usesExtensions: Bool {
        return extended && access.isUser(access.at)
    }

    // Whether a call with these labels can mean one of those. In the library,
    // only `T(from: decoder)` and `x.encode(to: encoder)` can.
    func callsExtensions(_ labels: [String]) -> Bool {
        return extended && (access.isUser(access.at) || labels == ["from"] || labels == ["to"])
    }

    // The getter of the property `field` that an extension adds to `t`.
    mutating func extensionGetter(_ t: Ty, _ field: String) throws -> Sig? {
        let ofIndex = extended && isDictionary(t) && (field == "startIndex" || field == "endIndex")
        // (`regex_builder.swift` makes regular expressions of text.)
        let ofRegex = extended && (field == "regex" || field == "__part")
        if !usesExtensions && !ofIndex && !ofRegex {
            return nil
        }
        try instantiateExtended(t)
        guard let n = extendedName(t), let g = getterNamed(n, field), !isForwarded(n, g) else {
            return nil
        }
        return g
    }

    // Whether an extension declares the static property `name` of the
    // built-in type called `n`.
    func hasStatic(_ n: String, _ name: String) -> Bool {
        return usesExtensions && extendedTypes.contains(n) && structs[n] != nil && staticMember(n, name) != nil
            && !structs[n]!.staticGetters.contains(where: { $0.name == name && isForwarded(n, $0) })
    }

    // Whether one of `sigs` accepts the arguments.
    mutating func accepts(_ sigs: [Sig], _ args: [Arg]) throws -> Bool {
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        for s in sigs {
            do {
                try checkArgs(args, s)
                return true
            } catch let u as Unsupported {
                throw u
            } catch {
                continue
            }
        }
        return false
    }

    // Whether an extension declares a method `name` for the built-in type
    // called `n`.
    func declares(_ n: String, _ name: String) -> Bool {
        if let d = extendedGenerics[n] {
            return d.body.methods.contains(where: { $0.name == name })
        }
        return structs[n]!.methods.contains(where: { $0.name == name })
            || (genericMethods[n] ?? []).contains(where: { $0.decl.name == name && $0.decl.kind != "static" })
    }

    // Whether `t`, the type of a parameter of `f`, is for regular expressions.
    func takesRegex(_ f: FuncDecl, _ t: TypeRef) -> Bool {
        switch t.kind {
        case .generic(let n, _): return n == "Regex"
        case .name(let n): return f.generics.contains { $0.name == n && $0.constraints.contains("RegexComponent") }
        default: return false
        }
    }

    // Whether `e` can be a `t` if that is one of the parameters `generics`.
    mutating func fitsConstraints(_ owner: String, _ e: Expr, _ t: TypeRef, _ generics: [GenericParam]) throws -> Bool {
        guard case .name(let n) = t.kind, let g = generics.first(where: { $0.name == n }), !g.constraints.isEmpty,
            !isImplicitMember(e), let given = try? expr(e, nil), !hasUnknown(given)
        else {
            return true
        }
        if !g.constraints.allSatisfy({ conforms(given, $0) }) {
            return false
        }
        // `where C.Element == Element`
        for r in g.assocReqs {
            guard case .same(let m, let at, let written) = r, !m.isEmpty, let have = try? memberType(given, m, at) else {
                continue
            }
            let saved = typeParams
            typeParams = typeMembers[owner]?.params ?? [:]
            let found = try? resolve(written)
            typeParams = saved
            guard let want = found, hasUnknown(want) || same(want, have) else {
                return false
            }
        }
        return true
    }

    // Whether a `t` is a regular expression, and not a text.
    func isRegex(_ t: Ty) -> Bool {
        guard case .named(let n) = t else {
            return false
        }
        return n.hasPrefix("Regex<") || (!isSubstring(t) && conformsTo(n, "RegexComponent"))
    }

    // Checks `x.f(...)` where an extension of `x`'s built-in type declares
    // a method `f` for these arguments, or returns nil.
    mutating func extensionCall(
        _ recv: Expr, _ name: String, _ args: [Arg], _ labels: [String], _ expected: Ty?
    ) throws -> Ty? {
        let ofIndex = (name == "index" || name == "distance") && !callsExtensions(labels)
        if !callsExtensions(labels) && ((name != "write" && !ofIndex) || !extended) {
            return nil
        }
        if !extendedTypes.contains(where: { declares($0, name) }) {
            return nil
        }
        let saved = access.recording
        access.recording = false
        let t = try? expr(recv, nil)
        access.recording = saved
        guard let rt = t else {
            return nil
        }
        try instantiateExtended(rt)
        guard let n = extendedName(rt), declares(n, name), !ofIndex || isDictionary(rt) else {
            return nil
        }
        if isBuiltinMethod(n, sourceMember(name)) || isLibraryMethod(n, sourceMember(name)) {
            let declared = structs[n]!.methods.filter { $0.name == name }
            let generic = (genericMethods[n] ?? []).filter { $0.decl.name == name && $0.decl.kind != "static" }
            let (all, given) = withMemberDefaults(declared, args, labels)
            let same = declared.filter { $0.labels == given && !isForwarded(n, $0) }
            var fits = false
            for g in generic {
                // (A regular expression, not a text.)
                if let p = g.decl.params.first, takesRegex(g.decl, p.type) {
                    if let a = args.first, let given = try? expr(a.value, nil), isRegex(given) {
                        fits = true
                    }
                    continue
                }
                let filled = withMemberDefaults(genericCandidates(n, name, false), args, labels)
                if paramLabels(g.decl) != given && paramLabels(g.decl) != filled.1 {
                    continue
                }
                // (A closure is for another one than `sorted(by: KeyPath<...>)`.)
                var suits = true
                for (k, a) in all.enumerated() where k < g.decl.params.count {
                    if case .closure = a.value.kind {
                        let p = g.decl.params[k].type
                        var bounded = false
                        if case .name(let n) = p.kind {
                            bounded = g.decl.generics.contains(where: { $0.name == n && !$0.constraints.isEmpty })
                        }
                        // (`split { $0 == 0 }` neither.)
                        suits = suits && !isData(p) && !bounded
                    } else if try !fitsConstraints(n, a.value, g.decl.params[k].type, g.decl.generics) {
                        // (`split(separator: 0)` is for no `C: Collection`.)
                        suits = false
                    }
                }
                fits = fits || suits
            }
            if !fits && !same.isEmpty {
                fits = try accepts(same, all)
            }
            access.recording = saved
            if !fits {
                return nil
            }
        }
        _ = try expr(recv, nil)
        return try memberCall(recv, rt, n, name, args, labels, expected)
    }

    // Checks `s[i]` with a subscript that an extension of `s`'s built-in
    // type `t` declares, or returns nil if none accepts the index.
    mutating func extensionSubscript(_ t: Ty, _ index: Expr) throws -> Sig? {
        if !usesExtensions {
            // Only `d[i]` for an index of a dictionary, or a range of them.
            guard extended, isDictionary(t), let it = try? expr(index, nil), case .named(let name) = it,
                name.contains("__DictionaryIndex<")
            else {
                return nil
            }
        }
        try instantiateExtended(t)
        guard let n = extendedName(t), hasSubscript(n) else {
            return nil
        }
        // (Most indices of dictionaries are keys: what those are need not be
        // tried with the library's subscript again and again.)
        if usesExtensions && isDictionary(t) && takesOnlyIndices(n) {
            switch index.kind {
            case .str, .int, .tuple, .binary:
                return nil
            default:
                guard let it = try? expr(index, nil), case .named(let name) = it, name.contains("__DictionaryIndex<") else {
                    return nil
                }
            }
        }
        let recording = access.recording
        access.recording = false
        defer { access.recording = recording }
        do {
            _ = try userSubscript(n, index)
        } catch let u as Unsupported {
            throw u
        } catch {
            return nil
        }
        access.recording = recording
        let found = try userSubscript(n, index)
        return isForwarded(n, found) ? nil : found
    }

    // Whether the only subscript of the dictionary type `n` is the library's.
    func takesOnlyIndices(_ n: String) -> Bool {
        for g in structs[n]!.getters where isNamed(g.name, "subscript") {
            guard g.params.count == 1, case .named(let name) = g.params[0], name.contains("__DictionaryIndex<") else {
                return false
            }
        }
        return !(genericMethods[n] ?? []).contains { isNamed($0.decl.name, "subscript") }
    }

    // The type whose subscript `x[index]` means, for an `x` of type `t`.
    mutating func subscriptOwner(_ t: Ty, _ index: Expr) throws -> String? {
        if case .named(let n) = t, hasSubscript(n) {
            return n
        }
        return try extensionSubscript(t, index) != nil ? extendedName(t) : nil
    }

    // The index of `s[a..<b]` as a range, for an extension's
    // `subscript(r: Range<Int>)`.
    func rangeIndex(_ index: Expr, _ bounds: [Arg]) -> Expr? {
        if bounds.count != 2 {
            return nil
        }
        let name = bounds[1].label == "through" ? "__tsClosedRange" : "__tsRange"
        return Expr.call(.name(name), withoutLabels(bounds)).placed(like: index)
    }

    // Whether `n(...)`, for the extended built-in type `n`, means an
    // extension's initializer.
    mutating func isExtensionInit(_ n: String, _ args: [Arg], _ labels: [String]) throws -> Bool {
        if !callsExtensions(labels) {
            return false
        }
        let inits = structs[n]!.inits.filter { !isForwarded(n, $0) }
        let (all, given) = withMemberDefaults(inits, args, labels)
        let name = initName(n, given, access.nameAt)
        let same = inits.filter { $0.name == name && $0.labels == given }
        // `Int(x)` is a built-in initializer, too.
        return try !same.isEmpty && (given != [""] || accepts(same, all))
    }
}
