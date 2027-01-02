// A namespace per module, ported from src/modules.rs. The sources of a
// package and of its dependencies are one program, so before type checking
// this pass decides what every name means where it is used:
//
// - a file sees its own module's declarations, and the `public` ones of
//   the modules it imports; its own module's win;
// - what is `private` at the top level belongs to its file;
// - `Module.name` names a declaration of that module (`qualify` makes it
//   one token before parsing);
// - a top-level declaration whose name another module, another file's
//   private one or the library declares too is renamed `name<mark>Module`
//   (or `name<mark>0f<file>`), along with its uses, so that the type
//   checker never sees two of one name. Messages show names without the
//   mark (`plainMessage`);
// - functions of one name in several visible modules stay overloads of each
//   other: a use of them names an entry of `File.overloads`.

// What follows the mark, before the file's number (or the member's place),
// in the name of a declaration that not all of its module sees.
let privateTag = "0f"

// What is before the mark in a name, and after it.
func splitMark(_ name: String) -> (String, String)? {
    if !isMarked(name) {
        return nil
    }
    let chars = Array(name)
    let k = chars.firstIndex(of: renameMark)!
    return (String(chars[..<k]), String(chars[(k + 1)...]))
}

// What the library's types that stand for others are called in Swift.
let shownTypes = [
    ("__UTF8View", "String.UTF8View"), ("__UTF8Part", "Substring.UTF8View"), ("__UTF16View", "String.UTF16View"),
    ("__ScalarView", "String.UnicodeScalarView"), ("__ScalarPart", "Substring.UnicodeScalarView"),
    ("__OwnedSlots<", "UnsafeMutablePointer<"), ("__MutableSlots<", "UnsafeMutablePointer<"), ("__Slots<", "UnsafePointer<"), ("__AnySequence<", "any Sequence<"),
    ("__AnyCollection<", "any Collection<"), ("__AnyElements<", "any IteratorProtocol<"),
]

// `plain` for messages: when they name declarations of one name in several
// modules, `Module.name` tells them apart.
func plainMessage(_ text: String) -> String {
    for (hidden, shown) in shownTypes where text.contains(hidden) {
        return plainMessage(text.components(separatedBy: hidden).joined(separator: shown))
    }
    let parts = text.components(separatedBy: "__Metatype<")
    if parts.count > 1 {
        // `Int.Type`
        var depth = 1
        var last: Character = " "
        var inner = ""
        var rest = ""
        for c in parts[1...].joined(separator: "__Metatype<") {
            if depth == 0 {
                rest.append(c)
                continue
            }
            depth += c == "<" ? 1 : c == ">" && last != "-" ? -1 : 0
            if depth > 0 {
                inner.append(c)
            }
            last = c
        }
        return plainMessage(parts[0] + inner + ".Type" + rest)
    }
    if !isMarked(text) {
        return text
    }
    // Pieces that are words, and what is between them.
    var words: [String] = []
    var last = false
    for c in text {
        let word = isNameCharacter(c) || c == renameMark
        if words.isEmpty || word != last {
            words.append("")
        }
        words[words.count - 1].append(c)
        last = word
    }
    var out = ""
    for w in words {
        guard let mark = splitMark(w) else {
            out += w
            continue
        }
        let (name, module) = mark
        var others = false
        for o in words where o != w {
            if let other = splitMark(o) {
                others = others || other.0 == name
            } else {
                others = others || o == name
            }
        }
        if others, let first = Array(module).first, !isDigit(first) {
            out += module + "."
        }
        out += name
    }
    return out
}

// The names declared at the top level, by module.
func topLevelNames(_ files: [[Token]], _ sources: SourceFiles) -> [String: [String: Bool]] {
    var out: [String: [String: Bool]] = [:]
    for k in 0..<files.count {
        let tokens = files[k]
        var names = out[sources.modules[k]] ?? [:]
        var depth = 0
        for i in 0..<tokens.count {
            let t = tokens[i]
            var declares = false
            switch t.tok {
            case .punct("{"):
                depth += 1
            case .punct("}"):
                depth = max(depth - 1, 0)
            case .punct(let p):
                declares = ["func", "struct", "enum", "let", "var"].contains(p)
            case .ident(let n):
                declares = ["class", "protocol", "typealias", "actor"].contains(n)
            default:
                break
            }
            if declares && depth == 0 && i + 1 < tokens.count {
                let n = identText(tokens[i + 1])
                if !n.isEmpty {
                    names[n] = true
                }
            }
        }
        out[sources.modules[k]] = names
    }
    return out
}

// Turns each `Module.name` into one token, for the modules a file imports
// and its own.
func qualify(_ files: [[Token]], _ sources: SourceFiles) -> [[Token]] {
    if !sources.hasDependencies {
        return files
    }
    let top = topLevelNames(files, sources)
    var out: [[Token]] = []
    for k in 0..<files.count {
        let tokens = files[k]
        // The modules this file can name: those it imports, but for the
        // names it (or its module, at top level) gives to something else.
        var visible: [String: Bool] = [sources.modules[k]: true]
        for i in 0..<tokens.count where isIdentToken(tokens[i], "import") && i + 1 < tokens.count {
            let m = identText(tokens[i + 1])
            if sources.dependencies.contains(m) {
                visible[m] = true
            }
        }
        if let own = top[sources.modules[k]] {
            for m in Array(visible.keys) where own[m] != nil {
                visible[m] = nil
            }
        }
        for i in 0..<tokens.count where i + 1 < tokens.count {
            var declares = false
            switch tokens[i].tok {
            case .punct("let"), .punct("var"), .punct("for"), .punct("func"):
                declares = true
            case .punct("("), .punct(","), .ident:
                // A parameter: `(name: T`, `, name: T`, `label name: T`.
                declares = i + 2 < tokens.count && isPunctToken(tokens[i + 2], ":") && !tokens[i + 1].newlineBefore
            default:
                break
            }
            if declares {
                visible[identText(tokens[i + 1])] = nil
            }
        }
        out.append(joinQualified(tokens, top, visible, sources))
    }
    return out
}

func joinQualified(
    _ tokens: [Token], _ top: [String: [String: Bool]], _ visible: [String: Bool], _ sources: SourceFiles
) -> [Token] {
    var out: [Token] = []
    for t in tokens {
        if case .str(let parts) = t.tok {
            var joined: [Part] = []
            for p in parts {
                if case .interp(let inner) = p {
                    joined.append(.interp(joinQualified(inner, top, visible, sources)))
                } else {
                    joined.append(p)
                }
            }
            out.append(Token(tok: .str(joined), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at,
                end: t.end))
            continue
        }
        // `module` `.` was pushed, and `t` is the name after it.
        let n = out.count
        let name = identText(t)
        if !name.isEmpty && n >= 2 && isPunctToken(out[n - 1], ".") && !(n >= 3 && isPunctToken(out[n - 3], ".")) {
            let m = out[n - 2]
            let module = identText(m)
            if visible[module] != nil, let names = top[module], names[name] != nil {
                out.removeLast()
                out.removeLast()
                sources.joinedEnds[m.at] = t.end
                out.append(
                    Token(
                        tok: .ident("\(name)\(renameMark)\(module)"), newlineBefore: m.newlineBefore,
                        spaceBefore: m.spaceBefore, at: m.at, end: t.end))
                continue
            }
        }
        out.append(t)
    }
    return out
}

// The name of a declaration, or "" for a statement or an extension.
func declaredName(_ item: Item) -> String {
    switch item {
    case .protocolDecl(let p):
        return p.name
    case .typeAlias(let n, _, _):
        return n
    default:
        return itemName(item)
    }
}

// Where an item's name is, or a statement starts.
func itemPlace(_ item: Item) -> Int {
    switch item {
    case .function(let f):
        return f.nameAt
    case .typeAlias(_, _, let at):
        return at
    case .statement(let s):
        return s.at
    case .typeDecl(let d), .extensionDecl(let d):
        return d.nameAt
    case .enumDecl(let d):
        return d.nameAt
    case .protocolDecl(let p):
        return p.nameAt
    }
}

// The tokens of each of a program's files, whose texts are `chars`.
func fileTokens(_ chars: [Character], _ sources: SourceFiles, _ conditions: Conditions = Conditions()) throws
    -> [[Token]]
{
    var known = conditions
    known.modules = sources.dependencies
    var tokens: [[Token]] = []
    let starts = sources.starts
    let operators = DeclaredOperators(chars)
    for k in 0..<starts.count {
        // (A line break separates the files.)
        let end = k + 1 < starts.count ? starts[k + 1] - 1 : chars.count
        var lexer = Lexer(src: chars, end: end, pos: starts[k], inner: false, operators: operators)
        tokens.append(try lexer.run())
    }
    for k in 0..<tokens.count {
        tokens[k] = try resolveConditions(tokens[k], known)
    }
    return tokens
}

// Parses a program's files, whose tokens are `all` (see `fileTokens`), and
// resolves their names. `names` are the files' names: only `main.swift` may
// hold top-level code (see `moduleFile`).
func parseProgram(
    _ names: [String], _ chars: [Character], _ sources: SourceFiles, _ library: Library, _ all: [[Token]]
) throws -> File {
    var plain = all
    let tests = try expandTests(&plain, names, chars, sources.starts)
    let qualified = qualify(plain, sources)
    for file in qualified {
        try TokenRules(tokens: file).check()
    }
    let (tokens, operators) = try resolveOperators(qualified)
    var files: [File] = []
    for k in 0..<tokens.count {
        let source = SourceText(names[k], chars, sources.starts[k])
        files.append(try parseTokens(tokens[k], sources.dependencies, source, operators))
    }
    sources.names = names
    sources.lines = [0]
    for k in 0..<chars.count where chars[k] == "\n" {
        sources.lines.append(k + 1)
    }
    var file = try moduleFile(names, try resolveNames(files, sources, library))
    file.sources = sources
    file.tests = tests.all
    return try withEntry(file)
}

// A top-level declaration.
struct TopDecl {
    let isFunc: Bool
    var level: AccessLevel
    // What the type checker knows it by.
    let real: String

    var isPublic: Bool {
        return !level.isBelow(.everywhere)
    }
}

// A top-level name found in a file.
struct FoundName {
    let file: Int
    let name: String
    let isFunc: Bool
    let level: AccessLevel
}

// What the pass knows about a type (or protocol).
struct TypeNames {
    // Members usable without `self.`, generic parameters and associated
    // types.
    var members: [String: Bool] = [:]
    // The superclass, protocols, and inherited protocols.
    var parents: [String] = []
}

// A nested type: the file that declares it, and its level.
struct NestedType {
    let file: Int
    let level: AccessLevel
}

func isNameStart(_ name: String) -> Bool {
    guard let c = name.first else {
        return false
    }
    return c.isLetter || c == "_"
}

// Whether the type `ty` is `outer` or nested in it.
func isInside(_ ty: String, _ outer: String) -> Bool {
    return ty == outer || ty.hasPrefix(outer + ".")
}

// The error for using `name`, which has this level, at `place`.
// `module` is the one that declares it.
func inaccessible(_ name: String, _ level: AccessLevel, _ place: Int, _ module: String?) -> CheckError {
    let error = CheckError(message: "'\(name)' is inaccessible due to '\(level.word)' protection level", at: place)
    if level == .ownType && module != nil {
        return error.noted(
            "'\(name)' can only be used in the type it is declared in and that type's extensions in the same file")
    }
    if level.isBelow(.ownModule) {
        return error.noted("'\(name)' can only be used in the file it is declared in")
    }
    return error.noted("'\(name)' is declared in module '\(module ?? "")' without 'public'")
}

// Whether a declaration of `name` must be renamed because the library has
// one: the library's own code uses that, and functions are overloads of the
// library's. (Nor may a type of the program stand for the associated types
// that the library's protocols name.)
func hidesLibrary(_ name: String, _ library: [String: Bool]) -> Bool {
    switch name {
    case "Element", "Index", "Indices", "Iterator", "SubSequence":
        return true
    default:
        break
    }
    return library[name] != nil || isBuiltinFuncName(name)
}

// The names an item declares, and where, if that is not where the item is.
func declaredNames(_ item: Item) -> ([String], [Int]) {
    switch item {
    case .extensionDecl:
        return ([], [])
    case .statement(let s):
        switch s.kind {
        case .varDecl(_, let n, _, _):
            return ([n], s.namesAt)
        case .tupleDecl(_, let ns, _):
            return (ns, s.namesAt)
        default:
            return ([], [])
        }
    case .function(let f):
        return ([f.name], [])
    default:
        return ([declaredName(item)], [])
    }
}

// Resolves the names in the files of a program. Without dependencies,
// private declarations and names the library's types have too, there is one
// namespace, and nothing to do.
func resolveNames(_ files: [File], _ sources: SourceFiles, _ library: Library) throws -> [File] {
    var restricted = false
    for f in files {
        for (_, m) in f.access where m.isRestricted {
            restricted = true
        }
    }
    if files.isEmpty {
        return files
    }
    var out = files
    let known = library.names
    var clash = false
    for f in files {
        for item in f.items {
            for n in declaredNames(item).0 where hidesLibrary(n, known) {
                clash = true
            }
        }
    }
    if sources.hasDependencies || restricted || clash {
        out = try Resolver(files, sources, known).program(files)
    }
    out[0].sources = sources
    return out
}

// At the end of the name of a set of functions, for those of them that the
// type checker does not know itself.
let ownFunctions = "o"

final class Resolver {
    let sources: SourceFiles
    let library: [String: Bool]
    // Top-level declarations by module and name, but for those private to a
    // file.
    var decls: [String: [String: TopDecl]] = [:]
    // The real names of those.
    var reals: [String: Bool] = [:]
    // The private ones by file, and where they are named.
    var hidden: [[String: TopDecl]] = []
    var hiddenAt: [Int: Bool] = [:]
    // The dependencies each file imports.
    var imports: [[String: Bool]] = []
    // Types, and nested types, by their real names.
    var types: [String: TypeNames] = [:]
    var nested: [String: NestedType] = [:]
    // The names in `File.overloads`, by the functions they stand for.
    var sets: [String: String] = [:]
    var overloads: [String: [Overload]] = [:]
    // Where the walk is.
    var module = ""
    var file = 0
    // The enclosing types' real names, innermost last.
    var owners: [String] = []
    // Local variables, functions and generic parameters.
    var scopes: [[String: Bool]] = [[:]]
    // Only gives these names new ones (see `renamed`).
    var renames: [String: String]? = nil
    var seen = Mentions()
    // Whether `self` is a type.
    var inStatic = false

    init(_ files: [File], _ sources: SourceFiles, _ library: [String: Bool]) {
        self.sources = sources
        self.library = library
        for f in files {
            var names: [String: Bool] = [:]
            for m in f.moduleImports {
                names[m] = true
            }
            imports.append(names)
        }
        collect(files)
    }

    init(_ renames: [String: String]) {
        sources = SourceFiles(starts: [])
        library = [:]
        self.renames = renames
    }

    // The top-level declarations, with their real names.
    func collect(_ files: [File]) {
        var found: [FoundName] = []
        var own: [FoundName] = []
        for k in 0..<files.count {
            for item in files[k].items {
                let place = itemPlace(item)
                let (names, places) = declaredNames(item)
                let isFunc = isFunction(item)
                for i in 0..<names.count {
                    // Operators belong to all modules, as in Swift, and a
                    // nested type to the type around it.
                    let n = names[i]
                    if !isNameStart(n) || n == "_" || n.contains(".") {
                        continue
                    }
                    let at = placeAt(places, i) == noPlace ? place : places[i]
                    let level = (files[k].access[at] ?? files[k].access[place] ?? AccessMark()).level
                    let f = FoundName(file: k, name: n, isFunc: isFunc, level: level)
                    if level.isBelow(.ownModule) {
                        own.append(f)
                        hiddenAt[at] = true
                    } else {
                        found.append(f)
                    }
                }
            }
        }
        var modulesOf: [String: [String]] = [:]
        for f in found {
            let m = sources.modules[f.file]
            if !(modulesOf[f.name] ?? []).contains(m) {
                modulesOf[f.name, default: []].append(m)
            }
        }
        for f in found {
            let m = sources.modules[f.file]
            let clash = (m != sources.root && modulesOf[f.name]!.count > 1) || hidesLibrary(f.name, library)
            // Overloads: visible if one is.
            var d = decls[m]?[f.name]
                ?? TopDecl(isFunc: f.isFunc, level: f.level, real: clash ? "\(f.name)\(renameMark)\(m)" : f.name)
            d.level = higher(d.level, f.level)
            var names = decls[m] ?? [:]
            names[f.name] = d
            decls[m] = names
            reals[d.real] = true
        }
        // A file's private names are renamed if any other file, or the rest
        // of the module, declares them too.
        var fileOf: [String: Int] = [:]
        for f in own {
            let before = fileOf[f.name] ?? f.file
            fileOf[f.name] = before == f.file ? f.file : -1
        }
        for _ in files {
            hidden.append([:])
        }
        for f in own {
            var real = f.name
            if let d = decls[sources.modules[f.file]]?[f.name], !(d.isFunc && f.isFunc) {
                // Not overloads: the type checker reports them.
                real = d.real
            } else if modulesOf[f.name] != nil || fileOf[f.name]! < 0 || hidesLibrary(f.name, library) {
                real = "\(f.name)\(renameMark)\(privateTag)\(f.file)"
            }
            var d = hidden[f.file][f.name] ?? TopDecl(isFunc: f.isFunc, level: f.level, real: real)
            d.level = higher(d.level, f.level)
            hidden[f.file][f.name] = d
        }
    }

    func enter(_ k: Int) {
        file = k
        module = sources.modules[k]
    }

    func program(_ files: [File]) throws -> [File] {
        // Headers first: declarations get their real names, and what types
        // inherit is known before any body is looked at.
        var named: [[Item]] = []
        for k in 0..<files.count {
            enter(k)
            var items: [Item] = []
            for item in files[k].items {
                let renamed = try header(item)
                items.append(renamed)
                let name = declaredName(renamed)
                if name.contains("."), !isFunction(renamed) {
                    let level = (files[k].access[itemPlace(item)] ?? AccessMark()).level
                    nested[name] = NestedType(file: k, level: level)
                }
            }
            named.append(items)
        }
        var out = files
        for k in 0..<files.count {
            enter(k)
            var items: [Item] = []
            for item in named[k] {
                items.append(try self.item(item))
            }
            out[k].items = items
        }
        for k in 0..<files.count {
            enter(k)
            for i in 0..<out[k].uncheckedSendable.count {
                out[k].uncheckedSendable[i] = try itemName(out[k].uncheckedSendable[i], out[k].uncheckedAt[i])
            }
            for i in 0..<out[k].finalClasses.count {
                out[k].finalClasses[i] = try itemName(out[k].finalClasses[i], out[k].finalAt[i])
            }
            for i in 0..<out[k].exposed.count {
                out[k].exposed[i] = try itemName(out[k].exposed[i], out[k].exposedAt[i])
            }
            for i in 0..<out[k].cdecls.count {
                out[k].cdecls[i].function = try itemName(out[k].cdecls[i].function, out[k].cdecls[i].at)
            }
        }
        if !out.isEmpty {
            out[0].overloads = overloads
        }
        return out
    }

    func isFunction(_ item: Item) -> Bool {
        if case .function = item {
            return true
        }
        return false
    }

    // The real name of an item declared as `name`: a top-level name of this
    // module, or `Outer.Inner`, where an extension may have put `Inner` into
    // another module's type.
    func itemName(_ name: String, _ place: Int) throws -> String {
        let (first, rest) = splitFirstDot(name)
        let shared = decls[module]?[first]
        let own = hidden[file][first]
        if let d = hiddenAt[place] != nil ? own ?? shared : shared ?? own {
            return d.real + rest
        }
        return (try find(first, place, true) ?? first) + rest
    }

    func header(_ item: Item) throws -> Item {
        switch item {
        case .typeDecl(let d):
            var new = d
            new.name = try itemName(d.name, d.nameAt)
            var parents = d.conforms
            var places = d.conformsAt
            if let s = d.superclass {
                parents.append(s)
                places = placesFor(d.conforms, places) + [d.superclassAt]
            }
            record(new.name, parents, places, d.generics, d.body)
            return .typeDecl(new)
        case .enumDecl(let d):
            var new = d
            new.name = try itemName(d.name, d.nameAt)
            var parents = d.conforms
            var places = d.conformsAt
            if let r = d.rawType, case .name(let n) = r.kind {
                parents.append(n)
                places = placesFor(d.conforms, places) + [r.at]
            }
            record(new.name, parents, places, d.generics, d.body)
            for c in d.body.cases {
                types[new.name]!.members[c.name] = true
            }
            types[new.name]!.members["rawValue"] = true
            types[new.name]!.members["allCases"] = true
            return .enumDecl(new)
        case .protocolDecl(let p):
            var new = p
            new.name = try itemName(p.name, p.nameAt)
            var body = TypeBody()
            body.methods = p.funcs
            record(new.name, p.parents, p.parentsAt, [], body)
            for x in p.props {
                types[new.name]!.members[x.name] = true
            }
            for x in p.assoc {
                types[new.name]!.members[x.name] = true
            }
            return .protocolDecl(new)
        case .extensionDecl(let d):
            var new = d
            new.name = try typeName(d.name, d.nameAt, end: d.nameEnd)
            record(new.name, d.conforms, d.conformsAt, [], d.body)
            return .extensionDecl(new)
        case .typeAlias(let n, let t, let at):
            let real = try itemName(n, at)
            // An alias in a type is found there.
            nest(real)
            return .typeAlias(real, t, at)
        case .function(let f):
            var new = f
            new.name = try itemName(f.name, f.nameAt)
            return .function(new)
        case .statement(let s):
            switch s.kind {
            case .varDecl(let mutable, let n, let t, let e):
                return .statement(rebuilt(s, .varDecl(mutable, try itemName(n, placeAt(s.namesAt, 0)), t, e)))
            case .tupleDecl(let mutable, let ns, let e):
                var names: [String] = []
                for i in 0..<ns.count {
                    names.append(ns[i] == "_" ? "_" : try itemName(ns[i], placeAt(s.namesAt, i)))
                }
                return .statement(rebuilt(s, .tupleDecl(mutable, names, e)))
            default:
                return item
            }
        }
    }

    func placesFor(_ names: [String], _ places: [Int]) -> [Int] {
        var out: [Int] = []
        for k in 0..<names.count {
            out.append(placeAt(places, k))
        }
        return out
    }

    // Makes `Outer.Inner` a member of `Outer`.
    func nest(_ name: String) {
        if let parts = splitLastDot(name) {
            types[parts[0], default: TypeNames()].members[parts[1]] = true
        }
    }

    func record(_ name: String, _ parents: [String], _ places: [Int], _ generics: [GenericParam], _ body: TypeBody) {
        nest(name)
        var info = types[name] ?? TypeNames()
        for k in 0..<parents.count {
            // Errors here come again, in source order, from the walk.
            info.parents.append((try? typeName(parents[k], placeAt(places, k))) ?? parents[k])
        }
        for g in generics {
            info.members[g.name] = true
        }
        for f in body.fields {
            info.members[f.name] = true
        }
        for m in body.methods {
            info.members[m.name] = true
        }
        for s in body.statics {
            info.members[s.name] = true
        }
        types[name] = info
    }

    // Whether type `ty` has a member `name`, its own or inherited.
    func hasMember(_ ty: String, _ name: String) -> Bool {
        var seen: [String] = []
        var left = [ty]
        while let t = left.popLast() {
            if seen.contains(t) {
                continue
            }
            seen.append(t)
            if let info = types[t] {
                if info.members[name] != nil {
                    return true
                }
                left += info.parents
            }
        }
        return false
    }

    // Whether an enclosing type may have members from the library that this
    // pass does not know.
    func inLibraryType() -> Bool {
        for o in owners {
            let (first, _) = splitFirstDot(o)
            var seen: [String] = []
            var left = [first]
            while let t = left.popLast() {
                if seen.contains(t) {
                    continue
                }
                seen.append(t)
                if t == "Sequence" || t == "IteratorProtocol" {
                    return true
                }
                left += types[t]?.parents ?? []
            }
            if reals[first] == nil {
                return true
            }
        }
        return false
    }

    func isScoped(_ name: String) -> Bool {
        for s in scopes where s[name] != nil {
            return true
        }
        return false
    }

    // Whether `name` is something nearer than a top-level declaration.
    func isLocal(_ name: String) -> Bool {
        if name == "self" || name == "Self" || name == "super" || isScoped(name) {
            return true
        }
        for owner in owners {
            // The members of the types around a nested type, too.
            var o = owner
            while true {
                if hasMember(o, name) {
                    return true
                }
                guard let parts = splitLastDot(o) else {
                    break
                }
                o = parts[0]
            }
        }
        return false
    }

    // The real name of the top-level declaration `name` means here, or nil
    // to leave it as it is.
    func find(_ name: String, _ place: Int, _ asType: Bool) throws -> String? {
        if let new = renames {
            seen.names = seen.names || name == "Self"
            return isScoped(name) ? nil : new[name]
        }
        // `Module.name`
        if let mark = splitMark(name) {
            let (n, m) = mark
            let own = m == module ? hidden[file][n] : nil
            if let d = own ?? decls[m]?[n] {
                if m != module && !d.isPublic {
                    throw inaccessible(n, d.level, place, m)
                }
                return d.real
            }
            if let level = hiddenIn(m, n) {
                throw inaccessible(n, level, place, nil)
            }
            return nil
        }
        if name.hasPrefix("$") || isLocal(name) {
            return nil
        }
        var own: [TopDecl] = []
        if let d = hidden[file][name] {
            own.append(d)
        }
        if let d = decls[module]?[name] {
            own.append(d)
        }
        for d in own where !d.isFunc {
            return d.real
        }
        var seen: [TopDecl] = []
        var seenIn: [String] = []
        for m in imports[file].keys.sorted() {
            if let d = decls[m]?[name], d.isPublic {
                seen.append(d)
                seenIn.append(m)
            }
        }
        if own.isEmpty && seen.isEmpty {
            if library[name] == nil && !isBuiltinTypeName(name) && !isBuiltinFuncName(name) && !inLibraryType() {
                try missing(name, place)
            }
            return nil
        }
        if !own.isEmpty {
            // Its functions are overloads of other modules' functions, but
            // hide anything else.
            seenIn = seenIn.filter { decls[$0]![name]!.isFunc }
            seen = seen.filter { $0.isFunc }
        } else if seen.count > 1 && seen.contains(where: { !$0.isFunc }) {
            throw CheckError(
                message: asType
                    ? "'\(name)' is ambiguous for type lookup in this context" : "ambiguous use of '\(name)'",
                at: place)
                .noted(all: seenIn.map { "found in module '\($0)': write '\($0).\(name)' to use this one" })
        }
        // The module's own functions are the nearest, the library's the
        // farthest.
        var names: [Overload] = []
        for d in own {
            names.append(Overload(name: d.real, distance: 0, module: module))
        }
        for k in 0..<seen.count {
            names.append(Overload(name: seen[k].real, distance: 1, module: seenIn[k]))
        }
        if !own.isEmpty || seen[0].isFunc, library[name] == true || isBuiltinFuncName(name) {
            names.append(Overload(name: name, distance: 2, module: ""))
        }
        if names.count == 1 {
            return names[0].name
        }
        let key = names.map { "\($0.name) \($0.distance)" }.joined(separator: ",")
        if let set = sets[key] {
            return set
        }
        let set = "\(name)\(renameMark)\(sets.count)"
        sets[key] = set
        overloads[set] = names
        if isBuiltinFuncName(name) {
            // That one the type checker itself knows (see `ownOrBuiltin`).
            overloads[set + ownFunctions] = names.filter { $0.name != name }
        }
        return set
    }

    // Reports `name` if it is only declared where this file cannot see it.
    func missing(_ name: String, _ place: Int) throws {
        if imports[file][name] != nil {
            throw CheckError(message: "expected a member of module '\(name)', as in '\(name).name'", at: place)
        }
        // The module that declares it: one that is imported and one where
        // it is public first.
        var best = ""
        var rank = 4
        for m in decls.keys.sorted() {
            if let d = decls[m]?[name] {
                let r = (imports[file][m] != nil ? 0 : 2) + (d.isPublic ? 0 : 1)
                if r < rank {
                    best = m
                    rank = r
                }
            }
        }
        // One of another file of this module, or, if no other module has
        // any, of theirs.
        var modules = [module]
        if rank == 4 {
            modules += imports[file].keys.sorted()
        }
        for m in modules {
            if let level = hiddenIn(m, name) {
                throw inaccessible(name, level, place, nil)
            }
        }
        if rank == 4 {
            return
        }
        let d = decls[best]![name]!
        // A dependency knows nothing of the package that uses it.
        if best == sources.root {
            throw CheckError(message: "cannot find '\(name)' in scope", at: place)
        }
        if d.isPublic {
            throw CheckError(message: "cannot find '\(name)' in scope", at: place)
                .noted("'\(name)' is declared in module '\(best)': add 'import \(best)' to this file")
        }
        throw inaccessible(name, d.level, place, best)
    }

    // The level of the `name` that some file of `m` keeps to itself.
    func hiddenIn(_ m: String, _ name: String) -> AccessLevel? {
        for k in 0..<hidden.count where sources.modules[k] == m {
            if let d = hidden[k][name] {
                return d.level
            }
        }
        return nil
    }

    // Resolves a type's name, perhaps with nested types: `Outer.Inner`.
    // `end` is where that ends, or `noPlace` if it is one token.
    func typeName(_ name: String, _ place: Int, end: Int = noPlace) throws -> String {
        do {
            return try resolvedTypeName(name, place)
        } catch var e as CheckError {
            e.end = end
            throw e
        }
    }

    func resolvedTypeName(_ name: String, _ place: Int) throws -> String {
        let (first, rest) = splitFirstDot(name)
        if !rest.isEmpty {
            try moduleMember(first, place, String(rest.split(separator: ".")[0]), place)
        }
        let real = (try find(first, place, true) ?? first) + rest
        // A nested type named inside the type around it.
        var full = real
        for o in owners.reversed() where nested["\(o).\(real)"] != nil {
            full = "\(o).\(real)"
            break
        }
        if nested.isEmpty || !full.contains(".") {
            return real
        }
        var path = ""
        for part in full.split(separator: ".") {
            path += (path.isEmpty ? "" : ".") + part
            try nestedType(path, place)
        }
        return real
    }

    // Reports the nested type `name` (a real name) if it cannot be used
    // here.
    func nestedType(_ name: String, _ place: Int) throws {
        guard let t = nested[name] else {
            return
        }
        let parts = splitLastDot(name) ?? ["", name]
        var visible = true
        switch t.level {
        case .everywhere, .overridable:
            break
        case .ownModule, .ownPackage:
            visible = sources.modules[t.file] == module
        case .ownFile:
            visible = t.file == file
        case .ownType:
            visible = t.file == file && owners.contains(where: { isInside($0, parts[0]) })
        }
        if !visible {
            throw inaccessible(parts[1], t.level, place, sources.modules[t.file])
        }
    }

    // `Outer.Inner` for such an expression, or "".
    func path(_ e: Expr) -> String {
        switch e.kind {
        case .name(let n):
            return n
        case .member(let b, let m):
            let p = path(b)
            return p.isEmpty ? "" : "\(p).\(m)"
        default:
            return ""
        }
    }

    // The same for `base.member`, whose `base` has been resolved.
    func nestedMember(_ base: Expr, _ member: String, _ place: Int) throws {
        if nested.isEmpty {
            return
        }
        let p = path(base)
        if !p.isEmpty && !isScoped(splitFirstDot(p).0) {
            try nestedType("\(p).\(member)", place)
        }
    }

    // `m.member`, which `qualify` left alone, is an error if `m` names
    // nothing but an imported module.
    func moduleMember(_ m: String, _ at: Int, _ member: String, _ place: Int) throws {
        if !sources.hasDependencies || isLocal(m) || decls[module]?[m] != nil || library[m] != nil {
            return
        }
        for i in imports[file].keys where decls[i]?[m] != nil {
            return
        }
        if imports[file][m] != nil {
            throw CheckError(message: "module '\(m)' has no member named '\(member)'", at: place)
        }
        if sources.dependencies.contains(m) {
            throw CheckError(message: "cannot find '\(m)' in scope", at: at)
                .noted("'\(m)' is a module: add 'import \(m)' to this file")
        }
    }

    func valueName(_ name: String, _ place: Int) throws -> String {
        return try find(name, place, false) ?? name
    }

    func typeNames(_ names: [String], _ places: [Int], _ other: Int = noPlace) throws -> [String] {
        var out: [String] = []
        for k in 0..<names.count {
            let at = placeAt(places, k)
            out.append(try typeName(names[k], at == noPlace ? other : at))
        }
        return out
    }

    func typeRef(_ t: TypeRef) throws -> TypeRef {
        var kind = t.kind
        switch t.kind {
        case .name(let n):
            kind = .name(try typeName(n, t.at, end: t.end))
        case .optional(let i):
            kind = .optional(try typeRef(i))
        case .array(let i):
            kind = .array(try typeRef(i))
        case .member(let i, let m):
            kind = .member(try typeRef(i), m)
        case .tuple(let labels, let ts):
            kind = .tuple(labels, try typeRefs(ts))
        case .dict(let k, let v):
            let key = try typeRef(k)
            kind = .dict(key, try typeRef(v))
        case .function(let ps, let r, let effects):
            let params = try typeRefs(ps)
            kind = .function(params, try typeRef(r), effects)
        case .generic(let n, let args):
            let real = renames == nil ? try typeName(n, t.at, end: t.end) : n
            kind = .generic(real, try typeRefs(args))
        case .opaque(let ps):
            kind = .opaque(try typeNames(ps, t.namesAt, t.at))
        case .existential(let ps):
            kind = .existential(try typeNames(ps, t.namesAt, t.at))
        }
        return TypeRef(kind: kind, at: t.at, namesAt: t.namesAt, primary: try associated(t.primary), end: t.end)
    }

    func associated(_ all: [AssocReq]) throws -> [AssocReq] {
        var out: [AssocReq] = []
        for r in all {
            switch r {
            case .conforms(let m, let at, let ps):
                out.append(.conforms(m, at, try typeNames(ps, [], at)))
            case .same(let m, let at, let t):
                out.append(.same(m, at, try typeRef(t)))
            case .inherits(let m, let at, let t):
                out.append(.inherits(m, at, try typeRef(t)))
            }
        }
        return out
    }

    func typeRefs(_ ts: [TypeRef]) throws -> [TypeRef] {
        var out: [TypeRef] = []
        for t in ts {
            out.append(try typeRef(t))
        }
        return out
    }

    func maybeType(_ t: TypeRef?) throws -> TypeRef? {
        guard let t = t else {
            return nil
        }
        return try typeRef(t)
    }

    func declare(_ name: String) {
        scopes[scopes.count - 1][name] = true
    }

    func generics(_ gs: [GenericParam]) throws -> [GenericParam] {
        for g in gs {
            declare(g.name)
        }
        var out: [GenericParam] = []
        for g in gs {
            var new = g
            new.constraints = try typeNames(g.constraints, g.constraintsAt, g.at)
            new.assocReqs = try associated(g.assocReqs)
            out.append(new)
        }
        return out
    }

    func requirements(_ all: [TypeRequirement]) throws -> [TypeRequirement] {
        var out: [TypeRequirement] = []
        for r in all {
            var new = r
            if renames != nil {
                new.name = try find(r.name, r.at, true) ?? r.name
            }
            new.protocols = try typeNames(r.protocols, r.protocolsAt, r.at)
            new.same = try maybeType(r.same)
            new.base = try maybeType(r.base)
            out.append(new)
        }
        return out
    }

    func item(_ item: Item) throws -> Item {
        switch item {
        case .typeDecl(let d):
            enterType(d.name)
            defer { leaveType() }
            var new = d
            new.generics = try generics(d.generics)
            if let s = d.superclass, renames == nil || d.superclassArgs.isEmpty {
                new.superclass = try typeName(s, d.superclassAt)
            }
            new.superclassArgs = try typeRefs(d.superclassArgs)
            new.conforms = try typeNames(d.conforms, d.conformsAt, d.nameAt)
            new.body = try members(d.body)
            return .typeDecl(new)
        case .enumDecl(let d):
            enterType(d.name)
            defer { leaveType() }
            var new = d
            new.generics = try generics(d.generics)
            new.conforms = try typeNames(d.conforms, d.conformsAt, d.nameAt)
            new.rawType = try maybeType(d.rawType)
            var cases: [EnumCase] = []
            for c in d.body.cases {
                let payload = try typeRefs(c.payload)
                cases.append(
                    EnumCase(
                        name: c.name, labels: c.labels, payload: payload, defaults: try c.defaults.map { try maybeExpr($0) }, raw: try maybeExpr(c.raw), indirect: c.indirect,
                        at: c.at))
            }
            new.body = try members(d.body)
            new.body.cases = cases
            return .enumDecl(new)
        case .protocolDecl(let p):
            enterType(p.name)
            defer { leaveType() }
            let parents = try typeNames(p.parents, p.parentsAt, p.nameAt)
            var props: [PropReq] = []
            for x in p.props {
                props.append(
                    PropReq(
                        name: x.name, type: try typeRef(x.type), settable: x.settable, isStatic: x.isStatic, at: x.at,
                        setsElsewhere: x.setsElsewhere))
            }
            var assoc: [AssocType] = []
            for x in p.assoc {
                assoc.append(
                    AssocType(
                        name: x.name, constraints: try typeNames(x.constraints, x.constraintsAt, x.at), at: x.at,
                        constraintsAt: x.constraintsAt, standard: try maybeType(x.standard)))
            }
            var body = TypeBody()
            body.methods = p.funcs
            return .protocolDecl(
                ProtocolDecl(
                    name: p.name, parents: parents, funcs: try members(body).methods, props: props, assoc: assoc,
                    nameAt: p.nameAt, parentsAt: p.parentsAt, primary: p.primary, primaryAt: p.primaryAt,
                    wheres: try requirements(p.wheres)))
        case .extensionDecl(let d):
            enterType(d.name)
            defer { leaveType() }
            var new = d
            new.conforms = try typeNames(d.conforms, d.conformsAt, d.nameAt)
            new.requires = try requirements(d.requires)
            if let args = d.arguments {
                new.arguments = try typeRefs(args)
            }
            new.body = try members(d.body)
            return .extensionDecl(new)
        case .typeAlias(let n, let t, let at):
            guard let parts = splitLastDot(n) else {
                return .typeAlias(n, try typeRef(t), at)
            }
            enterType(parts[0])
            defer { leaveType() }
            return .typeAlias(n, try typeRef(t), at)
        case .function(let f):
            return .function(try function(f))
        case .statement(let s):
            switch s.kind {
            case .varDecl(let mutable, let n, let t, let e):
                // Not a local: `header` named it.
                let type = try maybeType(t)
                var new = rebuilt(s, .varDecl(mutable, n, type, try maybeExpr(e)))
                new.branches = try block(s.branches)
                return .statement(new)
            case .tupleDecl(let mutable, let ns, let e):
                return .statement(rebuilt(s, .tupleDecl(mutable, ns, try expr(e))))
            case .guardStmt(let cs, let b):
                // `guard let` declares variables for the rest of the file.
                let body = try block(b)
                let new = try conds(cs)
                for n in scopes[0].keys where decls[module]?[n] == nil {
                    var names = decls[module] ?? [:]
                    names[n] = TopDecl(isFunc: false, level: .ownModule, real: n)
                    decls[module] = names
                    reals[n] = true
                }
                scopes[0] = [:]
                return .statement(rebuilt(s, .guardStmt(new, body)))
            default:
                return .statement(try stmt(s))
            }
        }
    }

    // Inside a type, its own name and generic parameters are in scope.
    func enterType(_ name: String) {
        owners.append(name)
        scopes.append([:])
    }

    func leaveType() {
        owners.removeLast()
        scopes.removeLast()
    }

    func members(_ b: TypeBody) throws -> TypeBody {
        var out = b
        out.fields = []
        for f in b.fields {
            let type = try maybeType(f.type)
            out.fields.append(
                Field(
                    mutable: f.mutable, ownership: f.ownership, name: f.name, type: type,
                    defaultValue: try maybeExpr(f.defaultValue), at: f.at, end: f.end, nameAt: f.nameAt,
                    observed: f.observed, wrapped: f.wrapped))
        }
        out.statics = []
        for s in b.statics {
            let type = try maybeType(s.type)
            out.statics.append(
                StaticDecl(mutable: s.mutable, name: s.name, type: type, value: try expr(s.value), nameAt: s.nameAt))
        }
        out.methods = []
        for m in b.methods {
            out.methods.append(try function(m))
        }
        return out
    }

    func function(_ f: FuncDecl) throws -> FuncDecl {
        scopes.append([:])
        defer { scopes.removeLast() }
        var new = f
        new.generics = try generics(f.generics)
        new.params = []
        for p in f.params {
            var q = p
            q.type = try typeRef(p.type)
            q.defaultValue = try maybeExpr(p.defaultValue)
            new.params.append(q)
        }
        new.ret = try maybeType(f.ret)
        // (`rethrows` is no type.)
        if let t = f.throwsType, case .name("rethrows") = t.kind {
        } else {
            new.throwsType = try maybeType(f.throwsType)
        }
        for p in f.params {
            declare(p.name)
        }
        new.body = try stmts(f.body)
        if renames != nil {
            new.requires = try requirements(f.requires)
        }
        return new
    }

    // Statements in a scope of their own.
    func block(_ b: [Stmt]) throws -> [Stmt] {
        scopes.append([:])
        defer { scopes.removeLast() }
        return try stmts(b)
    }

    // Statements in the current scope.
    func stmts(_ b: [Stmt]) throws -> [Stmt] {
        // Local functions can be used before their declarations.
        for s in b {
            if case .localFunc(let f) = s.kind {
                declare(f.name)
            }
        }
        var out: [Stmt] = []
        for s in b {
            out.append(try stmt(s))
        }
        return out
    }

    func conds(_ cs: [Cond]) throws -> [Cond] {
        var out: [Cond] = []
        for c in cs {
            switch c {
            case .expr(let e):
                out.append(.expr(try expr(e)))
            case .bind(let mutable, let n, let e, let at):
                out.append(.bind(mutable, n, try expr(e), at))
                declare(n)
            case .match(let p, let e):
                let value = try expr(e)
                out.append(.match(try pattern(p), value))
            }
        }
        return out
    }

    func rebuilt(_ s: Stmt, _ kind: StmtKind) -> Stmt {
        return Stmt(kind: kind, at: s.at, namesAt: s.namesAt, end: s.end, branches: s.branches)
    }

    func stmt(_ s: Stmt) throws -> Stmt {
        let branches = try block(s.branches)
        var new = rebuilt(s, try stmtKind(s.kind))
        new.branches = branches
        return new
    }

    func stmtKind(_ s: StmtKind) throws -> StmtKind {
        switch s {
        case .varDecl(let mutable, let n, let t, let e):
            let type = try maybeType(t)
            let value = try maybeExpr(e)
            declare(n)
            return .varDecl(mutable, n, type, value)
        case .tupleDecl(let mutable, let ns, let e):
            let value = try expr(e)
            for n in ns {
                declare(n)
            }
            return .tupleDecl(mutable, ns, value)
        case .assign(let target, let op, let value):
            let to = try expr(target)
            return .assign(to, op, try expr(value))
        case .expr(let e):
            return .expr(try expr(e))
        case .throwStmt(let e):
            return .throwStmt(try expr(e))
        case .returnStmt(let e):
            return .returnStmt(try maybeExpr(e))
        case .ifStmt(let cs, let then, let els):
            scopes.append([:])
            defer { scopes.removeLast() }
            let new = try conds(cs)
            let body = try block(then)
            scopes[scopes.count - 1] = [:]
            guard let b = els else {
                return .ifStmt(new, body, nil)
            }
            return .ifStmt(new, body, try block(b))
        case .guardStmt(let cs, let b):
            let body = try block(b)
            return .guardStmt(try conds(cs), body)
        case .whileStmt(let cs, let b):
            scopes.append([:])
            defer { scopes.removeLast() }
            let new = try conds(cs)
            return .whileStmt(new, try block(b))
        case .repeatWhile(let b, let e):
            let body = try block(b)
            return .repeatWhile(body, try expr(e))
        case .switchStmt(let subject, let cases):
            let value = try expr(subject)
            var out: [SwitchCase] = []
            for c in cases {
                scopes.append([:])
                defer { scopes.removeLast() }
                var patterns: [Pattern] = []
                for p in c.patterns {
                    patterns.append(try pattern(p))
                }
                let test = try maybeExpr(c.guardExpr)
                out.append(SwitchCase(patterns: patterns, guardExpr: test, body: try block(c.body), at: c.at, end: c.end))
            }
            return .switchStmt(value, out)
        case .forRange(let n, let lo, let hi, let inclusive, let b):
            let low = try expr(lo)
            let high = try expr(hi)
            scopes.append([:])
            defer { scopes.removeLast() }
            declare(n)
            return .forRange(n, low, high, inclusive, try stmts(b))
        case .forEach(let ns, let tuple, let e, let b):
            let seq = try expr(e)
            scopes.append([:])
            defer { scopes.removeLast() }
            for n in ns {
                declare(n)
            }
            return .forEach(ns, tuple, seq, try stmts(b))
        case .breakStmt, .continueStmt:
            return s
        case .block(let b):
            return .block(try block(b))
        case .deferStmt(let b):
            return .deferStmt(try block(b))
        case .doCatch(let b, let catches):
            let body = try block(b)
            var out: [CatchClause] = []
            for c in catches {
                let thrown = try maybeType(c.thrown)
                scopes.append([:])
                defer { scopes.removeLast() }
                declare("error")
                let type = try maybeType(c.type)
                var matched: Pattern? = nil
                if let p = c.pattern {
                    matched = try pattern(p)
                }
                let test = try maybeExpr(c.guardExpr)
                out.append(CatchClause(type: type, pattern: matched, guardExpr: test, body: try stmts(c.body), at: c.at,
                    thrown: thrown))
            }
            return .doCatch(body, out)
        case .localFunc(let f):
            declare(f.name)
            return .localFunc(try function(f))
        case .labeled(let l, let inner):
            return .labeled(l, try stmt(inner))
        }
    }

    func pattern(_ p: Pattern) throws -> Pattern {
        var kind = p.kind
        switch p.kind {
        case .wildcard:
            break
        case .bind(_, let n):
            declare(n)
        case .expr(let e):
            kind = .expr(try expr(e))
        case .range(let lo, let hi, let inclusive):
            let low = try expr(lo)
            kind = .range(low, try expr(hi), inclusive)
        case .enumCase(let t, let n, let labels, let subs):
            let real = t.isEmpty ? t : try typeName(t, p.at, end: p.end)
            kind = .enumCase(real, n, labels, try patterns(subs))
        case .optionalSome(let i):
            kind = .optionalSome(try pattern(i))
        case .cast(let i, let t):
            let real = try typeRef(t)
            kind = .cast(try pattern(i), real)
        case .tuple(let ps):
            kind = .tuple(try patterns(ps))
        }
        return Pattern(kind: kind, at: p.at, end: p.end)
    }

    func patterns(_ ps: [Pattern]) throws -> [Pattern] {
        var out: [Pattern] = []
        for p in ps {
            out.append(try pattern(p))
        }
        return out
    }

    func maybeExpr(_ e: Expr?) throws -> Expr? {
        guard let e = e else {
            return nil
        }
        return try expr(e)
    }

    func expr(_ e: Expr) throws -> Expr {
        return Expr(kind: try exprKind(e), at: e.at, nameAt: e.nameAt, end: e.end)
    }

    func exprs(_ es: [Expr]) throws -> [Expr] {
        var out: [Expr] = []
        for e in es {
            out.append(try expr(e))
        }
        return out
    }

    // `base.member`, resolved.
    func baseOf(_ base: Expr, _ member: String, _ place: Int) throws -> Expr {
        if case .name(let n) = base.kind {
            try moduleMember(n, base.at, member, place)
        }
        let b = isStaticSelf(base) ? Expr.name("Self").placed(like: base) : try expr(base)
        try nestedMember(b, member, place)
        return b
    }

    // Whether `e` is `self` where that is the type.
    func isStaticSelf(_ e: Expr) -> Bool {
        guard inStatic, case .selfRef = e.kind else {
            return false
        }
        seen.plain = true
        seen.names = true
        return true
    }

    // Notes the member `name` of `base`, if that is `super`.
    func seeSuper(_ base: Expr, _ name: String) {
        if case .name("super") = base.kind, !isScoped("super") {
            seen.plain = seen.plain || inStatic
            seen.ofSuper.append(name)
        }
    }

    // The new name for the member `name` of `base`, if that is `super`: it
    // is one of `self`.
    func superName(_ base: Expr, _ name: String) -> String? {
        guard case .name("super") = base.kind, !isScoped("super") else {
            return nil
        }
        return renames?["super.\(name)"]
    }

    // Notes what the call of `callee` says of the type (see `Mentions`).
    func seeCall(_ callee: Callee) {
        switch callee {
        case .name(let n):
            seen.makes = seen.makes || n == "Self"
        case .method(let recv, let m):
            seeSuper(recv, m)
            if case .name(let n) = recv.kind {
                seen.makes = seen.makes || n == "Self" && m == "init"
            }
            if m == "init" && isStaticSelf(recv) {
                seen.makes = true
            }
        default:
            break
        }
    }

    func exprKind(_ e: Expr) throws -> ExprKind {
        let place = e.nameAt == noPlace ? e.at : e.nameAt
        switch e.kind {
        case .selfRef where isStaticSelf(e):
            return .member(Expr.name("Self").placed(like: e), "self")
        case .int, .bigInt, .float, .bool, .null, .selfRef, .implicitMember, .checked:
            return e.kind
        case .str(let pieces):
            var out: [Piece] = []
            for p in pieces {
                if case .interp(let x) = p {
                    out.append(.interp(try expr(x)))
                } else {
                    out.append(p)
                }
            }
            return .str(out)
        case .name(let n):
            return .name(try valueName(n, e.at))
        case .call(let callee, let args):
            if renames != nil {
                seeCall(callee)
            }
            var new = callee
            switch callee {
            case .name(let n):
                new = .name(try valueName(n, place))
            case .implicit:
                break
            case .method(let recv, let m):
                if let name = superName(recv, m) {
                    new = .method(Expr(kind: .selfRef, at: recv.at, end: recv.end), name)
                } else {
                    new = .method(try baseOf(recv, m, place), m)
                }
            case .type(let t):
                new = .type(try typeRef(t))
            case .value(let v):
                new = .value(try expr(v))
            }
            var out: [Arg] = []
            for a in args {
                out.append(Arg(label: a.label, value: try expr(a.value)))
            }
            return .call(new, out)
        case .member(let base, let m):
            seeSuper(base, m)
            if let new = superName(base, m) {
                return .member(Expr(kind: .selfRef, at: base.at, end: base.end), new)
            }
            return .member(try baseOf(base, m, place), m)
        case .field(let x, let i):
            return .field(try expr(x), i)
        case .unary(let op, let x):
            return .unary(op, try expr(x))
        case .inOut(let x):
            return .inOut(try expr(x))
        case .binary(let op, let a, let b):
            let left = try expr(a)
            return .binary(op, left, try expr(b))
        case .coalesce(let a, let b):
            let left = try expr(a)
            return .coalesce(left, try expr(b))
        case .ternary(let c, let a, let b):
            let test = try expr(c)
            let yes = try expr(a)
            return .ternary(test, yes, try expr(b))
        case .tryExpr(let kind, let x):
            return .tryExpr(kind, try expr(x))
        case .awaitExpr(let x):
            return .awaitExpr(try expr(x))
        case .asyncLet(let x):
            return .asyncLet(try expr(x))
        case .consume(let x):
            return .consume(try expr(x))
        case .force(let x):
            return .force(try expr(x))
        case .bind(let x):
            return .bind(try expr(x))
        case .optional(let x):
            return .optional(try expr(x))
        case .subscriptExpr(let a, let b):
            let base = try expr(a)
            return .subscriptExpr(base, try expr(b))
        case .subscriptDefault(let a, let b, let c):
            let base = try expr(a)
            let key = try expr(b)
            return .subscriptDefault(base, key, try expr(c))
        case .array(let xs):
            return .array(try exprs(xs))
        case .dict(let ks, let vs):
            var keys: [Expr] = []
            var values: [Expr] = []
            for i in 0..<ks.count {
                keys.append(try expr(ks[i]))
                values.append(try expr(vs[i]))
            }
            return .dict(keys, values)
        case .paren(let x):
            return .paren(try expr(x))
        case .tuple(let labels, let xs):
            return .tuple(labels, try exprs(xs))
        case .cast(let x, let kind, let t):
            let value = try expr(x)
            return .cast(value, kind, try typeRef(t))
        case .typeExpr(let t):
            return .typeExpr(try typeRef(t))
        case .closure(let c):
            var new = c
            new.captureValues = try exprs(c.captureValues)
            scopes.append([:])
            defer { scopes.removeLast() }
            new.params = []
            for p in c.params {
                new.params.append(Param(name: p.name, type: try maybeType(p.type), at: p.at))
            }
            new.ret = try maybeType(c.ret)
            new.error = try maybeType(c.error)
            for n in c.captureNames {
                declare(n)
            }
            for p in c.params {
                declare(p.name)
            }
            new.body = try stmts(c.body)
            return .closure(new)
        }
    }
}
