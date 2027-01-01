// What the language server knows about a document from its text alone: where
// lines start, the names it declares, and what is around a position. Ported
// from src/lsp.rs. Positions are indices into the document's Unicode scalars.

final class Document {
    let text: String
    let chars: [Character]
    // Where each line starts.
    var lines = [0]
    // Its declarations, once asked for, and the modules it may import.
    var declared: [Symbol]? = nil
    var modules: [String] = []

    init(_ text: String) {
        self.text = text
        chars = sourceCharacters(text)
        for i in 0..<chars.count where chars[i] == "\n" {
            lines.append(i + 1)
        }
    }

    // The line that holds `at`, counted from 0.
    func lineOf(_ at: Int) -> Int {
        var low = 0
        var high = lines.count
        while high - low > 1 {
            let middle = (low + high) / 2
            if lines[middle] <= at {
                low = middle
            } else {
                high = middle
            }
        }
        return low
    }

    // `at` as the protocol has it: a line and a column in UTF-16 units.
    func position(_ at: Int) -> JSONValue {
        let at = min(at, chars.count)
        let line = lineOf(at)
        var column = 0
        for i in lines[line]..<at {
            column += utf16Width(chars[i])
        }
        return .object([JSONField("line", .int(line)), JSONField("character", .int(column))])
    }

    func range(_ start: Int, _ end: Int) -> JSONValue {
        return .object([JSONField("start", position(start)), JSONField("end", position(end))])
    }

    // The index of a line and column of the protocol.
    func offset(_ line: Int, _ column: Int) -> Int {
        if line < 0 || line >= lines.count {
            return chars.count
        }
        var at = lines[line]
        var units = 0
        while at < chars.count && chars[at] != "\n" && (units < column || column < 0) {
            units += utf16Width(chars[at])
            at += 1
        }
        return at
    }

    // The tokens before `end`, or nil if they do not lex.
    func tokens(_ end: Int) -> [Token]? {
        var lexer = Lexer(src: chars, end: end, pos: 0, inner: false)
        return try? lexer.run()
    }

    // Its tokens, none if they do not lex.
    lazy var allTokens: [Token] = tokens(chars.count) ?? []

    // The identifier at `at`.
    func name(_ at: Int) -> String? {
        for t in allTokens where t.at <= at && at <= t.end {
            if case .ident(let n) = t.tok {
                return n.replacing("`", with: "")
            }
            if isPunctToken(t, "init") {
                return "init"
            }
        }
        return nil
    }

    // Whether the text from `start` to `end` is `word`.
    func holds(_ word: [Character], _ start: Int, _ end: Int) -> Bool {
        if start < 0 || end > chars.count || end - start != word.count {
            return false
        }
        for i in 0..<word.count where chars[start + i] != word[i] {
            return false
        }
        return true
    }

    // Where the word that ends at `end` starts.
    func wordStart(_ end: Int) -> Int {
        var at = end
        while at > 0 && isNameCharacter(chars[at - 1]) {
            at -= 1
        }
        return at
    }
}

func utf16Width(_ c: Character) -> Int {
    return c.unicodeScalars.first!.value > 0xFFFF ? 2 : 1
}

// What a symbol is, with the protocol's numbers for symbols and for
// completions.
enum SymbolKind: Int {
    case classType = 5
    case method = 6
    case property = 7
    case constructor = 9
    case enumType = 10
    case interface = 11
    case function = 12
    case variable = 13
    case enumMember = 22
    case structType = 23
    case typeParameter = 26

    var completion: Int {
        switch self {
        case .classType:
            return 7
        case .method, .constructor:
            return 2
        case .property:
            return 10
        case .enumType:
            return 13
        case .interface:
            return 8
        case .function:
            return 3
        case .variable:
            return 6
        case .enumMember:
            return 20
        case .structType:
            return 22
        case .typeParameter:
            return 25
        }
    }
}

// A declaration.
struct Symbol {
    let name: String
    let kind: SymbolKind
    // Where it is.
    var at: Int
    var end: Int
    // Where its name is.
    let nameAt: Int
    let nameEnd: Int
    var children: [Symbol] = []

    init(_ name: String, _ kind: SymbolKind, _ at: Int, _ end: Int, _ nameAt: Int, _ nameEnd: Int) {
        self.name = name
        self.kind = kind
        self.at = min(at, nameAt)
        self.end = max(end, nameEnd)
        self.nameAt = nameAt
        self.nameEnd = nameEnd
    }

    func json(_ d: Document) -> JSONValue {
        return .object([
            JSONField("name", .string(name)),
            JSONField("kind", .int(kind.rawValue)),
            JSONField("range", d.range(at, end)),
            JSONField("selectionRange", d.range(nameAt, nameEnd)),
            JSONField("children", .array(children.map { $0.json(d) })),
        ])
    }
}

// Finds the declarations of a file.
struct SymbolFinder {
    // Where the tokens end, by where they start, and where the tokens before
    // them start.
    var ends: [Int: Int] = [:]
    var before: [Int: Int] = [:]

    init(_ tokens: [Token]) {
        var last = noPlace
        for t in tokens {
            ends[t.at] = t.end
            before[t.at] = last
            last = t.at
        }
    }

    // One whose name is at `at` and that is only its name.
    func named(_ name: String, _ kind: SymbolKind, _ at: Int) -> Symbol {
        let end = ends[at] ?? at
        return Symbol(name, kind, at, end, at, end)
    }

    func function(_ f: FuncDecl, _ kind: SymbolKind) -> Symbol {
        return Symbol(f.name, f.name == "init" ? .constructor : kind, f.at, f.end, f.nameAt, ends[f.nameAt] ?? f.nameAt)
    }

    // The members of a type, in the order of their names. Those with a `$`
    // are the compiler's.
    func members(_ b: TypeBody) -> [Symbol] {
        var out: [Symbol] = []
        for f in b.fields where !f.name.hasPrefix("$") {
            out.append(Symbol(f.name, .property, f.at, f.end, f.at, f.end))
        }
        for s in b.statics {
            out.append(named(s.name, .property, s.nameAt))
        }
        for m in b.methods where m.nameAt >= 0 && !m.name.hasPrefix("$") {
            out.append(function(m, .method))
        }
        for c in b.cases {
            out.append(named(c.name, .enumMember, c.at))
        }
        // An accessor and its property's other one have the same place.
        let order = (0..<out.count).map { $0 }.sorted {
            out[$0].nameAt < out[$1].nameAt || (out[$0].nameAt == out[$1].nameAt && $0 < $1)
        }
        return order.map { out[$0] }
    }

    func symbols(_ items: [Item]) -> [Symbol] {
        var out: [Symbol] = []
        var enums: [Int] = []
        for item in items {
            if case .enumDecl(let d) = item {
                enums.append(d.nameAt)
            }
        }
        for item in items {
            switch item {
            case .function(let f):
                out.append(function(f, .function))
            case .typeDecl(let d):
                var s = named(d.name, d.kind == "struct" ? .structType : .classType, d.nameAt)
                s.children = members(d.body)
                out.append(s)
            case .enumDecl(let d):
                if d.name.hasPrefix("-") || d.name.first?.isNumber == true {
                    // A number as a type argument.
                    continue
                }
                var s = named(d.name, .enumType, d.nameAt)
                // (What the compiler adds for a raw type is at the name.)
                s.children = members(d.body).filter { $0.nameAt != d.nameAt }
                out.append(s)
            case .protocolDecl(let p):
                out.append(named(p.name, .interface, p.nameAt))
            case .extensionDecl(let d):
                // An extension contributes its members, under the type's
                // name.
                var s = Symbol("extension " + d.name, .structType, d.nameAt, d.nameEnd, d.nameAt, d.nameEnd)
                s.children = members(d.body)
                if !s.children.isEmpty {
                    out.append(s)
                }
            case .typeAlias(let name, let type, let at):
                if enums.contains(at) {
                    continue
                }
                // From `typealias` to the end of the type.
                out.append(Symbol(name, .typeParameter, before[at] ?? at, type.end, at, ends[at] ?? at))
            case .statement(let s):
                if case .varDecl(_, let name, _, _) = s.kind, !name.hasPrefix("$"), let at = s.namesAt.first {
                    out.append(Symbol(name, .variable, s.at, s.end, at, ends[at] ?? at))
                }
            }
        }
        return out
    }
}

// The declarations in one file, which may import `modules` (none if it does
// not parse).
func symbols(_ d: Document, _ modules: [String]) -> [Symbol] {
    if let known = d.declared, d.modules == modules {
        return known
    }
    let found = findSymbols(d, modules)
    d.declared = found
    d.modules = modules
    return found
}

func findSymbols(_ d: Document, _ modules: [String]) -> [Symbol] {
    let files = SourceFiles(starts: [0], modules: [""], root: "", dependencies: modules)
    do {
        let tokens = qualify(try fileTokens(d.chars, files), files)[0]
        let file = try parseTokens(tokens, modules, SourceText("", d.chars, 0))
        return SymbolFinder(tokens).symbols(file.items)
    } catch {
        return []
    }
}

// The names that `tokens` declare with `let` or `var`, as parameters or as
// loop variables.
func declaredNames(_ tokens: [Token]) -> [String] {
    var out: [String] = []
    for i in 0..<tokens.count where i + 1 < tokens.count {
        if ["let", "var", "for", "case"].contains(where: { isPunctToken(tokens[i], $0) }) {
            if case .ident(let n) = tokens[i + 1].tok {
                out.append(n)
            }
        } else if i > 0, case .ident(let n) = tokens[i].tok, isPunctToken(tokens[i + 1], ":") {
            // `name: Type` in a parameter list.
            var inList = ["(", ",", "_"].contains(where: { isPunctToken(tokens[i - 1], $0) })
            if case .ident = tokens[i - 1].tok {
                inList = true
            }
            if inList {
                out.append(n)
            }
        }
    }
    return out
}

// The type of the variable `name` as `tokens` have it: `name: Type` or
// `name = Type(...)`, in the last such declaration. "[" is an array.
func declaredType(_ tokens: [Token], _ name: String) -> String? {
    var found: String? = nil
    for i in 0..<tokens.count where i + 2 < tokens.count && isIdentToken(tokens[i], name) {
        let annotated = isPunctToken(tokens[i + 1], ":")
        if !annotated && !isPunctToken(tokens[i + 1], "=") {
            continue
        }
        switch tokens[i + 2].tok {
        case .ident(let type):
            if annotated || type.first!.isUppercase {
                found = type
            }
        case .str:
            if !annotated {
                found = "String"
            }
        case .punct("["):
            found = "["
        default:
            break
        }
    }
    return found
}

// The type whose declaration (or extension) the end of `tokens` is in.
func enclosingType(_ tokens: [Token]) -> String? {
    // For each open brace: the type it is the body of, or "".
    var open: [String] = []
    var pending = ""
    for i in 0..<tokens.count {
        switch tokens[i].tok {
        case .punct("struct"), .punct("enum"), .ident("class"), .ident("actor"), .ident("extension"), .ident("protocol"):
            if i + 1 < tokens.count, case .ident(let n) = tokens[i + 1].tok {
                pending = n
            }
        case .punct("{"):
            open.append(pending)
            pending = ""
        case .punct("}"):
            _ = open.popLast()
        default:
            break
        }
    }
    return open.last(where: { !$0.isEmpty })
}
