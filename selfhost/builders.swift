// Result builders. The statements of a function that has one,
//
//     @Lines func page() -> String { "a"; if x { "b" } }
//
// give the builder their values and so what the function returns:
//
//     let $built1 = "a"
//     var $built2
//     if x { let $built3 = "b"; $built2 = Lines.buildOptional(Lines.buildBlock($built3)) }
//     else { $built2 = Lines.buildOptional(nil) }
//     return Lines.buildBlock($built1, $built2)
//
// This finds the builders of the program and which bodies they are for, also
// those of closures that are arguments of `@Lines` parameters; the parser
// makes the statements (`builtBody`). As src/parser/builders.rs.

let callAsFunctionName = "callAsFunction"

// A type marked `@resultBuilder`.
struct ResultBuilder {
    // `Page.Lines`: with the types that it is in.
    var path: [String] = []
    // Its static methods, each as `name(label:_:)`, and those that are
    // `public`.
    var methods: [String] = []
    var shown: [String] = []

    func has(_ method: String) -> Bool {
        return methods.contains(method)
    }

    var block: Bool {
        return methods.contains { $0.hasPrefix("buildBlock(") }
    }

    // Whether it puts one value after the other.
    var partial: Bool {
        return has("buildPartialBlock(first:)") && has("buildPartialBlock(accumulated:next:)")
    }
}

// `@Lines` or `@Lines<Int>`: a builder with its type arguments, if any.
struct BuilderUse {
    var name = ""
    var args: [Token] = []
}

struct BuilderTable {
    var all: [String: ResultBuilder] = [:]
    // The bodies that a builder makes the values of, by where their `{` is.
    var bodies: [Int: BuilderUse] = [:]
}

struct BuilderParam {
    let label: String
    // Whether it takes a function.
    let function: Bool
    var builder: BuilderUse?
}

// A type or an extension with its braces.
struct TypeBraces {
    let file: Int
    let name: String
    let isExtension: Bool
    let isProtocol: Bool
    // What stands after its `:`.
    let inherits: [String]
    let generics: [String]
    let open: Int
    let end: Int
}

// The generic parameters after the name at `at`.
func declaredGenerics(_ tokens: [Token], _ at: Int) -> [String] {
    let open = at + 1
    if !isPunctIn(tokens, open, "<") || tokens[open].spaceBefore {
        return []
    }
    let end = min(closingAngle(tokens, open), tokens.count)
    if end <= open {
        return []
    }
    return splitTokens(Array(tokens[(open + 1)..<end])).map { wordText($0, 0) }
}

// The types and extensions of the program, outer ones first.
func typeBraces(_ files: [[Token]]) -> [TypeBraces] {
    var all: [TypeBraces] = []
    for f in 0..<files.count {
        let tokens = files[f]
        for i in 0..<tokens.count {
            var kind = "struct"
            if !isPunctToken(tokens[i], "struct") && !isPunctToken(tokens[i], "enum") {
                kind = identText(tokens[i])
                if !["class", "actor", "protocol", "extension"].contains(kind) {
                    continue
                }
            }
            var name = wordText(tokens, i + 1)
            if name.isEmpty || isPunctIn(tokens, i - 1, ".") {
                continue
            }
            var open = i + 2
            while kind == "extension" && isPunctIn(tokens, open, ".") {
                name = wordText(tokens, open + 1)
                open += 2
            }
            var inherits: [String] = []
            while open < tokens.count - 1 && !["{", ";", "}"].contains(where: { isPunctIn(tokens, open, $0) }) {
                let n = wordText(tokens, open)
                if !n.isEmpty {
                    inherits.append(n)
                }
                open += 1
            }
            if isPunctIn(tokens, open, "{") {
                all.append(
                    TypeBraces(
                        file: f, name: name, isExtension: kind == "extension", isProtocol: kind == "protocol",
                        inherits: inherits, generics: declaredGenerics(tokens, i + 1), open: open, end: closingBracket(tokens, open)))
            }
        }
    }
    return all
}

// The parentheses of the parameters or arguments after the name at `at`, or
// -1 if it has none.
func parensAfter(_ tokens: [Token], _ at: Int) -> Int {
    var open = at + 1
    if isPunctIn(tokens, open, "<") && !tokens[open].spaceBefore {
        open = closingAngle(tokens, open) + 1
    }
    return isPunctIn(tokens, open, "(") ? open : -1
}

// The label that a parameter written `p` has, or an empty text.
func paramLabel(_ p: [Token], _ start: Int) -> String {
    for word in ["in", "for"] where isPunctIn(p, start, word) {
        return word
    }
    return wordText(p, start)
}

extension ResultBuilder {
    // Takes the methods named `build...` in the braces `body`.
    mutating func addMethods(_ tokens: [Token], _ body: TypeBraces) {
        var i = body.open + 1
        var isStatic = false
        var isPublic = false
        while i < body.end {
            if isPunctToken(tokens[i], "{") {
                i = closingBracket(tokens, i)
                isStatic = false
                isPublic = false
            } else if wordText(tokens, i) == "static" {
                isStatic = true
            } else if wordText(tokens, i) == "public" {
                isPublic = true
            } else if isPunctToken(tokens[i], "var") || isPunctToken(tokens[i], "let") {
                isStatic = false
                isPublic = false
            } else if isPunctToken(tokens[i], "func") && isStatic {
                let name = wordText(tokens, i + 1)
                let open = parensAfter(tokens, i + 1)
                if name.hasPrefix("build") && open >= 0 {
                    let end = closingBracket(tokens, open)
                    var text = name + "("
                    for p in splitTokens(Array(tokens[(open + 1)..<end])) {
                        let label = paramLabel(p, wordText(p, 0).hasPrefix("@") ? 1 : 0)
                        text += (label.isEmpty ? "_" : label) + ":"
                    }
                    text += ")"
                    if isPublic {
                        shown.append(text)
                    }
                    methods.append(text)
                    i = end
                }
                isStatic = false
                isPublic = false
            }
            i += 1
        }
    }
}

func isBuilderMark(_ t: Token) -> Bool {
    let n = identText(t)
    return n == "@resultBuilder" || n == "@_functionBuilder"
}

// Takes the marks of result builders out of `files`. Gives the builders and
// what they are for.
func findBuilders(_ all: inout [[Token]]) throws -> BuilderTable {
    if !all.contains(where: { importsRegexBuilder($0) }) {
        return try findBuilders(in: &all)
    }
    // Those of the library, for as long as this takes.
    // (The parameters are told apart by where they are.)
    var library: [Token] = []
    for t in quotedTokens(regexBuilders, noPlace, noPlace) + [Token(tok: .eof, newlineBefore: true, spaceBefore: true, at: 0, end: 0)] {
        let at = 1_000_000_000_000 + library.count
        library.append(Token(tok: t.tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: at, end: at))
    }
    var files = all + [library]
    let table = try findBuilders(in: &files)
    files.removeLast()
    all = files
    return table
}

func findBuilders(in files: inout [[Token]]) throws -> BuilderTable {
    var table = BuilderTable()
    var marks: [[Bool]] = []
    var any = false
    for tokens in files {
        let own = tokens.map { isBuilderMark($0) }
        any = any || own.contains(true)
        marks.append(own)
    }
    if !any {
        return table
    }
    let all = typeBraces(files)
    for f in 0..<files.count {
        let tokens = files[f]
        for mark in 0..<tokens.count where marks[f][mark] {
            let found = all.first { b in
                b.file == f && b.open > mark && !b.isExtension
                    && !tokens[(mark + 1)..<b.open].contains { isPunctToken($0, "func") || isPunctToken($0, "var") }
            }
            // (In broken code the mark can stand after the name.)
            guard let body = found, !body.isProtocol,
                tokens[(mark + 1)..<body.open].contains(where: { identText($0) == body.name })
            else {
                throw ParseError(
                    message: "'@resultBuilder' attribute cannot be applied to this declaration", at: tokens[mark].at,
                    end: tokens[mark].end)
            }
            var builder = ResultBuilder()
            for outer in all where outer.file == f && outer.open < mark && outer.end > mark {
                builder.path.append(outer.name)
            }
            builder.path.append(body.name)
            // Its own methods, and those of its extensions and protocols.
            var from = [body.name]
            var k = 0
            while k < from.count {
                let name = from[k]
                for b in all where b.name == name {
                    builder.addMethods(files[b.file], b)
                    for n in b.inherits where !from.contains(n) {
                        from.append(n)
                    }
                }
                k += 1
            }
            try checkBuilder(builder, body.name, tokens, mark + 1, body.open)
            table.all[plain(body.name)] = builder
        }
    }
    var finder = BuilderFinder(files: files, all: all, marks: marks, table: table)
    try finder.attributes()
    try finder.takers()
    finder.memberwise()
    finder.callableValues()
    finder.calls()
    // The marks are done with.
    for f in 0..<files.count where finder.marks[f].contains(true) {
        var kept: [Token] = []
        var newline = false
        for k in 0..<files[f].count {
            let t = files[f][k]
            if finder.marks[f][k] {
                newline = newline || t.newlineBefore
            } else if newline {
                kept.append(Token(tok: t.tok, newlineBefore: true, spaceBefore: t.spaceBefore, at: t.at, end: t.end))
                newline = false
            } else {
                kept.append(t)
            }
        }
        files[f] = kept
    }
    return finder.table
}

// Checks what the builder named `name`, declared from `from` to `open`, has.
func checkBuilder(_ builder: ResultBuilder, _ name: String, _ tokens: [Token], _ from: Int, _ open: Int) throws {
    var at = from
    while wordText(tokens, at) != name {
        at += 1
    }
    if !builder.block && !builder.partial {
        throw ParseError(
            message:
            "result builder must provide at least one static 'buildBlock' method, or both 'buildPartialBlock(first:)' and 'buildPartialBlock(accumulated:next:)'",
            at: tokens[at].at, end: tokens[at].end)
    }
    if !tokens[from..<open].contains(where: { identText($0) == "public" }) {
        return
    }
    // The one that others would need and do not see.
    var hidden = ""
    if builder.block {
        hidden = builder.shown.contains { $0.hasPrefix("buildBlock(") } ? "" : "buildBlock"
    } else {
        for m in ["buildPartialBlock(accumulated:next:)", "buildPartialBlock(first:)"] where !builder.shown.contains(m) {
            hidden = m
        }
    }
    if !hidden.isEmpty {
        throw ParseError(
            message:
            "result builder must provide at least one static '\(hidden)' as accessible as result builder type '\(plain(name))' (which is public)",
            at: tokens[at].at, end: tokens[at].end)
    }
}

struct RequiredBuilder {
    let proto: String
    let name: String
    let builder: BuilderUse
}

struct BuilderFinder {
    let files: [[Token]]
    let all: [TypeBraces]
    // The tokens to take out.
    var marks: [[Bool]]
    var table: BuilderTable
    // The builders of parameters and of stored properties, by where they are
    // written.
    var ofParams: [Int: BuilderUse] = [:]
    var stored: [Int: BuilderUse] = [:]
    // The functions that take closures for builders, by name.
    var functions: [String: [[BuilderParam]]] = [:]

    init(files: [[Token]], all: [TypeBraces], marks: [[Bool]], table: BuilderTable) {
        self.files = files
        self.all = all
        self.marks = marks
        self.table = table
    }

    // The type that token `i` of file `f` is in.
    func within(_ f: Int, _ i: Int) -> TypeBraces? {
        var found: TypeBraces? = nil
        for b in all where b.file == f && b.open < i && b.end > i {
            found = b
        }
        return found
    }

    // The builder of the attribute at token `i`, and where it ends.
    func attribute(_ tokens: [Token], _ i: Int) throws -> (BuilderUse, Int)? {
        var name = wordText(tokens, i)
        if !name.hasPrefix("@") {
            return nil
        }
        name = String(name.dropFirst())
        var end = i + 1
        // `@Page.Lines`
        while isPunctIn(tokens, end, ".") && !tokens[end].spaceBefore {
            name = wordText(tokens, end + 1)
            end += 2
        }
        name = plain(name)
        if table.all[name] == nil {
            return nil
        }
        var use = BuilderUse()
        use.name = name
        if isPunctIn(tokens, end, "<") && !tokens[end].spaceBefore {
            let last = closingAngle(tokens, end)
            use.args = Array(tokens[end...last])
            end = last + 1
        }
        if isPunctIn(tokens, end, "(") && !tokens[end].spaceBefore {
            throw ParseError(
                message: "result builder attributes cannot have arguments", at: tokens[i].at, end: tokens[i].end)
        }
        return (use, end)
    }

    // Finds what the builders are written at.
    mutating func attributes() throws {
        var required: [RequiredBuilder] = []
        for f in 0..<files.count {
            let tokens = files[f]
            var i = 0
            while i < tokens.count {
                guard let (builder, last) = try attribute(tokens, i) else {
                    i += 1
                    continue
                }
                // (The file may end inside its type arguments.)
                let end = min(last, tokens.count - 1)
                for k in i..<end {
                    marks[f][k] = true
                }
                var k = end
                while k < tokens.count - 1 && !["func", "var", "let", ":"].contains(where: { isPunctIn(tokens, k, $0) })
                    && wordText(tokens, k) != "subscript"
                {
                    k += 1
                }
                if isPunctToken(tokens[k], ":") {
                    // A parameter: see `takers`.
                    ofParams[tokens[i].at] = builder
                } else if k < tokens.count - 1 {
                    let name = wordText(tokens, k) == "subscript" ? k : k + 1
                    let type = within(f, i)
                    let inProtocol = type?.isProtocol ?? false
                    let open = bodyOf(tokens, name)
                    if open >= 0 && !inProtocol {
                        table.bodies[tokens[open].at] = builder
                    } else if let t = type, inProtocol {
                        required.append(RequiredBuilder(proto: t.name, name: wordText(tokens, name), builder: builder))
                    } else if type != nil && !isPunctToken(tokens[k], "func") {
                        // A property that the initializer of its struct takes.
                        stored[tokens[name].at] = builder
                    } else {
                        let kind = isPunctToken(tokens[k], "let") ? "constant" : "variable"
                        throw ParseError(
                            message:
                            "result builder attribute '\(builder.name)' can only be applied to a \(kind) if it defines a getter",
                            at: tokens[i].at, end: tokens[i].end)
                    }
                } else {
                    throw ParseError(
                        message: "expected a declaration after '@\(builder.name)'", at: tokens[i].at, end: tokens[i].end)
                }
                i = end
            }
        }
        // What a protocol has a builder for, in the types that say that they
        // conform to it.
        for r in required {
            for b in all where !b.isProtocol && b.inherits.contains(r.proto) {
                let tokens = files[b.file]
                var i = b.open + 1
                while i < b.end {
                    if isPunctToken(tokens[i], "func") || isPunctToken(tokens[i], "var"), wordText(tokens, i + 1) == r.name {
                        let open = bodyOf(tokens, i + 1)
                        if open >= 0 && table.bodies[tokens[open].at] == nil {
                            table.bodies[tokens[open].at] = r.builder
                        }
                    }
                    i = isPunctToken(tokens[i], "{") ? closingBracket(tokens, i) + 1 : i + 1
                }
            }
        }
    }

    // Finds the functions with parameters that have builders.
    mutating func takers() throws {
        if ofParams.isEmpty {
            return
        }
        for f in 0..<files.count {
            let tokens = files[f]
            for i in 0..<tokens.count {
                var name = ""
                var at = i
                if isPunctToken(tokens[i], "func") {
                    name = wordText(tokens, i + 1)
                    at = i + 1
                } else if isPunctToken(tokens[i], "init"), !isPunctIn(tokens, i - 1, "."), let b = within(f, i) {
                    name = b.name
                } else {
                    continue
                }
                if isPunctIn(tokens, at + 1, "?") {
                    at += 1
                }
                let open = parensAfter(tokens, at)
                if open < 0 {
                    continue
                }
                var generics = declaredGenerics(tokens, at)
                for b in all where b.file == f && b.open < i && b.end > i {
                    for x in all where x.name == b.name {
                        generics += x.generics
                    }
                }
                var params: [BuilderParam] = []
                var some = false
                for p in splitTokens(Array(tokens[(open + 1)..<closingBracket(tokens, open)])) {
                    var builder: BuilderUse? = nil
                    for t in p {
                        builder = builder ?? ofParams[t.at]
                    }
                    some = some || builder != nil
                    var made = try param(p, builder)
                    // `@Rows<T>`: where such a function is called, `T` is
                    // what the statements say.
                    if let b = made.builder, b.args.contains(where: { generics.contains(identText($0)) }) {
                        made.builder!.args = []
                    }
                    params.append(made)
                }
                if some {
                    // (Under the name of the type, which no function has.)
                    if name == callAsFunctionName, let b = within(f, i) {
                        functions["\(name) \(b.name)", default: []].append(params)
                    }
                    functions[name, default: []].append(params)
                }
            }
        }
    }

    // The type that the variable or parameter named at `i` has, as far as it
    // is written there: `let div = Tag("div")`, `div: Tag`.
    func writtenType(_ tokens: [Token], _ i: Int) -> String {
        if isPunctIn(tokens, i + 1, ":") {
            return wordText(tokens, i + 2)
        }
        let declared = isPunctIn(tokens, i - 1, "let") || isPunctIn(tokens, i - 1, "var") || isPunctIn(tokens, i - 1, ",")
        let made = isPunctIn(tokens, i + 3, "(") || isPunctIn(tokens, i + 3, ".") || isPunctIn(tokens, i + 3, "<")
        return declared && made && isPunctIn(tokens, i + 1, "=") ? wordText(tokens, i + 2) : ""
    }

    // The values that are called as functions with builders: the variables of
    // such types, added to `functions`, and the types.
    mutating func callableValues() {
        if functions[callAsFunctionName] == nil {
            return
        }
        for tokens in files {
            for i in 0..<max(tokens.count - 3, 0) {
                let n = identText(tokens[i])
                if n.isEmpty || functions[n] != nil {
                    continue
                }
                let t = writtenType(tokens, i)
                if !t.isEmpty, let params = functions["\(callAsFunctionName) \(t)"] {
                    functions[n] = params
                }
            }
        }
    }

    // What the value in the parentheses that end at `end` takes when it is
    // called: `(div.id("a")) { ... }`.
    func calledValue(_ tokens: [Token], _ end: Int) -> [[BuilderParam]]? {
        if !isPunctToken(tokens[end], ")") || !isPunctIn(tokens, end + 1, "{") || functions[callAsFunctionName] == nil {
            return nil
        }
        var depth = 0
        var open = end
        while true {
            if isPunctToken(tokens[open], ")") {
                depth += 1
            } else if isPunctToken(tokens[open], "(") {
                depth -= 1
            }
            if depth == 0 {
                break
            }
            if open == 0 {
                return nil
            }
            open -= 1
        }
        if open == 0 {
            return nil
        }
        // (Not a call `f(x) { ... }`, and not the condition of `if (x) { ... }`.)
        let afterValue =
            !identText(tokens[open - 1]).isEmpty || isPunctToken(tokens[open - 1], ")") || isPunctToken(tokens[open - 1], "]")
        if afterValue && !tokens[open].newlineBefore {
            return nil
        }
        depth = 0
        var k = open
        while k >= 0 {
            let t = tokens[k]
            let opens = k < open && (isPunctToken(t, "(") || isPunctToken(t, "["))
            if depth == 0 {
                if ["if", "while", "guard", "switch", "for"].contains(where: { isPunctToken(t, $0) }) {
                    return nil
                }
                if opens || isPunctToken(t, "{") || isPunctToken(t, "}") || isPunctToken(t, ";") {
                    break
                }
            }
            if opens {
                depth -= 1
            } else if isPunctToken(t, ")") || isPunctToken(t, "]") {
                depth += 1
            }
            if depth == 0 && t.newlineBefore {
                break
            }
            k -= 1
        }
        let first = wordText(tokens, open + 1)
        return functions["\(callAsFunctionName) \(first)"] ?? functions[first]
    }

    func param(_ p: [Token], _ builder: BuilderUse?) throws -> BuilderParam {
        var start = 0
        if let b = builder, wordText(p, 0).hasPrefix("@") {
            // (After the attribute, which is taken out.)
            start = 1
            while isPunctIn(p, start, ".") {
                start += 2
            }
            if !b.args.isEmpty {
                start = closingAngle(p, start) + 1
            }
        }
        let label = isPunctIn(p, start, "_") ? "" : paramLabel(p, start)
        let function = p.contains { isPunctToken($0, "->") }
        let colon = p.firstIndex(where: { isPunctToken($0, ":") }) ?? 0
        let named = p[colon...].contains { t in
            let n = identText(t)
            return !n.hasPrefix("@") && startsUppercase(n)
        }
        if let b = builder, !function, !named {
            throw ParseError(
                message: "result builder attribute '\(b.name)' can only be applied to a parameter of function type",
                at: p[0].at, end: p[0].end)
        }
        return BuilderParam(label: label, function: function || builder != nil, builder: builder)
    }

    // Memberwise initializers.
    mutating func memberwise() {
        if stored.isEmpty {
            return
        }
        for b in all {
            let tokens = files[b.file]
            var params: [BuilderParam] = []
            var some = false
            var i = b.open + 1
            while i < b.end {
                let property = (isPunctToken(tokens[i], "var") || isPunctToken(tokens[i], "let"))
                    && wordText(tokens, i - 1) != "static"
                if property && bodyOf(tokens, i + 1) < 0 {
                    var function = false
                    var end = i + 1
                    while end < b.end && !tokens[end].newlineBefore && !isPunctToken(tokens[end], ";") {
                        function = function || isPunctToken(tokens[end], "->")
                        end += 1
                    }
                    let builder = stored[tokens[i + 1].at]
                    some = some || builder != nil
                    params.append(
                        BuilderParam(label: wordText(tokens, i + 1), function: function || builder != nil, builder: builder))
                }
                i = isPunctToken(tokens[i], "{") ? closingBracket(tokens, i) + 1 : i + 1
            }
            if some {
                functions[b.name, default: []].append(params)
            }
        }
    }

    // Whether the name at `i` is that of a type, which a body can follow:
    // `-> Page {`, `var all: Page {`, `extension Page {`.
    func namesType(_ tokens: [Token], _ i: Int) -> Bool {
        if i > 0 && (isPunctToken(tokens[i - 1], "->") || identText(tokens[i - 1]) == "extension") {
            return true
        }
        return i > 2 && isPunctToken(tokens[i - 1], ":")
            && (isPunctToken(tokens[i - 3], "var") || isPunctToken(tokens[i - 3], "struct")
                || isPunctToken(tokens[i - 3], "enum") || identText(tokens[i - 3]) == "class")
    }

    // Finds the closures that the calls of `functions` give them.
    mutating func calls() {
        if functions.isEmpty {
            return
        }
        for f in 0..<files.count {
            let tokens = files[f]
            for i in 0..<tokens.count {
                let n = identText(tokens[i])
                if n.isEmpty {
                    if let overloads = calledValue(tokens, i) {
                        call(tokens, i, overloads)
                    }
                    continue
                }
                if isPunctIn(tokens, i - 1, "func") || namesType(tokens, i) {
                    continue
                }
                if let overloads = functions[n] {
                    call(tokens, i, overloads)
                }
            }
        }
    }

    mutating func call(_ tokens: [Token], _ i: Int, _ overloads: [[BuilderParam]]) {
        // The closures in parentheses with the labels of all arguments, and
        // those after them.
        var labels: [String] = []
        var closures: [Int] = []
        var end = i
        let open = parensAfter(tokens, i)
        if open >= 0 {
            end = closingBracket(tokens, open)
            var from = open + 1
            for a in splitTokens(Array(tokens[(open + 1)..<end])) {
                let labeled = isPunctIn(a, 1, ":")
                let at = labeled ? 2 : 0
                labels.append(labeled ? wordText(a, 0) : "")
                closures.append(isPunctIn(a, at, "{") ? from + at : -1)
                from += a.count + 1
            }
        } else if isPunctIn(tokens, i + 1, "<") && !tokens[i + 1].spaceBefore {
            end = closingAngle(tokens, i + 1)
        }
        let inside = labels.count
        if isPunctIn(tokens, end + 1, "{") && !tokens[end + 1].newlineBefore {
            labels.append("")
            closures.append(end + 1)
            end = closingBracket(tokens, end + 1)
            while isPunctIn(tokens, end + 2, ":") && isPunctIn(tokens, end + 3, "{") {
                labels.append(wordText(tokens, end + 1))
                closures.append(end + 3)
                end = closingBracket(tokens, end + 3)
            }
        }
        for params in overloads {
            var given = params.map { _ in false }
            var places: [Int] = []
            var next = 0
            for a in 0..<labels.count {
                var place = -1
                for k in (a < inside ? next : 0)..<params.count where place < 0 && !given[k] {
                    if a == inside ? params[k].function : params[k].label == labels[a] {
                        place = k
                    }
                }
                if place < 0 {
                    break
                }
                given[place] = true
                places.append(place)
                next = place + 1
            }
            if places.count < labels.count {
                continue
            }
            for a in 0..<labels.count where closures[a] >= 0 {
                if let b = params[places[a]].builder {
                    table.bodies[tokens[closures[a]].at] = b
                }
            }
            return
        }
    }
}

// Where the statements start that give the value of the function or variable
// whose name is at `name`, or -1.
func bodyOf(_ tokens: [Token], _ name: Int) -> Int {
    var k = name + 1
    let open = parensAfter(tokens, name)
    if open >= 0 {
        k = closingBracket(tokens, open) + 1
    }
    while true {
        if k >= tokens.count - 1 {
            return -1
        }
        if isPunctToken(tokens[k], "{") {
            break
        }
        if isPunctToken(tokens[k], "(") || isPunctToken(tokens[k], "[") {
            k = closingBracket(tokens, k)
        } else if ["=", ";", "}", "var", "let", "func", "init"].contains(where: { isPunctIn(tokens, k, $0) })
            || ["static", "subscript"].contains(wordText(tokens, k))
        {
            return -1
        }
        k += 1
    }
    // `{ get { ... } }`
    let end = closingBracket(tokens, k)
    var i = k + 1
    while i < end {
        let accessor = ["get", "set", "willSet", "didSet"].contains(wordText(tokens, i))
        if !accessor && i == k + 1 {
            return k
        }
        if wordText(tokens, i) == "get" {
            while i < end && !isPunctToken(tokens[i], "{") {
                i += 1
            }
            return i < end ? i : -1
        }
        if isPunctToken(tokens[i], "{") {
            i = closingBracket(tokens, i)
        }
        i += 1
    }
    return end == k + 1 ? k : -1
}

// What gives the builder the value of branch `index` of `count`: the labels
// of the calls of `buildEither`, the innermost first.
func eitherPath(_ index: Int, _ count: Int) -> [String] {
    var path = index
    var last = count - 1
    var out: [String] = []
    while last != 0 {
        // (Nothing on the way to the last one where it needs none.)
        if path != last || last % 2 == 1 {
            out.append(path % 2 == 1 ? "second" : "first")
        }
        path /= 2
        last /= 2
    }
    return out
}

// Whether one of the statements says what the function returns.
func returnsValue(_ stmts: [Stmt]) -> Bool {
    for s in stmts {
        var found = false
        switch s.kind {
        case .returnStmt:
            found = true
        case .ifStmt(_, let then, let els):
            found = returnsValue(then) || returnsValue(els ?? [])
        case .guardStmt(_, let b), .repeatWhile(let b, _), .whileStmt(_, let b), .forRange(_, _, _, _, let b),
                .forEach(_, _, _, let b), .block(let b):
            found = returnsValue(b)
        case .switchStmt(_, let cases):
            found = cases.contains { returnsValue($0.body) }
        case .doCatch(let b, let catches):
            found = returnsValue(b) || catches.contains { returnsValue($0.body) }
        case .labeled(_, let b):
            found = returnsValue([b])
        default:
            break
        }
        if found {
            return true
        }
    }
    return false
}

// A builder in use: how it is written, and what it can do.
struct Building {
    let base: Expr
    let builder: ResultBuilder
    let name: String

    // `Lines.buildEither(first: value)`
    func call(_ method: String, _ args: [Arg], _ at: Int, _ end: Int) -> Expr {
        return Expr(kind: .call(.method(base.placed(at, end: end), method), args), at: at, nameAt: at, end: end)
    }

    func unsupported(_ s: Stmt) -> ParseError {
        var what = "control flow statement"
        if case .localFunc = s.kind {
            what = "a declaration"
        }
        return ParseError(
            message: "closure containing \(what) cannot be used with result builder '\(name)'", at: s.at, end: s.end)
    }

    func missing(_ s: Stmt, _ methods: String, _ what: String) -> ParseError {
        var e = unsupported(s)
        e.notes.append("add \(methods) to the result builder '\(name)' to add support for \(what)")
        return e
    }
}

// `{ fatalError() }`, whose `Never` is what every builder takes.
func isFatal(_ body: [Stmt]) -> Bool {
    if body.count == 1, case .expr(let e) = body[0].kind, case .call(let c, _) = e.kind, case .name("fatalError") = c {
        return true
    }
    return false
}

extension Parser {
    // The body of a function or closure whose `{` is at `at`, with what its
    // builder makes of it if it has one.
    mutating func builtBody(_ at: Int, _ body: [Stmt]) throws -> [Stmt] {
        guard let use = operators.builders.bodies[at] else {
            return body
        }
        if returnsValue(body) || isFatal(body) {
            return body
        }
        let end = at + 1
        let builder = operators.builders.all[use.name]!
        var base = Expr.name(builder.path[0]).placed(at, end: end)
        for part in builder.path.dropFirst() {
            base = Expr(kind: .member(base, part), at: at, nameAt: at, end: end)
        }
        if !use.args.isEmpty {
            let saved = toks
            let place = pos
            let last = toks[toks.count - 1]
            toks = [nameToken(builder.path[builder.path.count - 1], at, end, space: false)] + use.args + [last]
            pos = 0
            let type = try typeRef()
            toks = saved
            pos = place
            base = Expr.typeExpr(type).placed(at, end: end)
        }
        let m = Building(base: base, builder: builder, name: use.name)
        var out: [Stmt] = []
        var value = try built(m, body, at, end, &out)
        if builder.has("buildFinalResult(_:)") {
            value = m.call("buildFinalResult", [unlabeled(value)], at, end)
        }
        out.append(Stmt.returnStmt(value).placed(at, end: end))
        return out
    }

    mutating func builtName() -> String {
        builtCount += 1
        return "$built\(builtCount)"
    }

    // Keeps `value` in a constant.
    mutating func builtConstant(_ value: Expr, _ out: inout [Stmt]) -> Expr {
        let n = builtName()
        var s = Stmt.varDecl(false, n, nil, value).placed(value.at, end: value.end)
        s.namesAt = [value.at]
        out.append(s)
        return Expr.name(n).placed(value.at, end: value.end)
    }

    // What the builder makes of the values of `stmts`, which go to `out`.
    mutating func built(_ m: Building, _ stmts: [Stmt], _ at: Int, _ end: Int, _ out: inout [Stmt]) throws -> Expr {
        var values: [Expr] = []
        var ofVariable = false
        for s in stmts {
            // (`let x = if ...` is two statements.)
            let assigns = ofVariable
            ofVariable = false
            switch s.kind {
            case .varDecl:
                ofVariable = !s.branches.isEmpty
                out.append(s)
            case .tupleDecl, .throwStmt:
                out.append(s)
            case .ifStmt, .switchStmt:
                if assigns {
                    out.append(s)
                } else {
                    let v = try builtBranches(m, s, &out)
                    values.append(v)
                }
            case .expr(let e):
                let value = m.builder.has("buildExpression(_:)")
                    ? m.call("buildExpression", [unlabeled(e)], e.at, e.end) : e.placed(s.at, end: s.end)
                let v = builtConstant(value, &out)
                values.append(v)
            case .assign:
                if !m.builder.has("buildExpression(_:)") {
                    throw m.unsupported(s)
                }
                out.append(s)
                let unit = Expr.tuple([], []).placed(s.at, end: s.end)
                let v = builtConstant(m.call("buildExpression", [unlabeled(unit)], s.at, s.end), &out)
                values.append(v)
            case .block(let b):
                if b.isEmpty && !isDo(s.at) {
                    // Something that is there for a declaration.
                    continue
                }
                let n = builtName()
                var inner: [Stmt] = []
                let value = try built(m, b, s.at, s.end, &inner)
                inner.append(assignBuilt(n, "=", value))
                builtVariable(n, Stmt.block(inner).placed(s.at, end: s.end), &out)
                values.append(Expr.name(n).placed(s.at, end: s.end))
            case .forRange, .forEach:
                let v = try builtLoop(m, s, &out)
                values.append(v)
            case .localFunc(let f):
                if f.name.hasPrefix(getterPrefix) {
                    throw ParseError(
                        message: "cannot declare local computed variable in result builder", at: s.at,
                        end: s.at + f.name.utf8.count - getterPrefix.utf8.count)
                }
                throw m.unsupported(s)
            default:
                throw m.unsupported(s)
            }
        }
        if m.builder.partial && !values.isEmpty {
            var all = builtConstant(
                m.call("buildPartialBlock", [Arg(label: "first", value: values[0])], at, end), &out)
            for v in values.dropFirst() {
                let args = [Arg(label: "accumulated", value: all), Arg(label: "next", value: v)]
                all = builtConstant(m.call("buildPartialBlock", args, at, end), &out)
            }
            return all
        }
        if !m.builder.block {
            throw ParseError(
                message: "result builder '\(m.name)' does not implement any 'buildBlock' for this", at: at, end: end)
        }
        return m.call("buildBlock", values.map { unlabeled($0) }, at, end)
    }

    // The variable `name`, to which the statement `s` after it gives its type
    // and value.
    func builtVariable(_ name: String, _ s: Stmt, _ out: inout [Stmt]) {
        var declared = Stmt.varDecl(false, name, nil, nil).placed(s.at, end: s.end)
        declared.namesAt = [s.at]
        declared.branches = [s]
        out.append(declared)
        out.append(s)
    }

    func assignBuilt(_ name: String, _ op: String, _ value: Expr) -> Stmt {
        let target = Expr.name(name).placed(value.at, end: value.end)
        return Stmt.assign(target, op, value).placed(value.at, end: value.end)
    }

    func tokenIndex(_ at: Int) -> Int {
        var low = 0
        var high = toks.count
        while low < high {
            let mid = (low + high) / 2
            if toks[mid].at < at {
                low = mid + 1
            } else {
                high = mid
            }
        }
        return low
    }

    // Whether a `do` stands at `at`.
    func isDo(_ at: Int) -> Bool {
        return wordText(toks, tokenIndex(at)) == "do"
    }

    // The statement after `else` if the block is `else if ...`, not
    // `else { if ... }`.
    func elseIf(_ b: [Stmt]?) -> Stmt? {
        guard let b = b, b.count == 1, case .ifStmt = b[0].kind, isPunctIn(toks, tokenIndex(b[0].at) - 1, "else") else {
            return nil
        }
        return b[0]
    }

    // Whether the conditions ask for `#available` (1) or `#unavailable` (-1).
    func availability(_ conds: [Cond]) -> Int {
        for c in conds {
            if case .expr(let e) = c, case .bool = e.kind {
                let n = wordText(toks, tokenIndex(e.at))
                if n == "#available" {
                    return 1
                }
                if n == "#unavailable" {
                    return -1
                }
            }
        }
        return 0
    }

    mutating func builtBranches(_ m: Building, _ s: Stmt, _ out: inout [Stmt]) throws -> Expr {
        // The branches of an `if` with those of the ones after its `else`.
        var bodies: [[Stmt]] = []
        var limited: [Bool] = []
        var chain: [Stmt] = []
        var whole = true
        if case .switchStmt(_, let cases) = s.kind {
            for c in cases {
                bodies.append(c.body)
                limited.append(false)
            }
        }
        var next: Stmt? = s
        while let one = next, case .ifStmt(let conds, let then, let els) = one.kind {
            chain.append(one)
            let which = availability(conds)
            bodies.append(then)
            limited.append(which == 1)
            next = elseIf(els)
            whole = els != nil
            if next == nil, let b = els {
                bodies.append(b)
                limited.append(which == -1)
            }
        }
        var optional = m.builder.has("buildOptional(_:)") ? "buildOptional" : ""
        if optional.isEmpty && m.builder.has("buildIf(_:)") {
            optional = "buildIf"
        }
        if !whole && optional.isEmpty {
            throw m.missing(s, "'buildOptional(_:)'", "'if' statements without an 'else'")
        }
        let either = m.builder.has("buildEither(first:)") && m.builder.has("buildEither(second:)")
        let count = bodies.count
        if count == 0 || (count > 1 && !either) {
            throw m.missing(s, "'buildEither(first:)' and 'buildEither(second:)'", "'if'-'else' and 'switch'")
        }
        let n = builtName()
        var made: [[Stmt]] = []
        for i in 0..<count {
            let at = bodies[i].first?.at ?? s.at
            let end = bodies[i].first?.end ?? s.end
            var inner: [Stmt] = []
            let whole1 = try built(m, bodies[i], at, end, &inner)
            var value = builtConstant(whole1, &inner)
            if limited[i] && m.builder.has("buildLimitedAvailability(_:)") {
                value = m.call("buildLimitedAvailability", [unlabeled(value)], at, end)
            }
            for label in eitherPath(i, count) {
                value = m.call("buildEither", [Arg(label: label, value: value)], at, end)
            }
            if !whole {
                value = m.call(optional, [unlabeled(value)], at, end)
            }
            inner.append(assignBuilt(n, "=", value))
            made.append(inner)
        }
        var all = s
        if case .switchStmt(let subject, let cases) = s.kind {
            var changed: [SwitchCase] = []
            for i in 0..<cases.count {
                let c = cases[i]
                changed.append(SwitchCase(patterns: c.patterns, guardExpr: c.guardExpr, body: made[i], at: c.at, end: c.end))
            }
            all = Stmt.switchStmt(subject, changed).placed(like: s)
        } else {
            var rest: [Stmt]
            if whole {
                rest = made[count - 1]
            } else {
                let none = Expr.null.placed(s.at, end: s.end)
                rest = [assignBuilt(n, "=", m.call(optional, [unlabeled(none)], s.at, s.end))]
            }
            var i = chain.count - 1
            while i >= 0 {
                if case .ifStmt(let conds, _, _) = chain[i].kind {
                    all = Stmt.ifStmt(conds, made[i], rest).placed(like: chain[i])
                    rest = [all]
                }
                i -= 1
            }
        }
        builtVariable(n, all, &out)
        return Expr.name(n).placed(s.at, end: s.end)
    }

    // `for x in xs { x }` puts what its body gives in an array.
    mutating func builtLoop(_ m: Building, _ s: Stmt, _ out: inout [Stmt]) throws -> Expr {
        if !m.builder.has("buildArray(_:)") {
            throw m.missing(s, "'buildArray(_:)'", "'for'..'in' loops")
        }
        let all = builtName()
        var body: [Stmt] = []
        switch s.kind {
        case .forRange(_, _, _, _, let b), .forEach(_, _, _, let b):
            body = b
        default:
            break
        }
        // What takes the element apart and `where` come first.
        var stmts: [Stmt] = []
        while let one = body.first, isOfLoop(one) {
            stmts.append(one)
            body = Array(body.dropFirst())
        }
        let value = try built(m, body, s.at, s.end, &stmts)
        stmts.append(assignBuilt(all, "+=", Expr.array([value]).placed(s.at, end: s.end)))
        var loop = s
        switch s.kind {
        case .forRange(let v, let lo, let hi, let inclusive, _):
            loop = Stmt.forRange(v, lo, hi, inclusive, stmts)
        case .forEach(let vars, let tuple, let seq, _):
            loop = Stmt.forEach(vars, tuple, seq, stmts)
        default:
            break
        }
        loop.namesAt = s.namesAt
        loop = loop.placed(like: s)
        var list = Stmt.varDecl(true, all, nil, Expr.array([]).placed(s.at, end: s.end)).placed(s.at, end: s.end)
        list.namesAt = [s.at]
        list.branches = [loop]
        out.append(list)
        out.append(loop)
        return builtConstant(
            m.call("buildArray", [unlabeled(Expr.name(all).placed(s.at, end: s.end))], s.at, s.end), &out)
    }

    // Whether the parser wrote `s` at the start of a loop's body.
    func isOfLoop(_ s: Stmt) -> Bool {
        switch s.kind {
        case .ifStmt(_, let b, _), .guardStmt(_, let b):
            guard b.count == 1, case .continueStmt = b[0].kind else {
                return false
            }
            return b[0].at == noPlace || b[0].at == s.at
        case .varDecl(_, _, _, let value):
            guard var e = value else {
                return false
            }
            if case .cast(let x, _, _) = e.kind {
                e = x
            }
            if case .name(let n) = e.kind {
                return n.hasPrefix("$element")
            }
            return false
        default:
            return false
        }
    }
}
