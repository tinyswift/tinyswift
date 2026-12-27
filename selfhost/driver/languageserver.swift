// `tinyswift lsp`: a Language Server Protocol server on standard input and
// output, ported from src/lsp.rs. It keeps the open documents, checks the
// module a document belongs to (the whole package when it is in one, with
// the editor's unsaved text) after every change and publishes the error, and
// answers requests for formatting, symbols, definitions, hovers, references,
// renaming, quick fixes and completions.
import Foundation

// The client can't be read from or written to.
struct ConnectionError: Error {
    let message: String
}

// A mistake in a request.
struct RequestError: Error {
    let code: Int
    let message: String
}

// Reads messages: headers, an empty line and the body.
struct MessageReader {
    var bytes: [UInt8] = []
    var pos = 0

    // Reads more, and says whether there was any.
    mutating func fill() -> Bool {
        let size = 65536
        let buffer = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
        defer { buffer.deallocate() }
        let n = c_read(0, buffer, size)
        if n <= 0 {
            return false
        }
        if pos > 0 {
            bytes = Array(bytes[pos...])
            pos = 0
        }
        for i in 0..<n {
            bytes.append(buffer[i])
        }
        return true
    }

    // The next line without its end, or nil at the end of the input.
    mutating func lineBytes() -> [UInt8]? {
        var end = pos
        while true {
            while end < bytes.count && bytes[end] != 10 {
                end += 1
            }
            if end < bytes.count {
                break
            }
            let seen = end - pos
            if !fill() {
                if seen == 0 {
                    return nil
                }
                break
            }
            end = pos + seen
        }
        let line = Array(bytes[pos..<end])
        pos = min(end + 1, bytes.count)
        return line
    }

    // The next line without the spaces around it, or nil at the end of the
    // input.
    mutating func line() -> String? {
        return lineBytes().map { String(decoding: $0, as: UTF8.self).trimmingCharacters(in: .whitespacesAndNewlines) }
    }

    // The next message's body, or nil at the end of the input.
    mutating func message() throws -> [UInt8]? {
        let header = "Content-Length:"
        var length: Int? = nil
        while true {
            guard let l = line() else {
                return nil
            }
            if l.hasPrefix(header) {
                length = Int(String(l.dropFirst(header.count)).trimmingCharacters(in: .whitespaces))
            } else if l.isEmpty, let n = length, n >= 0 {
                while bytes.count - pos < n {
                    if !fill() {
                        throw ConnectionError(message: "failed to fill whole buffer")
                    }
                }
                let body = Array(bytes[pos..<(pos + n)])
                pos += n
                return body
            }
        }
    }
}

// Serves one client until it sends `exit` or closes the input. `source` is
// the library's.
func serveLanguage(_ source: String) throws -> Int32 {
    let server = LanguageServer(try parseLibrary(source))
    var input = MessageReader()
    while true {
        let bytes = try input.message()
        if bytes == nil {
            break
        }
        guard let message = parseJSON(bytes!) else {
            continue
        }
        let method = message.get("method")?.text ?? ""
        if method == "exit" {
            break
        }
        var reply = JSONField("result", .null)
        do {
            reply = JSONField("result", try server.handle(method, message.get("params") ?? .null))
        } catch let e as RequestError {
            let error = [JSONField("code", .int(e.code)), JSONField("message", .string(e.message))]
            reply = JSONField("error", .object(error))
        }
        if let id = message.get("id") {
            server.out.append(.object([JSONField("jsonrpc", .string("2.0")), JSONField("id", id), reply]))
        }
        for m in server.out {
            let body = m.encoded
            if !writeAll(1, "Content-Length: \(body.utf8.count)\r\n\r\n\(body)") {
                throw ConnectionError(message: systemError())
            }
        }
        server.out = []
    }
    return 0
}

// A file of the module being edited, with the editor's text if it is open.
struct ModuleFile {
    let uri: String
    let document: Document
}

// What the last successful check of a file found: its text then, and the
// types in it.
struct CheckedFile {
    let document: Document
    var types: [NamedType] = []

    init(_ document: Document) {
        self.document = document
    }
}

// A place in a file.
struct Location {
    let file: ModuleFile
    let at: Int
    let end: Int

    var range: JSONValue {
        return file.document.range(at, end)
    }

    var json: JSONValue {
        return .object([JSONField("uri", .string(file.uri)), JSONField("range", range)])
    }
}

struct Completion {
    let label: String
    let kind: Int

    var json: JSONValue {
        return .object([JSONField("label", .string(label)), JSONField("kind", .int(kind))])
    }
}

final class LanguageServer {
    let library: Library
    // The open documents, by URI, and other files as they were last read.
    var documents: [String: Document] = [:]
    var filesRead: [String: Document] = [:]
    // The file with an error showing, if there is one, and the quick fixes
    // for it.
    var published: String? = nil
    var actions: [JSONValue] = []
    // Messages to send.
    var out: [JSONValue] = []
    var checked: [String: CheckedFile] = [:]

    init(_ library: Library) {
        self.library = library
    }

    // Answers a request, or does what a notification says.
    func handle(_ method: String, _ params: JSONValue) throws -> JSONValue {
        let uri = params.at(["textDocument", "uri"])?.text ?? ""
        switch method {
        case "initialize":
            return capabilities()
        case "shutdown":
            return .null
        case "textDocument/didOpen":
            documents[uri] = Document(params.at(["textDocument", "text"])?.text ?? "")
            check(uri)
            return .null
        case "textDocument/didChange":
            if let text = params.get("contentChanges")?.elements?.last?.get("text")?.text {
                documents[uri] = Document(text)
                check(uri)
            }
            return .null
        case "textDocument/didSave":
            check(uri)
            return .null
        case "textDocument/didClose":
            documents[uri] = nil
            if published == uri {
                published = nil
                publish(uri, [])
            }
            return .null
        case "textDocument/codeAction":
            return .array(uri == published ? actions : [])
        case "textDocument/formatting", "textDocument/documentSymbol", "textDocument/definition", "textDocument/hover",
                "textDocument/references", "textDocument/rename", "textDocument/completion":
            guard let d = document(uri) else {
                throw RequestError(code: -32601, message: "unknown method '\(method)'")
            }
            let line = params.at(["position", "line"])?.integer ?? 0
            let column = params.at(["position", "character"])?.integer ?? 0
            return try answer(method, uri, d, d.offset(line, column), params)
        default:
            if method.hasPrefix("$/") || params.get("textDocument") != nil {
                return .null
            }
            throw RequestError(code: -32601, message: "unknown method '\(method)'")
        }
    }

    func capabilities() -> JSONValue {
        let yes = JSONValue.bool(true)
        let sync = JSONValue.object([JSONField("openClose", yes), JSONField("change", .int(1))])
        let completion = JSONValue.object([JSONField("triggerCharacters", .array([.string(".")]))])
        return .object([
            JSONField(
                "capabilities",
                    .object([
                    JSONField("textDocumentSync", sync),
                    JSONField("documentFormattingProvider", yes),
                    JSONField("documentSymbolProvider", yes),
                    JSONField("definitionProvider", yes),
                    JSONField("hoverProvider", yes),
                    JSONField("referencesProvider", yes),
                    JSONField("renameProvider", yes),
                    JSONField("codeActionProvider", yes),
                    JSONField("completionProvider", completion),
            ])),
            JSONField(
                "serverInfo",
                    .object([JSONField("name", .string("tinyswift")), JSONField("version", .string(toolVersion))])),
        ])
    }

    // Answers a request about the document `d`, and the position `at` in it
    // if it has one.
    func answer(_ method: String, _ uri: String, _ d: Document, _ at: Int, _ params: JSONValue) throws -> JSONValue {
        switch method {
        case "textDocument/formatting":
            guard let new = try? String(formatSource(d.chars)), new != d.text else {
                return .array([])
            }
            return .array([.object([JSONField("range", d.range(0, d.chars.count)), JSONField("newText", .string(new))])])
        case "textDocument/documentSymbol":
            return .array(symbols(d, moduleFiles(uri).options.dependencies).map { $0.json(d) })
        case "textDocument/definition":
            guard let name = d.name(at) else {
                return .null
            }
            return .array(lookup(uri, name).map { $0.json })
        case "textDocument/hover":
            guard let name = d.name(at) else {
                return .null
            }
            return hover(uri, d, at, name)
        case "textDocument/references":
            // By name: shadowing is not told apart.
            guard let name = d.name(at) else {
                return .array([])
            }
            return .array(occurrences(uri, name).map { $0.json })
        case "textDocument/rename":
            return try rename(uri, d.name(at), params.get("newName")?.text ?? "")
        default:
            return .array(complete(uri, d, at).map { $0.json })
        }
    }

    // The type of `name`, if the checker found it, and its declaration.
    func hover(_ uri: String, _ d: Document, _ at: Int, _ name: String) -> JSONValue {
        var parts: [String] = []
        if let t = typeAt(uri, d, at, name) {
            parts.append("\(name): \(t)")
        }
        if let found = lookup(uri, name).first {
            let chars = found.file.document.chars
            var start = found.at
            while start > 0 && chars[start - 1] != "\n" {
                start -= 1
            }
            var end = found.at
            while end < chars.count && chars[end] != "\n" {
                end += 1
            }
            while start < end && chars[start].isWhitespace {
                start += 1
            }
            while end > start && chars[end - 1].isWhitespace {
                end -= 1
            }
            while end > start && chars[end - 1] == "{" {
                end -= 1
            }
            while end > start && chars[end - 1].isWhitespace {
                end -= 1
            }
            parts.append(String(chars[start..<end]))
        }
        if parts.isEmpty {
            return .null
        }
        let value = parts.map { "```swift\n\($0)\n```" }.joined(separator: "\n")
        return .object([
            JSONField("contents", .object([JSONField("kind", .string("markdown")), JSONField("value", .string(value))])),
        ])
    }

    // Renames every occurrence of a name that the module declares (by name,
    // like references).
    func rename(_ uri: String, _ name: String?, _ newName: String) throws -> JSONValue {
        guard let name = name else {
            throw RequestError(code: -32602, message: "there is no name here to rename")
        }
        let tokens = Document(newName).allTokens
        if tokens.count != 2 || !isIdentToken(tokens[0], newName) {
            throw RequestError(code: -32602, message: "'\(newName)' is not a valid identifier")
        }
        if lookup(uri, name).isEmpty
            && !moduleFiles(uri).files.contains(where: { declaredNames($0.document.allTokens).contains(name) })
        {
            throw RequestError(code: -32602, message: "'\(name)' is not declared in this module")
        }
        var changes: [JSONField] = []
        var edits: [JSONValue] = []
        let found = occurrences(uri, name)
        for i in 0..<found.count {
            edits.append(.object([JSONField("range", found[i].range), JSONField("newText", .string(newName))]))
            if i + 1 == found.count || found[i + 1].file.uri != found[i].file.uri {
                changes.append(JSONField(found[i].file.uri, .array(edits)))
                edits = []
            }
        }
        return .object([JSONField("changes", .object(changes))])
    }

    // An open document, or the file.
    func document(_ uri: String) -> Document? {
        if let d = documents[uri] {
            return d
        }
        guard let text = try? String(contentsOfFile: pathOf(uri), encoding: .utf8) else {
            return nil
        }
        if let known = filesRead[uri], known.text == text {
            return known
        }
        let d = Document(text)
        filesRead[uri] = d
        return d
    }

    func moduleFile(_ uri: String) -> ModuleFile {
        return ModuleFile(uri: uri, document: document(uri) ?? Document(""))
    }

    // The files of the module `uri` belongs to, and how to check them. Test
    // files are checked with the package's sources and the other tests.
    func moduleFiles(_ uri: String) -> (files: [ModuleFile], options: Options) {
        var o = Options()
        o.command = "check"
        let path = pathOf(uri)
        guard let root = directoriesAround(path).first(where: { fileExists(joinPath($0, manifestName)) }),
            let package = try? loadPackage(root)
        else {
            return (files: [moduleFile(uri)], options: o)
        }
        let dependencies = (try? resolveDependencies(package, update: false)) ?? []
        o.module = package.module
        var files: [ModuleFile] = []
        for d in dependencies {
            o.dependencies.append(d.package.module)
            for f in d.package.sources {
                let file = moduleFile(uriOf(f))
                o.fileModules[file.uri] = d.package.module
                files.append(file)
            }
        }
        let isTest = path.hasPrefix(joinPath(root, "Tests") + "/")
        for f in package.sources where !isTest || fileName(f) != "main.swift" {
            files.append(moduleFile(uriOf(f)))
        }
        if isTest {
            files += package.tests.map { moduleFile(uriOf($0)) }
        }
        if !files.contains(where: { $0.uri == uri }) {
            files.append(moduleFile(uri))
        }
        return (files: files, options: o)
    }

    // The type of `name` at `at`, from the last successful check of the file
    // if its text is unchanged: that of the shortest expression or
    // declaration that is the name or ends in `.name`. (What the checker
    // makes of an expression has its place but other names.) In generic
    // code, which is checked for each instance, it is the first type in
    // alphabetical order.
    func typeAt(_ uri: String, _ d: Document, _ at: Int, _ name: String) -> String? {
        guard let file = checked[uri], file.document.text == d.text else {
            return nil
        }
        let word = Array(name)
        let member = Array("." + name)
        var best: NamedType? = nil
        for t in file.types where t.at <= at && at <= t.end && t.name == name {
            let (length, least) = (t.end - t.at, best.map { $0.end - $0.at } ?? Int.max)
            if length > least || (length == least && t.type >= best!.type) {
                continue
            }
            let isMember = at >= t.end - word.count && t.end - t.at >= member.count
                && d.holds(member, t.end - member.count, t.end)
            if isMember || d.holds(word, t.at, t.end) {
                best = t
            }
        }
        return best?.type
    }

    // The type that the last successful check gave `name` nearest before
    // `at` (the text may have changed since, as while typing `x.`).
    func checkedType(_ uri: String, _ name: String, _ at: Int) -> String? {
        guard let file = checked[uri] else {
            return nil
        }
        let word = Array(name)
        var best: NamedType? = nil
        for t in file.types where t.at <= at && t.name == name && file.document.holds(word, t.at, t.end) {
            if best == nil || t.at > best!.at || (t.at == best!.at && t.type < best!.type) {
                best = t
            }
        }
        return best?.type
    }

    // Checks the module of `uri` and publishes its error.
    func check(_ uri: String) {
        let (files, options) = moduleFiles(uri)
        let sources = Sources()
        if pathOf(uri).split(separator: "/").contains("Tests") {
            for f in files where fileName(pathOf(f.uri)) != "main.swift" {
                sources.add(f.uri, characters: f.document.chars)
            }
            do {
                try addTestRunner(sources, options, library)
            } catch {
                // The check finds the mistake.
                sources.clear()
            }
        }
        if sources.names.isEmpty {
            for f in files {
                sources.add(f.uri, characters: f.document.chars)
            }
        }
        let recorder = TypeRecorder()
        var error: Diagnostic? = nil
        do {
            try checkSources(sources, options, library, recorder)
            keepTypes(files, sources, recorder)
        } catch let e as Diagnostic {
            error = e
        } catch {
            // The program uses something that is not ported.
        }
        actions = []
        var fresh: JSONValue? = nil
        var freshURI: String? = nil
        if let e = error, let place = location(files, sources, e.at, sources.end(e)) {
            let shown = JSONValue.object([
                JSONField("range", place.range),
                JSONField("severity", .int(1)),
                JSONField("source", .string("tinyswift")),
                JSONField("message", .string(([e.message] + e.notes).joined(separator: "\n"))),
            ])
            fresh = shown
            freshURI = place.file.uri
            actions = sources.fixes(e).compactMap { fix in
                location(files, sources, fix.at, fix.end).map { quickFix(fix, $0, shown) }
            }
        }
        // Clear what was shown before (and this document), then show the
        // new one.
        var old = [uri]
        if let p = published, p != uri {
            old = p < uri ? [p, uri] : [uri, p]
        }
        for u in old where u != freshURI {
            publish(u, [])
        }
        if let u = freshURI, let d = fresh {
            publish(u, [d])
        }
        published = freshURI
    }

    // Keeps the types of a successful check, by file.
    func keepTypes(_ files: [ModuleFile], _ sources: Sources, _ recorder: TypeRecorder) {
        var found = sources.names.map { _ in [NamedType]() }
        for t in recorder.types {
            let i = sources.fileOf(t.at)
            let start = sources.starts[i]
            let next = i + 1 < sources.starts.count ? sources.starts[i + 1] : sources.chars.count
            let end = t.end >= 0 ? t.end : sources.tokenEnd(t.at)
            if t.at < end && end <= next {
                found[i].append(NamedType(at: t.at - start, end: end - start, name: t.name, type: t.type))
            }
        }
        for f in files {
            var file = CheckedFile(f.document)
            if let i = sources.names.firstIndex(of: f.uri) {
                file.types = found[i]
            }
            checked[f.uri] = file
        }
    }

    // What is from `at` to `end` in `sources`, if that is in one of `files`.
    func location(_ files: [ModuleFile], _ sources: Sources, _ at: Int, _ end: Int) -> Location? {
        let i = sources.fileOf(at)
        guard let file = files.first(where: { $0.uri == sources.names[i] }) else {
            return nil
        }
        let start = sources.starts[i]
        return Location(file: file, at: at - start, end: min(max(at, end) - start, file.document.chars.count))
    }

    func quickFix(_ fix: FixIt, _ place: Location, _ error: JSONValue) -> JSONValue {
        let edit = JSONValue.object([JSONField("range", place.range), JSONField("newText", .string(fix.text))])
        let changes = JSONValue.object([JSONField(place.file.uri, .array([edit]))])
        return .object([
            JSONField("title", .string(fix.title)),
            JSONField("kind", .string("quickfix")),
            JSONField("isPreferred", .bool(true)),
            JSONField("diagnostics", .array([error])),
            JSONField("edit", .object([JSONField("changes", changes)])),
        ])
    }

    func publish(_ uri: String, _ errors: [JSONValue]) {
        out.append(
                .object([
                JSONField("jsonrpc", .string("2.0")),
                JSONField("method", .string("textDocument/publishDiagnostics")),
                JSONField("params", .object([JSONField("uri", .string(uri)), JSONField("diagnostics", .array(errors))])),
        ]))
    }

    // The declarations named `name` in the module of `uri`.
    func lookup(_ uri: String, _ name: String) -> [Location] {
        let (files, options) = moduleFiles(uri)
        var out: [Location] = []
        for f in files {
            for s in symbols(f.document, options.dependencies) {
                for x in [s] + s.children where x.name == name {
                    out.append(Location(file: f, at: x.nameAt, end: x.nameEnd))
                }
            }
        }
        return out
    }

    // Where the identifier `name` is in the module of `uri`.
    func occurrences(_ uri: String, _ name: String) -> [Location] {
        var out: [Location] = []
        for f in moduleFiles(uri).files {
            for t in f.document.allTokens where isIdentToken(t, name) {
                out.append(Location(file: f, at: t.at, end: t.end))
            }
        }
        return out
    }

    // Completions at `at` of the document `d`: after a `.`, the members of
    // the receiver's type when it can be told (a type name, `self`, or a
    // variable declared with a type or initialized by a call of one), else
    // the enum cases; elsewhere the keywords, the module's declarations, the
    // names declared earlier in the file and the library's. Only names that
    // start with the word being typed.
    func complete(_ uri: String, _ d: Document, _ at: Int) -> [Completion] {
        let start = d.wordStart(at)
        let word = String(d.chars[start..<at])
        var before = start
        while before > 0 && (d.chars[before - 1] == " " || d.chars[before - 1] == "\t") {
            before -= 1
        }
        // The module's declarations, this document without the line being
        // edited (which may not parse yet).
        let (files, options) = moduleFiles(uri)
        let line = d.lineOf(at)
        let lineEnd = line + 1 < d.lines.count ? d.lines[line + 1] - 1 : d.chars.count
        let edited = Document(String(d.chars[..<d.lines[line]]) + String(d.chars[lineEnd...]))
        var declared: [Symbol] = []
        for f in files {
            declared += symbols(f.uri == uri ? edited : f.document, options.dependencies)
        }
        var kinds: [String: Int] = [:]
        func add(_ name: String, _ kind: Int) {
            if !name.isEmpty && name.hasPrefix(word) && kinds[name] == nil {
                kinds[name] = kind
            }
        }
        if before > 0 && d.chars[before - 1] == "." {
            let from = d.wordStart(before - 1)
            let receiver = String(d.chars[from..<(before - 1)])
            var type: String? = nil
            if let first = receiver.first {
                let tokens = d.tokens(at) ?? []
                if first.isUppercase {
                    type = receiver
                } else if receiver == "self" {
                    type = enclosingType(tokens)
                } else {
                    type = checkedType(uri, receiver, from) ?? declaredType(tokens, receiver)
                }
            }
            if let t = type {
                if t == "String" {
                    stringMembers.forEach { add($0, SymbolKind.method.completion) }
                } else if t.hasPrefix("[") {
                    arrayMembers.forEach { add($0, SymbolKind.method.completion) }
                } else {
                    for s in declared where s.name == t || s.name == "extension " + t {
                        s.children.forEach { add($0.name, $0.kind.completion) }
                    }
                }
            } else if receiver.isEmpty {
                // An implicit member (`.north`): the enums' cases.
                for s in declared where s.kind == .enumType {
                    for c in s.children where c.kind == .enumMember {
                        add(c.name, c.kind.completion)
                    }
                }
            }
        } else {
            for s in declared where !s.name.hasPrefix("extension ") {
                add(s.name, s.kind.completion)
            }
            declaredNames(d.tokens(start) ?? []).forEach { add($0, SymbolKind.variable.completion) }
            libraryFunctions.forEach { add($0, SymbolKind.function.completion) }
            libraryStructs.forEach { add($0, SymbolKind.structType.completion) }
            keywordCompletions.forEach { add($0, 14) }
        }
        return kinds.keys.sorted().map { Completion(label: $0, kind: kinds[$0]!) }
    }
}

let keywordCompletions = [
    "actor", "as", "async", "await", "break", "case", "catch", "class", "consume", "consuming", "continue",
    "default", "defer", "deinit", "do", "else", "enum", "extension", "false", "fileprivate", "for", "func",
    "guard", "if", "import", "in", "init", "inout", "internal", "is", "let", "mutating", "nil", "private",
    "protocol", "public", "repeat", "return", "self", "static", "struct", "switch", "throw", "throws", "true",
    "try", "typealias", "unsafe", "var", "where", "while",
]

// Library functions and types that every program can use.
let libraryFunctions = ["print", "readLine", "min", "max", "abs", "precondition", "fatalError"]
let libraryStructs = [
    "Int", "Double", "Float", "Bool", "String", "Character", "Array", "Dictionary", "Task",
]

let stringMembers = [
    "count", "isEmpty", "first", "last", "uppercased", "lowercased", "hasPrefix", "hasSuffix", "contains",
    "split", "reversed", "sorted", "map", "filter", "utf8", "unicodeScalars", "append", "indices",
    "dropFirst", "dropLast", "prefix", "suffix", "starts", "joined",
]

let arrayMembers = [
    "count", "isEmpty", "first", "last", "append", "insert", "remove", "removeLast", "removeFirst",
    "removeAll", "popLast", "contains", "firstIndex", "map", "compactMap", "flatMap", "filter", "reduce",
    "forEach", "sorted", "sort", "reversed", "enumerated", "indices", "min", "max", "joined", "allSatisfy",
    "dropFirst", "dropLast", "prefix", "suffix", "swapAt",
]

func fileExists(_ path: String) -> Bool {
    return FileManager.default.fileExists(atPath: path)
}

// The directories `path` is in, the innermost first.
func directoriesAround(_ path: String) -> [String] {
    var out: [String] = []
    var path = path
    while let parent = parentPath(path) {
        out.append(parent)
        path = parent
    }
    return out + [path.hasPrefix("/") ? "/" : "."]
}

// The path that a `file:` URI names.
func pathOf(_ uri: String) -> String {
    let raw = Array(uri.utf8)
    var i = uri.hasPrefix("file://") ? 7 : 0
    var out: [UInt8] = []
    while i < raw.count {
        if raw[i] == 37, i + 2 < raw.count, let high = hexDigit(raw[i + 1]), let low = hexDigit(raw[i + 2]) {
            out.append(UInt8(high * 16 + low))
            i += 3
        } else {
            out.append(raw[i])
            i += 1
        }
    }
    return String(decoding: out, as: UTF8.self)
}

func uriOf(_ path: String) -> String {
    let digits = Array("0123456789ABCDEF")
    var out = "file://"
    for b in (realPath(path) ?? path).utf8 {
        let c = Character(Unicode.Scalar(b))
        if b < 128 && (isASCIIWord(c) || "/.~".contains(c)) {
            out.append(c)
        } else {
            out += "%\(digits[Int(b) / 16])\(digits[Int(b) % 16])"
        }
    }
    return out
}
