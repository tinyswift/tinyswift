// `tinyswift import-c header.h`, ported from src/cheader.rs: Swift
// declarations for a C header's functions, structs and integer constants.
// What it does not understand becomes a `// skipped:` comment saying why.
//
// The header goes through the C preprocessor (`cc -E -dD`) if there is one,
// so macros work and the types of included headers are known; only the
// declarations of the header itself are imported.
//
// Any change to the rules must be made in src/cheader.rs too.
import Foundation

// A C type, by its name in Swift.
enum CType {
    case void
    // A scalar or a struct.
    case value(String)
    case pointer(String)
    // `void *`, or a pointer to a struct the header doesn't define.
    case handle(String)
}

func swiftName(_ t: CType) -> String {
    switch t {
    case .void:
        return "Void"
    case .value(let name), .pointer(let name), .handle(let name):
        return name
    }
}

func pointer(to t: CType, const: Bool) -> CType {
    if case .void = t {
        return .handle(const ? "UnsafeRawPointer" : "UnsafeMutableRawPointer")
    }
    return .pointer("\(const ? "UnsafePointer" : "UnsafeMutablePointer")<\(swiftName(t))>")
}

// Why a declaration is not imported.
struct NotImported: Error {
    let why: String
}

// `const char *name` in parts: the words of the type, whether each pointer
// is `const`, and the name.
struct Declarator {
    var words: [String] = []
    var stars: [Bool] = []
    var name = ""
}

enum CText {
    // Whether `b` can be in a C identifier or number. As C compilers do,
    // this takes everything outside ASCII for a letter.
    static func isWord(_ b: UInt8) -> Bool {
        return (b >= 97 && b <= 122) || (b >= 65 && b <= 90) || isDigit(b) || b == 95 || b >= 128
    }

    // Whether that is all there is in `t`.
    static func isWord(_ t: String) -> Bool {
        return !Array(t.utf8).contains(where: { !isWord($0) })
    }

    static func isDigit(_ b: UInt8) -> Bool {
        return b >= 48 && b <= 57
    }

    static func isSpace(_ b: UInt8) -> Bool {
        return b == 32 || (b >= 9 && b <= 13)
    }

    static func string(_ bytes: [UInt8], _ from: Int, _ to: Int) -> String {
        return String(decoding: Array(bytes[from..<to]), as: UTF8.self)
    }

    // Removes comments and joins continued lines. What looks like a comment
    // in a string (`#define ALL "/*"`) stays.
    static func withoutComments(_ b: [UInt8]) -> [UInt8] {
        let (newline, slash, star, backslash): (UInt8, UInt8, UInt8, UInt8) = (10, 47, 42, 92)
        var out: [UInt8] = []
        // The quote that ends the string or character here, or 0.
        var quote: UInt8 = 0
        var i = 0
        while i < b.count {
            let next = i + 1 < b.count ? b[i + 1] : 0
            if b[i] == backslash && next == newline {
                i += 2
            } else if quote != 0 {
                if b[i] == backslash && i + 1 < b.count {
                    out.append(b[i])
                    i += 1
                } else if b[i] == quote || b[i] == newline {
                    quote = 0
                }
                out.append(b[i])
                i += 1
            } else if b[i] == slash && next == star {
                i += 2
                while i + 1 < b.count && !(b[i] == star && b[i + 1] == slash) {
                    i += 1
                }
                i += 2
                out.append(32)
            } else if b[i] == slash && next == slash {
                while i < b.count && b[i] != newline {
                    i += 1
                }
            } else {
                if b[i] == 34 || b[i] == 39 {
                    quote = b[i]
                }
                out.append(b[i])
                i += 1
            }
        }
        return out
    }

    // Splits C source into identifiers, numbers and punctuation.
    static func tokens(_ b: [UInt8]) -> [String] {
        var out: [String] = []
        var i = 0
        while i < b.count {
            let start = i
            while i < b.count && isWord(b[i]) {
                i += 1
            }
            if i == start {
                i += 1
                if isSpace(b[start]) {
                    continue
                }
            }
            out.append(string(b, start, i))
        }
        return out
    }

    // The parts of `b` between spaces.
    static func words(_ b: [UInt8]) -> [String] {
        var out: [String] = []
        var i = 0
        while i < b.count {
            let start = i
            while i < b.count && !isSpace(b[i]) {
                i += 1
            }
            if i > start {
                out.append(string(b, start, i))
            }
            i += 1
        }
        return out
    }

    // Whether `t` is a name, not a number or punctuation.
    static func isName(_ t: String) -> Bool {
        guard let b = Array(t.utf8).first else {
            return false
        }
        return isWord(b) && !isDigit(b)
    }

    // The value of a C integer constant, `42`, `052` or `0x2aUL`, and how
    // Swift writes it.
    static func integer(_ text: String) -> (value: Int, swift: String)? {
        var b = Array(text.utf8)
        while let last = b.last, last == 117 || last == 85 || last == 108 || last == 76 {
            b.removeLast()
        }
        var prefix = ""
        var radix = 10
        if b.count > 1 && b[0] == 48 {
            let hex = b[1] == 120 || b[1] == 88
            prefix = hex ? "0x" : "0o"
            radix = hex ? 16 : 8
            b = Array(b[(hex ? 2 : 1)...])
        }
        if b.isEmpty {
            return nil
        }
        var value = 0
        for c in b {
            var digit = 99
            if isDigit(c) {
                digit = Int(c) - 48
            } else if c >= 97 && c <= 102 {
                digit = Int(c) - 87
            } else if c >= 65 && c <= 70 {
                digit = Int(c) - 55
            }
            if digit >= radix || value > (Int.max - digit) / radix {
                return nil
            }
            value = value * radix + digit
        }
        return (value, prefix + String(decoding: b, as: UTF8.self))
    }

    // Whether `name` is reserved for the C implementation (`__x`, `_X`).
    static func isReserved(_ name: String) -> Bool {
        let b = Array(name.utf8)
        return b.count > 1 && b[0] == 95 && (b[1] == 95 || (b[1] >= 65 && b[1] <= 90))
    }

    // Whether all of `t` after `__` is capitals, digits and `_`.
    static func isMacro(_ t: String) -> Bool {
        let b = Array(t.utf8)
        if b.count < 3 || b[0] != 95 || b[1] != 95 {
            return false
        }
        for c in b[2...] where !((c >= 65 && c <= 90) || isDigit(c) || c == 95) {
            return false
        }
        return true
    }

    // The part of `s` before the first of `stops`.
    static func upTo(_ s: String, _ stops: [UInt8]) -> String {
        let b = Array(s.utf8)
        var end = 0
        while end < b.count && !stops.contains(b[end]) {
            end += 1
        }
        return string(b, 0, end)
    }

    static func after(_ prefix: String, _ s: String) -> String? {
        return s.hasPrefix(prefix) ? String(s.dropFirst(prefix.count)) : nil
    }

    // Drops what system headers wrap declarations in: attributes and asm
    // labels with their arguments, `restrict`, and all-capitals macros such
    // as `__BEGIN_DECLS` and `__THROW`.
    static func withoutNoise(_ toks: [String]) -> [String] {
        let attributes = ["__attribute__", "__attribute", "__asm__", "__asm", "asm", "__declspec"]
        let dropped = [
            "__restrict", "restrict", "__restrict__", "__extension__", "_Noreturn", "__inline", "__wur",
        ]
        var out: [String] = []
        var i = 0
        while i < toks.count {
            let t = toks[i]
            // Most tokens need no closer look.
            if !(t.hasPrefix("_") || t == "asm" || t == "restrict") {
                out.append(t)
                i += 1
                continue
            }
            let withArguments =
                attributes.contains(t) || t.hasPrefix("__attr_") || t.hasPrefix("__nonnull")
                || t.hasPrefix("__fortified_attr")
            if withArguments && i + 1 < toks.count && toks[i + 1] == "(" {
                var depth = 0
                i += 1
                while i < toks.count {
                    if toks[i] == "(" {
                        depth += 1
                    } else if toks[i] == ")" {
                        depth -= 1
                        if depth == 0 {
                            break
                        }
                    }
                    i += 1
                }
            } else if !withArguments && !dropped.contains(t) && !isMacro(t) {
                out.append(t)
            }
            i += 1
        }
        return out
    }

    // Splits a list at its commas, or another `separator`: those outside
    // parentheses, unless `nested` ones count too.
    static func split(_ toks: [String], at separator: String = ",", nested: Bool = false) -> [[String]] {
        var out: [[String]] = []
        var part: [String] = []
        var depth = 0
        for t in toks {
            if t == separator && (nested || depth == 0) {
                out.append(part)
                part = []
                continue
            }
            if t == "(" {
                depth += 1
            } else if t == ")" {
                depth -= 1
            }
            part.append(t)
        }
        return out + [part]
    }

    // The type words and pointers in `toks`, without a name.
    static func typeParts(_ toks: [String]) -> Declarator {
        var d = Declarator()
        for t in toks {
            if t == "*" {
                d.stars.append(false)
            } else if t == "const" && !d.stars.isEmpty {
                d.stars[d.stars.count - 1] = true
            } else {
                d.words.append(t)
            }
        }
        return d
    }

    static func declarator(_ toks: [String]) -> Declarator? {
        guard let name = toks.last, isName(name) else {
            return nil
        }
        var d = typeParts(Array(toks[..<(toks.count - 1)]))
        d.name = name
        return d
    }

    // The Swift name of a C scalar type, as Swift imports it.
    static func scalar(_ words: [String]) -> String? {
        let unsigned = words.contains("unsigned")
        let rest = words.filter { $0 != "unsigned" && $0 != "signed" && $0 != "int" }
        switch rest.joined(separator: " ") {
        case "":
            return unsigned ? "UInt32" : words.isEmpty ? nil : "Int32"
        case "char":
            return unsigned ? "UInt8" : "Int8"
        case "short":
            return unsigned ? "UInt16" : "Int16"
        case "long":
            return unsigned ? "UInt" : "Int"
        case "long long":
            return unsigned ? "UInt64" : "Int64"
        case "float":
            return "Float"
        case "double":
            return "Double"
        case "bool", "_Bool":
            return "Bool"
        case "int8_t":
            return "Int8"
        case "int16_t":
            return "Int16"
        case "int32_t":
            return "Int32"
        case "int64_t":
            return "Int64"
        case "uint8_t":
            return "UInt8"
        case "uint16_t":
            return "UInt16"
        case "uint32_t":
            return "UInt32"
        case "uint64_t":
            return "UInt64"
        case "size_t", "ssize_t", "ptrdiff_t", "intptr_t":
            return "Int"
        case "uintptr_t":
            return "UInt"
        default:
            return nil
        }
    }

    // A C name that is a Swift keyword, in backquotes.
    static func swiftIdentifier(_ n: String) -> String {
        let keywords = [
            "in", "func", "var", "let", "self", "class", "struct", "protocol", "inout", "is", "as", "where",
            "repeat",
        ]
        return keywords.contains(n) ? "`\(n)`" : n
    }
}

final class HeaderImporter {
    // Struct tags and typedef names: their Swift names.
    var structs: [String: String] = [:]
    // `typedef <scalar> name;`
    var aliases: [String: CType] = [:]
    // Struct tags with a definition, even one that couldn't be imported.
    var complete: [String: Bool] = [:]
    // `typedef struct tag alias;` seen before the struct: alias to tag.
    var forward: [String: String] = [:]
    var out: [String] = []
    // The structs of included headers.
    var extra: [String: String] = [:]
    // The tokens, and which are the header's own.
    var toks: [String] = []
    var own: [Bool] = []

    init() {}

    func skip(_ what: String, _ why: String) {
        out.append("// skipped: \(what): \(why)")
    }

    // The type spelled by the words and pointers of `d`.
    func type(_ d: Declarator) throws -> CType {
        let words = d.words.filter { $0 != "const" && $0 != "volatile" && $0 != "extern" }
        var t = CType.void
        // The pointers that are not in `t` yet, and whether what the first
        // one points to is const.
        var stars = d.stars
        var const = d.words.contains("const")
        if words == ["void"] {
        } else if words.count == 2 && words[0] == "struct" {
            if let name = structs[words[1]] {
                t = .value(name)
            } else if !stars.isEmpty && complete[words[1]] == nil {
                // A pointer to an incomplete struct: a handle.
                t = .handle("OpaquePointer")
                const = stars.removeFirst()
            } else {
                throw NotImported(why: "struct '\(words[1])' is not supported")
            }
        } else if words.count == 1, let name = structs[words[0]] {
            t = .value(name)
        } else if words.count == 1, let tag = forward[words[0]] {
            return try type(Declarator(words: ["struct", tag], stars: d.stars))
        } else if words.count == 1, let alias = aliases[words[0]] {
            t = alias
        } else if let name = CText.scalar(words) {
            t = .value(name)
        } else {
            throw NotImported(why: "type '\(words.joined(separator: " "))' is not supported")
        }
        for star in stars {
            t = pointer(to: t, const: const)
            const = star
        }
        return t
    }

    // `struct tag { fields }` as a Swift struct named `name`. Returns
    // whether it could be imported.
    func structure(_ name: String, _ body: [String]) -> Bool {
        var fields: [String] = []
        do {
            for decl in CText.split(body, at: ";", nested: true) where !decl.isEmpty {
                // `int32_t v[4]`: a C array, imported as Swift does, as a
                // tuple.
                let n = decl.count
                if n >= 3 && decl[n - 3] == "[" && decl[n - 1] == "]" {
                    let rest = Array(decl[..<(n - 3)])
                    if let size = Int(decl[n - 2]), size >= 1, size <= 64, !rest.contains(","), !rest.contains("["),
                        let d = CText.declarator(rest)
                    {
                        let element = swiftName(try type(d))
                        let elements = Array(repeating: element, count: size).joined(separator: ", ")
                        fields.append("    var \(CText.swiftIdentifier(d.name)): (\(elements))")
                        continue
                    }
                }
                if decl.contains(where: { $0 == "[" || $0 == "(" || $0 == ":" || $0 == "{" }) {
                    throw NotImported(
                        why: "multi-dimensional or large arrays, bit fields, function pointers and nested structs "
                            + "are not supported yet")
                }
                // `int x, y;`
                let parts = CText.split(decl)
                guard let first = CText.declarator(parts[0]) else {
                    return false
                }
                for i in 0..<parts.count {
                    var d = first
                    if i > 0 {
                        d.stars = parts[i].filter { $0 == "*" }.map { _ in false }
                        d.name = parts[i].last ?? ""
                    }
                    fields.append("    var \(CText.swiftIdentifier(d.name)): \(swiftName(try type(d)))")
                }
            }
        } catch let e as NotImported {
            skip("struct \(name)", e.why)
            return false
        } catch {
            return false
        }
        out.append("struct \(name) {\n\(fields.joined(separator: "\n"))\n}")
        return true
    }

    // Whether `w` is a type, and so not the name of a parameter.
    func isType(_ w: String) -> Bool {
        return ["int", "long", "short", "char", "unsigned", "signed"].contains(w) || CText.scalar([w]) != nil
            || aliases[w] != nil || structs[w] != nil
    }

    func function(_ toks: [String]) {
        guard let open = toks.firstIndex(of: "("), let d = CText.declarator(Array(toks[..<open])) else {
            return
        }
        if d.words.contains("static") || d.words.contains("inline") {
            return
        }
        do {
            let result = try type(d)
            let close = lastIndex(toks, ")") ?? toks.count
            if close < open {
                return
            }
            let inner = Array(toks[(open + 1)..<close])
            var params: [String] = []
            if !(inner.isEmpty || inner == ["void"]) {
                let parts = CText.split(inner)
                for i in 0..<parts.count {
                    guard let p = try parameter(parts[i], "arg\(i)") else {
                        return
                    }
                    params.append(p)
                }
            }
            var arrow = " -> \(swiftName(result))"
            if case .void = result {
                arrow = ""
            }
            out.append("@_extern(c)\nfunc \(d.name)(\(params.joined(separator: ", ")))\(arrow)")
        } catch let e as NotImported {
            skip(d.name, e.why)
        } catch {
        }
    }

    // The parameter `p` in Swift, named `unnamed` if it has no name, or nil
    // if it is not one.
    func parameter(_ p: [String], _ unnamed: String) throws -> String? {
        if p == [".", ".", "."] {
            throw NotImported(why: "variadic C functions are not supported")
        }
        // A function pointer: `int (*cmp)(const void *, const void *)`.
        if p.contains("(") {
            let (name, type) = try callback(p)
            return "_ \(CText.swiftIdentifier(name.isEmpty ? unnamed : name)): \(type)"
        }
        // A parameter may be unnamed (`int`, `char *`).
        let last = p.last ?? ""
        let named =
            p.count > 1 && !["*", "const", "volatile"].contains(last) && !isType(last) && p[p.count - 2] != "struct"
        guard let d = CText.declarator(named ? p : p + ["_"]) else {
            return nil
        }
        let t = swiftName(try type(d))
        return "_ \(CText.swiftIdentifier(d.name == "_" ? unnamed : d.name)): \(t)"
    }

    // A function pointer parameter, `ret (*name)(params)`: its name and its
    // Swift type, `@convention(c) (A, B) -> R`. Like Swift, `void *`
    // arguments become optional raw pointers; C callbacks only take C
    // scalars and raw pointers.
    func callback(_ p: [String]) throws -> (String, String) {
        let unsupported = NotImported(why: "function pointers of this form are not supported")
        guard let open = p.firstIndex(of: "(") else {
            throw unsupported
        }
        var close = open
        while close < p.count && p[close] != ")" {
            close += 1
        }
        if close + 1 >= p.count || p[open + 1] != "*" || p[close + 1] != "(" || p[p.count - 1] != ")" {
            throw unsupported
        }
        let name = close == open + 3 ? p[open + 2] : ""
        let result = try callbackValue(Array(p[..<open]))
        let inner = Array(p[(close + 2)..<(p.count - 1)])
        var params: [String] = []
        if !(inner.isEmpty || inner == ["void"]) {
            for q in CText.split(inner) {
                // Drop a parameter name: the last word, after a type.
                var named = false
                if q.count > 1, let last = q.last {
                    named = CText.isWord(last) && last != "void" && !isType(last)
                }
                params.append(try callbackValue(named ? Array(q[..<(q.count - 1)]) : q))
            }
        }
        return (name, "@convention(c) (\(params.joined(separator: ", "))) -> \(result)")
    }

    func callbackValue(_ toks: [String]) throws -> String {
        let t = try type(CText.typeParts(toks))
        switch t {
        case .handle(let name):
            return name + "?"
        case .pointer(_):
            throw NotImported(why: "callbacks taking typed pointers are not supported yet")
        default:
            return swiftName(t)
        }
    }

    // `struct tag { ... }`, maybe after `typedef`. The body starts at `b`.
    func structDeclaration(_ d: [String], _ b: Int, _ isTypedef: Bool) {
        let tag: String? = b >= 2 ? d[1] : nil
        let close = lastIndex(d, "}") ?? d.count
        let alias: String? = isTypedef && close + 1 < d.count ? d[close + 1] : nil
        guard let name = alias ?? tag, close > b else {
            return
        }
        if let t = tag {
            structs[t] = name
            complete[t] = true
        }
        complete[name] = true
        structs[name] = name
        if !structure(name, Array(d[(b + 1)..<close])) {
            // Pointers to it can't be imported either.
            for (key, value) in structs where value == name {
                structs[key] = nil
            }
        }
    }

    func enumDeclaration(_ d: [String], _ b: Int, _ isTypedef: Bool) {
        let close = lastIndex(d, "}") ?? d.count
        if close <= b {
            return
        }
        // The next value, if it is known.
        var next: Int? = 0
        for part in CText.split(Array(d[(b + 1)..<close])) where !part.isEmpty {
            let name = part[0]
            let given = part.count > 1
            if given {
                let negative = part.count > 2 && part[2] == "-"
                let number = negative ? 3 : 2
                next = nil
                if part[1] == "=" && part.count == number + 1, let n = CText.integer(part[number]) {
                    next = negative ? -n.value : n.value
                }
            }
            if let value = next, value >= -2_147_483_648, value <= 2_147_483_647 {
                out.append("let \(name): Int32 = \(value)")
                next = value + 1
            } else if given || next != nil {
                skip(name, "only integer enum values of 32 bits are supported")
                next = nil
            } else {
                skip(name, "it follows an enum value that is not supported")
            }
        }
        if isTypedef && close + 1 < d.count {
            aliases[d[close + 1]] = .value("Int32")
        }
    }

    // `typedef unsigned int u32;`, `typedef struct point point_t;`
    func typedefDeclaration(_ toks: [String]) {
        // Standard names (`size_t`, `int32_t`) keep their Swift mapping.
        guard let d = CText.declarator(toks), CText.scalar([d.name]) == nil else {
            return
        }
        // `typedef struct tag alias;` before (or without) the struct's
        // definition.
        if d.words.count == 2 && d.words[0] == "struct" && d.stars.isEmpty && structs[d.words[1]] == nil {
            forward[d.name] = d.words[1]
            return
        }
        do {
            let t = try type(d)
            if case .value(let name) = t, structs[name] != nil {
                structs[d.name] = name
            } else {
                aliases[d.name] = t
            }
        } catch let e as NotImported {
            skip("typedef \(d.name)", e.why)
        } catch {
        }
    }

    // `#define NAME <integer>`
    func constant(_ name: String, _ value: String) {
        var b = Array(value.utf8)
        while let last = b.last, last == 41 {
            b.removeLast()
        }
        var start = 0
        while start < b.count && b[start] == 40 {
            start += 1
        }
        let negative = start < b.count && b[start] == 45
        if let n = CText.integer(CText.string(b, negative ? start + 1 : start, b.count)) {
            out.append("let \(name) = \(negative ? "-" : "")\(n.swift)")
        }
    }

    // Reads the source: constants go to `out`, the rest to `toks`. `path`
    // is the header's in the line markers of the preprocessor's output; nil
    // for a header as it is written.
    func read(_ source: [UInt8], _ path: String?) {
        let src = CText.withoutComments(source)
        var code: [UInt8] = []
        // Whether these lines, and those of the files that include them,
        // are the header's own.
        var inMain = true
        var stack: [Bool] = []
        func flush(_ main: Bool) {
            for t in CText.withoutNoise(CText.tokens(code)) {
                toks.append(t)
                own.append(main)
            }
            code = []
        }
        var i = 0
        while i < src.count {
            var start = i
            while i < src.count && src[i] != 10 {
                i += 1
            }
            let end = i
            i += 1
            while start < end && CText.isSpace(src[start]) {
                start += 1
            }
            if start == end || src[start] != 35 {
                code += Array(src[start..<end])
                code.append(10)
                continue
            }
            let words = CText.words(Array(src[(start + 1)..<end]))
            // A line marker, `# 12 "file.h" 2`.
            if let path = path, let n = words.first, !Array(n.utf8).contains(where: { !CText.isDigit($0) }) {
                let file = words.count > 1 ? words[1].replacing("\"", with: "") : ""
                let flags = Array(words[min(2, words.count)...])
                // Flag 1 enters an included file, 2 returns to the includer.
                if flags.contains("1") {
                    // glibc puts a header's declarations in `bits/` files it
                    // includes (`math.h`, `bits/mathcalls.h`): those count
                    // as the header's own.
                    stack.append(((stack.last ?? false) && file.contains("/bits/")) || file == path)
                } else if flags.contains("2") {
                    _ = stack.popLast()
                } else if stack.isEmpty {
                    stack.append(file == path)
                } else if file == path || file.hasPrefix("<") {
                    // A line-number reset within a file, or `<built-in>`.
                    stack[stack.count - 1] = file == path
                }
                let now = stack.last ?? false
                if now != inMain {
                    flush(inMain)
                    inMain = now
                }
            } else if inMain && words.count == 3 && words[0] == "define" && CText.isWord(words[1]) {
                constant(words[1], words[2])
            }
        }
        flush(inMain)
    }

    // Reads the declaration `decl`, whose body starts at `body`.
    func declaration(_ decl: [String], _ body: Int?, _ keep: Bool) {
        let isTypedef = decl[0] == "typedef"
        let d = isTypedef ? Array(decl[1...]) : decl
        let isFunction = d.contains("(")
        if let b = body {
            let at = isTypedef ? b - 1 : b
            if d.first == "struct" && !Array(decl[..<b]).contains("(") {
                structDeclaration(d, at, isTypedef)
            } else if d.first == "enum" {
                enumDeclaration(d, at, isTypedef)
            }
        } else if isTypedef && !isFunction {
            typedefDeclaration(d)
        } else if isFunction && !isTypedef && keep {
            let open = d.firstIndex(of: "(") ?? 0
            if open == 0 || !CText.isReserved(d[open - 1]) {
                function(d)
            }
        }
    }

    // Reads the declarations in `toks`.
    func declarations() {
        var i = 0
        while i < toks.count {
            // `extern "C" {` (C++ guards).
            if toks[i] == "extern" && i + 1 < toks.count && toks[i + 1] == "\"" {
                i += 2
                while i < toks.count && toks[i] != "\"" {
                    i += 1
                }
                i += 1
                if i < toks.count && toks[i] == "{" {
                    i += 1
                }
                continue
            }
            if toks[i] == "}" {
                i += 1
                continue
            }
            // One declaration, up to `;` at depth 0 (or a function body).
            let start = i
            var depth = 0
            var body: Int? = nil
            while i < toks.count {
                let t = toks[i]
                if t == "{" {
                    if depth == 0 {
                        body = i - start
                    }
                    depth += 1
                } else if t == "}" {
                    depth -= 1
                    if depth == 0 && Array(toks[start..<(start + (body ?? 0))]).contains(")") {
                        // An inline function's body.
                        break
                    }
                } else if t == ";" && depth == 0 {
                    break
                }
                i += 1
            }
            let decl = Array(toks[start..<i])
            i += 1
            if decl.isEmpty {
                continue
            }
            // Declarations of included headers are read for their types
            // only.
            let before = out.count
            declaration(decl, body, own[start])
            if !own[start] {
                // Their structs are imported if the header uses them.
                while out.count > before {
                    let line = out.removeLast()
                    if let rest = CText.after("struct ", line) {
                        extra[CText.upTo(rest, [32])] = line
                    }
                }
            }
        }
    }

    // The structs of included headers that `out` needs.
    func neededStructs() -> [String] {
        var needed: [String] = []
        if extra.isEmpty {
            return needed
        }
        var work = out
        while let line = work.popLast() {
            for word in CText.tokens(Array(line.utf8)) {
                if let s = extra[word] {
                    extra[word] = nil
                    work.append(s)
                    needed.append(s)
                }
            }
        }
        return Array(needed.reversed())
    }

    // The Swift source for what was read. Names reserved for the
    // implementation are not imported, nor names declared twice (an enum
    // case and a `#define` of the same constant).
    func result(_ header: String) -> String {
        var lines = ["// Generated by `tinyswift import-c \(header)`."]
        var constants: [String: Bool] = [:]
        for line in neededStructs() + out {
            var subject: String? = nil
            if let rest = CText.after("let ", line) {
                let name = CText.upTo(rest, [58, 32])
                if constants[name] != nil {
                    continue
                }
                constants[name] = true
                subject = name
            } else if var rest = CText.after("// skipped: ", line) {
                rest = CText.after("typedef ", rest) ?? rest
                rest = CText.after("struct ", rest) ?? rest
                subject = CText.upTo(rest, [58, 32])
            }
            if let name = subject, CText.isReserved(name) {
                continue
            }
            lines.append(line)
        }
        return lines.joined(separator: "\n\n") + "\n"
    }
}

func lastIndex(_ toks: [String], _ t: String) -> Int? {
    var i = toks.count - 1
    while i >= 0 && toks[i] != t {
        i -= 1
    }
    return i < 0 ? nil : i
}

// Replaces the declarations of `swift` that clash with tinyswift's own
// library, such as `abs`, with `// skipped:` comments, so that the output
// always compiles.
func withoutClashes(_ swift: String, _ library: Library) throws -> [Character] {
    var chars = sourceCharacters(swift)
    for _ in 0..<100 {
        let sources = Sources()
        sources.add("", characters: chars)
        var options = Options()
        options.command = "check"
        do {
            _ = try compile(sources, options, library)
            break
        } catch let e as Diagnostic {
            if !(e.message.contains("already declared") || e.message.contains("invalid redeclaration")) {
                break
            }
            // Declarations are separated by blank lines.
            func isBlank(_ i: Int) -> Bool {
                return i + 1 < chars.count && chars[i] == "\n" && chars[i + 1] == "\n"
            }
            var start = e.at
            while start > 0 && !(start > 1 && isBlank(start - 2)) {
                start -= 1
            }
            var end = e.at
            while end < chars.count && !isBlank(end) {
                end += 1
            }
            let name = String(chars[e.at..<sources.end(e)])
            let comment = "// skipped: \(name): tinyswift's library already declares it"
            chars = Array(chars[..<start]) + sourceCharacters(comment) + Array(chars[end...])
        }
    }
    return chars
}

// `tinyswift import-c header.h [-o out.swift]`. `args` starts with
// `import-c`. Returns the exit code.
func importHeader(_ args: [String], _ backend: String) throws -> Int32 {
    var header: String? = nil
    var target: String? = nil
    var flags: [String] = []
    var preprocess = true
    var wrong = false
    var i = 1
    while i < args.count {
        let a = args[i]
        if a == "-o" {
            i += 1
            wrong = wrong || i >= args.count
            target = i < args.count ? args[i] : nil
        } else if a == "--no-cpp" {
            preprocess = false
        } else if a.hasPrefix("-I") || a.hasPrefix("-D") {
            flags.append(a)
        } else if a.hasPrefix("-") || header != nil {
            wrong = true
        } else {
            header = a
        }
        i += 1
    }
    guard let path = header, !wrong else {
        printError(
            "usage: tinyswift import-c <header.h> [-o <out.swift>] [-I<dir>] [-D<name>[=<value>]] [--no-cpp]")
        return 2
    }
    let text = try readText(path)
    // Preprocess when a C compiler is available; read the header as written
    // otherwise.
    let importer = HeaderImporter()
    let compiler = environment("CC") ?? "cc"
    if preprocess, let cpp = output([compiler, "-E", "-dD", "-x", "c"] + flags + [path], quiet: true) {
        importer.read(Array(cpp.utf8), path)
    } else {
        importer.read(Array(text.utf8), nil)
    }
    importer.declarations()
    let library = try parseLibrary(librarySource(backend))
    var swift = try withoutClashes(importer.result(fileName(path)), library)
    swift = (try? formatSource(swift)) ?? swift
    if let to = target {
        if !writeFile(to, String(swift)) {
            printError("error: cannot write '\(to)': \(systemError())")
            return 1
        }
    } else {
        print(String(swift), terminator: "")
    }
    return 0
}
