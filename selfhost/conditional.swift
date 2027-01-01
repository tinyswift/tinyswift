// Conditional compilation: `#if`, `#elseif`, `#else` and `#endif`, ported
// from src/conditional.rs.
//
// Conditions are decided before parsing, and the tokens of the branches
// not taken are dropped.

// What conditions can ask about: the target, by the names Swift gives its
// parts, and the names set with `-D`.
struct Conditions {
    var os = hostOS()
    var arch = hostArch()
    var defines: [String] = []
    // The modules `import` may name besides the library's.
    var modules: [String] = []
    // The module that Swift has for C's library.
    var cModule: String {
        return os == "Linux" ? "Glibc" : os == "macOS" ? "Darwin" : os == "WASI" ? "WASILibc" : ""
    }
}

func hostOS() -> String {
    #if os(Linux)
    return "Linux"
    #elseif os(macOS)
    return "macOS"
    #elseif os(WASI)
    return "WASI"
    #else
    return "none"
    #endif
}

func hostArch() -> String {
    #if arch(x86_64)
    return "x86_64"
    #elseif arch(arm64)
    return "arm64"
    #elseif arch(riscv64)
    return "riscv64"
    #elseif arch(wasm32)
    return "wasm32"
    #else
    return "none"
    #endif
}

// The tokens the parser reads.
func parserTokens(_ tokens: [Token], _ conditions: Conditions = Conditions()) throws -> [Token] {
    return dropAccessModifiers(try resolveConditions(tokens, conditions))
}

// An `#if` whose `#endif` has not come yet.
struct OpenIf {
    let at: Int
    // Whether the tokens around the `#if` are kept.
    let outer: Bool
    // Whether an earlier branch, or this one, was taken.
    var taken: Bool
    var active: Bool
    var afterElse = false
}

func directive(_ t: Token) -> String? {
    if case .ident(let n) = t.tok, n == "#if" || n == "#elseif" || n == "#else" || n == "#endif" {
        return n
    }
    return nil
}

// Drops the directives and the branches not taken.
func resolveConditions(_ tokens: [Token], _ conditions: Conditions) throws -> [Token] {
    var tokens = try chosenTokens(tokens, conditions)
    // `import Glibc`: what is known of C's library comes with Foundation.
    let c = conditions.cModule
    for i in tokens.indices.dropFirst() where identText(tokens[i - 1]) == "import" {
        if identText(tokens[i]) == c && !conditions.modules.contains(c) {
            let t = tokens[i]
            tokens[i] = Token(
                tok: .ident("Foundation"), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end)
        }
    }
    return withoutModuleNames(tokens, c, conditions.modules)
}

// The tokens of the branches that are taken.
func chosenTokens(_ tokens: [Token], _ conditions: Conditions) throws -> [Token] {
    var any = false
    for t in tokens where directive(t) != nil {
        any = true
    }
    if !any {
        return tokens
    }
    var out: [Token] = []
    var open: [OpenIf] = []
    var i = 0
    while i < tokens.count {
        let t = tokens[i]
        let active = open.last.map { $0.active } ?? true
        guard let name = directive(t) else {
            if case .eof = t.tok, let o = open.last {
                throw ParseError(message: "'#if' without a matching '#endif'", at: o.at)
            }
            if active {
                out.append(t)
            }
            i += 1
            continue
        }
        if !t.newlineBefore {
            throw ParseError(message: "'\(name)' must start a line", at: t.at)
        }
        // The directive's own line.
        var line: [Token] = []
        i += 1
        while i < tokens.count && !tokens[i].newlineBefore {
            if case .eof = tokens[i].tok {
                break
            }
            line.append(tokens[i])
            i += 1
        }
        if name == "#if" {
            let taken = try condition(name, line, t.at, conditions) && active
            open.append(OpenIf(at: t.at, outer: active, taken: taken, active: taken))
            continue
        }
        guard var o = open.popLast() else {
            throw ParseError(message: "'\(name)' without a matching '#if'", at: t.at)
        }
        if name != "#endif" && o.afterElse {
            throw ParseError(message: "'\(name)' after '#else'", at: t.at)
        }
        if name == "#elseif" {
            let holds = try condition(name, line, t.at, conditions)
            o.active = holds && o.outer && !o.taken
            o.taken = o.taken || o.active
            open.append(o)
            continue
        }
        if let extra = line.first {
            throw ParseError(message: "unexpected token after '\(name)'", at: extra.at)
        }
        if name == "#else" {
            o.active = o.outer && !o.taken
            o.afterElse = true
            open.append(o)
        }
    }
    return out
}

func condition(_ name: String, _ line: [Token], _ at: Int, _ conditions: Conditions) throws -> Bool {
    var c = Condition(toks: line, end: at, conditions: conditions)
    let v = try c.or()
    if c.pos < line.count {
        throw ParseError(message: "unexpected token after the '\(name)' condition", at: line[c.pos].at)
    }
    return v
}

// A condition being worked out.
struct Condition {
    let toks: [Token]
    var pos = 0
    // Where to report a condition that ends too early.
    let end: Int
    let conditions: Conditions

    mutating func eat(_ p: String) -> Bool {
        if pos < toks.count, case .punct(let q) = toks[pos].tok, p == q {
            pos += 1
            return true
        }
        return false
    }

    mutating func next(_ what: String) throws -> Token {
        if pos >= toks.count {
            throw ParseError(message: "expected \(what) in the condition", at: end)
        }
        pos += 1
        return toks[pos - 1]
    }

    mutating func or() throws -> Bool {
        var v = try and()
        while eat("||") {
            let w = try and()
            v = v || w
        }
        return v
    }

    mutating func and() throws -> Bool {
        var v = try unary()
        while eat("&&") {
            let w = try unary()
            v = v && w
        }
        return v
    }

    mutating func unary() throws -> Bool {
        if eat("!") {
            return try !unary()
        }
        if eat("(") {
            let v = try or()
            try close()
            return v
        }
        if eat("true") {
            return true
        }
        if eat("false") {
            return false
        }
        let t = try next("a name")
        guard case .ident(let name) = t.tok else {
            throw ParseError(message: "invalid conditional compilation expression", at: t.at)
        }
        if !eat("(") {
            return conditions.defines.contains(name)
        }
        var v = false
        switch name {
        case "swift", "compiler":
            v = try version()
        case "os", "arch", "canImport", "targetEnvironment", "hasFeature", "hasAttribute", "_runtime", "_endian",
                "_pointerBitWidth":
            let a = try next("a name")
            guard case .ident(let arg) = a.tok else {
                throw ParseError(message: "expected a name in '\(name)(...)'", at: a.at)
            }
            switch name {
            case "os":
                v = arg == conditions.os
            case "arch":
                v = arg == conditions.arch
            case "_runtime":
                v = arg == "_Native"
            case "_endian":
                v = arg == "little"
            case "_pointerBitWidth":
                // Whether addresses have 32 bits.
                let small = ["wasm32", "arm", "armv7", "armv7em", "riscv32"].contains(conditions.arch)
                v = arg == (small ? "_32" : "_64")
            case "canImport":
                v = arg == "Foundation" || arg == "_Volatile" || arg == "Synchronization" || arg == "Dispatch" || arg == "RegexBuilder"
                    || arg == conditions.cModule
                    || conditions.modules.contains(arg)
            default:
                break
            }
        default:
            throw ParseError(message: "unknown platform condition '\(name)'", at: t.at)
        }
        try close()
        return v
    }

    mutating func close() throws {
        let t = try next("')'")
        guard case .punct(")") = t.tok else {
            throw ParseError(message: "expected ')' in the condition", at: t.at)
        }
    }

    // `>=5.9` or `<6`, for Swift 6.2.
    mutating func version() throws -> Bool {
        let o = try next("'>=' or '<'")
        var atLeast = false
        if case .punct(">=") = o.tok {
            atLeast = true
        } else if case .punct("<") = o.tok {
        } else {
            throw ParseError(message: "expected '>=' or '<' and a version", at: o.at)
        }
        // `6.2` lexes as a number, `6.2.1` as several tokens.
        var parts: [Int] = []
        repeat {
            let t = try next("a version")
            var text = ""
            switch t.tok {
            case .int(let n), .float(let n):
                text = n
            default:
                break
            }
            for p in text.split(separator: ".") {
                guard let n = Int(p) else {
                    throw ParseError(message: "expected a version such as '6.2'", at: t.at)
                }
                parts.append(n)
            }
            if text.isEmpty {
                throw ParseError(message: "expected a version such as '6.2'", at: t.at)
            }
        } while eat(".")
        while parts.count > 1 && parts.last == 0 {
            parts.removeLast()
        }
        // Whether the version is at most 6.2.
        let minor = parts.count > 1 ? parts[1] : 0
        let reached = parts[0] < 6 || (parts[0] == 6 && (minor < 2 || (minor == 2 && parts.count <= 2)))
        return reached == atLeast
    }
}
