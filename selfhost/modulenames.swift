// `Foundation.sqrt(x)` and `Swift.max(a, b)`: names with the module that they
// come from, as in src/module_names.rs.
//
// The module's name goes, unless the program declares something of the same
// name itself. Then functions get the names of
// src/sema/module_functions.swift, which no program declares.

let swiftFunctions = [
    "__tsSwift_max", "__tsSwift_min", "__tsSwift_abs", "__tsSwift_print", "__tsSwift_zip", "__tsSwift_swap",
]
let foundationFunctions = [
    "__tsFoundation_sqrt", "__tsFoundation_pow", "__tsFoundation_floor", "__tsFoundation_ceil", "__tsFoundation_round",
    "__tsFoundation_trunc", "__tsFoundation_exp", "__tsFoundation_log", "__tsFoundation_log2", "__tsFoundation_log10",
    "__tsFoundation_sin", "__tsFoundation_cos", "__tsFoundation_tan", "__tsFoundation_atan2", "__tsFoundation_fabs",
    "__tsFoundation_exit",
]

struct ModuleNames {
    var names: [String] = []
    var declared: Set<String> = []

    init(_ tokens: [Token], _ cModule: String, _ modules: [String]) {
        var foundation = false
        for i in tokens.indices.dropFirst()
        where identText(tokens[i]) == "Foundation" && identText(tokens[i - 1]) == "import" {
            foundation = true
        }
        for n in ["Swift", "Foundation", cModule]
        where !n.isEmpty && (n == "Swift" || foundation) && !modules.contains(n) {
            names.append(n)
        }
    }

    // Whether the token `i` is the name of a module before a `.`.
    func isModule(_ tokens: [Token], _ i: Int) -> Bool {
        guard i + 2 < tokens.count, case .ident(let n) = tokens[i].tok, names.contains(n), isPunctToken(tokens[i + 1], "."),
            !identText(tokens[i + 2]).isEmpty
        else {
            return false
        }
        return i == 0 || !isPunctToken(tokens[i - 1], ".") && identText(tokens[i - 1]) != "import"
    }

    // The library's name for the type `tokens[i]` of a string:
    // `String.Encoding`.
    func stringType(_ tokens: [Token], _ i: Int) -> String? {
        guard i + 2 < tokens.count, case .ident(let n) = tokens[i].tok, n == "String" || n == "NSString",
            names.contains("Foundation"), isPunctToken(tokens[i + 1], "."), i == 0 || !isPunctToken(tokens[i - 1], ".")
        else {
            return nil
        }
        switch identText(tokens[i + 2]) {
        case "Encoding":
            return "__StringEncoding"
        case "CompareOptions":
            return "__CompareOptions"
        case "EnumerationOptions":
            return "__EnumerationOptions"
        default:
            return nil
        }
    }

    func uses(_ tokens: [Token]) -> Bool {
        for (i, t) in tokens.enumerated() {
            if case .str(let parts) = t.tok {
                for p in parts {
                    if case .interp(let inner) = p, uses(inner) {
                        return true
                    }
                }
            } else if isModule(tokens, i) || stringType(tokens, i) != nil {
                return true
            }
        }
        return false
    }

    func replaced(_ tokens: [Token]) -> [Token] {
        var out: [Token] = []
        var i = 0
        while i < tokens.count {
            var t = tokens[i]
            if case .str(let parts) = t.tok {
                var made: [Part] = []
                for p in parts {
                    if case .interp(let inner) = p {
                        made.append(.interp(replaced(inner)))
                    } else {
                        made.append(p)
                    }
                }
                t = Token(tok: .str(made), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end)
            } else if isModule(tokens, i) {
                let name = identText(tokens[i + 2])
                let own = (identText(t) == "Swift" ? "__tsSwift_" : "__tsFoundation_") + name
                let isOwn = declared.contains(name)
                if !isOwn || swiftFunctions.contains(own) || foundationFunctions.contains(own) {
                    let next = tokens[i + 2]
                    t = Token(
                        tok: isOwn ? .ident(own) : next.tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore,
                        at: next.at, end: next.end)
                    i += 2
                }
            } else if let name = stringType(tokens, i), !declared.contains(identText(tokens[i + 2])) {
                let next = tokens[i + 2]
                t = Token(
                    tok: .ident(name), newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: next.at,
                    end: next.end)
                i += 2
            }
            out.append(t)
            i += 1
        }
        return out
    }
}

// `tokens` without the names of modules. `cModule` is the one for C's library.
func withoutModuleNames(_ tokens: [Token], _ cModule: String, _ modules: [String]) -> [Token] {
    var known = ModuleNames(tokens, cModule, modules)
    if !known.uses(tokens) {
        return tokens
    }
    for i in tokens.indices.dropFirst() where declarers.contains(word(tokens[i - 1])) {
        known.declared.insert(identText(tokens[i]))
    }
    return known.replaced(tokens)
}
