// `#line`, `#column`, `#function`, `#file`, `#fileID` and `#filePath`:
// literals for where they are written. As the default value of a parameter,
// they are about the call. And `@main`: the program calls the static method
// `main` of the type.

// The index of the last of `starts` that is not after `at`.
func lastBefore(_ starts: [Int], _ at: Int) -> Int {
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

// What `#function` is in `f`.
func functionName(_ f: FuncDecl) -> String {
    let name = isNamed(f.name, failableName) ? "init" : plainMessage(f.name)
    if (f.kind == "getter" || f.kind == "setter" || f.kind == "staticGetter") && name != "subscript" {
        return name
    }
    if f.kind == "deinit" {
        return "deinit"
    }
    var labels = ""
    for (k, l) in paramLabels(f).enumerated() where f.kind != "setter" || f.params[k].name != "newValue" {
        labels += l.isEmpty ? "_:" : "\(l):"
    }
    return "\(name)(\(labels))"
}

extension Checker {
    // `e`, which has been entered, or the literal that it stands for.
    func magic(_ e: Expr) -> Expr {
        guard case .name(let n) = e.kind, n.hasPrefix("#"), !access.sources.names.isEmpty else {
            return e
        }
        let sources = access.sources
        let place = access.place
        var at = place.at
        if place.callAt != noPlace && (at < place.callAt || at >= place.callEnd) {
            at = place.callName
        }
        let file = sources.fileOf(at)
        let line = lastBefore(sources.lines, at)
        let module = sources.modules[file].isEmpty ? sources.mainModule : sources.modules[file]
        var kind = e.kind
        switch n {
        case "#line":
            kind = .int(line - lastBefore(sources.lines, sources.starts[file]) + 1)
        case "#column":
            kind = .int(at - sources.lines[line] + 1)
        case "#function":
            kind = .str([.lit(function.isEmpty ? module : function)])
        case "#file", "#fileID":
            let name = sources.names[file].split(separator: "/").last ?? ""
            kind = .str([.lit("\(module)/\(name)")])
        case "#filePath":
            kind = .str([.lit(sources.names[file])])
        default:
            return e
        }
        return Expr(kind: kind, at: e.at, nameAt: e.nameAt, end: e.end)
    }
}

// `file` with the call of the `main` of the type marked `@main`, if there is
// one.
func withEntry(_ file: File) throws -> File {
    guard let at = file.mains.first else {
        return file
    }
    if file.mains.count > 1 {
        throw CheckError(message: "'main' attribute can only apply to one type in a module", at: file.mains[1], end: file.mains[1] + 5)
    }
    // The type that follows the attribute.
    var name = ""
    var place = noPlace
    var generic = false
    var topLevel = false
    for item in file.items {
        var n = ""
        var p = noPlace
        var g = false
        switch item {
        case .typeDecl(let d):
            (n, p, g) = (d.name, d.nameAt, !d.generics.isEmpty)
        case .enumDecl(let d):
            (n, p, g) = (d.name, d.nameAt, !d.generics.isEmpty)
        case .statement(let s):
            switch s.kind {
            case .varDecl, .tupleDecl:
                break
            default:
                topLevel = true
            }
        default:
            break
        }
        if p > at && (name.isEmpty || p < place) {
            (name, place, generic) = (n, p, g)
        }
    }
    if name.isEmpty {
        throw CheckError(message: "'@main' attribute cannot be applied to this declaration", at: at, end: at + 5)
    }
    if generic {
        throw CheckError(message: "generic 'main' types are not supported", at: at, end: at + 5)
    }
    if topLevel {
        throw CheckError(
            message: "'main' attribute cannot be used in a module that contains top-level code", at: at, end: at + 5)
    }
    guard let main = mainOf(file.items, name) else {
        throw CheckError(
            message:
            "'\(name)' is annotated with '@main' and must provide a main static function of type () -> Void, () throws -> Void, () async -> Void, or () async throws -> Void", at: place
        )
    }
    let end = place + plainMessage(name).count
    let receiver = Expr(kind: .name(name), at: place, end: end)
    var call = Expr(kind: .call(.method(receiver, "main"), []), at: place, nameAt: place, end: end)
    if main.isAsync {
        call = Expr(kind: .awaitExpr(call), at: place, end: end)
    }
    if main.throwing {
        call = Expr(kind: .tryExpr("plain", call), at: place, end: end)
    }
    var whole = file
    whole.items.append(.statement(Stmt(kind: .expr(call), at: place, end: end)))
    return whole
}

// The `main()` of the type `name`: its own, or one that it gets from a
// superclass or a protocol.
func mainOf(_ items: [Item], _ name: String) -> FuncDecl? {
    var names = [name]
    var next = 0
    while next < names.count {
        for item in items {
            var n = ""
            var methods: [FuncDecl] = []
            var above: [String] = []
            switch item {
            case .typeDecl(let d):
                (n, methods, above) = (d.name, d.body.methods, d.conforms)
                if let s = d.superclass {
                    above.append(s)
                }
            case .extensionDecl(let d):
                (n, methods, above) = (d.name, d.body.methods, d.conforms)
            case .enumDecl(let d):
                (n, methods, above) = (d.name, d.body.methods, d.conforms)
            case .protocolDecl(let d):
                (n, above) = (d.name, d.parents)
            default:
                break
            }
            if n != names[next] {
                continue
            }
            for f in methods where f.name == "main" && f.kind == "static" && f.params.isEmpty {
                return f
            }
            for a in above where !names.contains(a) {
                names.append(a)
            }
        }
        next += 1
    }
    return nil
}
