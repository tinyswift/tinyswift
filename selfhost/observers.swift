// `willSet` and `didSet` of variables, static properties and inherited ones:
// the parser reads a getter and a setter instead of them. The value is in
// the variable `$name` or, for an inherited property, in `super.name`. As
// src/observers.rs.

let letObserved = "'let' declarations cannot be observing properties"

// What has the observers.
enum ObserverOwner {
    // A variable.
    case scope
    // A static property.
    case type
    // An inherited property.
    case inherited
    // A variable with a property wrapper: the stored value is called as
    // `wrappedMarker` says, until `Wrapper` puts the wrapper's there.
    case wrapped
}

func wrappedMarker(_ name: String) -> String {
    return "$wrapped_" + name
}

func renamed(_ t: Token, _ tok: Tok) -> Token {
    return Token(tok: tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: t.at, end: t.end)
}

// The tokens of `text`, all at `at`. (Names with `$` are for the compiler
// only.)
func quoted(_ text: String, _ name: String, _ at: Int) -> [Token] {
    let chars = Array(text)
    var lexer = Lexer(src: chars, end: chars.count, pos: 0, inner: false)
    var out: [Token] = []
    for t in (try? lexer.run()) ?? [] {
        var tok = t.tok
        switch t.tok {
        case .eof:
            continue
        case .ident("ts_new"):
            tok = .ident("$new")
        case .ident("ts_old"):
            tok = .ident("$old")
        case .ident("ts_stored"):
            tok = .ident("$" + name)
        case .ident("ts_wrapped"):
            tok = .ident(wrappedMarker(name))
        case .ident("ts_name"):
            tok = .ident(name)
        default:
            break
        }
        out.append(Token(tok: tok, newlineBefore: t.newlineBefore, spaceBefore: t.spaceBefore, at: at, end: at))
    }
    return out
}

// Adds `body`, where `name` means the stored value. In a closure or a local
// function it stands for the property, with its observers, as in Swift.
func storedNames(_ body: [Token], _ name: String, _ of: ObserverOwner, _ out: inout [Token]) {
    if case .inherited = of {
        out += body
        return
    }
    // For each open bracket, whether it starts a function; and how many were
    // open at the keyword of a statement whose block comes next.
    var open: [Bool] = []
    var header = -1
    for i in 0..<body.count {
        let t = body[i]
        switch t.tok {
        case .punct("{"):
            open.append(header != open.count)
            header = -1
        case .punct("("), .punct("["):
            open.append(false)
        case .punct("}"), .punct(")"), .punct("]"):
            _ = open.popLast()
        case .punct("if"), .punct("else"), .punct("guard"), .punct("while"), .punct("for"), .punct("switch"),
                .punct("repeat"), .ident("do"), .ident("catch"), .ident("defer"):
            header = open.count
        case .str(let parts):
            if open.contains(true) {
                break
            }
            var new: [Part] = []
            for p in parts {
                if case .interp(let inner) = p {
                    var tokens: [Token] = []
                    storedNames(inner, name, of, &tokens)
                    new.append(.interp(tokens))
                } else {
                    new.append(p)
                }
            }
            out.append(renamed(t, .str(new)))
            continue
        case .ident(let n):
            if n != name || open.contains(true) {
                break
            }
            var before = ""
            if i > 0, case .punct(let p) = body[i - 1].tok {
                before = p
            }
            let label = (before == "(" || before == ",") && i + 1 < body.count && isPunctToken(body[i + 1], ":")
            var member = before == "."
            var stored = "$" + name
            switch of {
            case .type, .wrapped:
                if i > 1 && isPunctToken(body[i - 2], "self") {
                    member = false
                }
                if case .wrapped = of {
                    stored = wrappedMarker(name)
                }
            default:
                break
            }
            if !label && !member {
                out.append(renamed(t, .ident(stored)))
                continue
            }
        default:
            break
        }
        out.append(t)
    }
}

extension Parser {
    // Where the block that starts at token `from` ends.
    func closing(_ from: Int) -> Int {
        var depth = 0
        for k in from..<toks.count {
            if isPunctToken(toks[k], "{") {
                depth += 1
            } else if isPunctToken(toks[k], "}") {
                depth -= 1
            }
            if depth == 0 {
                return k
            }
        }
        return toks.count - 1
    }

    // Puts a getter and a setter in the place of the observers, of `name`,
    // here.
    mutating func makeAccessors(_ name: String, _ at: Int, _ of: ObserverOwner) throws {
        let from = pos
        var stored = "ts_stored"
        if case .inherited = of {
            stored = "super.ts_name"
        } else if case .wrapped = of {
            stored = "ts_wrapped"
        }
        _ = bump()
        let first = identAt(0)
        let firstAt = here()
        var set: [Token] = []
        var did: [Token] = []
        var seen: [String] = []
        var keepsOld = false
        while !isPunct("}") {
            let word = try identName("'willSet' or 'didSet'")
            let place = nameAt
            if word == "get" || word == "set" {
                throw observerBeside(first, firstAt, word == "get")
            }
            if word != "willSet" && word != "didSet" {
                throw ParseError(message: "expected 'willSet' or 'didSet'", at: place)
            }
            if seen.contains(word) {
                throw ParseError(message: "variable already has '\(word)'", at: place)
            }
            seen.append(word)
            let will = word == "willSet"
            var param = will ? "newValue" : "oldValue"
            var paramAt = at
            var used = false
            if eat("(") {
                param = try identName("parameter name")
                paramAt = nameAt
                try expect(")", "after the parameter name")
                used = true
            }
            try expect("{", "to start block")
            let end = closing(pos - 1)
            if !isPunctToken(toks[end], "}") {
                throw ParseError(message: "expected '}' at end of block", at: toks[end].at)
            }
            let body = Array(toks[pos..<end])
            pos = end + 1
            var out = quoted("\ndo {", name, at)
            if used || mentions(body, 0, body.count, param) {
                keepsOld = keepsOld || !will
                out += quoted("\nlet", name, at)
                out.append(
                    Token(
                        tok: .ident(param), newlineBefore: false, spaceBefore: true, at: paramAt,
                        end: paramAt == at ? at : paramAt + param.count))
                out += quoted(will ? " = ts_new" : " = ts_old", name, at)
            }
            // A `return` is only for the observer.
            let returns = body.contains { isPunctToken($0, "return") }
            if returns {
                out += quoted("\n({ () -> Void in", name, at)
            }
            var new: [Token] = []
            storedNames(body, name, of, &new)
            if let t = new.first {
                new[0] = Token(tok: t.tok, newlineBefore: true, spaceBefore: true, at: t.at, end: t.end)
            }
            out += new
            out += quoted(returns ? "\n})()\n}" : "\n}", name, at)
            if will {
                set += out
            } else {
                did += out
            }
            _ = eat(";")
        }
        let last = toks[pos]
        var all = quoted("{ get { return \(stored) } set(ts_new) {", name, at)
        all += set
        if keepsOld {
            all += quoted("\nlet ts_old = \(stored)", name, at)
        }
        all += quoted("\n\(stored) = ts_new", name, at)
        all += did
        all += quoted("\n}", name, at)
        all.append(last)
        toks = Array(toks[..<from]) + all + Array(toks[(pos + 1)...])
        pos = from
    }

    // `var name = value`, at its observers.
    mutating func observedVar(
        _ mutable: Bool, _ name: String, _ place: Int, _ written: TypeRef?, _ initial: Expr?, _ start: Int, _ onTop: Bool
    ) throws -> Stmt {
        if !mutable {
            throw ParseError(message: letObserved)
        }
        guard let value = initial else {
            throw ParseError(message: "non-member observing properties require an initializer", at: place)
        }
        if let last = sameAccess.last, last.1 == place {
            throw severalComputed(start)
        }
        guard let ty = written ?? valueType(value) else {
            throw ParseError(message: "a variable with observers needs a type annotation here", at: place)
        }
        let end = lastEnd()
        try makeAccessors(name, place, .scope)
        if onTop {
            var body = observedGlobals
            try computed(&body, name, place, ty, true)
            observedGlobals = body
            if isPunct(",") {
                throw severalComputed(place)
            }
            try endOfStmt()
        } else {
            let getter = try computedLocal(name, place, ty)
            after.append(getter)
        }
        var s = Stmt.varDecl(true, "$" + name, ty, value).placed(start, end: end)
        s.namesAt = [place]
        return s
    }

    // Gives the stored properties of classes that a subclass may override a
    // getter and a setter.
    func overriddenFields(_ items: [Item]) -> [Item] {
        var names: [String: Bool] = [:]
        for item in items {
            if case .typeDecl(let d) = item {
                for m in d.body.methods where m.isOverride && m.kind == "getter" {
                    names[m.name] = true
                }
            }
        }
        if names.isEmpty {
            return items
        }
        var out: [Item] = []
        for item in items {
            guard case .typeDecl(let d) = item, d.kind == "class" || d.kind == "actor" else {
                out.append(item)
                continue
            }
            var new = d
            for i in 0..<d.body.fields.count {
                let f = d.body.fields[i]
                if names[f.name] == nil || f.observed {
                    continue
                }
                guard let ty = f.type ?? valueType(f.defaultValue) else {
                    continue
                }
                var body = TypeBody()
                aroundStored(&body, f.name, f.nameAt, ty, f.at, f.end, [:])
                if !f.mutable {
                    _ = body.methods.removeLast()
                }
                for k in 0..<body.methods.count {
                    body.methods[k].at = f.at
                    body.methods[k].end = f.end
                }
                new.body.methods += body.methods
                new.body.fields[i].observed = true
            }
            out.append(.typeDecl(new))
        }
        return out
    }
}
