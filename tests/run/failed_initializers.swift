// Initializers that throw after they have set some of the properties: those
// are let go of, and nothing else.
enum Failure: Error { case bad }

func fail(_ n: Int) throws -> Int {
    if n > 0 { throw Failure.bad }
    return n
}

final class Token {
    let name: String
    init(_ name: String) { self.name = name }
    deinit { print("bye", name) }
}

struct Plain {
    var first: Token
    let text: String
    let last: Int

    init(_ n: Int) throws {
        first = Token("first \(n)")
        text = "text \(n)"
        last = try fail(n)
    }

    init(again n: Int) throws {
        try self.init(n)
        first = Token("again")
        _ = try fail(n + 1)
    }
}

struct Maybe {
    let token: Token
    init?(_ n: Int) {
        token = Token("maybe \(n)")
        if n > 0 { return nil }
    }
}

struct Defaults {
    var items = [Token("default")]
    let count: Int
    init(_ n: Int) throws { count = try fail(n) }
}

enum Choice {
    case one(Token), none
    init(_ n: Int) throws {
        self = .one(Token("choice \(n)"))
        _ = try fail(n)
    }
}

struct Pair<T> {
    let a: T
    let b: T
    init(_ make: (Int) throws -> T) throws {
        a = try make(0)
        b = try make(1)
    }
}

class Base {
    let token: Token
    let n: Int
    init(_ n: Int) throws {
        token = Token("base \(n)")
        self.n = try fail(n)
    }
}

final class Derived: Base {
    let more: [Token]
    override init(_ n: Int) throws {
        more = [Token("derived \(n)")]
        try super.init(n)
    }
}

func attempt(_ what: String, _ body: () throws -> Void) {
    do {
        try body()
        print(what, "worked")
    } catch {
        print(what, "failed")
    }
}

for n in 0..<2 {
    attempt("plain \(n)") {
        let p = try Plain(n)
        print(p.text)
    }
    attempt("again \(n)") { print(try Plain(again: n).text) }
    attempt("maybe \(n)") {
        if let m = Maybe(n) { print(m.token.name) }
    }
    attempt("defaults \(n)") {
        let d = try Defaults(n)
        print(d.items.count)
    }
    attempt("choice \(n)") {
        if case .one(let t) = try Choice(n) { print(t.name) }
    }
    attempt("pair \(n)") {
        let p = try Pair<Token> { (i: Int) throws -> Token in
            _ = try fail(n * i)
            return Token("pair \(n) \(i)")
        }
        print(p.a.name, p.b.name)
    }
    attempt("base \(n)") {
        let b = try Base(n)
        print(b.n)
    }
    attempt("derived \(n)") {
        let d = try Derived(n)
        print(d.more.count)
    }
}
