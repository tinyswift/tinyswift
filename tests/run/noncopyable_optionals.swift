struct Token: ~Copyable {
    let id: Int
    init(id: Int) { self.id = id }
    deinit { print("drop \(id)") }
    borrowing func show() -> String { "token \(id)" }
}

struct Slot: ~Copyable {
    var held: Token?
    init() { held = nil }
    mutating func put(_ t: consuming Token) { held = consume t }
    mutating func take() -> Token? { held.take() }
}

func describe(_ t: borrowing Token?) -> String {
    switch t {
    case .some(let x): return x.show()
    case .none: return "empty"
    }
}

func make(_ n: Int) -> Token? {
    if n > 0 { return Token(id: n) }
    return nil
}

func use(_ t: consuming Token?) {
    if let x = t {
        print("using \(x.id)")
    } else {
        print("nothing")
    }
}

func demo() {
    var a: Token? = Token(id: 1)
    print(describe(a))
    print(a != nil)
    if let t = a.take() { print("took \(t.id)") }
    print(describe(a), a == nil)
    a = Token(id: 2)
    a = nil
    a = make(3)
    use(a)
    use(make(0))
    var s = Slot()
    s.put(Token(id: 4))
    print(s.held?.show() ?? "none")
    if let t = s.take() { print("slot gave \(t.id)") }
    print(s.held == nil)
    s.put(Token(id: 5))
    print(describe(s.held))
}

demo()
var counts: Int? = 3
print(counts.take() ?? 0, counts ?? 0)
