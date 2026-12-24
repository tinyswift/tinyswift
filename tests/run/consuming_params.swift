// `consuming` parameters are mutable bindings the function owns.

struct Token: ~Copyable {
    var id: Int
    init(id: Int) { self.id = id }
    deinit { print("drop \(id)") }
    mutating func bump() { id += 1 }
}

func change(_ t: consuming Token) -> Token {
    t.bump()
    t = Token(id: t.id * 10)
    return t
}

func relay(_ t: consuming Token) -> Token {
    let old = t
    print("relaying \(old.id)")
    t = Token(id: old.id + 100)
    return t
}

func count(_ n: consuming Int) -> Int {
    n += 1
    return n
}

func first() {
    let a = change(Token(id: 1))
    print("changed to \(a.id)")
}

func second() {
    let b = relay(Token(id: 3))
    print("relayed to \(b.id)")
}

first()
second()
print(count(4))
