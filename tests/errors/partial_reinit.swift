// expect-error: 14:5: cannot partially reinitialize 'p' after it has been consumed; only full reinitialization is allowed
struct Token: ~Copyable {
    let id: Int
}

struct Pair: ~Copyable {
    var left: Token
    var right: Token
}

func f() {
    var p = Pair(left: Token(id: 1), right: Token(id: 2))
    let l = p.left
    p.left = Token(id: 3)
    print(l.id, p.right.id)
}
