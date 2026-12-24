// expect-error: 13:13: 'p.left' used after consume
struct Token: ~Copyable {
    let id: Int
}

struct Pair: ~Copyable {
    var left: Token
    var right: Token
}

func f(_ p: consuming Pair) {
    let l = p.left
    let m = p.left
    print(l.id, m.id)
}
