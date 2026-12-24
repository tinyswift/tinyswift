// expect-error: 13:13: 'p' used after partial consume
struct Token: ~Copyable {
    let id: Int
}

struct Pair: ~Copyable {
    var left: Token
    var right: Token
}

func f(_ p: consuming Pair) {
    let l = p.left
    let q = p
    print(l.id, q.right.id)
}
