// expect-error: 17:15: cannot partially consume 'o' when it has a deinitializer
struct Token: ~Copyable {
    let id: Int
}

struct Pair: ~Copyable {
    var left: Token
    var right: Token
}

struct Owner: ~Copyable {
    var t: Token
    deinit { print("bye") }
}

func f(_ o: consuming Owner) {
    let t = o.t
    print(t.id)
}
