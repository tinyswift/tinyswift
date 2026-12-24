// expect-error: 9:11: 'a' used after consume
struct Token: ~Copyable {
    let id: Int
}

func f() {
    let a: Token? = Token(id: 1)
    let b = a
    print(a == nil, b == nil)
}
