// expect-error: 7:12: implicit conversion to 'Token?' is consuming
struct Token: ~Copyable {
    let id: Int
}

func wrap(_ t: consuming Token) -> Token? {
    return t
}
