// expect-error: 10:5: noncopyable type 'Token' cannot be substituted for copyable generic parameter 'T' in 'show'
struct Token: ~Copyable {
    let id: Int
}
func show<T>(_ x: borrowing T) {
    print("x")
}
func demo() {
    let t = Token(id: 1)
    show(t)
}
demo()
