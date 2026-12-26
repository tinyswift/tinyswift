// expect-error: 10:5: noncopyable 't' cannot be consumed when captured by an escaping closure or borrowed by a non-Escapable type
struct Token: ~Copyable {
    var n: Int
    consuming func close() { print(n) }
}
func demo() {
    let t = Token(n: 1)
    func show() { print(t.n) }
    show()
    t.close()
}
demo()
