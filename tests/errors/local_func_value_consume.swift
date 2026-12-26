// expect-error: 11:5: noncopyable 't' cannot be consumed when captured by an escaping closure or borrowed by a non-Escapable type
struct Token: ~Copyable {
    var n: Int
    consuming func close() { print(n) }
}
func apply(_ f: () -> Void) { f() }
func demo() {
    let t = Token(n: 1)
    func show() { print(t.n) }
    apply(show)
    t.close()
}
demo()
