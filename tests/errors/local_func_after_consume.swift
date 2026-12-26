// expect-error: 7:5: 't' used after consume
struct T: ~Copyable { var n: Int; consuming func end() {} }
func f() {
    let t = T(n: 1)
    func show() { print(t.n) }
    t.end()
    show()
}
f()
