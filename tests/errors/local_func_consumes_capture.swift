// expect-error: 5:19: 't' is borrowed and cannot be consumed
struct T: ~Copyable { var n: Int; consuming func end() {} }
func f() {
    let t = T(n: 1)
    func show() { t.end() }
    show()
}
f()
