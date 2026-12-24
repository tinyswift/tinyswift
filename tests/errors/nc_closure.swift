struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f() {
    let h = H(n: 1)
    let g = { print(h.n) }
    g()
}
// expect-error: 10:13: noncopyable 'h' cannot be captured by an escaping closure
