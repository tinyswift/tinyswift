struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f() {
    let h = H(n: 1)
    let a = h
    take(h)
    look(a)
}
// expect-error: 11:10: 'h' used after consume
