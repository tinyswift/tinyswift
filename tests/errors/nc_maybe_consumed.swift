struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f(_ c: Bool) {
    let h = H(n: 1)
    if c {
        take(h)
    }
    look(h)
}
// expect-error: 13:10: 'h' used after consume
