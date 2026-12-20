struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
extension H {
    mutating func bump() { n += 1 }
}
func f() {
    let h = H(n: 1)
    h.bump()
}
// expect-error: 13:5: cannot use mutating member on immutable value: 'h' is a 'let' constant
