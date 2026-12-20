struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
extension H {
    func g() {}
}
func f(_ h: borrowing H) {
    h.done()
}
// expect-error: 12:5: 'h' is borrowed and cannot be consumed
