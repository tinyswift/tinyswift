struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f(_ h: borrowing H) {
    take(h)
}
// expect-error: 9:10: 'h' is borrowed and cannot be consumed
