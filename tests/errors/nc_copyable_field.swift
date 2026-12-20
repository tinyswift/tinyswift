struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
struct S {
    var h: H
}
// expect-error: 9:5: stored property 'h' of 'Copyable'-conforming struct 'S' has non-Copyable type 'H'
