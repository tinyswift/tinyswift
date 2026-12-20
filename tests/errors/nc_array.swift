struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f() {
    let a: [H] = []
    print(a.count)
}
// expect-error: 9:18: type 'H' does not conform to protocol 'Copyable'
