struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f() {
    let h = H(n: 1)
    for _ in 0..<2 {
        take(h)
    }
}
// expect-error: 11:14: 'h' consumed in a loop
