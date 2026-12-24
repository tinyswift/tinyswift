struct Squares {
    subscript(n: Int) -> Int {
        return n * n
    }
}
var s = Squares()
// expect-error: 8:1: cannot assign through subscript: subscript is get-only
s[2] = 5
