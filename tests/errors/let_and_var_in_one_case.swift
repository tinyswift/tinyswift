// expect-error: 4:33: 'var' pattern binding must match previous 'let' pattern binding
func sized(_ x: Int) -> Int {
    switch x {
    case let a where a < 5, var a where a > 10: return a
    default: return 0
    }
}
print(sized(3))
