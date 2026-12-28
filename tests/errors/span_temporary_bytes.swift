// expect-error: 4:15: cannot use mutating getter on this expression: it is not a variable
func f() {
    var xs: [UInt32] = [1, 2, 3]
    var raw = xs.mutableSpan.mutableBytes
    raw.storeBytes(of: 8, toByteOffset: 4, as: UInt32.self)
    print(xs)
}
f()
