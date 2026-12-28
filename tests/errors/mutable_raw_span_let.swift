// expect-error: 5:13: cannot use mutating getter on value: 'm' is a 'let' constant
func f() {
    var xs = [1, 2]
    let m = xs.mutableSpan
    var r = m.mutableBytes
    r.storeBytes(of: 1, as: UInt8.self)
}
f()
