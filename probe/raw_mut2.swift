func f() {
    var xs: [UInt32] = [1, 2, 3]
    var raw = xs.mutableSpan.mutableBytes
    raw.storeBytes(of: 8, toByteOffset: 4, as: UInt32.self)
    print(xs)
}
f()
