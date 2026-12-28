// expect-error: 6:5: overlapping accesses to 'm'
func f() {
    var xs = [1, 2]
    var m = xs.mutableSpan
    var r = m.mutableBytes
    m[0] = 1
    r.storeBytes(of: 1, as: UInt8.self)
}
f()
