// expect-error: 6:5: overlapping accesses to 'm'
func f() {
    var xs = [1]
    var m = xs.mutableSpan
    let r = m.bytes
    m[0] = 2
    print(r.byteCount)
}
f()
