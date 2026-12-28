// expect-error: 5:5: overlapping accesses to 'xs'
func f() {
    var xs = [1]
    let r = xs.span.bytes
    xs.append(2)
    print(r.byteCount)
}
f()
