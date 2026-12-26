// expect-error: 6:9: overlapping accesses to 'xs'
func f() {
    var xs = [1]
    var view = xs.mutableSpan
    for i in 0..<2 {
        xs.append(view[0] + i)
    }
}
f()
