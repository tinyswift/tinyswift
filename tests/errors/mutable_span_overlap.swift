// expect-error: 5:11: overlapping accesses to 'xs'
func f() {
    var xs = [1]
    var view = xs.mutableSpan
    print(xs)
    view[0] = 2
}
f()
