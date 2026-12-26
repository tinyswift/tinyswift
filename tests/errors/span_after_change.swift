// expect-error: 5:5: overlapping accesses to 'xs'
func f() {
    var xs = [1]
    let view = xs.span
    xs.append(2)
    print(view[0])
}
f()
