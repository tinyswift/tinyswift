// expect-error: 7:5: overlapping accesses to 'xs'
func apply(_ f: () -> Void) { f() }
func demo() {
    var xs = [1, 2, 3]
    let s = xs.span
    apply { print(s[0]) }
    xs.append(4)
    print(xs)
}
demo()
