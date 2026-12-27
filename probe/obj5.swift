final class C { var xs = [1, 2, 3] }
func f() {
    let c = C()
    var s = c.xs.mutableSpan
    s[0] = 7
    print(c.xs)
    s[1] = 8
}
f()
