final class C { var xs = [1, 2, 3] }
func look(_ c: C) { print(c.xs.count) }
func f() {
    let c = C()
    var s = c.xs.mutableSpan
    s[0] = 10
    look(c)
    s[1] = 10
    print(c.xs)
}
f()
