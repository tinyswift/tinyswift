final class C { var xs = [1, 2, 3]; var n = 0 }
struct H { let c = C() }
func f() {
    let c = C()
    var s = c.xs.mutableSpan
    s[0] = 10
    c.n = 4
    s[1] = 20
    print(c.xs)
    c.xs.append(1)
    print(c.xs)
}
f()
