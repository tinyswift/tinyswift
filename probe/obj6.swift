final class C { var xs = [1, 2, 3] }
func grow(_ c: C) { c.xs.append(5) }
func f() {
    let c = C()
    let s = c.xs.span
    grow(c)
    print(s[1])
}
f()
