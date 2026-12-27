final class C { var xs = [1, 2, 3] }
func f() {
    let c = C()
    let s = c.xs.span
    print(s[0])
    c.xs.append(4)
    print(s[1])
}
f()
