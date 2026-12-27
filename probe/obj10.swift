struct G { var a = [1, 2]; var b = [3] }
final class C { var g = G(); var h: InlineArray<2, Int> = [1, 2] }
func f() {
    let c = C()
    var s = c.g.a.mutableSpan
    var t = c.g.b.mutableSpan
    s[0] = 9
    t[0] = 8
    print(c.g)
    var h = c.h.mutableSpan
    h[1] = 5
    print(c.h[1])
}
f()
