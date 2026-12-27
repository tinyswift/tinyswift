class C { var xs = [1, 2, 3]; var g = G(); var h: InlineArray<2, Int> = [1, 2] }
struct G { var a = [1, 2]; var b = [3] }
func f(_ c: C) { var s = c.g.a.mutableSpan; s[0] = 5; print(c.g.a); var h = c.h.mutableSpan; h[1] = 7; print(c.h[1]) }
f(C())
