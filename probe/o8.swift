class C { var xs = [1, 2, 3] }
func f(_ c: C) { var s = c.xs.mutableSpan; s[0] = 5; c.xs[1] = 2; s[1] = 7; print(c.xs) }
f(C())
