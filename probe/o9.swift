var xs = [1, 2, 3]
func grow() { xs.append(1) }
func f() { var s = xs.mutableSpan; s[0] = 5; grow(); s[1] = 7; print(xs) }
f()
