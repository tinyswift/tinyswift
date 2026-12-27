func f() { var xs = [1, 2]; let s = xs.span.extracting(first: 1); xs[0] = 2; print(s[0]) }
f()
