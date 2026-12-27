func f() { let xs = [1, 2]; var s = xs.span; let ys = [3]; let t = s.extracting(first: 1); s = ys.span; print(t[0], s[0]) }
f()
