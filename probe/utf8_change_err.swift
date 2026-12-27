func f() { var s = "abc"; let u = s.utf8.span; s += "d"; print(u.count) }
f()
