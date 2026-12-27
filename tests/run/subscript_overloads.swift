// Subscripts that differ only in the type of their index, with setters.
struct S { var a = [1, 2]; var d = ["x": 1]
    subscript(i: Int) -> Int { get { a[i] } set { a[i] = newValue } }
    subscript(k: String) -> Int { get { d[k]! } set { d[k] = newValue } } }
var s = S(); s["x"] = 4; s[0] = 5; s["x"] += 1; s[1] += 9; print(s.a, s.d)
