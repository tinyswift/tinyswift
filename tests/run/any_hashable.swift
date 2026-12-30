// `AnyHashable`.
struct P: Hashable { var x = 1 }
let a = AnyHashable(1), b: AnyHashable = "s", c: AnyHashable = P()
print(a == AnyHashable(1), a == b, c == AnyHashable(P()), a, b, c)
debugPrint(b)
var d: [AnyHashable: Any] = [a: 1, "s": "two", P(): 3.5]
print(d["s"]!, d[1] as? Int ?? 0, d.count)
d["new"] = true; print(d["new"] ?? "none", d["zz"] ?? "none")
print(a.base as? Int ?? 0, a.base is String)
func f(_ x: AnyHashable, _ y: AnyHashable?) -> Bool { x == y }
let n = 4; print(f(n, 4), f(n, nil), f(n, n), f(a, a))
let s: Set<AnyHashable> = [1, "a", 1, true]; print(s.count, s.contains("a"), s.contains(2))
let l: [AnyHashable] = [1, 2.5, "x"]; print(l)
