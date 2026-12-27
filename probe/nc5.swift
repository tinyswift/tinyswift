func note(_ s: String) -> Int { print(s); return 1 }
struct S { var a = note("a"); var b: Int
  init(b: Int) { self.b = b }
  init() { print("start"); self.init(b: 2); print("end", a) } }
class C { var a = note("ca"); var b: Int
  init(b: Int) { self.b = b }
  convenience init() { print("cstart"); self.init(b: 2); print("cend", a) } }
struct N: ~Copyable { var a = note("na"); var b: Int
  init(b: Int) { self.b = b }
  init(_ x: Int) { print("nstart"); if x > 0 { self.init(b: 2) } else { self.init(b: 3) }; print("nend", b) }
  deinit { print("n bye") } }
func f() { _ = S(); _ = C(); let n = N(1); print(n.b) }
f()
