struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) { self.a = a; self.b = "b" }
  init(two a: Int) { self.a = a; self.b = "x"; self = N(a + 1) }
}
func f() { do { let n = N(two: 1); print(n.a) } }
f()
