struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) { self.a = a; self.b = "b" }
  init(two a: Int) { self.a = a; self.b = "x"; self = N(a + 1) }
  init(three a: Int) { self.a = a; self.b = "y"; self.init(a + 2) }
  init(four a: Int) { self.a = a; if a > 1 { self = N(7); return }; self.b = "p" }
  init(five a: Int) { self.init(a); self = N(9) }
  deinit { print("bye", a, b) }
}
func f() { let n = N(two: 1); print(n.a); let q = N(five: 1); print(q.a) }
f()
