struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) { self.a = a; self.b = "b" }
  init(two a: Int) { self.a = a; self.b = "x"; self = N(a + 1); self.a += 10 }
  init(five a: Int) { self.init(a); self = N(9) }
  init(six a: Int) { self.init(a); if a > 1 { self = N(9) } }
  init(seven a: Int) { self.a = a; self.b = "s"; if a > 1 { self = N(9) } else { self.b = "t" } }
  init(eight a: Int) { self.a = a; self.b = "s"; for i in 0..<2 { self = N(i) } }
  deinit { print("bye", a, b) }
}
func f() { do { let n = N(two: 1); print(n.a) }; do { let q = N(five: 1); print(q.a) }; do { let q = N(six: 1); print(q.a) }; do { let q = N(six: 2); print(q.a) }
 do { let q = N(seven: 1); print(q.a, q.b) }; do { let q = N(seven: 2); print(q.a) }; do { let q = N(eight: 2); print(q.a) } }
f()
