enum E: Error { case bad }
struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) throws { if a == 1 { throw E.bad }; self.a = a; self.b = "b" }
  deinit { print("bye", a, b) }
}
func f() { for i in 0..<2 { do { let n = try N(i); print("ok", n.a) } catch { print("caught", i) } } }
f()
