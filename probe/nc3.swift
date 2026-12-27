enum E: Error { case bad }
struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) throws { self.a = a; if a == 1 { throw E.bad }; self.b = "b"; if a == 2 { throw E.bad } }
  deinit { print("bye", a, b) }
}
func f() { for i in 0..<3 { do { let n = try N(i); print("ok", n.a) } catch { print("caught", i) } } }
f()
