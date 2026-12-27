enum E: Error { case bad }
func check(_ a: Int) throws -> Int { if a == 1 { throw E.bad }; return a }
struct N: ~Copyable { var a: Int; var b: String
  init(_ a: Int) throws { self.a = try check(a); self.b = "b" }
  init(two a: Int) throws { try self.init(a) }
  init(three a: Int) throws { try self.init(a); if a == 2 { throw E.bad } }
  deinit { print("bye", a, b) }
}
struct Z: ~Copyable { var n: N
  init(_ i: Int) throws { n = try N(three: i) } 
  deinit { print("Z", n.a) } }
func f() { for i in 0..<3 { do { let n = try N(three: i); print("ok", n.a) } catch { print("caught", i) }; do { let n = try Z(i); print("ok", n.n.a) } catch { print("caught", i) } } }
f()
