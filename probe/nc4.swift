enum E: Error { case bad }
final class K { let n: Int; init(_ n: Int) { self.n = n }; deinit { print("K gone", n) } }
class N { var a: K; var b: String
  init(_ i: Int) throws { self.a = K(i); if i == 1 { throw E.bad }; self.b = "b"; if i == 2 { throw E.bad } }
  deinit { print("bye", a.n, b) }
}
class M: N { let c: K
  override init(_ i: Int) throws { c = K(i * 10); try super.init(i); if i == 3 { throw E.bad } }
  deinit { print("bye M") } 
}
func f() { for i in 0..<4 { do { let n = try N(i); print("ok", n.a.n) } catch { print("caught", i) }
  do { let n = try M(i); print("ok", n.a.n) } catch { print("caught M", i) } } }
f()
