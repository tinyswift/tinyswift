enum E: Error { case bad }
class C { var a: Int; var b = "x"
  init(_ a: Int) throws { self.a = a; if a == 1 { throw E.bad } }
  convenience init(two a: Int) throws { if a == 1 { throw E.bad }; try self.init(a + 1); if a == 2 { throw E.bad }  }
  init(three a: Int) throws { if a == 1 { throw E.bad }; self.a = a }
  deinit { print("bye", a, b) }
}
class D: C { var d = "d"
  init(d a: Int) throws { if a == 3 { throw E.bad }; try super.init(a) ; if a == 2 { throw E.bad } }
  deinit { print("bye D") } }
func f() { for i in 0..<4 { print(i)
 do { let n = try C(i); print("ok", n.a) } catch { print("caught 1") }
 do { let n = try C(two: i); print("ok", n.a) } catch { print("caught 2") } 
 do { let n = try C(three: i); print("ok", n.a) } catch { print("caught 3") } 
 do { let n = try D(d: i); print("ok", n.a) } catch { print("caught D") } 
 } }
f()
