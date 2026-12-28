// Initializers that throw: `deinit` runs only for a value, or the part of
// an object that a class adds, whose stored properties were all set.
enum E: Error { case bad }
struct N: ~Copyable { var a: Int; var b: String
    init(_ a: Int) throws { if a == 1 { throw E.bad }; self.a = a; self.b = "b" }
    init(v a: Int) { self.a = a; self.b = "v" }
    init(w a: Int) throws { self.a = a; self.b = "w"; if a == 2 { throw E.bad } }
    init(x a: Int) throws { self.init(v: a); if a == 3 { throw E.bad } }
    init(z a: Int) throws { try self.init(a) }
    init(y a: Int) throws { self.a = 100; self.b = "y"; self = try N(a); self.b = "z"; if a == 3 { throw E.bad } }
    deinit { print("bye", a, b) }
}
struct P: ~Copyable { var a: Int; var b: String
    init(_ a: Int) throws { self.a = a; if a == 1 { throw E.bad }; self.b = "b"; }
}
class G<T> { var v: T; init(_ v: T, _ i: Int) throws { if i == 0 { throw E.bad }; self.v = v; if i == 1 { throw E.bad } }; deinit { print("G", v) } }
class B { var v: Int; init(_ v: Int, _ i: Int) throws { if i == 0 { throw E.bad }; self.v = v; if i == 1 { throw E.bad } }; deinit { print("B", v) } }
class H: B { init(h: Int) throws { try super.init(h, h); if h == 2 { throw E.bad } } }
class I: B { let k: Int; init(i: Int) throws { if i == 4 { throw E.bad }; k = i; try super.init(i, i) }; deinit { print("I", k) } }
class J: H { deinit { print("J") } }
func f() { for i in 0..<5 {
    do { let n = try N(i); print("ok", n.a) } catch { print("caught", i) }
    do { let n = try N(w: i); print("ok w", n.a) } catch { print("caught w", i) }
    do { let n = try N(z: i); print("ok z", n.a) } catch { print("caught z", i) }
    do { let n = try N(x: i); print("ok x", n.a) } catch { print("caught x", i) }
    do { let n = try N(y: i); print("ok y", n.a) } catch { print("caught y", i) }
    do { let n = try P(i); print("ok p", n.a) } catch { print("caught p", i) }
    do { let n = try G("s", i); print("ok g", n.v) } catch { print("caught g", i) }
    do { let n = try H(h: i); print("ok h", n.v) } catch { print("caught h", i) }
    do { let n = try I(i: i); print("ok i", n.v) } catch { print("caught i", i) }
    do { let n = try J(h: i); print("ok j", n.v) } catch { print("caught j", i) }
} }
f()
class A0 { let n: Int; init() { n = 1 }; deinit { print("A", n) } }
class B0: A0 { let s: String; init(_ b: Bool) throws { if b { throw E.bad }; s = "s"; super.init() }; deinit { print("B", s) } }
for b in [true, false] { do { let x = try B0(b); print(x.s) } catch { print("c") } }
// A class without initializers inherits those that throw.
class Base { let n: Int; init(_ x: Int) throws { if x == 0 { throw E.bad }; n = x } }
class Derived: Base {}
print((try? Derived(0)) == nil, try Derived(1).n)
