struct E: Error {}
final class R { let v: Int; init(_ v: Int) { self.v = v } }
struct M: ~Copyable { var r = R(7)
    deinit { print("deinit", r.v) } }
func eat(_ m: consuming M) { print("eat") }
func use(_ m: borrowing M) { print("use", m.r.v) }
func bad() throws { throw E() }
func a(_ x: inout M) throws { defer { x = M(); print("again") }; eat(x); try bad() }
func b() { let x = M(); defer { use(x) }; use(x) }
func c() { var x = M(); eat(x); x = M(); defer { use(x) }; print("c") }
func d(_ x: inout M) { do { eat(x); throw E() } catch { x = M() } }
func e() { var x = M(); do { try bad(); eat(x); x = M() } catch { use(x) } }
func f(_ n: Int) { for i in 0..<3 { let x = M(); defer { use(x) }; if i == n { continue }; if i == 2 { break }; print(i) } }
func g() -> Int { var x = M(); do { defer { use(x) }; print("in") }; eat(x); x = M(); return x.r.v }
func h() { let x = M(); if true { defer { use(x) }; print("h") }; eat(x) }
func i() { let x = M(); do { try bad(); eat(x) } catch { eat(x) } }
var m = M()
try? a(&m)
b(); c(); d(&m); e(); f(1); print(g()); h(); i()
