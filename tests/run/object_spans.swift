// A `mutableSpan` of an object's property uses it until its last use.
class C { var xs = [1, 2, 3]
    func look() { print(xs.count) }
    func g() -> Int { var s = xs.mutableSpan; s[0] = 9; let n = s.count; if n > 5 { return n }
        s[1] = 8; look2(n > 7); xs.append(n); look(); return n }
    func look2(_ b: Bool) { if b { look() } }
    func h() -> Int { var s = xs.mutableSpan; s[0] = 9; return s.count }
    func k(_ i: Int) throws { var s = xs.mutableSpan; s[0] = i; try check(i); s[2] = 1 }
    func check(_ i: Int) throws { if i == 4 { throw E() }; if i == 5 { look() } }
    func many() { for i in 0..<3 { var s = xs.mutableSpan; if i == 1 { continue }; s[i] = i * 10; if i == 2 { break } }; look() }
    func two(_ d: C) { var s = xs.mutableSpan; var t = d.xs.mutableSpan; s[0] = 70; t[0] = 71; t[1] = 72; s[1] = t[1]; d.look() }
}
struct E: Error {}
let c = C()
print(c.g(), c.h()); print(c.xs)
do { try c.k(4) } catch { print("caught") }
c.look()
c.many()
print(c.xs)
var g = [1, 2]
func addg() { g.append(3) }
try c.k(6)
func globals() {
    var s = g.mutableSpan
    s[0] = 5
    let n = s.count
    addg()
    print(g, n)
}
globals()
c.two(C())
print(c.xs)
