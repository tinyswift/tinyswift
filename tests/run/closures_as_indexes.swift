// Compound assignments through a subscript that takes a closure or a key path.
struct P { var x = 1, y = 2
    subscript(_ k: WritableKeyPath<P, Int>) -> Int { get { self[keyPath: k] } set { self[keyPath: k] = newValue } }
    subscript(by f: (Int) -> Int) -> Int { get { f(x) } set { x = newValue } } }
var p = P()
p[\.x] += 3
p[by: { $0 * 2 }] += 1
print(p.x, p.y)
func f() { var q = P(); q[\.y] -= 1; q[by: { n in n + 10 }] *= 2; print(q.x, q.y) }
f()
