// Tuples in the tuple of names that `let` declares.
func found() -> (Int, (String, (Double, Bool))) { (1, ("a", (2.5, true))) }

let (a, (b, c)) = (1, (2, [3]))
print(a, b, c)
var (x, (y, (z, _))): (Int, (String, (Double, Bool))) = found(), w = 7
x += w
y += "!"
z *= 2
print(x, y, z)

func last(_ p: ((Int, Int), (Int, Int))) -> Int {
    let ((_, left), (_, right)) = p
    return left * right
}
print(last(((1, 2), (3, 4))))

struct Edge {
    let ends: ((Int, Int), String)
    var text: String {
        let ((from, to), name) = ends
        return "\(name): \(from) to \(to)"
    }
}
print(Edge(ends: ((1, 2), "e")).text)
switch last(((0, 1), (0, 5))) {
case let n:
    let (m, (k, _)) = (n, (n + 1, found().1.0))
    print(m, k)
}
