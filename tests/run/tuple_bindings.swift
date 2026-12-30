// Tuples taken apart in conditions, and patterns in `for` loops.
func p(_ b: Bool) -> (Int, String)? { b ? (1, "a") : nil }

if let (a, b) = p(true) { print(a, b) }
if var (a, b) = p(true), a == 1 {
    a += 1
    b += "!"
    print(a, b)
}
func g() {
    guard let (c, d) = p(true) else { return }
    print(c, d)
    guard let (_, _) = p(false) else {
        print("none")
        return
    }
}
g()
while let (e, _) = p(false) { print(e) }
if case let (x, y)? = p(true) { print(x, y) }

for x: Int in [1, 2] { print(x) }
for var x in [1, 2] {
    x *= 10
    print(x)
}
for (a, b): (Int, String) in [(1, "x")] { print(a, b) }
for case let x? in [1, nil, 3] { print(x) }
for case .some(let y) in [1, nil] { print(y) }
for case (1, let z) in [(1, 2), (2, 3)] { print(z) }
for (i, (a, b)) in [(1, "x"), (2, "y")].enumerated() where i > 0 { print(i, a, b) }
enum Shape { case dot, line(Int) }
for case .line(let n) in [Shape.dot, .line(3), .line(4)] where n > 3 { print(n) }
let mixed = [.line(1), Shape.dot, nil]
print(mixed.count)
