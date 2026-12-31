// Default values of what enum cases hold, and types in `if let x: T`.
enum Shape {
    case circle(radius: Double = 1)
    case box(width: Int, height: Int = 2, name: String = "box")
    case text(String = "none", size: Int = 12)
    indirect case group(Shape, times: Int = 3)
}
func show(_ s: Shape) -> String {
    switch s {
    case .circle(let r): return "circle \(r)"
    case .box(let w, let h, let name): return "\(name) \(w)x\(h)"
    case .text(let t, let size): return "\(t) \(size)"
    case .group(let inner, let n): return "\(n) * \(show(inner))"
    }
}
print(show(.circle()), show(.circle(radius: 2.5)))
print(show(.box(width: 1)), show(Shape.box(width: 1, name: "b")), show(.box(width: 3, height: 4)))
print(show(.text()), show(.text("a")), show(.text(size: 3)), show(.text("b", size: 4)))
print(show(.group(.circle())), show(.group(.text("x"), times: 1)))

func half(_ n: Int) -> Int? { n % 2 == 0 ? n / 2 : nil }
func quarter(_ n: Int) -> Int {
    guard let h: Int = half(n), let q: Int = half(h) else { return -1 }
    return q
}
print(quarter(8), quarter(6))
var left = 3
while let n: Int = left > 0 ? left : nil { print(n, terminator: " "); left -= 1 }
print()
