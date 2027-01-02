// Tuples of variables that are assigned at once, and members without their
// type in calculations.
var (a, b) = (1.5, 2.5)
(a, b) = (1, 2)
print(a, b)
struct Parts {
    var x = 1.0
    var maybe: Int? = nil
    var byte: UInt8 = 0
}
var p = Parts()
(p.x, p.maybe, p.byte) = (3, 4, 5)
print(p)
(p.maybe, _) = (nil, 1)
(a, (b, p.byte)) = (-1, (7, 8))
print(p, a, b)
var xs = [1.0, 2.0]
(xs[0], xs[1]) = (xs[1], 9)
print(xs)
func both() -> (Int, String) {
    print("called")
    return (7, "seven")
}
var (n, name) = (0, "")
(n, _) = both()
(_, name) = both()
print(n, name)
func inside() -> Double {
    var c = 0.5
    var d: Double?
    (c, d) = (2, 3)
    return c + d!
}
print(inside())

let y = 2.0
let w = 3.0
print(y == -.infinity, y > -.pi, -.pi < y, y != .pi, [1.0].contains(-.pi))
print(max(y, .pi), max(-.pi, y), min(.pi, y), max(y, .pi * 2))
print(y > .pi / 2, .pi / 2 < y, y < .pi / w, y == 2 * .pi, y * .pi / 180)
func larger<T: Comparable>(_ a: T, _ b: T) -> T { a > b ? a : b }
print(larger(2.0, .pi), larger(-.pi, 1.5), (-0.0).truncatingRemainder(dividingBy: 1))

// A case with values, for a variable whose type says which.
enum Shape {
    case circle(Int), none
}
struct Drawing {
    var shape: Shape
    var sizes: [Double]
    init(_ radius: Int) {
        (shape, sizes) = (.circle(radius), [1, 2])
    }
    mutating func change() {
        (shape, sizes[0]) = (.none, 7)
    }
}
var drawing = Drawing(3)
print(drawing)
drawing.change()
print(drawing)
var (radius, held) = (4, Shape.none)
(radius, held) = (5, .circle(radius))
print(radius, held)
