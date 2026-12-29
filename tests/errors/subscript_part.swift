struct Point {
    var x = 0
    mutating func move() { x += 1 }
}
struct Path {
    var points = [Point()]
    subscript(i: Int) -> Point {
        points[i]
    }
}
var p = Path()
// expect-error: 13:1: cannot use mutating member on immutable value: subscript is get-only
p[0].move()
