struct Point {
    var x = 0
    mutating func move() { x += 1 }
}
struct Path {
    var points = [Point()]
    subscript(i: Int) -> Point {
        get { points[i] }
        set { points[i] = newValue }
    }
}
var p = Path()
// expect-error: 14:1: changing part of a subscript's value is not supported yet
p[0].move()
