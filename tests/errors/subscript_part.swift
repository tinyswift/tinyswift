struct Point {
    var x = 0
}
struct Path {
    var points = [Point()]
    subscript(i: Int) -> Point {
        get { points[i] }
        set { points[i] = newValue }
    }
}
var p = Path()
// expect-error: 13:1: changing part of a subscript's value is not supported yet
p[0].x = 3
