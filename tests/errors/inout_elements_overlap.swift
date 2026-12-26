// expect-error: 12:15: overlapping accesses to 'ps'
struct Point {
    var a = 0
    var b = 0
}

func add(_ a: inout Int, _ b: inout Int) {
    a += b
}

var ps = [Point(), Point()]
add(&ps[0].a, &ps[1].b)
