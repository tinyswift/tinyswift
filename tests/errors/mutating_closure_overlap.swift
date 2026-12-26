// expect-error: 13:5: overlapping accesses to 'p'
struct Point {
    var a = 0
    var b = 0

    mutating func shift(_ by: () -> Int) {
        a += by()
    }
}

func f() {
    var p = Point()
    p.shift { p.b }
    print(p.a)
}
