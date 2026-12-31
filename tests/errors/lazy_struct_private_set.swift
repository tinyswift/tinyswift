// expect-error: 6:3: cannot assign to property: 'x' setter is inaccessible
struct Point {
    private(set) lazy var x = 1
}
var p = Point()
p.x = 3
