// expect-error: 6:5: extensions must not contain stored properties
struct A {
    var x: Int
}
extension A {
    var y = 0
}
