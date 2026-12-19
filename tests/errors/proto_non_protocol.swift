// expect-error: 5:11: inheritance from non-protocol type 'A'
struct A {
    var x: Int
}
struct B: A {
    var y: Int
}
