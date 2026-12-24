// expect-error: 3:5: 'lazy' properties are only supported in classes for now
struct Point {
    lazy var x: Int = 1
}
