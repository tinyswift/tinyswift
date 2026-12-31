// expect-error: 5:24: cannot use mutating member on immutable value: 'p' is a 'let' constant
struct Point {
    lazy var x: Int = 1
}
let p = Point(); print(p.x)
