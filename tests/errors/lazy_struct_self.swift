// expect-error: 4:31: cannot use mutating member on immutable value: 'self' is immutable
struct Point {
    lazy var x = 1
    func twice() -> Int { 2 * x }
}
