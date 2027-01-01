// expect-error: 6:19: using 'self' in a generic function declared next to it is not supported yet
struct S {
    var n = 1
    func f() {
        func show<T>(_ x: T) {
            print(self.n, x)
        }
        ["a"].forEach(show)
    }
}
S().f()
