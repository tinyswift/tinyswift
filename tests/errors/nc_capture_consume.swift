// expect-error: 10:13: 'm' is borrowed and cannot be consumed
struct M: ~Copyable {
    var n: Int
}
func run(_ body: () -> Void) { body() }
func eat(_ m: consuming M) {}
func f() {
    let m = M(n: 1)
    run {
        eat(m)
    }
}
