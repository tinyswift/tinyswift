var xs = [1, 2, 3]
struct T { nonisolated(unsafe) static var ys = [1, 2] }
func f() {
    var s = xs.mutableSpan
    s[0] = 10
    print(xs)
    var t = T.ys.mutableSpan
    t[0] = 3
    print(T.ys)
}
f()
