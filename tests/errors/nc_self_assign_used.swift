// expect-error: 6:15: 'o' used after consume
struct T: ~Copyable {
    var n: Int
    mutating func take(_ o: consuming T) {
        self = o
        print(o.n)
    }
}
var t = T(n: 1)
t.take(T(n: 2))
