// expect-error: 5:16: 'o' is borrowed and cannot be consumed
struct T: ~Copyable {
    var n: Int
    mutating func take(_ o: borrowing T) {
        self = o
    }
}
var t = T(n: 1)
t.take(T(n: 2))
