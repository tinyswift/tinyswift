// expect-error: 7:9: replacing a 'self' that already has values is not supported yet in an initializer of a noncopyable type
struct T: ~Copyable {
    var n: Int
    var unit = "C"
    init(n: Int) { self.n = n }
    init(other: Int) {
        self = T(n: other)
    }
}
let t = T(other: 1)
print(t.n)
