// expect-error: 6:9: assigning to 'self' in an initializer of a noncopyable type is not supported yet
struct T: ~Copyable {
    var n: Int
    init(n: Int) { self.n = n }
    init(other: Int) {
        self = T(n: other)
    }
}
let t = T(other: 1)
print(t.n)
