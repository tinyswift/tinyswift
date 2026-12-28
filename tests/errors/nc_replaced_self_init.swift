// expect-error: 6:5: conditional initialization or destruction of noncopyable types is not supported; this variable must be consistently in an initialized or uninitialized state through every code path
struct T: ~Copyable {
    var n: Int
    var unit: String
    init(n: Int) { self.n = n; unit = "C" }
    init(other: Int) {
        self.n = 1
        self = T(n: other)
    }
}
let t = T(other: 1)
print(t.n)
