// Initializers of noncopyable types that replace `self`: a value that
// was complete ends, with its `deinit`.
struct N: ~Copyable { var a: Int; var b: String
    init(_ a: Int) { self.a = a; self.b = "b" }
    init(two a: Int) { self.a = a; self.b = "x"; self = N(a + 1); self.a += 10 }
    init(five a: Int) { self.init(a); self = N(9) }
    init(six a: Int) { self.init(a); if a > 1 { self = N(9) } }
    init(seven a: Int) { self.a = a; self.b = "s"; if a > 1 { self = N(9) } else { self.b = "t" } }
    init(eight a: Int) { self.a = a; self.b = "s"; for i in 0..<2 { self = N(i) } }
    deinit { print("bye", a, b) }
}
func f() { do { let n = N(two: 1); print(n.a) }; do { let q = N(five: 1); print(q.a) }; do { let q = N(six: 1); print(q.a) }; do { let q = N(six: 2); print(q.a) }
    do { let q = N(seven: 1); print(q.a, q.b) }; do { let q = N(seven: 2); print(q.a) }; do { let q = N(eight: 2); print(q.a) } }
f()
struct Plain: ~Copyable {
    var a: Int
    var b: String
    init(_ a: Int) { self.a = a; self.b = "b" }
    init(two a: Int) { self.a = a; self.b = "x"; self = Plain(a + 1) }
}
print(Plain(two: 1).a)
// The default values are set once, by the initializer called.
func note(_ s: String) -> Int { print(s); return 1 }
struct S {
    var a = note("a")
    var b: Int
    init(b: Int) { self.b = b }
    init() { print("start"); self.init(b: 2); print("end", a) }
}
struct M: ~Copyable {
    var a = note("na")
    var b: Int
    init(b: Int) { self.b = b }
    init(_ x: Int) {
        print("start")
        if x > 0 { self.init(b: 2) } else { self.init(b: 3) }
        print("end", b)
    }
    deinit { print("bye", b) }
}
func g() { _ = S(); let m = M(1); print(m.b) }
g()
