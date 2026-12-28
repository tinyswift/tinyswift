// expect-error: 5:23: variable 'self.a' used before being initialized
struct S {
    var a: Int
    init(_ early: Bool) {
        defer { print(a) }
        if early { fatalError() }
        do { if a == 1 { return } }
        a = 2
    }
}
print(S(false).a)
