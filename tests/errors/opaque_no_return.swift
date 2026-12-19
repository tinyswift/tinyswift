// expect-error: 11:13: function declares an opaque return type, but has no return statements in its body from which to infer an underlying type
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
func g() -> some P {
    fatalError("no")
}
