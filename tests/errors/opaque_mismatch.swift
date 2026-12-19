// expect-error: 15:12: function declares an opaque return type, but the return statements in its body do not have matching underlying types
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
func g(_ x: Bool) -> some P {
    if x {
        return A()
    }
    return B()
}
