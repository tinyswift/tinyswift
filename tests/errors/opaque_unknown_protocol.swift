// expect-error: 11:18: cannot find type 'Q' in scope
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
func g() -> some Q {
    return A()
}
