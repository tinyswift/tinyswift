// expect-error: 13:12: return type 'C' does not conform to protocol 'P'
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
struct C {}
func g() -> some P {
    return C()
}
