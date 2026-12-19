// expect-error: 12:17: opaque result types on local functions are not supported yet
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
func outer() {
    func g() -> some P { A() }
    print(g().f())
}
