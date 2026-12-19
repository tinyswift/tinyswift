// expect-error: 12:7: global function 'g' requires that 'Int' conform to 'P'
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
func g(_ v: some P) -> Int { v.f() }
print(g(3))
