// expect-error: 11:17: return type 'B' does not conform to protocol 'P'
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B {
    func f() -> Int { 2 }
}
let x: some P = B()
