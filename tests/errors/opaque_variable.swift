// expect-error: 11:8: 'some' types are only supported for function parameters and results
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
}
struct B: P {
    func f() -> Int { 2 }
}
let x: some P = A()
