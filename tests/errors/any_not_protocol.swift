// expect-error: 9:12: 'any' requires a protocol, but 'A' is not one
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
    func g() -> Int { 2 }
}
let x: any A = A()
