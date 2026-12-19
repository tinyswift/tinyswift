// expect-error: 10:16: cannot convert value of type 'B' to specified type 'any P'
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
    func g() -> Int { 2 }
}
struct B {}
let x: any P = B()
