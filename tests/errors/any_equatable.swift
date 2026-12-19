// expect-error: 9:12: 'any Equatable' is not supported yet
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
    func g() -> Int { 2 }
}
let x: any Equatable = 1
