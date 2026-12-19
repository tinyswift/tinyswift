// expect-error: 11:7: cast from 'any P' to unrelated type 'B' always fails
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
    func g() -> Int { 2 }
}
struct B {}
let x: any P = A()
print(x is B)
