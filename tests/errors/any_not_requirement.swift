// expect-error: 10:9: value of type 'any P' has no member 'g'
protocol P {
    func f() -> Int
}
struct A: P {
    func f() -> Int { 1 }
    func g() -> Int { 2 }
}
let x: any P = A()
print(x.g())
