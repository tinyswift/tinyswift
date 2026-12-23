// expect-error: 5:17: 'x' must be bound in every pattern
enum E { case a(Int), b(Int) }
let e = E.a(1)
switch e {
case .a(let x), .b(let y):
    print(y)
}
