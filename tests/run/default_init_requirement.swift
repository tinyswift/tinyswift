// A struct whose properties all have values has the `init()` that a protocol requires.
protocol P { init() }
struct A: P { var x = 1; var y: [Int] = [] }
struct B: P { let z = 2 }
func make<T: P>(_ t: T.Type) -> T { return T() }
print(make(A.self), make(B.self))
