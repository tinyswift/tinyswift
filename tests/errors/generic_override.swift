class A { func f<T>(_ x: T) { print("A", x) } }
// expect-error: 3:28: overriding generic methods is not supported yet
class B: A { override func f<T>(_ x: T) { print("B", x) } }
let a: A = B()
a.f(1)
