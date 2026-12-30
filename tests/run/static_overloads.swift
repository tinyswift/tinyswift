// Overloads in generic code: see static_choice.swift.
protocol P1 {}
protocol P2: P1 {}
struct B: P2 {}
func f0<T: P1>(_ t: T) -> String { "P1" }
func f0<T: P2>(_ t: T) -> String { "P2" }
func f0<T>(_ t: T) -> String { "any" }
func a<T: P1>(_ t: T) -> String { f0(t) }
func b<T>(_ t: T) -> String { f0(t) }
func c<T: P2>(_ t: T) -> String { f0(t) }
func k(_ i: Int) -> String { "Int" }
func k<T>(_ i: T) -> String { "T" }
func d<T>(_ t: T) -> String { k(t) }
struct S<T> { let t: T; func x() -> String { f0(t) + k(t) } }
extension P1 { func both() -> String { f0(self) } }
print(a(B()), b(B()), c(B()), d(1), S(t: B()).x(), S(t: 1).x(), B().both())
