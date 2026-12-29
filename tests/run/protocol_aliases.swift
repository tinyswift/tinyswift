protocol P { func p() -> Int }
extension P { func p() -> Int { 3 } }
typealias PA = P
typealias PB = PA
class Base { var n = 1 }
typealias BA = Base
class C: PA {}
class D: BA, PB { override init() { super.init(); n = 5 } }
struct S: PB {}
enum E: PA { case a }
func f<T: PB>(_ t: T) -> Int { t.p() }
print(C().p(), D().p() + D().n, S().p(), E.a.p(), f(S()))
let x: PA = S()
print(x.p())
