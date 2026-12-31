// `Int?.none` and `Optional<Int>.some(1)`.
struct P { var x = 1 }
let a = Int?.none, b = Optional<Int>.some(3), c = P?.some(P(x: 2)), d = Optional<[Int]>.none
print(a as Any, b as Any, c!.x, d == nil)
func f(_ x: String?) -> Int { x?.count ?? -1 }
print(f(String?.none), f(.some("abc")), Int?.some(4)! + 1)
