// Functions that differ only in their results.
func f() -> Int { return 7 }
func f() -> String { return "seven" }
func want(_ s: String) -> Int { return s.count }
print(want(f()), want(f()) + f())
let xs: [Int] = [f(), f()]
print(xs)
func ret() -> String { return f() }
print(ret())
let c: () -> Int = f
print(c())
var o: Int? = f()
o = f()
print(o ?? 0)
if f() == 7 { print("eq") }
let x: Bool = true ? f() == "seven" : false
print(x)
protocol P { func g() -> Int }
struct S: P { func g() -> String { return "g" }; func g() -> Int { return 1 } }
func u<T: P>(_ t: T) -> Int { return t.g() }
print(u(S()))
let t: String = S().g()
print(t)
