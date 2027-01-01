// Array literals where an optional set is expected.
var a: Set<String>? = ["x"]; print(a!)
a = ["y"]; print(a!)
struct S { var tags: Set<String>?; var n: [Double]? }
var s = S(tags: ["q"]); s.tags = ["x"]; print(s.tags!)
s.n = [1, 2]; print(s.n!)
func f(_ s: Set<Int>?) { print(s?.count ?? -1) }
f([1, 2]); f(nil)
func g() -> Set<Int>? { return [1] }
print(g()!, (["z"] as Set<String>?)!)
class C { var t: Set<Int>? { didSet { print("set", t!) } } }
let c = C(); c.t = [5]; let c2: C? = c; c2?.t = [6]
var d: [String: Set<Int>] = [:]; d["a"] = [1]; print(d)
