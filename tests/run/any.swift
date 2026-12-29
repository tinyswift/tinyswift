// `Any`: what it holds, how it prints and how it is cast.
struct P: Equatable { var x: Int; var s = "s" }
enum E { case a, b(Int) }
class C { var n = 1; deinit { print("bye C") } }
final class D: C { override init() { super.init(); n = 2 } }
protocol Named { var name: String { get } }
extension Int: Named { var name: String { "int \(self)" } }
struct Q: Named { var name = "q" }
var a: Any = 1
print(a)
a = "text"
print(a, "\(a)")
a = P(x: 3)
if let p = a as? P { print("P", p.x) }
print(a is Int, a is P, (a as? String) ?? "none")
let all: [Any] = [1, "two", 3.5, true, P(x: 1), E.b(2), [1, 2], ["k": 1], E.a]
print(all)
func show(_ x: Any) -> String { return "<\(x)>" }
print(show(4), show("s"), show(P(x: 9)))
func opt(_ x: Any?) { if let x { print("some", x) } else { print("none") } }
opt(nil); opt(3)
let d: [String: Any] = ["b": 2]
print(d, d["b"] as? Int ?? 0, d["z"] == nil)
do {
    let c: Any = D()
    if let c = c as? C { print("C", c.n) }
    print(c is D, c as? P == nil)
}
let n: any Named = 7
let m: Any = n
print(m, m as? Int ?? 0)
let q: any Named = Q()
print(q as Any)
func many(_ xs: Any...) { for x in xs { print(x, terminator: " ") }; print() }
many(1, "a", 2.5)
func gen<T>(_ t: T) -> Any { return t }
print(gen(5) as! Int + 1, gen([1]))
var arr = [Any]()
arr.append(1); arr.append("x"); arr[0] = 2.5
print(arr, arr.count)
struct Err: Error {}
do { throw Err() } catch { let z: Any = error; print(z is Err, z) }
let t = true ? a : 1 as Any
print(t)
struct Holder { var v: Any; var o: Any? }
print(Holder(v: 1, o: "x"))
