// `any P.Type` values as others, as optionals and in casts.
protocol P {}
protocol Q: P { static func f() }
protocol R { init?(_ s: String) }
struct A: Q, R { static func f() { print("A.f") }; init?(_ s: String) { if s.isEmpty { return nil } } }
let q: any Q.Type = A.self
let p: any P.Type = q
q.f()
print(p, p == q)
let r: any (Q & R).Type = A.self
print(r.init("") == nil, r.init("x")!, r)
r.f()
let r2: R.Type = r
print(r2)
var opt: (any P.Type)? = nil
print(opt == nil)
opt = A.self
print(opt!, opt == A.self)
print((any Q).self == Q.self, Any.self)
let k: any Error.Type
struct E: Error {}
k = E.self
print(k)
switch p { case is A.Type: print("A"); default: print("other") }
if let q2 = p as? any Q.Type { q2.f() }
protocol Box<Item> { associatedtype Item; static var name: String { get } }
struct Cell<T>: Box { typealias Item = T; static var name: String { return "cell" } }
let boxed: any Box<Int>.Type = Cell<Int>.self
print(boxed.name, boxed)
let b: any Box = Cell<String>()
print(type(of: b))
func show(_ x: Any) { print(type(of: x), terminator: "; ") }
show(1); show("a"); show([1]); show([1: "a"]); show((1, true)); show(Cell<Bool>()); show(2.5); show(Optional(3) as Any); show(Character("c"))
print()
func check(_ x: Any) -> String {
    let t = type(of: x)
    if t == Int.self { return "int" }
    if t == String.self || t == Character.self { return "text" }
    return "other \(t)"
}
print(check(1), check("s"), check(true))
