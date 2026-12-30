// Casts of one `any P` to another, and optionals as an `any P`.
protocol P { var a: Int { get } }
protocol Q { var b: String { get } }
struct X: P, Q { let a = 1; let b = "x" }
struct Y: P { let a = 2 }
class Z: P, Q { let a = 3; var b: String { "z" } }
let ps: [any P] = [X(), Y(), Z()]
for p in ps {
    if let q = p as? any Q { print(q.b) } else { print("no", p is Q) }
    if p is any Q { print((p as! any Q).b) }
}
let xs: [Any] = [1, "s", X(), Y(), [1, 2]]
for x in xs { if let p = x as? P { print("P", p.a) } else if let n = x as? Int { print(n) } else { print("other", x) } }
let o: Int? = 5
let m: Int? = nil
print([o as Any, m as Any, 3])
let y: X? = X()
let z: (any P)? = y
print(z?.a ?? 0)
func f(_ p: (any P)?) { print(p?.a ?? -1) }
f(y); f(nil); f(Y())
