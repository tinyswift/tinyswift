class A { var n: String { "A" } }
class B: A { override var n: String { "B" } }
protocol P { var n: String { get } }
extension A: P {}
func b() -> B { B() }
func take(_ f: () -> A) -> String { f().n }
let f: () -> A = b
print(f().n, take(b))
let g: () -> B = { B() }
let h: () -> Any = g
print(h() is B)
let k: () -> any P = g
print(k().n)
let o: () -> A? = g
print(o()!.n)
func upper(_ a: A) -> String { a.n + "!" }
let u: (B) -> String = upper
print(u(B()))
let v: (Int) -> Any = { (x: Int) -> Int in x + 1 }
print(v(2))
var table: [String: () -> Any] = [:]
table["b"] = g
table["i"] = { 3 }
print(table["b"]!() is A, table["i"]!())
let thr: () throws -> Any = g
print(try thr() is B)
let fs: [() -> Any] = [g, b]
print(fs.count)
let nothing: () -> Void = {}
let a: () -> Any = nothing
print(a())
// The closure keeps what it is made of.
func counter() -> () -> Int {
    var n = 0
    return { n += 1; return n }
}
let count: () -> Any = counter()
print(count(), count())
func twice(_ f: () -> A?) -> String { f()!.n + f()!.n }
func pass(_ f: () -> B) -> String { twice(f) }
print(pass { B() })
func fetch() async throws -> B { B() }
let fetched: () async throws -> A = fetch
print(try await fetched().n)
