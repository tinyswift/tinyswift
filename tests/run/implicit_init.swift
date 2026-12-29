// `.init(x)` and `.random()` of the type that is expected, `@unknown default`,
// and an `if` expression that `as` gives a type.
struct S { var a = 1; init() {}; init(_ x: Int) { a = x } }
struct Box<T> { var v: T; init(_ v: T) { self.v = v } }
enum E: Int { case a = 1, b }
let b: S = .init(3)
let c: S = .init()
let bx: Box<Int> = .init(9)
print(b.a, c.a, bx.v)
func f(_ s: S) -> Int { s.a }
print(f(.init(4)))
let x: Int = .init(5.5)
let d: Double = .init(3), s: String = .init(12), u: UInt8 = .init(7)
print(x, d, s, u)
func g(_ n: E) -> String {
    switch n {
    case .a: return "one"
        @unknown default: return "other"
    }
}
func h(_ e: E) -> Int {
    switch e {
    case .a: return 1
        @unknown case _:
        return 2
    }
}
print(g(.a), g(.b), h(.a), h(.b))
let t = if .random() { 1 } else { 1 } as Double
print(t)
let n: Int = .random(in: 3...3)
print(n)
func k(_ q: Int) -> Int {
    return
    if q > 1 { 5 } else { 6 }
}
print(k(1), k(2))
class C { let n: Int; init(n: Int) { self.n = n } }
let cs: [C] = [.init(n: 1), .init(n: 2)]
print(cs[1].n)
let en: E? = .init(rawValue: 2)
print(en == .b)
