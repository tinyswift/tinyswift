// Several initializers with the same labels, chosen by the types of their parameters.
struct Z {
    var text: String
    init(_ x: Int) { text = "Int \(x)" }
    init(_ x: Double) { text = "Double \(x)" }
    init(_ x: String) { self.init(x.count); text += " from String" }
    init(b: Int) { text = "b" }
    init(c: Bool) { text = "Bool" }
    init?(d: Int) { if d < 0 { return nil }; text = "d Int" }
    init?(d: String) { guard let n = Int(d) else { return nil }; text = "d \(n)" }
}
print(Z(1).text, Z(1.5).text, Z("abc").text, Z(b: 2).text)
let f: Float = 2
print(Z(Double(f)).text)
print(Z(d: 3)!.text, Z(d: "x")?.text ?? "nil", Z(d: "5")!.text)
class C {
    let n: Int
    init(_ n: Int) { self.n = n }
    init(_ s: String) { n = s.count }
    convenience init(_ b: Bool) { self.init(b ? "yes" : "") }
}
class D: C {
    let k: Double
    init(k: Double) { self.k = k; super.init(k > 1 ? 1 : 0) }
    init(s: String) { k = 0; super.init(s) }
}
print(C(3).n, C("four").n, C(true).n, D(k: 2).n, D(s: "abc").n)
enum E { case a, b
    init(_ n: Int) { self = n == 0 ? .a : .b }
    init(_ s: String) { self = s == "a" ? .a : .b } }
print(E(0), E("x"))
struct G<T> { var v: [T]
    init(_ x: T) { v = [x] }
    init(_ x: [T]) { v = x } }
print(G(1).v, G<Int>([1, 2]).v, G<String>("a").v)
print([1, 2].map(C.init).map { $0.n })
struct N: ~Copyable { let n: Int
    init(_ n: Int) { self.n = n }
    init(_ s: String) { n = s.count } }
print(N(4).n, N("ab").n)
extension Z { init(_ xs: [Int]) { self.init(xs.count) } }
print(Z([1, 2, 3]).text)
