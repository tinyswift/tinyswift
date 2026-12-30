// Enums with raw values in generic types.
struct G<T> {
    enum K: String, CaseIterable { case a, b = "z" }
    enum N: Int { case one = 1, two }
    var x: T
    func f() -> K { return .b }
    func g(_ s: String) -> K? { K(rawValue: s) }
}
let g = G(x: 1)
print(g.f(), g.f().rawValue, g.g("z") == .b, g.g("q") == nil)
print(G<Int>.K.b, G<Int>.N(rawValue: 2)!, G<Int>.K.allCases.count)
print(g.f() == G<Int>.K.a, G<String>.N.two.rawValue)
enum A: CaseIterable { case x, y(Int)
    static var allCases: [A] { [.x, .y(2)] } }
print(A.allCases.count)
