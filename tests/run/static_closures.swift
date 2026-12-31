// Calls of closures in static properties, and of values that can be called.
struct Adder { var n: Int; func callAsFunction(_ x: Int) -> Int { x + n } }
struct S {
    static var f: () -> Int { { 5 } }
    static var g: (Int) -> Int = { $0 + 1 }
    static let add = Adder(n: 10)
    static func all() -> Int { f() + g(1) + Self.g(2) + add(1) }
}
class B { static let h: (String) -> String = { $0 + "!" }; class var k: () -> String { { "k" } } }
class D: B {}
enum E { case a; static let make: () -> E = { .a } }
struct G<T> { static var id: (T) -> T { { $0 } } }
S.g = { $0 * 2 }
print(S.g(4), S.f(), S.add(5), S.all())
print(B.h("x"), D.k(), E.make(), G<Int>.id(3))
let e: E = .make()
print(e)
