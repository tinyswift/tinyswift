// Functions with one name, some with default values, of which a call with
// fewer arguments is of the one that takes them.
struct A { static func f(_ x: Int) -> String { "int" }
    static func f<T>(_ x: T, width: Int = 4) -> String { "gen" }
    static func g(_ x: Int) -> String { "int" }
    static func g(_ x: Bool, width: Int = 4) -> String { "bool" }
    func h(_ x: Int) -> String { "int" }
    func h<T>(_ x: T, width: Int = 4) -> String { "gen" } }
print(A.g(true), A.g(1))
print(A.f(1))
print(A().h(1), A().h(true))
print(A.f(true))
func top(_ x: Int) -> String { "int" }
func top(_ x: String, twice: Bool = false) -> String { twice ? x + x : x }
func top<T>(_ x: [T], first: Bool = true) -> String { "\(x.count)" }
print(top(1), top("a"), top("a", twice: true), top([1, 2]))
struct Size {
    var w = 0, h = 0
    init(_ w: Int) { self.w = w }
    init(_ text: String, h: Int = 7) { w = text.count; self.h = h }
}
print(Size(3), Size("ab"), Size("ab", h: 1))
