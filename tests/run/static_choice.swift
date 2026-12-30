// Generic code settles once what its names refer to, by what the
// constraints promise: an instance does not take an overload or a member
// that only its own type has. The same for the members of `any P` values.
protocol Shape { var sides: Int { get } }
extension Shape {
    func label() -> String { "shape \(sides)" }
    var size: Int { get { 1 } nonmutating set { print("set shape", newValue) } }
    static func kind() -> String { "a shape" }
}
struct Square: Shape {
    var sides: Int { 4 }
    func label() -> String { "square" }
    var size: Int { get { 2 } nonmutating set { print("set square", newValue) } }
    static func kind() -> String { "a square" }
}
struct Box<T> {
    let t: T
    func pick(_ x: T) -> String { "own" }
    func pick(_ x: [T]) -> String { "list" }
    func go() -> String { pick(t) + pick([t]) }
}
extension Box where T: Shape {
    func describe() -> String { t.label() + " " + T.kind() }
    func each() -> [String] { [t, t].map { $0.label() } }
}
extension Box { func what() -> String { "box" } }
func what<T>(_ b: Box<T>) -> String { b.what() }
func use<S: Shape>(_ s: S) -> String {
    s.size = s.size + 1
    let f = { s.label() }
    let g: (S) -> String = named
    return f() + " " + g(s) + " \(s.size)"
}
func named<S: Shape>(_ s: S) -> String { "shape" }
func named(_ s: Square) -> String { "square" }
func named<T>(_ s: T) -> String { "any" }
func all<S: Shape>(_ xs: [S]) -> [String] { xs.map(named) + xs.map { named($0) } }
func deep<T>(_ x: T) -> String { inner(x) }
func inner<T>(_ x: T) -> String { named(x) }
func pair<A: Shape, B>(_ a: A, _ b: B) -> String { both(a, b) }
func both<A, B>(_ a: A, _ b: B) -> String { "any any" }
func both<A: Shape, B: Shape>(_ a: A, _ b: B) -> String { "shape shape" }
func both<A: Shape, B>(_ a: A, _ b: B) -> String { "shape any" }
let s = Square()
print(s.label(), s.size, Square.kind(), named(s))
print(use(s))
print(Box(t: 1).go(), Box(t: "a").go())
print(Box(t: s).describe(), Box(t: s).each())
print(what(Box(t: 1)))
print(all([s]), deep(s), deep(1), pair(s, s), both(s, s))
let e: any Shape = s
print(e.label(), e.size)
extension Array { func tell() -> String { isEmpty ? "none" : named(self[0]) } }
print([s].tell())
class Animal { func noise() -> String { "..." } }
class Dog: Animal { override func noise() -> String { "woof" } }
func hear<A: Animal>(_ a: A) -> String { a.noise() + " " + tellA(a) }
func tellA(_ a: Animal) -> String { "animal" }
func tellA(_ a: Dog) -> String { "dog" }
print(hear(Dog()), tellA(Dog()))
