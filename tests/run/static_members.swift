// Members of protocol extensions, of protocols that inherit from others,
// and initializers: see static_choice.swift.
protocol Shape { var sides: Int { get } }
extension Shape {
    func label() -> String { "shape \(sides)" }
    func label(_ n: Int) -> String { "shape \(n)" }
    func same() -> Self { self }
    var size: Int { get { 1 } nonmutating set { print("set shape", newValue) } }
}
protocol Fine: Shape {}
extension Fine { func label() -> String { "fine" } }
struct Square: Fine {
    var sides: Int { 4 }
    func label() -> String { "square" }
    func label(_ n: Int) -> String { "square \(n)" }
    func same() -> Self { print("own same"); return self }
    var size: Int { get { 2 } nonmutating set { print("set square", newValue) } }
}
let s = Square()
let e: any Shape = s
let f: any Fine = s

print(e.label(), e.size, f.label(), f.label(3), f.size, s.label())
let xs: [any Shape] = [s, s]
print(xs.map { $0.label() })
print(e.same().sides)
let o: (any Shape)? = s
print(o?.label() ?? "", o!.size)
protocol P1 { func req() -> String }
extension P1 {
    func req() -> String { "ext req" }
    func hi() -> String { "ext hi" }
    var p: String { "ext p" }
    static func st() -> String { "ext st" }
    func inner() -> String { req() + "," + hi() + "," + self.p }
}
struct B: P1 {
    func req() -> String { "B req" }
    func hi() -> String { "B hi" }
    var p: String { "B p" }
    static func st() -> String { "B st" }
}
func a<T: P1>(_ t: T) -> String { t.req() + "," + t.hi() + "," + t.p + "," + T.st() }
protocol P2: P1 {}
extension P2 { func hi() -> String { "P2 hi" } }
struct C: P2 {}
func b<T: P1>(_ t: T) -> String { t.hi() }
func c<T: P2>(_ t: T) -> String { t.hi() + " " + b(t) }
print(a(B()))
print(B().inner())
print(C().hi(), b(C()), c(C()), C().inner())
struct W {
    let s: String
    init<T>(_ t: T) { s = "any" }
    init(_ t: Int) { s = "int" }
}
func w<T>(_ t: T) -> String { W(t).s }
print(w(1), W(1).s)
