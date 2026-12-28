// Extensions of protocols with constraints on `Self` and associated types.
protocol Container {
    associatedtype Item
    var items: [Item] { get }
    func label() -> String
}
extension Container {
    func label() -> String { "things" }
    var size: Int { items.count }
}
extension Container where Item: Comparable {
    func biggest() -> Item? { items.max() }
    func label() -> String { "comparable things" }
}
extension Container where Item == String {
    func text() -> String { items.joined(separator: ",") }
}
protocol Named { var name: String { get } }
extension Container where Self: Named {
    func title() -> String { "\(name): \(size)" }
}
struct Ints: Container { var items: [Int] }
struct Words: Container, Named { var items: [String]; var name: String { "words" } }
struct Blob { var x: Int }
struct Blobs: Container { var items: [Blob] }
struct Bag<T>: Container { var items: [T] }
print(Ints(items: [1, 5, 2]).biggest() ?? 0, Ints(items: []).label())
let w = Words(items: ["b", "a"])
print(w.text(), w.title(), w.biggest() ?? "", w.label())
print(Blobs(items: [Blob(x: 1)]).size, Blobs(items: []).label())
print(Ints(items: [2]).biggest() ?? 0, Bag(items: [Blob(x: 1)]).label(), "q")
func f<C: Container>(_ c: C) -> String { c.label() }
print(f(w), f(Blobs(items: [])))
extension Array: Named where Element: Named { var name: String { var o = ""; for x in self { o += x.name }; return "[" + o + "]" } }
func nm<T: Named>(_ x: T) -> String { x.name }
print(nm([w, w]), [w].name)
let a: any Named = [w]
print(a.name)
print(nm([[w], [w, w]]))
struct A: Named { var name: String { "A" }; var b: Box<A>? { nil } }
struct Box<T: Named> { var t: T }
struct B { var b: Box<A> }
print(B(b: Box(t: A())).b.t.name)
protocol Base { func n() -> String; func m() -> String }
protocol Based: Base { associatedtype T; var t: T { get } }
extension Base { func n() -> String { "A" }; func m() -> String { "mA" } }
extension Based where T: Comparable { func n() -> String { "B cmp" } }
extension Based where T == Int { func m() -> String { "B int" } }
struct X: Based { var t: Int }
struct Y: Based { var t: Bool }
struct Z: Based { var t: String; func n() -> String { "Z" } }
func both<V: Base>(_ v: V) -> String { v.n() + " " + v.m() }
print(both(X(t: 1)), both(Y(t: true)), both(Z(t: "")))
let all: [any Base] = [X(t: 1), Y(t: false), Z(t: "q")]
for a in all { print(a.n(), a.m()) }
struct G<T>: Base { var t: T }
extension G where T: Comparable { func only() -> T { t } }
print(both(G(t: 1)), G(t: 2).only())
protocol C { associatedtype Item; var items: [Item] { get }; mutating func add(_ x: Item) }
extension C where Item: Equatable {
    mutating func addNew(_ x: Item) { if !items.contains(x) { add(x) } }
    func index(of x: Item) -> Int? { for i in 0..<items.count where items[i] == x { return i }; return nil }
}
struct Q<Item>: C { var items: [Item] = []; mutating func add(_ x: Item) { items.append(x) } }
var q = Q<String>()
q.addNew("a"); q.addNew("b"); q.addNew("a")
print(q.items, q.index(of: "b") ?? -1, q.index(of: "z") ?? -1)
