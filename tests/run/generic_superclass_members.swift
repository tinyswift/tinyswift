// What classes get from generic superclasses: nested types, aliases,
// initializers, extensions and conformances.
protocol Shape { associatedtype Unit; var unit: Unit { get }; func name() -> String }
extension Shape { func full() -> String { "<\(name())>" } }
class Box<T>: Shape {
    typealias Pair = (T, T)
    typealias Unit = T
    struct Node { var item: T; var next: [T] = [] }
    enum State { case empty, full(T) }
    var unit: T
    var node: Node
    var state = State.empty
    required init(_ t: T) { unit = t; node = Node(item: t) }
    convenience init(twice p: Pair) { self.init(p.0); node.next = [p.1] }
    init?(maybe t: T?) { guard let t else { return nil }; unit = t; node = Node(item: t) }
    func name() -> String { "Box" }
    func fill() { state = .full(unit) }
    deinit { print("deinit Box", unit) }
    static func make(_ t: T) -> Self { Self(t) }
    subscript(i: Int) -> T { i == 0 ? unit : node.next[i - 1] }
}
extension Box where T: Comparable { func most() -> T { max(unit, node.item) } }
extension Box { func pair() -> Pair { (unit, node.item) } }
class IBox: Box<Int> {
    override func name() -> String { "IBox" }
    override func fill() { super.fill(); print("filled") }
    deinit { print("deinit IBox") }
}
class KBox<K: Hashable, V>: Box<[K: V]> {
    func look(_ k: K) -> V? { unit[k] }
    override func name() -> String { "KBox\(unit.count)" }
}
class SBox<V>: KBox<String, V> { var hits = 0; override func look(_ k: String) -> V? { hits += 1; return super.look(k) } }
func test() {
    let b = IBox(twice: (3, 4))
    b.fill()
    if case .full(let x) = b.state { print("full", x) }
    print(b.full(), b.pair(), b.most(), b[0], b[1], b.unit)
    let c = IBox.make(9); print(c.name(), c is IBox)
    let n: Box<Int>.Node = b.node; print(n.item, n.next)
    if let d = IBox(maybe: nil) { print("no", d.unit) } else { print("nil") }
    let s = SBox(["a": 1.5]); print(s.look("a") ?? 0, s.look("b") ?? 0, s.hits, s.full())
    let k: KBox<String, Double> = s; print(k.look("a")!, s.hits)
    let t = SBox<Int>(twice: (["x": 1], ["y": 2])); print(t[1]["y"]!, t.name())
}
test()
typealias Strings = Box<String>
class Alias: Strings { override func name() -> String { "Alias " + unit } }
func describe<S: Shape>(_ s: S) -> String { s.full() + " \(s.unit)" }
let alias = Alias("q")
let counts = SBox(["z": 1])
print(describe(alias), describe(counts))
protocol Named { func name() -> String }
extension Box: Named {}
let anys: [any Named] = [Alias("w"), IBox(1)]
for a in anys { print(a.name()) }
protocol Zero { init(); static var tag: String { get }; func go() -> String }
struct Zed: Zero { static var tag: String { "zz" }; func go() -> String { "go" } }
class Root<T: Zero> {
    var v: T
    init() { v = T() }
    init(v: T) { self.v = v }
    func again() -> Root { Root(v: T()) }
    func fresh() -> Root<T> { Root<T>(v: v) }
    func tag() -> String { T.tag + v.go() + "\(T.self)" }
    func size() -> [T] { let all: [T] = [T(), v]; return all }
    static func one() -> Root { Root() }
}
class Derived: Root<Zed> { override func tag() -> String { "Derived" + super.tag() } }
class N<T: Numeric>: Holder<T> { func s(_ x: T) -> T { x + v! } }
class Holder<T> { var v: T? = nil; var w = [T](); func add(_ x: T) { v = x; w.append(x); w += [x] } }
let d = Derived()
print(d.again().tag(), d.fresh().tag(), d.tag(), d.size().count, Derived.one().tag())
let n = N<Double>(); n.add(2); print(n.s(1.5), n.w)
