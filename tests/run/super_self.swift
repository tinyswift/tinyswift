// `super` in classes whose members depend on `Self`, and overrides that
// return a subclass.
class Stack<T> {
    var items: [T] = []
    required init() {}
    class var label: String { "stack" }
    func push(_ x: T) -> Self { items.append(x); return self }
    func with(_ xs: [T]) -> Self { let s = Self(); s.items = xs; return s }
    func shown() -> String { "\(Self.label) \(items)" }
    subscript(i: Int) -> T { get { items[i] } set { items[i] = newValue } }
    var first: T? { get { print("get", Self.label); return items.first } set { print("set", Self.label); if let v = newValue { items.insert(v, at: 0) } } }
}
class Ints: Stack<Int> {
    override class var label: String { "ints" }
    override func shown() -> String { let f = { super.shown() }; return "<" + f() + ">" }
    override func with(_ xs: [Int]) -> Self { super.with(xs + [0]).push(9) }
    override var first: Int? { get { super.first } set { super.first = newValue; super.first = super.first } }
}
class Few: Ints { override class var label: String { "few" }; override func shown() -> String { super.shown() + "!" } }
for s in [Stack<Int>(), Ints(), Few()] {
    print(s.push(1).push(2).shown(), s.with([5]).shown(), s is Few)
    s.first = 7; print(s.first ?? 0, s.items)
}
class Node {
    required init() {}
    func copy() -> Self { print("Node.copy"); return Self() }
    func make() -> Node { Node() }
    var peer: Node { Node() }
    func name() -> String { "Node" }
}
class Leaf: Node {
    override func copy() -> Self { print("Leaf.copy"); return super.copy() }
    override func make() -> Leaf { Leaf() }
    override var peer: Leaf { Leaf() }
    override func name() -> String { "Leaf" }
    func only() -> String { "only " + name() }
}
class Bud: Leaf {
    override func name() -> String { "Bud" }
    override func make() -> Bud { print(super.make().only()); return Bud() }
}
let nodes: [Node] = [Node(), Leaf(), Bud()]
for a in nodes { print(a.copy().name(), a.make().name(), a.peer.name()) }
print(Bud().copy().only(), Bud().make().only(), Bud().peer.only())
class K { var n: String { Self.kind }; class var kind: String { "a" }; class func p() -> String { kind } }
class L: K { override class var kind: String { "b" } }
class M: L { override class var kind: String { "c" }; override class func p() -> String { super.p() + "!" } }
print(L().n, M().n, M.p(), L.p())
