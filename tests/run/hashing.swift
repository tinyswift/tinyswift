struct Point: Hashable {
    var x: Int
    var y: Int
    var note: String
    static func == (a: Point, b: Point) -> Bool { a.x == b.x && a.y == b.y }
    func hash(into hasher: inout Hasher) {
        hasher.combine(x)
        hasher.combine(y)
    }
}
enum Shape: Hashable {
    case dot
    case circle(Int)
    case box(w: Double, h: Double)
    case named(String, Point)
    case maybe(Int?)
}
final class Node: Hashable {
    let name: String
    init(_ name: String) { self.name = name }
    static func == (a: Node, b: Node) -> Bool { a.name == b.name }
    func hash(into h: inout Hasher) { h.combine(name) }
}
class Base: Hashable {
    let id: Int
    init(id: Int) { self.id = id }
    static func == (a: Base, b: Base) -> Bool { a.id == b.id }
    func hash(into hasher: inout Hasher) { hasher.combine(id) }
}
class Derived: Base {
    let extra: Int
    init(id: Int, extra: Int) {
        self.extra = extra
        super.init(id: id)
    }
    override func hash(into hasher: inout Hasher) {
        super.hash(into: &hasher)
        hasher.combine(extra * 0)
    }
}
struct Holder: Hashable {
    let p: Point
    let s: Shape
    let n: Node
}
struct Tagged<T: Hashable>: Hashable {
    let tag: T
    let more: [T]
}
var seen: [Point: String] = [:]
seen[Point(x: 1, y: 2, note: "a")] = "first"
seen[Point(x: 1, y: 2, note: "b")] = "second"
print(seen.count, seen[Point(x: 1, y: 2, note: "c")]!)
let shapes: Set<Shape> = [
        .dot, .circle(1), .circle(1), .circle(2), .box(w: 1, h: 2), .box(w: 1, h: 2),
        .named("n", Point(x: 0, y: 0, note: "")), .maybe(nil), .maybe(3),
]
print(shapes.count, shapes.contains(.circle(2)), shapes.contains(.circle(3)))
print(shapes.contains(.named("n", Point(x: 0, y: 0, note: "other"))))
print(shapes.contains(.maybe(3)), shapes.contains(.maybe(4)))
var nodes: [Node: Int] = [Node("a"): 1]
nodes[Node("a"), default: 0] += 5
nodes[Node("b"), default: 0] += 1
print(nodes[Node("a")]!, nodes.count)
var bases: Set<Base> = [Base(id: 1), Base(id: 1), Derived(id: 2, extra: 9)]
print(bases.count)
bases.insert(Base(id: 3))
bases.remove(Base(id: 1))
print(bases.count, bases.contains(Base(id: 3)), bases.contains(Base(id: 1)))
func holder(_ i: Int) -> Holder { Holder(p: Point(x: i, y: i, note: "\(i)"), s: .circle(i), n: Node("n\(i % 3)")) }
var hs: Set<Holder> = []
for i in 0..<100 {
    hs.insert(holder(i % 10))
}
print(hs.count, hs.contains(holder(4)), hs.contains(holder(11)))
let opt: Set<Int?> = [1, nil, 1, 2, nil]
print(opt.count, opt.contains(nil), opt.contains(3))
var grid: [[Int]: String] = [[1, 2]: "a", []: "b"]
grid[[1, 2]] = "c"
print(grid.count, grid[[1, 2]]!, grid[[2, 1]] == nil, grid[[]]!)
let ts: Set<Tagged<String>> = [Tagged(tag: "a", more: ["x"]), Tagged(tag: "a", more: ["x"]), Tagged(tag: "a", more: [])]
print(ts.count)
let fl: [Double: Int] = [1.5: 1, 0.0: 2]
print(fl[1.5]!, fl[-0.0]!)
func same<H: Hashable>(_ a: H, _ b: H) -> Bool {
    var x = Hasher(), y = Hasher()
    x.combine(a)
    b.hash(into: &y)
    return x.finalize() == y.finalize() && a.hashValue == b.hashValue
}
print(same(3, 3), same("a", "a"), same([1, 2], [1, 2]), same(Shape.dot, .dot))
print(same(Point(x: 1, y: 1, note: "q"), Point(x: 1, y: 1, note: "r")))
print(same(["a": 1, "b": 2], ["b": 2, "a": 1]))
print(same(3, 4), same("a", "b"), Point(x: 1, y: 1, note: "").hashValue == Point(x: 1, y: 1, note: "z").hashValue)
