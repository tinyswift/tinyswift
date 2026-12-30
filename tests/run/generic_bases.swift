// Generic types named without their type arguments, which their members' arguments or the context give.
enum Tree<T> {
    case leaf, node(T, [Tree<T>])
    static func single(_ x: T) -> Tree<T> { Tree.node(x, []) }
    init(all xs: [T]) { self = .node(xs[0], xs.dropFirst().map { Tree.single($0) }) }
    var count: Int { switch self { case .leaf: return 0; case .node(_, let c): return 1 + c.reduce(0) { $0 + $1.count } } }
}
struct Pair<A, B> {
    var a: A, b: B
    static func of(_ a: A, _ b: B, times: Int = 1) -> Pair<A, B> { Pair(a: a, b: b) }
    static func same<C>(_ a: A, _ b: B, _ c: C) -> (Pair<A, B>, C) { (Pair(a: a, b: b), c) }
}
final class Cell<V> { var v: V; init(_ v: V) { self.v = v }; static func make(_ v: V) -> Cell<V> { Cell(v) } }
let t = Tree.node(1, [])
print(t.count, Tree.single("x").count, Tree(all: [1, 2, 3]).count)
print(Pair.of(1, "b"), Pair.of("x", 2.5, times: 2))
print(Pair.same(1, 2, "c").1)
print(Cell.make(3).v, Cell.init("s").v)
let e: Tree<Int> = Tree.leaf
print(e.count)
let o: Tree<Int>? = Tree.leaf
print(o!.count)
