// Generic enums, classes and structs in a generic class.
protocol Shows { func show() -> String }
class Tree<K: Hashable> {
    enum Side<V> { case left(V), right(K), none
        var text: String { switch self { case .left(let v): return "L\(v)"; case .right(let k): return "R\(k)"; case .none: return "-" } }
    }
    final class Node<V>: Shows {
        let k: K; var v: V; var next: Node<V>?
        init(_ k: K, _ v: V) { self.k = k; self.v = v }
        func show() -> String { return "\(k)=\(v)" + (next.map { "," + $0.show() } ?? "") }
        struct Pair<W> { let v: V; let w: W; let k: K }
        func pair<W>(_ w: W) -> Pair<W> { return Pair(v: v, w: w, k: k) }
        static func zero(_ k: K, _ v: V) -> Node { return Node(k, v) }
    }
    var root: Node<Int>?
    func side<V>(_ v: V) -> Side<V> { return .left(v) }
}
extension Tree.Node { func twice() -> [V] { return [v, v] } }
let t = Tree<String>()
t.root = Tree<String>.Node("a", 1)
t.root!.next = .init("b", 2)
print(t.root!.show(), t.root!.pair(true).w, t.root!.pair(2.5).k, t.root!.twice())
print(t.side(5).text, Tree<Int>.Side<Bool>.right(4).text)
let n: Tree<Int>.Node<Character> = .zero(3, "c")
print(n.show(), type(of: n.pair("w")))
let s: any Shows = n
print(s.show())
func grow<K: Hashable, V>(_ n: Tree<K>.Node<V>) -> V { return n.v }
print(grow(n))
let p: Tree<Int>.Node<Bool>.Pair<String> = Tree<Int>.Node(7, true).pair("z")
print(p)
