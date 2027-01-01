import Foundation
// Heap, union-find, binary search tree with inorder iterator, bitset, LRU via linked list.
struct Heap<E> { private var xs: [E] = []; let less: (E, E) -> Bool; init(_ less: @escaping (E, E) -> Bool) { self.less = less }; var isEmpty: Bool { xs.isEmpty }
    mutating func push(_ e: E) { xs.append(e); var i = xs.count - 1; while i > 0, case let p = (i - 1) / 2, less(xs[i], xs[p]) { xs.swapAt(i, p); i = p } }
    mutating func pop() -> E? { guard let top = xs.first else { return nil }; let last = xs.removeLast(); guard !xs.isEmpty else { return top }; xs[0] = last; var i = 0
        while true { let kids = [2 * i + 1, 2 * i + 2].filter { $0 < xs.count }; guard let k = kids.min(by: { less(xs[$0], xs[$1]) }), less(xs[k], xs[i]) else { break }; xs.swapAt(i, k); i = k }; return top } }
var h = Heap<(name: String, p: Int)> { $0.p < $1.p }; for (i, n) in ["d", "a", "c", "b"].enumerated() { h.push((n, (i * 7) % 4)) }; while let (n, p) = h.pop() { print(n, p, terminator: " ") }; print()
struct UnionFind { private var parent: [Int]; private(set) var sets: Int; init(_ n: Int) { parent = Array(0..<n); sets = n }
    mutating func find(_ x: Int) -> Int { if parent[x] != x { parent[x] = find(parent[x]) }; return parent[x] }
    @discardableResult mutating func union(_ a: Int, _ b: Int) -> Bool { let (a, b) = (find(a), find(b)); guard a != b else { return false }; parent[a] = b; sets -= 1; return true } }
var uf = UnionFind(6); uf.union(0, 1); uf.union(1, 2); print(uf.union(0, 2), uf.sets, uf.find(0) == uf.find(2))
indirect enum Tree<K: Comparable, V>: Sequence { case leaf, node(Tree, K, V, Tree)
    func inserting(_ k: K, _ v: V) -> Tree { switch self { case .leaf: .node(.leaf, k, v, .leaf); case let .node(l, k2, v2, r) where k < k2: .node(l.inserting(k, v), k2, v2, r); case let .node(l, k2, v2, r) where k > k2: .node(l, k2, v2, r.inserting(k, v)); case let .node(l, k2, _, r): .node(l, k2, v, r) } }
    struct Iterator: IteratorProtocol { var stack: [Tree] = []; init(_ t: Tree) { push(t) }; mutating func push(_ t: Tree) { var t = t; while case .node(let l, _, _, _) = t { stack.append(t); t = l } }
        mutating func next() -> (key: K, value: V)? { guard case .node(_, let k, let v, let r)? = stack.popLast() else { return nil }; push(r); return (k, v) } }
    func makeIterator() -> Iterator { Iterator(self) }
    subscript(k: K) -> V? { guard case let .node(l, k2, v, r) = self else { return nil }; return k == k2 ? v : k < k2 ? l[k] : r[k] } }
let t = "the quick brown fox".split(separator: " ").reduce(Tree<String, Int>.leaf) { $0.inserting(String($1), $1.count) }; print(t.map { "\($0.key)=\($0.value)" }, t["fox"] ?? 0, t["cat"] as Any, t.contains { $0.value > 4 })
final class LRU<K: Hashable, V> { private final class Node { let k: K; var v: V; weak var prev: Node?; var next: Node?; init(_ k: K, _ v: V) { self.k = k; self.v = v } }; private var map: [K: Node] = [:], head: Node?, tail: Node?; let cap: Int; init(_ c: Int) { cap = c }
    private func unlink(_ n: Node) { n.prev?.next = n.next; n.next?.prev = n.prev; if head === n { head = n.next }; if tail === n { tail = n.prev }; n.prev = nil; n.next = nil }
    private func front(_ n: Node) { n.next = head; head?.prev = n; head = n; if tail == nil { tail = n } }
    subscript(k: K) -> V? { get { guard let n = map[k] else { return nil }; unlink(n); front(n); return n.v } set { if let n = map[k] { unlink(n); map[k] = nil }; guard let v = newValue else { return }; let n = Node(k, v); map[k] = n; front(n); if map.count > cap, let t = tail { unlink(t); map[t.k] = nil } } }
    var keys: [K] { var out: [K] = [], at = head; while let n = at { out.append(n.k); at = n.next }; return out } }
let c = LRU<String, Int>(2); c["a"] = 1; c["b"] = 2; _ = c["a"]; c["c"] = 3; print(c.keys, c["b"] as Any); c["a"] = nil; print(c.keys)
let bits = Set((0..<20).filter { $0 % 3 == 0 }); print(bits.symmetricDifference(stride(from: 0, to: 20, by: 2)).sorted(), bits.isSuperset(of: [3, 9]), bits.isDisjoint(with: [1]))
