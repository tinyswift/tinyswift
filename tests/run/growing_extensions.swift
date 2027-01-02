// Extensions of sequences and collections whose members make arrays of
// arrays: only what a program uses is compiled.
extension Sequence { func chunked(while same: (Element, Element) -> Bool) -> [[Element]] { var out: [[Element]] = []; for x in self { if let l = out.last?.last, same(l, x) { out[out.count - 1].append(x) } else { out.append([x]) } }; return out }
    func scan<T>(_ i: T, _ f: (T, Element) throws -> T) rethrows -> [T] { var a = i; return try map { a = try f(a, $0); return a } }
    func sorted<V: Comparable>(by kp: KeyPath<Element, V>, _ op: (V, V) -> Bool = (<)) -> [Element] { sorted { op($0[keyPath: kp], $1[keyPath: kp]) } } }
extension Collection { var pairs: [(Element, Element)] { indices.flatMap { i in self[index(after: i)...].map { (self[i], $0) } } }
    func windows(_ n: Int) -> [SubSequence] { guard count >= n else { return [] }; return (0...(count - n)).map { let s = index(startIndex, offsetBy: $0); return self[s..<index(s, offsetBy: n)] } } }
extension RandomAccessCollection where Element: Comparable { func bsearch(_ x: Element) -> Index? { var lo = startIndex, hi = endIndex; while lo < hi { let m = index(lo, offsetBy: distance(from: lo, to: hi) / 2); if self[m] == x { return m }; if self[m] < x { lo = index(after: m) } else { hi = m } }; return nil } }
print([1, 1, 2, 3, 3].chunked(while: ==), (1...5).scan(0, +), ["bb", "a", "ccc"].sorted(by: \.count), ["bb", "a"].sorted(by: \.count, >))
print([1, 2, 3].pairs.map { "\($0.0)\($0.1)" }, Array("abcd").windows(2).map { String($0) }, [1, 3, 5, 7].bsearch(5)!, (1..<100).bsearch(42)!)
struct Heap<T> { private(set) var xs: [T] = []; let less: (T, T) -> Bool
    init(_ less: @escaping (T, T) -> Bool) { self.less = less }
    mutating func push(_ x: T) { xs.append(x); var i = xs.count - 1; while i > 0, case let p = (i - 1) / 2, less(xs[i], xs[p]) { xs.swapAt(i, p); i = p } }
    mutating func pop() -> T? { guard let r = xs.first else { return nil }; let l = xs.removeLast(); if !xs.isEmpty { xs[0] = l; var i = 0; while true { var m = i; for c in [2 * i + 1, 2 * i + 2] where c < xs.count && less(xs[c], xs[m]) { m = c }; if m == i { break }; xs.swapAt(i, m); i = m } }; return r } }
typealias Graph = [String: [(to: String, w: Int)]]
func dijkstra(_ g: Graph, _ s: String) -> [String: Int] { var d = [s: 0]; var h = Heap<(Int, String)> { $0.0 < $1.0 }; h.push((0, s)); while let (c, u) = h.pop() { guard c <= d[u, default: .max] else { continue }; for (v, w) in g[u] ?? [] where c + w < d[v, default: .max] { d[v] = c + w; h.push((c + w, v)) } }; return d }
print(dijkstra(["a": [("b", 4), ("c", 1)], "c": [("b", 2)], "b": [("d", 5)]], "a").sorted { $0.key < $1.key }.map { "\($0)=\($1)" })
struct Trie { final class N { var kids: [Character: N] = [:]; var end = false }; let root = N(); func insert(_ w: some StringProtocol) { w.reduce(root) { n, c in n.kids[c] ?? { let k = N(); n.kids[c] = k; return k }() }.end = true }
    func words(_ p: String) -> [String] { var n = root; for c in p { guard let k = n.kids[c] else { return [] }; n = k }; func go(_ n: N, _ a: String) -> [String] { (n.end ? [a] : []) + n.kids.sorted { $0.key < $1.key }.flatMap { go($0.value, a + String($0.key)) } }; return go(n, p) } }
let t = Trie(); "car card care cat dog".split(separator: " ").forEach { t.insert($0) }; print(t.words("car"))

extension Array {
    func wrapped() -> [[Element]] { [self] }
    func depth() -> Int { wrapped().size() }
    func size() -> Int { count }
    func shown() -> String { "\(wrapped() as Any)" }
}
print([1, 2].depth(), ["a"].depth(), [3].shown())

struct Box<T> {
    var v: T
    func wrapped() -> Box<[T]> { Box<[T]>(v: [v]) }
    func depth() -> Int {
        let inner = wrapped()
        return inner.size()
    }
    func size() -> Int { 1 }
}
print(Box(v: 1).depth(), Box(v: "a").wrapped().v)
