// A heap, shortest paths, groups, algorithms of any sequence and bits of numbers.
struct Heap<T> { private var items: [T] = []; private let before: (T, T) -> Bool
    init(_ xs: some Sequence<T>, by before: @escaping (T, T) -> Bool) { self.before = before; for x in xs { push(x) } }
    var isEmpty: Bool { items.isEmpty }; var count: Int { items.count }
    mutating func push(_ x: T) { items.append(x); var i = items.endIndex - 1
        while i > 0, case let p = (i - 1) / 2, before(items[i], items[p]) { items.swapAt(i, p); i = p } }
    mutating func pop() -> T? { guard let top = items.first else { return nil }; let last = items.removeLast(); if !items.isEmpty { items[0] = last; sink() }; return top }
    private mutating func sink() { var i = 0; while true { let kids = (2 * i + 1...2 * i + 2).filter(items.indices.contains); guard let k = kids.min(by: { before(items[$0], items[$1]) }), before(items[k], items[i]) else { return }; items.swapAt(i, k); i = k } }
}
extension Heap where T: Comparable { init(_ xs: some Sequence<T>) { self.init(xs, by: <) } }
var h = Heap([5, 3, 8, 1, 9, 2]); var sorted: [Int] = []
while let x = h.pop() { sorted.append(x) }
print(sorted, h.isEmpty)
struct Graph<ID: Hashable & Comparable> { typealias Edge = (to: ID, cost: Double)
    private(set) var edges: [ID: [Edge]] = [:]
    mutating func connect(_ a: ID, _ b: ID, _ c: Double = 1, both: Bool = false) { edges[a, default: []].append((b, c)); if both { connect(b, a, c) } else { edges[b, default: []] += [] } }
    func shortest(from s: ID, to e: ID) -> (path: [ID], cost: Double)? {
        var best: [ID: Double] = [s: 0], from: [ID: ID] = [:]; var queue = Heap([(s, 0.0)]) { $0.1 < $1.1 }
        while let (n, c) = queue.pop() { if n == e { return (Array(sequence(first: e) { from[$0] }).reversed(), c) }; guard c <= best[n, default: .infinity] else { continue }
            for (to, w) in edges[n] ?? [] where c + w < best[to, default: .infinity] { best[to] = c + w; from[to] = n; queue.push((to, c + w)) } }
        return nil
    }
    func sorted() -> [ID]? { var degree = edges.mapValues { _ in 0 }; for (_, es) in edges { for e in es { degree[e.to]! += 1 } }
        var ready = degree.filter { $0.value == 0 }.keys.sorted(), out: [ID] = []
        while !ready.isEmpty { let n = ready.removeFirst(); out.append(n); for e in edges[n]!.sorted(by: { $0.to < $1.to }) { degree[e.to]! -= 1; if degree[e.to] == 0 { ready.append(e.to) } } }
        return out.count == edges.count ? out : nil }
}
var g = Graph<String>(); g.connect("a", "b", 4); g.connect("a", "c", 1); g.connect("c", "b", 2); g.connect("b", "d", 5)
if let (path, cost) = g.shortest(from: "a", to: "d") { print(path.joined(separator: ">"), cost) }
print(g.shortest(from: "d", to: "a") == nil, g.sorted() ?? [], { g.connect("d", "a"); return g.sorted() == nil }())
struct UnionFind { private var parent: [Int], size: [Int]; private(set) var groups: Int
    init(_ n: Int) { parent = Array(0..<n); size = .init(repeating: 1, count: n); groups = n }
    mutating func find(_ x: Int) -> Int { if parent[x] != x { parent[x] = find(parent[x]) }; return parent[x] }
    @discardableResult mutating func join(_ a: Int, _ b: Int) -> Bool { var (a, b) = (find(a), find(b)); guard a != b else { return false }; if size[a] < size[b] { swap(&a, &b) }; parent[b] = a; size[a] += size[b]; groups -= 1; return true } }
var u = UnionFind(6); for (a, b) in [(0, 1), (2, 3), (1, 3), (0, 2)] { u.join(a, b) }; print(u.groups, u.find(3) == u.find(0))
extension BinaryInteger { var digits: [Int] { self == 0 ? [0] : Array(sequence(state: self) { n in guard n > 0 else { return nil }; defer { n /= 10 }; return Int(n % 10) }).reversed() } }
extension Sequence { func grouped<K: Hashable>(by key: (Element) throws -> K) rethrows -> [K: [Element]] { try Dictionary(grouping: self, by: key) }
    func windows(_ n: Int) -> [[Element]] { let a = Array(self); return a.count < n ? [] : (0...a.count - n).map { Array(a[$0..<$0 + n]) } } }
print(90210.digits, UInt8(255).digits, (1...4).windows(2).map { $0.reduce(1, *) }, "banana".grouped { $0 }.mapValues(\.count).sorted { ($1.value, $0.key) < ($0.value, $1.key) }.map { "\($0.key)\($0.value)" })
print(0b1011.nonzeroBitCount, UInt16(1).byteSwapped, (-8 as Int8).leadingZeroBitCount, UInt32(0xFF00).trailingZeroBitCount, String(48879, radix: 16, uppercase: true), Int("zz", radix: 36)!, 7.isMultiple(of: 7), (17).quotientAndRemainder(dividingBy: 5), Int8(clamping: 300), UInt8(truncatingIfNeeded: -1), Int8.max.addingReportingOverflow(1).overflow, 200 &+ 100 as UInt8)
let text = "The quick brown fox jumps over the lazy dog the end"
let freq = text.lowercased().split(separator: " ").reduce(into: [:]) { $0[$1, default: 0] += 1 }
print(freq.max { ($0.value, $1.key) < ($1.value, $0.key) }!, text.split(separator: " ").map(\.count).max() ?? 0, text.filter("aeiou".contains).count)
var memo: [Int: Int] = [:]
func ways(_ n: Int) -> Int { if n < 2 { return 1 }; if let m = memo[n] { return m }; let r = ways(n - 1) + ways(n - 2); memo[n] = r; return r }
print(ways(60), stride(from: 10, through: 0, by: -5).map { $0 }, stride(from: 0.0, to: 1, by: 0.25).reduce(0, +))
func gcd<T: BinaryInteger>(_ a: T, _ b: T) -> T { b == 0 ? a : gcd(b, a % b) }
print(gcd(48, 36), gcd(UInt8(10), 4), [3, 1, 2].sorted(by: >), zip("abc", 1...).map { "\($0)\($1)" }, Set([1, 2, 3]).symmetricDifference([3, 4]).sorted(), [1, 2, 3, 4].partitioned { $0 % 2 == 0 })
extension Array { func partitioned(_ p: (Element) -> Bool) -> (yes: [Element], no: [Element]) { reduce(into: ([], [])) { p($1) ? $0.0.append($1) : $0.1.append($1) } } }
