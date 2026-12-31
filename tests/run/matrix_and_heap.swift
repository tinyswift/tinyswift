// A generic matrix, a heap that a closure orders, shortest ways, word counts.
struct Matrix<Element: Numeric>: Equatable {
    let rows: Int, columns: Int
    private(set) var grid: [Element]
    init(rows: Int, columns: Int, repeating e: Element = .zero) { (self.rows, self.columns) = (rows, columns); grid = Array(repeating: e, count: rows * columns) }
    init(_ r: [[Element]]) { precondition(!r.isEmpty && r.allSatisfy { $0.count == r[0].count }); rows = r.count; columns = r[0].count; grid = r.flatMap { $0 } }
    subscript(r: Int, c: Int) -> Element { get { grid[r * columns + c] } set { grid[r * columns + c] = newValue } }
    subscript(row r: Int) -> ArraySlice<Element> { grid[r * columns..<(r + 1) * columns] }
    static func * (a: Self, b: Self) -> Self {
        var out = Self(rows: a.rows, columns: b.columns)
        for i in 0..<a.rows { for j in 0..<b.columns { for k in 0..<a.columns { out[i, j] += a[i, k] * b[k, j] } } }
        return out
    }
    static func identity(_ n: Int) -> Self { var m = Self(rows: n, columns: n); for i in 0..<n { m[i, i] = 1 }; return m }
}
extension Matrix: CustomStringConvertible where Element: CustomStringConvertible {
    var description: String { (0..<rows).map { r in self[row: r].map(\.description).joined(separator: " ") }.joined(separator: "\n") }
}
func power<T: Numeric>(_ m: Matrix<T>, _ n: Int) -> Matrix<T> { n == 0 ? .identity(m.rows) : n.isMultiple(of: 2) ? power(m * m, n / 2) : m * power(m, n - 1) }
print(power(Matrix([[1, 1], [1, 0]]), 30))
struct Heap<T> {
    private var a: [T] = []; let less: (T, T) -> Bool
    init(_ s: some Sequence<T> = [], by less: @escaping (T, T) -> Bool) { self.less = less; for x in s { push(x) } }
    var isEmpty: Bool { a.isEmpty }
    mutating func push(_ x: T) { a.append(x); var i = a.count - 1; while i > 0, case let p = (i - 1) / 2, less(a[i], a[p]) { a.swapAt(i, p); i = p } }
    mutating func pop() -> T? {
        guard let top = a.first else { return nil }
        let last = a.removeLast(); if a.isEmpty { return top }
        a[0] = last; var i = 0
        while true { let l = 2 * i + 1, r = l + 1; var m = i
            if l < a.count && less(a[l], a[m]) { m = l }; if r < a.count && less(a[r], a[m]) { m = r }
            if m == i { return top }; a.swapAt(i, m); i = m }
    }
}
typealias Graph = [String: [(to: String, cost: Int)]]
let g: Graph = ["a": [("b", 7), ("c", 3)], "b": [("d", 2)], "c": [("b", 1), ("d", 8)], "d": []]
func dijkstra(_ g: Graph, from s: String) -> [String: Int] {
    var dist = [s: 0]; var heap = Heap([(s, 0)], by: { $0.1 < $1.1 })
    while let (u, d) = heap.pop() { if d > dist[u, default: .max] { continue }
        for (v, w) in g[u] ?? [] where d + w < dist[v, default: .max] { dist[v] = d + w; heap.push((v, d + w)) } }
    return dist
}
print(dijkstra(g, from: "a").sorted { $0.key < $1.key }.map { "\($0.key)=\($0.value)" }.joined(separator: ","))
extension Collection { func chunked(_ n: Int) -> [SubSequence] { var out: [SubSequence] = []; var i = startIndex; while i != endIndex { let j = index(i, offsetBy: n, limitedBy: endIndex) ?? endIndex; out.append(self[i..<j]); i = j }; return out } }
print(Array(1...7).chunked(3).map(Array.init), "abcdefg".chunked(2).map(String.init))
let words = "the quick brown fox jumps over the lazy dog the end".split(separator: " ")
let freq = words.reduce(into: [:]) { $0[$1, default: 0] += 1 }
print(freq.sorted { ($1.value, $0.key) < ($0.value, $1.key) }.prefix(3).map { "\($0): \($1)" })
print(stride(from: 10, through: 0, by: -5).map { $0 }, (1...5).lazy.map { $0 * $0 }.filter { $0 % 2 == 1 }.reduce(0, +))
