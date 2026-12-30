// Key paths with subscripts, tuples and optionals, and in generic code.
struct Grid {
    var cells: [Int]
    subscript(x: Int, y: Int) -> Int {
        get { cells[y * 2 + x] }
        set { cells[y * 2 + x] = newValue }
    }
}
struct Game { var grid: Grid; var names: [String: Int]; var pair: (Int, Int) }
var g = Game(grid: Grid(cells: [1, 2, 3, 4]), names: ["a": 1], pair: (7, 8))
var i = 1
let p = \Game.grid.cells[i]
let q = \Game.grid[i, 0]
let r = \Game.names["a"]
i = 3
print(g[keyPath: p], g[keyPath: q], g[keyPath: r] ?? 0, g[keyPath: \.grid.cells[i]])
g[keyPath: p] = 20
g[keyPath: q] += 1
g[keyPath: r] = 5
g[keyPath: \.grid.cells[i]] *= 2
print(g.grid.cells, g.names, [g].map(\.pair.1), [g].map(\.grid.cells[i - 1]))
final class Node { var next: Node?; var value = 0; init(_ v: Int) { value = v } }
let n = Node(1)
n.next = Node(2)
let v = \Node.next?.value
print(n[keyPath: v] ?? -1, n[keyPath: \.next!.value])
let paths: [KeyPath<Game, Int>] = [\Game.grid.cells.count, \Game.pair.0]
print(paths.map { g[keyPath: $0] })
func get<A, B>(_ p: KeyPath<A, B>, of a: A) -> B { a[keyPath: p] }
print(get(\.count, of: "four"), get(\Node.value, of: n))
func sortedBy<T, V: Comparable>(_ xs: [T], _ p: KeyPath<T, V>) -> [T] { xs.sorted { $0[keyPath: p] < $1[keyPath: p] } }
print(sortedBy(["ccc", "a", "bb"], \.count))
enum Kind { case a, b; var label: String { self == .a ? "A" : "B" } }
print([Kind.a, .b].map(\.label))
protocol Named { var name: String { get } }
struct X: Named { var name: String }
func names<T: Named>(_ xs: [T]) -> [String] { xs.map(\.name) }
print(names([X(name: "x")]))
struct Lens<Root, Value> {
    var path: WritableKeyPath<Root, Value>
    func set(_ r: Root, _ v: Value) -> Root { var c = r; c[keyPath: path] = v; return c }
}
print(Lens(path: \X.name).set(X(name: "x"), "y").name)
