// Subscripts: getters and setters with any number of (labeled) parameters,
// in structs, classes, enums and generic types, overloaded by type.
struct Grid {
    var cells: [Int]
    let width: Int
    subscript(x: Int, y: Int) -> Int {
        get { return cells[y * width + x] }
        set { cells[y * width + x] = newValue }
    }
    subscript(row r: Int) -> [Int] {
        return Array(cells[(r * width)..<(r * width + width)])
    }
}
final class Registry {
    var names: [String: Int] = [:]
    subscript(name: String) -> Int {
        get { names[name] ?? 0 }
        set(v) { names[name] = v }
    }
}
enum Planet: Int {
    case mercury = 1, venus
    subscript(scale: Int) -> Int { rawValue * scale }
}
struct Stack<T> {
    var items: [T] = []
    subscript(i: Int) -> T {
        get { items[items.count - 1 - i] }
        set { items[items.count - 1 - i] = newValue }
    }
}
var g = Grid(cells: [0, 0, 0, 0], width: 2)
g[1, 1] = 5
g[0, 1] += 2
g[1, 1] *= 3
print(g[1, 1], g[0, 1], g[row: 1], g.cells)
let r = Registry()
r["a"] = 3
r["a"] += 1
print(r["a"], r["zz"])
print(Planet.venus[10])
var s = Stack<String>(items: ["a", "b", "c"])
s[0] = "top"
print(s[0], s[2], s.items)
struct Table {
    var byIndex = ["zero", "one"]
    subscript(i: Int) -> String {
        get { byIndex[i] }
        set { byIndex[i] = newValue }
    }
    subscript(s: String) -> Int {
        byIndex.firstIndex(of: s) ?? -1
    }
}
var t = Table()
t[1] = "uno"
print(t[0], t[1], t["uno"], t["x"])
