// Subscripts of a type, then those of the dictionary or array they give, in
// a program where every type can become an `Any`.
struct Table {
    var rows: [String: Int]
    subscript(i: Int) -> [String: Int] { rows }
}
struct List {
    var items: [Int]
    subscript(i: Int) -> [Int] { items }
}
let table = Table(rows: ["x": 1])
print(table[1]["x"] ?? 0, table[1]["y"] ?? 0)
let list = List(items: [1, 5])
print(list[0][1], list.items[list[0][0]])
print(["x": 7][["x"][list[0][0] - 1]] ?? 0)
let anything: [Any] = [1, "a"]
print(anything)
