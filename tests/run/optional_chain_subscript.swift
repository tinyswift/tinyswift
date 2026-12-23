// `a?[i]`: subscripts in optional chains.
let xs: [Int]? = [10, 20, 30]
let none: [Int]? = nil
print(xs?[1] ?? -1, none?[1] ?? -1)
let grid: [[String]]? = [["a", "b"], ["c"]]
print(grid?[1][0] ?? "?", grid?[0].count ?? 0)
let counts: [String: Int]? = ["k": 3]
print(counts?["k"] ?? 0, counts?["z"] ?? 0)

struct Box {
    var items: [Int]
}

let box: Box? = Box(items: [7, 8])
print(box?.items[1] ?? 0)
