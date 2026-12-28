// Members that change an array as a whole, or parts of one.
var xs = [1, 2, 3, 4, 5]
xs[0..<2] = [7, 8, 9]
print(xs)
xs[3...] = []
print(xs)
xs[...0] = [0, 0]
print(xs)
xs[1...2] = xs[2...3]
print(xs)
xs.replaceSubrange(0..<1, with: 5...7)
print(xs)
xs.replaceSubrange(0...1, with: [])
print(xs)
xs.removeSubrange(1..<2)
print(xs)
xs.removeSubrange(0...0)
print(xs)
xs.insert(contentsOf: [1, 2], at: 0)
xs += 3...4
xs += Set([9])
xs.append(contentsOf: xs.dropFirst(4))
print(xs)
xs.reverse()
print(xs)
xs.reserveCapacity(100)
xs.removeAll(keepingCapacity: true)
print(xs, xs.isEmpty)

var names = ["b", "a", "d", "c"]
let k = names.partition { $0 < "c" }
print(k, names[..<k].sorted { $0 < $1 }.count, names[k...].allSatisfy { $0 < "c" })
names.reverse()
names[1...2] = ["x"]
print(names.count, names.startIndex, names.endIndex, names.indices)

print(names.index(after: 1), names.index(before: 1), names.index(0, offsetBy: 2), names.distance(from: 0, to: 3))
print(names.index(0, offsetBy: 9, limitedBy: 3) == nil, names.index(0, offsetBy: 3, limitedBy: 3)!)
print([1, 2, 3].elementsEqual(1...3), [1, 2].starts(with: [1]), [1, 2].starts(with: [2]))
print([1, 2].lexicographicallyPrecedes([1, 3]), [1, 2].lexicographicallyPrecedes([1]))
print([1, 2, 3, 4].count { $0 > 2 }, [[1], [2, 3]].joined().count, Array([[1], [2, 3]].joined()))
print(Array(1...3), Array("abc"), Array(Set([1])), [Int](1..<3), [Character]("xy"))

struct Grid {
    var cells = [[1, 2, 3], [4, 5, 6]]
    mutating func clear(_ row: Int) {
        cells[row][0..<2] = [0, 0]
    }
}
var grid = Grid()
grid.clear(1)
print(grid.cells)
