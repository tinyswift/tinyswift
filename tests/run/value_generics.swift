struct Grid<let rows: Int, let columns: Int> {
    var cells = InlineArray<rows, InlineArray<columns, Int>>(repeating: InlineArray<columns, Int>(repeating: 0))
    var area: Int { rows * columns }
    subscript(row: Int, column: Int) -> Int {
        get { cells[row][column] }
        set { cells[row][column] = newValue }
    }
    func row(_ rows: Int) -> String { "\(rows) of \(self.cells.count), \(columns) wide" }
    func bigger() -> Int {
        let columns = columns + 1
        return columns * 10
    }
    static func describe() -> String { "\(rows)x\(columns)" }
}
extension Grid where rows == columns {
    func trace() -> Int {
        var sum = 0
        for i in 0..<rows { sum += self[i, i] }
        return sum
    }
}
extension Grid where rows == 3 {
    func three() -> String { "three rows" }
}
var g = Grid<3, 2>()
g[2, 1] = 5
g[0, 0] = 2
print(g.area, g[2, 1], g.cells[2][1], g.three(), g.row(7), g.bigger(), Grid<4, 5>.describe(), Grid<4, 5>.columns)
var square = Grid<2, 2>()
square[1, 1] = 4
print(square.trace(), type(of: square))

func sum<let n: Int>(_ numbers: InlineArray<n, Int>) -> Int {
    var total = 0
    for i in numbers.indices { total += numbers[i] }
    return total * 100 + n
}
let a: InlineArray<3, Int> = [1, 2, 3]
var b: [4 of Double] = [1, 2.5, 3, 4]
b[0] = 9
b.swapAt(0, 3)
print(sum(a), a.count, InlineArray<2, Int>.count, b[0], b[3], b.isEmpty)
print(sum(InlineArray<5, Int> { $0 * $0 }), sum(InlineArray<4, Int>(first: 1) { $0 * 2 }))
let nested: [2 of [3 of Int]] = [[1, 2, 3], [4, 5, 6]]
print(nested[1][2], nested[0].count)

struct Ring<Element, let capacity: Int> {
    var items: [Element] = []
    var next = 0
    mutating func add(_ x: Element) {
        if items.count < capacity { items.append(x) } else { items[next] = x }
        next = (next + 1) % capacity
    }
}
var ring = Ring<String, 3>()
for w in ["a", "b", "c", "d"] { ring.add(w) }
print(ring.items, Ring<Int, 8>.capacity)
enum Offset<let by: Int> { static func apply(_ x: Int) -> Int { x + by } }
typealias Down = Offset<-5>
print(Down.apply(3), Offset<0x10>.apply(1))
typealias Small = Ring<Int, 2>
var small = Small()
for i in 0..<5 { small.add(i) }
print(small.items)
final class Pool<let size: Int> {
    var used = 0
    func take() -> Bool {
        guard used < size else { return false }
        used += 1
        return true
    }
}
let pool = Pool<2>()
print(pool.take(), pool.take(), pool.take())
extension InlineArray where Element == Int {
    func largest() -> Int? {
        var best: Int?
        for i in 0..<count { best = Swift.max(best ?? self[i], self[i]) }
        return best
    }
}
print(a.largest()!, InlineArray<0, Int>(repeating: 1).largest() == nil)
