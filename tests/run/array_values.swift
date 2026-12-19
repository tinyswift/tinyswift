// Arrays as copy-on-write values: literals, append, subscripts (also
// nested and through struct fields), removal, iteration, equality and
// printing, with class elements released exactly once.

struct P { var x: Int; var y: Int }
final class T {
    let id: Int
    init(_ id: Int) { self.id = id }
    deinit { print("deinit", id) }
}
func sum(_ a: [Int]) -> Int {
    var s = 0
    for v in a { s += v }
    return s
}
func test() {
    var a = [3, 1, 4]
    a.append(1)
    a.append(5)
    var b = a
    b[0] = 9
    print(a, b, a.count, b.isEmpty, sum(b))
    print(a.first ?? -1, a.last ?? -1, a == b, a == [3, 1, 4, 1, 5])
    var ps = [P(x: 1, y: 2)]
    ps.append(P(x: 3, y: 4))
    ps[1].y += 10
    print(ps)
    var ts: [T] = []
    for i in 0..<3 { ts.append(T(i)) }
    let copy = ts
    ts.removeLast()
    print(ts.count, copy.count)
    let last = ts.popLast()
    print(last?.id ?? -1)
    var grid = [[Int]](repeating: [0, 0], count: 2)
    grid[1][0] = 7
    print(grid)
    var empty: [Int] = []
    print(empty, empty.popLast() ?? -1)
    empty.removeAll()
    for (i, p) in [(1, P(x: 0, y: 0)), (2, P(x: 5, y: 6))] {
        print(i, p.y)
    }
}
test()
print("done")

// Growth well past the first page of heap, and copy-on-write in a loop.
var big: [Int] = []
for i in 0..<20000 {
    big.append(i % 7)
}
var snapshots: [[Int]] = []
for i in 0..<3 {
    big[i] = 100 + i
    snapshots.append(big)
}
print(big.count, sum(big), snapshots[0][0], snapshots[0][1], snapshots[2][2], snapshots[1][2])
