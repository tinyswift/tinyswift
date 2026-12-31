// `Self` and the name of a type inside a method, and defaults of generic types.
enum Side { case left, right }
struct Cell<T> {
    var side: Side = .left
    var value: T
    var parts: ContiguousArray<Int> = []
    init(_ value: T, side: Side = .left) {
        self.value = value
        self.side = side
    }
    mutating func add(_ xs: [Int]) {
        parts += xs
    }
}
var c = Cell("a")
c.add([1, 2])
c.add([3])
print(c.side, c.value, c.parts)
print(Cell(4, side: .right).side)
struct Log {
    var recent: ArraySlice<Int> = []
    mutating func note(_ x: Int) { recent.append(x); recent = recent.suffix(2) }
}
var l = Log()
for i in 1...4 { l.note(i) }
print(l.recent)

enum Align { case left, right }
struct Column<Row> {
    let title: String, align: Align, value: (Row) -> String
    init(_ title: String, align: Align = .left, _ value: @escaping (Row) -> String) { self.title = title; self.align = align; self.value = value }
}
let first = Column("a") { (x: Int) in "\(x)" }
let second = Column("a", align: .right) { (x: Int) in "\(x)" }
print(first.align, second.align, second.value(3))
var a: ContiguousArray<Int> = [1]
a += [2, 3]; a += ContiguousArray([4])
let b = a + [5]
print(a, b.count)
var s = [1, 2, 3][1...]
s += [9]
print(s, s + [1])
