// Ranges as values: `a[r]`, `a[r] = xs`, one-sided ones, and
// `RangeExpression`.
func some() -> Range<Int> { 1..<3 }
let a = [1, 2, 3, 4]
let r = some()
print(a[some()], a[r], a[(...1)])
print((1..<3).relative(to: a), (...2).relative(to: a), a[(1...).relative(to: a)])
var b = Array(0..<8)
let q = 2...4
b[q] = [20, 30]
print(b, b[q], b[..<2][0..<1])
b[some()] = []
print(b)
let tail = b[2...]
let part = 3..<5
print(tail[part], Array(tail[part]), b[part].startIndex, b[part].reduce(0, +), b[part].count)

struct Page {
    var items: [String]
    var shown: Range<Int>
    var visible: ArraySlice<String> { items[shown] }
}
var page = Page(items: ["a", "b", "c", "d"], shown: 1..<3)
print(page.visible, page.items[page.shown].joined(separator: "+"))
page.items[page.shown] = ["x"]
print(page.items)

func pick<R: RangeExpression>(_ r: R, _ a: [Int]) -> [Int] where R.Bound == Int { return Array(a[r.relative(to: a)]) }
print(pick(1..<3, a), pick(...1, a), pick(2..., a))
let open = [2..., 5...]
print(open.map { $0.contains(3) }, [...4].count, open[0].lowerBound)
func has(_ r: some RangeExpression<Double>, _ x: Double) -> Bool { r.contains(x) }
print(has(0.5..<2, 1), has(...0.5, 1))

var s = "hello world"
s.replaceSubrange(s.startIndex...s.firstIndex(of: " ")!, with: "HEY ")
print(s)
s.removeSubrange(s.startIndex...s.startIndex)
print(s)
s.replaceSubrange(..<s.firstIndex(of: " ")!, with: "yo")
print(s)
s.removeSubrange(s.firstIndex(of: " ")!...)
print(s)
var c = [1, 2, 3, 4, 5]
c.replaceSubrange(1...2, with: [9, 9, 9])
c.removeSubrange(...1)
print(c)
c.removeSubrange(2...)
c.replaceSubrange(..<1, with: [])
print(c)
