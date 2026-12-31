// `+` of a text and a part of one, next to the `+` of collections.
struct Row: RangeReplaceableCollection {
    var items: [Int] = []
    init() {}
    var startIndex: Int { 0 }
    var endIndex: Int { items.count }
    func index(after i: Int) -> Int { i + 1 }
    subscript(i: Int) -> Int { items[i] }
    mutating func replaceSubrange<C: Collection>(_ r: Range<Int>, with c: C) where C.Element == Int { items.replaceSubrange(r, with: Array(c)) }
}
var a = Row(); a.append(1)
let b = a + [2, 3]
print(Array(b))
let word = "abc: def"
let t: String = "x: " + word.dropFirst(5)
print(t)
var u = "a" + word.dropLast(5) + "b"
print(u)
let v = "<" + word.prefix(3)
func size(_ s: String) -> Int { s.count }
print(size(v), word.prefix(3) + word.suffix(3), Array(a + b + [9]))
