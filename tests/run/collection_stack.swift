// A generic collection with everything that the library adds to it.
struct Stack<T>: RandomAccessCollection, MutableCollection, RangeReplaceableCollection {
    private var items: [T] = []
    init() {}
    var startIndex: Int { return items.startIndex }
    var endIndex: Int { return items.endIndex }
    subscript(i: Int) -> T { get { return items[i] } set { items[i] = newValue } }
    mutating func replaceSubrange<C: Collection>(_ r: Range<Int>, with new: C) where C.Element == T { items.replaceSubrange(r, with: new) }
}
var s = Stack<Int>()
s.append(1); s.append(2); s.append(contentsOf: [3, 4]); s.insert(9, at: 0)
print(s.count, s.first ?? 0, s.last ?? 0, Array(s), s[2])
print(s.remove(at: 1), Array(s))
s[0] = 7; s.swapAt(0, 1)
print(Array(s), s.firstIndex(of: 7) ?? -1, s.lastIndex(of: 4) ?? -1, Array(s.suffix(2)), Array(s.dropLast()), s.map { $0 * 2 })
s.removeAll()
print(s.isEmpty, Stack<Int>([1, 2]).count, Array(Stack<String>(repeating: "a", count: 2)))
for i in Stack<Int>([5, 6]).indices { print(i, terminator: " ") }
print()
let w = Stack<Int>([1, 2, 3, 4, 5])
print(Array(w[1...3]), Array(w[2...]), Array(w[..<2]), Array(w[...2]), w[1..<4].count, w[1..<4].last ?? 0)
