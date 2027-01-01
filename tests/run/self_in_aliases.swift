// `Self` in a type's aliases, and capture lists before `_ in`.
struct Box<Value> {
    var value: Value? = nil
}
enum Level {
    typealias All = [Self]
    case low, high
    static func all() -> All { return [.low, .high] }
}
struct Tree<Element> {
    struct Node {
        typealias Links = [Self]
        var value: Element
        var next: Links = []
        init(_ value: Element) { self.value = value }
    }
    typealias Boxed = Box<Self>
    var root: Node
}
var first = Tree<Int>.Node(1)
first.next = [Tree<Int>.Node(2)]
let boxed: Tree<Int>.Boxed = Box(value: Tree(root: first))
print(Level.all().count, boxed.value!.root.next[0].value)

func each(_ n: Int, _ f: (Int) -> Void) {
    for i in 0..<n { f(i) }
}
struct Counter {
    var n = 3
    func show() {
        each(2) { [seq = self] _ in print(seq.n) }
        each(1) { [copied = copy self] _ in print(copied.n + 1) }
    }
}
Counter().show()
let start = 7
each(1) { [start] _ in print(start) }
