// `==` and `<` outside of a type meet what `Equatable` and `Comparable` ask.
struct Version: Comparable, Hashable {
    var major: Int
    var label: String
    func hash(into h: inout Hasher) { h.combine(major) }
}
func == (a: Version, b: Version) -> Bool { a.major == b.major }
func < (a: Version, b: Version) -> Bool { a.major < b.major }

class Node: Hashable {
    var id: Int
    init(_ id: Int) { self.id = id }
    func hash(into h: inout Hasher) { h.combine(id) }
}
func == (lhs: Node, rhs: Node) -> Bool { lhs.id == rhs.id }

enum Shape: Equatable { case square(Int), circle(Int) }
func == (a: Shape, b: Shape) -> Bool {
    switch (a, b) {
    case (.square, .square), (.circle, .circle): return true
    default: return false
    }
}

let all = [Version(major: 3, label: "c"), Version(major: 1, label: "a"), Version(major: 2, label: "b")]
print(all.sorted().map { $0.label }, all.max()!.label)
print(Version(major: 1, label: "x") == all[1], all.contains(Version(major: 2, label: "?")))
print(all[0] > all[1], all[0] <= all[1], [all[0]] == [Version(major: 3, label: "z")])
let nodes = [Node(1): "one", Node(2): "two"]
print(nodes[Node(2)] ?? "none", Set([Node(1), Node(1)]).count)
print(Shape.square(1) == .square(2), Shape.square(1) != .circle(1), [Shape.circle(1)].contains(.circle(9)))
