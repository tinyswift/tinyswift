struct Both: CustomStringConvertible, CustomDebugStringConvertible {
    let n: Int
    var description: String { "both \(n)" }
    var debugDescription: String { "Both<\(n)>" }
}
struct Debug: CustomDebugStringConvertible {
    let debugDescription: String
}
struct Plain { let a = "x", b = Both(n: 1) }
class Node: CustomDebugStringConvertible {
    let n: Int
    init(_ n: Int) { self.n = n }
    var debugDescription: String { "node \(n)" }
}
class Leaf: Node {
    override var debugDescription: String { "leaf \(n)" }
}
enum Tree: CustomDebugStringConvertible {
    case leaf
    indirect case node(Tree, Int)
    var debugDescription: String {
        switch self {
        case .leaf: return "."
        case .node(let t, let n): return "(\(t) \(n))"
        }
    }
}
let b = Both(n: 3)
print(b, [b], (b, 1), Optional(b), "\(b)", ["k": b])
debugPrint(b, "text", 3, separator: "|", terminator: "!\n")
debugPrint("a\nb", 1.5, Optional("x"), [1, 2], ["k": "v"], Set([4]), 1..<3, Plain())
print(Debug(debugDescription: "d"), [Debug(debugDescription: "e")])
let nodes: [Node] = [Node(1), Leaf(2)]
print(nodes, nodes[1])
print(Tree.node(.node(.leaf, 1), 2), [Tree.leaf])
print(String(reflecting: "q\"uote"), String(reflecting: b), String(reflecting: 5), String(reflecting: Int.self))
print("tab\t".debugDescription, [1, 2].debugDescription, 2.5.debugDescription, Set(["s"]).debugDescription, (1...4).debugDescription)
let name: String? = "opt"
print(name.debugDescription, ("c" as Character).debugDescription)
func show<T: CustomDebugStringConvertible>(_ x: T) -> String { x.debugDescription }
print(show("s"), show([1]), show(b), show(Node(7)))
let anys: [any CustomDebugStringConvertible] = [b, Node(9)]
for a in anys { print(a.debugDescription, a) }
print(anys)

// Quotes and characters that do not print.
print(["it's", "\u{1b}[1m", "\u{7f}"], "it's".debugDescription, String(reflecting: "'" as Character))
