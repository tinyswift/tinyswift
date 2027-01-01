// Nested optional chains that change parts.
struct Leaf { var n = 1; var tags: [String]? = ["a"]; mutating func grow() -> Int { n += 1; return n } }
struct Tree { var left: Leaf?; var kids: [Leaf]? = [Leaf()]; var table: [String: Leaf]? = ["k": Leaf()] }
final class Node { var tree: Tree?; var next: Node?; init(_ t: Tree?) { tree = t } }
let n = Node(Tree(left: Leaf())); n.next = Node(nil)
n.tree?.left?.n += 4; n.tree?.left?.tags?.append("b"); print(n.tree!.left!)
print(n.tree?.left?.grow() ?? 0, n.tree?.left?.n ?? 0)
n.tree?.kids?[0].tags?[0] = "z"; print(n.tree!.kids!)
n.tree?.table?["k"]?.n = 9; n.tree?.table?["q"]?.n = 9; print(n.tree!.table!["k"]!.n, n.tree!.table!.count)
n.next?.tree?.left?.n = 5; print(n.next!.tree == nil); n.next?.next?.tree?.left = nil
n.tree?.left?.tags = nil; n.tree?.left?.tags?.append("c"); print(n.tree!.left!.tags as Any)
n.tree?.left = nil; n.tree?.left?.n = 1; print(n.tree!.left as Any)
extension Tree: Equatable {}; extension Leaf: Equatable {}
func side() -> Int { print("side"); return 0 }
n.tree?.kids?[side()].n = 7; print(n.tree!.kids![0].n); n.next?.tree?.kids?[side()].n = side()
var arr: [Leaf?] = [Leaf(), nil]; arr[0]?.n = 8; arr[1]?.n = 8; print(arr[0]!.n, arr[1] as Any)
