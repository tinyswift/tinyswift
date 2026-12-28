// expect-error: 5:5: return from initializer without initializing all stored properties
class Node { var x = 1 }
struct Box {
    let node: Node
    init(_ full: Bool) {
        if full {
            node = Node()
        }
    }
}
print(Box(false).node.x)
