// expect-error: 3:15: generic type 'Node' is nested too deeply
final class Node<T> {
    var next: Node<Node>?
    init() { next = nil }
}

let n = Node<Int>()
print(n.next == nil)
