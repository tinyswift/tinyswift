struct Node {
    var value: Int
    var next: Node
}
// expect-error: 1:8: value type 'Node' cannot have a stored property that recursively contains it
