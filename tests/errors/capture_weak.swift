class Node {
    var next: Node?
}
let n = Node()
// expect-error: 6:12: 'weak' captures are not supported yet
let f = { [weak n] in print(n == nil) }
