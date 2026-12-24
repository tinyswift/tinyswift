final class Node {}
let n = Node()
// expect-error: 4:23: cannot assign to value: 'n' is a 'let' constant
let f = { [weak n] in n = nil }
f()
