// Types that contain themselves through arrays (no `indirect` needed):
// a token whose string parts hold tokens, and a tree of nodes.
enum Tok {
    case word(String)
    case str([Part])
    case eof
}

enum Part {
    case lit(String)
    case interp([Token])
}

struct Token {
    let tok: Tok
    let line: Int
}

struct Node {
    let value: Int
    var children: [Node]
}

func total(_ n: Node) -> Int {
    var sum = n.value
    for c in n.children {
        sum += total(c)
    }
    return sum
}

let inner = [Token(tok: .word("name"), line: 1), Token(tok: .eof, line: 1)]
let t = Token(tok: .str([.lit("hi "), .interp(inner)]), line: 1)
print(t)
var tree = Node(value: 1, children: [Node(value: 2, children: []), Node(value: 3, children: [])])
tree.children[1].children.append(Node(value: 4, children: []))
print(total(tree), tree.children.count)
print(tree)
