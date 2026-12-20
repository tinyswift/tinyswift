protocol Node {
    var value: Int { get }
    func next() -> (any Node)?
}
struct Leaf: Node {
    let value: Int
    func next() -> (any Node)? { nil }
}
struct Link: Node {
    let value: Int
    let rest: any Node
    func next() -> (any Node)? { rest }
}
var n: (any Node)? = Link(value: 1, rest: Link(value: 2, rest: Leaf(value: 3)))
var total = 0
while let m = n {
    total += m.value
    n = m.next()
}
print(total)
