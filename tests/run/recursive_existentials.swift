// Printing values of types that hold an `any P` of their own protocol.
protocol Node {
    var value: Int { get }
}
struct Leaf: Node {
    let value: Int
}
struct Link: Node {
    let value: Int
    let rest: any Node
}
let n: any Node = Link(value: 1, rest: Link(value: 2, rest: Leaf(value: 3)))
print(n)
let o: (any Node)? = n
if let p = o {
    print(p.value)
}
print([n])
print("\(n)")
