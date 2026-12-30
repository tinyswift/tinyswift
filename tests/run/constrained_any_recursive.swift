// A protocol that says an associated type is an `any` type of itself.
protocol Tree<Kid> { associatedtype Kid; var kids: [Kid] { get }; var id: Int { get } }
protocol Node: Tree where Kid == any Node {}
struct Leaf: Node { let id: Int; var kids: [any Node] { [] } }
struct Fork: Node { let id = 0; var kids: [any Node] }
func sum(_ n: any Node) -> Int { n.kids.reduce(n.id) { $0 + sum($1) } }
print(sum(Fork(kids: [Leaf(id: 2), Fork(kids: [Leaf(id: 3)])])))
let t: any Tree<any Node> = Leaf(id: 7)
print(t.kids.count, t.id)
let ts: [any Tree<Int>] = []
print(ts.count)
for x in [Leaf(id: 1), Leaf(id: 2)] as [any Tree<any Node>] { print(x.id) }
