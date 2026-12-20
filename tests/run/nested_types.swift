// Nested types: declared inside structs, enums, classes and extensions,
// named unqualified inside their enclosing types and qualified outside.
enum Top {
    case a
}
struct Outer {
    enum Kind {
        case small, big
    }
    struct Inner {
        let x: Int
        let k: Kind
        let t: Top
        struct Deep {
            let y: Int
            func make() -> Inner {
                return Inner(x: y, k: .big, t: .a)
            }
        }
    }
    class Node {
        let v: Int
        init(v: Int) {
            self.v = v
        }
    }
}
extension Outer {
    enum Mode {
        case on
    }
}
struct Node {
    let name: String
}
struct Tree {
    struct Node {
        let value: Int
    }
    var nodes: [Node] = []
    mutating func add(_ v: Int) {
        nodes.append(Node(value: v))
    }
}
struct Graph {
    struct Node {
        let id: Int
        let label: String
    }
    let root: Node
}
extension Outer {
    enum Color: Equatable {
        case red, green
    }
}
extension Outer.Color {
    var name: String {
        switch self {
        case .red:
            return "red"
        case .green:
            return "green"
        }
    }
}
protocol Shape {
    func area() -> Int
}
struct Shapes {
    struct Square: Shape {
        let side: Int
        func area() -> Int {
            return side * side
        }
    }
}
let i = Outer.Inner.Deep(y: 4).make()
print(i)
print(Outer.Kind.small, Outer.Inner.Deep(y: 1))
let n = Outer.Node(v: 3)
print(n.v, Outer.Mode.on)
let ks: [Outer.Kind] = [.small, .big]
print(ks)
var t = Tree()
t.add(5)
print(t.nodes[0], Node(name: "top"), Graph(root: Graph.Node(id: 1, label: "r")))
let c = Outer.Color.green
print(c.name, c == .green)
let s: any Shape = Shapes.Square(side: 3)
print(s.area())
func pick(_ c: Outer.Color) -> Int {
    return c == .red ? 1 : 2
}
print(pick(.red))
// A nested type may share an enclosing type's name.
struct Box {
    struct Lid {
        let x: Int
        struct Box {
            let y: Int
            func make() -> Lid {
                return Lid(x: y)
            }
        }
    }
}
print(Box.Lid.Box(y: 4).make().x)
