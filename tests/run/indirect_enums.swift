enum List {
    case empty
    indirect case node(Int, List)
}
func sum(_ l: List) -> Int {
    switch l {
    case .empty:
        return 0
    case let .node(v, rest):
        return v + sum(rest)
    }
}
print(sum(.node(1, .node(2, .node(3, .empty)))))
indirect enum Expr: Equatable {
    case num(Int)
    case add(Expr, Expr)
    case neg(Expr)
    case named(name: String, value: Expr)
}
enum Tree<T> {
    case leaf
    indirect case node(Tree<T>, T, Tree<T>)

    func inorder() -> [T] {
        switch self {
        case .leaf:
            return []
        case let .node(l, v, r):
            return l.inorder() + [v] + r.inorder()
        }
    }

    mutating func insertLeft(_ v: T) {
        self = .node(self, v, .leaf)
    }
}
protocol Evaluable {
    func value() -> Int
}
extension Expr: Evaluable {
    func value() -> Int {
        switch self {
        case .num(let n): return n
        case let .add(a, b): return a.value() + b.value()
        case .neg(let a): return -a.value()
        case .named(_, let v): return v.value()
        }
    }
}
func show() {
    let a = Expr.add(.num(1), .neg(.num(2)))
    let b = Expr.add(.num(1), .neg(.num(2)))
    let c = Expr.named(name: "x", value: .num(5))
    print(a == b, a == c, c)
    let items: [any Evaluable] = [a, c]
    for i in items {
        print(i.value())
    }
    var t = Tree<String>.node(.leaf, "m", .node(.leaf, "z", .leaf))
    t.insertLeft("a")
    print(t.inorder())
    var copy = t
    copy.insertLeft("q")
    print(t.inorder().count, copy.inorder().count)
    let list: [Expr] = [.num(3), .neg(.num(4))]
    print(list)
    let maybe: Expr? = .neg(.num(9))
    if let m = maybe {
        print(m)
    }
}
show()
