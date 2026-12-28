// Conformances, members and initializers that depend on the type arguments.
protocol Describing { func describe() -> String }
extension Int: Describing { func describe() -> String { "int \(self)" } }
struct Name: Describing, Equatable { var s: String; func describe() -> String { "name \(s)" } }
struct Plain { var v: Int }
struct Stack<Element> {
    var items: [Element] = []
    mutating func push(_ x: Element) { items.append(x) }
    func contains(_ x: Element) -> Bool where Element: Equatable { items.contains(x) }
}
extension Stack: Equatable where Element: Equatable {}
extension Stack: Describing where Element: Describing {
    func describe() -> String {
        var out: [String] = []
        for i in items { out.append(i.describe()) }
        return "[" + out.joined(separator: ", ") + "]"
    }
}
extension Stack where Element == Int {
    init(upTo n: Int) { items = []; for i in 0..<n { items.append(i) } }
    static func zeros(_ n: Int) -> Stack<Int> { var s = Stack<Int>(); for _ in 0..<n { s.push(0) }; return s }
    var sum: Int { items.reduce(0, +) }
}
extension Stack<String> { func joined() -> String { items.joined(separator: "-") } }
enum Tree<T> {
    case leaf(T)
    case node([Tree<T>])
}
extension Tree: Equatable where T: Equatable {}
extension Tree where T: Comparable {
    func maximum() -> T? {
        switch self {
        case .leaf(let x): return x
        case .node(let kids):
            var best: T? = nil
            for k in kids {
                if let m = k.maximum() {
                    if let b = best { if m > b { best = m } } else { best = m }
                }
            }
            return best
        }
    }
}
func show<T: Describing>(_ x: T) { print(x.describe()) }
func same<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
var s = Stack<Int>()
s.push(1); s.push(2)
var t = s
print(s == t, s.sum, s.contains(2), s.describe())
t.push(3)
print(s == t, same(s, t))
show(s)
var ns = Stack<Name>()
ns.push(Name(s: "bo"))
show(ns)
var ss = Stack<Stack<Int>>()
ss.push(s)
show(ss)
print(ss == ss)
let d: any Describing = ns
print(d.describe())
print(Stack(upTo: 4).sum, Stack<Int>.zeros(3).items)
print(Stack(items: ["a", "b"]).joined())
var ps = Stack<Plain>()
ps.push(Plain(v: 1))
print(ps.items.count)
let tree: Tree<Int> = .node([.leaf(3), .node([.leaf(9), .leaf(4)])])
print(tree.maximum() ?? 0, tree == tree)
