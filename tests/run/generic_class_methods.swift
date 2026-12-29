// Generic methods in classes, and beside others of their name.
class Node { var s: String
    init<T>(_ x: T) { s = "\(x)" }
    func show<T>(_ x: T) -> String { return "\(s) \(x)" }
    static func make<T>(_ x: T) -> Node { return Node(x) }
    func twice<T>(_ x: T, _ f: (T) -> T) -> T { return f(f(x)) }
    func both<T>(_ x: T) -> String { return show(x) + show(1) }
}
class Leaf: Node { var k = 1; func other() -> String { return show(k) + self.show("z") } }
let n = Node(3)
print(n.show("a"), Node.make(true).s, n.twice(2) { $0 * 3 }, n.both(2.5))
print(Leaf("leaf").show([1]), Leaf(5).other(), Leaf.make(1).s)
final class Cache<K: Hashable> { var d: [K: Int] = [:]
    func get<R>(_ k: K, or f: (K) -> R) -> R { d[k, default: 0] += 1; return f(k) } }
let c = Cache<String>()
print(c.get("a") { $0 + "!" }, c.get("a") { $0.count }, c.d)
extension Node { func ext<T: Comparable>(_ a: T, _ b: T) -> T { return a < b ? b : a } }
print(n.ext(1, 2), Leaf(1).ext("a", "b"))
extension Node { func many<T>(_ xs: T..., sep: String = "-", last: () -> String = { "." }) -> String { var r = ""; for x in xs { r += "\(x)" + sep }; return r + last() } }
print(n.many(1, 2), n.many("a", sep: "+"), n.many(1.5) { "end" }, Leaf(1).many(1))
struct W { var s: String; init<T>(_ x: T, times: Int = 2, by f: (T) -> String = { "\($0)" }) { s = ""; for _ in 0..<times { s += f(x) } } }
print(W(1).s, W(1, times: 3).s, W("a") { $0 + "." }.s)
struct V { var a = 1; var b = 2 }
print(V(a: 3), V(b: 4), V())
class N { func show(_ x: Int) -> String { return "int" }
    func show<T>(_ x: T) -> String { return "generic \(x)" }
    func call() -> String { return show(1) + show("a") } }
class M: N { override func show(_ x: Int) -> String { return "sub" } }
let mn: N = M()
print(mn.show(1), mn.show("a"), mn.call(), N().show(2))
struct S { static func f(_ x: Int) -> String { "int" }; static func f<T>(_ x: T) -> String { "generic" }
    static func g() -> String { f(1) + f("a") }
    mutating func h<T>(_ x: T) -> Int { n += 1; return n }; var n = 0; mutating func k() -> Int { return h("a") + h(1) } }
print(S.f(1), S.f(true), S.g())
var s = S()
print(s.k(), s.n)
class O: M { override func show(_ x: Int) -> String { return super.show(x) + super.show("p") } }
print(O().show(3))
