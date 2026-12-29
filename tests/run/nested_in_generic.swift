// Types nested in generic types use the outer type's parameters.
struct List<Element> {
    final class Node {
        var value: Element
        var next: Node?
        init(_ value: Element, _ next: Node?) {
            self.value = value
            self.next = next
        }
    }
    enum End: Equatable { case front, back }
    struct Iterator: IteratorProtocol {
        var node: Node?
        mutating func next() -> Element? {
            guard let n = node else { return nil }
            node = n.next
            return n.value
        }
    }
    var head: Node?
    var count = 0
    mutating func push(_ value: Element) {
        head = Node(value, head)
        count += 1
    }
    mutating func add(_ value: Element, at end: End) {
        if end == .front { push(value); return }
        let new = List.Node(value, nil)
        guard var n = head else { head = new; return }
        while let next = n.next { n = next }
        n.next = new
        count += 1
    }
    func peek() -> List<Element>.Node? { return head }
}
extension List: Sequence {
    func makeIterator() -> Iterator { return Iterator(node: head) }
}
extension List.Node {
    func describe() -> String { return "node \(value)" }
}
var l = List<Int>()
l.push(1); l.push(2)
l.add(3, at: .back)
l.add(4, at: List<Int>.End.front)
for x in l { print(x) }
print(l.head!.describe())
let n: List<String>.Node = List<String>.Node("a", nil)
print(n.describe(), n.next == nil)
var e = List<Int>.End.back
print(e, e == .front)
func first<T>(_ n: List<T>.Node) -> T { return n.value }
print(first(n), first(l.peek()!))
func make<T>(_ t: T) -> List<T>.Node { return List<T>.Node(t, nil) }
print(make(2.5).value)
struct Tree<K, V> {
    struct Entry { var key: K; var value: V
        enum Kind { case leaf(K), inner([Entry]) }
        var kind: Kind { return .leaf(key) }
    }
    typealias Pair = (K, V)
    var entries: [Entry] = []
    var last: Entry.Kind?
    mutating func set(_ k: K, _ v: V) { entries.append(Entry(key: k, value: v)); last = .inner(entries); last = Entry.Kind.leaf(k) }
}
var t = Tree<String, Int>()
t.set("a", 1)
print(t)
print(t.entries[0], t.entries[0].kind)
let k: Tree<String, Int>.Entry.Kind = .inner([])
print(k)
let ns = [List<Int>.Node]()
print(ns.count)
let es: [List<Int>.End] = [.back, List<Int>.End.front]
print(es)

// Conformances, constraints, descriptions, static members and uses of the
// outer type's members.
protocol Shape {
    associatedtype Corner
    var corners: [Corner] { get }
}
struct Poly<N: Comparable>: Shape {
    struct Corner: Equatable, CustomStringConvertible {
        var x: N
        var y: N
        var description: String { return "<\(x), \(y)>" }
        static func origin(_ n: N) -> Corner { return Corner(x: n, y: n) }
        func isRight(of o: Corner) -> Bool { x > o.x }
        func poly() -> Poly { return Poly(corners: [self]) }
        func twice() -> Poly<N> { return Poly<N>(corners: [self, self]) }
    }
    var corners: [Corner]
    static func one(_ n: N) -> Poly {
        return Poly(corners: [.origin(n), Corner.origin(n), Poly.Corner.origin(n)])
    }
    subscript(i: Int) -> Corner {
        get { corners[i] }
        set { corners[i] = newValue }
    }
}
let p = Poly<Int>.one(3)
print(p.corners, p)
print(p.corners[0] == p[1], p[0].isRight(of: p[1]), p[2].poly(), p[1].twice().corners.count)
func corner<S: Shape>(_ s: S) -> S.Corner { return s.corners[0] }
print(corner(p), corner(Poly<String>(corners: [Poly<String>.Corner(x: "a", y: "b")])))
var q = p
q[0].x = 9
print(q)
extension Poly where N == Int {
    func sum() -> Int {
        var s = 0
        for c in corners { s += c.x + c.y }
        return s
    }
}
print(q.sum())
extension Poly {
    struct Edge {
        var from: Corner
        var to: Corner
    }
    func edges() -> [Edge] {
        var r: [Edge] = []
        for i in 1..<corners.count {
            r.append(Edge(from: corners[i - 1], to: corners[i]))
        }
        return r
    }
}
print(q.edges().count, q.edges()[0].from)

// A generic type in a type that is not generic.
enum Outer {
    struct Box<T> {
        enum State { case empty, full(T) }
        var state = State.empty
        mutating func fill(_ t: T) { state = .full(t) }
    }
}
var b = Outer.Box<Int>()
b.fill(3)
print(b, b.state)
switch b.state {
case .full(let x): print("full", x)
case .empty: print("empty")
}
let s: Outer.Box<Int>.State = .empty
print(s)
final class Cache<K: Hashable, V> {
    struct Slot {
        var value: V
        var hits = 0
    }
    private var slots: [K: Slot] = [:]
    func get(_ k: K, _ make: () -> V) -> V {
        if var s = slots[k] {
            s.hits += 1
            slots[k] = s
            return s.value
        }
        let v = make()
        slots[k] = Slot(value: v)
        return v
    }
    func hits(_ k: K) -> Int { return slots[k]?.hits ?? -1 }
}
let c = Cache<String, Int>()
_ = c.get("a") { 1 }
_ = c.get("a") { 2 }
print(c.get("a") { 3 }, c.hits("a"))

// The iterator of a generic parameter.
struct Walk<A: Sequence> { var i: A.Iterator }
struct Down: Sequence, IteratorProtocol {
    var n = 3
    func makeIterator() -> Down { self }
    mutating func next() -> Int? {
        n -= 1
        return n > 0 ? n : nil
    }
}
var walk = Walk<Down>(i: Down().makeIterator())
print(walk.i.next() ?? 0)
