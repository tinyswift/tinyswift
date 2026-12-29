// Types declared inside functions and other blocks.
let x = 5
func area(_ w: Int) -> Int {
    struct Size: Equatable {
        var w: Int
        var h = 2
        var area: Int { w * h }
        enum Side { case long, short }
        func side() -> Side { return w > h ? .long : .short }
        static let one = Size(w: 1, h: 1)
    }
    let s = Size(w: w)
    print(s, s == Size(w: 3), s.side(), Size.one)
    print("in text: \(Size(w: 7).area)")
    return s.area + x
}
print(area(3))
func other() {
    struct Size { var n = "other" }
    print(Size())
    let all: [Size] = [Size(), Size(n: "x")]
    print(all.count, all.map { (s: Size) in s.n })
}
other()
func shapes() -> String {
    protocol Named { func name() -> String }
    class Base: Named { func name() -> String { return "base" } }
    final class Sub: Base { override func name() -> String { return "sub " + super.name() } }
    typealias Names = [any Named]
    let all: Names = [Base(), Sub()]
    var out = ""
    for a in all { out += a.name() + "," }
    return out
}
print(shapes())
func recursive() {
    // Before its declaration, and one that names the next.
    let t = Tree.node(Leaf(v: 1), .empty)
    indirect enum Tree { case empty, node(Leaf, Tree) }
    struct Leaf { var v: Int }
    if case .node(let l, _) = t { print(l.v) }
    if true {
        struct Leaf { var w = 9 }
        print(Leaf().w)
    }
    print(Leaf(v: 4))
}
recursive()
struct Outer {
    struct Inner { var i = 1 }
    var count: Int {
        struct Inner { var i = 10 }
        return Inner().i
    }
    func f() -> Int {
        let g = { () -> Int in
            struct Box<T> { var t: T }
            return Box(t: 5).t + Box<Int>(t: 6).t
        }
        return g() + Inner().i
    }
    init() {
        enum Mode: String, CaseIterable { case on, off }
        print(Mode.allCases.count, Mode.on.rawValue)
    }
}
print(Outer().count, Outer().f())
do {
    struct E: Error { var code: Int }
    do { throw E(code: 3) } catch let e as E { print(e.code) }
}
struct Job { var name: String; var p: Int }
func top(_ items: [Job], _ k: Int) -> [String] {
    struct Entry: Comparable {
        let p: Int
        let name: String
        static func < (a: Entry, b: Entry) -> Bool { a.p < b.p }
    }
    var es: [Entry] = []
    for i in items { es.append(Entry(p: i.p, name: i.name)) }
    es.sort()
    return es.suffix(k).map { $0.name }
}
print(top([Job(name: "a", p: 3), Job(name: "b", p: 1), Job(name: "c", p: 2)], 2))
func tokens(_ s: String) -> Int {
    enum State { case word, space }
    var st = State.space
    var n = 0
    for c in s {
        switch (st, c == " ") {
        case (.space, false): st = .word; n += 1
        case (.word, true): st = .space
        default: break
        }
    }
    return n
}
print(tokens("a bc  d"))
func memo() -> Int {
    final class Node { var v: Int; var next: Node?
        init(_ v: Int) { self.v = v }
        deinit { print("free", v) } }
    let a = Node(1); a.next = Node(2)
    return a.v + (a.next?.v ?? 0)
}
print(memo())
func gen() {
    struct Pair<A, B> { var a: A; var b: B; struct In { var x: A }
        func inn() -> In { In(x: a) } }
    let p = Pair(a: 1, b: "s")
    print(p, p.inn().x)
}
gen()
func err() throws {
    enum Bad: Error, Equatable { case one(Int) }
    do { throw Bad.one(3) } catch Bad.one(let n) { print("one", n) }
    let r: Result<Int, Bad> = .failure(.one(2))
    if case .failure(let e) = r { print(e == .one(2)) }
}
try err()
extension Int {
    func doubled() -> Int { struct D { static func of(_ x: Int) -> Int { x * 2 } }
        return D.of(self) }
}
print(4.doubled())
func outer() {
    func inner() { struct Z { var q = 1 }; print(Z()) }
    struct Z { var q = 2 }
    inner(); print(Z())
}
outer()
switch 3 {
case 3:
    struct InCase { var k = "k" }
    print(InCase())
default: break
}
