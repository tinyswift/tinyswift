// Classes that inherit from instances of generic classes.
class Base<T> {
    var value: T
    init(_ v: T) { value = v }
    func show() -> String { "Base \(value)" }
    func get() -> T { value }
    var twice: [T] { [value, value] }
    func map<U>(_ f: (T) -> U) -> Base<U> { Base<U>(f(value)) }
}
class IntBox: Base<Int> {
    override func show() -> String { "IntBox \(value + 1) " + super.show() }
}
class Named<K, T>: Base<T> {
    let name: K
    init(name: K, value: T) { self.name = name; super.init(value) }
    override func get() -> T { print("get", name); return super.get() }
}
class Leaf: Named<String, [Int]> {
    override func show() -> String { "Leaf " + name + " " + super.show() }
}
class Same<T>: Base<T> {}
let all: [Base<Int>] = [Base(1), IntBox(2), Same(3), Same<Int>(4), Named<Bool, Int>(name: true, value: 5)]
for b in all { print(b.show(), b.get(), b.twice) }
let l = Leaf(name: "x", value: [1, 2])
print(l.show(), l.get(), l.map { $0.count }.get())
let m: Base<[Int]> = l
print(m.show(), m is Leaf, m is Named<String, [Int]>, type(of: l))
if let n = m as? Named<String, [Int]> { print(n.name) }
func make<T>(_ x: T) -> Base<T> { Named(name: "made", value: x) }
print(make(3.5).get(), make("s").show())
class Cell<T> { var next: Cell<T>?; var v: T; init(_ v: T) { self.v = v } }
class Tail<T: Equatable>: Cell<T> { func has(_ x: T) -> Bool { var c: Cell<T>? = self; while let d = c { if d.v == x { return true }; c = d.next }; return false } }
let tl = Tail(1); tl.next = Cell(2); tl.next!.next = Tail(3); print(tl.has(3), tl.has(4))
class Cmp<T>: Equatable { let id: Int; init(id: Int) { self.id = id }; static func == (a: Cmp<T>, b: Cmp<T>) -> Bool { a.id == b.id } }
class Cmp2: Cmp<String> {}
print(Cmp2(id: 1) == Cmp2(id: 1), Cmp2(id: 1) != Cmp2(id: 1))
