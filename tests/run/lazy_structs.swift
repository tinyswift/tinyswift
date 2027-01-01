// `lazy` properties of structs, and settable properties whose getter changes the value.
struct Point: Hashable {
    let a: Int
    lazy var double: Int = { print("made"); return a * 2 }()
    lazy var names = ["x", "y"]
    init(a: Int) { self.a = a }
    mutating func sum() -> Int { double + double }
}
var p = Point(a: 4)
print(p)
let q = p
print(p.double, p.double, p.sum(), p == q, p.hashValue == q.hashValue)
p.double += 1
p.names.append("z")
p.names[0] = "w"
print(p.double, p.names, p)
struct Box { var n = 1; lazy var text: String = "n\(n)"; var inner = Point(a: 1) }
var b = Box(n: 5)
print(b.text, b.inner.double)
b.inner.double *= 10
func grow(_ x: inout Int) { x += 1 }
grow(&b.inner.double)
print(b)
var c = Box(n: 6, text: "given")
print(c.text)
c.text = "set"; c.n = 9
print(c.text)
var all = [Box(), Box(n: 2)]
for i in all.indices { print(all[i].text, all[i].inner.names.count) }
all[1].inner.names.removeLast()
print(all[1].inner.names)
struct Gen<T> { let make: () -> T; lazy var value: T = make() }
var g = Gen { 7 }
print(g.value + g.value)
final class Holder { var p = Point(a: 3) }
let h = Holder()
print(h.p.double); h.p.double = 1; print(h.p.double)
struct Counter { private var n = 0; var next: Int { mutating get { n += 1; return n } set { n = newValue } } }
var k = Counter(); print(k.next, k.next); k.next = 10; print(k.next); k.next += 5; print(k.next)
var o: Box? = Box(); print(o?.text ?? "-"); o?.text += "!"; print(o!.text)
protocol Named { var name: String { mutating get } }
struct N: Named { lazy var name: String = "lazy" }
func show<T: Named>(_ x: T) { var x = x; print(x.name) }
show(N())
dump(N())

// A closure that reads properties with getters.
struct Badge {
    var level = 1
    var doubled: Int { get { level * 2 } set { level = newValue / 2 } }
    lazy var title: String = { "L\(doubled)" }()
}
var badge = Badge()
badge.doubled = 14
print(badge.title, badge.level)
